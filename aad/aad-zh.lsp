;; aad-zh.lsp
;; Version: 1.5  (2026-12-12)
;; GstarCAD 2017 / AutoCAD compatible AutoLISP
;; Command: AADZH
;; Station labels on water-supply centerlines.
;; Loaded by AAD.lsp after aad-core.lsp, aad-bg.lsp, and aad-gs.lsp.
;; Safe to load more than once. Do not load AAD.lsp from this file.
;;
;; AADZH
;;   Objects   LINE, 2D PLINE (same filter as AAD: aad-get-ss).
;;   Chain     Same simple path as AADBG: one component, exactly two
;;             degree-1 ends, no branch, gap, cycle, or overlap.
;;             Length is the continuous route. Straight pieces use XY
;;             distance. A nonzero bulge uses the arc length, same
;;             formula as AADBG / AADGS. Pieces shorter than aad-fuzz
;;             are dropped.
;;   Start     The station number is not asked. The picked end is the
;;             0 km stake, written 0+000.0 (same kind of pick as
;;             AADBG). Text height is asked with aad-bg-get-h.
;;   Spacing   One positive distance along that route, drawing units
;;             shown as meters. No millimeter conversion. Labels go at
;;             distances 0, spacing, 2*spacing, ... while the distance
;;             is within the route length (including an end that lands
;;             exactly on a multiple). The text is that distance, not
;;             a count of segments. The far end is not labeled when it
;;             falls between multiples.
;;   Place     On the centerline at that distance. Text is centered on
;;             the point, runs along the local tangent, folded upright
;;             the way AADGS folds it, with no side offset.
;;   Text      0+000.0 (kilometer, plus, meters). Meters are 3 digits
;;             and 1 decimal. 999.95 m rounds to 1+000.0. No K prefix.
;;   Layer     AAD-ZH (created if missing, ACI 3). Never CLAYER.
;;             A locked AAD-ZH aborts. A frozen or off AAD-ZH still
;;             receives the text; the command says so.
;;   Undo      One undo mark around the texts.

(vl-load-com)


;; ---------- station text ----------

;; 1 decimal place: kilometers, a plus, meters as 000.0 .. 999.9.
;; Round the meters with integer tenths. +0.500001 matches aad-bg-fmt3
;; so a value on .x5 rounds away from zero when the product is a hair low.
;; Kilometers are split off first so a long route does not overflow fix.
(defun aad-zh-fmt (sta / neg ax km meters n whole frac s)
  (if (not (numberp sta))
    "0+000.0"
    (progn
      (setq neg (< sta 0.0)
            ax (abs sta)
            km (fix (/ ax 1000.0))
            meters (- ax (* (float km) 1000.0))
            n (fix (+ (* meters 10.0) 0.500001)))
      (if (>= n 10000)
        (setq km (1+ km)
              n (- n 10000))
      )
      (if (< n 0) (setq n 0))
      (if (and (= km 0) (= n 0)) (setq neg nil))
      (setq whole (/ n 10)
            frac (rem n 10)
            s (itoa whole))
      (while (< (strlen s) 3)
        (setq s (strcat "0" s))
      )
      (strcat (if neg "-" "") (itoa km) "+" s "." (itoa frac))
    )
  )
)

(defun aad-zh-ask-step (/ v done)
  (setq done nil
        v nil)
  (while (null done)
    (setq v (getreal
              (aad-gbk '(10 215 174 186 197 188 228 190 224 163 168 213 253 202 253 163 169 163 186))))
    (cond
      ((null v)
       (setq done T))
      ((<= v 0.0)
       (prompt (aad-gbk '(10 215 174 186 197 188 228 190 224 177 216 208 235 180 243 211 218 32 48 161 163)))
       (setq v nil))
      (t (setq done T))
    )
  )
  v
)


;; ---------- segments ----------

;; Drop a piece whose arc length is under fuzz. Bulge stays on the
;; outgoing end, same as aad-gs-segs.
(defun aad-zh-keep (segs fuzz / out s)
  (setq out '())
  (foreach s segs
    (if (>= (aad-bg-seglen (car s) (cadr s) (caddr s)) fuzz)
      (setq out (cons s out))
    )
  )
  (reverse out)
)

(defun aad-zh-ent-segs (en fuzz / eg typ flag p1 p2)
  (setq eg (entget en)
        typ (if eg (cdr (assoc 0 eg)) ""))
  (cond
    ((and (= typ "LINE") (assoc 10 eg) (assoc 11 eg))
     (setq p1 (trans (cdr (assoc 10 eg)) 0 1)
           p2 (trans (cdr (assoc 11 eg)) 0 1))
     (aad-zh-keep (list (list p1 p2 0.0)) fuzz))
    ((= typ "LWPOLYLINE")
     (aad-zh-keep (aad-gs-segs (aad-lw-verts eg en)) fuzz))
    ((= typ "POLYLINE")
     (setq flag (cdr (assoc 70 eg)))
     (if (and flag (zerop (logand flag (+ 8 16 64))))
       (aad-zh-keep (aad-gs-segs (aad-old-verts en)) fuzz)
       nil
     ))
    (t nil)
  )
)

(defun aad-zh-collect (ss fuzz / i n out s)
  (setq i 0
        n (sslength ss)
        out '())
  (while (< i n)
    (foreach s (aad-zh-ent-segs (ssname ss i) fuzz)
      (setq out (cons s out))
    )
    (setq i (1+ i))
  )
  (reverse out)
)

;; (p1 p2 length) for aad-bg-build. Length is the arc length.
(defun aad-zh-for-build (segs / out s)
  (setq out '())
  (foreach s segs
    (setq out (cons
                (list (car s)
                      (cadr s)
                      (aad-bg-seglen (car s) (cadr s) (caddr s)))
                out))
  )
  (reverse out)
)

;; Travel a->b. Flip bulge when the stored piece runs the other way;
;; half the arc is then the same point.
(defun aad-zh-match (segs a b fuzz / s p1 p2 bulg hit)
  (setq hit nil)
  (foreach s segs
    (if (null hit)
      (progn
        (setq p1 (car s)
              p2 (cadr s)
              bulg (caddr s))
        (if (null bulg) (setq bulg 0.0))
        (cond
          ((and (aad-pt= p1 a fuzz) (aad-pt= p2 b fuzz))
           (setq hit (list p1 p2 bulg)))
          ((and (aad-pt= p1 b fuzz) (aad-pt= p2 a fuzz))
           (setq hit (list p2 p1 (- bulg))))
        )
      )
    )
  )
  hit
)

;; ("ok" ((p1 p2 bulge) ...)) from the picked end, or a chain tag
;; from aad-bg-build / aad-bg-choose, or "badpath".
(defun aad-zh-order (segs fuzz pick / built tag nodes chosen start-i
                          path item prev cur out s)
  (if (null segs)
    (list "empty")
    (progn
      (setq built (aad-bg-build (aad-zh-for-build segs) fuzz)
            tag (car built))
      (cond
        ((/= tag "ok")
         (list tag))
        ((null pick)
         (list "nostart"))
        (t
         (setq nodes (nth 1 built)
               chosen (aad-bg-choose nodes (list (nth 3 built) (nth 4 built)) pick))
         (if (/= (car chosen) "ok")
           (list (car chosen))
           (progn
             (setq start-i (cadr chosen)
                   path (aad-bg-walk nodes (nth 2 built) start-i)
                   out '()
                   prev nil)
             (foreach item path
               (setq cur (car item))
               (if prev
                 (progn
                   (setq s (aad-zh-match segs prev cur fuzz))
                   (if s (setq out (cons s out)))
                 )
               )
               (setq prev cur)
             )
             (if (/= (length out) (length segs))
               (list "badpath")
               (list "ok" (reverse out))
             )
           )
         ))
      )
    )
  )
)

(defun aad-zh-len (segs / n s)
  (setq n 0.0)
  (foreach s segs
    (setq n (+ n (aad-bg-seglen (car s) (cadr s) (caddr s))))
  )
  n
)

;; Point and tangent at a distance along ordered segments.
;; Returns (ucsPoint tangent), or nil when segs is empty.
(defun aad-zh-at (segs dist / acc s len f at z pt tail)
  (setq acc 0.0
        tail (last segs)
        pt nil)
  (foreach s segs
    (if (null pt)
      (progn
        (setq len (aad-bg-seglen (car s) (cadr s) (caddr s)))
        (if (or (>= (+ acc len) (- dist 1.0e-8)) (eq s tail))
          (progn
            (setq f (if (< len 1.0e-12)
                      0.0
                      (/ (- dist acc) len)))
            (if (< f 0.0) (setq f 0.0))
            (if (> f 1.0) (setq f 1.0))
            (setq at (aad-gs-at (car s) (cadr s) (caddr s) f)
                  z (caddr (aad-3d (car s)))
                  pt (list (list (car (car at)) (cadr (car at)) z)
                           (cadr at)))
          )
          (setq acc (+ acc len))
        )
      )
    )
  )
  pt
)

;; Labels at 0, step, 2*step, ... while the distance is within the
;; route. The text is that distance. Returns ((text ucsPoint tangent) ...).
(defun aad-zh-marks (segs step / total i dist at out guard tol)
  (setq total (aad-zh-len segs)
        i 0
        dist 0.0
        out '()
        guard 0
        tol 1.0e-8)
  ;; A tiny spacing must not pull in the next stake past the end.
  (if (and (numberp step) (> step 0.0) (> tol (* step 1.0e-4)))
    (setq tol (* step 1.0e-4))
  )
  (if (and segs (numberp step) (> step 0.0))
    (while (and (<= dist (+ total tol)) (< guard 100000))
      (setq at (aad-zh-at segs dist))
      (if at
        (setq out (cons (list (aad-zh-fmt dist) (car at) (cadr at)) out))
      )
      (setq i (1+ i)
            dist (* (float i) step)
            guard (1+ guard))
    )
  )
  (reverse out)
)

(defun aad-zh-plan (segs fuzz pick step / ordered)
  (setq ordered (aad-zh-order segs fuzz pick))
  (if (= (car ordered) "ok")
    (list "ok" (aad-zh-marks (cadr ordered) step))
    ordered
  )
)


;; ---------- draw ----------

(defun aad-zh-make-layer (/ e)
  (setq e (aad-bg-entmake
            (list '(0 . "LAYER")
                  '(100 . "AcDbSymbolTableRecord")
                  '(100 . "AcDbLayerTableRecord")
                  '(2 . "AAD-ZH")
                  '(70 . 0)
                  '(62 . 3)
                  '(6 . "Continuous"))))
  (if (null e)
    (setq e (aad-bg-entmake
              (list '(0 . "LAYER")
                    '(100 . "AcDbSymbolTableRecord")
                    '(100 . "AcDbLayerTableRecord")
                    '(2 . "AAD-ZH")
                    '(70 . 0)
                    '(62 . 3))))
  )
  (if (null e)
    (aad-bg-entmake
      (list '(0 . "LAYER")
            '(2 . "AAD-ZH")
            '(70 . 0)
            '(62 . 3)))
  )
  (tblsearch "LAYER" "AAD-ZH")
)

;; Center the baseline on the station point. No perpendicular gap.
(defun aad-zh-put (marks h lay / nok nfail m str pt a sh ip wp wang made)
  (setq nok 0
        nfail 0)
  (foreach m marks
    (setq str (car m)
          pt (cadr m)
          a (aad-gs-fold (caddr m))
          sh (aad-gs-tshift str h)
          ip (list (- (car pt) (* sh (cos a)))
                   (- (cadr pt) (* sh (sin a)))
                   (caddr (aad-3d pt)))
          wp (aad-gs-to-wcs ip)
          wang (aad-gs-wang a)
          made (aad-bg-entmake-text wp h str lay wang))
    (if (null made)
      (setq made (aad-gs-addtext wp h str lay wang))
    )
    (if made
      (setq nok (1+ nok))
      (setq nfail (1+ nfail))
    )
  )
  (list nok nfail)
)

(defun aad-zh-fail (code)
  (cond
    ((= code "nostep")
     (prompt (aad-gbk '(10 206 180 202 228 200 235 215 174 186 197 188 228 190 224 161 163))))
    ((= code "nolay")
     (prompt (aad-gbk '(10 206 222 183 168 180 180 189 168 205 188 178 227 32 65 65 68 45 90 72 163 172 206 180 177 234 215 162 161 163))))
    ((= code "locked")
     (prompt (aad-gbk '(10 205 188 178 227 32 65 65 68 45 90 72 32 210 209 203 248 182 168 163 172 206 180 177 234 215 162 161 163))))
    (t (aad-bg-fail code))
  )
)

(defun aad-zh-report (nok nfail hidden)
  (if (> nok 0)
    (progn
      (prompt
        (strcat
          (aad-gbk '(10 65 65 68 90 72 32 205 234 179 201 161 163 210 209 177 234 215 162 32))
          (itoa nok)
          (aad-gbk '(32 180 166 161 163))))
      (if (> nfail 0)
        (prompt
          (strcat
            (aad-gbk '(10 177 234 215 162 202 167 176 220 32))
            (itoa nfail)
            (aad-gbk '(32 180 166 161 163))))
      )
      (if hidden
        (prompt (aad-gbk '(10 205 188 178 227 32 65 65 68 45 90 72 32 177 187 185 216 177 213 187 242 182 179 189 225 163 172 177 234 215 162 210 209 208 180 200 235 184 195 178 227 161 163)))
      )
    )
    (prompt (aad-gbk '(10 65 65 68 90 72 32 206 180 208 180 200 235 177 234 215 162 206 196 215 214 161 163)))
  )
)


;; ---------- command ----------

(defun c:AADZH (/ *error* old-echo aadzh:undo aadzh:doc why ss step fuzz
                  segs built tag pick ordered h lay rec doc hidden marks
                  stats nok nfail)

  (defun *error* (msg)
    (if aadzh:undo
      (vl-catch-all-apply 'vla-endundomark (list aadzh:doc))
    )
    (if (numberp old-echo) (setvar "CMDECHO" old-echo))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*QUIT*")))
      (princ (strcat (aad-gbk '(10 65 65 68 90 72 32 214 208 182 207 163 186)) msg))
    )
    (princ)
  )

  (setq old-echo (getvar "CMDECHO")
        aadzh:undo nil
        aadzh:doc nil
        why nil
        hidden nil
        nok 0
        nfail 0)
  (setvar "CMDECHO" 0)

  (setq ss (aad-get-ss))
  (if (null ss) (setq why "noss"))

  (if (null why)
    (progn
      (setq step (aad-zh-ask-step))
      (if (null step) (setq why "nostep"))
    )
  )

  (if (null why)
    (progn
      (setq fuzz (aad-fuzz)
            segs (aad-zh-collect ss fuzz))
      (if (null segs)
        (setq why "empty")
        (progn
          (setq built (aad-bg-build (aad-zh-for-build segs) fuzz)
                tag (car built))
          (if (/= tag "ok") (setq why tag))
        )
      )
    )
  )

  (if (null why)
    (progn
      (setq pick (getpoint
                   (aad-gbk '(10 181 227 200 161 198 240 181 227 182 203 181 227 163 168 198 240 181 227 215 174 186 197 32 48 43 48 48 48 46 48 163 169 163 186))))
      (if (null pick)
        (setq why "nostart")
        (progn
          (setq ordered (aad-zh-order segs fuzz pick))
          (if (/= (car ordered) "ok")
            (setq why (car ordered))
          )
        )
      )
    )
  )

  (if (null why)
    (progn
      (setq lay "AAD-ZH"
            rec (tblsearch "LAYER" lay))
      (if (and rec (aad-bg-locked rec))
        (setq why "locked")
      )
    )
  )

  (if (null why)
    (setq h (aad-bg-get-h))
  )

  (if (null why)
    (progn
      (setq doc (vl-catch-all-apply
                  'vla-get-activedocument
                  (list (vlax-get-acad-object))))
      (if (not (vl-catch-all-error-p doc))
        (progn
          (setq aadzh:doc doc)
          (vl-catch-all-apply 'vla-startundomark (list doc))
          (setq aadzh:undo T)
        )
      )
      (if (null rec)
        (setq rec (aad-zh-make-layer))
      )
      (if (and rec (assoc 2 rec))
        (setq lay (cdr (assoc 2 rec)))
      )
      (cond
        ((or (null rec) (null (assoc 2 rec)))
         (setq why "nolay"))
        ((aad-bg-locked rec)
         (setq why "locked"))
        (t
         (setq marks (aad-zh-marks (cadr ordered) step)
               stats (aad-zh-put marks h lay)
               nok (car stats)
               nfail (cadr stats)
               hidden (aad-bg-hidden rec)
               why "ok")
         (aad-zh-report nok nfail hidden))
      )
      (if aadzh:undo
        (progn
          (vl-catch-all-apply 'vla-endundomark (list aadzh:doc))
          (setq aadzh:undo nil)
        )
      )
    )
  )

  (if (and why (/= why "ok"))
    (aad-zh-fail why)
  )
  (setvar "CMDECHO" old-echo)
  (princ)
)

(princ)
