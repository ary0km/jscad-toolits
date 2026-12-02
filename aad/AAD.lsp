;; AAD.lsp
;; Version: 1.0  (2026-12-02)
;; GstarCAD 2017 / AutoCAD compatible AutoLISP
;; Command: AAD
;; On selected LINE and 2D PLINE objects, find corners
;; and add native angular dims for included angles 90-174 deg (inclusive).
;;
;; Rules:
;;   Objects   LINE, 2D PLINE (LWPOLYLINE, and non-3D POLYLINE)
;;   Angle     included angle of the two rays from the vertex along the segments (0-180)
;;   Range     90-174 inclusive; exclude [0, 90) and (174, 180]
;;   Form      native angular dim (ActiveX AddDimAngular, else DIMANGULAR with vertex)
;;   PLINE     walk vertices; open: skip endpoints; closed: all vertices
;;            skip a corner if either adjacent segment has bulge (arc)
;;   LINE      pair selected lines that share exactly one endpoint; skip coincident lines
;;            do not pair LINE with PLINE
;;   Layer     new dims go on the current layer (CLAYER)
;;   Place     dim arc stays inside the included-angle sector; nearby dims may use
;;            a different in-sector direction or radius so texts do not overlap
;;   Prec      0 decimal places for dims created this run (temp DIMADEC=0, DXF 179;
;;            restore the user's DIMADEC on exit; do not change the dim style)
;;   Run       pre-selected set, or select after typing AAD, then Enter to batch
;;
;; Later: duplicate-dimension detection (not in this version)

(vl-load-com)


;; Build a string from byte values.
;; On Chinese Windows / GstarCAD these bytes are GBK, so prompts show Chinese.
;; This file itself is ASCII-only so APPLOAD will not fail on UTF-8 comments.
(defun aad-gbk (lst / s n)
  (setq s "")
  (foreach n lst
    (setq s (strcat s (chr n)))
  )
  s
)


(setq *aad-ang-min* 90.0
      *aad-ang-max* 174.0)

;; Endpoint fuzz: scaled to drawing extents, clamped to 1e-6 .. 1.0 drawing units
(defun aad-fuzz (/ a b d)
  (setq a (getvar "EXTMIN")
        b (getvar "EXTMAX")
        d (distance (list (car a) (cadr a)) (list (car b) (cadr b))))
  (if (or (null d) (zerop d) (> d 1.0e12))
    1.0e-4
    (min 1.0 (max 1.0e-6 (* d 1.0e-8)))
  )
)

(defun aad-xy (p)
  (list (car p) (cadr p))
)

(defun aad-3d (p)
  (list (car p) (cadr p) (if (caddr p) (caddr p) 0.0))
)

;; UCS point to WCS (ActiveX entity creation uses WCS)
(defun aad-u2w (p)
  (trans (aad-3d p) 1 0)
)

(defun aad-pt= (p q fuzz)
  (< (distance (aad-xy p) (aad-xy q)) fuzz)
)

;; 2D included angle 0..pi. Return nil if either segment is too short.
(defun aad-included (v a b fuzz / va vb na nb c)
  (setq va (mapcar '- (aad-xy a) (aad-xy v))
        vb (mapcar '- (aad-xy b) (aad-xy v))
        na (distance '(0.0 0.0) va)
        nb (distance '(0.0 0.0) vb))
  (if (or (< na fuzz) (< nb fuzz))
    nil
    (progn
      (setq c (/ (+ (* (car va) (car vb)) (* (cadr va) (cadr vb)))
                 (* na nb)))
      (cond
        ((>= c 1.0)  0.0)
        ((<= c -1.0) pi)
        (t (atan (sqrt (- 1.0 (* c c))) c))
      )
    )
  )
)

(defun aad-deg (r)
  (* r (/ 180.0 pi))
)

(defun aad-in-range (deg)
  (and deg (>= deg *aad-ang-min*) (<= deg *aad-ang-max*))
)

;; One entmod: current layer + DIMADEC 0. aad:clay is bound by c:AAD.
(defun aad-fix-ent (en / eg a8 a179)
  (setq eg (entget en))
  (if eg
    (progn
      (setq a8 (assoc 8 eg)
            a179 (assoc 179 eg)
            eg (if a8
                 (subst (cons 8 aad:clay) a8 eg)
                 (append eg (list (cons 8 aad:clay))))
            eg (if a179
                 (subst (cons 179 0) a179 eg)
                 (append eg (list (cons 179 0)))))
      (entmod eg)
    )
  )
)

;; v/a/b/pta are UCS points. aad:spc is the cached block/space.
;; Prefer ActiveX; DIMANGULAR only if ActiveX fails.
(defun aad-add-dim (v a b pta / obj lasten en ok)
  (setq ok nil
        obj (vl-catch-all-apply
              'vla-AddDimAngular
              (list aad:spc
                    (vlax-3d-point (aad-u2w v))
                    (vlax-3d-point (aad-u2w a))
                    (vlax-3d-point (aad-u2w b))
                    (vlax-3d-point (aad-u2w pta)))))
  (if (not (vl-catch-all-error-p obj))
    (setq en (vlax-vla-object->ename obj)
          ok T)
    (progn
      (setq lasten (entlast))
      (vl-cmdf "_.DIMANGULAR" ""
               "_non" (aad-3d v)
               "_non" (aad-3d a)
               "_non" (aad-3d b)
               "_non" (aad-3d pta))
      (if (and (entlast) (not (eq lasten (entlast))))
        (setq en (entlast)
              ok T)
      )
    )
  )
  (if ok (aad-fix-ent en))
  ok
)

;; In-sector arc point. Angle-interpolate along the included angle (not vector sum).
;; Try a few radii x fractions; take the first that clears aad:placed text points,
;; else the candidate with the largest minimum distance.
(defun aad-pick-pt (v a b / va vb na nb a1 a2 dang short off pta done
                         rad frac ang mind d2 q best bestmin)
  (setq va (mapcar '- (aad-xy a) (aad-xy v))
        vb (mapcar '- (aad-xy b) (aad-xy v))
        na (distance '(0.0 0.0) va)
        nb (distance '(0.0 0.0) vb))
  (if (or (< na 1.0e-12) (< nb 1.0e-12))
    nil
    (progn
      (setq a1 (atan (cadr va) (car va))
            a2 (atan (cadr vb) (car vb))
            dang (- a2 a1))
      (if (> dang pi)
        (setq dang (- dang (* 2.0 pi)))
      )
      (if (<= dang (- pi))
        (setq dang (+ dang (* 2.0 pi)))
      )
      (setq short (min na nb)
            off (max (* 0.05 short)
                     (min (* 0.35 short) (* 2.5 aad:ts aad:sc)))
            done nil
            best nil
            bestmin -1.0)
      (foreach rad (list off (* 1.45 off) (* 2.1 off))
        (foreach frac '(0.50 0.32 0.68 0.22 0.78)
          (if (null done)
            (progn
              (setq ang (+ a1 (* frac dang))
                    pta (list (+ (car v) (* rad (cos ang)))
                              (+ (cadr v) (* rad (sin ang)))
                              (caddr (aad-3d v)))
                    mind 1.0e12)
              (foreach q aad:placed
                (setq d2 (distance (aad-xy pta) q))
                (if (< d2 mind)
                  (setq mind d2)
                )
              )
              (if (or (null aad:placed) (>= mind aad:clr))
                (setq done pta)
                (if (> mind bestmin)
                  (setq bestmin mind
                        best pta)
                )
              )
            )
          )
        )
      )
      (if done done best)
    )
  )
)

;; pts without index i (order does not matter).
(defun aad-omit (lst i / k o x)
  (setq k 0
        o '())
  (foreach x lst
    (if (/= k i)
      (setq o (cons x o))
    )
    (setq k (1+ k))
  )
  o
)

(defun aad-repl (lst i val / k o x)
  (setq k 0
        o '())
  (foreach x lst
    (setq o (cons (if (= k i) val x) o)
          k (1+ k))
  )
  (reverse o)
)

;; ---------- LINE ----------

;; Pair lines that share one endpoint. lines = ((p1 p2) ...). Return ((v a b) ...)
(defun aad-line-corners (lines fuzz / remain li rest lj vi ai vj aj shared corners v a b pair)
  (setq remain lines
        corners '())
  (while remain
    (setq li (car remain)
          rest (cdr remain)
          vi (car li)
          ai (cadr li)
          remain rest)
    (foreach lj rest
      (setq vj (car lj)
            aj (cadr lj)
            shared 0
            v nil)
      (foreach pair (list (list vi vj ai aj)
                          (list vi aj ai vj)
                          (list ai vj vi aj)
                          (list ai aj vi vj))
        (if (aad-pt= (car pair) (cadr pair) fuzz)
          (progn
            (setq shared (1+ shared))
            (if (null v)
              (setq v (car pair) a (caddr pair) b (cadddr pair))
            )
          )
        )
      )
      (if (= 1 shared)
        (setq corners (cons (list v a b) corners))
      )
    )
  )
  corners
)

;; ---------- PLINE ----------

;; LWPOLYLINE verts from an already-fetched DXF list. bulge is on the outgoing segment.
(defun aad-lw-verts (eg en / closed verts dx)
  (setq closed (= 1 (logand 1 (cdr (assoc 70 eg))))
        verts '())
  (foreach dx eg
    (cond
      ((= 10 (car dx))
       (setq verts (cons (list (trans (cdr dx) en 1) 0.0) verts)))
      ((= 42 (car dx))
       (if verts
         (setq verts (cons (list (caar verts) (cdr dx)) (cdr verts)))
       )
      )
    )
  )
  (list closed (reverse verts))
)

;; Legacy 2D POLYLINE. 3D / mesh / polyface already excluded in ssget.
(defun aad-old-verts (en / e eg typ closed verts bit p bulg)
  (setq eg (entget en)
        closed (= 1 (logand 1 (cdr (assoc 70 eg))))
        verts '()
        e (entnext en))
  (while e
    (setq eg (entget e)
          typ (cdr (assoc 0 eg)))
    (cond
      ((= typ "SEQEND")
       (setq e nil))
      ((= typ "VERTEX")
       (setq bit (cdr (assoc 70 eg)))
       (if (null bit) (setq bit 0))
       ;; Skip fit/spline intermediate vertices; keep main vertices only
       (if (zerop (logand bit (+ 1 8 16 32 64)))
         (progn
           (setq p (trans (cdr (assoc 10 eg)) 0 1)
                 bulg (cdr (assoc 42 eg)))
           (if (null bulg) (setq bulg 0.0))
           (setq verts (cons (list p bulg) verts))
         )
       )
       (setq e (entnext e)))
      (t (setq e (entnext e)))
    )
  )
  (list closed (reverse verts))
)

;; data = (closed ((pt bulge) ...)). Return ((v a b) ...)
(defun aad-pline-corners (data fuzz / closed verts n i prev cur nxt corners bp bc v a b)
  (setq closed (car data)
        verts (cadr data)
        n (length verts)
        corners '())
  (if (>= n 3)
    (progn
      (setq i 0)
      (while (< i n)
        (if (or closed (and (> i 0) (< i (1- n))))
          (progn
            (setq prev (nth (rem (+ i n -1) n) verts)
                  cur  (nth i verts)
                  nxt  (nth (rem (+ i 1 n) n) verts)
                  bp   (cadr prev)
                  bc   (cadr cur)
                  v    (car cur)
                  a    (car prev)
                  b    (car nxt))
            ;; Both adjacent segments must be straight and of valid length
            (if (and (< (abs bp) 1.0e-10)
                     (< (abs bc) 1.0e-10)
                     (>= (distance (aad-xy v) (aad-xy a)) fuzz)
                     (>= (distance (aad-xy v) (aad-xy b)) fuzz))
              (setq corners (cons (list v a b) corners))
            )
          )
        )
        (setq i (1+ i))
      )
    )
  )
  (reverse corners)
)

;; One pass over the selection. One entget per object (VERTEX walks still need their own).
(defun aad-scan (ss fuzz / i n en eg typ p1 p2 flag lines plines)
  (setq i 0
        n (sslength ss)
        lines '()
        plines '())
  (while (< i n)
    (setq en (ssname ss i)
          eg (entget en)
          typ (cdr (assoc 0 eg)))
    (cond
      ((= typ "LINE")
       (setq p1 (trans (cdr (assoc 10 eg)) 0 1)
             p2 (trans (cdr (assoc 11 eg)) 0 1))
       (if (and (< (abs (- (caddr (aad-3d p1)) (caddr (aad-3d p2)))) (* fuzz 10.0))
                (>= (distance (aad-xy p1) (aad-xy p2)) fuzz))
         (setq lines (cons (list p1 p2) lines))
       ))
      ((= typ "LWPOLYLINE")
       (setq plines (cons (aad-lw-verts eg en) plines)))
      ((= typ "POLYLINE")
       (setq flag (cdr (assoc 70 eg)))
       (if (and flag (zerop (logand flag (+ 8 16 64))))
         (setq plines (cons (aad-old-verts en) plines))
       ))
    )
    (setq i (1+ i))
  )
  (list (reverse lines) (reverse plines))
)


;; ---------- main command ----------

(defun c:AAD (/ *error* old-echo old-osna old-adec old-dlay ss filt fuzz
                scanned lines plines corners c v a b deg pta n-ok n-skip n-fail
                aad:doc aad:spc aad:clay aad:ts aad:sc aad:clr aad:placed aad:undo
                data items it pts i n)

  (defun *error* (msg)
    (if aad:undo
      (vl-catch-all-apply 'vla-endundomark (list aad:doc))
    )
    (if (and old-dlay (not (vl-catch-all-error-p old-dlay)))
      (vl-catch-all-apply 'setvar (list "DIMLAYER" old-dlay))
    )
    (if (numberp old-osna) (setvar "OSMODE" old-osna))
    (if (numberp old-adec) (setvar "DIMADEC" old-adec))
    (if (numberp old-echo) (setvar "CMDECHO" old-echo))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*QUIT*")))
      (princ (strcat (aad-gbk '(10 65 65 68 32 214 208 182 207 163 186)) msg))
    )
    (princ)
  )

  (setq old-echo (getvar "CMDECHO")
        old-osna (getvar "OSMODE")
        old-adec (getvar "DIMADEC")
        old-dlay (vl-catch-all-apply 'getvar '("DIMLAYER")))
  (setvar "CMDECHO" 0)
  (setvar "OSMODE" 0)
  (setvar "DIMADEC" 0)
  (if (and old-dlay (not (vl-catch-all-error-p old-dlay)))
    (vl-catch-all-apply 'setvar (list "DIMLAYER" "."))
  )

  (setq filt '((-4 . "<OR")
               (0 . "LINE")
               (0 . "LWPOLYLINE")
               (-4 . "<AND")
                 (0 . "POLYLINE")
                 (-4 . "<NOT")
                   (-4 . "&") (70 . 88)
                 (-4 . "NOT>")
               (-4 . "AND>")
               (-4 . "OR>")))
  (setq ss (ssget "_I" filt))
  (if (null ss)
    (progn
      (prompt (aad-gbk '(10 209 161 212 241 32 76 73 78 69 32 47 32 182 254 206 172 32 80 76 73 78 69 163 186)))
      (setq ss (ssget filt))
    )
  )

  (if (null ss)
    (prompt (aad-gbk '(10 206 180 209 161 212 241 182 212 207 243 161 163)))
    (progn
      (setq fuzz (aad-fuzz)
            n-ok 0
            n-skip 0
            n-fail 0
            aad:doc (vla-get-activedocument (vlax-get-acad-object))
            aad:spc (vla-get-block (vla-get-activelayout aad:doc))
            aad:clay (getvar "CLAYER")
            aad:ts (getvar "DIMTXT")
            aad:sc (getvar "DIMSCALE")
            aad:placed '()
            aad:undo nil)
      (if (or (null aad:ts) (<= aad:ts 0.0))
        (setq aad:ts 2.5)
      )
      (if (or (null aad:sc) (<= aad:sc 0.0))
        (setq aad:sc 1.0)
      )
      (setq aad:clr (max (* 2.0 aad:ts aad:sc) 1.0e-6)
            scanned (aad-scan ss fuzz)
            lines (car scanned)
            plines (cadr scanned)
            corners (aad-line-corners lines fuzz))
      (foreach data plines
        (foreach c (aad-pline-corners data fuzz)
          (setq corners (cons c corners))
        )
      )
      ;; Seed every in-range corner on the default in-sector point, then one
      ;; refine pass that can see the other corners (avoids packing later
      ;; corners into a worse gap than the all-bisector layout).
      (setq items '())
      (foreach c corners
        (setq v (car c)
              a (cadr c)
              b (caddr c)
              deg (aad-deg (aad-included v a b fuzz)))
        (cond
          ((null deg)
           (setq n-skip (1+ n-skip)))
          ((aad-in-range deg)
           (setq aad:placed '()
                 pta (aad-pick-pt v a b))
           (if pta
             (setq items (cons (list v a b pta) items))
             (setq n-fail (1+ n-fail))
           ))
          (t (setq n-skip (1+ n-skip)))
        )
      )
      (setq items (reverse items)
            pts '())
      (foreach it items
        (setq pts (cons (nth 3 it) pts))
      )
      (setq pts (reverse pts)
            i 0
            n (length items))
      (while (< i n)
        (setq it (nth i items)
              aad:placed (aad-omit pts i)
              pta (aad-pick-pt (car it) (cadr it) (caddr it)))
        (if pta
          (setq pts (aad-repl pts i pta))
        )
        (setq i (1+ i))
      )
      (vla-startundomark aad:doc)
      (setq aad:undo T
            i 0)
      (foreach it items
        (setq pta (nth i pts)
              i (1+ i))
        (if (and pta (aad-add-dim (car it) (cadr it) (caddr it) pta))
          (setq n-ok (1+ n-ok))
          (setq n-fail (1+ n-fail))
        )
      )
      (vla-endundomark aad:doc)
      (setq aad:undo nil)
      (prompt
        (strcat (aad-gbk '(10 65 65 68 32 205 234 179 201 161 163 183 251 186 207 32 57 48 161 227 161 171 49 55 52 161 227 32 178 162 210 209 177 234 215 162 163 186))
                (itoa n-ok)
                (aad-gbk '(32 180 166 163 187 197 197 179 253 187 242 206 222 183 168 188 198 203 227 163 186))
                (itoa n-skip)
                (aad-gbk '(32 180 166 163 187 201 250 179 201 202 167 176 220 163 186))
                (itoa n-fail)
                (aad-gbk '(32 180 166 161 163))))
      (if (> (length lines) 0)
        (prompt (strcat (aad-gbk '(10 76 73 78 69 32)) (itoa (length lines)) (aad-gbk '(32 204 245 163 172 185 178 182 203 181 227 215 233 186 207 210 209 188 236 178 233 161 163))))
      )
      (if (> (length plines) 0)
        (prompt (strcat (aad-gbk '(10 80 76 73 78 69 32)) (itoa (length plines)) (aad-gbk '(32 204 245 163 172 210 209 177 233 192 250 182 165 181 227 161 163))))
      )
    )
  )

  (if (and old-dlay (not (vl-catch-all-error-p old-dlay)))
    (vl-catch-all-apply 'setvar (list "DIMLAYER" old-dlay))
  )
  (setvar "OSMODE" old-osna)
  (setvar "DIMADEC" old-adec)
  (setvar "CMDECHO" old-echo)
  (princ)
)

(princ (aad-gbk '(10 210 209 188 211 212 216 32 65 65 68 46 108 115 112 161 163 202 228 200 235 32 65 65 68 163 172 209 161 212 241 32 76 73 78 69 32 47 32 182 254 206 172 32 80 76 73 78 69 163 172 187 216 179 181 161 163)))
(princ)
