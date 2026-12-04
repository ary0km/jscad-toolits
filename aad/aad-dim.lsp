;; aad-dim.lsp
;; Version: 1.3  (2026-12-04)
;; GstarCAD 2017 / AutoCAD compatible AutoLISP
;; Command: AAD
;; On selected LINE and 2D PLINE objects, find corners
;; and add native angular dims for included angles 90-174 deg (inclusive).
;; Loaded by AAD.lsp. Safe to load more than once. Do not load AAD.lsp.
;;
;; Rules:
;;   Objects   LINE, 2D PLINE (LWPOLYLINE, and non-3D POLYLINE)
;;   Angle     included angle of the two rays from the vertex along the segments (0-180)
;;   Range     90-174 inclusive; exclude [0, 90) and (174, 180]
;;   Form      native angular dim (ActiveX AddDimAngular, else DIMANGULAR with vertex)
;;   PLINE     walk vertices; open: skip endpoints; closed: all vertices
;;            skip a corner if either adjacent segment has bulge (arc)
;;   LINE      pair selected lines that share exactly one endpoint; skip coincident lines
;;   LINE+PLINE  also pair a LINE endpoint with a PLINE vertex (same fuzz);
;;            at that vertex, dim the LINE against each adjacent straight segment
;;            (open start/end: one segment; intermediate or closed: up to two);
;;            skip a pair if the LINE coincides with that PLINE edge (two shared points);
;;            mid-segment intersections are not corners; skip bulge segments
;;   Layer     new dims go on the current layer (CLAYER)
;;   Place     dim arc stays inside the included-angle sector; nearby dims may use
;;            a different in-sector direction or radius so texts do not overlap
;;   Prec      0 decimal places for dims created this run (temp DIMADEC=0, DXF 179;
;;            restore the user's DIMADEC on exit; do not change the dim style)
;;   Run       pre-selected set, or select after typing AAD, then Enter to batch
;;
;; Later: duplicate-dimension detection (not in this version)

(vl-load-com)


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

;; ---------- main command ----------

(defun c:AAD (/ *error* old-echo old-osna old-adec old-dlay ss fuzz
                lines plines corners c v a b deg pta n-ok n-skip n-fail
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

  (setq ss (aad-get-ss))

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
            data (aad-collect ss fuzz)
            lines (car data)
            plines (cadr data)
            corners (caddr data))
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
      (if (and (> (length lines) 0) (> (length plines) 0))
        (prompt (aad-gbk '(10 76 73 78 69 32 211 235 32 80 76 73 78 69 32 185 178 182 203 181 227 210 209 188 236 178 233 161 163)))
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

(princ)
