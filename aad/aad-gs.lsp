;; aad-gs.lsp
;; Version: 1.4  (2026-12-08)
;; GstarCAD 2017 / AutoCAD compatible AutoLISP
;; Commands: AADGS, AADGSTJ
;; Water-supply centerline attributes, labels, and a quantity table.
;; Loaded by AAD.lsp after aad-core.lsp, aad-stat.lsp, and aad-bg.lsp.
;; Safe to load more than once. Do not load AAD.lsp from this file.
;;
;; AADGS
;;   Objects   LINE, 2D PLINE (same filter as AAD: aad-get-ss)
;;   Input     one material for the whole selection: Q, G, or PE
;;             (any ASCII case, stored uppercase); one nominal diameter
;;             (positive number; 300 is shown as DN300); text height
;;             (Enter keeps TEXTSIZE, or 2.5 when that is not positive)
;;   Storage   XDATA app "AADGS" on the centerline:
;;               1000 material, 1040 diameter, 1000 label handle
;;             XDATA on the TEXT label:
;;               1000 "LBL", 1000 centerline handle
;;             Handles are group-5 strings. They survive save/reload.
;;             No reactors. A copied centerline keeps the material and
;;             diameter; its handle does not match the original label,
;;             so the next AADGS draws a new label. Deleting the
;;             centerline does not delete the label.
;;   Label     "Q-DN300" (material, hyphen, DN, diameter). Up to 4
;;             decimal places, trailing zeros removed.
;;   Place     geometric midpoint along XY length (half the path,
;;             vertex order). Tangent there, then folded into
;;             (-pi/2, pi/2] so the text is not upside down; a vertical
;;             label reads upward. Offset is the text "up" direction
;;             (folded angle + pi/2) by 0.8 * height, then shifted back
;;             by half the text width so the label is centered.
;;             Horizontal pipes therefore keep the label on the same
;;             side of the line regardless of digitizing direction.
;;             Z of the insertion is the segment start Z; length ignores Z.
;;   Repeat    updates XDATA and moves the previous label for that
;;             entity. Does not stack a second TEXT.
;;   Layer     AAD-GS (created if missing, ACI 4). Never CLAYER.
;;             A locked AAD-GS aborts the command. A locked centerline
;;             layer skips that entity. A frozen or off AAD-GS still
;;             receives the text; the command says so.
;;
;; AADGSTJ
;;   Reads     AADGS XDATA from the selection. Entities without a valid
;;             material and diameter are skipped, not drawn.
;;   Length    planar XY only. Straight: XY distance. Bulge: same arc
;;             length as aad-bg-seglen (theta = 4*atan(bulge),
;;             L = chord * |theta| / (2 * |sin(theta/2)|)).
;;             Short segments are kept (not dropped by endpoint fuzz).
;;   Units     one prompt, same as AADBG. Millimeters: divide by 1000.
;;             Nominal diameter is not scaled. Length is meters, 3 decimals.
;;   Rows      one row per label string (material + diameter). Order is
;;             material (G, PE, Q) then diameter ascending.
;;             Columns: index, label, length, note. The label column is
;;             the full string (Q-DN300), not the material alone.
;;             The note column is empty. A total row sums the unrounded
;;             meter lengths.
;;   Table     ActiveX AddTable on the current layer, else LINE + TEXT.
;;             Text height follows AADTJ (aad-table-th), not the AADGS height.
;;             One undo mark.
;;
;; Later: a dialog, and deleting the label when the centerline is erased,
;; are not in this command.

(vl-load-com)


;; ---------- numbers ----------

;; Nominal diameter as shown after DN. Whole values have no decimal point.
;; Above 200000 the *10000 rounding does not fit a 32-bit fix; those
;; diameters are shown as a rounded integer.
(defun aad-gs-dn-txt (dn / n whole frac s)
  (cond
    ((or (not (numberp dn)) (<= dn 0.0)) "0")
    ((> dn 200000.0) (itoa (fix (+ dn 0.5))))
    (t
     (setq n (fix (+ (* dn 10000.0) 0.5))
           whole (/ n 10000)
           frac (rem n 10000)
           s (itoa frac))
     (while (< (strlen s) 4)
       (setq s (strcat "0" s))
     )
     (while (and (> (strlen s) 0) (= (substr s (strlen s) 1) "0"))
       (setq s (substr s 1 (1- (strlen s))))
     )
     (if (= s "")
       (itoa whole)
       (strcat (itoa whole) "." s)
     ))
  )
)

(defun aad-gs-label (mat dn)
  (strcat mat "-DN" (aad-gs-dn-txt dn))
)


;; ---------- path geometry ----------

;; Same arc length as aad-bg-seglen. Bulge 0 (or a tiny bulge) is the XY chord.
(defun aad-gs-seglen (p q b / c th s)
  (setq c (distance (aad-xy p) (aad-xy q)))
  (if (or (null b) (< (abs b) 1.0e-10) (< c 1.0e-12))
    c
    (progn
      (setq th (* 4.0 (atan b))
            s (sin (* 0.5 th)))
      (if (< (abs s) 1.0e-12)
        c
        (/ (* c (abs th)) (* 2.0 (abs s)))
      )
    )
  )
)

;; Point and tangent (UCS radians, path direction) at fraction f of p->q.
;; Positive bulge is counterclockwise from p to q (DXF). A semicircle with
;; bulge -1 from (0,0) to (2,0) passes through (1,1); bulge +1 through (1,-1).
(defun aad-gs-at (p q b f / c dx dy th s r hmid lx ly mx my cx cy ang0 ang)
  (setq p (aad-xy p)
        q (aad-xy q)
        dx (- (car q) (car p))
        dy (- (cadr q) (cadr p))
        c (distance p q))
  (if (or (< c 1.0e-12) (null b) (< (abs b) 1.0e-10))
    (list
      (list (+ (car p) (* f dx)) (+ (cadr p) (* f dy)))
      (if (< c 1.0e-12) 0.0 (atan dy dx)))
    (progn
      (setq th (* 4.0 (atan b))
            s (sin (* 0.5 th)))
      (if (< (abs s) 1.0e-12)
        (list
          (list (+ (car p) (* f dx)) (+ (cadr p) (* f dy)))
          (atan dy dx))
        (progn
          (setq r (/ c (* 2.0 s))
                hmid (* r (cos (* 0.5 th)))
                lx (/ (- dy) c)
                ly (/ dx c)
                mx (* 0.5 (+ (car p) (car q)))
                my (* 0.5 (+ (cadr p) (cadr q)))
                cx (+ mx (* hmid lx))
                cy (+ my (* hmid ly))
                ang0 (atan (- (cadr p) cy) (- (car p) cx))
                ang (+ ang0 (* th f)))
          (list
            (list (+ cx (* (abs r) (cos ang)))
                  (+ cy (* (abs r) (sin ang))))
            (+ ang (if (>= th 0.0) (* 0.5 pi) (* -0.5 pi))))
        )
      )
    )
  )
)

;; data = (closed ((pt bulge) ...)) from aad-lw-verts / aad-old-verts.
;; Segment = (p1 p2 bulge). Closed: last bulge is the closing segment.
(defun aad-gs-segs (data / closed verts segs first prev cur)
  (setq closed (car data)
        verts (cadr data)
        segs '())
  (if verts
    (setq first (car verts)
          prev first
          verts (cdr verts))
  )
  (while verts
    (setq cur (car verts)
          segs (cons (list (car prev) (car cur) (cadr prev)) segs)
          prev cur
          verts (cdr verts))
  )
  (if (and closed first prev (not (eq prev first)))
    (setq segs (cons (list (car prev) (car first) (cadr prev)) segs))
  )
  (reverse segs)
)

(defun aad-gs-sumlen (segs / n s)
  (setq n 0.0)
  (foreach s segs
    (setq n (+ n (aad-gs-seglen (car s) (cadr s) (caddr s))))
  )
  n
)

;; (ucsPoint tangent). Midpoint is half the XY length. A zero-length
;; path uses the first point and angle 0.
(defun aad-gs-mid (segs / total target acc s len f at tail z pt)
  (cond
    ((null segs) nil)
    (t
     (setq total (aad-gs-sumlen segs)
           tail (last segs)
           target (* 0.5 total)
           acc 0.0
           pt nil)
     (if (<= total 1.0e-12)
       (list (aad-3d (car (car segs))) 0.0)
       (progn
         (foreach s segs
           (if (null pt)
             (progn
               (setq len (aad-gs-seglen (car s) (cadr s) (caddr s)))
               (if (or (>= (+ acc len) (- target 1.0e-8)) (eq s tail))
                 (progn
                   (setq f (if (< len 1.0e-12)
                             0.0
                             (/ (- target acc) len)))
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
       ))
    )
  )
)

(defun aad-gs-ent-segs (en / eg typ flag p1 p2)
  (setq eg (entget en)
        typ (if eg (cdr (assoc 0 eg)) ""))
  (cond
    ((and (= typ "LINE") (assoc 10 eg) (assoc 11 eg))
     (setq p1 (trans (cdr (assoc 10 eg)) 0 1)
           p2 (trans (cdr (assoc 11 eg)) 0 1))
     (list (list p1 p2 0.0)))
    ((= typ "LWPOLYLINE")
     (aad-gs-segs (aad-lw-verts eg en)))
    ((= typ "POLYLINE")
     (setq flag (cdr (assoc 70 eg)))
     (if (and flag (zerop (logand flag (+ 8 16 64))))
       (aad-gs-segs (aad-old-verts en))
       nil
     ))
    (t nil)
  )
)

(defun aad-gs-ent-len (en / segs)
  (setq segs (aad-gs-ent-segs en))
  (if segs (aad-gs-sumlen segs) 0.0)
)

(defun aad-gs-to-m (len units)
  (if (= units "mm")
    (/ len 1000.0)
    len
  )
)

;; Fold a tangent into (-pi/2, pi/2] so TEXT reads upright.
(defun aad-gs-fold (a)
  (setq a (atan (sin a) (cos a)))
  (if (> a (/ pi 2.0))
    (setq a (- a pi))
  )
  (if (<= a (- (/ pi 2.0)))
    (setq a (+ a pi))
  )
  a
)

;; Distance from the TEXT insertion (left baseline) to the visual center,
;; along the baseline. textbox is in the text's own axes (rotation 0).
(defun aad-gs-tshift (str h / style box p1 p2)
  (setq style (vl-catch-all-apply 'getvar '("TEXTSTYLE")))
  (if (or (vl-catch-all-error-p style) (/= (type style) 'STR) (= style ""))
    (setq style "STANDARD")
  )
  (setq box (vl-catch-all-apply
              'textbox
              (list (list '(0 . "TEXT")
                          (cons 1 str)
                          (cons 7 style)
                          (cons 40 (float h))
                          '(41 . 1.0)
                          '(50 . 0.0)))))
  (cond
    ((or (vl-catch-all-error-p box)
         (not (listp box))
         (null (cadr box))
         (not (listp (car box)))
         (not (numberp (car (car box))))
         (not (numberp (car (cadr box)))))
     (* 0.5 (strlen str) h 0.7))
    (t
     (setq p1 (car box)
           p2 (cadr box))
     (* 0.5 (+ (car p1) (car p2))))
  )
)

;; mid is (ucsPoint tangent). Return (ucsInsertion foldedAngle).
(defun aad-gs-label-geom (mid h str / pt a gap sh ux uy)
  (setq pt (car mid)
        a (aad-gs-fold (cadr mid))
        gap (* 0.8 h)
        sh (aad-gs-tshift str h)
        ux (cos a)
        uy (sin a))
  (list
    (list (- (+ (car pt) (* (- (sin a)) gap)) (* sh ux))
          (- (+ (cadr pt) (* (cos a) gap)) (* sh uy))
          (caddr (aad-3d pt)))
    a)
)

(defun aad-gs-pt3 (p)
  (list (float (car p))
        (float (cadr p))
        (float (if (and (listp p) (numberp (caddr p))) (caddr p) 0.0)))
)

(defun aad-gs-to-wcs (p / r)
  (setq r (vl-catch-all-apply 'trans (list (aad-3d p) 1 0)))
  (if (or (vl-catch-all-error-p r) (not (listp r)) (null (cadr r)))
    (aad-gs-pt3 p)
    (aad-gs-pt3 r)
  )
)

;; Folded UCS angle -> TEXT group 50 in WCS (no group 210, same as AADBG).
(defun aad-gs-wang (a / v)
  (setq v (vl-catch-all-apply
            'trans
            (list (list (cos a) (sin a) 0.0) 1 0 T)))
  (if (or (vl-catch-all-error-p v)
          (not (listp v))
          (null (cadr v))
          (< (distance '(0.0 0.0) (list (car v) (cadr v))) 1.0e-12))
    (+ a (aad-bg-ucs-rot))
    (angle '(0.0 0.0) (list (float (car v)) (float (cadr v))))
  )
)


;; ---------- XDATA ----------

(defun aad-gs-reg ()
  (vl-catch-all-apply 'regapp (list "AADGS"))
  T
)

(defun aad-gs-entmod (eg / r en)
  (setq r (vl-catch-all-apply 'entmod (list eg)))
  (if (or (vl-catch-all-error-p r) (null r))
    nil
    (progn
      (setq en (cdr (assoc -1 eg)))
      (if en (vl-catch-all-apply 'entupd (list en)))
      r
    )
  )
)

(defun aad-gs-get-xd (en / eg x)
  (aad-gs-reg)
  (setq eg (vl-catch-all-apply 'entget (list en '("AADGS"))))
  (if (or (vl-catch-all-error-p eg) (not (listp eg)))
    nil
    (progn
      (setq x (assoc -3 eg))
      (if x
        (cdr (assoc "AADGS" (cdr x)))
        nil
      )
    )
  )
)

(defun aad-gs-set-xd (en items / eg xd)
  (aad-gs-reg)
  (setq eg (vl-catch-all-apply 'entget (list en '("AADGS"))))
  (if (or (vl-catch-all-error-p eg) (not (listp eg)))
    nil
    (progn
      (setq xd (list -3 (cons "AADGS" items)))
      (if (assoc -3 eg)
        (setq eg (subst xd (assoc -3 eg) eg))
        (setq eg (append eg (list xd)))
      )
      (if (aad-gs-entmod eg) T nil)
    )
  )
)

;; (material diameter handle) or nil. Handle may be "".
(defun aad-gs-as-pipe (xd / mat dn hdl p)
  (setq mat nil
        dn nil
        hdl nil)
  (foreach p xd
    (cond
      ((and (listp p) (= (car p) 1000) (= (type (cdr p)) 'STR))
       (if (null mat)
         (setq mat (cdr p))
         (if (null hdl) (setq hdl (cdr p)))
       ))
      ((and (listp p) (= (car p) 1040) (numberp (cdr p)) (null dn))
       (setq dn (cdr p)))
    )
  )
  (if (and mat (member mat '("Q" "G" "PE")) (numberp dn) (> dn 0.0))
    (list mat dn (if (and hdl (= (type hdl) 'STR)) hdl ""))
    nil
  )
)

(defun aad-gs-label-owner (xd / n s own p)
  (setq n 0
        s nil
        own nil)
  (foreach p xd
    (if (and (listp p) (= (car p) 1000) (= (type (cdr p)) 'STR))
      (progn
        (if (= n 0) (setq s (cdr p)))
        (if (= n 1) (setq own (cdr p)))
        (setq n (1+ n))
      )
    )
  )
  (if (and (= s "LBL") own (= (type own) 'STR) (/= own ""))
    own
    nil
  )
)

(defun aad-gs-handle (en / eg h)
  (setq eg (vl-catch-all-apply 'entget (list en))
        h nil)
  (if (and (not (vl-catch-all-error-p eg)) (listp eg))
    (setq h (cdr (assoc 5 eg)))
  )
  (if (and h (= (type h) 'STR))
    h
    ""
  )
)

(defun aad-gs-pipe-xd (mat dn hdl)
  (list (cons 1000 mat)
        (cons 1040 (float dn))
        (cons 1000 (if (and hdl (= (type hdl) 'STR)) hdl "")))
)

;; The previous label only if it is still our TEXT for this centerline.
(defun aad-gs-own-label (hdl owner / en eg own)
  (if (or (not (and hdl (= (type hdl) 'STR) (/= hdl "")))
          (not (and owner (= (type owner) 'STR) (/= owner ""))))
    nil
    (progn
      (setq en (vl-catch-all-apply 'handent (list hdl)))
      (if (or (vl-catch-all-error-p en) (null en) (/= (type en) 'ENAME))
        nil
        (progn
          (setq eg (vl-catch-all-apply 'entget (list en)))
          (if (or (vl-catch-all-error-p eg)
                  (not (listp eg))
                  (/= (cdr (assoc 0 eg)) "TEXT"))
            nil
            (progn
              (setq own (aad-gs-label-owner (aad-gs-get-xd en)))
              (if (and own (= (strcase own) (strcase owner)))
                en
                nil
              )
            )
          )
        )
      )
    )
  )
)


;; ---------- layer and text ----------

(defun aad-gs-make-layer (name / e)
  (setq e (aad-bg-entmake
            (list '(0 . "LAYER")
                  '(100 . "AcDbSymbolTableRecord")
                  '(100 . "AcDbLayerTableRecord")
                  (cons 2 name)
                  '(70 . 0)
                  '(62 . 4)
                  '(6 . "Continuous"))))
  (if (null e)
    (setq e (aad-bg-entmake
              (list '(0 . "LAYER")
                    '(100 . "AcDbSymbolTableRecord")
                    '(100 . "AcDbLayerTableRecord")
                    (cons 2 name)
                    '(70 . 0)
                    '(62 . 4))))
  )
  (if (null e)
    (aad-bg-entmake
      (list '(0 . "LAYER")
            (cons 2 name)
            '(70 . 0)
            '(62 . 4)))
  )
  (tblsearch "LAYER" name)
)

;; nil, the symbol locked, or the layer's real name.
(defun aad-gs-ensure-layer (/ rec)
  (setq rec (tblsearch "LAYER" "AAD-GS"))
  (if (null rec)
    (setq rec (aad-gs-make-layer "AAD-GS"))
  )
  (cond
    ((or (null rec) (null (assoc 2 rec))) nil)
    ((aad-gs-locked rec) 'locked)
    (t (cdr (assoc 2 rec)))
  )
)

(defun aad-gs-locked (rec / f)
  (setq f (cdr (assoc 70 rec)))
  (and f (/= 0 (logand f 4)))
)

(defun aad-gs-hidden (rec / f c)
  (setq f (if rec (cdr (assoc 70 rec)) nil)
        c (if rec (cdr (assoc 62 rec)) nil))
  (or (and f (/= 0 (logand f 1)))
      (and c (< c 0)))
)

(defun aad-gs-elayer-locked (en / eg name rec)
  (setq eg (entget en)
        name (if eg (cdr (assoc 8 eg)) nil)
        rec (if name (tblsearch "LAYER" name) nil))
  (and rec (aad-gs-locked rec))
)

(defun aad-gs-drop (eg code / a)
  (setq a (assoc code eg))
  (while a
    (setq eg (vl-remove a eg)
          a (assoc code eg))
  )
  eg
)

(defun aad-gs-text-dxf (eg wp h str lay ang owner with-style / code style)
  (foreach code '(1 7 8 10 11 40 50 72 73 -3)
    (setq eg (aad-gs-drop eg code))
  )
  (setq eg (append
             eg
             (list (cons 8 lay)
                   (cons 10 (aad-gs-pt3 wp))
                   (cons 40 (float h))
                   (cons 1 str)
                   (cons 50 (float ang))
                   (cons 72 0)
                   (cons 73 0))))
  (if with-style
    (progn
      (setq style (vl-catch-all-apply 'getvar '("TEXTSTYLE")))
      (if (and (not (vl-catch-all-error-p style))
               (= (type style) 'STR)
               (/= style ""))
        (setq eg (append eg (list (cons 7 style))))
      )
    )
  )
  (append eg
          (list (list -3
                      (cons "AADGS"
                            (list (cons 1000 "LBL")
                                  (cons 1000 owner))))))
)

(defun aad-gs-mod-text (en wp h str lay ang owner / eg)
  (setq eg (vl-catch-all-apply 'entget (list en '("AADGS"))))
  (if (or (vl-catch-all-error-p eg) (not (listp eg)))
    nil
    (if (aad-gs-entmod (aad-gs-text-dxf eg wp h str lay ang owner T))
      en
      (if (aad-gs-entmod (aad-gs-text-dxf eg wp h str lay ang owner nil))
        en
        nil
      )
    )
  )
)

;; ActiveX text when entmake fails. Returns the ename, or nil.
(defun aad-gs-addtext (wp h str lay ang / doc spc obj en ok)
  (setq doc (vl-catch-all-apply
              'vla-get-activedocument
              (list (vlax-get-acad-object))))
  (if (vl-catch-all-error-p doc)
    nil
    (progn
      (setq spc (vl-catch-all-apply
                  'vla-get-block
                  (list (vla-get-activelayout doc))))
      (if (vl-catch-all-error-p spc)
        nil
        (progn
          (setq obj (vl-catch-all-apply
                      'vla-AddText
                      (list spc
                            str
                            (vlax-3d-point (aad-gs-pt3 wp))
                            (float h))))
          (if (vl-catch-all-error-p obj)
            nil
            (progn
              (vl-catch-all-apply 'vla-put-Rotation (list obj (float ang)))
              (setq ok (vl-catch-all-apply 'vla-put-Layer (list obj lay)))
              (setq en (vl-catch-all-apply 'vlax-vla-object->ename (list obj)))
              (if (or (vl-catch-all-error-p ok) (vl-catch-all-error-p en) (null en))
                (progn
                  (vl-catch-all-apply 'vla-Delete (list obj))
                  nil
                )
                en
              )
            )
          )
        )
      )
    )
  )
)

(defun aad-gs-new-text (wp h str lay ang owner / en)
  (setq en (aad-bg-entmake-text wp h str lay ang))
  (if (null en)
    (setq en (aad-gs-addtext wp h str lay ang))
  )
  (if (and en (aad-gs-set-xd en (list (cons 1000 "LBL") (cons 1000 owner))))
    en
    (progn
      (if en (vl-catch-all-apply 'entdel (list en)))
      nil
    )
  )
)

;; 'ok = attributes and label. 'attr = attributes only. nil = nothing written.
(defun aad-gs-apply (en mat dn h lay / owner info old hdl str segs geom lab wp wang)
  (if (or (null en) (aad-gs-elayer-locked en))
    nil
    (progn
      (setq owner (aad-gs-handle en)
            info (aad-gs-as-pipe (aad-gs-get-xd en))
            old (if info (aad-gs-own-label (caddr info) owner) nil)
            hdl (if old (aad-gs-handle old) "")
            str (aad-gs-label mat dn))
      (if (or (= owner "")
              (null (aad-gs-set-xd en (aad-gs-pipe-xd mat dn hdl))))
        nil
        (progn
          (setq segs (aad-gs-ent-segs en)
                geom (if segs (aad-gs-mid segs) nil)
                lab nil)
          (if geom
            (progn
              (setq geom (aad-gs-label-geom geom h str)
                    wp (aad-gs-to-wcs (car geom))
                    wang (aad-gs-wang (cadr geom)))
              (if old
                (setq lab (aad-gs-mod-text old wp h str lay wang owner))
                (setq lab (aad-gs-new-text wp h str lay wang owner))
              )
            )
          )
          (cond
            ((null lab) 'attr)
            ((and old (eq lab old)) 'ok)
            ((aad-gs-set-xd en (aad-gs-pipe-xd mat dn (aad-gs-handle lab)))
             'ok)
            (t
             (if (null old)
               (vl-catch-all-apply 'entdel (list lab))
             )
             'attr)
          )
        )
      )
    )
  )
)


;; ---------- prompts ----------

(defun aad-gs-ask-mat (/ raw s done)
  (setq done nil
        s nil)
  (while (null done)
    (setq raw (getstring
                (aad-gbk '(10 185 220 178 196 32 91 81 47 71 47 80 69 93 163 186))))
    (cond
      ((null raw)
       (setq done T
             s nil))
      (t
       (setq raw (aad-bg-trim raw))
       (cond
         ((and (/= raw "") (aad-bg-ascii-p raw))
          (setq raw (strcase raw))
          (if (member raw '("Q" "G" "PE"))
            (setq s raw
                  done T)
            (prompt (aad-gbk '(10 199 235 202 228 200 235 32 81 161 162 71 32 187 242 32 80 69 161 163)))
          ))
         (t
          (prompt (aad-gbk '(10 199 235 202 228 200 235 32 81 161 162 71 32 187 242 32 80 69 161 163))))
       ))
    )
  )
  s
)

(defun aad-gs-ask-dn (/ v done)
  (setq done nil
        v nil)
  (while (null done)
    (setq v (getreal
              (aad-gbk '(10 185 171 179 198 214 177 190 182 163 168 213 253 202 253 163 172 200 231 32 51 48 48 163 169 163 186))))
    (cond
      ((null v)
       (setq done T))
      ((<= v 0.0)
       (prompt (aad-gbk '(10 185 171 179 198 214 177 190 182 177 216 208 235 180 243 211 218 32 48 161 163)))
       (setq v nil))
      (t (setq done T))
    )
  )
  v
)

(defun aad-gs-fail (code)
  (cond
    ((= code "noss")
     (prompt (aad-gbk '(10 206 180 209 161 212 241 182 212 207 243 161 163))))
    ((= code "nomat")
     (prompt (aad-gbk '(10 206 180 202 228 200 235 185 220 178 196 161 163))))
    ((= code "nodn")
     (prompt (aad-gbk '(10 206 180 202 228 200 235 185 171 179 198 214 177 190 182 161 163))))
    ((= code "nolay")
     (prompt (aad-gbk '(10 206 222 183 168 180 180 189 168 205 188 178 227 32 65 65 68 45 71 83 163 172 206 180 177 234 215 162 161 163))))
    ((= code "locked")
     (prompt (aad-gbk '(10 205 188 178 227 32 65 65 68 45 71 83 32 210 209 203 248 182 168 163 172 206 180 177 234 215 162 161 163))))
    ((= code "nounits")
     (prompt (aad-gbk '(10 206 180 209 161 212 241 205 188 195 230 181 165 206 187 161 163))))
    ((= code "empty")
     (prompt (aad-gbk '(10 209 161 188 175 214 208 195 187 211 208 210 209 177 234 215 162 181 196 185 220 207 223 161 163))))
    ((= code "noip")
     (prompt (aad-gbk '(10 206 180 214 184 182 168 178 229 200 235 181 227 161 163))))
  )
)

(defun aad-gs-report (nwrite nok nfail hidden)
  (prompt
    (strcat
      (aad-gbk '(10 65 65 68 71 83 32 205 234 179 201 161 163 202 244 208 212 210 209 208 180 200 235 32))
      (itoa nwrite)
      (aad-gbk '(32 204 245 163 172 177 234 215 162 32))
      (itoa nok)
      (aad-gbk '(32 184 246 161 163))))
  (if (> nfail 0)
    (prompt
      (strcat
        (aad-gbk '(10 177 234 215 162 202 167 176 220 32))
        (itoa nfail)
        (aad-gbk '(32 184 246 161 163))))
  )
  (if (and hidden (> nok 0))
    (prompt (aad-gbk '(10 205 188 178 227 32 65 65 68 45 71 83 32 177 187 185 216 177 213 187 242 182 179 189 225 163 172 177 234 215 162 210 209 208 180 200 235 184 195 178 227 161 163)))
  )
)


;; ---------- quantity table ----------

;; rows are (label dn mat drawing-length).
(defun aad-gs-accum (rows label dn mat len / old)
  (setq old (assoc label rows))
  (if old
    (subst (list label (cadr old) (caddr old) (+ (cadddr old) len)) old rows)
    (cons (list label dn mat len) rows)
  )
)

(defun aad-gs-before (a b)
  (or (< (caddr a) (caddr b))
      (and (= (caddr a) (caddr b)) (< (cadr a) (cadr b))))
)

(defun aad-gs-ins (x lst)
  (cond
    ((null lst) (list x))
    ((aad-gs-before x (car lst)) (cons x lst))
    (t (cons (car lst) (aad-gs-ins x (cdr lst))))
  )
)

(defun aad-gs-sort (lst / out x)
  (setq out nil)
  (foreach x lst
    (setq out (aad-gs-ins x out))
  )
  out
)

;; Return (sorted skip-count). Lengths are still in drawing units.
(defun aad-gs-collect (ss / i n en info rows skip)
  (setq i 0
        n (sslength ss)
        rows nil
        skip 0)
  (while (< i n)
    (setq en (ssname ss i)
          info (aad-gs-as-pipe (aad-gs-get-xd en)))
    (if info
      (setq rows (aad-gs-accum
                   rows
                   (aad-gs-label (car info) (cadr info))
                   (cadr info)
                   (car info)
                   (aad-gs-ent-len en)))
      (setq skip (1+ skip))
    )
    (setq i (1+ i))
  )
  (list (aad-gs-sort rows) skip)
)

(defun aad-gs-widths (th)
  (list (* 6.0 th) (* 14.0 th) (* 12.0 th) (* 8.0 th))
)

(defun aad-gs-sumw (lst / s x)
  (setq s 0.0)
  (foreach x lst
    (setq s (+ s x))
  )
  s
)

;; Header, one row per type, then a total row. Length cells are meters, 3 decimals.
(defun aad-gs-rows (sorted units / out i total rec len)
  (setq out (list
              (list (aad-gbk '(208 242 186 197))
                    (aad-gbk '(185 220 178 196))
                    (aad-gbk '(179 164 182 200))
                    (aad-gbk '(177 184 215 162))))
        i 1
        total 0.0)
  (foreach rec sorted
    (setq len (aad-gs-to-m (cadddr rec) units)
          total (+ total len)
          out (append out (list (list (itoa i)
                                      (car rec)
                                      (aad-bg-fmt3 len)
                                      "")))
          i (1+ i))
  )
  (append out
          (list (list (aad-gbk '(186 207 188 198))
                      ""
                      (aad-bg-fmt3 total)
                      "")))
)

(defun aad-gs-cell (tbl r c str th)
  (or (aad-table-set tbl r c str th)
      (and (= str "") (aad-table-set tbl r c " " th)))
)

;; Native TABLE. One extra row so a title row can be skipped, same idea as AADTJ.
;; Returns the table object, or nil after deleting a partial table.
(defun aad-gs-ax (spc ipw rowdata th / need rowH ws tbl clay rows start i r c ok cell)
  (setq need (length rowdata)
        rowH (* 1.8 th)
        ws (aad-gs-widths th)
        clay (getvar "CLAYER")
        tbl (vl-catch-all-apply
              'vla-AddTable
              (list spc (vlax-3d-point ipw) (1+ need) 4 rowH (car ws))))
  (if (vl-catch-all-error-p tbl)
    (setq tbl (vl-catch-all-apply
                'vlax-invoke-method
                (list spc 'AddTable (vlax-3d-point ipw) (1+ need) 4 rowH (car ws))))
  )
  (if (vl-catch-all-error-p tbl)
    nil
    (progn
      (vl-catch-all-apply 'vla-put-Layer (list tbl clay))
      (vl-catch-all-apply 'vla-put-TitleSuppressed (list tbl :vlax-true))
      (vl-catch-all-apply 'vla-put-HeaderSuppressed (list tbl :vlax-true))
      (setq i 0)
      (foreach c ws
        (vl-catch-all-apply 'vla-SetColumnWidth (list tbl i c))
        (setq i (1+ i))
      )
      (setq rows (vl-catch-all-apply 'vla-get-Rows (list tbl)))
      (if (or (vl-catch-all-error-p rows)
              (null rows)
              (not (numberp rows))
              (< rows need))
        (progn
          (vl-catch-all-apply 'vla-Delete (list tbl))
          nil
        )
        (progn
          (setq start (max 0 (- rows need))
                i 0
                ok T)
          (if (> start 0)
            (aad-gs-cell tbl 0 0 (aad-gbk '(185 164 179 204 193 191)) th)
          )
          (foreach r rowdata
            (setq c 0)
            (vl-catch-all-apply 'vla-SetRowHeight (list tbl (+ start i) rowH))
            (foreach cell r
              (if (not (aad-gs-cell tbl (+ start i) c cell th))
                (setq ok nil)
              )
              (setq c (1+ c))
            )
            (setq i (1+ i))
          )
          (if ok
            (progn
              (vl-catch-all-apply 'vla-Update (list tbl))
              tbl
            )
            (progn
              (vl-catch-all-apply 'vla-Delete (list tbl))
              nil
            )
          )
        )
      )
    )
  )
)

(defun aad-gs-line (p1 p2 clay / a b r)
  (setq a (trans (aad-3d p1) 1 0)
        b (trans (aad-3d p2) 1 0)
        r (vl-catch-all-apply
            'entmake
            (list (list '(0 . "LINE")
                        (cons 8 clay)
                        (cons 10 (aad-gs-pt3 a))
                        (cons 11 (aad-gs-pt3 b))))))
  (and (not (vl-catch-all-error-p r)) r)
)

;; Horizontal in the current UCS. ang is already a WCS group-50 angle.
(defun aad-gs-plain-text (p h str lay ang / en)
  (if (or (null str) (= str ""))
    nil
    (progn
      (setq en (aad-bg-entmake-text (aad-gs-to-wcs p) h str lay ang))
      (if en
        en
        (aad-gs-addtext (aad-gs-to-wcs p) h str lay ang)
      )
    )
  )
)

;; LINE + TEXT grid. ipu is the UCS top-left. T if anything was created.
(defun aad-gs-fb (ipu rowdata th / clay ws rowH n wide high x0 y0 z0 ang i y x c w rec cell ok)
  (setq clay (getvar "CLAYER")
        ws (aad-gs-widths th)
        rowH (* 1.8 th)
        n (length rowdata)
        wide (aad-gs-sumw ws)
        high (* (float n) rowH)
        x0 (car ipu)
        y0 (cadr ipu)
        z0 (caddr (aad-3d ipu))
        ang (aad-bg-ucs-rot)
        ok 0
        i 0)
  (while (<= i n)
    (setq y (- y0 (* i rowH)))
    (if (aad-gs-line (list x0 y z0) (list (+ x0 wide) y z0) clay)
      (setq ok (1+ ok))
    )
    (setq i (1+ i))
  )
  (setq x x0)
  (if (aad-gs-line (list x y0 z0) (list x (- y0 high) z0) clay)
    (setq ok (1+ ok))
  )
  (foreach w ws
    (setq x (+ x w))
    (if (aad-gs-line (list x y0 z0) (list x (- y0 high) z0) clay)
      (setq ok (1+ ok))
    )
  )
  (setq i 0)
  (foreach rec rowdata
    (setq y (- y0 (* i rowH))
          x x0
          c 0)
    (foreach cell rec
      (if (aad-gs-plain-text
            (list (+ x (* 0.35 th)) (+ (- y rowH) (* 0.45 th)) z0)
            th cell clay ang)
        (setq ok (1+ ok))
      )
      (setq x (+ x (nth c ws))
            c (1+ c))
    )
    (setq i (1+ i))
  )
  (> ok 0)
)

(defun aad-gs-draw (ipu rowdata th / doc spc obj)
  (setq doc (vl-catch-all-apply
              'vla-get-activedocument
              (list (vlax-get-acad-object)))
        obj nil)
  (if (not (vl-catch-all-error-p doc))
    (progn
      (setq spc (vl-catch-all-apply
                  'vla-get-block
                  (list (vla-get-activelayout doc))))
      (if (not (vl-catch-all-error-p spc))
        (setq obj (vl-catch-all-apply
                    'aad-gs-ax
                    (list spc (aad-u2w ipu) rowdata th)))
      )
    )
  )
  (if (and obj (not (vl-catch-all-error-p obj)))
    T
    (aad-gs-fb ipu rowdata th)
  )
)

(defun aad-gs-tj-report (sorted units skip ok / total rec len)
  (setq total 0.0)
  (foreach rec sorted
    (setq total (+ total (aad-gs-to-m (cadddr rec) units)))
  )
  (prompt
    (strcat
      (aad-gbk '(10 65 65 68 71 83 84 74 32 205 234 179 201 161 163 185 178 32))
      (itoa (length sorted))
      (aad-gbk '(32 214 214 163 172 215 220 179 164 32))
      (aad-bg-fmt3 total)
      (aad-gbk '(32 195 215 161 163))))
  (foreach rec sorted
    (setq len (aad-gs-to-m (cadddr rec) units))
    (prompt (strcat "\n  " (car rec) "  " (aad-bg-fmt3 len)))
  )
  (if (> skip 0)
    (prompt
      (strcat
        (aad-gbk '(10 206 180 177 234 215 162 185 220 207 223 210 209 204 248 185 253 163 186))
        (itoa skip)
        (aad-gbk '(32 184 246 161 163))))
  )
  (if (null ok)
    (prompt (aad-gbk '(10 177 237 184 241 201 250 179 201 202 167 176 220 161 163)))
  )
)


;; ---------- commands ----------

(defun c:AADGS (/ *error* old-echo aadgs:undo aadgs:doc why ss mat dn h lay
                  rec hidden doc i n en tag nwrite nok nfail)

  (defun *error* (msg)
    (if aadgs:undo
      (vl-catch-all-apply 'vla-endundomark (list aadgs:doc))
    )
    (if (numberp old-echo) (setvar "CMDECHO" old-echo))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*QUIT*")))
      (princ (strcat (aad-gbk '(10 65 65 68 71 83 32 214 208 182 207 163 186)) msg))
    )
    (princ)
  )

  (setq old-echo (getvar "CMDECHO")
        aadgs:undo nil
        aadgs:doc nil
        why nil
        hidden nil
        nwrite 0
        nok 0
        nfail 0)
  (setvar "CMDECHO" 0)

  (setq ss (aad-get-ss))
  (if (null ss) (setq why "noss"))
  (if (null why)
    (progn
      (setq mat (aad-gs-ask-mat))
      (if (null mat) (setq why "nomat"))
    )
  )
  (if (null why)
    (progn
      (setq dn (aad-gs-ask-dn))
      (if (null dn) (setq why "nodn"))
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
          (setq aadgs:doc doc)
          (vl-catch-all-apply 'vla-startundomark (list doc))
          (setq aadgs:undo T)
        )
      )
      (setq lay (aad-gs-ensure-layer))
      (cond
        ((eq lay 'locked) (setq why "locked"))
        ((null lay) (setq why "nolay"))
        (t
         (setq rec (tblsearch "LAYER" lay)
               hidden (aad-gs-hidden rec)
               i 0
               n (sslength ss))
         (while (< i n)
           (setq en (ssname ss i)
                 tag (aad-gs-apply en mat dn h lay))
           (cond
             ((eq tag 'ok)
              (setq nwrite (1+ nwrite)
                    nok (1+ nok)))
             ((eq tag 'attr)
              (setq nwrite (1+ nwrite)
                    nfail (1+ nfail)))
             (t (setq nfail (1+ nfail)))
           )
           (setq i (1+ i))
         )
         (aad-gs-report nwrite nok nfail hidden)
         (setq why "ok"))
      )
      (if aadgs:undo
        (progn
          (vl-catch-all-apply 'vla-endundomark (list aadgs:doc))
          (setq aadgs:undo nil)
        )
      )
    )
  )

  (if (and why (/= why "ok"))
    (aad-gs-fail why)
  )
  (setvar "CMDECHO" old-echo)
  (princ)
)

(defun c:AADGSTJ (/ *error* old-echo aadgstj:undo aadgstj:doc why ss packed
                    sorted skip units ipu th rows doc ok)

  (defun *error* (msg)
    (if aadgstj:undo
      (vl-catch-all-apply 'vla-endundomark (list aadgstj:doc))
    )
    (if (numberp old-echo) (setvar "CMDECHO" old-echo))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*QUIT*")))
      (princ (strcat (aad-gbk '(10 65 65 68 71 83 84 74 32 214 208 182 207 163 186)) msg))
    )
    (princ)
  )

  (setq old-echo (getvar "CMDECHO")
        aadgstj:undo nil
        aadgstj:doc nil
        why nil
        ok nil)
  (setvar "CMDECHO" 0)

  (setq ss (aad-get-ss))
  (if (null ss)
    (setq why "noss")
  )
  (if (null why)
    (progn
      (aad-gs-reg)
      (setq packed (aad-gs-collect ss)
            sorted (car packed)
            skip (cadr packed))
      (if (null sorted) (setq why "empty"))
    )
  )
  (if (null why)
    (progn
      (setq units (aad-bg-get-units))
      (if (null units) (setq why "nounits"))
    )
  )
  (if (null why)
    (progn
      (setq ipu (getpoint
                  (aad-gbk '(10 214 184 182 168 177 237 184 241 178 229 200 235 181 227 163 186))))
      (if (null ipu) (setq why "noip"))
    )
  )
  (if (null why)
    (progn
      (setq doc (vl-catch-all-apply
                  'vla-get-activedocument
                  (list (vlax-get-acad-object))))
      (if (not (vl-catch-all-error-p doc))
        (progn
          (setq aadgstj:doc doc)
          (vl-catch-all-apply 'vla-startundomark (list doc))
          (setq aadgstj:undo T)
        )
      )
      (setq th (aad-table-th)
            rows (aad-gs-rows sorted units)
            ok (aad-gs-draw ipu rows th))
      (if aadgstj:undo
        (progn
          (vl-catch-all-apply 'vla-endundomark (list aadgstj:doc))
          (setq aadgstj:undo nil)
        )
      )
      (aad-gs-tj-report sorted units skip ok)
      (setq why "ok")
    )
  )

  (if (and why (/= why "ok"))
    (aad-gs-fail why)
  )
  (setvar "CMDECHO" old-echo)
  (princ)
)

(princ)
