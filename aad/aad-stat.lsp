;; aad-stat.lsp
;; Version: 1.3  (2026-12-04)
;; GstarCAD 2017 / AutoCAD compatible AutoLISP
;; Command: AADTJ
;; Count elbows from the same corners as AAD, classify by deflection
;; (180 minus included angle) to the nearest of 11.25, 22.5, 45, 90 deg
;; (tie goes to the larger type), and insert a quantity table.
;; Only included 90-174 deg (deflection 6-90) are counted.
;; Uses geometric angle, never rounded dim text.
;; Loaded by AAD.lsp. Safe to load more than once. Do not load AAD.lsp.

(vl-load-com)


;; Types in ascending order. Return index 0..3 (11.25, 22.5, 45, 90).
;; Nearest type wins; if equally close, the larger type wins.
(defun aad-elbow-class (defl / types typ i d best bi bd)
  (setq types '(11.25 22.5 45.0 90.0)
        typ (car types)
        best typ
        bi 0
        bd (abs (- defl typ))
        i 0)
  (foreach typ types
    (setq d (abs (- defl typ)))
    (if (or (< d bd)
            (and (equal d bd 1.0e-9) (> typ best)))
      (setq best typ
            bd d
            bi i)
    )
    (setq i (1+ i))
  )
  bi
)

;; Return (n11.25 n22.5 n45 n90 total skip). skip = out of range or uncomputable.
(defun aad-count-elbows (corners fuzz / n1 n2 n3 n4 nskip c deg typ)
  (setq n1 0 n2 0 n3 0 n4 0 nskip 0)
  (foreach c corners
    (setq deg (aad-deg (aad-included (car c) (cadr c) (caddr c) fuzz)))
    (cond
      ((null deg)
       (setq nskip (1+ nskip)))
      ((aad-in-range deg)
       (setq typ (aad-elbow-class (- 180.0 deg)))
       (cond
         ((= typ 0) (setq n1 (1+ n1)))
         ((= typ 1) (setq n2 (1+ n2)))
         ((= typ 2) (setq n3 (1+ n3)))
         (t (setq n4 (1+ n4)))
       ))
      (t (setq nskip (1+ nskip)))
    )
  )
  (list n1 n2 n3 n4 (+ n1 n2 n3 n4) nskip)
)

;; Table rows: header, four types, total. Each item is (label count-string).
(defun aad-tj-rows (counts)
  (list
    (list (aad-gbk '(185 230 184 241)) (aad-gbk '(202 253 193 191)))
    (list (aad-gbk '(49 49 46 50 53 161 227)) (itoa (nth 0 counts)))
    (list (aad-gbk '(50 50 46 53 161 227)) (itoa (nth 1 counts)))
    (list (aad-gbk '(52 53 161 227)) (itoa (nth 2 counts)))
    (list (aad-gbk '(57 48 161 227)) (itoa (nth 3 counts)))
    (list (aad-gbk '(186 207 188 198)) (itoa (nth 4 counts)))
  )
)

(defun aad-table-th (/ th dtxt dsc)
  (setq th (getvar "TEXTSIZE"))
  (if (or (null th) (<= th 0.0))
    (progn
      (setq dtxt (getvar "DIMTXT")
            dsc (getvar "DIMSCALE"))
      (if (or (null dtxt) (<= dtxt 0.0))
        (setq dtxt 2.5)
      )
      (if (or (null dsc) (<= dsc 0.0))
        (setq dsc 1.0)
      )
      (setq th (* dtxt dsc))
    )
  )
  (if (or (null th) (<= th 0.0))
    2.5
    th
  )
)

;; Set one cell. Return T if the text was written.
(defun aad-table-set (tbl row col str th / r)
  (setq r (vl-catch-all-apply 'vla-SetText (list tbl row col str)))
  (if (vl-catch-all-error-p r)
    (setq r (vl-catch-all-apply 'vlax-invoke-method (list tbl 'SetText row col str)))
  )
  (vl-catch-all-apply 'vla-SetCellTextHeight (list tbl row col th))
  (vl-catch-all-apply 'vla-SetCellAlignment (list tbl row col 5))
  (not (vl-catch-all-error-p r))
)

;; Prefer a native TABLE. Create 7 rows so a title row can be skipped.
;; After optional title/header suppress, fill the last 6 rows.
;; On failure, delete the partial table and return nil.
(defun aad-add-table-activex (spc ipw counts th / rowH col1 col2 tbl clay
                               rows start i rec ok r)
  (setq rowH (* 1.8 th)
        col1 (* 8.0 th)
        col2 (* 6.0 th)
        clay (getvar "CLAYER")
        tbl (vl-catch-all-apply
              'vla-AddTable
              (list spc (vlax-3d-point ipw) 7 2 rowH col1)))
  (if (vl-catch-all-error-p tbl)
    (setq tbl (vl-catch-all-apply
                'vlax-invoke-method
                (list spc 'AddTable (vlax-3d-point ipw) 7 2 rowH col1)))
  )
  (if (vl-catch-all-error-p tbl)
    nil
    (progn
      (vl-catch-all-apply 'vla-put-Layer (list tbl clay))
      (vl-catch-all-apply 'vla-put-TitleSuppressed (list tbl :vlax-true))
      (vl-catch-all-apply 'vla-put-HeaderSuppressed (list tbl :vlax-true))
      (vl-catch-all-apply 'vla-SetColumnWidth (list tbl 0 col1))
      (vl-catch-all-apply 'vla-SetColumnWidth (list tbl 1 col2))
      (setq rows (vl-catch-all-apply 'vla-get-Rows (list tbl)))
      (if (or (vl-catch-all-error-p rows) (null rows) (< rows 6))
        (progn
          (vl-catch-all-apply 'vla-Delete (list tbl))
          nil
        )
        (progn
          (setq start (max 0 (- rows 6))
                i 0
                ok T)
          (if (> start 0)
            (vl-catch-all-apply
              'vla-SetText
              (list tbl 0 0 (aad-gbk '(205 228 205 183 202 253 193 191))))
          )
          (foreach rec (aad-tj-rows counts)
            (setq r (+ start i))
            (vl-catch-all-apply 'vla-SetRowHeight (list tbl r rowH))
            (if (not (and (aad-table-set tbl r 0 (car rec) th)
                          (aad-table-set tbl r 1 (cadr rec) th)))
              (setq ok nil)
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

(defun aad-ent-line (p1 p2 clay / a b)
  (setq a (trans (aad-3d p1) 1 0)
        b (trans (aad-3d p2) 1 0))
  (not
    (null
      (entmake
        (list '(0 . "LINE")
              (cons 8 clay)
              (cons 10 a)
              (cons 11 b)))))
)

(defun aad-ent-text (p h str clay ang / wp)
  (setq wp (trans (aad-3d p) 1 0))
  (not
    (null
      (entmake
        (list '(0 . "TEXT")
              (cons 8 clay)
              (cons 10 wp)
              (cons 40 h)
              (cons 1 str)
              (cons 7 (getvar "TEXTSTYLE"))
              (cons 50 ang)
              (cons 210 (getvar "UCSZDIR"))))))
)

;; UCS X axis angle in degrees, for TEXT group 50.
(defun aad-ucs-ang (/ x)
  (setq x (getvar "UCSXDIR"))
  (* 180.0 (/ (angle '(0.0 0.0) (list (car x) (cadr x))) pi))
)

;; Visible table drawn with TEXT and LINE if AddTable is missing or fails.
;; ipu is the UCS insertion point (top-left). Return T if at least one
;; entity was created.
(defun aad-add-table-fallback (ipu counts th / clay rowH col1 col2 wide high
                                x0 y0 z0 i y rec ang n-ok)
  (setq clay (getvar "CLAYER")
        rowH (* 1.8 th)
        col1 (* 8.0 th)
        col2 (* 6.0 th)
        wide (+ col1 col2)
        high (* 6.0 rowH)
        x0 (car ipu)
        y0 (cadr ipu)
        z0 (caddr (aad-3d ipu))
        ang (aad-ucs-ang)
        n-ok 0
        i 0)
  (while (<= i 6)
    (setq y (- y0 (* i rowH)))
    (if (aad-ent-line (list x0 y z0) (list (+ x0 wide) y z0) clay)
      (setq n-ok (1+ n-ok))
    )
    (setq i (1+ i))
  )
  (if (aad-ent-line (list x0 y0 z0) (list x0 (- y0 high) z0) clay)
    (setq n-ok (1+ n-ok))
  )
  (if (aad-ent-line (list (+ x0 col1) y0 z0) (list (+ x0 col1) (- y0 high) z0) clay)
    (setq n-ok (1+ n-ok))
  )
  (if (aad-ent-line (list (+ x0 wide) y0 z0) (list (+ x0 wide) (- y0 high) z0) clay)
    (setq n-ok (1+ n-ok))
  )
  (setq i 0)
  (foreach rec (aad-tj-rows counts)
    (setq y (- y0 (* i rowH)))
    (if (aad-ent-text (list (+ x0 (* 0.35 th)) (+ (- y rowH) (* 0.45 th)) z0)
                      th (car rec) clay ang)
      (setq n-ok (1+ n-ok))
    )
    (if (aad-ent-text (list (+ x0 col1 (* 0.35 th)) (+ (- y rowH) (* 0.45 th)) z0)
                      th (cadr rec) clay ang)
      (setq n-ok (1+ n-ok))
    )
    (setq i (1+ i))
  )
  (> n-ok 0)
)

;; Insert a table at UCS point ipu. Try ActiveX first; fallback to TEXT+LINE.
(defun aad-insert-table (ipu counts th / doc spc obj)
  (setq doc (vl-catch-all-apply
              'vla-get-activedocument
              (list (vlax-get-acad-object)))
        obj nil)
  (if (not (vl-catch-all-error-p doc))
    (progn
      (setq spc (vl-catch-all-apply 'vla-get-block (list (vla-get-activelayout doc))))
      (if (not (vl-catch-all-error-p spc))
        (setq obj (vl-catch-all-apply
                    'aad-add-table-activex
                    (list spc (aad-u2w ipu) counts th)))
      )
    )
  )
  (if (and obj (not (vl-catch-all-error-p obj)))
    T
    (aad-add-table-fallback ipu counts th)
  )
)

(defun c:AADTJ (/ *error* old-echo old-osna ss fuzz data lines plines corners
                  counts nskip th ipu doc aadtj:undo aadtj:doc ok)

  (defun *error* (msg)
    (if aadtj:undo
      (vl-catch-all-apply 'vla-endundomark (list aadtj:doc))
    )
    (if (numberp old-osna) (setvar "OSMODE" old-osna))
    (if (numberp old-echo) (setvar "CMDECHO" old-echo))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*QUIT*")))
      (princ (strcat (aad-gbk '(10 65 65 68 84 74 32 214 208 182 207 163 186)) msg))
    )
    (princ)
  )

  (setq old-echo (getvar "CMDECHO")
        old-osna (getvar "OSMODE")
        aadtj:undo nil
        aadtj:doc nil)
  (setvar "CMDECHO" 0)
  ;; Leave OSMODE on so the user can snap the insertion point.

  (setq ss (aad-get-ss))

  (if (null ss)
    (prompt (aad-gbk '(10 206 180 209 161 212 241 182 212 207 243 161 163)))
    (progn
      (setq fuzz (aad-fuzz)
            data (aad-collect ss fuzz)
            lines (car data)
            plines (cadr data)
            corners (caddr data)
            counts (aad-count-elbows corners fuzz)
            nskip (nth 5 counts)
            th (aad-table-th))
      (setq ipu (getpoint (aad-gbk '(10 214 184 182 168 177 237 184 241 178 229 200 235 181 227 163 186))))
      (if (null ipu)
        (prompt (aad-gbk '(10 206 180 214 184 182 168 178 229 200 235 181 227 161 163)))
        (progn
          (setq doc (vl-catch-all-apply
                      'vla-get-activedocument
                      (list (vlax-get-acad-object))))
          (if (not (vl-catch-all-error-p doc))
            (progn
              (setq aadtj:doc doc)
              (vl-catch-all-apply 'vla-startundomark (list doc))
              (setq aadtj:undo T)
            )
          )
          (setq ok (aad-insert-table ipu counts th))
          (if aadtj:undo
            (progn
              (vl-catch-all-apply 'vla-endundomark (list aadtj:doc))
              (setq aadtj:undo nil)
            )
          )
          (if (null ok)
            (prompt (aad-gbk '(10 177 237 184 241 201 250 179 201 202 167 176 220 161 163)))
          )
        )
      )
      (prompt
        (strcat
          (aad-gbk '(10 65 65 68 84 74 32 205 234 179 201 161 163 205 228 205 183 202 253 193 191 163 186))
          (aad-gbk '(32 32 49 49 46 50 53 161 227 32)) (itoa (nth 0 counts))
          (aad-gbk '(32 32 50 50 46 53 161 227 32)) (itoa (nth 1 counts))
          (aad-gbk '(32 32 52 53 161 227 32)) (itoa (nth 2 counts))
          (aad-gbk '(32 32 57 48 161 227 32)) (itoa (nth 3 counts))
          (aad-gbk '(32 32 186 207 188 198 32)) (itoa (nth 4 counts))
          (aad-gbk '(161 163))))
      (if (> nskip 0)
        (prompt
          (strcat
            (aad-gbk '(10 197 197 179 253 187 242 206 222 183 168 188 198 203 227 163 186))
            (itoa nskip)
            (aad-gbk '(32 180 166 161 163))))
      )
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

  (setvar "OSMODE" old-osna)
  (setvar "CMDECHO" old-echo)
  (princ)
)

(princ)
