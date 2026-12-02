;; aad-core.lsp
;; Version: 1.2  (2026-12-02)
;; GstarCAD 2017 / AutoCAD compatible AutoLISP
;; Shared constants, prompts helper, geometry, ssget/scan, and corner
;; collection. Single source of truth for what counts as a corner.
;; Loaded by AAD.lsp. Safe to load more than once. Do not load AAD.lsp.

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

;; ssget filter: LINE, LWPOLYLINE, and non-3D / mesh / polyface POLYLINE
(setq *aad-ss-filt*
      '((-4 . "<OR")
        (0 . "LINE")
        (0 . "LWPOLYLINE")
        (-4 . "<AND")
          (0 . "POLYLINE")
          (-4 . "<NOT")
            (-4 . "&") (70 . 88)
          (-4 . "NOT>")
        (-4 . "AND>")
        (-4 . "OR>"))
)

;; Implied selection, else prompt and ssget. Returns the set or nil.
(defun aad-get-ss (/ ss)
  (setq ss (ssget "_I" *aad-ss-filt*))
  (if (null ss)
    (progn
      (prompt (aad-gbk '(10 209 161 212 241 32 76 73 78 69 32 47 32 182 254 206 172 32 80 76 73 78 69 163 186)))
      (setq ss (ssget *aad-ss-filt*))
    )
  )
  ss
)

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


;; ---------- LINE + PLINE ----------

;; Bucket key for a UCS point. cell is the endpoint fuzz.
(defun aad-pkey (p cell)
  (strcat (itoa (fix (/ (car (aad-xy p)) cell)))
          ","
          (itoa (fix (/ (cadr (aad-xy p)) cell))))
)

(defun aad-pmap-add (pmap key rec / old)
  (setq old (assoc key pmap))
  (if old
    (subst (cons key (cons rec (cdr old))) old pmap)
    (cons (cons key (list rec)) pmap)
  )
)

(defun aad-pmap-near (pmap p cell / ix iy dx dy recs out rec)
  (setq ix (fix (/ (car (aad-xy p)) cell))
        iy (fix (/ (cadr (aad-xy p)) cell))
        out '())
  (foreach dx '(-1 0 1)
    (foreach dy '(-1 0 1)
      (setq recs (cdr (assoc (strcat (itoa (+ ix dx)) "," (itoa (+ iy dy))) pmap)))
      (foreach rec recs
        (setq out (cons rec out))
      )
    )
  )
  out
)

;; data = (closed ((pt bulge) ...)). Return ((pt (adj ...)) ...)
;; Open start/end: one adjacent segment; intermediate or closed: up to two.
;; Incoming bulge is on the previous vertex; outgoing bulge is on the current.
(defun aad-pline-adjs (data fuzz / closed verts n i prev cur nxt pt adjs recs)
  (setq closed (car data)
        verts (cadr data)
        n (length verts)
        recs '())
  (setq i 0)
  (while (< i n)
    (setq cur (nth i verts)
          pt (car cur)
          adjs '())
    (if (or closed (> i 0))
      (progn
        (setq prev (nth (rem (+ i n -1) n) verts))
        (if (and (< (abs (cadr prev)) 1.0e-10)
                 (>= (distance (aad-xy pt) (aad-xy (car prev))) fuzz))
          (setq adjs (cons (car prev) adjs))
        )
      )
    )
    (if (or closed (< i (1- n)))
      (progn
        (setq nxt (nth (rem (+ i 1 n) n) verts))
        (if (and (< (abs (cadr cur)) 1.0e-10)
                 (>= (distance (aad-xy pt) (aad-xy (car nxt))) fuzz))
          (setq adjs (cons (car nxt) adjs))
        )
      )
    )
    (if adjs
      (setq recs (cons (list pt adjs) recs))
    )
    (setq i (1+ i))
  )
  recs
)

(defun aad-cell (fuzz)
  (if (< fuzz 1.0e-12)
    1.0e-12
    fuzz
  )
)

(defun aad-pline-map (plines fuzz cell / pmap data rec)
  (setq pmap '())
  (foreach data plines
    (foreach rec (aad-pline-adjs data fuzz)
      (setq pmap (aad-pmap-add pmap (aad-pkey (car rec) cell) rec))
    )
  )
  pmap
)

;; Pair a LINE endpoint with each adjacent straight PLINE segment at a
;; shared vertex. Skip a pair if the LINE coincides with that edge.
(defun aad-line-pline-corners (lines plines fuzz / cell pmap corners li p1 p2 pair ep other rec adj)
  (setq cell (aad-cell fuzz)
        pmap (aad-pline-map plines fuzz cell)
        corners '())
  (foreach li lines
    (setq p1 (car li)
          p2 (cadr li))
    (foreach pair (list (list p1 p2) (list p2 p1))
      (setq ep (car pair)
            other (cadr pair))
      (foreach rec (aad-pmap-near pmap ep cell)
        (if (aad-pt= ep (car rec) fuzz)
          (foreach adj (cadr rec)
            (if (not (aad-pt= other adj fuzz))
              (setq corners (cons (list ep other adj) corners))
            )
          )
        )
      )
    )
  )
  corners
)

;; Collect every corner in the same order as AAD 1.1:
;; LINE-LINE, then 2D PLINE vertices, then LINE-PLINE shared endpoints.
;; Return (lines plines corners). Each corner is (v a b) in UCS.
(defun aad-collect (ss fuzz / scanned lines plines corners data c)
  (setq scanned (aad-scan ss fuzz)
        lines (car scanned)
        plines (cadr scanned)
        corners (aad-line-corners lines fuzz))
  (foreach data plines
    (foreach c (aad-pline-corners data fuzz)
      (setq corners (cons c corners))
    )
  )
  (foreach c (aad-line-pline-corners lines plines fuzz)
    (setq corners (cons c corners))
  )
  (list lines plines corners)
)

(princ)
