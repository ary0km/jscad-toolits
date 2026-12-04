;; aad-bg.lsp
;; Version: 1.3  (2026-12-04)
;; GstarCAD 2017 / AutoCAD compatible AutoLISP
;; Command: AADBG
;; Elevation text along one connected chain of LINE and 2D PLINE.
;; Loaded by AAD.lsp. Safe to load more than once. Do not load AAD.lsp.
;;
;; Rules:
;;   Input     text height; start elevation in meters; slope in per-mille
;;             (3 means 3/1000); drawing units meters or millimeters
;;   Objects   LINE, 2D PLINE (LWPOLYLINE and non-3D POLYLINE), same
;;             endpoint fuzz as AAD 1.1 (aad-fuzz / aad-pt=)
;;   Chain     one simple path: exactly two degree-1 nodes, every other
;;             node degree 2, one component, no repeated edge.
;;             Branch, gap, cycle, or overlapping segment: prompt and stop.
;;   Length    2D only (XY of the current UCS). Z is ignored.
;;             Straight segment: XY distance.
;;             Bulge segment: arc length from that XY chord and the bulge,
;;             so a filleted polyline stays one chain.
;;   Units     millimeters: L_m = L_xy / 1000. meters: L_m = L_xy.
;;   Height    H = H0 - (i/1000) * L_m. Positive i drops along the path.
;;   Text      one TEXT per node (start, joints, end), 3 decimal places,
;;             meters, no suffix. Insertion is offset from the node by
;;             0.8 * text height, to the left of the travel direction.
;;             No DXF group 210: GstarCAD 2017 rejects UCSZDIR there
;;             ("DXF group incorrect (210)"). Point is WCS; group 50 is
;;             the UCS X axis so the text stays horizontal in the UCS.
;;   Layer     AAD-BG (created if missing, ACI 1). Never CLAYER.
;;   Start     pick nearer to one degree-1 end than to any other node.
;;
;; Later: branches, closed rings, and a dialog are not in this command.

(vl-load-com)


;; ---------- numbers and prompts ----------

;; Elevation text is always 3 decimal places. Avoid DIMZIN and 32-bit
;; fix overflow: values inside +/- 2e6 use integer rounding; outside
;; that, rtos with DIMZIN 0 and then pad to 3 places.
(defun aad-bg-force3 (s / i n dot left right)
  (setq s (if s s "")
        i 1
        n (strlen s)
        dot nil)
  (while (and (<= i n) (null dot))
    (if (= (substr s i 1) ".")
      (setq dot i)
      (setq i (1+ i))
    )
  )
  (if (null dot)
    (strcat s ".000")
    (progn
      (setq left (substr s 1 dot)
            right (substr s (1+ dot)))
      (while (< (strlen right) 3)
        (setq right (strcat right "0"))
      )
      (if (> (strlen right) 3)
        (setq right (substr right 1 3))
      )
      (strcat left right)
    )
  )
)

(defun aad-bg-rtos3 (x / old s)
  (setq old (getvar "DIMZIN"))
  (setvar "DIMZIN" 0)
  (setq s (vl-catch-all-apply 'rtos (list x 2 3)))
  (setvar "DIMZIN" old)
  (if (vl-catch-all-error-p s)
    "0.000"
    (aad-bg-force3 s)
  )
)

(defun aad-bg-fmt3 (x / neg ax n whole frac s)
  (cond
    ((not (numberp x)) "0.000")
    ((> (abs x) 2.0e6) (aad-bg-rtos3 x))
    (t
     (setq neg (< x 0.0)
           ax (abs x)
           n (fix (+ (* ax 1000.0) 0.500001)))
     (if (< n 0) (setq n 0))
     (if (= n 0) (setq neg nil))
     (setq whole (/ n 1000)
           frac (rem n 1000)
           s (itoa frac))
     (while (< (strlen s) 3)
       (setq s (strcat "0" s))
     )
     (strcat (if neg "-" "") (itoa whole) "." s))
  )
)

(defun aad-bg-trim (s / n)
  (while (and (> (strlen s) 0) (= (substr s 1 1) " "))
    (setq s (substr s 2))
  )
  (setq n (strlen s))
  (while (and (> n 0) (= (substr s n 1) " "))
    (setq s (substr s 1 (1- n))
          n (1- n))
  )
  s
)

;; True when every character is ASCII. Used so strcase is not applied
;; to a GBK string (a trail byte can sit in the a-z range).
(defun aad-bg-ascii-p (s / i n ok)
  (setq i 1
        n (strlen s)
        ok T)
  (while (and ok (<= i n))
    (if (> (ascii (substr s i 1)) 127)
      (setq ok nil)
    )
    (setq i (1+ i))
  )
  ok
)

;; Enter keeps TEXTSIZE, or 2.5 when TEXTSIZE is missing or not positive.
;; getreal cannot tell Enter from Esc; Esc here accepts the default,
;; and the next required prompt still cancels.
(defun aad-bg-get-h (/ def h done)
  (setq def (getvar "TEXTSIZE"))
  (if (or (null def) (<= def 0.0))
    (setq def 2.5)
  )
  (setq done nil)
  (while (null done)
    (setq h (getreal
              (strcat
                (aad-gbk '(10 206 196 215 214 184 223 182 200 32 60))
                (rtos def 2 4)
                (aad-gbk '(62 163 186)))))
    (cond
      ((null h)
       (setq h def
             done T))
      ((<= h 0.0)
       (prompt (aad-gbk '(10 206 196 215 214 184 223 182 200 177 216 208 235 180 243 211 218 32 48 161 163))))
      (t (setq done T))
    )
  )
  h
)

;; Returns "m", "mm", or nil if cancelled.
(defun aad-bg-get-units (/ raw s u done)
  (setq done nil
        u nil)
  (while (null done)
    (setq raw (getstring
                (aad-gbk '(10 205 188 195 230 181 165 206 187 32 91 195 215 40 109 41 47 186 193 195 215 40 109 109 41 93 32 60 109 62 163 186))))
    (cond
      ((null raw)
       (setq done T
             u nil))
      (t
       (setq raw (aad-bg-trim raw))
       (cond
         ((= raw "")
          (setq u "m"
                done T))
         ((= raw (aad-gbk '(195 215)))
          (setq u "m"
                done T))
         ((= raw (aad-gbk '(186 193 195 215)))
          (setq u "mm"
                done T))
         ((aad-bg-ascii-p raw)
          (setq s (strcase raw))
          (cond
            ((= s "M")
             (setq u "m"
                   done T))
            ((= s "MM")
             (setq u "mm"
                   done T))
            (t
             (prompt (aad-gbk '(10 199 235 202 228 200 235 32 195 215 32 187 242 32 109 163 172 186 193 195 215 32 187 242 32 109 109 161 163))))
          ))
         (t
          (prompt (aad-gbk '(10 199 235 202 228 200 235 32 195 215 32 187 242 32 109 163 172 186 193 195 215 32 187 242 32 109 109 161 163))))
       ))
    )
  )
  u
)


;; ---------- segments ----------

;; 2D length of segment p->q. bulge 0 is the XY chord.
;; L = chord * |theta| / (2 * |sin(theta/2)|), theta = 4*atan(bulge).
(defun aad-bg-seglen (p q b / c th s)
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

;; data = (closed ((pt bulge) ...)) from aad-lw-verts / aad-old-verts.
;; Drop pieces shorter than fuzz. Closed: last vertex bulge is the
;; closing segment (DXF bulge belongs to the outgoing segment).
(defun aad-bg-pline-segs (data fuzz / closed verts segs first prev cur len)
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
          len (aad-bg-seglen (car prev) (car cur) (cadr prev)))
    (if (>= len fuzz)
      (setq segs (cons (list (car prev) (car cur) len) segs))
    )
    (setq prev cur
          verts (cdr verts))
  )
  (if (and closed first prev (not (eq first prev)))
    (progn
      (setq len (aad-bg-seglen (car prev) (car first) (cadr prev)))
      (if (>= len fuzz)
        (setq segs (cons (list (car prev) (car first) len) segs))
      )
    )
  )
  segs
)

(defun aad-bg-segments (ss fuzz / i n en eg typ p1 p2 len flag segs s)
  (setq i 0
        n (sslength ss)
        segs '())
  (while (< i n)
    (setq en (ssname ss i)
          eg (entget en)
          typ (if eg (cdr (assoc 0 eg)) ""))
    (cond
      ((and (= typ "LINE") (assoc 10 eg) (assoc 11 eg))
       (setq p1 (trans (cdr (assoc 10 eg)) 0 1)
             p2 (trans (cdr (assoc 11 eg)) 0 1)
             len (distance (aad-xy p1) (aad-xy p2)))
       (if (>= len fuzz)
         (setq segs (cons (list p1 p2 len) segs))
       ))
      ((= typ "LWPOLYLINE")
       (foreach s (aad-bg-pline-segs (aad-lw-verts eg en) fuzz)
         (setq segs (cons s segs))))
      ((= typ "POLYLINE")
       (setq flag (cdr (assoc 70 eg)))
       (if (and flag (zerop (logand flag (+ 8 16 64))))
         (foreach s (aad-bg-pline-segs (aad-old-verts en) fuzz)
           (setq segs (cons s segs)))
       ))
    )
    (setq i (1+ i))
  )
  segs
)


;; ---------- graph ----------

(defun aad-bg-iota (n / i r)
  (setq i n
        r '())
  (while (> i 0)
    (setq i (1- i)
          r (cons i r))
  )
  r
)

(defun aad-bg-empties (n / r)
  (setq r '())
  (while (> n 0)
    (setq r (cons '() r)
          n (1- n))
  )
  r
)

(defun aad-bg-set-nth (lst i val / k out x)
  (setq k 0
        out '())
  (foreach x lst
    (setq out (cons (if (= k i) val x) out)
          k (1+ k))
  )
  (reverse out)
)

;; Iterative find. Parent chains stay short: only points within fuzz unite.
(defun aad-bg-find (par i / p guard)
  (setq p (nth i par)
        guard 0)
  (while (and (numberp p) (/= p i) (< guard (length par)))
    (setq i p
          p (nth i par)
          guard (1+ guard))
  )
  i
)

(defun aad-bg-union (par a b / ra rb)
  (setq ra (aad-bg-find par a)
        rb (aad-bg-find par b))
  (if (= ra rb)
    par
    (aad-bg-set-nth par ra rb)
  )
)

;; (xmin ymin span) of XY. span is the longer side.
(defun aad-bg-box (pts / p x y xmin xmax ymin ymax span)
  (setq p (aad-xy (car pts))
        xmin (car p)
        xmax xmin
        ymin (cadr p)
        ymax ymin)
  (foreach p (cdr pts)
    (setq p (aad-xy p)
          x (car p)
          y (cadr p))
    (if (< x xmin) (setq xmin x))
    (if (> x xmax) (setq xmax x))
    (if (< y ymin) (setq ymin y))
    (if (> y ymax) (setq ymax y))
  )
  (setq span (- xmax xmin))
  (if (> (- ymax ymin) span)
    (setq span (- ymax ymin))
  )
  (list xmin ymin span)
)

(defun aad-bg-cellxy (p origin cell / q)
  (setq q (aad-xy p))
  (list (fix (/ (- (car q) (car origin)) cell))
        (fix (/ (- (cadr q) (cadr origin)) cell)))
)

;; Cluster endpoints that aad-pt= treats as the same joint.
;; Cell size is at least the fuzz, and coarse enough that bucket
;; indices stay inside a 32-bit fix on a large survey drawing.
(defun aad-bg-cluster (pts fuzz / box origin span cell buckets par i p xy ix iy dx dy j)
  (setq box (aad-bg-box pts)
        origin (list (car box) (cadr box))
        span (caddr box)
        cell (max fuzz (/ span 20000.0) 1.0e-12)
        buckets '()
        par (aad-bg-iota (length pts))
        i 0)
  (foreach p pts
    (setq xy (aad-bg-cellxy p origin cell)
          buckets (aad-pmap-add
                    buckets
                    (strcat (itoa (car xy)) "," (itoa (cadr xy)))
                    i)
          i (1+ i))
  )
  (setq i 0)
  (foreach p pts
    (setq xy (aad-bg-cellxy p origin cell)
          ix (car xy)
          iy (cadr xy))
    (foreach dx '(-1 0 1)
      (foreach dy '(-1 0 1)
        (foreach j (cdr (assoc (strcat (itoa (+ ix dx)) "," (itoa (+ iy dy))) buckets))
          (if (and (> j i) (aad-pt= p (nth j pts) fuzz))
            (setq par (aad-bg-union par i j))
          )
        )
      )
    )
    (setq i (1+ i))
  )
  par
)

(defun aad-bg-link (adj a b len)
  (setq adj (aad-bg-set-nth adj a (cons (list b len) (nth a adj))))
  (aad-bg-set-nth adj b (cons (list a len) (nth b adj)))
)

(defun aad-bg-maxdeg (adj / m a)
  (setq m 0)
  (foreach a adj
    (if (> (length a) m)
      (setq m (length a))
    )
  )
  m
)

(defun aad-bg-nedges (adj / c a)
  (setq c 0)
  (foreach a adj
    (setq c (+ c (length a)))
  )
  (/ c 2)
)

(defun aad-bg-reach (adj start / seen q cur nbr k)
  (setq seen (list start)
        q (list start)
        k 1)
  (while q
    (setq cur (car q)
          q (cdr q))
    (foreach nbr (nth cur adj)
      (if (not (member (car nbr) seen))
        (setq seen (cons (car nbr) seen)
              q (cons (car nbr) q)
              k (1+ k))
      )
    )
  )
  k
)

(defun aad-bg-ends (adj / i ends a)
  (setq i 0
        ends '())
  (foreach a adj
    (if (= (length a) 1)
      (setq ends (cons i ends))
    )
    (setq i (1+ i))
  )
  (reverse ends)
)

;; Flatten segments to a point list and index pairs.
;; cons pushes p2 then p1; reverse restores p1, p2, ...
;; Pair indices are assigned in that final order.
(defun aad-bg-flatten (segs / pts pairs i s)
  (setq pts '()
        pairs '()
        i 0)
  (foreach s segs
    (setq pts (cons (cadr s) (cons (car s) pts))
          pairs (cons (list i (1+ i) (caddr s)) pairs)
          i (+ i 2))
  )
  (list (reverse pts) pairs)
)

;; Return ("ok" nodes adj e0 e1) or ("empty"/"branch"/"disconnect"/"cycle"/"overlap").
(defun aad-bg-build (segs fuzz / flat pts pairs par ids reps idlist m i pt root
                          adj a b len pr status ends)
  (if (null segs)
    (list "empty")
    (progn
      (setq flat (aad-bg-flatten segs)
            pts (car flat)
            pairs (cadr flat)
            par (aad-bg-cluster pts fuzz)
            ids '()
            reps '()
            m 0
            i 0)
      (foreach pt pts
        (setq root (aad-bg-find par i))
        (if (null (assoc root ids))
          (setq ids (cons (cons root m) ids)
                reps (cons pt reps)
                m (1+ m))
        )
        (setq i (1+ i))
      )
      (setq reps (reverse reps)
            idlist '()
            i 0)
      (foreach pt pts
        (setq idlist (cons (cdr (assoc (aad-bg-find par i) ids)) idlist)
              i (1+ i))
      )
      (setq idlist (reverse idlist)
            adj (aad-bg-empties m)
            status nil)
      (foreach pr pairs
        (if (null status)
          (progn
            (setq a (nth (car pr) idlist)
                  b (nth (cadr pr) idlist)
                  len (caddr pr))
            (cond
              ((or (null a) (null b) (= a b)) nil)
              ((assoc b (nth a adj))
               (setq status "overlap"))
              (t (setq adj (aad-bg-link adj a b len)))
            )
          )
        )
      )
      (cond
        (status (list status))
        ((<= (aad-bg-nedges adj) 0) (list "empty"))
        ((> (aad-bg-maxdeg adj) 2) (list "branch"))
        ((< (aad-bg-reach adj 0) (length adj)) (list "disconnect"))
        ((= (length (setq ends (aad-bg-ends adj))) 2)
         (list "ok" reps adj (car ends) (cadr ends)))
        ((null ends) (list "cycle"))
        (t (list "disconnect"))
      )
    )
  )
)

;; Walk from a degree-1 node. Do not step back or onto a node already
;; visited, and do not run longer than the node count.
(defun aad-bg-walk (nodes adj start / path cur prev step cap nbr nxt len seen)
  (setq cap (length nodes)
        cur start
        prev -1
        len 0.0
        step 0
        seen (list start)
        path (list (list (nth start nodes) 0.0)))
  (while (< step cap)
    (setq nxt nil)
    (foreach nbr (nth cur adj)
      (if (and (/= (car nbr) prev)
               (not (member (car nbr) seen)))
        (setq nxt nbr)
      )
    )
    (if (null nxt)
      (setq step cap)
      (progn
        (setq len (+ len (cadr nxt))
              prev cur
              cur (car nxt)
              seen (cons cur seen)
              path (cons (list (nth cur nodes) len) path)
              step (1+ step))
      )
    )
  )
  (reverse path)
)

;; Unique nearest node must be one of the two ends.
;; Equidistant ends -> "ambig". Any other tie or a nearer joint -> "notend".
(defun aad-bg-choose (nodes ends pick / e0 e1 i best best2 bd sd d q eps)
  (setq e0 (car ends)
        e1 (cadr ends)
        i 0
        best nil
        best2 nil
        bd 1.0e99
        sd 1.0e99
        eps 1.0e-8)
  (foreach q nodes
    (setq d (distance (aad-xy q) (aad-xy pick)))
    (cond
      ((< d bd)
       (setq sd bd
             best2 best
             bd d
             best i))
      ((< d sd)
       (setq sd d
             best2 i))
    )
    (setq i (1+ i))
  )
  (cond
    ((null best)
     (list "notend" nil))
    ((and best2 (<= (abs (- bd sd)) eps))
     (if (and (or (= best e0) (= best e1))
              (or (= best2 e0) (= best2 e1)))
       (list "ambig" nil)
       (list "notend" nil)))
    ((or (= best e0) (= best e1))
     (list "ok" best))
    (t (list "notend" nil))
  )
)


;; ---------- draw ----------

;; entmake throws on a bad group in GstarCAD instead of returning nil.
(defun aad-bg-entmake (data / r)
  (setq r (vl-catch-all-apply 'entmake (list data)))
  (if (or (vl-catch-all-error-p r) (null r))
    nil
    r
  )
)

;; Three reals. entmake group 10 rejects a short or integer point.
(defun aad-bg-pt3 (p)
  (list (float (car p))
        (float (cadr p))
        (float (if (and (listp p) (numberp (caddr p))) (caddr p) 0.0)))
)

;; UCS X-axis angle in WCS, radians, for TEXT group 50.
(defun aad-bg-ucs-rot (/ x r)
  (setq x (vl-catch-all-apply 'getvar '("UCSXDIR")))
  (if (or (vl-catch-all-error-p x)
          (not (listp x))
          (null (cadr x))
          (not (numberp (car x))))
    0.0
    (progn
      (setq r (angle '(0.0 0.0) (list (float (car x)) (float (cadr x)))))
      (if (numberp r) r 0.0)
    )
  )
)

;; Point beside the node, left of travel (CCW normal in UCS XY).
(defun aad-bg-ip (cur prev next h / a)
  (cond
    ((and next (> (distance (aad-xy cur) (aad-xy next)) 1.0e-12))
     (setq a (angle (aad-xy cur) (aad-xy next))))
    ((and prev (> (distance (aad-xy prev) (aad-xy cur)) 1.0e-12))
     (setq a (angle (aad-xy prev) (aad-xy cur))))
    (t (setq a 0.0))
  )
  (list (+ (car cur) (* 0.8 h (- (sin a))))
        (+ (cadr cur) (* 0.8 h (cos a)))
        (caddr (aad-3d cur)))
)

;; TEXT in WCS, rotated with the UCS. Group 210 is omitted on purpose.
(defun aad-bg-entmake-text (wp h str lay ang / base style data r)
  (setq base (list '(0 . "TEXT")
                   (cons 8 lay)
                   (cons 10 (aad-bg-pt3 wp))
                   (cons 40 (float h))
                   (cons 1 str)
                   (cons 50 (float ang)))
        style (vl-catch-all-apply 'getvar '("TEXTSTYLE"))
        data base)
  (if (and (not (vl-catch-all-error-p style))
           (= (type style) 'STR)
           (/= style ""))
    (setq data (append base (list (cons 7 style))))
  )
  (setq r (aad-bg-entmake data))
  (if r
    r
    (aad-bg-entmake base)
  )
)

;; AddText uses a WCS point. Do not set Normal; that writes group 210.
(defun aad-bg-addtext (wp h str lay ang / doc spc obj ok)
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
                            (vlax-3d-point (aad-bg-pt3 wp))
                            (float h))))
          (if (vl-catch-all-error-p obj)
            nil
            (progn
              (vl-catch-all-apply 'vla-put-Rotation (list obj (float ang)))
              (setq ok (vl-catch-all-apply 'vla-put-Layer (list obj lay)))
              (if (vl-catch-all-error-p ok)
                (progn
                  (vl-catch-all-apply 'vla-Delete (list obj))
                  nil
                )
                T
              )
            )
          )
        )
      )
    )
  )
)

(defun aad-bg-text (p h str lay / wp ang)
  (setq wp (vl-catch-all-apply 'trans (list (aad-3d p) 1 0)))
  (if (or (vl-catch-all-error-p wp) (not (listp wp)))
    nil
    (progn
      (setq ang (aad-bg-ucs-rot))
      (if (aad-bg-entmake-text wp h str lay ang)
        T
        (aad-bg-addtext wp h str lay ang)
      )
    )
  )
)

;; path items are (ucsPoint drawingLength). Return (nok nfail lastH lastDu).
(defun aad-bg-place-all (path h h0 slope units lay / i n item pt du lm elev
                              prev next nok nfail lastH lastDu)
  (setq i 0
        n (length path)
        nok 0
        nfail 0
        lastH h0
        lastDu 0.0)
  (foreach item path
    (setq pt (car item)
          du (cadr item)
          lm (if (= units "mm") (/ du 1000.0) du)
          elev (- h0 (* (/ slope 1000.0) lm))
          prev nil
          next nil)
    (if (> i 0)
      (setq prev (car (nth (1- i) path)))
    )
    (if (< i (1- n))
      (setq next (car (nth (1+ i) path)))
    )
    (if (aad-bg-text (aad-bg-ip pt prev next h) h (aad-bg-fmt3 elev) lay)
      (setq nok (1+ nok))
      (setq nfail (1+ nfail))
    )
    (setq lastH elev
          lastDu du
          i (1+ i))
  )
  (list nok nfail lastH lastDu)
)

(defun aad-bg-make-layer (name / e)
  (setq e (aad-bg-entmake
            (list '(0 . "LAYER")
                  '(100 . "AcDbSymbolTableRecord")
                  '(100 . "AcDbLayerTableRecord")
                  (cons 2 name)
                  '(70 . 0)
                  '(62 . 1)
                  '(6 . "Continuous"))))
  (if (null e)
    (setq e (aad-bg-entmake
              (list '(0 . "LAYER")
                    '(100 . "AcDbSymbolTableRecord")
                    '(100 . "AcDbLayerTableRecord")
                    (cons 2 name)
                    '(70 . 0)
                    '(62 . 1))))
  )
  (if (null e)
    (aad-bg-entmake
      (list '(0 . "LAYER")
            (cons 2 name)
            '(70 . 0)
            '(62 . 1)))
  )
  (tblsearch "LAYER" name)
)

(defun aad-bg-locked (rec / f)
  (setq f (cdr (assoc 70 rec)))
  (and f (/= 0 (logand f 4)))
)

(defun aad-bg-hidden (rec / f c)
  (setq f (cdr (assoc 70 rec))
        c (cdr (assoc 62 rec)))
  (or (and f (/= 0 (logand f 1)))
      (and c (< c 0)))
)

(defun aad-bg-fail (code)
  (cond
    ((= code "noh0")
     (prompt (aad-gbk '(10 206 180 202 228 200 235 198 240 181 227 177 234 184 223 161 163))))
    ((= code "noslope")
     (prompt (aad-gbk '(10 206 180 202 228 200 235 198 194 182 200 161 163))))
    ((= code "nounits")
     (prompt (aad-gbk '(10 206 180 209 161 212 241 205 188 195 230 181 165 206 187 161 163))))
    ((= code "noss")
     (prompt (aad-gbk '(10 206 180 209 161 212 241 182 212 207 243 161 163))))
    ((= code "empty")
     (prompt (aad-gbk '(10 206 180 213 210 181 189 211 208 208 167 207 223 182 206 161 163))))
    ((= code "branch")
     (prompt (aad-gbk '(10 203 249 209 161 185 220 207 223 211 208 183 214 214 167 163 172 195 187 211 208 206 168 210 187 194 183 190 182 163 172 206 180 177 234 215 162 161 163))))
    ((= code "disconnect")
     (prompt (aad-gbk '(10 203 249 209 161 185 220 207 223 178 187 193 172 208 248 163 172 195 187 211 208 206 168 210 187 194 183 190 182 163 172 206 180 177 234 215 162 161 163))))
    ((= code "cycle")
     (prompt (aad-gbk '(10 203 249 209 161 185 220 207 223 177 213 186 207 187 242 180 230 212 218 187 216 194 183 163 172 195 187 211 208 206 168 210 187 194 183 190 182 163 172 206 180 177 234 215 162 161 163))))
    ((= code "overlap")
     (prompt (aad-gbk '(10 203 249 209 161 207 223 182 206 211 208 214 216 186 207 163 172 195 187 211 208 206 168 210 187 194 183 190 182 163 172 206 180 177 234 215 162 161 163))))
    ((= code "badpath")
     (prompt (aad-gbk '(10 206 222 183 168 209 216 206 168 210 187 194 183 190 182 215 223 205 234 213 251 204 245 185 220 207 223 163 172 206 180 177 234 215 162 161 163))))
    ((= code "nostart")
     (prompt (aad-gbk '(10 206 180 214 184 182 168 198 240 181 227 161 163))))
    ((= code "ambig")
     (prompt (aad-gbk '(10 202 176 200 161 181 227 181 189 193 189 182 203 190 224 192 235 207 224 189 252 163 172 199 235 191 191 189 252 198 240 181 227 182 203 181 227 161 163))))
    ((= code "notend")
     (prompt (aad-gbk '(10 202 176 200 161 181 227 178 187 212 218 198 240 181 227 182 203 181 227 184 189 189 252 163 172 199 235 191 191 189 252 193 180 181 196 182 203 181 227 161 163))))
    ((= code "nolay")
     (prompt (aad-gbk '(10 206 222 183 168 180 180 189 168 205 188 178 227 32 65 65 68 45 66 71 163 172 206 180 177 234 215 162 161 163))))
    ((= code "locked")
     (prompt (aad-gbk '(10 205 188 178 227 32 65 65 68 45 66 71 32 210 209 203 248 182 168 163 172 206 180 177 234 215 162 161 163))))
  )
)

(defun aad-bg-report (nok nfail h0 lastH ltot hidden)
  (if (> nok 0)
    (progn
      (prompt
        (strcat
          (aad-gbk '(10 65 65 68 66 71 32 205 234 179 201 161 163 210 209 177 234 215 162 32))
          (itoa nok)
          (if (> nfail 0)
            (strcat
              (aad-gbk '(32 180 166 163 172 202 167 176 220 32))
              (itoa nfail)
              (aad-gbk '(32 180 166 161 163 198 189 195 230 179 164 182 200 32)))
            (aad-gbk '(32 180 166 161 163 198 189 195 230 179 164 182 200 32)))
          (aad-bg-fmt3 ltot)
          (aad-gbk '(32 195 215 163 172 198 240 181 227 32))
          (aad-bg-fmt3 h0)
          (aad-gbk '(163 172 214 213 181 227 32))
          (aad-bg-fmt3 lastH)
          (aad-gbk '(161 163))))
      (if hidden
        (prompt (aad-gbk '(10 205 188 178 227 32 65 65 68 45 66 71 32 181 177 199 176 185 216 177 213 187 242 182 179 189 225 163 172 177 234 184 223 210 209 208 180 200 235 184 195 178 227 161 163)))
      )
    )
    (prompt (aad-gbk '(10 65 65 68 66 71 32 206 180 196 220 208 180 200 235 177 234 184 223 206 196 215 214 161 163)))
  )
)


;; ---------- command ----------

(defun c:AADBG (/ *error* old-echo aadbg:undo aadbg:doc why h h0 slope units
                  ss fuzz segs built tag nodes adj e0 e1 pick chosen path
                  start-i other lay rec doc hidden stats nok nfail lastH
                  lastDu ltot)

  (defun *error* (msg)
    (if aadbg:undo
      (vl-catch-all-apply 'vla-endundomark (list aadbg:doc))
    )
    (if (numberp old-echo) (setvar "CMDECHO" old-echo))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*QUIT*")))
      (princ (strcat (aad-gbk '(10 65 65 68 66 71 32 214 208 182 207 163 186)) msg))
    )
    (princ)
  )

  (setq old-echo (getvar "CMDECHO")
        aadbg:undo nil
        aadbg:doc nil
        why nil
        hidden nil)
  (setvar "CMDECHO" 0)

  (setq h (aad-bg-get-h))
  (if (null why)
    (progn
      (setq h0 (getreal (aad-gbk '(10 198 240 181 227 177 234 184 223 163 168 195 215 163 169 163 186))))
      (if (null h0) (setq why "noh0"))
    )
  )
  (if (null why)
    (progn
      (setq slope (getreal (aad-gbk '(10 198 194 182 200 163 168 199 167 183 214 177 200 163 172 51 32 177 237 202 190 32 51 161 235 163 172 213 253 214 181 209 216 179 204 207 194 189 181 163 169 163 186))))
      (if (null slope) (setq why "noslope"))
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
      (setq ss (aad-get-ss))
      (if (null ss) (setq why "noss"))
    )
  )
  (if (null why)
    (progn
      (setq fuzz (aad-fuzz)
            segs (aad-bg-segments ss fuzz)
            built (aad-bg-build segs fuzz)
            tag (car built))
      (if (/= tag "ok")
        (setq why tag)
        (setq nodes (nth 1 built)
              adj (nth 2 built)
              e0 (nth 3 built)
              e1 (nth 4 built))
      )
    )
  )
  (if (null why)
    (progn
      (setq pick (getpoint (aad-gbk '(10 181 227 200 161 198 240 181 227 182 203 181 227 184 189 189 252 210 187 181 227 163 186))))
      (if (null pick)
        (setq why "nostart")
        (progn
          (setq chosen (aad-bg-choose nodes (list e0 e1) pick))
          (if (/= (car chosen) "ok")
            (setq why (car chosen))
            (progn
              (setq start-i (cadr chosen)
                    other (if (= start-i e0) e1 e0)
                    path (aad-bg-walk nodes adj start-i))
              (if (or (/= (length path) (length nodes))
                      (null path)
                      (not (eq (car (last path)) (nth other nodes))))
                (setq why "badpath")
              )
            )
          )
        )
      )
    )
  )
  (if (null why)
    (progn
      (setq lay "AAD-BG"
            rec (tblsearch "LAYER" lay))
      (if (and rec (aad-bg-locked rec))
        (setq why "locked")
        (progn
          (setq doc (vl-catch-all-apply
                      'vla-get-activedocument
                      (list (vlax-get-acad-object))))
          (if (not (vl-catch-all-error-p doc))
            (progn
              (setq aadbg:doc doc)
              (vl-catch-all-apply 'vla-startundomark (list doc))
              (setq aadbg:undo T)
            )
          )
          (if (null rec)
            (setq rec (aad-bg-make-layer lay))
          )
          (if (and rec (assoc 2 rec))
            (setq lay (cdr (assoc 2 rec)))
          )
          (cond
            ((null rec)
             (setq why "nolay"))
            ((aad-bg-locked rec)
             (setq why "locked"))
            (t
             (setq stats (aad-bg-place-all path h h0 slope units lay)
                   nok (nth 0 stats)
                   nfail (nth 1 stats)
                   lastH (nth 2 stats)
                   lastDu (nth 3 stats)
                   ltot (if (= units "mm") (/ lastDu 1000.0) lastDu)
                   hidden (aad-bg-hidden rec)
                   why "ok")
             (aad-bg-report nok nfail h0 lastH ltot hidden))
          )
          (if aadbg:undo
            (progn
              (vl-catch-all-apply 'vla-endundomark (list aadbg:doc))
              (setq aadbg:undo nil)
            )
          )
        )
      )
    )
  )

  (if (and why (/= why "ok"))
    (aad-bg-fail why)
  )
  (setvar "CMDECHO" old-echo)
  (princ)
)

(princ)
