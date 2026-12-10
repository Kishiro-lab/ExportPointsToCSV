;;; ================================================================
;;; SubtractInnerPolylines.lsp
;;; Creates one closed polyline whose area is
;;;   (outer closed polyline) - (closed polylines inside / overlapping it).
;;; Holes are connected to the outline with slits (keyhole shape).
;;; The original outer / inner polylines are never modified.
;;; The result is drawn on layer "求積用".
;;; ================================================================

(vl-load-com)
(setq *sbp-version* "1.0.0")
(setq *sbp-layer* "求積用")
(setq *sbp-temps* nil)

;;; ================================================================
;;; 2D vector helpers
;;; ================================================================

(defun sbp:p2 (p) (list (car p) (cadr p)))
(defun sbp:v+ (a b) (list (+ (car a) (car b)) (+ (cadr a) (cadr b))))
(defun sbp:v- (a b) (list (- (car a) (car b)) (- (cadr a) (cadr b))))
(defun sbp:v* (a s) (list (* (car a) s) (* (cadr a) s)))
(defun sbp:dot (a b) (+ (* (car a) (car b)) (* (cadr a) (cadr b))))
(defun sbp:cross (a b) (- (* (car a) (cadr b)) (* (cadr a) (car b))))
(defun sbp:len (a) (sqrt (sbp:dot a a)))
(defun sbp:dist (a b) (sbp:len (sbp:v- a b)))
(defun sbp:mid (a b) (sbp:v* (sbp:v+ a b) 0.5))
(defun sbp:tan (x) (/ (sin x) (cos x)))
(defun sbp:ang (a) (atan (cadr a) (car a)))

(defun sbp:unit (a / l)
  (setq l (sbp:len a))
  (if (> l 0.0) (sbp:v* a (/ 1.0 l)) '(1.0 0.0))
)

(defun sbp:rot (a ang / c s)
  (setq c (cos ang) s (sin ang))
  (list (- (* c (car a)) (* s (cadr a))) (+ (* s (car a)) (* c (cadr a))))
)

;;; Normalizes an angle into [0, 2pi).
(defun sbp:norm-ang (a / tp)
  (setq tp (* 2.0 pi))
  (while (< a 0.0) (setq a (+ a tp)))
  (while (>= a tp) (setq a (- a tp)))
  a
)

(defun sbp:take (lst n / r)
  (repeat n (setq r (cons (car lst) r) lst (cdr lst)))
  (reverse r)
)

(defun sbp:drop (lst n)
  (repeat n (setq lst (cdr lst)))
  lst
)

;;; ================================================================
;;; Loop geometry
;;; A loop is a closed list of (point2d bulge); the bulge belongs to the
;;; segment from that vertex to the next one (wrapping to the first).
;;; ================================================================

;;; Returns (center radius startAngle sweep) for a bulged segment, nil for a line.
(defun sbp:arc (a b bulge / c d cen)
  (if (> (abs bulge) 1e-12)
    (progn
      (setq c (sbp:dist a b) d (sbp:v- b a))
      (setq cen
        (sbp:v+ (sbp:mid a b)
                (sbp:v* (sbp:unit (list (- (cadr d)) (car d)))
                        (/ (* c (- 1.0 (* bulge bulge))) (* 4.0 bulge)))))
      (list cen (sbp:dist cen a) (sbp:ang (sbp:v- a cen)) (* 4.0 (atan bulge)))))
)

;;; Point at fraction f (0..1) along a segment.
(defun sbp:seg-point (a b bulge f / arc)
  (if (setq arc (sbp:arc a b bulge))
    (sbp:v+ (car arc) (sbp:rot (list (cadr arc) 0.0) (+ (caddr arc) (* f (cadddr arc)))))
    (sbp:v+ a (sbp:v* (sbp:v- b a) f)))
)

;;; Closest point on a segment to p. Returns (point fraction).
(defun sbp:seg-closest (p a b bulge / arc cen th dp d l2 f)
  (if (setq arc (sbp:arc a b bulge))
    (progn
      (setq cen (car arc) th (cadddr arc))
      (if (< (sbp:dist p cen) 1e-12)
        (list a 0.0)
        (progn
          (setq dp (sbp:ang (sbp:v- p cen)))
          (setq dp (if (> th 0.0)
                     (sbp:norm-ang (- dp (caddr arc)))
                     (- (sbp:norm-ang (- (caddr arc) dp)))))
          (if (<= (abs dp) (abs th))
            (list (sbp:seg-point a b bulge (/ dp th)) (/ dp th))
            (if (< (sbp:dist p a) (sbp:dist p b)) (list a 0.0) (list b 1.0))))))
    (progn
      (setq d (sbp:v- b a) l2 (sbp:dot d d))
      (setq f (if (> l2 0.0) (/ (sbp:dot (sbp:v- p a) d) l2) 0.0))
      (setq f (max 0.0 (min 1.0 f)))
      (list (sbp:v+ a (sbp:v* d f)) f)))
)

;;; Bulges of the two parts when a segment is split at fraction f.
(defun sbp:split-bulges (bulge f / th)
  (if (> (abs bulge) 1e-12)
    (progn
      (setq th (* 4.0 (atan bulge)))
      (list (sbp:tan (/ (* th f) 4.0)) (sbp:tan (/ (* th (- 1.0 f)) 4.0))))
    (list 0.0 0.0))
)

(defun sbp:tan-start (a b bulge) (sbp:rot (sbp:unit (sbp:v- b a)) (* -2.0 (atan bulge))))
(defun sbp:tan-end (a b bulge) (sbp:rot (sbp:unit (sbp:v- b a)) (* 2.0 (atan bulge))))

;;; Signed area (positive = counterclockwise), including arc segments.
(defun sbp:area (loop / n i a b bl s th r)
  (setq n (length loop) i 0 s 0.0)
  (repeat n
    (setq a (car (nth i loop)) b (car (nth (rem (1+ i) n) loop)) bl (cadr (nth i loop)))
    (setq s (+ s (* 0.5 (sbp:cross a b))))
    (if (> (abs bl) 1e-12)
      (progn
        (setq th (abs (* 4.0 (atan bl))))
        (setq r (/ (sbp:dist a b) (* 2.0 (sin (/ th 2.0)))))
        (setq s (+ s (* (if (> bl 0.0) 0.5 -0.5) r r (- th (sin th)))))))
    (setq i (1+ i)))
  s
)

;;; Reverses the direction of a loop; bulges move to the new start vertex and flip sign.
(defun sbp:reverse (loop / pts bl)
  (setq pts (reverse (mapcar 'car loop)) bl (reverse (mapcar 'cadr loop)))
  (mapcar '(lambda (p b) (list p (- b))) pts (append (cdr bl) (list (car bl))))
)

(defun sbp:rotate (loop k)
  (append (sbp:drop loop k) (sbp:take loop k))
)

;;; Removes zero-length segments (consecutive duplicate vertices).
(defun sbp:clean (loop tol / res item)
  (foreach item loop
    (if (and res (<= (sbp:dist (car item) (car (car res))) tol))
      (setq res (cons (list (car (car res)) (cadr item)) (cdr res)))
      (setq res (cons item res))))
  (setq res (reverse res))
  (while (and (> (length res) 1) (<= (sbp:dist (car (last res)) (car (car res))) tol))
    (setq res (reverse (cdr (reverse res)))))
  res
)

;;; Sample points along a loop: list of (segmentIndex fraction point).
(defun sbp:samples (loop / n i a b bl arc m k res)
  (setq n (length loop) i 0)
  (repeat n
    (setq a (car (nth i loop)) b (car (nth (rem (1+ i) n) loop)) bl (cadr (nth i loop)))
    (setq res (cons (list i 0.0 a) res))
    (if (setq arc (sbp:arc a b bl))
      (progn
        (setq m (max 8 (fix (+ 1 (/ (abs (cadddr arc)) (/ pi 36.0))))) k 1)
        (repeat (1- m)
          (setq res (cons (list i (/ k (float m)) (sbp:seg-point a b bl (/ k (float m)))) res))
          (setq k (1+ k)))))
    (setq i (1+ i)))
  (reverse res)
)

(defun sbp:densify (loop) (mapcar 'caddr (sbp:samples loop)))

;;; Even-odd point in polygon test.
(defun sbp:inside (p poly / in prev a)
  (setq prev (last poly))
  (foreach a poly
    (if (and (/= (> (cadr a) (cadr p)) (> (cadr prev) (cadr p)))
             (< (car p)
                (+ (car a) (/ (* (- (car prev) (car a)) (- (cadr p) (cadr a)))
                              (- (cadr prev) (cadr a))))))
      (setq in (not in)))
    (setq prev a))
  in
)

(defun sbp:seg-cross-p (a b c d / o1 o2 o3 o4)
  (setq o1 (sbp:cross (sbp:v- b a) (sbp:v- c a)) o2 (sbp:cross (sbp:v- b a) (sbp:v- d a))
        o3 (sbp:cross (sbp:v- d c) (sbp:v- a c)) o4 (sbp:cross (sbp:v- d c) (sbp:v- b c)))
  (and (< (* o1 o2) 0.0) (< (* o3 o4) 0.0))
)

;;; True when the edges of two closed point lists cross each other.
(defun sbp:polys-cross-p (pa pb / found a prevA b prevB)
  (setq prevA (last pa))
  (foreach a pa
    (if (not found)
      (progn
        (setq prevB (last pb))
        (foreach b pb
          (if (and (not found) (sbp:seg-cross-p prevA a prevB b)) (setq found T))
          (setq prevB b))))
    (setq prevA a))
  found
)

(defun sbp:bbox (pts)
  (list (apply 'min (mapcar 'car pts)) (apply 'min (mapcar 'cadr pts))
        (apply 'max (mapcar 'car pts)) (apply 'max (mapcar 'cadr pts)))
)

(defun sbp:bbox-overlap (a b tol)
  (not (or (< (+ (nth 2 a) tol) (nth 0 b)) (< (+ (nth 2 b) tol) (nth 0 a))
           (< (+ (nth 3 a) tol) (nth 1 b)) (< (+ (nth 3 b) tol) (nth 1 a))))
)

;;; ================================================================
;;; Keyhole (slit) connection of holes
;;; The boundary is counterclockwise (inside on the left); holes are clockwise.
;;; ================================================================

;;; True when p lies in the inside wedge at vertex k of the boundary.
(defun sbp:wedge-ok (loop k p / n v pv nx tin tout a1 w dp)
  (setq n (length loop)
        v (car (nth k loop))
        pv (nth (rem (+ k n -1) n) loop)
        nx (car (nth (rem (1+ k) n) loop)))
  (if (< (sbp:dist p v) 1e-12)
    T
    (progn
      (setq tin (sbp:tan-end (car pv) v (cadr pv))
            tout (sbp:tan-start v nx (cadr (nth k loop))))
      (setq a1 (sbp:ang tout))
      (setq w (sbp:norm-ang (- (sbp:ang (sbp:v* tin -1.0)) a1)))
      (if (< w 1e-9) (setq w (* 2.0 pi)))
      (setq dp (sbp:norm-ang (- (sbp:ang (sbp:v- p v)) a1)))
      (if (> dp (- (* 2.0 pi) 1e-9)) (setq dp 0.0))
      (<= dp (+ w 1e-9))))
)

;;; True when p is on the inside of boundary segment i at its point q.
(defun sbp:link-ok (bnd i q p tol / n a b bl arc)
  (setq n (length bnd)
        a (car (nth i bnd))
        b (car (nth (rem (1+ i) n) bnd))
        bl (cadr (nth i bnd)))
  (cond
    ((<= (sbp:dist q a) tol) (sbp:wedge-ok bnd i p))
    ((<= (sbp:dist q b) tol) (sbp:wedge-ok bnd (rem (1+ i) n) p))
    ((<= (sbp:dist p q) tol) T)
    ((setq arc (sbp:arc a b bl))
     (> (* (sbp:dot (sbp:v- p q) (sbp:v- (car arc) q)) (cadddr arc)) 0.0))
    (t (> (sbp:cross (sbp:v- b a) (sbp:v- p a)) 0.0)))
)

;;; Shortest valid link between the boundary and a hole.
;;; Returns (dist bSeg bPoint bFrac hSeg hPoint hFrac).
(defun sbp:best-link (bnd hole tol / best any nb nh s i a b bl r d k hv j)
  (setq nb (length bnd) nh (length hole))
  ;; hole sample -> closest point on each boundary segment
  (foreach s (sbp:samples hole)
    (setq i 0)
    (repeat nb
      (setq a (car (nth i bnd)) b (car (nth (rem (1+ i) nb) bnd)) bl (cadr (nth i bnd)))
      (setq r (sbp:seg-closest (caddr s) a b bl) d (sbp:dist (car r) (caddr s)))
      (if (or (null any) (< d (car any)))
        (setq any (list d i (car r) (cadr r) (car s) (caddr s) (cadr s))))
      (if (and (or (null best) (< d (car best)))
               (sbp:link-ok bnd i (car r) (caddr s) tol))
        (setq best (list d i (car r) (cadr r) (car s) (caddr s) (cadr s))))
      (setq i (1+ i))))
  ;; boundary vertex -> closest point on each hole segment
  (setq k 0)
  (repeat nb
    (setq hv (car (nth k bnd)) j 0)
    (repeat nh
      (setq a (car (nth j hole)) b (car (nth (rem (1+ j) nh) hole)) bl (cadr (nth j hole)))
      (setq r (sbp:seg-closest hv a b bl) d (sbp:dist hv (car r)))
      (if (and (or (null best) (< d (- (car best) tol)))
               (sbp:wedge-ok bnd k (car r)))
        (setq best (list d k hv 0.0 j (car r) (cadr r))))
      (setq j (1+ j)))
    (setq k (1+ k)))
  (if best best any)
)

;;; Inserts point q (fraction f of segment i). Returns (newLoop vertexIndexOfQ).
(defun sbp:insert (loop i q f tol / n a b sp)
  (setq n (length loop) a (car (nth i loop)) b (car (nth (rem (1+ i) n) loop)))
  (cond
    ((<= (sbp:dist q a) tol) (list loop i))
    ((<= (sbp:dist q b) tol) (list loop (rem (1+ i) n)))
    (t
     (setq sp (sbp:split-bulges (cadr (nth i loop)) f))
     (list (append (sbp:take loop i)
                   (list (list a (car sp)) (list q (cadr sp)))
                   (sbp:drop loop (1+ i)))
           (1+ i))))
)

;;; Boundary -> slit -> whole hole -> back along the slit -> boundary.
(defun sbp:merge (bnd hole link tol / r bi hi bv hrot)
  (setq r (sbp:insert bnd (nth 1 link) (nth 2 link) (nth 3 link) tol) bnd (car r) bi (cadr r))
  (setq r (sbp:insert hole (nth 4 link) (nth 5 link) (nth 6 link) tol) hole (car r) hi (cadr r))
  (setq hrot (sbp:rotate hole hi) bv (nth bi bnd))
  (sbp:clean
    (append (sbp:take bnd bi)
            (list (list (car bv) 0.0))
            hrot
            (list (list (car (car hrot)) 0.0))
            (list bv)
            (sbp:drop bnd (1+ bi)))
    tol)
)

;;; Connects holes one by one, always the one nearest to the current boundary,
;;; so a slit never has to pass through a hole that is not yet connected.
(defun sbp:connect (bnd holes tol / best bestH link h)
  (while holes
    (setq best nil bestH nil)
    (foreach h holes
      (setq link (sbp:best-link bnd h tol))
      (if (and link (or (null best) (< (car link) (car best))))
        (setq best link bestH h)))
    (setq bnd (sbp:merge bnd bestH best tol))
    (setq holes (vl-remove bestH holes)))
  bnd
)

;;; ================================================================
;;; Drawing helpers
;;; ================================================================

(defun sbp:lw-loop (ed / res it)
  (foreach it ed
    (cond
      ((= (car it) 10) (setq res (cons (list (sbp:p2 (cdr it)) 0.0) res)))
      ((and (= (car it) 42) res) (setq res (cons (list (car (car res)) (cdr it)) (cdr res))))))
  (reverse res)
)

(defun sbp:closed-lw-p (ed / pts)
  (and (= (cdr (assoc 0 ed)) "LWPOLYLINE")
       (setq pts (mapcar 'car (sbp:lw-loop ed)))
       (>= (length pts) 2)
       (or (= 1 (logand 1 (cdr (assoc 70 ed))))
           (equal (car pts) (last pts) 1e-9)))
)

(defun sbp:normal (ed / n) (if (setq n (cdr (assoc 210 ed))) n '(0.0 0.0 1.0)))
(defun sbp:elev (ed / z) (if (setq z (cdr (assoc 38 ed))) z 0.0))

(defun sbp:layer-visible-p (name / ld)
  (setq ld (tblsearch "LAYER" name))
  (and ld (>= (cdr (assoc 62 ld)) 0) (= 0 (logand 1 (cdr (assoc 70 ld)))))
)

;;; Creates the result layer when missing. Returns nil when usable, otherwise a reason.
(defun sbp:ensure-layer (/ ld)
  (if (not (tblsearch "LAYER" *sbp-layer*))
    (entmake (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord") '(100 . "AcDbLayerTableRecord")
                   (cons 2 *sbp-layer*) '(70 . 0) '(62 . 1) '(6 . "Continuous"))))
  (setq ld (tblsearch "LAYER" *sbp-layer*))
  (cond
    ((null ld) "could not be created")
    ((/= 0 (logand 1 (cdr (assoc 70 ld)))) "is frozen")
    ((/= 0 (logand 4 (cdr (assoc 70 ld)))) "is locked")
    ((< (cdr (assoc 62 ld)) 0) "is turned off")
    (t nil))
)

(defun sbp:del (e) (if (and e (entget e)) (entdel e)))

(defun sbp:cleanup ()
  (foreach e *sbp-temps* (sbp:del e))
  (setq *sbp-temps* nil)
)

;;; Temporary coplanar copy on the result layer (the original is not touched).
(defun sbp:temp-copy (ed elev normal / data e)
  (setq data (vl-remove-if '(lambda (x) (member (car x) '(-1 5 330 360 102 -3 38 210 8))) ed))
  (setq data (append data (list (cons 8 *sbp-layer*) (cons 38 elev) (cons 210 normal))))
  (if (setq e (entmakex data)) (setq *sbp-temps* (cons e *sbp-temps*)))
  e
)

(defun sbp:new-entities (mark / e res)
  (setq e (if mark (entnext mark) (entnext)))
  (while e (setq res (cons e res) e (entnext e)))
  (reverse res)
)

(defun sbp:make-region (e / mark reg)
  (setq mark (entlast))
  (command "_.REGION" e "")
  (foreach x (sbp:new-entities mark)
    (setq *sbp-temps* (cons x *sbp-temps*))
    (if (= "REGION" (cdr (assoc 0 (entget x)))) (setq reg x)))
  reg
)

;;; Explodes regions down to lines/arcs.
(defun sbp:explode-regions (regs / mark res x)
  (foreach r regs
    (setq mark (entlast))
    (command "_.EXPLODE" r)
    (foreach x (sbp:new-entities mark)
      (setq *sbp-temps* (cons x *sbp-temps*))
      (if (= "REGION" (cdr (assoc 0 (entget x))))
        (setq res (append res (sbp:explode-regions (list x))))
        (setq res (append res (list x))))))
  res
)

;;; Segment (start end bulge) through three points given in WCS, in the outer OCS.
(defun sbp:three-point-seg (s en m normal / c)
  (setq s (sbp:p2 (trans s 0 normal)) en (sbp:p2 (trans en 0 normal)) m (sbp:p2 (trans m 0 normal)))
  (setq c (sbp:dist s en))
  (list s en
        (if (> c 0.0)
          (* (if (< (sbp:cross (sbp:v- en s) (sbp:v- m s)) 0.0) 1.0 -1.0)
             (/ (sbp:dist m (sbp:mid s en)) (/ c 2.0)))
          0.0))
)

;;; LINE/ARC/CIRCLE -> list of (start end bulge) in the outer polyline's OCS.
;;; Returns nil for unsupported curves.
(defun sbp:curve-segs (e normal / typ len)
  (setq typ (cdr (assoc 0 (entget e))))
  (cond
    ((= typ "LINE")
     (list (list (sbp:p2 (trans (vlax-curve-getStartPoint e) 0 normal))
                 (sbp:p2 (trans (vlax-curve-getEndPoint e) 0 normal))
                 0.0)))
    ((= typ "ARC")
     (setq len (vlax-curve-getDistAtParam e (vlax-curve-getEndParam e)))
     (list (sbp:three-point-seg (vlax-curve-getStartPoint e) (vlax-curve-getEndPoint e)
                                (vlax-curve-getPointAtDist e (/ len 2.0)) normal)))
    ((= typ "CIRCLE")
     (list (sbp:three-point-seg (vlax-curve-getPointAtParam e 0.0) (vlax-curve-getPointAtParam e pi)
                                (vlax-curve-getPointAtParam e (/ pi 2.0)) normal)
           (sbp:three-point-seg (vlax-curve-getPointAtParam e pi) (vlax-curve-getPointAtParam e 0.0)
                                (vlax-curve-getPointAtParam e (* 1.5 pi)) normal)))
    (t nil))
)

;;; Joins segments into closed loops. Returns nil if a loop does not close.
(defun sbp:chain (segs tol / loops loop start cur found rest ok)
  (setq ok T)
  (while (and ok segs)
    (setq loop (list (list (car (car segs)) (caddr (car segs))))
          start (car (car segs)) cur (cadr (car segs)) segs (cdr segs))
    (while (and ok (> (sbp:dist cur start) tol))
      (setq found nil rest nil)
      (foreach s segs
        (cond
          ((and (null found) (<= (sbp:dist (car s) cur) tol)) (setq found s))
          ((and (null found) (<= (sbp:dist (cadr s) cur) tol))
           (setq found (list (cadr s) (car s) (- (caddr s)))))
          (t (setq rest (cons s rest)))))
      (setq segs (reverse rest))
      (if found
        (setq loop (cons (list (car found) (caddr found)) loop) cur (cadr found))
        (setq ok nil)))
    (if ok (setq loops (cons (sbp:clean (reverse loop) tol) loops))))
  (if ok (reverse loops))
)

;;; Groups loops into pieces: (outerLoop hole1 hole2 ...), largest piece first.
(defun sbp:classify (loops / info n i j x depth parent meta pieces)
  (setq info
    (mapcar '(lambda (L)
               (list L (sbp:area L) (sbp:densify L)
                     (sbp:seg-point (car (car L)) (car (cadr L)) (cadr (car L)) 0.5)))
            loops))
  (setq n (length info) i 0)
  (repeat n
    (setq x (nth i info) j 0 depth 0 parent nil)
    (repeat n
      (if (and (/= i j) (sbp:inside (cadddr x) (caddr (nth j info))))
        (progn
          (setq depth (1+ depth))
          (if (or (null parent)
                  (< (abs (cadr (nth j info))) (abs (cadr (nth parent info)))))
            (setq parent j))))
      (setq j (1+ j)))
    (setq meta (cons (list i depth parent) meta) i (1+ i)))
  (foreach m meta
    (if (= 0 (rem (cadr m) 2))
      (setq pieces
        (cons (cons (car (nth (car m) info))
                    (mapcar '(lambda (h) (car (nth (car h) info)))
                            (vl-remove-if-not
                              '(lambda (h) (and (= 1 (rem (cadr h) 2)) (equal (caddr h) (car m))))
                              meta)))
              pieces))))
  (vl-sort pieces '(lambda (a b) (> (abs (sbp:area (car a))) (abs (sbp:area (car b))))))
)

(defun sbp:make-lw (loop elev normal / data)
  (setq data (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") (cons 8 *sbp-layer*)
                   '(100 . "AcDbPolyline") (cons 90 (length loop)) '(70 . 1) (cons 38 elev)))
  (foreach v loop
    (setq data (append data (list (cons 10 (car v)) (cons 42 (cadr v))))))
  (entmakex (append data (list (cons 210 normal))))
)

;;; Closed polylines inside or overlapping the outer one.
(defun sbp:find-inners (outer outerLoop tol / oed normal oDense oBox oArea ss i e ed loop
                                              dense box area res inCount)
  (setq oed (entget outer) normal (sbp:normal oed)
        oDense (sbp:densify outerLoop) oBox (sbp:bbox oDense) oArea (abs (sbp:area outerLoop)))
  (setq ss (ssget "_X" (list '(0 . "LWPOLYLINE") (assoc 410 oed))))
  (setq i 0)
  (if ss
    (repeat (sslength ss)
      (setq e (ssname ss i) ed (entget e) i (1+ i))
      (if (and (not (eq e outer))
               (sbp:closed-lw-p ed)
               (/= (strcase (cdr (assoc 8 ed))) (strcase *sbp-layer*))
               (sbp:layer-visible-p (cdr (assoc 8 ed)))
               (equal (sbp:normal ed) normal 1e-9)
               (setq loop (sbp:clean (sbp:lw-loop ed) tol))
               (>= (length loop) 2)
               (setq dense (sbp:densify loop) box (sbp:bbox dense))
               (sbp:bbox-overlap box oBox tol)
               (setq area (abs (sbp:area loop)))
               (> area 0.0)
               ;; skip a duplicate of the outer polyline
               (not (and (equal box oBox tol) (equal area oArea (* 1e-9 (max 1.0 oArea)))))
               (or (vl-some '(lambda (p) (sbp:inside p oDense)) dense)
                   (sbp:polys-cross-p dense oDense)
                   (progn
                     (setq inCount (length (vl-remove-if-not '(lambda (p) (sbp:inside p dense)) oDense)))
                     (and (> inCount 0) (< inCount (length oDense))))))
        (setq res (cons e res)))))
  (reverse res)
)

;;; ================================================================
;;; Main routine (also callable from scripts with an entity name)
;;; Returns the list of created polylines, or nil.
;;; ================================================================
(defun sbp:run (outer / oed normal elev outerLoop origCW box tol inners layerIssue outerReg
                        innerRegs tmp reg mark regs curves segs loops pieces results bnd holes
                        expected actual outerArea ssIn e k unitsNote)
  (setq oed (entget outer) normal (sbp:normal oed) elev (sbp:elev oed))
  (setq outerLoop (sbp:lw-loop oed)
        box (sbp:bbox (mapcar 'car outerLoop))
        tol (max 1e-8 (* 1e-7 (max (- (nth 2 box) (nth 0 box)) (- (nth 3 box) (nth 1 box))))))
  (setq outerLoop (sbp:clean outerLoop tol)
        outerArea (abs (sbp:area outerLoop))
        origCW (< (sbp:area outerLoop) 0.0))

  (cond
    ((setq layerIssue (sbp:ensure-layer))
     (alert (strcat "Layer \"" *sbp-layer* "\" " layerIssue ". Fix the layer and run again."))
     nil)
    ((null (setq inners (sbp:find-inners outer outerLoop tol)))
     (alert "No closed polylines were found inside the selected outline.")
     nil)
    (t
     (princ (strcat "\nInner closed polylines: " (itoa (length inners))))
     ;; regions from temporary copies (originals stay untouched)
     (setq outerReg (sbp:make-region (sbp:temp-copy oed elev normal)))
     (if (null outerReg)
       (progn (alert "Could not make a region from the outline. Check that it does not cross itself.") nil)
       (progn
         (foreach e inners
           (if (and (setq tmp (sbp:temp-copy (entget e) elev normal))
                    (setq reg (sbp:make-region tmp)))
             (setq innerRegs (cons reg innerRegs))
             (princ (strcat "\nWarning: polyline " (cdr (assoc 5 (entget e)))
                            " could not be made into a region. Skipped."))))
         (foreach e *sbp-temps*
           (if (and (entget e) (= "LWPOLYLINE" (cdr (assoc 0 (entget e))))) (entdel e)))
         (setq ssIn (ssadd))
         (foreach r innerRegs (ssadd r ssIn))
         (setq mark (entlast))
         (if (> (sslength ssIn) 0)
           (command "_.SUBTRACT" outerReg "" ssIn ""))
         (setq regs (vl-remove-if-not
                      '(lambda (x) (and (entget x) (= "REGION" (cdr (assoc 0 (entget x))))))
                      (cons outerReg (sbp:new-entities mark))))
         (setq curves (sbp:explode-regions regs))
         (setq segs (mapcar '(lambda (x) (sbp:curve-segs x normal)) curves))
         (setq segs (if (member nil segs) (list nil) (apply 'append segs)))
         (cond
           ((null regs)
            (alert "Nothing remains after subtracting the inner polylines.") nil)
           ((or (null segs) (member nil segs))
            (alert "The subtracted shape contains unsupported curves.") nil)
           ((null (setq loops (sbp:chain segs tol)))
            (alert "Could not trace the subtracted shape into closed loops.") nil)
           (t
            (setq pieces (sbp:classify loops))
            (foreach piece pieces
              (setq bnd (car piece) holes (cdr piece))
              (if (< (sbp:area bnd) 0.0) (setq bnd (sbp:reverse bnd)))
              (setq holes (mapcar '(lambda (h) (if (> (sbp:area h) 0.0) (sbp:reverse h) h)) holes))
              (setq expected (- (abs (sbp:area bnd))
                                (apply '+ (cons 0.0 (mapcar '(lambda (h) (abs (sbp:area h))) holes)))))
              (setq bnd (sbp:connect bnd holes tol))
              (if origCW (setq bnd (sbp:reverse bnd)))
              ;; start at the outline's first vertex when it survives
              (setq k 0)
              (while (and (< k (length bnd)) (> (sbp:dist (car (nth k bnd)) (car (car outerLoop))) tol))
                (setq k (1+ k)))
              (if (< k (length bnd)) (setq bnd (sbp:rotate bnd k)))
              (if (setq e (sbp:make-lw bnd elev normal))
                (progn
                  (setq results (append results (list e)))
                  (setq actual (vlax-curve-getArea e))
                  (princ (strcat "\nResult area: " (rtos actual 2 6)
                                 "  (outline " (rtos outerArea 2 6)
                                 " - removed " (rtos (- outerArea actual) 2 6) ")"))
                  (if (> (abs (- actual expected)) (max 1e-6 (* 1e-7 outerArea)))
                    (princ (strcat "\nWarning: polyline area differs from the region area "
                                   (rtos expected 2 6) ". Check for overlapping slits."))))))
            (setq unitsNote (cond ((= (getvar "INSUNITS") 4) " (mm2)") ((= (getvar "INSUNITS") 6) " (m2)") (t "")))
            (if (> (length pieces) 1)
              (princ (strcat "\nThe inner polylines split the outline into "
                             (itoa (length pieces)) " pieces; one polyline was made for each.")))
            (princ (strcat "\nCreated on layer \"" *sbp-layer* "\"" unitsNote "."))
            results))))))
)

;;; ================================================================
;;; Command
;;; ================================================================
(defun c:SubtractInnerPolylines (/ *error* sel ent oldEcho oldDelobj)
  (vl-load-com)
  (defun *error* (msg)
    (sbp:cleanup)
    (if oldDelobj (setvar "DELOBJ" oldDelobj))
    (if oldEcho (progn (command-s "_.UNDO" "_E") (setvar "CMDECHO" oldEcho)))
    (if (and msg (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*,*BREAK*,*取り消*")))
      (princ (strcat "\nError: " msg)))
    (princ))
  (while (and (null ent)
              (setq sel (entsel "\nSelect the outer closed polyline: ")))
    (if (sbp:closed-lw-p (entget (car sel)))
      (setq ent (car sel))
      (princ "\nThe selected object is not a closed LWPOLYLINE.")))
  (if ent
    (progn
      (setq oldEcho (getvar "CMDECHO") oldDelobj (getvar "DELOBJ"))
      (setvar "CMDECHO" 0)
      (command "_.UNDO" "_BE")
      (setvar "DELOBJ" 0)
      (sbp:run ent)
      (sbp:cleanup)
      (setvar "DELOBJ" oldDelobj)
      (command "_.UNDO" "_E")
      (setvar "CMDECHO" oldEcho)))
  (princ)
)

(defun c:SUBPOLY () (c:SubtractInnerPolylines))

(princ (strcat "\nSubtractInnerPolylines.lsp v" *sbp-version*
               " loaded. Commands: SubtractInnerPolylines (SUBPOLY)"))
(princ)
