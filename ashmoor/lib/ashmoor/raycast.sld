;; Grid raycasting (DDA) for the first-person view, and line of sight.
(define-library (ashmoor raycast)
  (export cast-ray line-of-sight?)
  (import (scheme base) (ashmoor world))
  (begin
    (define far 1e30)

    ;; What rises by less than this above what hides it is left out. It is about half a pixel.
    (define sliver 0.0008)

    (define cell-by-cell 12) ; tiles within which the top of each cell is told apart, but for open ground

    ;; What is seen from (px, py) along (dx, dy), farthest first, by a viewer whose eyes are
    ;; eye tiles up: walls that rise above what is in front of them, tops of walls lower than
    ;; the eye, and ground other than bare, a tile that is tile:floor if not given. Nothing at limit or beyond is seen, nor
    ;; what lies wholly below lowest, the rise over run of the bottom of the view. The map
    ;; ends in a cliff. (px, py) must be on the map.
    ;; Each is #(distance tile side offset height): the distance along the ray in
    ;; units of its length (so a ray built from a unit facing vector plus a camera-plane
    ;; offset yields the perpendicular distance), the side hit (0 for an x face, 1 for a y
    ;; face), and where on that face it hit, in [0, 1). Side 2 is a top, which has the
    ;; distance of its far edge in place of the offset.
    (define (cast-ray w px py dx dy eye limit lowest . bare)
      (let* ((bare (if (pair? bare) (car bare) tile:floor))
             (tiles (world-tiles w))
             (ww (world-w w))
             (ddx (if (= dx 0) far (abs (/ 1.0 dx))))
             (ddy (if (= dy 0) far (abs (/ 1.0 dy))))
             (mx (exact (floor px)))
             (my (exact (floor py)))
             (i-x (if (< dx 0) -1 1))
             (i-y (if (< dy 0) (- ww) ww))
             (exit-x (* ddx (if (< dx 0) px (- ww px))))
             (exit-y (* ddy (if (< dy 0) py (- (world-h w) py))))
             ;; Just short of the edge, so that rounding cannot step off the map.
             (exit (- (min exit-x exit-y) 1e-6))
             (tallest (- (world-max-height w) eye))
             (first (+ mx (* my ww))))
        (define (height-of tile i) (if (ground-tile? tile) 0 (cell-height w i)))
        (define (face dist tile side height)
          (let ((at (if (= side 0) (+ py (* dist dy)) (+ px (* dist dx)))))
            (vector dist tile side (- at (floor at)) height)))
        ;; The steepest rise from the eye to anything so far, once past (or at) a height.
        (define (rise-to height dist) (/ (- height eye) (max dist 1e-6)))
        ;; Whether the top of cells of this tile and height, from start to dist, is in view.
        (define (top-seen? tile height start dist top)
          (and (not (eq? tile bare)) (< height eye) (> (- (rise-to height dist) (max top (rise-to height start))) sliver)))
        ;; i is the cell the ray is in. tile and below are what fills it and how tall that
        ;; is, unchanged since the ray was start away. Nothing past end can be seen.
        (let loop ((i first)
                   (side-x (* ddx (if (< dx 0) (- px mx) (- (+ mx 1.0) px))))
                   (side-y (* ddy (if (< dy 0) (- py my) (- (+ my 1.0) py))))
                   (end (min limit exit))
                   (tile (bytevector-u8-ref tiles first))
                   (below (height-of (bytevector-u8-ref tiles first) first))
                   (start 0.0) (top lowest) (hits '()))
          (let* ((x-step? (< side-x side-y))
                 (dist (if x-step? side-x side-y)))
            (if (>= dist end)
                (let* ((edge (+ exit 1e-6)) (height (edge-height w))
                       (seen? (top-seen? tile below start end top))
                       (hits (if seen? (cons (vector start tile 2 end below) hits) hits))
                       (top (if seen? (rise-to below end) top)))
                  (if (= end exit)
                      (let* ((face? (and (> height below) (> (rise-to height edge) top)))
                             (hits (if face? (cons (face edge tile:cliff (if (< exit-x exit-y) 0 1) height) hits) hits)))
                        (if (and (< edge limit) (top-seen? tile:cliff height edge limit top))
                            (cons (vector edge tile:cliff 2 limit height) hits)
                            hits))
                      hits))
                (let* ((next (if x-step? (+ i i-x) (+ i i-y)))
                       (next-x (if x-step? (+ side-x ddx) side-x))
                       (next-y (if x-step? side-y (+ side-y ddy)))
                       (next-tile (bytevector-u8-ref tiles next)))
                  (if (and (eq? next-tile tile)
                           (or (eq? tile bare)
                               (and (or (> dist cell-by-cell) (and (ground-tile? tile) (not (eq? tile tile:road))))
                                    (= below (height-of tile next)))))
                      (loop next next-x next-y end tile below start top hits)
                      (let* ((height (height-of next-tile next))
                             (seen? (top-seen? tile below start dist top))
                             (hits (if seen? (cons (vector start tile 2 dist below) hits) hits))
                             (top (if seen? (rise-to below dist) top))
                             (rise (rise-to height dist)))
                        (if (and (> height below) (> (- rise top) sliver))
                            (loop next next-x next-y
                                  (if (> rise 0) (min end (/ tallest rise)) end)
                                  next-tile height dist rise
                                  (cons (face dist next-tile (if x-step? 0 1) height) hits))
                            (loop next next-x next-y end next-tile height dist top hits))))))))))

    ;; True when no wall lies between the two points, which are z0 and z1 tiles up, or at
    ;; eye height on the ground.
    (define (line-of-sight? w x0 y0 x1 y1 . heights)
      (let* ((dx (- x1 x0)) (dy (- y1 y0))
             (z0 (if (pair? heights) (car heights) 0.5))
             (dz (if (pair? heights) (- (cadr heights) z0) 0.0))
             (steps (exact (ceiling (* 4 (max (abs dx) (abs dy)))))))
        (let loop ((i 1))
          (or (>= i steps)
              (let* ((t (/ i steps)) (x (+ x0 (* t dx))) (y (+ y0 (* t dy))))
                (and (or (not (solid? w x y))
                         (>= (+ z0 (* t dz)) (ground-height w x y)))
                     (loop (+ i 1))))))))))
