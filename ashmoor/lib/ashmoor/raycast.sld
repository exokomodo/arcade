;; Grid raycasting (DDA) for the first-person view, and line of sight.
(define-library (ashmoor raycast)
  (export cast-ray line-of-sight?)
  (import (scheme base) (ashmoor world))
  (begin
    (define far 1e30)

    ;; Every wall seen from (px, py) along (dx, dy), farthest first: the nearest, and each
    ;; one behind it that rises above those in front to a viewer whose eyes are eye tiles up.
    ;; Walls at limit or beyond are left out, and the map ends in a cliff. (px, py) must be
    ;; on the map. Each is #(distance tile side offset height): the distance along the ray in
    ;; units of its length (so a ray built from a unit facing vector plus a camera-plane
    ;; offset yields the perpendicular distance), the side hit (0 for an x face, 1 for a y
    ;; face), and where on that face it hit, in [0, 1).
    (define (cast-ray w px py dx dy eye limit)
      (let* ((tiles (world-tiles w))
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
             (tallest (- (world-max-height w) eye)))
        (define (hit dist tile side height)
          (let ((at (if (= side 0) (+ py (* dist dy)) (+ px (* dist dx)))))
            (vector dist tile side (- at (floor at)) height)))
        ;; i is the cell the ray is in, below how tall that cell is, and top the steepest
        ;; rise so far from the eye to the top of a wall. Nothing past end can be seen.
        (let loop ((i (+ mx (* my ww)))
                   (side-x (* ddx (if (< dx 0) (- px mx) (- (+ mx 1.0) px))))
                   (side-y (* ddy (if (< dy 0) (- py my) (- (+ my 1.0) py))))
                   (end (min limit exit)) (below 0) (top (- far)) (hits '()))
          (let* ((x-step? (< side-x side-y))
                 (dist (if x-step? side-x side-y)))
            (if (>= dist end)
                (let ((edge (+ exit 1e-6)) (height (edge-height w)))
                  (if (and (= end exit) (> height below) (> (/ (- height eye) edge) top))
                      (cons (hit edge tile:cliff (if (< exit-x exit-y) 0 1) height) hits)
                      hits))
                (let* ((next (if x-step? (+ i i-x) (+ i i-y)))
                       (next-x (if x-step? (+ side-x ddx) side-x))
                       (next-y (if x-step? side-y (+ side-y ddy)))
                       (tile (bytevector-u8-ref tiles next)))
                  (if (or (eq? tile tile:floor) (eq? tile tile:road))
                      (loop next next-x next-y end 0 top hits)
                      (let* ((height (cell-height w next))
                             (rise (/ (- height eye) (max dist 1e-6))))
                        (if (and (> height below) (> rise top))
                            (loop next next-x next-y
                                  (if (> rise 0) (min end (/ tallest rise)) end)
                                  height rise (cons (hit dist tile (if x-step? 0 1) height) hits))
                            (loop next next-x next-y end height top hits))))))))))

    ;; True when no solid cell lies on the segment between the two points.
    (define (line-of-sight? w x0 y0 x1 y1)
      (let* ((dx (- x1 x0)) (dy (- y1 y0))
             (steps (exact (ceiling (* 4 (max (abs dx) (abs dy)))))))
        (let loop ((i 1))
          (or (>= i steps)
              (let ((t (/ i steps)))
                (and (not (solid? w (+ x0 (* t dx)) (+ y0 (* t dy))))
                     (loop (+ i 1))))))))))
