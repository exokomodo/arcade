;; Grid raycasting (DDA) for the first-person view, and line of sight.
(define-library (ashmoor raycast)
  (export cast-ray line-of-sight?)
  (import (scheme base) (ashmoor world))
  (begin
    (define far 1e30)
    (define max-steps 64)

    ;; Casts from (px, py) along (dx, dy). Returns four values: the distance
    ;; along the ray in units of its length (so a ray built from a unit facing
    ;; vector plus a camera-plane offset yields the perpendicular distance),
    ;; the tile hit, the side hit (0 for an x face, 1 for a y face), and where
    ;; on that face it hit, in [0, 1).
    (define (cast-ray w px py dx dy)
      (let* ((ddx (if (= dx 0) far (abs (/ 1.0 dx))))
             (ddy (if (= dy 0) far (abs (/ 1.0 dy))))
             (mx0 (exact (floor px)))
             (my0 (exact (floor py)))
             (sx (if (< dx 0) -1 1))
             (sy (if (< dy 0) -1 1)))
        (let loop ((mx mx0) (my my0)
                   (side-x (if (< dx 0) (* (- px mx0) ddx) (* (- (+ mx0 1.0) px) ddx)))
                   (side-y (if (< dy 0) (* (- py my0) ddy) (* (- (+ my0 1.0) py) ddy)))
                   (n 0))
          (let* ((x-step? (< side-x side-y))
                 (nx (if x-step? (+ mx sx) mx))
                 (ny (if x-step? my (+ my sy)))
                 (dist (if x-step? side-x side-y))
                 (t (tile-at w nx ny)))
            (if (or (not (= t tile:floor)) (>= n max-steps))
                (let ((hit (if x-step? (+ py (* dist dy)) (+ px (* dist dx)))))
                  (values dist t (if x-step? 0 1) (- hit (floor hit))))
                (if x-step?
                    (loop nx ny (+ side-x ddx) side-y (+ n 1))
                    (loop nx ny side-x (+ side-y ddy) (+ n 1))))))))

    ;; True when no solid cell lies on the segment between the two points.
    (define (line-of-sight? w x0 y0 x1 y1)
      (let* ((dx (- x1 x0)) (dy (- y1 y0))
             (steps (exact (ceiling (* 4 (max (abs dx) (abs dy)))))))
        (let loop ((i 1))
          (or (>= i steps)
              (let ((t (/ i steps)))
                (and (not (solid? w (+ x0 (* t dx)) (+ y0 (* t dy))))
                     (loop (+ i 1))))))))))
