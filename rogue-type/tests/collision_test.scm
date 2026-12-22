(import (scheme base) (check) (rogue-type collision))

(check-true "overlapping rectangles" (aabb-overlap? 0 0 10 10 5 5 10 10))
(check-false "separated rectangles" (aabb-overlap? 0 0 10 10 20 20 10 10))
(check-false "edge-touching rectangles (open boundary)" (aabb-overlap? 0 0 10 10 10 0 10 10))
(check-true "contained rectangles" (aabb-overlap? 0 0 20 20 5 5 5 5))
(check-false "horizontal-only overlap" (aabb-overlap? 0 0 10 10 5 20 10 10))
(check-false "vertical-only overlap" (aabb-overlap? 0 0 10 10 20 5 10 10))

(check-true "point inside" (point-in-rect? 15 15 10 10 20 20))
(check-true "point on near corner" (point-in-rect? 10 10 10 10 20 20))
(check-true "point on far corner" (point-in-rect? 30 30 10 10 20 20))
(check-false "point before" (point-in-rect? 5 5 10 10 20 20))
(check-false "point after" (point-in-rect? 35 35 10 10 20 20))

(let ((b (make-body 0 0 10 10 3)))
  (check-false "surviving hit" (body-hit! b 2))
  (check-equal "hp drops" 1 (body-hp b))
  (check-true "killing hit" (body-hit! b 2))
  (check-false "dead" (body-alive? b)))

(check-done)
