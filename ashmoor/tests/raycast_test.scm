(import (scheme base) (check) (ashmoor world) (ashmoor raycast))

(define town (make-town))

(define (cast x y dx dy)
  (call-with-values (lambda () (cast-ray town x y dx dy)) list))

;; North from the spawn, the shrine's south face is at y = 8.
(let ((hit (cast 11.5 13.5 0 -1)))
  (check-near "shrine distance" 5.5 (car hit))
  (check-equal "shrine tile" tile:shrine (cadr hit))
  (check-equal "y face" 1 (caddr hit))
  (check-near "hit mid-face" 0.5 (list-ref hit 3)))

;; East from the spawn, the cliff wall begins at x = 23.
(let ((hit (cast 11.5 13.5 1 0)))
  (check-near "cliff distance" 11.5 (car hit))
  (check-equal "cliff tile" tile:cliff (cadr hit))
  (check-equal "x face" 0 (caddr hit)))

;; A ray built as facing + camera-plane offset reports perpendicular distance.
(let ((hit (cast 11.5 13.5 1 0.5)))
  (check-true "perpendicular distance is at most the x span" (<= (car hit) 11.5)))

;; South from just above the door.
(check-equal "door tile" tile:door (cadr (cast 11.5 14.5 0 1)))

(check-true "clear sight to the square" (line-of-sight? town 11.5 13.5 11.5 8.5))
(check-false "the shrine blocks sight" (line-of-sight? town 11.5 13.5 11.5 5.5))

(check-done)
