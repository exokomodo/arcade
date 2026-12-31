;; Draws the real cartridge's crypt to compare a Lantern-Child's view with another's.
;; include resolves against the runfiles root, where Bazel runs tests.
(import (scheme base) (check))
(include "ashmoor/main.scm")

(define reds '())
(define base-sprite km/sprite)
;; Arguments 13 to 16 of a tinted sprite are its color.
(set! km/sprite (lambda args
                  (when (>= (length args) 16)
                    (set! reds (cons (list-ref args 12) reds)))
                  (apply base-sprite args)))
(set! km/time (lambda () 0.0)) ; hold every flicker still
;; Without light pools, which can wash a color out to 255 in either view.
(set! light-boost (lambda (x y) '(0 0 0)))

;; Red of each wall column and billboard, seen from one spot.
(define (view race depth)
  (start-run! game 42 (car classes) race)
  (game-teleport! game 111.5 114.5 (* 0.5 pi))
  (game-key! game 'e)
  (do ((d 1 (+ d 1))) ((= d depth)) (game-descend-crypt! game))
  (let ((a (game-angle game)))
    (game-set-creatures!
      game (list (make-creature 'skeleton (+ (game-px game) (* 1.5 (cos a)))
                                (+ (game-py game) (* 1.5 (sin a)))))))
  (sync-lights!)
  (set! reds '())
  (draw-walls)
  (let ((walls reds))
    (set! reds '())
    (draw-billboards)
    (list walls reds)))

(define (sum xs) (apply + xs))

(km-init)
(for-each
  (lambda (depth)
    (let ((plain (view 'tide-born depth)) (sighted (view 'lantern-child depth)))
      (check-true "walls were drawn" (pair? (car plain)))
      (check-equal "same scene" (length (cadr plain)) (length (cadr sighted)))
      (check-true "walls are brighter" (> (sum (car sighted)) (sum (car plain))))
      (check-true "foes are brighter" (> (sum (cadr sighted)) (sum (cadr plain))))
      (check-true "never darker" (let loop ((a (car sighted)) (b (car plain)))
                                   (or (null? a) (and (>= (car a) (car b)) (loop (cdr a) (cdr b))))))))
  '(1 2 3))

(check-done)
