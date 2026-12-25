(import (scheme base) (scheme inexact) (check) (kaiju space))

(define step (/ 1.0 60.0))
;; Flies for `seconds`, or until `done?`, and returns the seconds it took.
(define (fly! f seconds x y boost? . done?)
  (let loop ((t 0.0))
    (if (or (>= t (- seconds 0.001)) (and (pair? done?) ((car done?) f)))
        t
        (begin (flight-step! f x y boost? #f step) (loop (+ t step))))))
(define (whole-trip boost?) (let ((f (make-flight))) (fly! f 200.0 0.0 0.0 boost? arrived?)))

;; Pacing.
(check-true "a trip takes 60 to 90 seconds" (< 60.0 (whole-trip #f) 90.0))
(check-true "boosting is much faster" (< 25.0 (whole-trip #t) 50.0))

;; Steering.
(let ((f (make-flight)))
  (fly! f 1.0 1.0 0.0 #f)
  (check-true "steers right" (> (flight-x f) 1.5))
  (fly! f 60.0 1.0 0.0 #f)
  (check-true "but not out of the belt" (<= (flight-x f) lane)))
(let ((f (make-flight)) (g (make-flight)))
  (fly! f 3.0 0.0 -1.0 #f) (fly! g 3.0 0.0 1.0 #f)
  (check-true "braking slows it, but it never stops" (< 1.0 (flight-y f) (- (flight-y g) 1.0))))
(let ((f (make-flight)))
  (fly! f 3.0 1.0 0.0 #f)
  (fly! f 200.0 0.0 0.0 #f arrived?)
  (check-true "the destination pulls it in" (< (abs (flight-x f)) 0.5)))

;; Dodging is quick, safe, and can't be repeated at once.
(let ((f (make-flight)))
  (flight-step! f 1.0 0.0 #f #t step)
  (check-true "safe while dodging" (flight-safe? f))
  (fly! f 0.7 0.0 0.0 #f)
  (let ((x (flight-x f)))
    (check-true "a dodge moves far" (> x 1.5))
    (check-true "and says when it's ready" (not (dodge-ready? f)))
    (flight-step! f 1.0 0.0 #f #t step)
    (check-true "no second dodge yet" (< (- (flight-x f) x) 0.1))
    (fly! f 1.5 0.0 0.0 #f)
    (check-true "ready again" (dodge-ready? f))
    (check-false "and no longer safe" (flight-safe? f))))

;; The belt comes from the seed.
(define (row-data seed n) (map (lambda (r) (list (rock-kind r) (rock-x r) (rock-y r) (rock-radius r))) (make-row seed n)))
(define (belt seed) (let loop ((n 0) (out '())) (if (= n rows) out (loop (+ n 1) (append (make-row seed n) out)))))
(check-equal "same seed, same belt" (row-data 7 20) (row-data 7 20))
(check-false "another seed, another belt" (equal? (map rock-x (belt 7)) (map rock-x (belt 8))))
(let ((all (belt 3)))
  (check-true "has every kind" (and (memq 'pebble (map rock-kind all)) (memq 'small (map rock-kind all)) (memq 'big (map rock-kind all))))
  (check-true "leaves room at both ends"
              (and (> (apply min (map rock-y all)) 6.0) (< (apply max (map rock-y all)) (- trip-length 8.0)))))

;; Touching, relative to the kaiju's size.
(let ((f (make-flight)))
  (check-true "touches" (touches? f (make-rock 'big 1.0 0.0 1.0) 1.0))
  (check-false "misses" (touches? f (make-rock 'big 1.6 0.0 1.0) 1.0))
  (check-true "a grown kaiju is easier to hit" (touches? f (make-rock 'big 1.6 0.0 1.0) 3.0))
  (check-true "big rocks hurt more" (> (rock-damage (make-rock 'big 0.0 0.0 1.5)) (rock-damage (make-rock 'small 0.0 0.0 0.4)) 0.0))
  (check-near "pebbles don't" 0.0 (rock-damage (make-rock 'pebble 0.0 0.0 0.15)))
  ;; A hit slows it, knocks it aside, and is followed by a moment of safety.
  (fly! f 3.0 0.0 0.0 #f)
  (let ((y (flight-y f)) (g (make-flight)))
    (bump! f (make-rock 'big 0.5 (+ y 1.0) 1.0))
    (check-true "safe after a hit" (flight-safe? f))
    (fly! f 0.5 0.0 0.0 #f)
    (check-true "slowed" (< (- (flight-y f) y) 0.7))
    (check-true "pushed away" (< (flight-x f) -0.2))
    (fly! f 3.0 0.0 0.0 #f)
    (check-false "it wears off" (flight-safe? f))))

(check-done)
