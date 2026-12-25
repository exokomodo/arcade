(import (scheme base) (scheme inexact) (check) (kaiju sphere) (kaiju attack))

;; Fire gauge: 1 is full.
(define (hold-fire gauge want? seconds)
  (do ((i 0 (+ i 1)) (g gauge (gauge-step g want? (/ 1.0 60.0)))) ((>= i (* 60 seconds)) g)))
(define spent (hold-fire full-gauge #t 5))
(check-true "breathes from full" (gauge-burning? (hold-fire full-gauge #t 1)))
(check-true "drains" (< (gauge-level (hold-fire full-gauge #t 1)) 0.7))
(check-false "runs out" (gauge-burning? spent))
(check-false "holding on doesn't restart it" (gauge-burning? (hold-fire full-gauge #t 9)))
(check-true "recharges when released" (> (gauge-level (hold-fire spent #f 8)) 0.99))
(check-false "a sip isn't enough to restart" (gauge-burning? (gauge-step (hold-fire spent #f 0.7) #t 0.016)))
(check-true "a rest is" (gauge-burning? (gauge-step (hold-fire spent #f 4) #t 0.016)))
(check-true "never leaves 0 to 1" (<= 0.0 (gauge-level spent) (gauge-level (hold-fire full-gauge #f 5)) 1.0))

;; Flames: a cone in front, in body heights.
(check-true "burns ahead" (in-flames? 0.0 1.5 0.0))
(check-true "wider further out" (in-flames? 0.5 2.0 0.0))
(check-false "narrow near the mouth" (in-flames? 0.5 0.6 0.0))
(check-false "not behind" (in-flames? 0.0 -0.5 0.0))
(check-false "not past its reach" (in-flames? 0.0 3.0 0.0))
(check-true "big things are easier to reach" (in-flames? 0.0 3.0 0.9))

;; A tap is a hop. A full charge still leaves the planet at 250 m, and not much sooner.
(check-true "tap is under half a body" (<= 0.2 (jump-bodies 0.0) 0.5))
(check-true "half charge is modest" (< 1.0 (jump-bodies 0.5) 4.0))
(check-near "full charge" 8.0 (jump-bodies 1.0))

;; Aiming at a point on the ground gives the direction the kaiju has to face.
(let* ((fr (make-frame #(0.0 1.0 0.0) #(0.0 0.0 1.0))) (r (planet-radius)) (cam (make-camera fr r 48.0 1280.0 720.0)))
  (for-each
   (lambda (angle)
     (let* ((up (frame-up (frame-walk fr (sin angle) (cos angle) (/ 10.0 r)))) (p (project cam (scale up r)))
            (got (aim-angle cam fr r (vector-ref p 0) (vector-ref p 1))))
       (check-true "aims at the cursor" (< (abs (- (cos got) (cos angle))) 0.01))
       (check-true "on the right side" (< (abs (- (sin got) (sin angle))) 0.01))))
   '(0.0 0.8 1.6 2.6 -0.8 -2.0)))
(check-done)
