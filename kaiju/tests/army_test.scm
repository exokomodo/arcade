(import (scheme base) (scheme inexact) (check) (kaiju sphere) (kaiju army))

;; Growing: meals are digested at a limited pace, and the stomach only holds so much.
(define (digest-for meal seconds)
  (let loop ((i 0) (meal meal) (gained 0.0))
    (if (>= i (* 60 seconds))
        (cons gained meal)
        (call-with-values (lambda () (digest meal (/ 1.0 60.0)))
          (lambda (growth left) (loop (+ i 1) left (+ gained growth)))))))
(check-true "a feast doesn't explode" (< (car (digest-for (add-meal 0.0 50.0) 5)) 0.12))
(check-true "a snack is all used" (< (abs (- 0.01 (car (digest-for (add-meal 0.0 0.01) 10)))) 1e-6))
(check-true "nonstop eating triples in one to three minutes"
            (< 60.0 (/ (log 3.0) (car (digest-for 1e9 1))) 180.0))

;; What comes depends on size and on how much trouble the kaiju has caused.
(check-equal "calm" 0 (wanted-units 0.0))
(check-true "more alert, more units" (< (wanted-units 1.0) (wanted-units 3.0) (wanted-units 5.0)))
(check-equal "small kaiju meet tanks" 'tank (pick-kind 8.0 0.99))
(check-equal "then helicopters too" 'helicopter (pick-kind 60.0 0.99))
(check-equal "then jets" 'jet (pick-kind 250.0 0.99))

;; Tanks close in, stop at range, and open fire.
(define here #(0.0 1.0 0.0))
(define (gap u) (* (planet-radius) (acos (min 1.0 (dot here (unit-up u))))))
(define fr (make-frame here #(0.0 0.0 1.0)))
(define (run! unit seconds height)
  (let loop ((i 0) (shots 0))
    (if (>= i (* 60 seconds))
        shots
        (loop (+ i 1) (+ shots (if (unit-step! unit here height (/ 1.0 60.0)) 1 0))))))
(let* ((tank (make-unit 'tank (frame-up (frame-walk fr 0.0 1.0 (/ 200.0 (planet-radius)))) 8.0 0.5)) (start (gap tank)))
  (check-equal "too far to shoot" 0 (run! tank 3 8.0))
  (check-true "closes in" (< (gap tank) start))
  (let ((shots (run! tank 30 8.0)))
    (check-true "fires, but not constantly" (< 2 shots 20))
    (check-true "keeps some distance" (> (gap tank) 10.0))))
(let ((heli (make-unit 'helicopter (frame-up (frame-walk fr 1.0 0.0 (/ 300.0 (planet-radius)))) 60.0 0.5)))
  (run! heli 20 60.0)
  (check-true "helicopters fly" (> (unit-altitude heli 60.0) 20.0))
  (check-true "and stay near" (< 20.0 (gap heli) 250.0)))
(let* ((jet (make-unit 'jet (frame-up (frame-walk fr 1.0 0.0 (/ 900.0 (planet-radius)))) 250.0 0.5)) (near 1e9) (far 0.0))
  (do ((i 0 (+ i 1))) ((= i 1800))
    (unit-step! jet here 250.0 (/ 1.0 60.0))
    (set! near (min near (gap jet)))
    (when (> i 900) (set! far (max far (gap jet)))))
  (check-true "jets pass overhead" (< near 250.0))
  (check-true "and come around again" (< 300.0 far 3000.0)))

;; The same shell hurts a giant less.
(check-true "tank shells fade" (> (hit-damage 'tank 8.0) (* 2.5 (hit-damage 'tank 80.0))))
(check-true "nothing kills in one hit" (< (hit-damage 'tank 8.0) 20.0))

;; Defeat costs growth but never a stage.
(check-true "loses some" (< (height-after-defeat 70.0) 70.0))
(check-near "keeps the stage" 25.0 (height-after-defeat 26.0))
(check-near "even the last one" 2500.0 (height-after-defeat 2500.0))
(check-near "or the start" 8.0 (height-after-defeat 8.5))
(check-done)
