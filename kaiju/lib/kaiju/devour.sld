;; Eating a world: crack its crust, tear it open, and swallow the core. It is measured in seconds of work, from 0 to
;; `eat-seconds`, however big the kaiju and the world are, so nothing gets it done faster. (kaiju solar) lists the worlds.
(define-library (kaiju devour)
  (export eat-seconds eat-step step-share eat-more eat-less eat-heal
          core-share world-solid defense-gap defense-from defense-speed)
  (import (scheme base) (scheme inexact) (kaiju sphere))
  (begin
    (define step-seconds 45.0)
    (define eat-seconds (* 3 step-seconds))
    (define step-names '(crack tear swallow))
    (define (step-number done) (max 0 (min 2 (exact (floor (/ done step-seconds))))))
    (define (eat-step done) (list-ref step-names (step-number done)))
    (define (step-share done) (- (/ done step-seconds) (step-number done))) ; 0 to 1 through this step

    (define (eat-more done dt) (min eat-seconds (+ done dt)))
    ;; A blow to the kaiju sets it back, but never undoes a step.
    (define (eat-less done seconds) (max (* step-seconds (step-number done)) (- done seconds)))
    ;; Left alone, a world closes up again, step by step.
    (define (eat-heal done dt) (max 0.0 (- done dt)))

    ;; Once it is open, the kaiju gets in between the pieces, as far as the core.
    (define core-share 0.35)
    (define (world-solid done radius) (if (eq? 'swallow (eat-step done)) (* core-share radius) radius))

    ;; Whatever lives there throws something from orbit every few seconds. It comes from this many body heights away, as
    ;; many a second as below, so there is time to roll or swat it.
    (define defense-gap 8.0)
    (define defense-speed 5.0)
    ;; Out from the world, and up to 60 degrees to a side, by two numbers from 0 to 1.
    (define (defense-from out turn tilt)
      (let* ((fr (make-frame out (if (< (abs (vector-ref out 1)) 0.9) #(0.0 1.0 0.0) #(1.0 0.0 0.0)))) (a (* 2.0 pi turn)) (b (* (/ pi 3.0) tilt)))
        (normalize (add (scale out (cos b)) (scale (add (scale (frame-ahead fr) (cos a)) (scale (frame-right fr) (sin a))) (sin b))))))))
