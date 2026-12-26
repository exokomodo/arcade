;; Growth limits, and the people who object to being eaten.
(define-library (kaiju army)
  (export add-meal digest
          make-unit unit-kind unit-up unit-heading unit-altitude unit-step! unit-size unit-ground?
          wanted-units pick-kind hit-damage height-after-defeat)
  (import (scheme base) (scheme inexact) (kaiju sphere))
  (begin
    ;; A meal is growth waiting to happen, as a fraction of height.
    (define stomach 0.10)
    (define digestion 0.011) ; per second, so nonstop eating triples height in 100 seconds
    (define (add-meal meal more) (min stomach (+ meal more)))
    ;; Returns growth now and the meal left.
    (define (digest meal dt)
      (let ((now (min meal (* digestion dt)))) (values now (- meal now))))

    (define-record-type <unit>
      (%make-unit kind up heading reload roll)
      unit?
      (kind unit-kind)
      (up unit-up unit-up-set!)                ; unit vector over the planet
      (heading unit-heading unit-heading-set!) ; unit tangent
      (reload unit-reload unit-reload-set!)    ; seconds until it can fire
      (roll unit-roll))                        ; 0 to 1, so units don't move in lockstep

    ;; #(size speed range reload damage reference-height). Sizes in meters. Against a big kaiju,
    ;; range and speed stretch so units stay in the fight.
    (define (stats kind)
      (case kind
        ((tank) #(7.0 13.0 42.0 3.2 7.0 8.0))
        ((helicopter) #(13.0 30.0 80.0 3.6 7.0 40.0))
        (else #(19.0 130.0 150.0 2.4 8.0 120.0))))
    (define (stat unit i) (vector-ref (stats (unit-kind unit)) i))
    (define (unit-size unit) (stat unit 0))
    (define (unit-ground? unit) (eq? (unit-kind unit) 'tank))
    (define (range unit height) (max (stat unit 2) (* 1.7 height)))
    (define (speed unit height)
      (max (stat unit 1) (* (case (unit-kind unit) ((tank) 0.2) ((helicopter) 0.6) (else 0.9)) height)))
    (define (unit-altitude unit height)
      (case (unit-kind unit)
        ((tank) 0.0)
        ((helicopter) (max 22.0 (* (+ 0.7 (* 0.3 (unit-roll unit))) height)))
        (else (max 60.0 (* (+ 1.3 (* 0.4 (unit-roll unit))) height)))))

    (define (toward from to) ; unit tangent at `from` pointing at `to`
      (let ((d (add to (scale from (- (dot to from))))))
        (if (< (dot d d) 1e-16) (frame-ahead (make-frame from #(0.31 0.42 0.85))) (normalize d))))

    (define (make-unit kind up height roll)
      (%make-unit kind up (frame-ahead (make-frame up #(0.31 0.42 0.85))) (+ 0.5 (* 2.0 roll)) roll))

    ;; Move for dt seconds against a kaiju standing at `target`. Returns #t when it fires.
    (define (unit-step! unit target height dt)
      (let* ((up (unit-up unit)) (reach (range unit height)) (roll (unit-roll unit))
             (away (* (planet-radius) (acos (max -1.0 (min 1.0 (dot up target))))))
             (at-it (toward up target)) (across (cross up at-it))
             (want (case (unit-kind unit)
                     ;; Drive in, hold at range, and back off if the kaiju gets close.
                     ((tank) (cond ((> away (* (+ 0.6 (* 0.3 roll)) reach)) at-it)
                                   ((< away (* 0.35 reach)) (scale at-it -1.0))
                                   (else #f)))
                     ;; Circle.
                     ((helicopter)
                      (normalize (add (scale at-it (max -1.0 (min 1.0 (/ (- away (* 0.65 reach)) (* 0.3 reach)))))
                                      (scale across (if (< roll 0.5) 0.7 -0.7)))))
                     ;; Fly straight through, then turn around for another pass.
                     (else (if (or (> away (* 2.5 reach)) (> (dot (unit-heading unit) at-it) 0.6)) at-it (unit-heading unit)))))
             (turning (min 1.0 (* dt (if (eq? (unit-kind unit) 'jet) 1.6 3.0))))
             (heading (if want
                          (let ((h (add (scale (unit-heading unit) (- 1.0 turning)) (scale want turning))))
                            (if (< (dot h h) 1e-6) (cross up want) h))
                          (unit-heading unit)))
             (fr (make-frame up heading))
             (moved (if want (frame-walk fr 0.0 1.0 (/ (* (speed unit height) dt) (planet-radius))) fr)))
        (unit-up-set! unit (frame-up moved))
        (unit-heading-set! unit (frame-ahead moved))
        (unit-reload-set! unit (- (unit-reload unit) dt))
        (and (<= (unit-reload unit) 0.0) (< away reach)
             (begin (unit-reload-set! unit (* (stat unit 3) (+ 0.8 (* 0.4 roll)))) #t))))

    ;; Alert runs from 0 to 5.
    (define (wanted-units alert) (exact (floor (* 1.7 alert))))
    (define (pick-kind height roll)
      (let ((kinds (cond ((< height 25.0) '(tank)) ((< height 80.0) '(tank helicopter))
                         ((< height 200.0) '(tank helicopter jet)) (else '(helicopter jet)))))
        (list-ref kinds (exact (floor (* roll (length kinds)))))))
    ;; Out of 100.
    (define (hit-damage kind height)
      (let ((s (stats kind))) (* (vector-ref s 4) (min 1.0 (sqrt (/ (vector-ref s 5) height))))))

    (define (height-after-defeat height)
      (let loop ((floor-height 8.0) (stages '(25.0 80.0 250.0 800.0 2500.0)))
        (if (and (pair? stages) (>= height (car stages)))
            (loop (car stages) (cdr stages))
            (max floor-height (* 0.8 height)))))))
