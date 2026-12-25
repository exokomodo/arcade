;; Attack rules shared by every kaiju: distances are in body heights.
(define-library (kaiju attack)
  (export full-gauge gauge-level gauge-burning? gauge-step gauge-step-scaled
          claw-ahead claw-reach tail-reach flame-length in-flames? in-flames-scaled? jump-bodies aim-angle)
  (import (scheme base) (scheme inexact) (kaiju sphere))
  (begin
    ;; The fire gauge is #(level burning? released? rest). It refills only after letting go.
    (define burn-seconds 2.5)
    (define refill-seconds 5.0)
    (define rest-seconds 0.5)  ; pause before refilling
    (define spark 0.2)         ; level needed to start a new breath
    (define full-gauge (vector 1.0 #f #t 0.0))
    (define (gauge-level g) (vector-ref g 0))
    (define (gauge-burning? g) (vector-ref g 1))
    (define (gauge-step-scaled g want? dt drain-rate refill-rate)
      (let* ((level (vector-ref g 0)) (burning? (vector-ref g 1)) (rest (vector-ref g 3))
             (released? (or (vector-ref g 2) (not want?))))
        (if (and want? (> level 0.0) (or burning? (and released? (>= level spark))))
            (let ((left (max 0.0 (- level (/ (* dt drain-rate) burn-seconds)))))
              (vector left (> left 0.0) #f rest-seconds))
            (vector (if (or want? (> rest 0.0)) level (min 1.0 (+ level (/ (* dt refill-rate) refill-seconds))))
                    #f released? (if want? rest (max 0.0 (- rest dt)))))))
    (define (gauge-step g want? dt) (gauge-step-scaled g want? dt 1.0 1.0))

    (define claw-ahead 0.7) ; claws hit around a spot this far in front
    (define claw-reach 0.42)
    (define tail-reach 0.8) ; the tail hits all around

    ;; Is a thing of `radius` at `side`, `front` from the kaiju's center in the flames?
    (define flame-length 2.4)
    (define (in-flames-scaled? side front radius len-mult width-mult)
      (and (> (+ front radius) 0.4)
           (< (- (sqrt (+ (* side side) (* front front))) radius) (* flame-length len-mult))
           (< (abs side) (+ radius (* width-mult (+ 0.12 (* 0.3 (max 0.0 (- front 0.4)))))))))
    (define (in-flames? side front radius) (in-flames-scaled? side front radius 1.0 1.0))

    ;; Charge from 0 to 1 gives jump height. A tap is a hop, and most of the range is at the top.
    ;; A tap is as high on every planet, and a full charge pushes off as hard.
    (define (jump-bodies charge)
      (let ((hop (* 0.35 (pull)))) (+ hop (* (- 8.0 hop) charge charge))))

    ;; Which way to face, clockwise from the top of the screen, to look at a screen point on the
    ;; ground around a kaiju at radius r.
    (define (aim-angle cam fr r mx my)
      (let* ((axis (lambda (i) (vector (vector-ref cam i) (vector-ref cam (+ i 1)) (vector-ref cam (+ i 2)))))
             (k (vector-ref cam 12))
             (ray (add (axis 9) (add (scale (axis 3) (/ (- mx (vector-ref cam 13)) k))
                                     (scale (axis 6) (/ (- (vector-ref cam 14) my) k)))))
             (eye (camera-eye cam)) (up (frame-up fr))
             (fall (- (dot ray up)))
             ;; A cursor above the horizon still has a direction: far away.
             (t (/ (- (dot eye up) r) (max fall 0.05)))
             (hit (add eye (scale ray t))))
        (atan (dot hit (frame-right fr)) (dot hit (frame-ahead fr)))))))
