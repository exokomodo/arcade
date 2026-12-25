(import (scheme base) (scheme inexact) (check) (kaiju sphere))

(define (walk-lap fr mx my steps)
  (let loop ((fr fr) (n steps))
    (if (= n 0) fr (loop (frame-walk fr mx my (/ (* 2.0 pi) steps)) (- n 1)))))
(define (same? a b) (> (dot a b) (- 1.0 1e-9)))
(define (check-lap name start mx my)
  (let ((end (walk-lap start mx my 2000)))
    (check-true (string-append name ": back at the start") (same? (frame-up start) (frame-up end)))
    (check-true (string-append name ": same heading") (same? (frame-ahead start) (frame-ahead end)))))

(define equator (make-frame #(1.0 0.0 0.0) #(0.0 1.0 0.0)))
(check-lap "over both poles" equator 0.0 1.0)
(check-lap "sideways over nothing special" equator 1.0 0.0)
(check-lap "diagonal" (make-frame #(0.3 -0.8 0.5) #(1.0 0.2 0.1)) 0.6 0.8)

;; A quarter lap ahead from the equator reaches the pole, still facing over it.
(let ((pole (frame-walk equator 0.0 1.0 (/ pi 2.0))))
  (check-near "at the pole" 1.0 (vector-ref (frame-up pole) 1))
  (check-near "facing onward" -1.0 (vector-ref (frame-ahead pole) 0)))

;; A long wandering walk keeps the frame square.
(let loop ((fr equator) (n 0))
  (if (< n 3000)
      (loop (frame-turn (frame-walk fr (cos (* 0.1 n)) (sin (* 0.1 n)) 0.01) 0.02) (+ n 1))
      (begin
        (check-near "unit up" 1.0 (dot (frame-up fr) (frame-up fr)))
        (check-near "unit ahead" 1.0 (dot (frame-ahead fr) (frame-ahead fr)))
        (check-near "ahead is level" 0.0 (dot (frame-up fr) (frame-ahead fr))))))
(let ((turned (frame-turn equator (/ pi 2.0))))
  (check-true "a clockwise quarter turn faces right" (same? (frame-ahead turned) (frame-right equator))))

;; Highest point of a full 8-body jump, or #f if it is still rising 100 radii out.
(define (apex height)
  (let loop ((r (planet-radius)) (v (jump-speed height 8.0)))
    (cond ((<= v 0.0) (- r (planet-radius)))
          ((> r (* 100.0 (planet-radius))) #f)
          (else (call-with-values (lambda () (fall-step r v (* 0.00002 r))) loop)))))
(check-true "a hatchling's jump is close to 8 bodies" (< 64.0 (apex 8.0) 68.0))
;; Energy: apex = kh / (1 - kh / R), so 4000 m from a 166.67 m kaiju's 1333.33 m jump.
(check-true "weaker gravity stretches a big jump" (< 3990.0 (apex (/ 4000.0 24.0)) 4010.0))
(check-true "240 m falls back" (< (jump-speed 240.0 8.0) (escape-speed (planet-radius))))
(check-false "260 m never comes down" (apex 260.0))
(check-near "250 m is the threshold" (escape-speed (planet-radius)) (jump-speed 250.0 8.0))

;; Bigger planets pull harder, by the same amount per meter of radius, and take a bigger kaiju to leave.
(for-each
 (lambda (radius leave)
   (use-planet-radius! radius)
   (check-near "height to leave" leave (height-to-leave))
   (check-near "is where a full jump escapes" (escape-speed (planet-radius)) (jump-speed leave 8.0))
   (check-false "a bit more never comes down" (apex (* 1.04 leave)))
   (check-true "a bit less does" (apex (* 0.96 leave)))
   (call-with-values (lambda () (fall-step radius 0.0 1.0))
     (lambda (r v) (check-true "gravity" (< (abs (+ v (* 10.0 (pull)))) 0.1)))))
 '(1000.0 4000.0 6000.0 2000.0) '(62.5 1000.0 2250.0 250.0))
(check-near "home's pull" 1.0 (pull))

(check-equal "stages" '(1 1 2 3 4 5 6) (map stage-of '(8.0 24.9 25.0 80.0 250.0 800.0 2500.0)))

;; Camera: the kaiju is at the center, and right and ahead are right and up.
(define (cam-for h) (make-camera equator (planet-radius) (* 6.0 h) 960.0 540.0))
(define (at fr) (project (cam-for 8.0) (scale (frame-up fr) (planet-radius))))
(let ((p (at equator)))
  (check-near "center x" 480.0 (vector-ref p 0))
  (check-near "center y" 270.0 (vector-ref p 1)))
(check-true "right is right" (> (vector-ref (at (frame-walk equator 1.0 0.0 0.002)) 0) 500.0))
(check-true "ahead is up" (< (vector-ref (at (frame-walk equator 0.0 1.0 0.002)) 1) 250.0))
(check-true "behind the camera" (< (vector-ref (project (cam-for 8.0) (scale (frame-up equator) 9000.0)) 2) 0.0))

;; The far edge of the planet enters the top of the screen by about 250 m tall.
(define (horizon-y h)
  (let* ((cam (cam-for h)) (eye (camera-eye cam))
         (edge (frame-walk (make-frame eye (frame-ahead equator)) 0.0 1.0
                           (acos (/ (planet-radius) (sqrt (dot eye eye)))))))
    (vector-ref (project cam (scale (frame-up edge) (planet-radius))) 1)))
(check-true "no horizon at 200 m" (< (horizon-y 200.0) 0.0))
(check-true "horizon at 250 m" (> (horizon-y 250.0) 0.0))

(check-done)
