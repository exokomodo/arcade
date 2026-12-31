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
          (else (call-with-values (lambda () (fall-step r v (* 0.002 r (sqrt (/ 0.1 (planet-radius)))))) loop)))))
(check-true "a hatchling's jump is close to 8 bodies" (< 64.0 (apex 8.0) 68.0))
;; Energy: apex = kh / (1 - kh / R), so 4000 m from a 357.14 m kaiju's 2857.14 m jump.
(check-true "weaker gravity stretches a big jump" (< 3990.0 (apex (/ 5000.0 14.0)) 4010.0))
(check-true "1,200 m falls back" (< (jump-speed 1200.0 8.0) (escape-speed (planet-radius))))
(check-false "1,300 m never comes down" (apex 1300.0))
(check-near "1,250 m is the threshold" (escape-speed (planet-radius)) (jump-speed 1250.0 8.0))

;; Every world pulls as hard at its surface, and takes a kaiju an eighth of its radius tall to leave.
(for-each
 (lambda (radius leave)
   (use-planet-radius! radius)
   (check-near "height to leave" leave (height-to-leave))
   (check-near "is where a full jump escapes" (escape-speed (planet-radius)) (jump-speed leave 8.0))
   (check-false "a bit more never comes down" (apex (* 1.04 leave)))
   (check-true "a bit less does" (apex (* 0.96 leave)))
   (call-with-values (lambda () (fall-step radius 0.0 1.0))
     (lambda (r v) (check-true "gravity" (< (abs (+ v 10.0)) 0.1)))))
 '(1000.0 4000.0 6000.0 100000.0 1e8 10000.0) '(125.0 500.0 750.0 12500.0 12.5e6 1250.0))

;; Sprinting: 12 body heights a second at a man's height, easing down to 1 at 250 m.
(define (bodies h) (/ (sprint-speed h) h))
(check-true "22 m/s at 1.8 m" (< 21.5 (sprint-speed min-height) 22.5))
(for-each (lambda (h) (check-near "1 body height a second when huge" 1.0 (bodies h)))
          '(250.0 1250.0 12500.0 125000.0 1.25e6 12.5e6 267e6))
(check-near "smaller than the table, as at its start" (bodies 1.8) (bodies 1.0))
(let loop ((h min-height))
  (when (< h 250.0)
    (let ((next (min 250.0 (* 1.05 h))))
      (check-true "eases down" (> (bodies h) (bodies next)))
      (check-true "but growing never makes it slower over the ground" (< (sprint-speed h) (sprint-speed next)))
      (loop next))))
(check-near "walking is slower" 0.4 (/ (walk-speed 30.0) (sprint-speed 30.0)))
(check-true "legs swing faster with speed, but don't blur" (< 4.0 (stride-rate 1.0) (stride-rate 12.2) 22.0))

;; Time in the air agrees with stepping through the fall.
(define (stepped-seconds r v to)
  (let loop ((r r) (v v) (t 0.0) (n 0))
    (if (and (<= r to) (> n 0)) t
        (let ((dt (* 0.0005 (sqrt (/ (planet-radius) 10.0)))))
          (call-with-values (lambda () (fall-step r v dt)) (lambda (r v) (loop r v (+ t dt) (+ n 1))))))))
(define (agree? r v to)
  (let ((exact (fall-seconds r v to)) (stepped (stepped-seconds r v to))) (< (abs (- exact stepped)) (* 0.02 stepped))))
(let ((r (planet-radius)))
  (check-true "up and back" (agree? r (* 0.8 (escape-speed r)) r))
  (check-true "dropped from high up" (agree? (* 4.0 r) 0.0 r))
  (check-true "thrown down" (agree? (* 4.0 r) (* -0.4 (escape-speed (* 4.0 r))) r)))
(check-true "a small jump is as on flat ground" (< (abs (- 3.394 (fall-seconds 10000.0 (jump-speed 1.8 8.0) 10000.0))) 0.01))
(check-near "short falls play in real time" 1.0 (air-rate-for 10000.0 (jump-speed 1.8 8.0) 10000.0 6.0))

(check-equal "stages" '(1 1 2 3 4 5 6) (map stage-of '(8.0 24.9 25.0 80.0 250.0 800.0 2500.0)))

;; Camera: the kaiju is at the center, and right and ahead are right and up.
(define (cam-for h) (make-camera equator (planet-radius) (* 6.0 h) 960.0 540.0 60.0 40.0))
(define (at fr) (project (cam-for 8.0) (scale (frame-up fr) (planet-radius))))
(let ((p (at equator)))
  (check-near "center x" 480.0 (vector-ref p 0))
  (check-near "center y" 270.0 (vector-ref p 1)))
(check-true "right is right" (> (vector-ref (at (frame-walk equator 1.0 0.0 0.002)) 0) 500.0))
(check-true "ahead is up" (< (vector-ref (at (frame-walk equator 0.0 1.0 0.002)) 1) 250.0))
(check-true "behind the camera" (< (vector-ref (project (cam-for 8.0) (scale (frame-up equator) 19000.0)) 2) 0.0))

;; It sits behind and above, as far away and as high as asked.
(let* ((cam (make-camera equator 10000.0 100.0 960.0 540.0 30.0 60.0)) (eye (camera-eye cam)))
  (check-near "height" 10050.0 (dot eye (frame-up equator)))
  (check-near "behind" (* -100.0 (cos (/ pi 6.0))) (dot eye (frame-ahead equator)))
  (check-near "level" 0.0 (dot (camera-right cam) (frame-up equator)))
  (check-near "field of view" (* 270.0 (sqrt 3.0)) (vector-ref cam 12))
  ;; A jolt moves what it shows but not the camera.
  (let ((jolted (jolt-camera cam 0.01 0.0 0.0)))
    (check-near "stays put" 0.0 (let ((d (add (camera-eye jolted) (scale eye -1.0)))) (dot d d)))
    (check-true "turns right" (< (vector-ref (project jolted (scale (frame-up equator) 10000.0)) 0) 479.0)))
  (let ((rolled (jolt-camera cam 0.0 0.0 0.1)))
    (check-near "rolls about the middle" 480.0 (vector-ref (project rolled (scale (frame-up equator) 10000.0)) 0))
    (check-true "and leans" (> (abs (dot (camera-right rolled) (frame-up equator))) 0.05))))

(check-done)
