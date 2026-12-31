;; Math for living on a ball: how big things get, tangent frames, speeds, jumps, and the tilted overhead camera.
;; Vectors are #(x y z) in meters from the planet's center.
(define-library (kaiju sphere)
  (export min-height max-height planet-radius use-planet-radius! leave-height height-to-leave pi dot cross scale add normalize
          make-frame frame-up frame-ahead frame-right frame-walk frame-turn
          sprint-speed walk-speed stride-rate jump-speed escape-speed fall-step fall-seconds air-rate-for stage-of
          make-camera camera-eye project)
  (import (scheme base) (scheme inexact))
  (begin
    (define pi (acos -1.0))
    ;; The kaiju's height: from a man's to about 21 Earths'.
    (define min-height 1.8)
    (define max-height 267e6)
    (define gravity 10.0) ; at every world's surface, whatever its size
    ;; The planet everything here is about.
    ;; ponytail: one at a time. Pass the radius around if two are ever live at once.
    (define radius 10000.0)
    (define (planet-radius) radius)
    (define (use-planet-radius! r) (set! radius r))
    ;; The size at which a full jump of 8 bodies gets away from a world of radius `r`.
    (define (leave-height r) (/ r 8.0))
    (define (height-to-leave) (leave-height radius))

    (define (dot a b)
      (+ (* (vector-ref a 0) (vector-ref b 0))
         (* (vector-ref a 1) (vector-ref b 1))
         (* (vector-ref a 2) (vector-ref b 2))))
    (define (cross a b)
      (let ((ax (vector-ref a 0)) (ay (vector-ref a 1)) (az (vector-ref a 2))
            (bx (vector-ref b 0)) (by (vector-ref b 1)) (bz (vector-ref b 2)))
        (vector (- (* ay bz) (* az by)) (- (* az bx) (* ax bz)) (- (* ax by) (* ay bx)))))
    (define (scale a k)
      (vector (* k (vector-ref a 0)) (* k (vector-ref a 1)) (* k (vector-ref a 2))))
    (define (add a b)
      (vector (+ (vector-ref a 0) (vector-ref b 0))
              (+ (vector-ref a 1) (vector-ref b 1))
              (+ (vector-ref a 2) (vector-ref b 2))))
    (define (normalize a) (scale a (/ 1.0 (sqrt (dot a a)))))

    ;; A frame is where you stand (unit up) and which way the top of the screen points (unit
    ;; tangent). There is no latitude or longitude, so the poles are ordinary places.
    (define (make-frame up ahead)
      (let* ((u (normalize up)))
        (cons u (normalize (add ahead (scale u (- (dot ahead u))))))))
    (define frame-up car)
    (define frame-ahead cdr)
    (define (frame-right fr) (cross (cdr fr) (car fr)))

    ;; Walk `angle` radians toward the unit screen direction (mx my), carrying the frame along.
    (define (frame-walk fr mx my angle)
      (let* ((u (car fr)) (f (cdr fr))
             (m (add (scale (frame-right fr) mx) (scale f my)))
             (c (cos angle)) (s (sin angle))
             (u2 (add (scale u c) (scale m s)))
             (m2 (add (scale m c) (scale u (- s)))))
        (make-frame u2 (add (scale m2 my) (add f (scale m (- my)))))))

    ;; Turn the view clockwise, seen from above.
    (define (frame-turn fr angle)
      (make-frame (car fr)
                  (add (scale (cdr fr) (cos angle)) (scale (frame-right fr) (sin angle)))))

    ;; Sprinting speed: (height . body heights a second). Even on a log scale in between, and flat
    ;; past either end.
    (define sprint-curve '((1.8 . 12.2) (6.0 . 6.6) (40.0 . 2.5) (250.0 . 1.0)))
    (define (sprint-bodies height)
      (let loop ((low (car sprint-curve)) (rest sprint-curve))
        (cond ((null? rest) (cdr low))
              ((>= height (caar rest)) (loop (car rest) (cdr rest)))
              ((eq? low (car rest)) (cdr low))
              (else (let ((high (car rest)))
                      (* (cdr low) (expt (/ (cdr high) (cdr low))
                                         (/ (log (/ height (car low))) (log (/ (car high) (car low)))))))))))
    (define (sprint-speed height) (* height (sprint-bodies height)))
    (define (walk-speed height) (* 0.4 (sprint-speed height)))
    ;; Radians a second its legs swing through at `pace` body heights a second. Fast runners take
    ;; longer strides, or small kaiju would be a blur.
    (define (stride-rate pace) (/ (* 5.0 pace) (+ 1.0 (/ pace 6.0))))

    ;; Launch speed for a jump of `bodies` body heights, if gravity never weakened.
    (define (jump-speed height bodies) (sqrt (* 2.0 gravity bodies height)))
    (define (gm) (* gravity radius radius))
    (define (escape-speed r) (sqrt (/ (* 2.0 (gm)) r)))

    ;; One velocity-Verlet step of radial fall. Returns new radius and speed.
    (define (fall-step r v dt)
      (let* ((gm (gm)) (a (- (/ gm (* r r))))
             (r2 (max 1.0 (+ r (* v dt) (* 0.5 a dt dt))))
             (a2 (- (/ gm (* r2 r2)))))
        (values r2 (+ v (* 0.5 (+ a a2) dt)))))

    ;; How long a fall takes, in real seconds, from radius `r` at speed `v` down to radius `to`.
    ;; `v` can be up, but not up to escape speed.
    (define (fall-seconds r v to)
      (let* ((gm (gm)) (a (/ 1.0 (- (/ 2.0 r) (/ (* v v) gm)))) ; half as high as the top of the fall
             (since-top (lambda (r)
                          (let ((e (acos (max -1.0 (min 1.0 (- (/ r a) 1.0)))))) (+ e (sin e))))))
        (* (sqrt (/ (* a a a) gm))
           (- (since-top to) (* (if (> v 0.0) -1.0 1.0) (since-top r))))))
    ;; How much faster than real time a fall has to play to last at most `limit` seconds.
    (define (air-rate-for r v to limit) (max 1.0 (/ (fall-seconds r v to) limit)))

    (define (stage-of height)
      (let loop ((n 1) (limits '(25.0 80.0 250.0 800.0 2500.0)))
        (if (or (null? limits) (< height (car limits))) n (loop (+ n 1) (cdr limits)))))

    ;; Camera `distance` from a point at radius r above the frame, tilted 30 degrees from
    ;; straight down with a 40 degree vertical field of view.
    (define tilt-cos (cos (/ pi 6.0)))
    (define tilt-sin (sin (/ pi 6.0)))
    (define (make-camera fr r distance width height . opt-tilt-deg)
      (let* ((u (car fr)) (f (cdr fr))
             (has-tilt? (pair? opt-tilt-deg))
             (rad (if has-tilt? (* (inexact (car opt-tilt-deg)) (/ pi 180.0)) (/ pi 6.0)))
             (tc (if has-tilt? (cos rad) tilt-cos))
             (ts (if has-tilt? (sin rad) tilt-sin))
             (back (add (scale u tc) (scale f (- ts))))
             (eye (add (scale u r) (scale back distance)))
             (rt (frame-right fr))
             (up (add (scale f tc) (scale u ts))))
        (vector (vector-ref eye 0) (vector-ref eye 1) (vector-ref eye 2)
                (vector-ref rt 0) (vector-ref rt 1) (vector-ref rt 2)
                (vector-ref up 0) (vector-ref up 1) (vector-ref up 2)
                (- (vector-ref back 0)) (- (vector-ref back 1)) (- (vector-ref back 2))
                (/ height 2.0 (tan (/ pi 9.0))) (/ width 2.0) (/ height 2.0))))
    (define (camera-eye cam)
      (vector (vector-ref cam 0) (vector-ref cam 1) (vector-ref cam 2)))

    ;; World point -> #(screen-x screen-y pixels-per-meter). Pixels per meter is <= 0 behind the
    ;; camera, and grows as things get nearer, so it also serves as the depth-sort key.
    (define (project cam p)
      (let* ((x (- (vector-ref p 0) (vector-ref cam 0)))
             (y (- (vector-ref p 1) (vector-ref cam 1)))
             (z (- (vector-ref p 2) (vector-ref cam 2)))
             (depth (+ (* x (vector-ref cam 9)) (* y (vector-ref cam 10)) (* z (vector-ref cam 11)))))
        (if (< depth 0.5)
            (vector 0.0 0.0 -1.0)
            (let ((k (/ (vector-ref cam 12) depth)))
              (vector (+ (vector-ref cam 13)
                         (* k (+ (* x (vector-ref cam 3)) (* y (vector-ref cam 4)) (* z (vector-ref cam 5)))))
                      (- (vector-ref cam 14)
                         (* k (+ (* x (vector-ref cam 6)) (* y (vector-ref cam 7)) (* z (vector-ref cam 8)))))
                      k)))))))
