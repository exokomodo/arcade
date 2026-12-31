;; Math for living on a ball: how big things get, tangent frames, speeds, jumps, and cameras.
;; Vectors are #(x y z) in meters from the planet's center.
(define-library (kaiju sphere)
  (export min-height max-height planet-radius use-planet-radius! natural-size natural-size-on arrive-height leave-height height-to-leave pi dot cross scale add normalize
          make-frame frame-up frame-ahead frame-right frame-walk frame-turn
          sprint-speed walk-speed stride-rate jump-speed escape-speed fall-step fall-seconds air-rate-for stage-of
          aim-camera orbit-eye make-camera jolt-camera
          camera-eye camera-right camera-up camera-forward project)
  (import (scheme base) (scheme inexact) (kaiju tuning))
  (begin
    (define pi (acos -1.0))
    ;; The kaiju's height: from a man's to about 21 Earths'.
    (define min-height 1.8)
    (define max-height 267e6)
    (define (gravity) (tuned 'gravity)) ; at every world's surface, whatever its size
    ;; The planet everything here is about.
    ;; ponytail: one at a time. Pass the radius around if two are ever live at once.
    (define radius 10000.0)
    (define (planet-radius) radius)
    (define (use-planet-radius! r) (set! radius r) (set! natural (natural-size-on r)))
    ;; What a meter is on Home, on the world underneath: trees, beasts, ruins, hills, and cells are all this
    ;; many times as big. Worlds past Home are all 1,000 of these in radius, so each has as much on it
    ;; as the last, and looking after it takes as long.
    (define natural 1.0)
    (define (natural-size) natural)
    (define (natural-size-on r) (if (<= r 10000.0) 1.0 (/ r 1000.0)))
    ;; How tall a kaiju is when it gets to a world of radius `r`, which is when it leaves the one before.
    (define (arrive-height r) (if (<= r 10000.0) min-height (/ r 80.0)))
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

    ;; A frame is where you stand (unit up) and which way the camera faces (unit
    ;; tangent). There is no latitude or longitude, so the poles are ordinary places.
    (define (make-frame up ahead)
      (let* ((u (normalize up)))
        (cons u (normalize (add ahead (scale u (- (dot ahead u))))))))
    (define frame-up car)
    (define frame-ahead cdr)
    (define (frame-right fr) (cross (cdr fr) (car fr)))

    ;; Walk `angle` radians toward the unit direction (mx my), right and ahead, carrying the frame along.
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
    (define (sprint-speed height) (* height (tuned 'sprint-scale) (sprint-bodies height)))
    (define (walk-speed height) (* (tuned 'walk-share) (sprint-speed height)))
    ;; Radians a second its legs swing through at `pace` body heights a second. Fast runners take
    ;; longer strides, or small kaiju would be a blur.
    (define (stride-rate pace) (/ (* 5.0 pace) (+ 1.0 (/ pace 6.0))))

    ;; Launch speed for a jump of `bodies` body heights, if gravity never weakened.
    (define (jump-speed height bodies) (sqrt (* 2.0 (gravity) bodies height)))
    (define (gm) (* (gravity) radius radius))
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

    ;; A camera is #(eye right up forward pixels-per-radian center-x center-y), flattened.
    (define (aim-camera eye right forward width height fov) ; vertical field of view in degrees
      (let* ((f (normalize forward)) (rt (normalize (add right (scale f (- (dot right f)))))) (up (cross rt f)))
        (vector (vector-ref eye 0) (vector-ref eye 1) (vector-ref eye 2)
                (vector-ref rt 0) (vector-ref rt 1) (vector-ref rt 2)
                (vector-ref up 0) (vector-ref up 1) (vector-ref up 2)
                (vector-ref f 0) (vector-ref f 1) (vector-ref f 2)
                (/ height 2.0 (tan (* fov (/ pi 360.0)))) (/ width 2.0) (/ height 2.0))))
    ;; The point `distance` behind and above one at radius r above the frame. `look` is how many
    ;; degrees above, up to 90.
    (define (orbit-eye fr r distance look)
      (let ((a (* look (/ pi 180.0))))
        (add (scale (frame-up fr) (+ r (* distance (sin a)))) (scale (frame-ahead fr) (- (* distance (cos a)))))))
    ;; A camera there, looking at that point.
    (define (make-camera fr r distance width height look fov)
      (let ((a (* look (/ pi 180.0))))
        (aim-camera (orbit-eye fr r distance look) (frame-right fr)
                    (add (scale (frame-up fr) (- (sin a))) (scale (frame-ahead fr) (cos a))) width height fov)))
    ;; Turns a camera a little to its right, up, and clockwise, in radians.
    (define (jolt-camera cam right up roll)
      (let* ((axis (lambda (i) (camera-axis cam i)))
             (f (add (axis 9) (add (scale (axis 3) right) (scale (axis 6) up))))
             (new (aim-camera (camera-eye cam) (add (axis 3) (scale (axis 6) (- roll))) f 0.0 0.0 90.0)))
        (do ((i 12 (+ i 1))) ((= i 15) new) (vector-set! new i (vector-ref cam i)))))
    (define (camera-axis cam i) (vector (vector-ref cam i) (vector-ref cam (+ i 1)) (vector-ref cam (+ i 2))))
    (define (camera-right cam) (camera-axis cam 3))
    (define (camera-up cam) (camera-axis cam 6))
    (define (camera-forward cam) (camera-axis cam 9))
    (define (camera-eye cam)
      (vector (vector-ref cam 0) (vector-ref cam 1) (vector-ref cam 2)))

    ;; World point -> #(screen-x screen-y pixels-per-meter). Pixels per meter is <= 0 behind the
    ;; camera, and grows as things get nearer.
    (define (project cam p)
      (let* ((x (- (vector-ref p 0) (vector-ref cam 0)))
             (y (- (vector-ref p 1) (vector-ref cam 1)))
             (z (- (vector-ref p 2) (vector-ref cam 2)))
             (depth (+ (* x (vector-ref cam 9)) (* y (vector-ref cam 10)) (* z (vector-ref cam 11)))))
        (if (< depth 0.05)
            (vector 0.0 0.0 -1.0)
            (let ((k (/ (vector-ref cam 12) depth)))
              (vector (+ (vector-ref cam 13)
                         (* k (+ (* x (vector-ref cam 3)) (* y (vector-ref cam 4)) (* z (vector-ref cam 5)))))
                      (- (vector-ref cam 14)
                         (* k (+ (* x (vector-ref cam 6)) (* y (vector-ref cam 7)) (* z (vector-ref cam 8)))))
                      k)))))))
