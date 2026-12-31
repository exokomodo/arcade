;; Drives the real cartridge at every size in the design's table of stages, on a world to match.
(import (scheme base) (scheme inexact) (scheme load) (check) (kaiju sphere) (kaiju world) (kaiju army) (kaiju tuning) (kaiju rival) (kaiju progression))
(load "kaiju/tests/driver.scm")

(check-near "hatches at a man's height" 1.8 height)
(check-near "home is 10 km in radius" 10000.0 (planet-radius))

;; Stand on a world of this radius, as tall as `h`, with nobody else around.
(define (stand-on! radius h)
  (set! prog (make-progression)) ; or practice makes jumps higher
  (let ((p (vector-ref planets 0)))
    (unless (and (vector-ref p 4) (= radius (vector-ref p 3)))
      (vector-set! p 3 radius)
      (vector-set! p 4 #f)
      (set-foot-on! 0)))
  (stop-moving!)
  (set! frame (world-start world))
  (set! rival #f) (set! next-rival (+ now 1e6)) (set! units '()) (set! alert 0.0) (set! meal 0.0) (set! health 100.0)
  (set! airborne? #f) (set! perched? #f) (set! escaping? #f) (set! rise 0.0) (set! charge 0.0) (set! air-rate 1.0)
  (set! flight #f) (set! dive #f) (set! view-from #f) (set! spaciness 0.0) (set! space-pull 0.0) (set! facing 0.0)
  (grow-to! h)
  (set! footing feet))

(define dt (/ 1.0 60.0))
(define (step! keys) (set! held keys) (km-update dt))
(define shift? #f)
(set! km/mods (lambda () (if shift? 1 0)))

;; Seconds from takeoff to landing, or 'space. A test that hangs up there gives up after 20.
(define (full-jump!)
  (set! look-around! (lambda () #f)) ; the view doesn't matter here, and drawing it in is slow
  (let ((took (time-jump!))) (set! look-around! real-look-around!) took))
(define real-look-around! look-around!)
(define (time-jump!)
  (run! 1.1 '(32))
  (step! '())
  (let loop ((t dt))
    (cond (flight 'space) ((not airborne?) t) ((> t 20.0) 'stuck) (else (step! '()) (loop (+ t dt))))))

(define (gap a b) (let ((d (add a (scale b -1.0)))) (sqrt (dot d d))))
(define (foot-point) (scale (frame-up frame) feet))

;; Walks for `n` frames and calls (see i foot moved eye-offset), in body heights.
(define (stroll! n keys see)
  (step! keys)
  (let loop ((i 0) (was (foot-point)))
    (when (< i n)
      (step! keys)
      (let ((foot (foot-point)))
        (see (/ (gap foot was) height) (/ (gap (camera-eye (the-camera)) foot) height))
        (loop (+ i 1) foot)))))

(define (check-size! radius h pace)
  (define (note text) (string-append text " at " (number->string h) " m on " (number->string radius) " m"))
  ;; Jumps.
  (stand-on! radius h)
  (set! things '())
  (let ((took (full-jump!)))
    (check-true (note "a full jump lasts 3 to 10 seconds") (and (number? took) (<= 3.0 took 10.0))))
  ;; Sprinting over open ground, frame by frame.
  (stand-on! radius h)
  (set! blocked? (lambda (from) #f))
  (set! solids-near (lambda (focus meters) '()))
  (set! shift? #t)
  (run! (+ 0.1 (by-height 'run-up h)) '(119)) ; up to speed
  (set! hurry 1.0) ; the camera has already pulled back
  (set! boom 100.0)
  (let ((least 1e9) (most 0.0) (total 0.0) (near 1e9) (far 0.0) (n 60))
    (stroll! n '(119)
             (lambda (moved eye)
               (set! least (min least moved)) (set! most (max most moved)) (set! total (+ total moved))
               (set! near (min near eye)) (set! far (max far eye))
               ;; The kaiju's feet stay put on screen.
               (let ((p (project (the-camera) (foot-point))))
                 (check-true (note "feet stay centered") (< (abs (- (vector-ref p 0) (/ (km/width) 2.0))) 0.01)))))
    (check-true (note "sprints at the right speed") (< (* 0.93 pace) total (* 1.07 pace)))
    (check-true (note "every frame moves as far") (< (- most least) (* 0.25 (/ total n))))
    (check-true (note "the camera holds its distance") (< (- far near) 0.05)))
  ;; Standing still means still.
  (set! shift? #f)
  (run! (+ 0.1 (by-height 'stopping h)) '())
  (stroll! 20 '() (lambda (moved eye) (check-true (note "stands still") (< moved 1e-6))))
  (set! blocked? real-blocked?)
  (set! solids-near real-solids-near)
  ;; Something as big in the way stops it, without shaking it.
  (stand-on! radius h)
  (set! things '())
  (set! look-around! (lambda () #f))
  (let ((wall (frame-walk frame 0.0 1.0 (/ (* 1.5 h) radius))))
    (set! rival (make-rival wall h))
    (set! rival-step! (lambda args #f))
    (run! 3 '(119))
    (stroll! 30 '(119) (lambda (moved eye) (check-true (note "leans on a wall quietly") (< moved 0.03))))
    (let ((left (/ (meters-from (frame-up frame) (rival-up rival)) h)))
      (check-true (note "stops at it") (< 0.5 left 0.75))))
  (set! look-around! real-look-around!)
  (km-draw))
(define real-blocked? blocked?)
(define real-solids-near solids-near)

(define (check-exit! radius)
  (define leave (/ radius 8.0))
  (stand-on! radius (* 0.98 leave))
  (let ((took (full-jump!)))
    (check-true "just short of leaving, the jump still ends in time" (and (number? took) (<= 3.0 took 10.0))))
  (stand-on! radius (* 1.02 leave))
  (check-equal "an eighth of the radius is tall enough to leave" 'space (full-jump!)))

;; Where each stage starts and ends: world, height, and body heights a second.
(for-each (lambda (row) (apply check-size! row))
          '((10000.0 1.8 12.2) (10000.0 6.0 6.6) (10000.0 40.0 2.5) (10000.0 250.0 1.0) (10000.0 1200.0 1.0)
            (100000.0 1250.0 1.0) (100000.0 12000.0 1.0)
            (1e6 12500.0 1.0) (1e6 120000.0 1.0)
            (1e7 125000.0 1.0) (1e7 1.2e6 1.0)
            (1e8 1.25e6 1.0) (1e8 12.4e6 1.0)))
(for-each check-exit! '(4000.0 10000.0 100000.0 1e6 1e7 1e8))

;; In a hollow, a small kaiju's camera is below the planet's radius, but still sees what's near.
(stand-on! 10000.0 1.8)
(let loop ((n 0))
  (unless (or (< (ground-here) 9985.0) (> n 20000))
    (set! frame (frame-walk frame 0.6 0.8 0.002))
    (loop (+ n 1))))
(grow-to! 1.8)
(check-true "a low spot" (< (ground-here) 9985.0))
(let ((tank (make-unit 'tank (ahead 20.0) 1.8 0.5)))
  (set! units (list tank))
  (km-draw)
  (check-true "the camera is lower than the hills" (< eye-radius (planet-radius)))
  (check-false "a tank down the road is in sight" (unit-hidden? tank)))

;; The largest size of all still runs, though only in space.
(stand-on! 1e8 max-height)
(check-equal "267,000 km leaves anything" 'space (full-jump!))
(run! 1 '(119))
(km-draw)
(set! meal 0.1)
(run! 0.1 '())
(check-near "and nothing gets bigger" max-height height)

(check-done)
