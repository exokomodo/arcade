;; Flying between planets, on a flat plane. Distances are in body heights at takeoff: x is to the
;; right, and y is how far along the trip.
(define-library (kaiju space)
  (export trip-length lane rows
          make-flight flight-x flight-y flight-vx flight-step! flight-step-scaled! flight-safe? dodge-ready? arrived? bump!
          make-row make-rock rock? rock-kind rock-x rock-y rock-radius rock-step! touches? rock-damage)
  (import (scheme base) (scheme inexact) (only (kaiju world) hash))
  (begin
    (define trip-length 130.0)
    (define lane 12.0)          ; the kaiju stays within this far of the middle
    (define drift 1.8)          ; per second
    (define pull-in 16.0)       ; the destination draws the kaiju to the middle this far out
    (define dodge-seconds 0.25)
    (define body-radius 0.28)

    (define-record-type <flight>
      (%make-flight x y vx vy dodge way rest safe)
      flight?
      (x flight-x flight-x-set!)
      (y flight-y flight-y-set!)
      (vx flight-vx flight-vx-set!)
      (vy flight-vy flight-vy-set!)
      (dodge flight-dodge flight-dodge-set!) ; seconds left of a dodge
      (way flight-way flight-way-set!)       ; -1 or 1
      (rest flight-rest flight-rest-set!)    ; seconds until it can dodge again
      (safe flight-safe flight-safe-set!))   ; seconds left in which nothing hits
    (define (make-flight) (%make-flight 0.0 0.0 0.0 0.0 0.0 1.0 0.0 0.0))
    (define (flight-safe? f) (> (flight-safe f) 0.0))
    (define (dodge-ready? f) (<= (flight-rest f) 0.0))
    (define (arrived? f) (>= (flight-y f) trip-length))

    (define (ease from to rate dt) (+ from (* (- to from) (- 1.0 (exp (- (* rate dt)))))))

    ;; `x` and `y` steer, from -1 to 1.
    (define (flight-step-scaled! f x y boost? dodge? speed-mult dodge-rate dt)
      (define left (- trip-length (flight-y f)))
      (when (and dodge? (dodge-ready? f))
        (flight-dodge-set! f dodge-seconds)
        ;; With no direction held, dodge toward the middle.
        (flight-way-set! f (cond ((> x 0.0) 1.0) ((< x 0.0) -1.0) ((> (flight-x f) 0.0) -1.0) (else 1.0)))
        (flight-rest-set! f 1.2)
        (flight-safe-set! f (max (flight-safe f) 0.4)))
      (flight-vy-set! f (ease (flight-vy f) (* drift speed-mult (+ 1.0 (* 0.4 y)) (if boost? 2.0 1.0)) 2.0 dt))
      (flight-vx-set! f (if (> (flight-dodge f) 0.0)
                            (* 9.0 (flight-way f))
                            (ease (flight-vx f) (* 3.4 speed-mult x) 6.0 dt)))
      (flight-y-set! f (+ (flight-y f) (* dt (flight-vy f))))
      (flight-x-set! f (max (- lane) (min lane (+ (flight-x f) (* dt (flight-vx f))))))
      (when (< left pull-in)
        (flight-x-set! f (ease (flight-x f) 0.0 (* 3.0 (- 1.0 (/ (max 0.0 left) pull-in))) dt)))
      (flight-dodge-set! f (max 0.0 (- (flight-dodge f) dt)))
      (flight-rest-set! f (max 0.0 (- (flight-rest f) (* dt dodge-rate))))
      (flight-safe-set! f (max 0.0 (- (flight-safe f) dt))))
    (define (flight-step! f x y boost? dodge? dt)
      (flight-step-scaled! f x y boost? dodge? 1.0 1.0 dt))

    ;; Hitting something solid.
    (define (bump! f rock)
      (flight-vy-set! f (* 0.2 (flight-vy f)))
      (flight-vx-set! f (* (if (< (flight-x f) (rock-x rock)) -1.0 1.0) (+ 2.0 (* 2.0 (rock-radius rock)))))
      (flight-dodge-set! f 0.0)
      (flight-safe-set! f 1.2))

    ;; -- Asteroids: pebbles to eat, small ones to smash, and big ones to dodge ------------------

    (define-record-type <rock>
      (%make-rock kind x y radius vx vy)
      rock?
      (kind rock-kind) (x rock-x rock-x-set!) (y rock-y rock-y-set!) (radius rock-radius) (vx rock-vx) (vy rock-vy))
    (define (make-rock kind x y radius) (%make-rock kind x y radius 0.0 0.0))
    (define (rock-step! r dt)
      (rock-x-set! r (+ (rock-x r) (* dt (rock-vx r))))
      (rock-y-set! r (+ (rock-y r) (* dt (rock-vy r)))))

    ;; The belt is made a row at a time, thickest halfway.
    (define row-gap 2.5)
    (define first-row 9.0)
    (define rows (exact (floor (/ (- trip-length first-row 12.0) row-gap))))
    (define (make-row seed n)
      (define thick (+ 0.45 (* 0.55 (sin (* 3.14 (/ n rows))))))
      (define (roll k i) (hash seed 77 n k i))
      (define (some k kind chance lo hi out)
        (if (< (roll k 0) chance)
            (cons (%make-rock kind (* (+ lane 2.0) (- (* 2.0 (roll k 1)) 1.0))
                              (+ first-row (* row-gap (+ n (roll k 2))))
                              (+ lo (* (- hi lo) (roll k 3)))
                              (* 0.5 (- (roll k 4) 0.5)) (* 0.5 (- (roll k 5) 0.5)))
                  out)
            out))
      (define (pebble k chance out) (some k 'pebble chance 0.1 0.17 out))
      (define (small k chance out) (some k 'small chance 0.3 0.55 out))
      (pebble 0 1.0 (pebble 1 1.0 (pebble 2 0.6
       (small 3 thick (small 4 thick (small 5 (* 0.6 thick)
        (some 6 'big (* 0.75 thick) 1.0 1.8 '()))))))))

    ;; `size` is the kaiju's height now, in heights at takeoff.
    (define (touches? f rock size)
      (< (+ (square (- (rock-x rock) (flight-x f))) (square (- (rock-y rock) (flight-y f))))
         (square (+ (rock-radius rock) (* size body-radius)))))
    ;; Out of 100.
    (define (rock-damage rock) (case (rock-kind rock) ((big) 14.0) ((small) 7.0) (else 0.0)))))
