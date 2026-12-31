;; Flying between planets, on a flat plane. Distances are in body heights at takeoff: x is to the
;; right, and y is how far along the trip.
(define-library (kaiju space)
  (export trip-length lane rows belt-rows
          make-flight flight-x flight-y flight-vx flight-step! flight-step-scaled! flight-safe? dodge-ready? arrived? bump!
          flight-length flight-rings flight-boosted? flight-dodging?
          make-ring ring? ring-x ring-y ring-radius make-rings take-ring!
          make-row make-rock rock? rock-kind rock-x rock-y rock-radius rock-step! touches? rock-damage
          flight->list list->flight rock->list list->rock)
  (import (scheme base) (scheme inexact) (only (kaiju world) hash))
  (begin
    (define trip-length 130.0)  ; unless the route says otherwise
    (define lane 12.0)          ; the kaiju stays within this far of the middle
    (define drift 1.8)          ; per second
    (define pull-in 16.0)       ; the destination draws the kaiju to the middle this far out
    (define dodge-seconds 0.25)
    (define body-radius 0.28)
    (define slipstream-seconds 2.5)
    (define slipstream-speed 1.7)

    (define-record-type <flight>
      (%make-flight x y vx vy dodge way rest safe boost length rings)
      flight?
      (x flight-x flight-x-set!)
      (y flight-y flight-y-set!)
      (vx flight-vx flight-vx-set!)
      (vy flight-vy flight-vy-set!)
      (dodge flight-dodge flight-dodge-set!) ; seconds left of a dodge
      (way flight-way flight-way-set!)       ; -1 or 1
      (rest flight-rest flight-rest-set!)    ; seconds until it can dodge again
      (safe flight-safe flight-safe-set!)    ; seconds left in which nothing hits
      (boost flight-boost flight-boost-set!) ; seconds left of a slipstream
      (length flight-length)
      (rings flight-rings flight-rings-set!)) ; slipstream rings not yet flown through
    ;; Takes the trip's length and its rings, if they aren't the default length and none.
    (define (make-flight . options)
      (%make-flight 0.0 0.0 0.0 0.0 0.0 1.0 0.0 0.0 0.0
                    (if (pair? options) (car options) trip-length)
                    (if (and (pair? options) (pair? (cdr options))) (cadr options) '())))
    ;; For snapshots, in the order of the fields, with each ring as (x y).
    (define (flight->list f)
      (list (flight-x f) (flight-y f) (flight-vx f) (flight-vy f) (flight-dodge f) (flight-way f) (flight-rest f) (flight-safe f)
            (flight-boost f) (flight-length f) (map (lambda (r) (list (ring-x r) (ring-y r))) (flight-rings f))))
    (define (list->flight fields)
      (let ((f (apply %make-flight fields)))
        (flight-rings-set! f (map (lambda (r) (apply make-ring r)) (flight-rings f)))
        f))
    (define (rock->list r) (list (rock-kind r) (rock-x r) (rock-y r) (rock-radius r) (rock-vx r) (rock-vy r)))
    (define (list->rock fields) (apply %make-rock fields))
    (define (flight-boosted? f) (> (flight-boost f) 0.0))
    (define (flight-dodging? f) (> (flight-dodge f) 0.0))
    (define (flight-safe? f) (> (flight-safe f) 0.0))
    (define (dodge-ready? f) (<= (flight-rest f) 0.0))
    (define (arrived? f) (>= (flight-y f) (flight-length f)))

    (define (ease from to rate dt) (+ from (* (- to from) (- 1.0 (exp (- (* rate dt)))))))

    ;; `x` and `y` steer, from -1 to 1.
    (define (flight-step-scaled! f x y boost? dodge? speed-mult dodge-rate dt)
      (define left (- (flight-length f) (flight-y f)))
      (when (and dodge? (dodge-ready? f))
        (flight-dodge-set! f dodge-seconds)
        ;; With no direction held, dodge toward the middle.
        (flight-way-set! f (cond ((> x 0.0) 1.0) ((< x 0.0) -1.0) ((> (flight-x f) 0.0) -1.0) (else 1.0)))
        (flight-rest-set! f 1.2)
        (flight-safe-set! f (max (flight-safe f) 0.4)))
      (flight-vy-set! f (ease (flight-vy f) (* drift speed-mult (+ 1.0 (* 0.4 y)) (if boost? 2.0 1.0)
                                                (if (flight-boosted? f) slipstream-speed 1.0)) 2.0 dt))
      (flight-vx-set! f (if (> (flight-dodge f) 0.0)
                            (* 9.0 (flight-way f))
                            (ease (flight-vx f) (* 3.4 speed-mult x) 6.0 dt)))
      (flight-y-set! f (+ (flight-y f) (* dt (flight-vy f))))
      (flight-x-set! f (max (- lane) (min lane (+ (flight-x f) (* dt (flight-vx f))))))
      (when (< left pull-in)
        (flight-x-set! f (ease (flight-x f) 0.0 (* 3.0 (- 1.0 (/ (max 0.0 left) pull-in))) dt)))
      (flight-dodge-set! f (max 0.0 (- (flight-dodge f) dt)))
      (flight-rest-set! f (max 0.0 (- (flight-rest f) (* dt dodge-rate))))
      (flight-safe-set! f (max 0.0 (- (flight-safe f) dt)))
      (flight-boost-set! f (max 0.0 (- (flight-boost f) dt))))
    (define (flight-step! f x y boost? dodge? dt)
      (flight-step-scaled! f x y boost? dodge? 1.0 1.0 dt))

    ;; Hitting something solid.
    (define (bump! f rock)
      (flight-vy-set! f (* 0.2 (flight-vy f)))
      (flight-vx-set! f (* (if (< (flight-x f) (rock-x rock)) -1.0 1.0) (+ 2.0 (* 2.0 (rock-radius rock)))))
      (flight-dodge-set! f 0.0)
      (flight-safe-set! f 1.2))

    ;; -- Slipstream rings: gates that speed the kaiju up and let it dodge again -----------------

    (define-record-type <ring> (make-ring x y) ring? (x ring-x) (y ring-y))
    (define ring-radius 1.5)
    (define ring-gap 26.0)
    (define (make-rings seed length)
      (let loop ((n (exact (floor (/ (- length pull-in 14.0) ring-gap)))) (out '()))
        (if (<= n 0)
            out
            (loop (- n 1)
                  (cons (make-ring (* 0.75 lane (- (* 2.0 (hash seed 78 n 0 0)) 1.0))
                                   (- (+ 14.0 (* ring-gap n)) (* 0.6 ring-gap (hash seed 78 n 0 1))))
                        out)))))
    ;; The ring flown through since the flight was at `was-y`, or #f. Its boost starts here.
    (define (take-ring! f was-y)
      (let loop ((rs (flight-rings f)))
        (cond ((null? rs) #f)
              ((and (< was-y (ring-y (car rs))) (<= (ring-y (car rs)) (flight-y f))
                    (< (abs (- (ring-x (car rs)) (flight-x f))) ring-radius))
               (let ((taken (car rs)))
                 (flight-rings-set! f (let keep ((rs (flight-rings f)))
                                        (if (eq? (car rs) taken) (cdr rs) (cons (car rs) (keep (cdr rs))))))
                 (flight-boost-set! f slipstream-seconds)
                 (flight-rest-set! f 0.0)
                 taken))
              (else (loop (cdr rs))))))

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
    (define (belt-rows length) (exact (floor (/ (- length first-row 12.0) row-gap))))
    (define rows (belt-rows trip-length))
    (define (make-row seed n . length)
      (define thick (+ 0.45 (* 0.55 (sin (* 3.14 (/ n (if (pair? length) (belt-rows (car length)) rows)))))))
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
