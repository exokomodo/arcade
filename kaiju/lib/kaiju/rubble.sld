;; Loose pieces that fly, lie about, and can be carried and thrown: what comes off buildings, and anything the kaiju
;; picked up. Also towers on their way down.
(define-library (kaiju rubble)
  (export max-pieces make-rubble make-piece rubble? rubble-kind rubble-cargo rubble-point rubble-velocity rubble-wide rubble-long rubble-tall rubble-color rubble-turn rubble-turn-set!
          rubble-born rubble-rate rubble-around rubble-node rubble-node-set! rubble-wear rubble-wear! rubble-form rubble-form-set!
          rubble-move! rubble-resting? rubble-held? rubble-raised? rubble-flying? rubble-thrown? rubble-step! rubble-lift! rubble-raise! rubble-throw! rubble-drop!
          rubble-heft rubble-force liftable? add-pieces
          max-falls make-fall fall-wreck fall-x fall-y fall-z fall-east fall-north fall-tall fall-half fall-deep fall-born fall-seconds
          fall-angle fall-over? fall-covers? fall-meets-at fall-strikes)
  (import (scheme base) (scheme inexact) (kaiju sphere) (kaiju tuning) (kaiju wreck) (kaiju grab))
  (begin
    ;; -- Pieces --------------------------------------------------------------------------------------
    (define max-pieces 48)
    (define-record-type <rubble>
      (%make-rubble kind cargo point velocity wide long tall color turn around rate born state thrown? node wear form)
      rubble?
      (kind rubble-kind)            ; rubble, or what it was before it was picked up
      (cargo rubble-cargo)          ; the person, vehicle, unit, or node it was, or #f
      (point rubble-point rubble-point-set!) ; of its foot
      (velocity rubble-velocity velocity-set!)
      (wide rubble-wide)
      (long rubble-long)            ; its longest side, so what used to stand is measured lying down
      (tall rubble-tall)
      (color rubble-color)
      (turn rubble-turn rubble-turn-set!) ; radians around the way up
      (around rubble-around around-set!) ; what it could land on
      (rate rubble-rate rate-set!)  ; off a big building, or from a big kaiju, it falls faster than real time
      (born rubble-born born-set!)  ; when it last took to the air
      (state rubble-state state-set!) ; flying, resting, held by the kaiju, or raised by an enemy
      (thrown? rubble-thrown? thrown-set!) ; by `me` or `them`, if it hasn't hit anything yet
      (node rubble-node rubble-node-set!) ; what it is stood on and bumped into as, while it rests
      (wear rubble-wear wear-set!)  ; from 0 to 1, when it breaks
      (form rubble-form rubble-form-set!)) ; how it is held: carry, fists, or board
    (define (make-piece kind cargo point velocity wide long tall color turn around rate now)
      (%make-rubble kind cargo point velocity wide long tall color turn around rate now 'flying #f #f 0.0 'carry))
    (define (make-rubble point velocity wide tall color turn around rate now)
      (make-piece 'rubble #f point velocity wide wide tall color turn around rate now))
    (define (rubble-flying? p) (eq? 'flying (rubble-state p)))
    (define (rubble-resting? p) (eq? 'resting (rubble-state p)))
    (define (rubble-held? p) (eq? 'held (rubble-state p)))
    (define (rubble-raised? p) (eq? 'raised (rubble-state p)))
    (define (rubble-move! p point) (rubble-point-set! p point))
    (define (let-go! p state velocity thrown)
      (state-set! p state)
      (velocity-set! p velocity)
      (thrown-set! p thrown)
      (rubble-form-set! p 'carry)
      (rubble-node-set! p #f))
    (define nowhere #(0.0 0.0 0.0))
    (define (rubble-lift! p) (let-go! p 'held nowhere #f))
    (define (rubble-raise! p) (let-go! p 'raised nowhere #f))
    ;; Optional: the time, its new rate, and who threw it.
    (define (rubble-throw! p velocity around . opt)
      (around-set! p around)
      (when (pair? opt) (born-set! p (car opt)) (rate-set! p (cadr opt)))
      (let-go! p 'flying velocity (if (and (pair? opt) (pair? (cddr opt))) (list-ref opt 2) 'me)))
    (define (rubble-drop! p) (let-go! p 'flying nowhere #f))
    ;; Returns whether that broke it.
    (define (rubble-wear! p amount) (wear-set! p (min 1.0 (+ amount (rubble-wear p)))) (>= (rubble-wear p) 1.0))
    (define (rubble-heft p) (heft (rubble-wide p) (rubble-long p) (rubble-tall p)))
    ;; How hard it hits, in the same terms as a claw: body heights of a claw's power, in meters.
    (define (rubble-force p) (let ((v (rubble-velocity p))) (* 0.1 (rubble-heft p) (sqrt (dot v v)))))
    (define (liftable? p height) (graspable? (max (rubble-long p) (rubble-tall p)) height))

    ;; Moves a flying piece. (floor-at up from) gives how far from the planet's center it would come to rest,
    ;; falling from `from`. Returns whether it just did.
    (define (rubble-step! p dt floor-at)
      (and (rubble-flying? p)
           (let*-values (((was) (values (rubble-point p))) ((to v) (throw-step was (rubble-velocity p) (* dt (rubble-rate p)) (tuned 'gravity))))
             (let* ((r (sqrt (dot to to))) (up (scale to (/ 1.0 r)))
                    (floor (if (> (dot v up) 0.0) 0.0 (floor-at up (sqrt (dot was was)))))) ; nothing is landed on on the way up
               (if (<= r floor)
                   (begin (rubble-point-set! p (scale up floor)) (let-go! p 'resting nowhere #f) #t)
                   (begin (rubble-point-set! p to) (velocity-set! p v) #f))))))

    ;; Newest first. The oldest make room, but never what is in somebody's hands.
    (define (add-pieces pool new)
      (let loop ((ps (append new pool)) (left max-pieces) (out '()))
        (cond ((null? ps) (reverse out))
              ((in-hand? (car ps)) (loop (cdr ps) left (cons (car ps) out)))
              ((> left (hands-in (cdr ps))) (loop (cdr ps) (- left 1) (cons (car ps) out)))
              (else (loop (cdr ps) left out)))))
    (define (in-hand? p) (or (rubble-held? p) (rubble-raised? p)))
    (define (hands-in ps) (if (null? ps) 0 (+ (if (in-hand? (car ps)) 1 0) (hands-in (cdr ps)))))

    ;; -- Towers coming down ------------------------------------------------------------------------------
    ;; The part above the break turns as one about the edge it falls over, until it lies flat. Like in a
    ;; `wreck`, x and y are on the town's plan and z is above the building's foot.
    (define max-falls 6)
    (define-record-type <fall>
      (%make-fall wreck x y z east north tall half deep born seconds)
      fall?
      (wreck fall-wreck)             ; only what is falling
      (x fall-x) (y fall-y) (z fall-z) ; the middle of the edge
      (east fall-east) (north fall-north) ; the way it falls, a unit vector
      (tall fall-tall) (half fall-half) (deep fall-deep) ; its height, half its width across, and its thickness
      (born fall-born)
      (seconds fall-seconds))
    (define (make-fall wreck east north now)
      (let* ((parts (wreck-parts wreck)) (boxes (map (lambda (p) (part-box wreck p)) parts))
             (least (lambda (k) (apply min (map (lambda (b) (vector-ref b k)) boxes)))) (most (lambda (k) (apply max (map (lambda (b) (vector-ref b k)) boxes))))
             (x0 (least 0)) (y0 (least 1)) (x1 (most 2)) (y1 (most 3)) (w (* 0.5 (- x1 x0))) (d (* 0.5 (- y1 y0)))
             (along (+ (* (abs east) w) (* (abs north) d))) (z (apply min (map (lambda (p) (part-low wreck p)) parts))) (tall (- (wreck-top wreck) z)))
        (%make-fall wreck (+ (* 0.5 (+ x0 x1)) (* east along)) (+ (* 0.5 (+ y0 y1)) (* north along)) z east north
                    tall (+ (* (abs north) w) (* (abs east) d)) (* 2.0 along) now (min 5.5 (+ 1.0 (* 0.28 (sqrt tall)))))))
    ;; Radians from upright: slow at first.
    (define haste 2.5)
    (define (fall-angle f now) (* 0.5 pi (expt (max 0.0 (min 1.0 (/ (- now (fall-born f)) (fall-seconds f)))) haste)))
    (define (fall-over? f now) (> (- now (fall-born f)) (fall-seconds f)))
    ;; How far (x y) is along the way it falls, and to the side.
    (define (along f x y) (+ (* (fall-east f) (- x (fall-x f))) (* (fall-north f) (- y (fall-y f)))))
    (define (aside f x y) (abs (- (* (fall-east f) (- y (fall-y f))) (* (fall-north f) (- x (fall-x f))))))
    ;; Will it lie on (x y), or within `margin` meters?
    (define (fall-covers? f x y margin)
      (and (< (- margin) (along f x y) (+ (fall-tall f) margin)) (< (aside f x y) (+ (fall-half f) margin))))
    ;; How high above the break it can touch something `s` meters off.
    (define (sweep f s) (sqrt (max 0.0 (- (square (fall-tall f)) (square s)))))
    ;; When it meets something there that is `top` meters tall.
    (define (fall-meets-at f x y top)
      (let* ((s (max 0.01 (along f x y))) (h (max 0.0 (min (- top (fall-z f)) (sweep f s)))))
        (+ (fall-born f) (* (fall-seconds f) (expt (/ (atan s h) (* 0.5 pi)) (/ 1.0 haste))))))
    ;; The cells of another building that it breaks: as deep down as it is thick, more or less, from the
    ;; roof or from as high as it reaches.
    (define (fall-strikes f w)
      (let ((depth (* 0.6 (fall-deep f))) (top (wreck-top w)))
        (let loop ((ns (wreck-cells w (lambda (i j k) #t))) (out '()))
          (if (null? ns) out
              (let* ((n (car ns)) (x (cell-x w n)) (y (cell-y w n)))
                (loop (cdr ns)
                      (if (fall-covers? f x y 1.0)
                          (let ((reach (min top (+ (fall-z f) (sweep f (max 0.0 (along f x y)))))))
                            (if (and (< (cell-low w n) reach) (> (cell-high w n) (- reach depth))) (cons n out) out))
                          out)))))))))
