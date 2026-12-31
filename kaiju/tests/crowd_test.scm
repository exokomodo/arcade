;; People and traffic on a city's plan: cars keep to the roads and stop for lights, people keep to the
;; pavement and the crossings, and panic spreads and fades.
(import (scheme base) (scheme inexact) (check) (kaiju city) (kaiju crowd))

(define (keep ok? xs) (let loop ((xs xs) (out '())) (cond ((null? xs) (reverse out)) ((ok? (car xs)) (loop (cdr xs) (cons (car xs) out))) (else (loop (cdr xs) out)))))
(define (count ok? xs) (length (keep ok? xs)))
(define frame (/ 1.0 30.0)) ; coarser than the game, to save time
(define city (make-capital 7))
(define (never x y) #f)
(define (always . args) #t)
;; A crowd around (x y), and `run!`, which plays `seconds` with a kaiju there that frightens those within `menace`.
(define (gather x y reach) (let ((c (make-crowd city 5 always))) (crowd-fill! c x y reach 150 60) c))
(define (run! c seconds x y reach menace . see) ; and looks every other frame
  (do ((i 0 (+ i 1))) ((>= i (* 30 seconds)))
    (crowd-step! c frame x y reach menace 0.5 150 60 never)
    (when (and (pair? see) (= 0 (modulo i 2))) ((car see)))))
(define (gap ax ay bx by) (sqrt (+ (square (- ax bx)) (square (- ay by)))))
(define (on-road? x y) (eqv? 0.0 (plan-ground city x y)))
(define (corners c) ; of a vehicle
  (let ((hx (car-hx c)) (hy (car-hy c)) (l (* 0.5 (car-long c))) (w (* 0.5 (car-wide c))))
    (map (lambda (a s) (cons (+ (car-x c) (* a l hx) (* s w hy)) (+ (car-y c) (* a l hy) (* s w (- hx))))) '(1.0 1.0 -1.0 -1.0) '(1.0 -1.0 1.0 -1.0))))

;; -- Every part of the city fills up -------------------------------------------------------------------
(for-each
 (lambda (d)
   (let* ((b (district-box d)) (x (* 0.5 (+ (box-x0 b) (box-x1 b)))) (y (* 0.5 (+ (box-y0 b) (box-y1 b)))))
     (let ((c (gather x y (crowd-reach 1.8))) (name (symbol->string (district-id d))))
       (unless (memq (district-kind d) '(base quay harbor park)) ; which are no place for a crowd
         (check-true (string-append "150 people in " name) (>= (crowd-out c) 150))
         (check-true (string-append "60 vehicles in " name) (>= (length (crowd-cars c)) 60))))))
 (plan-districts city))
(let ((c (make-crowd city 5 always))) (crowd-fill! c 9000.0 0.0 120.0 150 60) (check-equal "nobody out in the fields" '(0 0) (list (crowd-out c) (length (crowd-cars c)))))

;; -- An ordinary while -------------------------------------------------------------------------
(for-each
 (lambda (spot)
   (define x (car spot)) (define y (cadr spot)) (define name (list-ref spot 2))
   (define c (gather x y 200.0))
   (define kinds '()) (define off '()) (define strays '()) (define jumped '()) (define fewest '(1000 1000)) (define ran '()) (define hit '())
   (define waited 0) (define crossed 0) (define turned 0)
   (define was (map (lambda (v) (list v (car-x v) (car-y v))) (crowd-cars c)))
   (run! c 30 x y 200.0 0.0
         (lambda ()
           (set! fewest (map min fewest (list (crowd-out c) (length (crowd-cars c)))))
           (for-each (lambda (v)
                       (unless (memq (car-kind v) kinds) (set! kinds (cons (car-kind v) kinds)))
                       (when (< (car-speed v) 0.05) (set! waited (+ waited 1)))
                       (when (car-turning? v) (set! turned (+ turned 1)))
                       (unless (and (on-road? (car-x v) (car-y v))
                                    (or (memq (car-kind v) '(bus tram)) (car-turning? v) (null? (keep (lambda (p) (not (on-road? (car p) (cdr p)))) (corners v)))))
                         (set! off (cons (list (car-kind v) (car-x v) (car-y v)) off))))
                     (crowd-cars c))
           (for-each (lambda (w) (when (> (gap (car-x (car w)) (car-y (car w)) (cadr w) (list-ref w 2)) 1.2) (set! jumped (cons w jumped)))) was)
           (set! was (map (lambda (v) (list v (car-x v) (car-y v))) (crowd-cars c)))
           (for-each (lambda (p)
                       (when (person-on-road? p)
                         (set! crossed (+ crossed 1))
                         (unless (on-road? (person-x p) (person-y p)) (set! strays (cons p strays))))
                       (unless (memq (person-mood p) '(walk wait)) (set! ran (cons (person-mood p) ran))))
                     (crowd-people c))))
   (check-true (string-append name ": never fewer than asked for") (and (>= (car fewest) 145) (>= (cadr fewest) 55)))
   (check-equal (string-append name ": traffic keeps to the roads") '() off)
   (check-equal (string-append name ": and moves smoothly") '() jumped)
   (check-true (string-append name ": cars wait at crossings") (> waited 100))
   (check-true (string-append name ": and turn") (> turned 100))
   (check-true (string-append name ": but don't jam") (> (count (lambda (v) (> (car-speed v) 2.0)) (crowd-cars c)) 8))
   (check-true (string-append name ": people cross the road") (> crossed 100))
   (check-true (string-append name ": and are only then on it") (< (length strays) (* 0.05 crossed)))
   (check-equal (string-append name ": nobody is afraid") '() ran)
   (when (string=? name "main crossing") (check-true "cars, vans, buses, and trams" (and (memq 'car kinds) (memq 'van kinds) (memq 'bus kinds) (memq 'tram kinds)))))
 '((220.0 -110.0 "downtown") (-300.0 -190.0 "old town") (-80.0 -380.0 "main crossing")))

;; -- Lights --------------------------------------------------------------------------------------------
;; Nobody drives into a crossing road while its light is on.
(do ((t 0.0 (+ t 0.25))) ((> t 60.0))
  (check-false "never both ways at once" (and (light-open? t #t) (light-open? t #f)))
  (check-true "a closed road says for how long" (eq? (light-open? t #t) (= 0.0 (light-wait t #t)))))
(check-true "both ways in turn" (let loop ((t 0.0) (a #f) (b #f)) (if (> t 40.0) (and a b) (loop (+ t 0.5) (or a (light-open? t #t)) (or b (light-open? t #f))))))

;; -- Panic spreads, and fades --------------------------------------------------------------------------
(let* ((x -300.0) (y -190.0) (c (gather x y 150.0)) (moods '()) (most 0))
  (define (afraid) (count (lambda (p) (> (person-panic p) 0.2)) (crowd-people c)))
  (run! c 1 x y 150.0 0.0)
  (check-equal "calm at first" 0 (afraid))
  (crowd-scare! c x y 25.0)
  (let ((first (afraid)))
    (check-true "a fright reaches those nearby" (< 0 first 100))
    (run! c 5 x y 150.0 0.0
          (lambda ()
            (set! most (max most (afraid)))
            (for-each (lambda (p) (unless (memq (person-mood p) moods) (set! moods (cons (person-mood p) moods)))) (crowd-people c))))
    (check-true "and spreads to others" (> most (* 1.3 first)))
    (check-true "but not to everyone" (< most (length (crowd-people c)))))
  (run! c 25 x y 150.0 0.0)
  (check-equal "then fades" 0 (afraid))
  (check-equal "and they go on their way" '() (keep (lambda (p) (not (memq (person-mood p) '(walk wait inside)))) (crowd-people c)))
  (run! c 40 x y 150.0 0.0)
  (check-equal "those indoors come out again" 0 (count (lambda (p) (eq? 'inside (person-mood p))) (crowd-people c)))
  ;; Again and again, for all the ways to react.
  (do ((i 0 (+ i 1))) ((= i 3))
    (crowd-scare! c x y 120.0)
    (run! c 8 x y 150.0 0.0 (lambda () (for-each (lambda (p) (unless (memq (person-mood p) moods) (set! moods (cons (person-mood p) moods)))) (crowd-people c)))))
  (for-each (lambda (m) (check-true (string-append "some " (symbol->string m)) (memq m moods))) '(run freeze film hide inside)))

;; They run away from it, not toward it, and drivers do the same.
(let* ((x -80.0) (y -200.0) (c (gather x y 150.0)))
  (define (mean f xs) (/ (apply + (map f xs)) (length xs)))
  (crowd-scare! c x y 60.0)
  (run! c 0.01 x y 150.0 0.0)
  (let* ((runners (keep (lambda (p) (and (eq? 'run (person-mood p)) (< (gap x y (person-x p) (person-y p)) 60.0))) (crowd-people c)))
         (drivers (keep (lambda (v) (and (> (car-panic v) 0.4) (not (eq? 'tram (car-kind v))))) (crowd-cars c)))
         (people-were (mean (lambda (p) (gap x y (person-x p) (person-y p))) runners)) (cars-were (mean (lambda (v) (gap x y (car-x v) (car-y v))) drivers)))
    (check-true "some of each" (and (> (length runners) 5) (> (length drivers) 3)))
    (run! c 5 x y 150.0 0.0 (lambda () (for-each (lambda (v) (check-true "even then, they stay on the road" (on-road? (car-x v) (car-y v)))) (crowd-cars c))))
    (check-true "people get away" (> (mean (lambda (p) (gap x y (person-x p) (person-y p))) runners) (+ people-were 8.0)))
    (check-true "and so do drivers" (> (mean (lambda (v) (gap x y (car-x v) (car-y v))) drivers) (+ cars-were 8.0)))))

;; Coming close is enough to frighten them.
(let* ((x -300.0) (y -125.0) (c (gather x y 150.0)))
  (run! c 2 x y 150.0 40.0)
  (check-true "a big kaiju needn't do anything" (> (count (lambda (p) (> (person-panic p) 0.5)) (crowd-people c)) 3)))

;; -- Grabbing, eating, and smashing --------------------------------------------------------------------
(let* ((x -300.0) (y -190.0) (c (gather x y 150.0)) (p (car (crowd-people c))) (before (length (crowd-people c))))
  (check-true "a grab takes hold" (memq p (crowd-grab! c (person-x p) (person-y p) 0.5)))
  (check-equal "of them" 'held (person-mood p))
  (check-false "just once" (memq p (crowd-grab! c (person-x p) (person-y p) 0.5)))
  (crowd-release! p)
  (check-equal "letting go makes them run" 'run (person-mood p))
  (crowd-grab! c (person-x p) (person-y p) 0.5)
  (crowd-remove! c p)
  (check-false "eaten is gone" (memq p (crowd-people c)))
  (check-equal "and nobody else" (- before 1) (length (crowd-people c)))
  (let ((v (car (crowd-cars c))))
    (check-true "vehicles are found where they are" (memq v (cars-near c (car-x v) (car-y v) 0.1)))
    (check-true "by their whole length" (memq v (cars-near c (+ (car-x v) (* 0.45 (car-long v) (car-hx v))) (+ (car-y v) (* 0.45 (car-long v) (car-hy v))) 0.1)))
    (check-true "and are solid" (> (car-depth v (car-x v) (car-y v) 0.0) 0.0))
    (check-true "but no further" (< (car-depth v (+ (car-x v) 20.0) (car-y v) 0.5) 0.0))
    (car-dent! v 0.5)
    (check-near "a dent lowers it" (- (car-full v) 0.5) (car-tall v))
    (run! c 3 x y 150.0 0.0)
    (when (memq v (crowd-cars c)) (check-near "and stops it" 0.0 (car-speed v)))))

;; -- Drawn more simply with size -----------------------------------------------------------------------
(check-equal "people, then dots, then lights" '(people people dots dots lights lights) (map crowd-form '(1.8 10.0 40.0 100.0 250.0 700.0)))
(check-true "over more of the city" (< (crowd-reach 1.8) (crowd-reach 40.0) (crowd-reach 250.0)))

;; -- The same seed plays out the same way --------------------------------------------------------------
(define (outcome) (let ((c (gather 0.0 0.0 150.0))) (run! c 5 0.0 0.0 150.0 20.0) (map (lambda (p) (list (person-x p) (person-y p))) (crowd-people c))))
(check-equal "repeatable" (outcome) (outcome))

;; -- Smaller towns -------------------------------------------------------------------------------------
(for-each (lambda (radius)
            (let* ((town (make-town 5 radius)) (c (make-crowd town 5 always)))
              (crowd-fill! c 0.0 0.0 150.0 50 20)
              (check-true "a town has people and cars" (and (>= (crowd-out c) 50) (>= (length (crowd-cars c)) 20)))
              (do ((i 0 (+ i 1))) ((= i 600)) (crowd-step! c frame 0.0 0.0 150.0 0.0 0.5 50 20 never))
              (check-equal "that keep to its roads" '() (keep (lambda (v) (not (eqv? 0.0 (plan-ground town (car-x v) (car-y v))))) (crowd-cars c)))))
          '(120.0 280.0 380.0))
(check-done)
