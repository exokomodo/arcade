;; The city's plan: every street and rooftop can be reached, nothing stands on a road, and walls answer.
(import (scheme base) (scheme inexact) (check) (kaiju sphere) (kaiju attack) (kaiju city))

(define (keep ok? xs) (let loop ((xs xs) (out '())) (cond ((null? xs) (reverse out)) ((ok? (car xs)) (loop (cdr xs) (cons (car xs) out))) (else (loop (cdr xs) out)))))
(define (gather f xs) (let loop ((xs xs) (out '())) (if (null? xs) out (loop (cdr xs) (append (f (car xs)) out)))))
(define (wide b) (- (box-x1 b) (box-x0 b)))
(define (deep b) (- (box-y1 b) (box-y0 b)))
(define (overlap? a b) ; by more than a hair
  (and (> (- (min (box-x1 a) (box-x1 b)) (max (box-x0 a) (box-x0 b))) 1e-3)
       (> (- (min (box-y1 a) (box-y1 b)) (max (box-y0 a) (box-y0 b))) 1e-3)))

;; Boxes in a grid of 60 m cells, so each is only compared with those around it.
(define (make-grid) (make-vector 10000 '()))
(define (cells b reach see)
  (let ((at (lambda (v) (max 0 (min 99 (exact (floor (/ (+ v 3000.0) 60.0))))))))
    (do ((j (at (- (box-y0 b) reach)) (+ j 1))) ((> j (at (+ (box-y1 b) reach))))
      (do ((i (at (- (box-x0 b) reach)) (+ i 1))) ((> i (at (+ (box-x1 b) reach)))) (see (+ i (* 100 j)))))))
(define (grid-add! g b x) (cells b 0.0 (lambda (k) (vector-set! g k (cons x (vector-ref g k))))))
(define (grid-near g b reach see) (cells b reach (lambda (k) (for-each see (vector-ref g k)))))

;; How many of `items` can be reached from the first by steps that `(next? a b)` allows. `box-of` places
;; them, and no step is longer than `reach`. Returns what was left out.
(define (left-out items box-of reach next?)
  (let ((g (make-grid)) (nodes (map (lambda (x) (vector x #f)) items)))
    (for-each (lambda (n) (grid-add! g (box-of (vector-ref n 0)) n)) nodes)
    (vector-set! (car nodes) 1 #t)
    (let loop ((todo (list (car nodes))))
      (when (pair? todo)
        (let ((a (vector-ref (car todo) 0)) (more (cdr todo)))
          (grid-near g (box-of a) reach
                     (lambda (n) (when (and (not (vector-ref n 1)) (next? a (vector-ref n 0)))
                                   (vector-set! n 1 #t) (set! more (cons n more)))))
          (loop more))))
    (map (lambda (n) (vector-ref n 0)) (keep (lambda (n) (not (vector-ref n 1))) nodes))))

;; Can a kaiju `h` tall leap `gap` meters across and `rise` up? It keeps its running speed in the air. The
;; margin is for turning, and for not needing a perfect jump.
(define (leap? h gap rise)
  (let* ((v (* 0.95 (jump-speed h (jump-bodies 1.0)))) (left (- (* v v) (* 20.0 rise))))
    (and (>= left 0.0) (< gap (* 0.6 (sprint-speed h) (/ (+ v (sqrt left)) 10.0))))))

(define (check-plan name plan)
  (define (note text) (string-append name ": " text))
  (define blocks (plan-blocks plan))
  (define buildings (keep (lambda (l) (not (memq (lot-kind l) '(pier ship)))) (gather block-lots blocks)))
  (define alleys (gather block-alleys blocks))
  (define roads (append (plan-roads plan) alleys))
  (define g (make-grid))

  ;; -- Streets
  (check-equal (note "every street and alley can be reached") '() (left-out roads road-box 0.1 (lambda (a b) (< (box-gap (road-box a) (road-box b)) 0.01))))
  (check-equal (note "every block is on a street") '()
               (keep (lambda (b) (not (let loop ((rs (plan-roads plan))) (and (pair? rs) (or (< (box-gap (block-box b) (road-box (car rs))) 0.01) (loop (cdr rs))))))) blocks))
  (for-each (lambda (l) (grid-add! g (lot-box l) l)) buildings)
  (check-equal (note "no building overlaps a road") '()
               (gather (lambda (r) (let ((bad '())) (grid-near g (road-box r) 0.0 (lambda (l) (when (overlap? (road-box r) (lot-box l)) (set! bad (cons (cons r l) bad))))) bad)) roads))
  (check-equal (note "or another building") '()
               (gather (lambda (a) (let ((bad '())) (grid-near g (lot-box a) 0.0 (lambda (l) (when (and (not (eq? a l)) (overlap? (lot-box a) (lot-box l))) (set! bad (cons (cons a l) bad))))) bad)) buildings))
  (check-equal (note "or its block's edge") '()
               (keep (lambda (b) (pair? (keep (lambda (l) (and (not (memq (lot-kind l) '(pier ship)))
                                                               (or (< (box-x0 (lot-box l)) (- (box-x0 (block-box b)) 1e-6)) (> (box-x1 (lot-box l)) (+ (box-x1 (block-box b)) 1e-6))
                                                                   (< (box-y0 (lot-box l)) (- (box-y0 (block-box b)) 1e-6)) (> (box-y1 (lot-box l)) (+ (box-y1 (block-box b)) 1e-6)))))
                                              (block-lots b)))) blocks))
  (check-true (note "alleys are for a man, not a car") (null? (keep (lambda (r) (and (eq? 'alley (road-kind r)) (> (min (wide (road-box r)) (deep (road-box r))) 9.0))) alleys)))

  ;; -- Rooftops. Those of districts with roofs to run on are one network, up to what can be climbed that
  ;; way. The rest stand alone, and are low enough to reach from the street.
  (for-each
   (lambda (h)
     (define (roof? l) (and (memq (lot-kind l) '(building crate)) (<= (lot-height l) 33.0) (> (lot-height l) (* 0.75 h)) (> (min (wide (lot-box l)) (deep (lot-box l))) 5.0)))
     (define (roofs-in alone?)
       (keep roof? (gather block-lots (keep (lambda (b) (eq? alone? (and (memq (block-kind b) '(park base mast lighthouse quay church)) #t))) blocks))))
     (define (low? l) (leap? h 3.0 (lot-height l)))
     (let* ((roofs (roofs-in #f)) (low (keep low? roofs)) (in-order (append low (keep (lambda (l) (not (low? l))) roofs)))
            (lost (left-out in-order lot-box 60.0
                            (lambda (a b) (leap? h (box-gap (lot-box a) (lot-box b)) (- (lot-height b) (lot-height a)))))))
       (check-true (note "some roof can be reached from the street") (pair? low))
       (check-equal (note (string-append "the city can be crossed by its roofs at " (number->string h) " m")) '() (map lot-box lost))
       (check-equal (note "the other roofs can be reached from the street") '() (keep (lambda (l) (not (low? l))) (roofs-in #t)))))
   '(1.8 4.0 6.0))

  ;; -- What is in the streets
  (let ((details (gather block-details blocks)) (marks (gather block-marks blocks)))
    (define (some? kind) (pair? (keep (lambda (l) (eq? kind (lot-kind l))) details)))
    (check-true (note "lamps") (some? 'lamp))
    (check-true (note "roofs have tanks, vents, and antennas") (and (some? 'tank) (some? 'vent) (some? 'antenna)))
    (check-equal (note "that stand on their roofs") '()
                 (keep (lambda (l) (and (lot-owner l) (not (and (= (lot-base l) (lot-height (lot-owner l))) (= (* (wide (lot-box l)) (deep (lot-box l)))
                                                                                                              (let ((a (lot-box l)) (b (lot-box (lot-owner l)))) (* (- (min (box-x1 a) (box-x1 b)) (max (box-x0 a) (box-x0 b))) (- (min (box-y1 a) (box-y1 b)) (max (box-y0 a) (box-y0 b)))))))))) details))
    (check-true (note "crossings") (pair? (keep (lambda (m) (eq? 'crossing (lot-kind m))) marks)))
    (check-equal (note "painted on roads, not pavement") '()
                 (keep (lambda (m) (let ((b (lot-box m))) (and (not (eq? 'manhole (lot-kind m))) (eqv? kerb (plan-ground plan (* 0.5 (+ (box-x0 b) (box-x1 b))) (* 0.5 (+ (box-y0 b) (box-y1 b)))))))) marks))
    (check-equal (note "manholes lead into the sewers") '()
                 (keep (lambda (m) (let ((b (lot-box m))) (and (eq? 'manhole (lot-kind m)) (not (sewer-at? plan (* 0.5 (+ (box-x0 b) (box-x1 b))) (* 0.5 (+ (box-y0 b) (box-y1 b)))))))) marks)))
  (check-true (note "starts outdoors") (let ((w (nearest-wall plan (vector-ref (plan-start plan) 0) (vector-ref (plan-start plan) 1) 50.0))) (or (not w) (> (vector-ref w 0) 1.0)))))

;; -- The capital ---------------------------------------------------------------------------------------
(define city (make-capital 7))
(check-plan "capital" city)
(check-true "about 2.5 km across" (< 2400.0 (* 2.0 (plan-half city)) 2600.0))
(for-each (lambda (kind) (check-true (symbol->string kind) (pair? (keep (lambda (d) (eq? kind (district-kind d))) (plan-districts city)))))
          '(old-town downtown harbor factory suburb base midtown park))
(let ((tall (map lot-height (keep (lambda (l) (eq? 'building (lot-kind l))) (gather block-lots (plan-blocks city))))))
  (check-near "towers up to 250 m" 250.0 (apply max tall))
  (check-true "and a skyline around it" (> (length (keep (lambda (h) (> h 80.0)) tall)) 12)))
(check-equal "each landmark has its own block" 8 (length (plan-landmarks city)))
(check-equal "hatches in an alley" 'old-town (block-kind (plan-block-at city (vector-ref (plan-start city) 0) (vector-ref (plan-start city) 1))))
(check-equal "the sea is to the south" '(0.15 0.0 #f) (list (plan-ground city 100.0 -1100.0) (plan-ground city -80.0 -400.0) (plan-ground city 100.0 -1150.0)))

;; The hand-placed parts are the same in every city, and the rest isn't.
(let ((other (make-capital 8)) (again (make-capital 7)))
  (define (first-lots plan) (map lot-box (block-lots (plan-block-at plan -300.0 0.0))))
  (check-equal "same districts" (map district-box (plan-districts city)) (map district-box (plan-districts other)))
  (check-equal "same seed, same buildings" (first-lots city) (first-lots again))
  (check-false "another seed, other buildings" (equal? (first-lots city) (first-lots other))))
(for-each (lambda (seed) (check-plan (string-append "capital " (number->string seed)) (make-capital seed))) '(1 2))

;; -- Smaller towns -------------------------------------------------------------------------------------
(for-each (lambda (radius) (check-plan (string-append "town of " (number->string radius) " m") (make-town 5 radius))) '(120.0 200.0 280.0 380.0))

;; -- Walls ---------------------------------------------------------------------------------------------
(let* ((l (car (block-lots (plan-block-at city -300.0 0.0)))) (b (lot-box l)) (x (+ (box-x0 b) 1.0)) (y (* 0.5 (+ (box-y0 b) (box-y1 b)))))
  (check-near "inside, the distance is negative" -1.0 (vector-ref (nearest-wall city x y 5.0) 0))
  (check-equal "the way out is west" '(-1.0 0.0) (let ((w (nearest-wall city x y 5.0))) (list (vector-ref w 1) (vector-ref w 2))))
  (check-near "its roof" (lot-height l) (vector-ref (nearest-wall city x y 5.0) 3))
  (check-false "a building that is gone has no walls" (let ((w (nearest-wall city x y 0.1 (lambda (o) (and (not (eq? o l)) (lot-height o)))))) (and w (eq? l (vector-ref w 4))))))
(let* ((s (plan-start city)) (w (nearest-wall city (vector-ref s 0) (vector-ref s 1) 10.0)))
  (check-true "an alley's walls are close" (< 0.0 (vector-ref w 0) 4.0))
  (check-near "and face across it" 0.0 (+ (* (vector-ref w 1) (vector-ref s 2)) (* (vector-ref w 2) (vector-ref s 3)))))
(check-false "none in the middle of a main road" (nearest-wall city -80.0 -380.0 10.0))
(check-true "blocks near a line include those at both ends"
            (let ((near (plan-blocks-near city -300.0 0.0 0.0 0.0 5.0))) (and (memq (plan-block-at city -300.0 0.0) near) (memq (plan-block-at city 0.0 0.0) near) #t)))

(check-done)
