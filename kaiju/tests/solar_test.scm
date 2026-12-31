(import (scheme base) (scheme inexact) (check) (kaiju sphere) (kaiju world) (kaiju solar))

(define (valid-rgb? v)
  (and (vector? v)
       (= (vector-length v) 3)
       (let loop ((i 0))
         (or (= i 3)
             (let ((c (vector-ref v i)))
               (and (integer? c) (exact? c) (>= c 0) (<= c 255) (loop (+ i 1))))))))

(define (valid-look? look)
  (and (vector? look)
       (= (vector-length look) 15)
       (let loop ((i 0))
         (or (= i 15)
             (and (valid-rgb? (vector-ref look i)) (loop (+ i 1)))))))

(define (all-unique? xs)
  (let loop ((rest xs))
    (or (null? rest)
        (and (not (member (car rest) (cdr rest)))
             (loop (cdr rest))))))

;; 1. Six bodies to land on: metadata, order, radii, orbits. The other ten are only for eating.
(check-equal "bodies with ground" 6 landable-count)
(check-equal "body count" 16 (solar-body-count))
(let ((expected-names '("MOON" "HOME" "PELAGIA" "EMBER" "FROST" "SLEEPER"))
      (expected-themes '(moon temperate ocean volcanic glacial living))
      (expected-radii '(4000.0 10000.0 1e5 1e6 1e7 1e8))
      (expected-leaves '(500.0 1250.0 12500.0 125e3 1.25e6 12.5e6)))
  (do ((i 0 (+ i 1)))
      ((= i 6))
    (let ((b (solar-body-ref i)))
      (check-true "is body record" (body? b))
      (check-equal "body matches vector entry" (vector-ref solar-bodies i) b)
      (check-equal "body name" (list-ref expected-names i) (body-name b))
      (check-equal "body theme" (list-ref expected-themes i) (body-theme b))
      (check-near "body radius" (list-ref expected-radii i) (body-radius b))
      (check-near "body leave height" (list-ref expected-leaves i) (body-leave-height b))
      (check-true "orbit radius in (0, 1)" (< 0.0 (body-orbit-radius b) 1.0))
      (check-true "orbit speed positive" (> (body-orbit-speed b) 0.0))
      (when (> i 0)
        (let ((prev (solar-body-ref (- i 1))))
          (check-true "orbit radius strictly increases"
                      (> (body-orbit-radius b) (body-orbit-radius prev)))
          (check-true "orbit speed decreases outward"
                      (< (body-orbit-speed b) (body-orbit-speed prev))))))))

;; 2. Equal-density math matches (kaiju sphere) for all 6 radii.
(let ((saved-radius (planet-radius)))
  (do ((i 0 (+ i 1)))
      ((= i 6))
    (let ((b (solar-body-ref i)))
      (use-planet-radius! (body-radius b))
      (check-near "leave height matches sphere" (height-to-leave) (body-leave-height b))))
  (use-planet-radius! saved-radius))

;; 3. Palette exactness (HOME, EMBER, FROST) and RGB validity/distinctness.
(define expected-ember-look
  '#(#(96 58 140) #(176 160 150) #(240 214 190) #(226 170 120) #(92 74 84) #(214 120 74) #(150 62 60) #(186 104 72)
     #(90 190 170) #(80 196 186) #(60 170 170) #(44 146 156) #(34 116 138) #(126 60 58) #(110 92 104)))
(define expected-frost-look
  '#(#(24 78 96) #(150 158 176) #(250 252 255) #(176 196 204) #(112 122 142) #(150 204 214) #(120 146 176) #(208 220 230)
     #(170 120 190) #(150 104 176) #(130 90 164) #(110 76 148) #(92 62 130) #(96 150 176) #(126 136 160)))

(check-equal "HOME look matches home-look" home-look (body-look (solar-body-ref 1)))
(check-equal "HOME atmosphere matches main.scm" '#(60 110 190) (body-atmosphere (solar-body-ref 1)))
(check-equal "EMBER look matches main.scm" expected-ember-look (body-look (solar-body-ref 3)))
(check-equal "EMBER atmosphere matches main.scm" '#(200 110 70) (body-atmosphere (solar-body-ref 3)))
(check-equal "FROST look matches main.scm" expected-frost-look (body-look (solar-body-ref 4)))
(check-equal "FROST atmosphere matches main.scm" '#(110 170 210) (body-atmosphere (solar-body-ref 4)))

(let ((looks '()) (atmos '()))
  (do ((i 0 (+ i 1)))
      ((= i 6))
    (let ((b (solar-body-ref i)))
      (check-true "valid 15-color look palette" (valid-look? (body-look b)))
      (check-true "valid atmosphere rgb" (valid-rgb? (body-atmosphere b)))
      (set! looks (cons (body-look b) looks))
      (set! atmos (cons (body-atmosphere b) atmos))))
  (check-true "all 6 look palettes distinct" (all-unique? looks))
  (check-true "all 6 atmospheres distinct" (all-unique? atmos)))

;; 4. can-leave-body? and reachable-destinations. Each world is ten times as wide as the last, so a kaiju that can
;; just leave one can reach the next and everything before it, but nothing past that.
(define reachable '((1) (0 2) (0 1 3) (0 1 2 4) (0 1 2 3 5) (0 1 2 3 4 6)))
(do ((i 0 (+ i 1)))
    ((= i 6))
  (let* ((b (solar-body-ref i))
         (leave (body-leave-height b))
         (expected-dests (list-ref reachable i)))
    (check-false "cannot leave below threshold (index)" (can-leave-body? i (- leave 0.1)))
    (check-false "cannot leave below threshold (record)" (can-leave-body? b (- leave 0.1)))
    (check-true "can leave at exact threshold (index)" (can-leave-body? i leave))
    (check-true "can leave at exact threshold (record)" (can-leave-body? b leave))
    (check-true "can leave above threshold" (can-leave-body? i (+ leave 10.0) 1.0))
    (check-false "cannot leave with lower jump-mult" (can-leave-body? i leave 0.8))
    (check-true "can leave with higher jump-mult" (can-leave-body? i (/ leave 1.25) 1.25))
    (check-true "can leave with 1.3x jump-mult" (can-leave-body? i (* 0.8 leave) 1.3))
    (check-false "zero jump-mult cannot leave" (can-leave-body? i 1e9 0.0))
    (check-false "negative jump-mult cannot leave" (can-leave-body? i 1e9 -1.0))
    (check-false "zero height cannot leave" (can-leave-body? i 0.0 1.0))
    (check-equal "unreachable when too small" '() (reachable-destinations i (- leave 0.1) 1.0))
    (check-equal "unreachable with low jump-mult" '() (reachable-destinations i leave 0.8))
    (check-equal "reachable at threshold" expected-dests (reachable-destinations i leave 1.0))
    (check-equal "reachable with jump boost" expected-dests (reachable-destinations i (/ leave 1.25) 1.25))
    (check-equal "reachable with 1.3x jump boost" expected-dests (reachable-destinations i (* 0.8 leave) 1.3))))

;; Everything a kaiju can eat on a world is there for one that just left the last.
(for-each (lambda (i) (check-near "leaves as tall as it arrives" (body-leave-height (solar-body-ref i)) (body-arrive-height (solar-body-ref (+ i 1)))))
          '(1 2 3 4))
(check-true "a big enough kaiju goes anywhere from the moon" (equal? '(1 2 3 4 5) (reachable-destinations 0 1.25e6 1.0)))

(check-false "invalid negative index cannot leave" (can-leave-body? -1 5000.0 1.0))
(check-false "invalid high index cannot leave" (can-leave-body? 6 5000.0 1.0))
(check-equal "invalid negative index reachable empty" '() (reachable-destinations -1 5000.0 1.0))
(check-equal "invalid high index reachable empty" '() (reachable-destinations 6 5000.0 1.0))

;; 5. body-place: Home is in the middle, and bodies keep well apart, more so for bigger ones.
(define (gap a b) (let ((d (add (body-place a) (scale (body-place b) -1.0)))) (sqrt (dot d d))))
(check-equal "HOME is in the middle" '#(0.0 0.0 0.0) (body-place 1))
(do ((a 0 (+ a 1))) ((= a 16))
  (do ((b 0 (+ b 1))) ((= b a))
    (check-true "worlds are far apart" (> (gap a b) (* 10.0 (max (body-radius (solar-body-ref a)) (body-radius (solar-body-ref b))))))))
(check-true "bigger worlds are further out" (< (gap 1 0) (gap 1 2) (gap 1 3) (gap 1 4) (gap 1 5)))

;; 6. route-seed: deterministic exact non-negative integers, distinct per directed route & world seed.
(for-each
 (lambda (ws)
   (let ((seeds '()))
     (do ((a 0 (+ a 1)))
         ((= a 6))
       (do ((b 0 (+ b 1)))
           ((= b 6))
         (let ((s (route-seed ws a b)))
           (check-true "route seed exact non-negative integer"
                       (and (integer? s) (exact? s) (>= s 0)))
           (check-equal "route seed deterministic" s (route-seed ws a b))
           (when (not (= a b))
             (check-false "directed route seeds differ" (= s (route-seed ws b a)))
             (set! seeds (cons s seeds))))))
     (check-equal "30 directed routes" 30 (length seeds))
     (check-true "all 30 directed route seeds unique" (all-unique? seeds))))
 '(0 1 7 42 -12345))

(let ((s1 (route-seed 10 0 1))
      (s2 (route-seed 11 0 1))
      (s3 (route-seed -5 0 1)))
  (check-true "different world seeds give different route seeds"
              (all-unique? (list s1 s2 s3))))

;; 7. star-map-positions: bounded in [-1, 1], radius matches orbit, advances over time, distinct.
(for-each
 (lambda (t)
   (let ((pos (star-map-positions t))
         (pos2 (star-map-positions t))
         (coords '()))
     (check-equal "star map returns every position" 16 (vector-length pos))
     (check-equal "star map deterministic" pos pos2)
     (do ((i 0 (+ i 1)))
         ((= i 16))
       (let* ((p (vector-ref pos i))
              (x (vector-ref p 0))
              (y (vector-ref p 1))
              (r (sqrt (+ (* x x) (* y y)))))
         (check-equal "2d position vector" 2 (vector-length p))
         (check-true "x inside [-1, 1]" (and (>= x -1.0) (<= x 1.0)))
         (check-true "y inside [-1, 1]" (and (>= y -1.0) (<= y 1.0)))
         (check-near "distance equals orbit radius" (body-orbit-radius (solar-body-ref i)) r)
         (set! coords (cons (list x y) coords))))
     (check-true "all orbital positions distinct" (all-unique? coords))))
 '(-50.0 0.0 1.5 12.345 1000.0))

(let ((p0 (star-map-positions 0.0))
      (p1 (star-map-positions 1.0)))
  (do ((i 0 (+ i 1)))
      ((= i 6))
    (check-false "orbits advance over time" (equal? (vector-ref p0 i) (vector-ref p1 i)))))

;; 8. next-destination: full cycles, wrapping, never returns from-idx.
(do ((from 0 (+ from 1)))
    ((= from 16))
  (let* ((start-fwd (next-destination from from 1))
         (start-bwd (next-destination from from -1))
         (start-none (next-destination from #f 0))
         (start-zero (next-destination from from 0)))
    (check-false "from+1 excludes self" (= start-fwd from))
    (check-false "from-1 excludes self" (= start-bwd from))
    (check-false "#f+0 excludes self" (= start-none from))
    (check-false "from+0 excludes self" (= start-zero from))
    (check-equal "delta 0 preserves valid destination" start-fwd (next-destination from start-fwd 0))
    ;; Forward 15-step cycle visits all 15 other bodies and returns to start-fwd.
    (let loop ((k 0) (cur start-fwd) (seen '()))
      (if (= k 15)
          (begin
            (check-equal "forward cycle returns to start" start-fwd cur)
            (check-equal "forward cycle visits 15 distinct bodies" 15 (length seen))
            (check-true "forward cycle all unique" (all-unique? seen)))
          (begin
            (check-false "forward never picks self" (= cur from))
            (check-equal "+1 then -1 is identity" cur (next-destination from (next-destination from cur 1) -1))
            (check-equal "+15 wraps to self" cur (next-destination from cur 15))
            (check-equal "-15 wraps to self" cur (next-destination from cur -15))
            (check-equal "+16 matches +1" (next-destination from cur 1) (next-destination from cur 16))
            (check-equal "-16 matches -1" (next-destination from cur -1) (next-destination from cur -16))
            (check-equal "+2 matches two +1 steps"
                         (next-destination from (next-destination from cur 1) 1)
                         (next-destination from cur 2))
            (check-equal "-2 matches two -1 steps"
                         (next-destination from (next-destination from cur -1) -1)
                         (next-destination from cur -2))
            (loop (+ k 1) (next-destination from cur 1) (cons cur seen)))))
    ;; Backward 15-step cycle visits all 15 other bodies and returns to start-bwd.
    (let loop ((k 0) (cur start-bwd) (seen '()))
      (if (= k 15)
          (begin
            (check-equal "backward cycle returns to start" start-bwd cur)
            (check-equal "backward cycle visits 15 distinct bodies" 15 (length seen))
            (check-true "backward cycle all unique" (all-unique? seen)))
          (begin
            (check-false "backward never picks self" (= cur from))
            (loop (+ k 1) (next-destination from cur -1) (cons cur seen)))))))

(check-done)
