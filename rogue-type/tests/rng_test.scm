(import (scheme base) (check) (rogue-type rng))

(define (draws rng n)
  (let loop ((i 0) (acc '()))
    (if (= i n) acc (loop (+ i 1) (cons (rng-float! rng) acc)))))

(define (all-in-range? rng lo hi n)
  (or (= n 0)
      (let ((v (rng-int! rng lo hi)))
        (and (exact-integer? v) (<= lo v hi) (all-in-range? rng lo hi (- n 1))))))

(check-equal "keeps its seed" 42 (rng-seed (make-rng 42)))
(check-equal "same seed, same sequence" (draws (make-rng 12345) 20) (draws (make-rng 12345) 20))
(check-false "different seeds differ" (equal? (draws (make-rng 111) 10) (draws (make-rng 222) 10)))
(check-true "ints in [lo, hi]" (all-in-range? (make-rng 999) 5 10 50))
(check-true "ints in [1, n]" (all-in-range? (make-rng 777) 1 6 50))
(check-true "clock seed is a positive integer"
            (let ((s (clock-seed))) (and (exact-integer? s) (> s 0))))
(check-true "seeds past 64 bits work" (all-in-range? (make-rng (expt 10 30)) 0 3 20))
(check-true "floats in [0, 1)"
            (let loop ((xs (draws (make-rng 7) 200)))
              (or (null? xs) (and (<= 0 (car xs)) (< (car xs) 1) (loop (cdr xs))))))

(check-equal "daily seed: epoch" 19700101 (daily-seed 0))
(check-equal "daily seed: last second of leap day" 20240229 (daily-seed 1709251199))
(check-equal "daily seed: next second" 20240301 (daily-seed 1709251200.5))
(check-equal "daily seed: new year" 20270101 (daily-seed 1798761600))

(check-done)
