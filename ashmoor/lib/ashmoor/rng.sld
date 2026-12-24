;; Seeded generator. All gameplay randomness flows through one so runs replay.
(define-library (ashmoor rng)
  (export make-rng rng-seed rng-float! rng-int! rng-pick! clock-seed)
  (import (scheme base) (scheme time))
  (begin
    (define modulus (expt 2 31))

    (define-record-type <rng>
      (%make-rng seed state)
      rng?
      (seed rng-seed)
      (state %state %state-set!))

    (define (make-rng seed)
      (%make-rng seed (modulo seed modulus)))

    ;; Float in [0, 1).
    (define (rng-float! rng)
      (let ((next (modulo (+ (* (%state rng) 1103515245) 12345) modulus)))
        (%state-set! rng next)
        (/ (inexact next) modulus)))

    ;; Integer in [lo, hi].
    (define (rng-int! rng lo hi)
      (+ lo (exact (floor (* (rng-float! rng) (+ 1 (- hi lo)))))))

    (define (rng-pick! rng xs)
      (list-ref xs (rng-int! rng 0 (- (length xs) 1))))

    (define (clock-seed)
      (exact (floor (* 1000 (current-second)))))))
