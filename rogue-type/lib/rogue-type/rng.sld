;; Seeded generator. All gameplay randomness flows through one so runs replay.
(define-library (rogue-type rng)
  (export make-rng rng-seed rng-float! rng-int! clock-seed daily-seed)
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

    (define (clock-seed)
      (exact (floor (* 1000 (current-second)))))

    ;; YYYYMMDD in UTC, from Unix seconds (Hinnant's civil_from_days).
    (define (daily-seed seconds)
      (let* ((z (+ 719468 (floor-quotient (exact (floor seconds)) 86400)))
             (era (floor-quotient z 146097))
             (doe (- z (* era 146097)))
             (yoe (quotient (- doe (quotient doe 1460) (- (quotient doe 36524)) (quotient doe 146096))
                            365))
             (doy (- doe (- (+ (* 365 yoe) (quotient yoe 4)) (quotient yoe 100))))
             (mp (quotient (+ (* 5 doy) 2) 153))
             (day (+ 1 (- doy (quotient (+ (* 153 mp) 2) 5))))
             (month (if (< mp 10) (+ mp 3) (- mp 9)))
             (year (+ yoe (* era 400) (if (<= month 2) 1 0))))
        (+ (* year 10000) (* month 100) day)))))
