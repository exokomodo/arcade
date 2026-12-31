;; Small numeric helpers, number formatting, and accessors for projected points.
(define-library (kaiju math_util)
  (export hash clamp ease whole with-commas meters-text tint sx sy px seen?)
  (import (scheme base) (scheme inexact))
  (begin
    ;; Integer hash to a float in [0, 1).
    (define modulus 2147483648)
    (define (hash seed . xs)
      ;; Adding the high bits back in keeps neighboring cells from getting similar values.
      (define (mix h) (let ((m (modulo (+ 12345 (* 1103515245 h)) modulus))) (+ m (quotient m 32768))))
      (let loop ((h (mix seed)) (xs xs))
        (if (null? xs)
            (/ (inexact (modulo (mix (mix h)) modulus)) modulus)
            (loop (mix (+ h (car xs))) (cdr xs)))))

    (define (clamp x lo hi) (max lo (min hi x)))
    (define (ease from to rate dt) (+ from (* (- to from) (- 1.0 (exp (- (* rate dt)))))))
    (define (whole x) (number->string (exact (round x))))
    (define (with-commas x)
      (let loop ((s (whole x)) (out ""))
        (let ((cut (- (string-length s) 3)))
          (if (> cut 0)
              (loop (substring s 0 cut) (string-append "," (substring s cut (string-length s)) out))
              (string-append s out)))))
    ;; A length in meters, from "1.8 m" to "267,000 km".
    (define (meters-text x)
      (define (short x limit) ; tenths matter below `limit`
        (let ((tenths (exact (round (* 10.0 x)))))
          (if (or (>= x limit) (= 0 (modulo tenths 10)))
              (with-commas x)
              (string-append (number->string (quotient tenths 10)) "." (number->string (modulo tenths 10))))))
      (if (< x 10000.0) (string-append (short x 10.0) " m") (string-append (short (* 0.001 x) 100.0) " km")))

    ;; One channel of a color vector, brightened or dimmed.
    (define (tint color i light) (min 255 (exact (round (* light (vector-ref color i))))))

    ;; `project` gives #(x y pixels-per-meter), and behind the camera there are no pixels.
    (define (sx p) (vector-ref p 0))
    (define (sy p) (vector-ref p 1))
    (define (px p) (vector-ref p 2))
    (define (seen? p) (> (px p) 0.0))))
