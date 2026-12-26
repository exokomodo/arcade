;; Small numeric helpers, number formatting, and accessors for projected points.
(define-library (kaiju math_util)
  (export clamp ease whole with-commas tint sx sy px seen?)
  (import (scheme base) (scheme inexact))
  (begin
    (define (clamp x lo hi) (max lo (min hi x)))
    (define (ease from to rate dt) (+ from (* (- to from) (- 1.0 (exp (- (* rate dt)))))))
    (define (whole x) (number->string (exact (round x))))
    (define (with-commas x) ; good up to a million
      (let* ((s (whole x)) (cut (- (string-length s) 3)))
        (if (> cut 0) (string-append (substring s 0 cut) "," (substring s cut (string-length s))) s)))

    ;; One channel of a color vector, brightened or dimmed.
    (define (tint color i light) (min 255 (exact (round (* light (vector-ref color i))))))

    ;; `project` gives #(x y pixels-per-meter), and behind the camera there are no pixels.
    (define (sx p) (vector-ref p 0))
    (define (sy p) (vector-ref p 1))
    (define (px p) (vector-ref p 2))
    (define (seen? p) (> (px p) 0.0))))
