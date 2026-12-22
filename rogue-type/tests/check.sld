;; Minimal assertions. check-done exits 1 if any failed or none ran.
(define-library (check)
  (export check-equal check-true check-false check-near check-done)
  (import (scheme base) (scheme process-context) (scheme write))
  (begin
    (define passed 0)
    (define failed 0)

    (define (record! ok? name expected actual)
      (if ok?
          (set! passed (+ passed 1))
          (begin
            (set! failed (+ failed 1))
            (display "FAIL: ") (display name)
            (display "\n  expected: ") (write expected)
            (display "\n  actual:   ") (write actual)
            (newline))))

    (define (check-equal name expected actual)
      (record! (equal? expected actual) name expected actual))
    (define (check-true name actual)
      (record! (and actual #t) name #t actual))
    (define (check-false name actual)
      (record! (not actual) name #f actual))
    (define (check-near name expected actual)
      (record! (< (abs (- expected actual)) 1e-6) name expected actual))

    (define (check-done)
      (display passed) (display " passed, ") (display failed) (display " failed\n")
      (exit (and (= failed 0) (> passed 0))))))
