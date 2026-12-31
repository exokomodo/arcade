;; Entry point of `bazel run //kaiju:pacing`; see (kaiju pacing). Runs headless.
(import (scheme base) (scheme process-context) (scheme write) (kaiju pacing))

(define (words s)
  (let loop ((cs (string->list s)) (word '()) (out '()))
    (define (add) (if (null? word) out (cons (list->string (reverse word)) out)))
    (cond ((null? cs) (reverse (add)))
          ((char=? (car cs) #\newline) (loop (cdr cs) '() (add)))
          (else (loop (cdr cs) (cons (car cs) word) out)))))

(let-values (((code text) (run-pacing (words (or (get-environment-variable "KOMODO_ARGS") "")))))
  (display text (if (= code 0) (current-output-port) (current-error-port)))
  (exit code))
