;; Entry point of `bazel run //ashmoor:bake`; see (ashmoor bake). Runs headless.
(import (scheme base) (scheme process-context) (scheme write) (ashmoor game_map) (ashmoor bake))

(define (lines s)
  (let loop ((cs (reverse (string->list s))) (line '()) (acc '()))
    (cond ((null? cs) (if (null? line) acc (cons (list->string line) acc)))
          ((char=? (car cs) #\newline)
           (loop (cdr cs) '() (if (null? line) acc (cons (list->string line) acc))))
          (else (loop (cdr cs) (cons (car cs) line) acc)))))

;; Under `bazel run` the maps to change are the ones in the repository, not its copies.
(define workspace (get-environment-variable "BUILD_WORKSPACE_DIRECTORY"))

(let-values (((code text) (run-bake (lines (or (get-environment-variable "KOMODO_ARGS") ""))
                                    (if workspace (string-append workspace "/ashmoor/maps") maps-dir))))
  (display text (if (= code 0) (current-output-port) (current-error-port)))
  (exit code))
