;; Local leaderboard: a sorted list of (seed score sector daily?) in one file.
(define-library (rogue-type scores)
  (export calculate-score load-scores save-score!)
  (import (scheme base) (scheme file) (scheme read) (scheme write))
  (begin
    (define max-scores 50)

    (define (calculate-score scrap sector waves)
      (+ scrap (* sector 100) (* waves 20)))

    (define (entry? x)
      (and (list? x) (= (length x) 4)
           (exact-integer? (car x)) (exact-integer? (cadr x)) (exact-integer? (list-ref x 2))
           (boolean? (list-ref x 3))))

    (define (all-entries? xs)
      (or (null? xs) (and (entry? (car xs)) (all-entries? (cdr xs)))))

    ;; Missing or unreadable files load as an empty board. path may be #f.
    (define (load-scores path)
      (guard (e (#t '()))
        (let ((data (if (and path (file-exists? path))
                        (call-with-input-file path read)
                        '())))
          (if (and (list? data) (all-entries? data)) data '()))))

    (define (insert entry scores)
      (if (or (null? scores) (> (cadr entry) (cadr (car scores))))
          (cons entry scores)
          (cons (car scores) (insert entry (cdr scores)))))

    (define (take xs n)
      (if (or (= n 0) (null? xs)) '() (cons (car xs) (take (cdr xs) (- n 1)))))

    ;; A failed write loses the score, never the game.
    (define (save-score! path seed score sector daily?)
      (when path
        (let ((scores (take (insert (list seed score sector daily?) (load-scores path)) max-scores)))
          (guard (e (#t #f))
            (call-with-output-file path
              (lambda (port) (write scores port) (newline port)))))))))
