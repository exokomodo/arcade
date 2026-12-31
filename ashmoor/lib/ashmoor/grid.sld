;; Things sorted into square areas of a map, so that those near a spot are found without
;; looking at the rest.
(define-library (ashmoor grid)
  (export make-grid grid-near grid-all grid-add! grid-remove! grid-settle!)
  (import (scheme base))
  (begin
    (define bucket-size 16) ; tiles

    ;; How far, in tiles, a thing may stray between calls to grid-settle! and still be found.
    (define slack 1)

    (define-record-type <grid>
      (%make-grid wide high buckets x-of y-of)
      grid?
      (wide grid-wide) ; in buckets
      (high grid-high)
      (buckets grid-buckets)
      (x-of grid-x-of)
      (y-of grid-y-of))

    ;; Things on a map of w by h tiles, which x-of and y-of place.
    (define (make-grid w h x-of y-of things)
      (let* ((wide (+ 1 (quotient w bucket-size))) (high (+ 1 (quotient h bucket-size)))
             (g (%make-grid wide high (make-vector (* wide high) '()) x-of y-of)))
        (for-each (lambda (t)
                    (let ((i (bucket-of g t)))
                      (vector-set! (grid-buckets g) i (cons t (vector-ref (grid-buckets g) i)))))
                  (reverse things))
        g))

    ;; The row or column of buckets v is in. Those at the edge hold all that lies past it.
    (define (band v count)
      (max 0 (min (- count 1) (exact (floor (/ v bucket-size))))))

    (define (bucket-of g thing)
      (+ (band ((grid-x-of g) thing) (grid-wide g))
         (* (grid-wide g) (band ((grid-y-of g) thing) (grid-high g)))))

    (define (without thing things)
      (cond ((null? things) '())
            ((eq? (car things) thing) (cdr things))
            (else (cons (car things) (without thing (cdr things))))))

    ;; Adds a thing after those already there.
    (define (grid-add! g thing)
      (let ((i (bucket-of g thing)) (buckets (grid-buckets g)))
        (vector-set! buckets i (append (vector-ref buckets i) (list thing)))))

    ;; Removes a thing that has not moved since the grid last settled.
    (define (grid-remove! g thing)
      (let ((i (bucket-of g thing)) (buckets (grid-buckets g)))
        (vector-set! buckets i (without thing (vector-ref buckets i)))))

    ;; Folds f over the buckets within radius of (x, y), last to first.
    (define (fold-buckets g x y radius f init)
      (let* ((wide (grid-wide g)) (reach (+ radius slack))
             (x0 (band (- x reach) wide)) (x1 (band (+ x reach) wide))
             (y0 (band (- y reach) (grid-high g))))
        (let rows ((by (band (+ y reach) (grid-high g))) (acc init))
          (if (< by y0)
              acc
              (let cells ((bx x1) (acc acc))
                (if (< bx x0)
                    (rows (- by 1) acc)
                    (cells (- bx 1) (f (+ bx (* by wide)) acc))))))))

    ;; Everything within radius of (x, y), and some things a little beyond.
    (define (grid-near g x y radius)
      (let ((buckets (grid-buckets g)))
        (fold-buckets g x y radius (lambda (i acc) (append (vector-ref buckets i) acc)) '())))

    (define (grid-all g)
      (apply append (vector->list (grid-buckets g))))

    ;; Call after moving things within radius of (x, y).
    (define (grid-settle! g x y radius)
      (let ((buckets (grid-buckets g)))
        (fold-buckets g x y radius
          (lambda (i acc)
            (for-each (lambda (t)
                        (unless (= i (bucket-of g t))
                          (vector-set! buckets i (without t (vector-ref buckets i)))
                          (grid-add! g t)))
                      (vector-ref buckets i)))
          #f)))))
