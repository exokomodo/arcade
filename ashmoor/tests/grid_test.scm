(import (scheme base) (check) (ashmoor grid))

;; Things are #(name x y).
(define (thing name x y) (vector name x y))
(define (name t) (vector-ref t 0))
(define (x-of t) (vector-ref t 1))
(define (y-of t) (vector-ref t 2))
(define (names ts) (map name ts))
(define (has? ts t) (and (memq t ts) #t))

(define a (thing 'a 8.5 8.5))
(define b (thing 'b 9.5 8.5))
(define far (thing 'far 2000.5 2100.5))
(define edge (thing 'edge 2559.9 2559.9))
(define off (thing 'off 3000.0 -5.0))
(define g (make-grid 2560 2560 x-of y-of (list a b far edge off)))

(check-equal "neighbors, in the order given" '(a b) (names (grid-near g 8.5 8.5 5)))
(check-equal "one far off" '(far) (names (grid-near g 2000 2100 1)))
(check-equal "nothing in the wilds" '() (grid-near g 1000 1000 50))
(check-true "at the corner" (has? (grid-near g 2559 2559 3) edge))
(check-true "a circle past the edge" (has? (grid-near g -4 -4 20) a))
(check-true "what is off the map is kept by its edge" (has? (grid-near g 2559 0 1) off))
(check-equal "everything" 5 (length (grid-all g)))

;; Every pair of a spot and a radius finds all that is in reach.
(define crowd
  (let loop ((i 0) (acc '()))
    (if (= i 400) acc
        (loop (+ i 1) (cons (thing i (modulo (* i 37) 200) (modulo (* i 91) 150)) acc)))))
(define cg (make-grid 200 150 x-of y-of crowd))
(define (in-reach? x y r)
  (lambda (t) (<= (+ (square (- (x-of t) x)) (square (- (y-of t) y))) (* r r))))
(for-each
  (lambda (spot)
    (let ((found (grid-near cg (car spot) (cadr spot) (caddr spot))))
      (check-true (list "all in reach of" spot)
                  (let loop ((ts crowd))
                    (or (null? ts)
                        (and (or (not ((apply in-reach? spot) (car ts))) (has? found (car ts)))
                             (loop (cdr ts))))))))
  '((0 0 10) (16 16 1) (15.9 32.1 6) (100 75 40) (199 149 24) (50 50 300)))

;; Moving, adding, and removing.
(vector-set! a 1 9.0)
(check-true "a short step is seen at once" (has? (grid-near g 8.5 8.5 2) a))
(vector-set! a 1 40.5)
(grid-settle! g 8.5 8.5 40)
(check-equal "it is found where it went" '(a) (names (grid-near g 40.5 8.5 2)))
(check-equal "and not where it was" '(b) (names (grid-near g 8.5 8.5 2)))
(check-equal "once only" 5 (length (grid-all g)))
(grid-remove! g b)
(check-equal "removed" '() (grid-near g 8.5 8.5 2))
(grid-add! g b)
(check-equal "added" '(b) (names (grid-near g 8.5 8.5 2)))
(grid-add! g (thing 'newest 7.5 8.5))
(check-equal "after what was there" '(b newest) (names (grid-near g 8.5 8.5 2)))

(check-done)
