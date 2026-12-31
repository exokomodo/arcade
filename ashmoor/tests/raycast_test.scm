(import (scheme base) (check) (ashmoor world) (ashmoor moor) (ashmoor raycast))

(define town (make-town))

;; What is seen along a ray from eye height, nearest first: walls, as (distance tile side offset height),
;; and tops, as (distance tile 2 far-distance height).
(define (cast-in w eye limit x y dx dy)
  (map vector->list (reverse (cast-ray w x y dx dy eye limit -1e30))))
(define (cast x y dx dy) (car (cast-in town 0.5 64 x y dx dy)))

;; North from the spawn, the shrine's south face is at y = 108.
(let ((hit (cast 111.5 113.5 0 -1)))
  (check-near "shrine distance" 5.5 (car hit))
  (check-equal "shrine tile" tile:shrine (cadr hit))
  (check-equal "y face" 1 (caddr hit))
  (check-near "hit mid-face" 0.5 (list-ref hit 3))
  (check-equal "two stories" 2 (list-ref hit 4)))

;; East from the spawn, the cliff wall begins at x = 123.
(let ((hit (cast 111.5 113.5 1 0)))
  (check-near "cliff distance" 11.5 (car hit))
  (check-equal "cliff tile" tile:cliff (cadr hit))
  (check-equal "x face" 0 (caddr hit)))

;; A ray built as facing + camera-plane offset reports perpendicular distance.
(let ((hit (cast 111.5 113.5 1 0.5)))
  (check-true "perpendicular distance is at most the x span" (<= (car hit) 11.5)))

;; South from just above the door.
(check-equal "door tile" tile:door (cadr (cast 111.5 114.5 0 1)))

;; A ray sees past low walls to the taller ones that rise above them.
(define (row . walls) ; ((x height) ...) on a one-row map
  (let ((w (parse-world 'exterior "Row" (list (make-string 100 #\.)))))
    (for-each (lambda (p)
                (tile-set! w (car p) 0 tile:stone)
                (height-set! w (car p) 0 (cadr p)))
              walls)
    w))
(define (seen w eye limit)
  (map (lambda (hit) (list (car hit) (list-ref hit 4))) (cast-in w eye limit 0.5 0.5 1.0 0.0)))
(check-equal "a tower over a ruin" '((9.5 1) (29.5 8)) (seen (row '(10 1) '(30 8)) 0.5 64))
(check-equal "a wall hides one no taller to the eye" '((9.5 2)) (seen (row '(10 2) '(30 4)) 0.5 64))
(check-equal "the next step of a cliff" '((9.5 2) (10.5 5)) (seen (row '(10 2) '(11 5)) 0.5 64))
(check-equal "no faces inside a cliff" '((9.5 2)) (seen (row '(10 2) '(11 2) '(12 1)) 0.5 64))
(check-equal "nothing past the limit" '((9.5 1)) (seen (row '(10 1) '(30 8)) 0.5 25))
(check-equal "an open ray sees nothing" '() (seen (row) 0.5 64))
(check-equal "the map's edge is a cliff" '((99.5 2)) (seen (row) 0.5 200))
(check-equal "from above, over a wall to one behind, and their tops"
             '((9.5 1) (9.5 1) (29.5 1) (29.5 1)) (seen (row '(10 1) '(30 1)) 3.0 64))
(define (tops w eye limit)
  (map (lambda (hit) (list (car hit) (list-ref hit 3) (list-ref hit 4)))
       (let loop ((hits (cast-in w eye limit 0.5 0.5 1.0 0.0)))
         (cond ((null? hits) '())
               ((= 2 (caddr (car hits))) (cons (car hits) (loop (cdr hits))))
               (else (loop (cdr hits)))))))
(check-equal "a far roof is one surface" '((29.5 32.5 1)) (tops (row '(30 1) '(31 1) '(32 1)) 3.0 64))
(check-equal "a near one is drawn cell by cell" '((4.5 5.5 1) (5.5 6.5 1)) (tops (row '(5 1) '(6 1)) 3.0 64))
(check-equal "no top above the eye" '() (tops (row '(10 4)) 3.0 64))
(check-equal "a tower hides the roof behind it" '() (tops (row '(10 4) '(20 1)) 3.0 64))
(check-equal "the cliff around the map has a top" '((99.5 150 2)) (tops (row) 3.0 150))

(check-true "clear sight to the square" (line-of-sight? town 111.5 113.5 111.5 108.5))
(check-false "the shrine blocks sight" (line-of-sight? town 111.5 113.5 111.5 105.5))

;; ---- Ground that covers the land is not drawn on its own; other ground is, tile:floor too ----
(let ((w (row)))
  (define (grounds . bare) (map (lambda (h) (vector-ref h 1)) (apply cast-ray w 0.5 0.5 1.0 0.0 0.5 30 -1e30 bare)))
  (do ((x 0 (+ x 1))) ((= x (world-w w))) (tile-set! w x 0 (if (= x 6) tile:road (if (= x 20) tile:floor tile:ash))))
  (check-equal "in ash" (list tile:floor tile:road) (grounds tile:ash))
  (check-equal "without it, all of the ash, a piece at a time" (list tile:ash tile:ash tile:road tile:ash) (grounds))
  (check-equal "is the ash underfoot" tile:ash (bare-ground w 3.5 0.5))
  (check-equal "or beside the road" tile:ash (bare-ground w 6.5 0.5)))

(check-done)
