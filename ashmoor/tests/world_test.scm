(import (scheme base) (scheme cxr) (scheme inexact) (check) (ashmoor rng) (ashmoor world) (ashmoor moor))

(define town (make-town))

(check-equal "town size" '(256 256) (list (world-w town) (world-h town)))
(check-equal "town spawn" '(111.5 113.5) (list (world-spawn-x town) (world-spawn-y town)))
(check-equal "nothing placed by the map" '() (world-placements town))
(check-equal "barrow door" tile:door (tile-at town 111 115))
(check-false "floor before the door" (solid? town 111.5 114.5))
(check-true "outside the map is solid" (solid? town -1 3))
(check-true "door reachable from spawn" (reachable? town 111 113 111 114))
(check-true "priest reachable from spawn" (reachable? town 111 113 109 104))

(define (count kind placements)
  (let loop ((ps placements) (n 0))
    (cond ((null? ps) n)
          ((eq? (caar ps) kind) (loop (cdr ps) (+ n 1)))
          (else (loop (cdr ps) n)))))

(define (cell v) (exact (floor v)))

(define (dungeon-ok? seed)
  (let* ((d (generate-dungeon (make-rng seed)))
         (sx (cell (world-spawn-x d))) (sy (cell (world-spawn-y d)))
         (dist (flood-distances d sx sy)))
    (and (not (solid? d sx sy))
         (= 1 (count 'wight (world-placements d)))
         (= 1 (count 'reliquary (world-placements d)))
         ;; The stairs sit directly behind the spawn.
         (= tile:stairs (tile-at d (- (world-spawn-x d) (cos* (world-spawn-angle d)))
                                 (- (world-spawn-y d) (sin* (world-spawn-angle d)))))
         ;; Everything placed is somewhere the player can walk to.
         (let all ((ps (world-placements d)))
           (or (null? ps)
               (and (>= (vector-ref dist (+ (cell (cadar ps)) (* (cell (caddr (car ps))) (world-w d)))) 0)
                    (all (cdr ps))))))))

;; Spawn angles are axis-aligned, so round the trig.
(define (cos* a) (round (cos a)))
(define (sin* a) (round (sin a)))

(check-true "dungeons are sound across seeds"
            (let loop ((seed 1))
              (or (> seed 25) (and (dungeon-ok? seed) (loop (+ seed 1))))))
(check-equal "same seed, same barrow"
             (world-placements (generate-dungeon (make-rng 99)))
             (world-placements (generate-dungeon (make-rng 99))))
(check-false "different seeds, different barrows"
             (equal? (world-placements (generate-dungeon (make-rng 1)))
                     (world-placements (generate-dungeon (make-rng 2)))))

(let ((d (generate-dungeon (make-rng 5))))
  (check-false "unexplored at first" (explored? d 0 0))
  (explore! d (world-spawn-x d) (world-spawn-y d) 2)
  (check-true "explored around the player"
              (explored? d (cell (world-spawn-x d)) (cell (world-spawn-y d)))))

;; Walls stand two stories tall outdoors and one underground, unless given a height.
(check-equal "town wall" 2 (tile-height town 100 100))
(check-equal "crypt wall" 1 (tile-height (generate-dungeon (make-rng 1)) 0 0))
(check-equal "past the edge" 2 (tile-height town -1 3))
(let ((moor (parse-world 'exterior "Moor" '("..." ".#." "..."))))
  (height-set! moor 1 1 9)
  (check-equal "a landmark" 9 (tile-height moor 1.5 1.5))
  (check-equal "the tallest" 9 (world-max-height moor))
  (check-equal "its neighbor is unchanged" 2 (tile-height moor 0 0)))

;; A map can be made straight from its bytes, one to a tile.
(let* ((tiles (bytevector 0 0 0 0 3 0))
       (moor (make-world 'exterior "Moor" 3 2 tiles 0.5 0.5 0.0 '())))
  (check-equal "a cliff" tile:cliff (tile-at moor 1 1))
  (check-equal "open ground" tile:floor (tile-at moor 2 1))
  (check-equal "a byte of tiles each" 6 (bytevector-length (world-tiles moor)))
  (check-equal "a byte of memory each" 6 (bytevector-length (world-explored moor)))
  (check-true "the wrong number of tiles is refused"
              (guard (e (#t #t)) (make-world 'exterior "Moor" 3 3 tiles 0.5 0.5 0.0 '()) #f)))
(check-true "a crypt's tiles are bytes" (bytevector? (world-tiles (generate-dungeon (make-rng 1)))))

(check-done)
