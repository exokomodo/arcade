;; Tile maps: the hand-built town of Cinderfell and seeded barrow dungeons.
;; Cell (x, y) spans [x, x+1) x [y, y+1); y grows southward.
(define-library (ashmoor world)
  (export tile:floor tile:stone tile:house tile:cliff tile:door tile:stairs tile:shrine tile:moss
          world? world-kind world-name world-w world-h world-spawn-x world-spawn-y world-spawn-angle
          world-placements tile-at solid? parse-world make-town generate-dungeon
          flood-distances reachable? world-explored explore! explored?)
  (import (scheme base) (scheme cxr) (scheme inexact) (ashmoor rng))
  (begin
    (define tile:floor 0)
    (define tile:stone 1)
    (define tile:house 2)
    (define tile:cliff 3)
    (define tile:door 4)   ; barrow entrance, in town
    (define tile:stairs 5) ; way back up, in a dungeon
    (define tile:shrine 6) ; the hearth shrine, in town
    (define tile:moss 7)

    (define pi (* 4 (atan 1)))

    (define-record-type <world>
      (%make-world kind name w h tiles explored spawn-x spawn-y spawn-angle placements)
      world?
      (kind world-kind)
      (name world-name)
      (w world-w)
      (h world-h)
      (tiles %tiles)
      (explored world-explored)
      (spawn-x world-spawn-x)
      (spawn-y world-spawn-y)
      (spawn-angle world-spawn-angle)
      ;; Each is (kind x y) or (kind x y amount); creatures and items alike.
      (placements world-placements))

    (define (make-world kind name w h tiles sx sy angle placements)
      (%make-world kind name w h tiles (make-vector (* w h) #f) sx sy angle placements))

    (define (cell v) (exact (floor v)))

    (define (in-bounds? w x y)
      (and (>= x 0) (>= y 0) (< x (world-w w)) (< y (world-h w))))

    (define (tile-at w x y)
      (let ((cx (cell x)) (cy (cell y)))
        (if (in-bounds? w cx cy)
            (vector-ref (%tiles w) (+ cx (* cy (world-w w))))
            tile:cliff)))

    (define (tile-set! w x y t)
      (vector-set! (%tiles w) (+ x (* y (world-w w))) t))

    (define (solid? w x y)
      (not (= (tile-at w x y) tile:floor)))

    ;; Automap memory: marks cells within radius of (x, y).
    (define (explore! w x y radius)
      (let ((cx (cell x)) (cy (cell y)))
        (do ((j (- cy radius) (+ j 1))) ((> j (+ cy radius)))
          (do ((i (- cx radius) (+ i 1))) ((> i (+ cx radius)))
            (when (in-bounds? w i j)
              (vector-set! (world-explored w) (+ i (* j (world-w w))) #t))))))

    (define (explored? w x y)
      (and (in-bounds? w x y)
           (vector-ref (world-explored w) (+ x (* y (world-w w))))))

    ;; ASCII maps. # cliff, h house, w shrine, B barrow door, . floor,
    ;; @ spawn (facing north), N the hedge-priest.
    (define (parse-world kind name rows)
      (let* ((h (length rows))
             (w (string-length (car rows)))
             (tiles (make-vector (* w h) tile:floor))
             (spawn (list 1.5 1.5))
             (placements '()))
        (let row-loop ((y 0) (rows rows))
          (when (pair? rows)
            (let col-loop ((x 0))
              (when (< x w)
                (let ((c (string-ref (car rows) x)))
                  (vector-set! tiles (+ x (* y w))
                               (case c
                                 ((#\#) tile:cliff)
                                 ((#\h) tile:house)
                                 ((#\w) tile:shrine)
                                 ((#\B) tile:door)
                                 ((#\S) tile:stone)
                                 (else tile:floor)))
                  (case c
                    ((#\@) (set! spawn (list (+ x 0.5) (+ y 0.5))))
                    ((#\N) (set! placements (cons (list 'npc (+ x 0.5) (+ y 0.5)) placements)))))
                (col-loop (+ x 1))))
            (row-loop (+ y 1) (cdr rows))))
        (make-world kind name w h tiles (car spawn) (cadr spawn) (* -0.5 pi) (reverse placements))))

    (define town-rows
      '("########################"
        "#......................#"
        "#..hhhh.......hhhhh....#"
        "#..hhhh.......hhhhh....#"
        "#..hhhh..N....hhhhh....#"
        "#......................#"
        "#.........ww...........#"
        "#.........ww.......hhh.#"
        "#..................hhh.#"
        "#...hhhhh..........hhh.#"
        "#...hhhhh..............#"
        "#...hhhhh..............#"
        "#......................#"
        "#..........@...........#"
        "#......................#"
        "#........SSBSS.........#"
        "#........SSSSS.........#"
        "########################"))

    (define (make-town)
      (parse-world 'town "Cinderfell" town-rows))

    ;; Breadth-first step counts from a cell; -1 where unreachable.
    (define (flood-distances w sx sy)
      (let* ((ww (world-w w)) (dist (make-vector (* ww (world-h w)) -1)))
        (vector-set! dist (+ sx (* sy ww)) 0)
        (let loop ((frontier (list (cons sx sy))) (next '()))
          (cond
            ((pair? frontier)
             (let* ((x (caar frontier)) (y (cdar frontier))
                    (d (vector-ref dist (+ x (* y ww)))))
               (loop (cdr frontier)
                     (let try ((dirs '((1 . 0) (-1 . 0) (0 . 1) (0 . -1))) (next next))
                       (if (null? dirs)
                           next
                           (let ((nx (+ x (caar dirs))) (ny (+ y (cdar dirs))))
                             (if (and (in-bounds? w nx ny)
                                      (not (solid? w nx ny))
                                      (< (vector-ref dist (+ nx (* ny ww))) 0))
                                 (begin
                                   (vector-set! dist (+ nx (* ny ww)) (+ d 1))
                                   (try (cdr dirs) (cons (cons nx ny) next)))
                                 (try (cdr dirs) next))))))))
            ((pair? next) (loop (reverse next) '()))
            (else dist)))))

    (define (reachable? w x0 y0 x1 y1)
      (>= (vector-ref (flood-distances w x0 y0) (+ x1 (* y1 (world-w w)))) 0))

    ;; Dungeons: rooms joined in placement order by L-shaped corridors.
    ;; A room is a vector: x y w h.

    (define dungeon-size 40)

    (define (room-cx r) (+ (vector-ref r 0) (quotient (vector-ref r 2) 2)))
    (define (room-cy r) (+ (vector-ref r 1) (quotient (vector-ref r 3) 2)))

    (define (rooms-overlap? a b)
      (not (or (> (vector-ref a 0) (+ (vector-ref b 0) (vector-ref b 2)))
               (> (vector-ref b 0) (+ (vector-ref a 0) (vector-ref a 2)))
               (> (vector-ref a 1) (+ (vector-ref b 1) (vector-ref b 3)))
               (> (vector-ref b 1) (+ (vector-ref a 1) (vector-ref a 3))))))

    (define (place-rooms rng)
      (let loop ((tries 0) (rooms '()))
        (if (or (= tries 80) (= (length rooms) 9))
            (reverse rooms)
            (let* ((rw (rng-int! rng 3 7)) (rh (rng-int! rng 3 7))
                   (room (vector (rng-int! rng 2 (- dungeon-size rw 2))
                                 (rng-int! rng 2 (- dungeon-size rh 2))
                                 rw rh)))
              (loop (+ tries 1)
                    (if (let any ((rs rooms))
                          (and (pair? rs) (or (rooms-overlap? room (car rs)) (any (cdr rs)))))
                        rooms
                        (cons room rooms)))))))

    (define (carve! w x0 y0 x1 y1)
      (do ((y (min y0 y1) (+ y 1))) ((> y (max y0 y1)))
        (do ((x (min x0 x1) (+ x 1))) ((> x (max x0 x1)))
          (tile-set! w x y tile:floor))))

    (define (connect! w rng a b)
      (let ((ax (room-cx a)) (ay (room-cy a)) (bx (room-cx b)) (by (room-cy b)))
        (if (< (rng-float! rng) 0.5)
            (begin (carve! w ax ay bx ay) (carve! w bx ay bx by))
            (begin (carve! w ax ay ax by) (carve! w ax by bx by)))))

    ;; A wall cell beside the first room, with the floor cell in front of it.
    (define (stairs-spot w room)
      (let ((x0 (vector-ref room 0)) (y0 (vector-ref room 1))
            (rw (vector-ref room 2)) (rh (vector-ref room 3)))
        (let loop ((candidates
                     (append
                       (map (lambda (i) (list (+ x0 i) (- y0 1) 0 1)) (iota* rw))
                       (map (lambda (i) (list (- x0 1) (+ y0 i) 1 0)) (iota* rh))
                       (map (lambda (i) (list (+ x0 rw) (+ y0 i) -1 0)) (iota* rh))
                       (map (lambda (i) (list (+ x0 i) (+ y0 rh) 0 -1)) (iota* rw)))))
          (let* ((c (car candidates)) (x (car c)) (y (cadr c)))
            (if (or (null? (cdr candidates))
                    (and (solid? w x y)
                         (not (solid? w (+ x (caddr c)) (+ y (fourth c))))))
                c
                (loop (cdr candidates)))))))

    (define (iota* n)
      (let loop ((i (- n 1)) (acc '()))
        (if (< i 0) acc (loop (- i 1) (cons i acc)))))

    (define (fourth xs) (cadddr xs))

    (define (generate-dungeon rng)
      (let* ((n dungeon-size)
             (w (make-world 'dungeon "Vel Aruun Barrow" n n (make-vector (* n n) tile:stone)
                            0 0 0 '()))
             (rooms (place-rooms rng)))
        (for-each (lambda (r)
                    (carve! w (vector-ref r 0) (vector-ref r 1)
                            (+ (vector-ref r 0) (vector-ref r 2) -1)
                            (+ (vector-ref r 1) (vector-ref r 3) -1)))
                  rooms)
        (let link ((rs rooms))
          (when (and (pair? rs) (pair? (cdr rs)))
            (connect! w rng (car rs) (cadr rs))
            (link (cdr rs))))
        (do ((i 0 (+ i 1))) ((= i (* n n)))
          (when (and (= (vector-ref (%tiles w) i) tile:stone) (< (rng-float! rng) 0.18))
            (vector-set! (%tiles w) i tile:moss)))
        (let* ((spot (stairs-spot w (car rooms)))
               (sx (car spot)) (sy (cadr spot))
               (fx (+ sx (caddr spot))) (fy (+ sy (fourth spot))))
          (tile-set! w sx sy tile:stairs)
          (let* ((dist (flood-distances w fx fy))
                 (far (let pick ((rs (cdr rooms)) (best (car rooms)) (best-d -1))
                        (if (null? rs)
                            best
                            (let ((d (vector-ref dist (+ (room-cx (car rs)) (* (room-cy (car rs)) n)))))
                              (if (> d best-d)
                                  (pick (cdr rs) (car rs) d)
                                  (pick (cdr rs) best best-d))))))
                 (placements (populate rng w rooms far)))
            (%make-world 'dungeon "Vel Aruun Barrow" n n (%tiles w) (world-explored w)
                         (+ fx 0.5) (+ fy 0.5)
                         (atan (fourth spot) (caddr spot))
                         placements)))))

    (define (populate rng w rooms far)
      (let loop ((rs (cdr rooms)) (acc '()))
        (if (null? rs)
            (reverse acc)
            (let* ((r (car rs))
                   (cx (+ (room-cx r) 0.5)) (cy (+ (room-cy r) 0.5))
                   (spot (lambda ()
                           (list (+ (vector-ref r 0) (rng-int! rng 0 (- (vector-ref r 2) 1)) 0.5)
                                 (+ (vector-ref r 1) (rng-int! rng 0 (- (vector-ref r 3) 1)) 0.5)))))
              (loop
                (cdr rs)
                (if (eq? r far)
                    (append (list (list 'wight (+ cx (if (solid? w (+ cx 1) cy) 0 1)) cy)
                                  (list 'reliquary cx cy))
                            acc)
                    (let* ((creatures
                             (map (lambda (i)
                                    (cons (if (< (rng-float! rng) 0.6) 'rat 'skeleton) (spot)))
                                  (iota* (rng-int! rng 1 2))))
                           (gold (if (< (rng-float! rng) 0.5)
                                     (list (append (list 'gold) (spot) (list (rng-int! rng 5 25))))
                                     '()))
                           (potion (if (< (rng-float! rng) 0.3)
                                       (list (cons 'potion (spot)))
                                       '())))
                      (append creatures gold potion acc))))))))))
