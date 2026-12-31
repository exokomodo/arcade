;; Tile maps: the hand-built town of Cinderfell and seeded barrow dungeons.
;; Cell (x, y) spans [x, x+1) x [y, y+1); y grows southward.
(define-library (ashmoor world)
  (export tile:floor tile:stone tile:house tile:cliff tile:door tile:stairs tile:shrine tile:moss
          tile:locked-door tile:secret tile:stairs-down tile:road tile:water tile:marsh tile-set!
          make-world world? world-kind world-name world-w world-h world-spawn-x world-spawn-y world-spawn-angle
          world-placements world-tiles tile-at solid? ground-tile? ground-height edge-height cell-height tile-height height-set!
          world-max-height parse-world make-town generate-dungeon
          flood-distances reachable? world-explored explore! explored?)
  (import (scheme base) (scheme cxr) (scheme inexact) (ashmoor rng) (ashmoor crypt))
  (begin
    (define tile:floor 0)
    (define tile:stone 1)
    (define tile:house 2)
    (define tile:cliff 3)
    (define tile:door 4)   ; barrow entrance, in town
    (define tile:stairs 5) ; way back up, in a dungeon
    (define tile:shrine 6) ; the hearth shrine, in town
    (define tile:moss 7)
    (define tile:locked-door 8)
    (define tile:secret 9)
    (define tile:stairs-down 10)
    ;; Ground to walk on, besides tile:floor. Every tile from here up is ground.
    (define tile:road 16)
    (define tile:water 17) ; ponytail: shallow everywhere; swimming needs rules of its own
    (define tile:marsh 18)

    (define pi (* 4 (atan 1)))

    (define-record-type <world>
      (%make-world kind name w h tiles heights max-height explored spawn-x spawn-y spawn-angle placements)
      world?
      (kind world-kind)
      (name world-name)
      (w world-w)
      (h world-h)
      (tiles world-tiles) ; bytes, row by row
      (heights %heights) ; of the walls, in stories
      (max-height world-max-height %max-height-set!)
      (explored world-explored) ; bytes: 1 for a tile the player has been near, else 0
      (spawn-x world-spawn-x)
      (spawn-y world-spawn-y)
      (spawn-angle world-spawn-angle)
      ;; Each is (kind x y) or (kind x y amount); creatures and items alike.
      (placements world-placements))

    ;; A map of tiles, one byte each. Loops over every tile of a large map are slow, so it
    ;; is loaded, saved, and copied in blocks.
    (define (make-world kind name w h tiles sx sy angle placements)
      (unless (= (bytevector-length tiles) (* w h))
        (error "a map needs one tile for each cell" name w h (bytevector-length tiles)))
      (let ((stories (default-height kind)))
        (%make-world kind name w h tiles (make-bytevector (* w h) stories) stories
                     (make-bytevector (* w h) 0) sx sy angle placements)))

    (define (default-height kind) (if (eq? kind 'dungeon) 1 2))

    (define (cell v) (exact (floor v)))

    (define (in-bounds? w x y)
      (and (>= x 0) (>= y 0) (< x (world-w w)) (< y (world-h w))))

    (define (tile-at w x y)
      (let ((cx (cell x)) (cy (cell y)))
        (if (in-bounds? w cx cy)
            (bytevector-u8-ref (world-tiles w) (+ cx (* cy (world-w w))))
            tile:cliff)))

    (define (tile-set! w x y t)
      (let ((cx (cell x)) (cy (cell y)))
        (when (in-bounds? w cx cy)
          (bytevector-u8-set! (world-tiles w) (+ cx (* cy (world-w w))) t))))

    ;; How tall the wall at a cell is, in stories of one tile. Open floor has a height too,
    ;; which a wall built there takes.
    (define (tile-height w x y)
      (let ((cx (cell x)) (cy (cell y)))
        (if (in-bounds? w cx cy)
            (cell-height w (+ cx (* cy (world-w w))))
            (edge-height w))))

    (define (cell-height w i) (bytevector-u8-ref (%heights w) i))

    ;; Of the cliff around the map.
    (define (edge-height w) (default-height (world-kind w)))

    ;; Sets a wall's height, from 1 to 255.
    (define (height-set! w x y height)
      (let ((cx (cell x)) (cy (cell y)))
        (when (in-bounds? w cx cy)
          (bytevector-u8-set! (%heights w) (+ cx (* cy (world-w w))) height)
          (%max-height-set! w (max height (world-max-height w))))))

    (define (ground-tile? t) (or (= t tile:floor) (>= t tile:road)))

    (define (solid? w x y)
      (not (ground-tile? (tile-at w x y))))

    ;; How high up someone stands at (x, y): on the ground, or on top of a wall or roof.
    ;; Nobody can stand on the walls of a dungeon, which reach its ceiling, or off the map.
    (define (ground-height w x y)
      (cond ((not (solid? w x y)) 0.0)
            ((or (eq? (world-kind w) 'dungeon) (not (in-bounds? w (cell x) (cell y)))) 1e30)
            (else (inexact (tile-height w x y)))))

    ;; Automap memory: marks cells within radius of (x, y).
    (define (explore! w x y radius)
      (let ((cx (cell x)) (cy (cell y)))
        (do ((j (- cy radius) (+ j 1))) ((> j (+ cy radius)))
          (do ((i (- cx radius) (+ i 1))) ((> i (+ cx radius)))
            (when (in-bounds? w i j)
              (bytevector-u8-set! (world-explored w) (+ i (* j (world-w w))) 1))))))

    (define (explored? w x y)
      (and (in-bounds? w x y)
           (= 1 (bytevector-u8-ref (world-explored w) (+ x (* y (world-w w)))))))

    ;; ASCII maps. # cliff, h house, w shrine, B barrow door, . floor, = road, ~ water, " marsh,
    ;; @ spawn (facing north).
    (define (parse-world kind name rows)
      (let* ((h (length rows))
             (w (string-length (car rows)))
             (tiles (make-bytevector (* w h) tile:floor))
             (spawn (list 1.5 1.5)))
        (let row-loop ((y 0) (rows rows))
          (when (pair? rows)
            (let col-loop ((x 0))
              (when (< x w)
                (let ((c (string-ref (car rows) x)))
                  (bytevector-u8-set! tiles (+ x (* y w))
                                      (case c
                                        ((#\#) tile:cliff)
                                        ((#\h) tile:house)
                                        ((#\w) tile:shrine)
                                        ((#\B) tile:door)
                                        ((#\S) tile:stone)
                                        ((#\=) tile:road)
                                        ((#\~) tile:water)
                                        ((#\") tile:marsh)
                                        (else tile:floor)))
                  (when (char=? c #\@) (set! spawn (list (+ x 0.5) (+ y 0.5)))))
                (col-loop (+ x 1))))
            (row-loop (+ y 1) (cdr rows))))
        (make-world kind name w h tiles (car spawn) (cadr spawn) (* -0.5 pi) '())))

    (define town-rows
      '("########################"
        "#......................#"
        "#..hhhh.......hhhhh....#"
        "#..hhhh.......hhhhh....#"
        "#..hhhh.......hhhhh....#"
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

    ;; Dungeons: modular 7x7 rooms assembled via (ashmoor crypt).

    (define (iota* n)
      (let loop ((i (- n 1)) (acc '()))
        (if (< i 0) acc (loop (- i 1) (cons i acc)))))

    (define (filter-list keep? xs)
      (let loop ((xs xs) (acc '()))
        (cond ((null? xs) (reverse acc))
              ((keep? (car xs)) (loop (cdr xs) (cons (car xs) acc)))
              (else (loop (cdr xs) acc)))))

    (define (room-interior-floor w room)
      (let ((ox (room-origin-x room))
            (oy (room-origin-y room)))
        (let yloop ((ry 1) (acc '()))
          (if (= ry (- room-size 1))
              (reverse acc)
              (yloop (+ ry 1)
                     (let xloop ((rx 1) (acc acc))
                       (if (= rx (- room-size 1))
                           acc
                           (let ((x (+ ox rx)) (y (+ oy ry)))
                             (xloop (+ rx 1)
                                    (if (not (solid? w x y))
                                        (cons (cons x y) acc)
                                        acc))))))))))

    (define (pick-stairs-spot entrance)
      (let* ((ox (room-origin-x entrance))
             (oy (room-origin-y entrance))
             (tmpl (room-template entrance))
             (wall-dir (let loop ((ds directions))
                         (cond ((null? ds) 'south)
                               ((eq? (template-socket tmpl (car ds)) 'none) (car ds))
                               (else (loop (cdr ds)))))))
        (case wall-dir
          ((south) (list (+ ox 3) (+ oy 6) (+ ox 3) (+ oy 5) 0 -1))
          ((west)  (list ox       (+ oy 3) (+ ox 1) (+ oy 3) 1 0))
          ((north) (list (+ ox 3) oy       (+ ox 3) (+ oy 1) 0 1))
          (else    (list (+ ox 6) (+ oy 3) (+ ox 5) (+ oy 3) -1 0)))))

    (define (pick-wight-spot w boss)
      (let ((cx (+ (room-origin-x boss) 3))
            (cy (+ (room-origin-y boss) 3)))
        (let loop ((offsets '((1 . 0) (-1 . 0) (0 . 1) (0 . -1) (0 . 0))))
          (let ((x (+ cx (caar offsets)))
                (y (+ cy (cdar offsets))))
            (if (or (null? (cdr offsets)) (not (solid? w x y)))
                (list (+ x 0.5) (+ y 0.5))
                (loop (cdr offsets)))))))

    (define (generate-dungeon rng . opts)
      (let* ((crypt (if (pair? opts) (assemble-crypt rng (car opts)) (assemble-crypt rng)))
             (dname (if (and (pair? opts) (pair? (cdr opts))) (cadr opts) "Vel Aruun Barrow"))
             (ww (crypt-width crypt))
             (wh (crypt-height crypt))
             (tiles (apply bytevector (vector->list (crypt-tiles crypt))))
             (w (make-world 'dungeon dname ww wh tiles 0 0 0 '())))
        ;; Lightly weather plain stone walls with moss before placing stairs.
        (do ((i 0 (+ i 1))) ((= i (* ww wh)))
          (when (and (= (bytevector-u8-ref (world-tiles w) i) tile:stone)
                     (< (rng-float! rng) 0.12))
            (bytevector-u8-set! (world-tiles w) i tile:moss)))
        (let* ((entrance (crypt-entrance-room crypt))
               (boss (crypt-boss-room crypt))
               (spot (pick-stairs-spot entrance))
               (sx (car spot)) (sy (cadr spot))
               (fx (caddr spot)) (fy (cadddr spot))
               (dx (list-ref spot 4)) (dy (list-ref spot 5)))
          (tile-set! w sx sy tile:stairs)
          (let ((placements (populate rng w (crypt-rooms crypt) entrance boss)))
            (%make-world 'dungeon dname ww wh (world-tiles w) (%heights w) (world-max-height w)
                         (world-explored w)
                         (+ fx 0.5) (+ fy 0.5)
                         (atan dy dx)
                         placements)))))

    (define (populate rng w rooms entrance boss)
      (let loop ((rs rooms) (acc '()))
        (if (null? rs)
            (reverse acc)
            (let ((r (car rs)))
              (loop
                (cdr rs)
                (cond
                  ((eq? r entrance) acc)
                  ((eq? r boss)
                   (let* ((cx (+ (room-origin-x r) 3.5))
                          (cy (+ (room-origin-y r) 3.5))
                          (wpos (pick-wight-spot w r)))
                     (append (list (cons 'wight wpos)
                                   (list 'reliquary cx cy))
                             acc)))
                  (else
                   (let* ((cells (room-interior-floor w r))
                          (west-clear (filter-list (lambda (p) (not (solid? w (- (car p) 1) (cdr p)))) cells))
                          (creature-cells (if (pair? west-clear) west-clear cells))
                          (spot-from (lambda (pool)
                                       (let ((p (rng-pick! rng pool)))
                                         (list (+ (car p) 0.5) (+ (cdr p) 0.5)))))
                          (skeleton-prob (if (> (room-depth r) 2) 0.55 0.35))
                          (vault? (eq? (template-shape (room-template r)) 'vault))
                          (creatures
                            (if (pair? creature-cells)
                                (map (lambda (i)
                                       (cons (if (< (rng-float! rng) skeleton-prob) 'skeleton 'rat)
                                             (spot-from creature-cells)))
                                     (iota* (rng-int! rng 1 2)))
                                '()))
                          (gold (if (and (pair? cells) (or vault? (< (rng-float! rng) 0.5)))
                                    (list (append (list 'gold)
                                                  (spot-from cells)
                                                  (list (rng-int! rng 5 25))))
                                    '()))
                          (potion (if (and (pair? cells)
                                           (< (rng-float! rng) (if vault? 0.6 0.3)))
                                      (list (cons 'potion (spot-from cells)))
                                      '())))
                     (append creatures gold potion acc)))))))))))
