(import (scheme base) (scheme inexact) (check) (kaiju sphere) (kaiju world) (kaiju city) (kaiju wreck))
(define (count-if ok? xs) (let loop ((xs xs) (n 0)) (if (null? xs) n (loop (cdr xs) (if (ok? (car xs)) (+ n 1) n)))))
(define (building? n) (eq? 'building (thing-kind (node-thing n))))
(define (all t) #t)
(define (filter-lots ns) (let loop ((ns ns) (out '())) (cond ((null? ns) out) ((building? (car ns)) (loop (cdr ns) (cons (car ns) out))) (else (loop (cdr ns) out)))))

;; The planet that cells and things were tuned on hasn't changed, apart from its towns.
(use-planet-radius! 2000.0)
(let* ((w (make-world 7 home-look)) (fr (world-start w)) (ground 0.0) (count 0) (tall 0.0) (wide 0.0) (red 0)
       (see! (lambda (angle level)
               (visit-world w (frame-up fr) angle level 100000
                            (lambda (n) (set! red (+ red (vector-ref (ground-color w n (node-center n) (node-radius n)) 0))))
                            (lambda (n)
                              (set! count (+ count 1))
                              (set! tall (+ tall (thing-full-height (node-thing n))))
                              (set! wide (+ wide (thing-width (node-thing n)))))))))
  (do ((i 0 (+ i 1))) ((= i 60))
    (set! ground (+ ground (terrain-radius w (frame-up (frame-walk fr (cos (* i 1.0)) (sin (* i 1.0)) (* 0.05 i)))))))
  (see! 0.15 8)
  (see! 3.0 4)
  (check-near "home terrain" 120376.20191860704 ground)
  (check-equal "home things" 1035 count)
  (check-near "their heights" 31193.313043067046 tall)
  (check-near "their widths" 8048.200000000028 wide)
  (check-equal "home colors" 491816 red))

(define world (make-world 7 home-look))
(define start (world-start world))

(define (visit center angle level)
  (let ((ground '()) (things '()))
    (visit-world world center angle level 100000
                 (lambda (n) (set! ground (cons n ground)))
                 (lambda (n) (set! things (cons n things))))
    (cons ground things)))

;; The six faces cover the whole ball: level 4 has 6 * 16 * 16 cells.
(check-equal "whole planet" 1536 (length (car (visit #(0.0 1.0 0.0) pi 4))))

;; A tight budget shows coarse ground first, with no gaps, and catches up over later calls.
(let* ((fresh (make-world 7 home-look)) (count 0) (area 0.0)
       (look (lambda () (set! count 0) (set! area 0.0)
               (visit-world fresh #(0.0 1.0 0.0) pi 4 30
                            (lambda (n) (set! count (+ count 1))
                                    (set! area (+ area (expt 0.25 (node-level n)))))
                            (lambda (n) #f)))))
  (look)
  (check-true "coarse at first" (< count 1536))
  (check-near "no gaps" 6.0 area)
  (do ((i 0 (+ i 1))) ((= i 80)) (look))
  (check-equal "then complete" 1536 count))

(define near (visit (frame-up start) 0.03 8))
(check-true "ground around the egg" (> (length (car near)) 20))
(check-true "a cell sits under the egg"
            (let loop ((ns (car near)))
              (and (pair? ns)
                   (or (> (dot (node-center (car ns)) (frame-up start)) (cos (/ (cell-size 8) (planet-radius))))
                       (loop (cdr ns))))))
(check-true "ground stays near the planet's radius"
            (let loop ((ns (car near)))
              (or (null? ns) (and (< 1970.0 (node-radius (car ns)) 2070.0) (loop (cdr ns))))))
(check-false "the egg is outside town" (town-near? world (frame-up start)))

;; The town ahead is full of buildings.
(define downtown (frame-up (town-middle world 0)))
(define standing (town-things world downtown downtown 150.0 #t #f))
(check-true "a town ahead" (> (dot downtown (frame-up (frame-walk start 0.0 1.0 0.15))) (cos 0.1)))
(check-true "at least 20 buildings" (>= (count-if building? standing) 20))

;; A cell never holds a thing inside a bigger thing's cell.
(let* ((all (cdr near)) (t (car all)))
  (check-false "standing" (thing-eaten? (node-thing t)))
  (thing-eat! (node-thing t) 5.0)
  (thing-height-set! (node-thing t) 0.1)
  (check-true "eaten things are remembered on the next visit"
              (memq t (cdr (visit (frame-up start) 0.03 8))))
  (thing-revive! (node-thing t))
  (check-equal "regrown to full height" (thing-full-height (node-thing t)) (thing-height (node-thing t))))

;; Roofs hold you up from above, but not from below or beside.
(let* ((tower (let loop ((ns standing)) (if (building? (car ns)) (car ns) (loop (cdr ns)))))
       (up (node-center tower)) (roof (roof-radius tower)) (ground (terrain-radius world up))
       (b (lot-box (plot-lot tower))) (half (* 0.5 (- (box-y1 b) (box-y0 b))))
       (beside (lambda (meters) ; toward the middle of its north side
                 (town-direction (vector-ref (node-plot tower) 0) (* 0.5 (+ (box-x0 b) (box-x1 b))) (+ (box-y0 b) half meters))))
       (floor-at (lambda (up limit margin) (floor-radius world (list tower) up limit margin all))))
  (check-true "the building is taller than a man" (> (- roof ground) 4.0))
  (check-near "lands on the roof" roof (floor-at up (+ roof 1.0) 0.0))
  (check-near "not from below it" ground (floor-at up (- roof 1.0) 0.0))
  (check-near "inside the edge" roof (floor-at (beside (* 0.85 half)) (+ roof 1.0) 0.0))
  (check-near "past the edge" (terrain-radius world (beside (* 1.2 half)))
              (floor-at (beside (* 1.2 half)) (+ roof 1.0) 0.0))
  (check-near "wide feet catch the edge" roof (floor-at (beside (* 1.2 half)) (+ roof 1.0) (* 0.5 half)))
  (check-near "things that get crushed don't hold" ground
              (floor-radius world (list tower) up (+ roof 1.0) 0.0 (lambda (t) #f))))

(check-equal "same seed, same planet"
             (node-radius (car (car near)))
             (let ((world2 (make-world 7 home-look)) (first #f))
               (visit-world world2 (frame-up start) 0.03 8 100000 (lambda (n) (set! first n)) (lambda (n) #f))
               (node-radius first)))

;; Ground cells get coarser as the kaiju grows, and stop at the coarsest level.
(define (level-at h) (call-with-values (lambda () (ground-level h)) (lambda (level room) level)))
(check-true "coarser when bigger" (> (level-at 8.0) (level-at 80.0) (level-at 250.0)))
(check-equal "coarsest" 4 (level-at 2500.0))

;; Every seed finds dry land to start on.
(do ((seed 1 (+ seed 1))) ((> seed 12))
  (let ((w (make-world seed home-look)))
    (check-true "dry start" (> (terrain-radius w (frame-up (world-start w))) (- (planet-radius) 20.0)))))

;; Bigger planets have more of everything, at the same sizes.
(define (survey radius)
  (use-planet-radius! radius)
  (let* ((w (make-world 7 home-look)) (i (if (= radius 10000.0) 1 0)) (start (town-frame w i)) (town (frame-up (town-middle w i)))
         (ns (town-things w town town 500.0 #f #f)) (buildings (count-if building? ns)) (tall 0.0) (wide 0.0) (steep 0.0) (cell (cell-size (max-level))))
    (for-each (lambda (n) (when (building? n) (set! tall (max tall (thing-full-height (node-thing n)))) (set! wide (max wide (node-size n))))) ns)
    ;; The steepest slope along a walk, in meters per meter.
    (let loop ((i 0) (fr start) (last (terrain-radius w (frame-up start))))
      (when (< i 400)
        (let* ((fr (frame-walk fr 0.6 0.8 (/ 20.0 radius))) (r (terrain-radius w (frame-up fr))))
          (set! steep (max steep (/ (abs (- r last)) 20.0)))
          (loop (+ i 1) fr r))))
    (check-true "dry start" (> (terrain-radius w (frame-up start)) (sea-radius)))
    (check-true "a town ahead" (town-near? w town))
    (check-true "a town's worth of buildings" (< 20 buildings 1600))
    (check-true "none very tall in a small town" (< 6.0 tall 30.0))
    (check-true "or very wide" (< 10.0 wide 60.0))
    (check-true "hills about as steep as home's" (< 0.05 steep 0.7))
    (check-true "cells for the smallest things" (< 3.5 cell 7.0))
    (check-equal "coarsest" 4 (level-at 5000.0))))
(for-each survey '(2000.0 4000.0 6000.0 10000.0))

;; -- The capital, and other towns ---------------------------------------------------------------
(use-planet-radius! 10000.0)
(define home (make-world 7 home-look))
(define city (car (list (vector-ref (node-plot (car (town-things home (frame-up (world-start home)) (frame-up (world-start home)) 30.0 #f #f))) 0))))
(define plan (town-plan city))
(define (at x y) (town-direction city x y))
(define (above x y) (- (terrain-radius home (at x y)) (planet-radius)))
(check-equal "home's first town is the capital" 'capital (plan-kind plan))
;; Every seed has room for it, on dry land by the sea.
(do ((seed 1 (+ seed 1))) ((> seed 8))
  (let* ((w (make-world seed home-look)) (up (frame-up (world-start w))))
    (check-true "a capital for every seed" (and (wall-near w up 5.0) (> (terrain-radius w up) (+ (sea-radius) 2.0))))))
;; Its ground is flat, apart from the kerbs, and runs down into the harbor.
(define street (above -80.0 -380.0))
(for-each (lambda (r) (let ((b (road-box r)))
                        (check-near "streets are level" street (above (* 0.5 (+ (box-x0 b) (box-x1 b))) (* 0.5 (+ (box-y0 b) (box-y1 b)))))))
          (plan-roads plan))
(for-each (lambda (b) (let ((b (block-box b))) (check-near "pavement is a kerb higher" (+ street kerb) (above (+ (box-x0 b) 0.5) (+ (box-y0 b) 0.5))))) (plan-blocks plan))
(check-near "the harbor is sea" (- (sea-radius) (planet-radius)) (above 300.0 -1180.0))
(check-near "drawn ground has no kerb" street (- (bare-radius home (at -300.0 -190.0)) (planet-radius)))
(do ((i 0 (+ i 1))) ((= i 200)) ; no cliffs where the hills begin
  (let ((up (lambda (d) (above (* (+ 1251.0 d) (if (even? i) 1.0 -1.0)) (- (* 10.0 i) 800.0)))))
    (check-true "gentle slopes around it" (< (abs (- (up (* 2.4 i)) (up (+ 5.0 (* 2.4 i))))) 4.0))))
;; Plan and planet agree.
(for-each (lambda (x y) (call-with-values (lambda () (town-spot city (at x y))) (lambda (x2 y2) (check-near "there" x x2) (check-near "and back" y y2))))
          '(0.0 1200.0 -900.0) '(10.0 -1000.0 1240.0))
;; Nothing wild grows in town, or reaches into it.
(let ((wild 0) (count 0))
  (visit-world home (at 0.0 0.0) 0.19 (- (max-level) 1) 1000000 (lambda (n) #f)
               (lambda (n)
                 (set! count (+ count 1))
                 (call-with-values (lambda () (town-spot city (node-center n)))
                   (lambda (x y) (when (< (max (abs x) (abs y)) (+ 1251.0 (* 0.4 (collision-radius n)))) (set! wild (+ wild 1)))))))
  (check-true "plenty grows around it" (> count 300))
  (check-equal "but not in it" 0 wild))

;; -- Walls -------------------------------------------------------------------------------------
(define lots (town-things home (at 200.0 -100.0) (at 200.0 -100.0) 120.0 #f #f))
(for-each
 (lambda (n)
   (when (building? n)
     (let* ((b (lot-box (plot-lot n))) (y (* 0.5 (+ (box-y0 b) (box-y1 b)))) (up (at (- (box-x0 b) 0.4) y)) (w (wall-near home up 3.0)))
       (check-true "a wall beside every building" w)
       (when (eq? n (vector-ref w 3))
         (check-near "this far away" 0.4 (vector-ref w 0))
         (check-true "facing out of it" (> (dot (vector-ref w 1) (add up (scale (node-center n) -1.0))) 0.0))
         (check-near "level with the ground" 0.0 (dot (vector-ref w 1) up))
         (check-near "and as high as its roof" (roof-radius n) (vector-ref w 2)))
       (check-true "walls are where movement stops" (call-with-values (lambda () (barrier n up 0.5)) (lambda (depth out) (< 0.05 depth 0.15)))))))
 lots)
(check-false "no walls out at sea" (wall-near home (at 300.0 -1240.0) 5.0))
(check-false "or out of town" (wall-near home #(0.0 1.0 0.0) 50.0))
(let* ((n (let loop ((ns lots)) (if (building? (car ns)) (car ns) (loop (cdr ns))))) (inside (wall-near home (node-center n) 1.0)))
  (check-true "inside is a negative distance" (< (vector-ref inside 0) 0.0))
  (thing-height-set! (node-thing n) 3.0)
  (check-near "a building cut down has a lower roof" (+ 3.0 (node-radius n)) (vector-ref (wall-near home (node-center n) 1.0) 2))
  (check-true "and nothing left on it" (let loop ((ps (node-props n))) (or (null? ps) (and (not (node-standing? (car ps))) (loop (cdr ps))))))
  (node-eat! n 5.0)
  (check-false "one that was eaten has none" (let ((w (wall-near home (node-center n) 1.0))) (and w (eq? n (vector-ref w 3)))))
  (node-revive! n)
  (check-true "until it is rebuilt" (eq? n (vector-ref (wall-near home (node-center n) 1.0) 3))))

;; A giant eats whole blocks, and what is in them goes too. Eating everything in a block takes the block.
(let* ((wholes (town-things home (at 200.0 -100.0) (at 200.0 -100.0) 120.0 #f #t))
       (whole (let loop ((ns wholes)) (if (plot-lot (car ns)) (loop (cdr ns)) (car ns)))) (block (plot-block whole))
       (inside (map (lambda (l) (or (lot-view l) (block-node home city block))) (block-lots block))))
  (let ((around (lambda (whole?) (length (town-things home (at -400.0 -200.0) (at -400.0 -200.0) 120.0 #f whole?)))))
    (check-true "fewer things to a giant" (< (around #t) (* 0.3 (around #f)))))
  (node-eat! whole 5.0)
  (check-equal "all its buildings" 0 (count-if node-standing? inside))
  (node-revive! whole)
  (check-equal "come back with it" (length inside) (count-if node-standing? inside))
  (for-each (lambda (n) (node-eat! n 6.0)) inside)
  (check-true "house by house" (thing-eaten? (node-thing whole)))
  (node-revive! (car inside))
  (check-false "and it is back with the first house" (thing-eaten? (node-thing whole))))

;; Damage in town can be written down, and done again to the same planet made afresh.
(let* ((eaten (car (filter-lots lots))) (cut (cadr (filter-lots lots))) (fresh (make-world 7 home-look)))
  (thing-height-set! (node-thing cut) 2.5)
  (node-eat! eaten 9.0)
  (for-each (lambda (c) (change-thing! fresh c)) (thing-changes home))
  (let ((same (lambda (n) (let loop ((ns (town-things fresh (node-center n) (node-center n) 1.0 #f #f)))
                            (if (equal? (node-center n) (node-center (car ns))) (node-thing (car ns)) (loop (cdr ns)))))))
    (for-each (lambda (c) (change-thing! fresh c)) '((town 299 0 0 1.0 #f) (town 0 9999 0 1.0 #f) (town 0 0 9999 1.0 #f))) ; and nonsense does nothing
    (check-near "still eaten" 9.0 (thing-eaten? (same eaten)))
    (check-near "still cut down" 2.5 (thing-height (same cut)))))

;; Holes: they can be walked into, stood in, and seen through.
(define (fresh-tower w)
  (let loop ((ns (filter-lots (town-things w (at 220.0 -110.0) (at 220.0 -110.0) 80.0 #t #f))) (best #f))
    (cond ((null? ns) best) ((or (not best) (> (thing-height (node-thing (car ns))) (thing-height (node-thing best)))) (loop (cdr ns) (car ns))) (else (loop (cdr ns) best)))))
(define (break! n ok? now) (let ((w (node-wreck! n))) (wreck-break! w (wreck-cells w ok?)) (node-broke! n now)))
(define ruined (make-world 7 home-look))
(let* ((n (fresh-tower ruined)) (b (lot-box (plot-lot n))) (y (+ (box-y0 b) (* 0.5 (/ (- (box-y1 b) (box-y0 b)) (wreck-rows (node-wreck! n))))))
       (inside (at (+ (box-x0 b) 1.5) y)) (foot (node-radius n)) (floor-at (lambda (limit) (- (floor-radius ruined (list n) inside (+ foot limit) 0.0 all) foot))))
  (check-true "breakable" (node-breakable? n))
  (check-equal "one box while whole" (list n) (node-parts n))
  (break! n (lambda (i j k) (and (= i 0) (= j 0) (< 1 k 4))) 100.0)
  (check-near "as tall as before" (thing-full-height (node-thing n)) (thing-height (node-thing n)))
  (check-near "a floor in the hole" (* 2.0 (/ 250.0 76)) (floor-at 8.0))
  (check-near "the street under it" 0.0 (floor-at 1.0))
  (check-near "the roof over it" 250.0 (floor-at 251.0))
  (let ((wall (lambda (z) (vector-ref (wall-near ruined (at (- (box-x0 b) 0.5) y) 4.0 (+ foot z)) 0))) (cell (/ (- (box-x1 b) (box-x0 b)) (wreck-columns (node-wreck n)))))
    (check-near "the wall is close at the street" 0.5 (wall 1.0))
    (check-near "and a room deep at the hole" (min (+ 0.5 cell) (sqrt (+ 0.25 (square (* 0.5 cell))))) (wall 8.0)))
  (check-true "whatever is on the roof stays" (let loop ((ps (node-props n))) (or (null? ps) (and (node-standing? (car ps)) (loop (cdr ps)))))))

;; It can be written down, and done again to the same planet made afresh.
(define (other w) (cadr (filter-lots (town-things w (at -300.0 -60.0) (at -300.0 -60.0) 80.0 #f #f))))
(define (whole-block w) (block-node w (vector-ref (node-plot (other w)) 0) (plan-block-at (town-plan (vector-ref (node-plot (other w)) 0)) 0.0 100.0)))
(break! (other ruined) (lambda (i j k) (>= k 2)) 160.0)
(node-eat! (whole-block ruined) 190.0)
(let ((damage (world-damage ruined 200.0)) (again (make-world 7 home-look)))
  (check-equal "three places, by how long ago" '(10 40 100) (let ((ages (map cadddr damage))) (map (lambda (a) (car (memv a ages))) '(10 40 100))))
  (damage-world! again (append '((0 9999 0 5) (0 0 9999 5) (9999 0 0 5) (0.5 0 0 5) (0 0 0 5 0 99999)) damage) 1000.0) ; and nonsense does nothing
  (check-equal "the same holes" damage (world-damage again 1000.0))
  (check-equal "and nothing else is hurt" 3 (length (world-damage again 1000.0)))
  (check-near "just as low" (thing-height (node-thing (other ruined))) (thing-height (node-thing (other again)))))

;; -- Rebuilding: over half an hour, and only where nobody sees it
(define (rebuild-until! w from to hidden?) ; returns how often something changed
  (let ((changes 0))
    (do ((now from (+ now 10.0))) ((> now to) changes) (rebuild-some! w now 50 (lambda (n) hidden?) (lambda (n) (set! changes (+ changes 1)))))))
(let* ((n (other ruined)) (w (node-wreck n)) (broken (wreck-broken w)))
  (check-equal "never in view" 0 (rebuild-until! ruined 200.0 1000.0 #f))
  (check-true "bit by bit out of it" (> (rebuild-until! ruined 1000.0 1100.0 #t) 0))
  (check-true "about half by half time" (< (* 0.3 broken) (wreck-broken w) (* 0.7 broken)))
  (check-true "what is gone waits" (thing-eaten? (node-thing (whole-block ruined))))
  (rebuild-until! ruined 1100.0 1955.0 #t)
  (check-true "almost done" (< 0 (wreck-broken w) (* 0.2 broken)))
  (rebuild-until! ruined 1955.0 2000.0 #t)
  (check-equal "whole in the end" '(#f ()) (list (node-wreck n) (world-damage ruined 2000.0)))
  (check-near "and as tall as ever" (thing-full-height (node-thing n)) (thing-height (node-thing n))))

;; Every building is drawn by one cell, and nothing is drawn twice, however far away.
(for-each
 (lambda (level)
   (let ((seen '()))
     (let visit ((node #f) (kids (world-roots home)))
       (for-each (lambda (n)
                   (when (and (city-cell? home n) (> (dot (node-center n) (at 0.0 0.0)) (cos 0.8)))
                     (if (< (node-level n) level) (visit n (node-children! home n))
                         (call-with-values (lambda () (city-cell-things home n 2))
                           (lambda (own near small whole)
                             (for-each (lambda (m) (when (and (eq? plan (town-plan (vector-ref (node-plot m) 0))) (not (plot-lot m))) (set! seen (cons (plot-block m) seen)))) (append own near whole)))))))
                 kids))
     (check-equal "every block once" (length (plan-blocks plan)) (length seen))))
 (list 3 5 6 (block-level)))

;; Things big enough for a giant to see are in the coarse cells it is shown.
(define (specks radius)
  (use-planet-radius! radius)
  (let ((w (make-world 7 home-look)) (count 0) (tallest 0.0))
    (visit-world w #(0.0 0.0 1.0) 0.7 4 100000 (lambda (n) #f)
                 (lambda (n) (set! count (+ count 1)) (set! tallest (max tallest (thing-full-height (node-thing n))))))
    (list count tallest)))
(let ((big (specks 6000.0)))
  (check-true "plenty of them" (> (car big) 20))
  (check-true "and tall" (< 150.0 (cadr big) 300.0)))
(use-planet-radius! 2000.0)

(check-done)
