(import (scheme base) (scheme inexact) (check) (kaiju sphere) (kaiju world))

;; The planet that cells and things were tuned on hasn't changed.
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
  (check-near "home terrain" 120253.76009839596 ground)
  (check-equal "home things" 1228 count)
  (check-near "their heights" 39113.892168966086 tall)
  (check-near "their widths" 8133.690000000035 wide)
  (check-equal "home colors" 520078 red))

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

;; The town ahead has a real skyline.
(let* ((town (visit (frame-up (frame-walk start 0.0 1.0 0.21)) 0.19 7))
       (buildings (let loop ((ns (cdr town)) (n 0))
                    (cond ((null? ns) n)
                          ((eq? 'building (thing-kind (node-thing (car ns)))) (loop (cdr ns) (+ n 1)))
                          (else (loop (cdr ns) n))))))
  (check-true "at least 20 buildings" (>= buildings 20)))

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
(let* ((town (visit (frame-up (frame-walk start 0.0 1.0 0.21)) 0.19 7))
       (tower (let loop ((ns (cdr town)))
                (if (and (eq? 'building (thing-kind (node-thing (car ns)))) (= 5 (node-level (car ns))))
                    (car ns)
                    (loop (cdr ns)))))
       (up (node-center tower)) (roof (roof-radius tower)) (ground (terrain-radius world up))
       (all (lambda (t) #t))
       (half (* 0.5 (thing-width (node-thing tower)) (cell-size 5)))
       (beside (lambda (meters) ; toward the middle of one edge
                 (let* ((c (node-corners tower)) (edge (add (vector-ref c 0) (vector-ref c 1)))
                        (fr (make-frame up (add edge (scale up (- (dot edge up)))))))
                   (frame-up (frame-walk fr 0.0 1.0 (/ meters (planet-radius)))))))
       (floor-at (lambda (up limit margin) (floor-radius world (list tower) up limit margin all))))
  (check-true "the tower is tall" (> (- roof ground) 50.0))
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
(define (survey radius meters)
  (use-planet-radius! radius)
  (let* ((w (make-world 7 home-look)) (start (world-start w)) (town (frame-walk start 0.0 1.0 (/ 420.0 radius)))
         (buildings 0) (tall 0.0) (wide 0.0) (steep 0.0) (cell (cell-size (max-level))))
    (visit-world w (frame-up town) (/ meters radius) (- (max-level) 2) 100000 (lambda (n) #f)
                 (lambda (n)
                   (let ((t (node-thing n)))
                     (when (eq? 'building (thing-kind t))
                       (set! buildings (+ buildings 1))
                       (set! tall (max tall (thing-full-height t)))
                       (set! wide (max wide (* (thing-width t) (cell-size (node-level n)))))))))
    ;; The steepest slope along a walk, in meters per meter.
    (let loop ((i 0) (fr start) (last (terrain-radius w (frame-up start))))
      (when (< i 400)
        (let* ((fr (frame-walk fr 0.6 0.8 (/ 20.0 radius))) (r (terrain-radius w (frame-up fr))))
          (set! steep (max steep (/ (abs (- r last)) 20.0)))
          (loop (+ i 1) fr r))))
    (check-true "dry start" (> (terrain-radius w (frame-up start)) (sea-radius)))
    (check-true "a town ahead" (town-near? w (frame-up town)))
    (check-true "of about the same size" (< 400 buildings 1600))
    (check-true "with towers" (< 70.0 tall 130.0))
    (check-true "no wider than home's" (< 35.0 wide 60.0))
    (check-true "hills about as steep as home's" (< 0.05 steep 0.6))
    (check-true "cells for the smallest things" (< 3.5 cell 7.0))
    (check-equal "coarsest" 4 (level-at 5000.0))))
(for-each (lambda (radius) (survey radius 380.0)) '(2000.0 4000.0 6000.0 10000.0))

;; Cells only look at the towns that reach them, and miss none.
(use-planet-radius! 10000.0)
(let* ((w (make-world 7 home-look)) (town (frame-up (frame-walk (world-start w) 0.0 1.0 0.042))) (inside 0) (missed 0))
  (visit-world w town 0.06 (- (max-level) 3) 100000 (lambda (n) #f)
               (lambda (n)
                 (when (eq? 'building (thing-kind (node-thing n)))
                   (set! inside (+ inside 1))
                   (unless (town-near? w (node-center n)) (set! missed (+ missed 1))))
                 (when (and (memq (thing-kind (node-thing n)) '(tree cow)) (town-near? w (node-center n)))
                   (set! missed (+ missed 1)))))
  (check-true "buildings in town" (> inside 100))
  (check-equal "in agreement with the whole list" 0 missed))

;; Things big enough for a giant to see are in the coarse cells it is shown.
(define (specks radius)
  (use-planet-radius! radius)
  (let ((w (make-world 7 home-look)) (count 0) (tallest 0.0))
    (visit-world w #(0.0 0.0 1.0) 0.7 4 100000 (lambda (n) #f)
                 (lambda (n) (set! count (+ count 1)) (set! tallest (max tallest (thing-full-height (node-thing n))))))
    (list count tallest)))
(let ((big (specks 6000.0)))
  (check-true "plenty of them" (> (car big) 15))
  (check-true "and tall" (< 150.0 (cadr big) 300.0)))
(use-planet-radius! 2000.0)

(check-done)
