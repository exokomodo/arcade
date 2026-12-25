(import (scheme base) (scheme inexact) (check) (kaiju sphere) (kaiju world))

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
                   (or (> (dot (node-center (car ns)) (frame-up start)) (cos (/ (cell-size 8) planet-radius)))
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
                   (frame-up (frame-walk fr 0.0 1.0 (/ meters planet-radius))))))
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
             (node-color (car (car near)))
             (let ((world2 (make-world 7 home-look)) (first #f))
               (visit-world world2 (frame-up start) 0.03 8 100000 (lambda (n) (set! first n)) (lambda (n) #f))
               (node-color first)))

;; Ground cells get coarser as the kaiju grows, and stop at the coarsest level.
(define (level-at h) (call-with-values (lambda () (ground-level h)) (lambda (level room) level)))
(check-true "coarser when bigger" (> (level-at 8.0) (level-at 80.0) (level-at 250.0)))
(check-equal "coarsest" 4 (level-at 2500.0))

;; Every seed finds dry land to start on.
(do ((seed 1 (+ seed 1))) ((> seed 12))
  (let ((w (make-world seed home-look)))
    (check-true "dry start" (> (terrain-radius w (frame-up (world-start w))) (- planet-radius 20.0)))))

(check-done)
