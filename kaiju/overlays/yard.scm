;; The movement test yard: opening it, putting it back, and drawing it. Included by main.scm.
;; (kaiju yard) has the layout and what the readouts measure.

(define yard-frame #f)   ; where the kaiju starts, and which way
(define yard-nodes '())  ; ((piece . node) ...)
(define yard-cars '())   ; ((piece . thing) ...)
(define yard-clock 0.0)
(define yard-meter #f)
(define yard-hits no-hits)
(define yard-grid '())   ; copies of the lines on the ground

(define yard-look (vector-map (lambda (c) #(118 132 122)) home-look))
(define (yard-walk x y) ; meters right and ahead of the start
  (let ((far (sqrt (+ (* x x) (* y y)))))
    (if (= far 0.0) yard-frame (frame-walk yard-frame (/ x far) (/ y far) (/ far (planet-radius))))))
(define (yard-at x y) (frame-up (yard-walk x y)))
(define (yard-pace p) (* (piece-pace p) (sprint-speed yard))) ; meters a second

;; Opens it at the kaiju's size. Its planet takes the place of the one underneath until `set-foot-on!`.
(define (open-yard!)
  (unless (or flight yard) (vector-set! (vector-ref planets here) 5 frame))
  (use-planet-radius! (* yard-planet height))
  (set! world (make-world 1 yard-look 'yard))
  (set! yard-frame (make-frame (normalize #(0.8 0.3 0.52)) #(0.0 1.0 0.0)))
  (set! egg (frame-up yard-frame))
  (set! yard height)
  (set! hatched-at -100.0) ; no banner
  (set! yard-grid (yard-lines))
  (reset-yard!))

;; Everything back where it started, the kaiju's size and strength included.
(define (reset-yard!)
  (set! height yard)
  (set! body-h height)
  (set! camera-h height)
  (set! last-stage (stage-of height))
  (set! meal 0.0)
  (set! health 100.0)
  (set! fire full-gauge)
  (set! alert 0.0)
  (set! units '())
  (set! shells '())
  (set! rival #f)
  (set! puffs '())
  (set! shards '())
  (set! decals '())
  (set! flames '())
  (set! hitstop 0.0)
  (set! shake 0.0)
  (set! down-until #f)
  (set! player-slow-until -100.0)
  (come-to-rest!)
  (set! frame yard-frame)
  (set! facing 0.0)
  (set! look 0.0)
  (set! cam-look start-look)
  (set! feet (ground-here))
  (set! footing feet)
  (set! yard-clock 0.0)
  (set! yard-meter (new-meter (frame-up frame) feet))
  (set! yard-hits no-hits)
  (set! yard-nodes
        (map (lambda (p) (cons p (stand-piece p (piece-x p) (make-thing-of (piece-kind p) (* yard (piece-tall p)) (piece-color p)))))
             (filter-list (lambda (p) (not (eq? (piece-kind p) 'gap))) pieces)))
  (set! yard-cars (map (lambda (p) (cons p (make-thing-of 'truck (* yard (piece-tall p)) (piece-color p)))) movers))
  (center-free-view!)
  (see-afresh!))

(define (piece-color p)
  (case (piece-kind p)
    ((ramp) #(206 150 84)) ((crate) #(196 164 96)) ((dummy) #(214 96 84)) ((truck) #(92 148 206))
    (else (if (string=? (piece-word p) "WALL") #(168 172 184) #(150 186 170)))))
(define (stand-piece p x thing)
  (stand-thing world yard-at (* yard x) (* yard (piece-y p)) (* yard (piece-wide p)) (* yard (piece-deep p)) thing))
(define (car-place p) (mover-at (/ (yard-pace p) yard) yard-clock)) ; and which way it faces
;; The vehicles as they stand now. Their things last, so what was eaten stays eaten.
(define (yard-traffic)
  (map (lambda (car-entry) (call-with-values (lambda () (car-place (car car-entry))) (lambda (x way) (stand-piece (car car-entry) x (cdr car-entry)))))
       yard-cars))
(define (yard-things) (remove-eaten (append (map cdr yard-nodes) (yard-traffic))))

;; After each frame of play.
(define (step-yard! dt)
  (set! yard-clock (+ yard-clock dt))
  (set! yard-meter (meter-step yard-meter dt (frame-up frame) feet airborne? (wall-reach))))
;; How high the feet are up something too tall to eat that the kaiju is right next to, or #f. At a sprint
;; it can stop most of a stride short.
(define (wall-reach)
  (define up (frame-up frame))
  (let loop ((ns things) (best #f))
    (if (null? ns) best
        (let ((n (car ns)))
          (loop (cdr ns)
                (if (and (not (food? (node-thing n))) (> (roof-at n up) feet)
                         (< (distance-to n) (+ (* 1.5 (collision-radius n)) (* 0.5 height)))
                         (> (call-with-values (lambda () (barrier n up (* 0.5 height))) (lambda (depth out) depth)) 0.0))
                    (max (or best 0.0) (- feet (node-radius n)))
                    best))))))
(define (strike-dummy! node power)
  (when (eq? (thing-kind (node-thing node)) 'dummy)
    (set! yard-hits (add-hit yard-hits (* unit-blow power) now))))

(define (bodies-text x) (string-append " (" (value-text (/ (round (* 10.0 (/ x height))) 10.0)) "x)"))
(define (yard-readouts)
  (let ((m yard-meter))
    (list (string-append "SPEED " (meters-text (meter-speed m)) "/s" (bodies-text (meter-speed m)))
          (string-append "JUMP " (meters-text (meter-top m)) " UP" (bodies-text (meter-top m)))
          (string-append "     " (meters-text (meter-reach m)) " LONG" (bodies-text (meter-reach m)))
          (string-append "AIR " (value-text (/ (round (* 100.0 (meter-air m))) 100.0)) " S")
          (string-append "WALL " (meters-text (meter-wall m)) " UP" (bodies-text (meter-wall m)))
          (string-append "HIT " (value-text (hits-last yard-hits)) "  TOTAL " (value-text (hits-total yard-hits)) " IN " (whole (hits-count yard-hits))))))

;; -- Drawing ---------------------------------------------------------------------------------------
;; Lines on the ground every 10 body heights, brighter ones through the start.
(define (yard-lines)
  (define (line x0 y0 x1 y1)
    (let* ((up (yard-at (* 0.5 yard (+ x0 x1)) (* 0.5 yard (+ y0 y1)))) (spot (lambda (x y) (scale (yard-at (* yard x) (* yard y)) (planet-radius))))
           (half (scale (minus (spot x1 y1) (spot x0 y0)) 0.5)) (light (if (or (= 0 x0 x1) (= 0 y0 y1)) 210 150)))
      (append (transform (scale (normalize (cross half up)) (* 0.03 yard)) (scale up (* 0.012 yard)) half (scale up (planet-radius)))
              (list light (+ light 10) light 255))))
  (define (steps from to) (if (>= from to) '() (cons from (steps (+ from 10) to))))
  (append (apply append (map (lambda (x) (map (lambda (y) (line x y x (+ y 10))) (steps -40 120))) (steps -40 50)))
          (apply append (map (lambda (y) (map (lambda (x) (line x y (+ x 10) y)) (steps -40 40))) (steps -40 130)))))

(define ramp-mesh ; rises along z
  (make-things-mesh
   (lambda (s)
     (let ((inside #(0.0 0.3 0.4)))
       (face! s inside white 0.0 0.0 #(-1.0 0.0 -1.0) #(1.0 0.0 -1.0) #(1.0 1.0 1.0) #(-1.0 1.0 1.0))
       (face! s inside white 0.0 0.0 #(-1.0 0.0 1.0) #(1.0 0.0 1.0) #(1.0 1.0 1.0) #(-1.0 1.0 1.0))
       (for-each (lambda (x) (face! s inside white 0.0 0.0 (vector x 0.0 -1.0) (vector x 0.0 1.0) (vector x 1.0 1.0))) '(-1.0 1.0))))))

;; A piece on its node, `way` 1 or -1 for which way a vehicle faces.
(define (draw-piece! p node way)
  (let* ((up (node-center node)) (o (scale up (node-radius node))) (corner (lambda (i) (vector-ref (node-corners node) i)))
         (ex (scale (minus (corner 1) (corner 0)) 0.5)) (ez (scale (minus (corner 3) (corner 0)) 0.5))
         (tall (thing-height (node-thing node))) (color (thing-color (node-thing node)))
         (box! (lambda (y0 y1 grown color) (draw! cube-mesh (scale ex grown) (scale up (- y1 y0)) (scale ez grown) (add o (scale up y0)) color 1.0 255))))
    (case (piece-kind p)
      ((ramp) (draw! ramp-mesh ex (scale up tall) ez o color 1.0 255))
      ((truck) (draw! car-mesh (scale ez (/ way 0.92)) (scale up tall) (scale ex (/ way 1.78)) o color 1.0 255))
      ((dummy)
       (let ((color (if (< (- now (hits-at yard-hits)) 0.1) white color)))
         (beam! o (add o (scale up (* 0.8 tall))) (* 1.4 (length-of ex)) color 1.0 255)
         (ball! (add o (scale up (* 0.86 tall))) (* 0.14 tall) color 1.15 255)))
      ((crate) (box! 0.0 tall 1.0 color))
      (else
       (box! 0.0 tall 1.0 color)
       ;; A band at each body height, to judge how far up a wall it got.
       (do ((i 1 (+ i 1))) ((>= (* i yard) (- tall (* 0.1 yard))))
         (box! (* yard (- i 0.02)) (* yard (+ i 0.02)) 1.01 #(92 98 112)))))))

(define (draw-yard!)
  (km/draw-meshes cube-mesh yard-grid)
  (for-each (lambda (entry)
              (let ((node (cdr entry)))
                (unless (thing-eaten? (node-thing node)) (draw-piece! (car entry) node 1.0))))
            yard-nodes)
  (for-each (lambda (entry node)
              (unless (thing-eaten? (cdr entry))
                (call-with-values (lambda () (car-place (car entry))) (lambda (x way) (draw-piece! (car entry) node way)))))
            yard-cars (yard-traffic)))

;; Sizes, over the things they belong to. They fade with distance, and where two overlap the nearer shows.
(define label-reach 45.0) ; body heights
(define (draw-yard-labels!)
  (define (label p point speed) ; #(distance point piece speed)
    (vector (/ (length-of (minus point (camera-eye cam))) camera-h) point p speed))
  (define (gap-label p) (label p (scale (yard-at (* yard (piece-x p)) (* yard (piece-y p))) (+ (planet-radius) (* 0.2 yard))) 0.0))
  (define (piece-label-at p node speed) (label p (piece-label-point p node) speed))
  (define (shown entry node speed) (if (thing-eaten? (node-thing node)) '() (list (piece-label-at (car entry) node speed))))
  (let loop ((ls (list-sort (lambda (a b) (< (vector-ref a 0) (vector-ref b 0)))
                            (append (map gap-label (filter-list (lambda (p) (eq? (piece-kind p) 'gap)) pieces))
                                    (apply append (map (lambda (entry) (shown entry (cdr entry) 0.0)) yard-nodes))
                                    (apply append (map (lambda (entry node) (shown entry node (yard-pace (car entry)))) yard-cars (yard-traffic))))))
             (boxes '()))
    (when (and (pair? ls) (< (vector-ref (car ls) 0) label-reach))
      (let ((box (draw-label! (car ls) boxes))) (loop (cdr ls) (if box (cons box boxes) boxes))))))
;; Returns the box it took up, or #f if it was out of sight or behind one of `boxes`.
(define (draw-label! l boxes)
  (let* ((far (vector-ref l 0)) (at (project cam (vector-ref l 1))) (size (clamp (/ 22.0 far) 1.0 2.0))
         (al (exact (round (* 255.0 (clamp (* 3.0 (- 1.0 (/ far label-reach))) 0.0 1.0)))))
         (lines (piece-label (vector-ref l 2) yard (vector-ref l 3)))
         (half (+ 3.0 (* 3.0 size (apply max (map string-length lines))))) (y (- (sy at) (* 20.0 size)))
         (box (vector (- (sx at) half) y (* 2.0 half) (* 20.0 size))))
    (and (seen? at) (not (covered? box boxes))
         (begin
           (km/rect (vector-ref box 0) (- y 2.0) (* 2.0 half) (* 20.0 size) 8 12 22 (quotient (* 2 al) 3))
           (ed-text-cx (car lines) (sx at) y size 255 236 190 al)
           (ed-text-cx (cadr lines) (sx at) (+ y (* 10.0 size)) size 206 216 230 al)
           box))))
(define (covered? a boxes)
  (define (apart? b i) (or (> (vector-ref a i) (+ (vector-ref b i) (vector-ref b (+ i 2)))) (> (vector-ref b i) (+ (vector-ref a i) (vector-ref a (+ i 2))))))
  (and (pair? boxes) (or (not (or (apart? (car boxes) 0) (apart? (car boxes) 1))) (covered? a (cdr boxes)))))
;; Over it, or on the side of a tall wall that faces the lane.
(define (piece-label-point p node)
  (if (> (piece-tall p) 3.0)
      (scale (normalize (add (vector-ref (node-corners node) 1) (vector-ref (node-corners node) 2))) (+ (node-radius node) (* 2.0 yard)))
      (scale (node-center node) (+ (node-radius node) (thing-height (node-thing node)) (* 0.1 yard)))))
