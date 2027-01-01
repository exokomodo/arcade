;; What is left of buildings that were hit, towers coming down, and the pieces that lie around. Included by main.scm.

;; Bare rooms behind broken walls: a slab at each floor, and shade in between.
(define rooms-texture
  (paint-texture 32
    (lambda (x y)
      (let ((rough (* 20.0 (hash 13 (quotient x 2) (quotient y 2)))))
        (cond ((< y (+ 3 (* 2.0 (hash 14 (quotient x 3))))) (gray (+ 176.0 rough))) ; the slab above
              ((>= y 29) (gray (+ 190.0 rough)))
              ((or (< x 3) (> x 28)) (gray (+ 132.0 rough)))
              (else (gray (+ 62.0 (* 1.2 y) rough))))))))

;; Two meshes that fill the same box as a building's: the walls and roof that still show, and what the holes lay bare.
(define (wreck-meshes w style)
  (define outside (new-shape))
  (define inside (new-shape))
  (define nx (wreck-columns w))
  (define ny (wreck-rows w))
  (define nz (wreck-floors w))
  (define tall (wreck-floor-at w nz))
  (define roof (wreck-roof-floor w))
  (define eaves (and roof (/ (wreck-floor-at w roof) tall)))
  (define (x-of i) (- (/ (* 2.0 i) nx) 1.0))
  (define (z-of j) (- 1.0 (/ (* 2.0 j) ny)))
  (define (y-of k) (/ (wreck-floor-at w k) tall))
  (define (slope x z) (+ eaves (* (- 1.0 eaves) (min 1.0 (/ (- 1.07 (max (abs x) (abs z))) 0.535)))))
  ;; A side of a part, from one corner to another, and the strips along its foot and its roof.
  (define (side! outer? middle ax az bx bz k0 k1 bays)
    (define (strip! y0 y1 out color)
      (let ((w (+ (* 0.5 (abs (- bx ax))) (/ out (* 1.5 nx)))) (d (+ (* 0.5 (abs (- bz az))) (/ out (* 1.5 ny)))))
        (plain-box! outside (* 0.5 (+ ax bx)) (* 0.5 (+ az bz)) w d y0 y1 1.0 color 0.0 0.0)))
    (let ((y0 (y-of k0)) (y1 (y-of k1)))
      (face! (if outer? outside inside) middle white (inexact bays) (inexact (- k1 k0)) (vector ax y0 az) (vector bx y0 bz) (vector bx y1 bz) (vector ax y1 az))
      (when (and outer? (= k0 0)) (strip! foot (/ 0.3 tall) 0.05 (trim-color style)))
      (when (and outer? (= k1 nz)) (strip! (- 1.0 (/ 0.5 tall)) (+ 1.0 (/ 0.35 tall)) 0.2 (trim-color style)))))
  (define (part! i0 j0 k0 i1 j1 k1)
    (let* ((x0 (x-of i0)) (x1 (x-of i1)) (z0 (z-of j0)) (z1 (z-of j1)) (y0 (y-of k0)) (y1 (y-of k1)) (middle (vector (* 0.5 (+ x0 x1)) (* 0.5 (+ y0 y1)) (* 0.5 (+ z0 z1))))
           (flat! (lambda (shape y color) (face! shape middle color 0.0 0.0 (vector x0 y z0) (vector x1 y z0) (vector x1 y z1) (vector x0 y z1)))))
      (side! (= i0 0) middle x0 z0 x0 z1 k0 k1 (- j1 j0))
      (side! (= i1 nx) middle x1 z0 x1 z1 k0 k1 (- j1 j0))
      (side! (= j0 0) middle x0 z0 x1 z0 k0 k1 (- i1 i0))
      (side! (= j1 ny) middle x0 z1 x1 z1 k0 k1 (- i1 i0))
      (if (= k1 nz) (flat! outside 0.999 '#(150 150 150)) (flat! inside y1 white))
      (when (> k0 0) (flat! inside y0 '#(150 150 150)))))
  (define (tiles! i j) ; one cell of a house's roof
    (let* ((reach (lambda (v) (if (= 1.0 (abs v)) (* 1.07 v) v))) (x0 (reach (x-of i))) (x1 (reach (x-of (+ i 1)))) (z0 (reach (z-of j))) (z1 (reach (z-of (+ j 1))))
           (top (lambda (x z) (vector x (slope x z) z))) (low (lambda (x z) (vector x eaves z))) (middle (vector (* 0.5 (+ x0 x1)) (- eaves 0.01) (* 0.5 (+ z0 z1))))
           ;; At the eaves the roof has no height, so a side there is a triangle or nothing.
           (wall! (lambda (ax az bx bz)
                    (let ((a (slope ax az)) (b (slope bx bz)))
                      (cond ((> b (+ eaves 1e-6)) (face! inside middle white 0.0 0.0 (low ax az) (low bx bz) (top bx bz) (top ax az)))
                            ((> a (+ eaves 1e-6)) (face! inside middle white 0.0 0.0 (low bx bz) (low ax az) (top ax az))))))))
      (face! outside middle tiles-color 0.0 0.0 (top x0 z0) (top x1 z0) (top x1 z1) (top x0 z1))
      (face! inside (vector (* 0.5 (+ x0 x1)) 1.0 (* 0.5 (+ z0 z1))) '#(150 150 150) 0.0 0.0 (low x0 z0) (low x1 z0) (low x1 z1) (low x0 z1))
      (wall! x0 z0 x1 z0) (wall! x1 z0 x1 z1) (wall! x1 z1 x0 z1) (wall! x0 z1 x0 z0)))
  (for-each (lambda (p)
              (if (eqv? roof (vector-ref p 2))
                  (do ((i (vector-ref p 0) (+ i 1))) ((= i (vector-ref p 3)))
                    (do ((j (vector-ref p 1) (+ j 1))) ((= j (vector-ref p 4))) (tiles! i j)))
                  (apply part! (vector->list p))))
            (wreck-parts w))
  (list (and (> (vector-ref outside 5) 0) (shape->mesh outside (cdr (assq style window-textures))))
        (and (> (vector-ref inside 5) 0) (shape->mesh inside rooms-texture))))

;; Meshes are made when a wreck is first drawn, and again when it changes: #(wreck version meshes lot).
(define wreck-views '())
(define (free-wreck-view! v) (for-each (lambda (mesh) (when mesh (km/free-mesh! mesh))) (vector-ref v 2)))
(define (meshes-of w lot)
  (let* ((old (let loop ((vs wreck-views)) (and (pair? vs) (if (eq? w (vector-ref (car vs) 0)) (car vs) (loop (cdr vs))))))
         (v (or old (vector w -1 '() lot))))
    (unless old (set! wreck-views (cons v wreck-views)))
    (unless (= (wreck-version w) (vector-ref v 1))
      (free-wreck-view! v)
      (vector-set! v 1 (wreck-version w))
      (vector-set! v 2 (wreck-meshes w (style-of lot))))
    (vector-ref v 2)))
(define (style-of lot) (if (assq (lot-style lot) window-textures) (lot-style lot) 'plaster))
;; Lets go of those that were rebuilt or eaten, fell, or are on another planet.
(define (trim-wreck-views!)
  (set! wreck-views
    (filter-list (lambda (v)
                   (or (and (eq? (vector-ref v 0) (lot-wreck (vector-ref v 3))) (let ((node (lot-view (vector-ref v 3)))) (and node (eq? world (node-world node)) (not (thing-eaten? (node-thing node))))))
                       (let loop ((fs falls)) (and (pair? fs) (or (eq? (vector-ref v 0) (fall-wreck (vector-ref (car fs) 0))) (loop (cdr fs)))))
                       (begin (free-wreck-view! v) #f)))
                 wreck-views)))

(define bare '#(226 220 212)) ; walls without their paint
(define (copy-wreck! piles node)
  (let ((meshes (meshes-of (node-wreck node) (plot-lot node))) (t (node-thing node)))
    (call-with-values (lambda () (node-axes node))
      (lambda (east north)
        (for-each (lambda (mesh color)
                    (when mesh
                      (put-copy! piles mesh (standing-copy node (scale (node-center node) (node-radius node)) east (node-center node) (scale north -1.0) (thing-full-height t) color (light-of node)))))
                  meshes (list (thing-color t) bare))))))

;; It turns about the edge it falls over, and slides down past what is left below.
(define (draw-fall! entry)
  (let* ((f (vector-ref entry 0)) (node (vector-ref entry 1)) (town (town-of node)) (up (node-center node)) (angle (fall-angle f now)) (r (node-radius node))
         (way (plan-way town (fall-east f) (fall-north f))) (edge (scale (town-direction town (fall-x f) (fall-y f)) (+ r (fall-z f)))) (axis (normalize (cross up way)))
         (turn (lambda (v) (let ((c (cos angle)) (s (sin angle))) (add (add (scale v c) (scale (cross axis v) s)) (scale axis (* (- 1.0 c) (dot axis v)))))))
         (p (add (add edge (turn (minus (scale up r) edge))) (scale up (* -1.0 (fall-z f) (expt (sin angle) 4.0))))))
    (when (on-screen? edge (* 1.5 (+ (fall-tall f) (fall-deep f))))
      (call-with-values (lambda () (node-axes node))
        (lambda (east north)
          (for-each (lambda (mesh color)
                      (when mesh (draw! mesh (turn east) (turn (scale up (thing-full-height (node-thing node)))) (turn (scale north -1.0)) p color (light-of node) 255)))
                    (meshes-of (fall-wreck f) (plot-lot node)) (list (thing-color (node-thing node)) bare)))))))

;; A broken lump of wall, with cracks and a torn edge.
(define lump-texture
  (paint-texture 32
    (lambda (x y)
      (let ((rough (* 34.0 (hash 17 (quotient x 2) (quotient y 2)))) (edge (min x y (- 31 x) (- 31 y))))
        (cond ((< edge (* 4.0 (hash 18 (quotient (+ x y) 3)))) (gray (+ 214.0 rough)))
              ((= x (exact (floor (+ 10.0 (* 0.4 y) (* 4.0 (hash 19 (quotient y 4))))))) (gray 96.0))
              ((= y (exact (floor (+ 19.0 (* -0.3 x) (* 4.0 (hash 20 (quotient x 4))))))) (gray 110.0))
              (else (gray (+ 168.0 rough))))))))
(define lump-of-wall-mesh
  (make-things-mesh
   (lambda (s)
     (define (corner x y z) (let ((k (lambda (n) (- 1.0 (* 0.3 (hash 61 n (exact (round (+ x (* 3.0 y) (* 9.0 z))))))))))
                              (vector (* x (k 1)) (if (> y 0.0) (k 2) 0.0) (* z (k 3)))))
     (define (side! color . corners) (apply face! s #(0.0 0.5 0.0) color 1.0 1.0 (map (lambda (c) (apply corner c)) corners)))
     (side! white '(-1.0 0.0 -1.0) '(1.0 0.0 -1.0) '(1.0 1.0 -1.0) '(-1.0 1.0 -1.0))
     (side! '#(176 172 168) '(-1.0 0.0 1.0) '(1.0 0.0 1.0) '(1.0 1.0 1.0) '(-1.0 1.0 1.0))
     (side! '#(190 186 182) '(-1.0 0.0 -1.0) '(-1.0 0.0 1.0) '(-1.0 1.0 1.0) '(-1.0 1.0 -1.0))
     (side! '#(204 200 196) '(1.0 0.0 -1.0) '(1.0 0.0 1.0) '(1.0 1.0 1.0) '(1.0 1.0 -1.0))
     (side! '#(214 210 206) '(-1.0 1.0 -1.0) '(1.0 1.0 -1.0) '(1.0 1.0 1.0) '(-1.0 1.0 1.0))
     (side! '#(150 146 142) '(-1.0 0.0 -1.0) '(1.0 0.0 -1.0) '(1.0 0.0 1.0) '(-1.0 0.0 1.0)))
   lump-texture))
;; It tumbles as it flies.
(define (draw-rubble! p)
  (if (rubble-held? p)
      (let-values (((foot right up along) (held-axes (my-pose) p)))
        (case (rubble-form p)
          ((fists) (for-each (lambda (hand) ; half a car on each
                               (let* ((at (pose-space (my-pose))) (long (* 0.5 (rubble-long p))) (o (at (vector-ref hand 0) (vector-ref hand 1) (vector-ref hand 2))) (y (normalize (minus (at (vector-ref hand 0) (vector-ref hand 1) (+ 0.2 (vector-ref hand 2))) o))) (z (normalize (minus (at (vector-ref hand 0) (+ 0.2 (vector-ref hand 1)) (vector-ref hand 2)) o))))
                                 (draw-loose! p 'half (cross z y) y z (add o (scale y (* -0.5 (rubble-tall p)))) (rubble-tall p) long)))
                             (let ((hands (hands-on))) (list (car hands) (cdr hands)))))
          ((board) (draw-loose! p (rubble-kind p) right up along foot (* board-thin (rubble-tall p)) (rubble-long p)))
          (else (draw-loose! p (rubble-kind p) right up along foot (rubble-tall p) (rubble-long p)))))
      (let* ((tall (if (rubble-node p) (thing-height (node-thing (rubble-node p))) (rubble-tall p))) (fr (rubble-frame p)) (up (rubble-up p)) (spin (if (rubble-flying? p) (* 4.0 (- now (rubble-born p))) 0.0))
             (c (cos spin)) (s (sin spin)) (a (frame-ahead fr)) (y (add (scale up c) (scale a s))) (z (add (scale a c) (scale up (- s))))
             (middle (add (rubble-point p) (scale up (* 0.5 tall)))))
        (when (on-screen? middle (rubble-long p))
          (draw-loose! p (rubble-kind p) (frame-right fr) y z (add middle (scale y (* -0.5 tall))) tall (rubble-long p))))))
;; `foot` is the middle of its underside, and the rest are unit vectors along its width, its height, and its length.
(define (draw-loose! p kind right up along foot tall long)
  (define color (rubble-color p))
  (define cargo (rubble-cargo p))
  (define across (scale right (* 0.5 (rubble-wide p))))
  (define middle (add foot (scale up (* 0.5 tall))))
  (define end (add middle (scale along (* -0.5 long)))) ; what it stood on
  (define (lying! mesh color) (draw! mesh across (scale up tall) (scale along (* 0.5 long)) foot color 1.0 255))
  (define (standing! mesh color) (draw! mesh across (scale along long) (scale up (* 0.5 tall)) end color 1.0 255))
  (define (round! mesh at radius long color light) (draw! mesh (scale right radius) (scale along long) (scale up radius) at color light 255))
  (cond
    ((unit? cargo)
     (set! unit-posed (if (memq kind '(mech hunter soldier)) (vector cargo end along up) (vector cargo (if (unit-ground? cargo) foot middle) up along)))
     (case kind
       ((destroyer) (draw-destroyer! cargo))
       ((mech) (draw-mech! cargo))
       ((hunter) (draw-walker! cargo '#(92 98 116) '#(38 42 54) '#(226 62 58)))
       ((soldier) (draw-soldier! cargo))
       ((police armed armored) (draw-patrol! cargo))
       ((jet) (draw-jet! cargo))
       ((tank) (draw-tank! cargo))
       (else (draw-helicopter! cargo)))
     (set! unit-posed #f))
    ((and (node? cargo) (plot-lot cargo) (memq (lot-kind (plot-lot cargo)) '(building tank chimney crate crane pier ship wall spire mast)))
     (let* ((lot (plot-lot cargo)) (b (lot-box lot)))
       (cond ((and (node-wreck cargo) (> (wreck-broken (node-wreck cargo)) 0)) (lying! lump-of-wall-mesh color))
             ((stood? p) (standing! (lot-mesh lot long #f) color))
             ((and (> (- (box-x1 b) (box-x0 b)) (- (box-y1 b) (box-y0 b))) (not (memq (lot-kind lot) '(ship crate)))) ; its mesh is wider than it is deep
              (draw! (lot-mesh lot tall #f) (scale along (* 0.5 long)) (scale up tall) across foot color 1.0 255))
             (else (lying! (lot-mesh lot tall #f) color)))))
    (else
     (case kind
       ((person) (let ((mesh (cdr (assq (if (rubble-resting? p) 'stand 'run) (vector-ref person-meshes (if (person? cargo) (person-outfit cargo) 0)))))) (draw! mesh (scale (cross along up) long) (scale along long) (scale up long) end white 1.0 255)))
       ((car) (lying! street-car-mesh color)) ((half) (lying! half-car-mesh color)) ((van) (lying! van-mesh color)) ((bus) (lying! bus-mesh color)) ((tram train) (lying! tram-mesh color))
       ((ship) (lying! ship-mesh color)) ((rock) (lying! rock-mesh color)) ((moon) (ball! middle (* 0.5 long) color 1.0 255))
       ((door slab) (lying! cube-mesh color)) ((tower) (standing! (tower-mesh) color))
       ((lamp) (standing! (vector-ref lamp-meshes (if (and (node? cargo) (plot-lot cargo)) (lot-style (plot-lot cargo)) 0)) color))
       ((tree) (let ((w (/ (rubble-wide p) 1.6)))
                 (round! trunk-mesh end (* 0.12 w) (* 0.6 long) '#(104 80 58) 1.0)
                 (round! leaves-mesh (add end (scale along (* 0.55 long))) w (* 0.34 long) color 0.92)
                 (round! leaves-mesh (add end (scale along (* 0.84 long))) (* 0.7 w) (* 0.22 long) color 1.1)))
       ((cow) (lying! cow-mesh color)) ((beast) (if (stood? p) (standing! beast-mesh color) (lying! beast-mesh color)))
       ((bin tank vent shed) (if (stood? p) (standing! (detail-mesh kind) color) (lying! (detail-mesh kind) color)))
       ((antenna) (standing! mast-mesh color)) ((spire) (standing! spire-mesh color)) ((crystal) (standing! crystal-mesh color)) ((ruin) (lying! ruin-mesh color)) ((hair) (standing! hair-mesh color)) ((dome) (lying! dome-mesh color))
       (else (lying! lump-of-wall-mesh color))))))
(define (tower-mesh) ; the dev menu's
  (unless made-tower (set! made-tower (building-mesh 'glass 12 12 60)))
  made-tower)
(define made-tower #f)
(define half-car-mesh ; the front, with the seats torn open behind it
  (make-things-mesh (lambda (s) (box! s 0.0 0.1 1.0 0.9 0.14 0.6 0.96 white 0.0 0.0) (box! s 0.0 -0.5 0.86 0.42 0.6 1.0 0.8 dark-glass 0.0 0.0)
                                (box! s 0.0 -0.95 0.92 0.05 0.16 0.62 0.9 '#(60 58 60) 0.0 0.0) (wheels! s 0.94 '(0.3)) (lamps! s 0.36))))

;; Where a throw would go, and a ring where it would land.
(define (draw-aim!)
  (let ((p (held-piece)))
    (when (and p (not (eq? 'board (rubble-form p))) (not down-until))
      (let* ((path (throw-path p)) (fat (lambda (q least) (max least (/ 3.0 (max 1e-9 (px (project cam q)))))))) ; thick enough to see from any distance
        (let loop ((ps path) (i 0))
          (if (pair? (cdr ps))
              (begin
                (when (odd? i) (let ((q (add (car ps) (scale (frame-up frame) (* 0.5 (rubble-tall p)))))) (ball! q (fat q (* 0.035 height)) '#(255 214 90) 1.3 230)))
                (loop (cdr ps) (+ i 1)))
              (let* ((up (normalize (car ps))) (q (add (car ps) (scale up (* 0.06 height)))) (size (max (* 0.35 height) (* 0.5 (rubble-long p)))))
                (let-values (((x z) (across up))) (hoop! q (scale x size) (scale z size) (fat q (* 0.06 height)) '#(255 214 90) 1.3 240)))))))))
;; An enemy is about to throw: a red ring around what it holds, and red ground under the kaiju.
(define (draw-foe-throw!)
  (when foe-throw
    (let* ((p (vector-ref foe-throw 0)) (ready (clamp (/ (- now (vector-ref foe-throw 2)) foe-windup) 0.0 1.0)) (middle (add (rubble-point p) (scale (rubble-up p) (* 0.5 (rubble-tall p))))) (size (* (- 1.6 (* 0.8 ready)) (rubble-long p))))
      (let-values (((x z) (across (normalize (minus (camera-eye cam) middle))))) (hoop! middle (scale x size) (scale z size) (* 0.08 size) '#(255 90 70) 1.2 230))
      (draw-zone! frame (zone-circle 0.0 (* 0.6 height)) '(0.0 . 0.0) (* 0.03 height) (exact (round (+ 50 (* 110 ready)))) #(255 130 90)))))
