;; The shapes everything is built from, and how to place them. Included by main.scm.

;; -- Making meshes -------------------------------------------------------------------------------
;; A shape under construction is #(positions normals colors uvs indices vertex-count), newest first.
(define (new-shape) (vector '() '() '() '() '() 0))
(define (push3! shape k v)
  (vector-set! shape k (cons (vector-ref v 2) (cons (vector-ref v 1) (cons (vector-ref v 0) (vector-ref shape k))))))
(define (vertex! shape p n color u v)
  (push3! shape 0 p) (push3! shape 1 n) (push3! shape 2 color)
  (vector-set! shape 3 (cons v (cons u (vector-ref shape 3))))
  (vector-set! shape 5 (+ 1 (vector-ref shape 5)))
  (- (vector-ref shape 5) 1))
(define (triangle! shape a b c) (vector-set! shape 4 (cons c (cons b (cons a (vector-ref shape 4))))))
;; A flat face with corners in order, its normal pointing away from `inside`. The texture repeats `us`
;; times from the first corner to the second and `vs` times from the second to the third.
(define (face! shape inside color us vs . points)
  (let* ((a (car points)) (b (cadr points)) (c (list-ref points 2))
         (n (normalize (cross (add b (scale a -1.0)) (add c (scale a -1.0)))))
         (n (if (< (dot n (add a (scale inside -1.0))) 0.0) (scale n -1.0) n))
         (first (let loop ((ps points) (uvs (list (cons 0.0 vs) (cons us vs) (cons us 0.0) (cons 0.0 0.0))) (first #f))
                  (if (null? ps) first
                      (let ((k (vertex! shape (car ps) n color (caar uvs) (cdar uvs)))) (loop (cdr ps) (cdr uvs) (or first k)))))))
    (triangle! shape first (+ first 1) (+ first 2))
    (when (= 4 (length points)) (triangle! shape first (+ first 2) (+ first 3)))))
(define (shape->mesh shape . texture)
  (let ((all (lambda (k) (reverse (vector-ref shape k)))))
    (if (pair? texture)
        (km/create-mesh (all 0) (all 1) (all 2) (all 4) (all 3) (car texture))
        (km/create-mesh (all 0) (all 1) (all 2) (all 4)))))

(define white '#(255 255 255))
;; A box over x and z from -w to w and -d to d, narrowed by `taper` at the top. No floor.
(define (box! shape cx cz w d y0 y1 taper color us vs)
  (let* ((at (lambda (sx sz y k) (vector (+ cx (* sx w k)) y (+ cz (* sz d k)))))
         (inside (vector cx (* 0.5 (+ y0 y1)) cz))
         (side (lambda (ax az bx bz)
                 (face! shape inside color us vs (at ax az y0 1.0) (at bx bz y0 1.0) (at bx bz y1 taper) (at ax az y1 taper)))))
    (side -1.0 -1.0 1.0 -1.0) (side 1.0 -1.0 1.0 1.0) (side 1.0 1.0 -1.0 1.0) (side -1.0 1.0 -1.0 -1.0)
    (face! shape inside color 0.0 0.0 (at -1.0 -1.0 y1 taper) (at 1.0 -1.0 y1 taper) (at 1.0 1.0 y1 taper) (at -1.0 1.0 y1 taper))))
;; Rings of `sides` corners, bottom to top, each (radius height), closed with a flat top. `bump` moves
;; each corner in or out.
(define (stack! shape sides rings color bump)
  (define (corner ring k)
    (let ((a (/ (* 2.0 pi k) sides)) (r (* (car ring) (bump (modulo k sides) (cadr ring)))))
      (vector (* r (cos a)) (cadr ring) (* r (sin a)))))
  (let loop ((rs rings))
    (let ((low (car rs)) (high (and (pair? (cdr rs)) (cadr rs))))
      (do ((k 0 (+ k 1))) ((= k sides))
        (if high
            (face! shape (vector 0.0 (cadr low) 0.0) color 0.0 0.0 (corner low k) (corner low (+ k 1)) (corner high (+ k 1)) (corner high k))
            (face! shape (vector 0.0 (- (cadr low) 1.0) 0.0) color 0.0 0.0 (corner low k) (corner low (+ k 1)) (vector 0.0 (cadr low) 0.0))))
      (when high (loop (cdr rs))))))
(define (even k y) 1.0)
;; A round ball of radius 1 with smooth normals.
(define (ball-shape rings sectors)
  (let ((shape (new-shape)))
    (do ((r 0 (+ r 1))) ((> r rings) shape)
      (do ((s 0 (+ s 1))) ((> s sectors))
        (let* ((lat (/ (* pi r) rings)) (lon (/ (* 2.0 pi s) sectors))
               (p (vector (* (sin lat) (cos lon)) (cos lat) (* (sin lat) (sin lon)))))
          (vertex! shape p p white 0.0 0.0)
          (when (and (< r rings) (< s sectors))
            (let* ((a (+ s (* r (+ sectors 1)))) (b (+ a sectors 1)))
              (unless (= r 0) (triangle! shape a (+ b 1) (+ a 1)))
              (unless (= r (- rings 1)) (triangle! shape a b (+ b 1))))))))))

(define nowhere #(0.0 0.0 0.0))
(define (minus a b) (add a (scale b -1.0)))
(define (length-of v) (sqrt (dot v v)))
;; Two unit vectors that make a right angle with `v`, which is a unit vector, and each other.
(define (across v)
  (let ((a (normalize (cross v (if (< (abs (vector-ref v 1)) 0.9) #(0.0 1.0 0.0) #(1.0 0.0 0.0)))))) (values a (cross a v))))
;; -- Textures ------------------------------------------------------------------------------------
;; Grays that multiply the colors underneath.
(define (paint-texture size value)
  (let ((tex (km/create-texture size size "linear")))
    (do ((y 0 (+ y 1))) ((= y size) tex)
      (do ((x 0 (+ x 1))) ((= x size))
        (let ((c (value x y))) (km/texture-set-pixel! tex x y (vector-ref c 0) (vector-ref c 1) (vector-ref c 2)))))))
(define (gray x) (let ((v (exact (round x)))) (vector v v v)))
;; Blotches of three sizes, wrapping around at the edges.
(define ground-texture
  (let* ((size 64)
         (blotch (lambda (x y cell)
                   (let* ((n (quotient size cell)) (i (quotient x cell)) (j (quotient y cell))
                          (u (/ (inexact (modulo x cell)) cell)) (v (/ (inexact (modulo y cell)) cell))
                          (at (lambda (i j) (hash 5 cell (modulo i n) (modulo j n)))))
                     (+ (* (- 1.0 v) (+ (* (- 1.0 u) (at i j)) (* u (at (+ i 1) j))))
                        (* v (+ (* (- 1.0 u) (at i (+ j 1))) (* u (at (+ i 1) (+ j 1))))))))))
    (paint-texture size (lambda (x y) (gray (+ 188.0 (* 28.0 (blotch x y 16)) (* 24.0 (blotch x y 4)) (* 15.0 (blotch x y 1))))))))
;; One window and the wall around it, three meters across and a floor high, for each style of building.
(define (window-texture style)
  (define size 32)
  (define (within? x y x0 y0 x1 y1) (and (<= x0 x x1) (<= y0 y y1)))
  (define (pane x y) (if (< (+ x y) 26) '#(112 134 156) '#(74 92 114)))
  (paint-texture size
    (lambda (x y)
      (case style
        ((glass) (cond ((>= y 28) '#(226 228 232)) ((memv (modulo x 16) '(0 15)) '#(232 234 236)) (else (let ((k (- 28 y))) (vector (+ 104 (* 2 k)) (+ 120 (* 2 k)) (+ 138 (* 2 k)))))))
        ((shed) (cond ((>= y 30) (gray 196)) (else (gray (if (< (modulo x 8) 3) 208 238)))))
        (else
         (cond ((within? x y 10 6 21 21) (if (or (memv x '(10 21)) (memv y '(6 21)) (= x 15) (and (eq? style 'house) (= y 13))) '#(232 232 228) (pane x y)))
               ((within? x y 8 22 23 23) '#(250 248 244)) ; sill
               ((and (eq? style 'brick) (within? x y 9 3 22 5)) '#(214 206 200)) ; lintel
               ((and (eq? style 'plaster) (>= y 30)) (gray 212)) ; between floors
               ((eq? style 'brick)
                (let* ((row (quotient y 3)) (x (+ x (* 4 (modulo row 2)))))
                  (if (or (= 2 (modulo y 3)) (= 7 (modulo x 8))) (gray 250) (gray (+ 218.0 (* 22.0 (hash 9 (quotient (modulo x size) 8) row)))))))
               (else (gray 242))))))))
(define window-textures (map (lambda (style) (cons style (window-texture style))) '(brick plaster glass shed house)))

;; -- The meshes ----------------------------------------------------------------------------------
;; Things that stand on the ground reach from y = 0 to 1, and below it, so slopes show no gap.
(define foot -0.25)
(define (make-things-mesh build! . texture)
  (let ((shape (new-shape))) (build! shape) (apply shape->mesh shape texture)))
(define cube-mesh (make-things-mesh (lambda (s) (box! s 0.0 0.0 1.0 1.0 0.0 1.0 1.0 white 0.0 0.0)
                                            (face! s #(0.0 0.5 0.0) white 0.0 0.0 #(-1.0 0.0 -1.0) #(1.0 0.0 -1.0) #(1.0 0.0 1.0) #(-1.0 0.0 1.0)))))
;; A box in a textured mesh that shows one texel of bare wall all over.
(define (plain-box! s . args)
  (let ((from (vector-ref s 5)))
    (apply box! s args)
    (vector-set! s 3 (let loop ((uvs (vector-ref s 3)) (n (* 2 (- (vector-ref s 5) from))))
                       (if (= n 0) uvs (cons (/ 0.5 32.0) (loop (cdr uvs) (- n 1))))))))
(define (trim-color style) (if (eq? style 'glass) '#(120 126 134) '#(206 200 192)))
(define door-color '#(70 58 52))
(define tiles-color '#(150 100 88))
;; A building `wide` by `deep` windows and `floors` high, with a plinth, a cornice, and doors of real size.
(define (building-mesh style wide deep floors)
  (make-things-mesh
   (lambda (s)
     (define tall (* 3.3 floors))
     (define house? (eq? style 'house))
     (define eaves (if house? 0.74 1.0))
     (define trim (trim-color style))
     (define dark door-color)
     (define (walls! w d y0 y1 us vs)
       (let ((side (lambda (ax az bx bz us)
                     (face! s (vector 0.0 (* 0.5 (+ y0 y1)) 0.0) white us vs (vector ax y0 az) (vector bx y0 bz) (vector bx y1 bz) (vector ax y1 az)))))
         (side (- w) (- d) w (- d) (car us)) (side w d (- w) d (car us)) (side w (- d) w d (cdr us)) (side (- w) d (- w) (- d) (cdr us))))
     (define (plain! . args) (apply plain-box! s args))
     ;; `m` meters, as a share of the building's half width, half depth, and height
     (define (over m bays) (/ m (* 1.5 bays)))
     (define (up m) (/ m tall))
     (define (door! x half) ; on all four sides, near the middle
       (plain! (over x wide) 0.0 (over half wide) (+ 1.0 (over 0.06 deep)) foot (up 2.3) 1.0 dark 0.0 0.0)
       (plain! (over x wide) 0.0 (over (+ half 0.18) wide) (+ 1.0 (over 0.03 deep)) foot (up 2.5) 1.0 trim 0.0 0.0)
       (plain! 0.0 (over x deep) (+ 1.0 (over 0.06 wide)) (over half deep) foot (up 2.3) 1.0 dark 0.0 0.0)
       (plain! 0.0 (over x deep) (+ 1.0 (over 0.03 wide)) (over (+ half 0.18) deep) foot (up 2.5) 1.0 trim 0.0 0.0))
     (walls! 1.0 1.0 0.0 eaves (cons (inexact wide) (inexact deep)) (max 1.0 (round (* eaves floors))))
     (plain! 0.0 0.0 (+ 1.0 (over 0.02 wide)) (+ 1.0 (over 0.02 deep)) foot (up 0.3) 1.0 trim 0.0 0.0)
     (if house?
         (plain! 0.0 0.0 1.07 1.07 eaves 1.0 0.5 tiles-color 0.0 0.0)
         (begin ; a flat roof inside a low rim
           (face! s nowhere-inside '#(150 150 150) 0.0 0.0 #(-1.0 0.999 -1.0) #(1.0 0.999 -1.0) #(1.0 0.999 1.0) #(-1.0 0.999 1.0))
           (for-each (lambda (cx cz w d) (plain! cx cz w d (- 1.0 (up 0.5)) (+ 1.0 (up 0.35)) 1.0 trim 0.0 0.0))
                     (list 0.0 0.0 1.0 -1.0) (list 1.0 -1.0 0.0 0.0)
                     (list (+ 1.0 (over 0.2 wide)) (+ 1.0 (over 0.2 wide)) (over 0.2 wide) (over 0.2 wide))
                     (list (over 0.2 deep) (over 0.2 deep) (+ 1.0 (over 0.2 deep)) (+ 1.0 (over 0.2 deep))))))
     (case style
       ((shed) (door! 0.0 1.9))
       ((glass) (door! 0.0 1.5))
       (else (door! (if (odd? wide) 0.0 1.5) 0.55))))
   (cdr (assq style window-textures))))
(define nowhere-inside #(0.0 -1.0 0.0))
;; Made as they are asked for, and shared by every building of about the same size.
(define building-meshes '())
(define (bays meters) (max 1 (exact (round (/ meters 3.0)))))
(define (lot-mesh lot tall plain?)
  (case (lot-kind lot)
    ((building)
     (if plain? slab-mesh
         (let* ((b (lot-box lot)) (wide (bays (- (box-x1 b) (box-x0 b)))) (deep (bays (- (box-y1 b) (box-y0 b)))) (floors (max 1 (exact (round (/ tall 3.3)))))
                (style (lot-style lot)) (key (+ (length (memq style '(brick plaster glass shed house))) (* 10 (+ wide (* 100 (+ deep (* 100 floors))))))))
           (cond ((assv key building-meshes) => cdr)
                 (else (let ((mesh (building-mesh style wide deep floors)))
                         (set! building-meshes (cons (cons key mesh) building-meshes))
                         mesh))))))
    ((tank) drum-mesh)
    ((chimney) chimney-mesh)
    ((crate) crate-mesh)
    ((crane) crane-mesh)
    ((ship) ship-mesh)
    ((spire) steeple-mesh)
    ((mast) mast-mesh)
    ((pier) pier-mesh)
    (else cube-mesh)))
;; The same from afar, with the windows blended into the walls.
(define slab-mesh (make-things-mesh (lambda (s) (box! s 0.0 0.0 1.0 1.0 foot 1.0 1.0 '#(196 197 200) 0.0 0.0))))
(define thing-box! box!)
(define (car-shape! s long) ; `long` is half its length
  (define (box! s x z w d y0 y1 taper color us vs) (thing-box! s x (* z (/ long 1.78)) w (* d (/ long 1.78)) y0 y1 taper color us vs))
     (box! s 0.0 0.0 0.92 1.75 0.2 0.58 0.96 white 0.0 0.0)
     (box! s 0.0 -0.1 0.8 0.95 0.58 1.0 0.76 '#(70 82 96) 0.0 0.0)
     (box! s 0.0 -0.1 0.62 0.68 0.98 1.01 0.98 white 0.0 0.0)
     (for-each (lambda (x) (for-each (lambda (z) (box! s x z 0.12 0.34 foot 0.4 0.9 '#(34 34 38) 0.0 0.0)) '(-1.1 1.1))) '(-0.84 0.84))
     (for-each (lambda (x) (box! s x 1.72 0.16 0.06 0.36 0.5 1.0 '#(255 248 214) 0.0 0.0)) '(-0.6 0.6)))
(define car-mesh (make-things-mesh (lambda (s) (car-shape! s 1.78))))
(define street-car-mesh (make-things-mesh (lambda (s) (car-shape! s 1.0))))
(define dome-mesh (make-things-mesh (lambda (s) (stack! s 10 (list (list 1.0 foot) '(1.0 0.3) '(0.92 0.62) '(0.72 0.88) '(0.5 1.0)) white even)
                                            (box! s 0.0 0.0 0.2 1.04 foot 0.34 1.0 '#(90 98 112) 0.0 0.0))))
(define mast-mesh (make-things-mesh (lambda (s) (stack! s 4 (list (list 1.0 foot) '(0.62 0.4) '(0.34 0.75) '(0.15 1.0)) white even)
                                            (for-each (lambda (y w) (box! s 0.0 0.0 w w y (+ y 0.02) 1.0 '#(200 96 80) 0.0 0.0)) '(0.4 0.75) '(0.66 0.4)))))
(define (jagged k y) (+ 0.86 (* 0.2 (hash 11 k (exact (round (* 100.0 y)))))))
(define spire-mesh (make-things-mesh (lambda (s) (stack! s 7 (list (list 1.05 foot) '(0.82 0.22) '(0.6 0.5) '(0.4 0.8) '(0.28 1.0)) white jagged))))
(define crystal-mesh (make-things-mesh (lambda (s) (stack! s 6 (list (list 0.9 foot) '(1.0 0.35) '(0.62 0.78) '(0.12 1.0)) white even))))
(define rock-mesh (make-things-mesh (lambda (s) (stack! s 9 (list (list 1.12 foot) '(1.08 0.2) '(0.9 0.62) '(0.68 0.9) '(0.48 1.0)) white jagged))))
(define ruin-mesh ; a broken block, with what fell off it
  (make-things-mesh
   (lambda (s)
     (box! s 0.0 0.0 1.0 1.0 foot 0.12 0.94 white 0.0 0.0)
     (box! s -0.1 0.0 0.72 0.78 0.12 0.62 0.94 '#(226 224 220) 0.0 0.0)
     (box! s -0.36 -0.3 0.38 0.4 0.62 1.0 0.82 white 0.0 0.0)
     (box! s 0.3 0.42 0.2 0.2 0.62 0.78 0.6 '#(214 210 206) 0.0 0.0)
     (box! s 0.78 -0.62 0.2 0.24 foot 0.26 0.7 '#(214 210 206) 0.0 0.0))))
(define hair-mesh (make-things-mesh (lambda (s) (stack! s 5 (list (list 1.7 foot) '(1.5 0.03) '(0.8 0.07) '(0.62 0.5) '(0.12 1.0)) white even))))
(define trunk-mesh (make-things-mesh (lambda (s) (stack! s 6 (list (list 1.3 foot) '(0.9 0.2) '(0.6 1.0)) white even))))
(define leaves-mesh ; a lumpy ball
  (make-things-mesh (lambda (s) (stack! s 9 '((0.1 -0.92) (0.6 -0.74) (0.95 -0.3) (1.0 0.15) (0.78 0.62) (0.36 0.92)) white
                                        (lambda (k y) (+ 0.88 (* 0.24 (hash 3 k (exact (round (* 100.0 y)))))))))))
(define far-leaves-mesh (make-things-mesh (lambda (s) (stack! s 5 '((0.3 -0.85) (1.0 -0.1) (0.45 0.85)) white even))))
(define cow-mesh ; two units long
  (make-things-mesh
   (lambda (s)
     (box! s 0.0 0.0 0.34 0.72 0.42 0.92 0.9 white 0.0 0.0)
     (box! s 0.0 0.88 0.19 0.24 0.6 1.0 0.8 white 0.0 0.0)
     (box! s 0.0 1.08 0.14 0.1 0.6 0.78 0.9 '#(232 188 176) 0.0 0.0)
     (for-each (lambda (x) (for-each (lambda (z) (box! s x z 0.08 0.08 foot 0.45 1.0 white 0.0 0.0)) '(-0.56 0.56))) '(-0.22 0.22)))))
(define beast-mesh ; long in the neck, with a ridge along its back
  (make-things-mesh
   (lambda (s)
     (box! s 0.0 -0.1 0.36 0.7 0.3 0.68 0.78 white 0.0 0.0)
     (for-each (lambda (z tall) (box! s 0.0 z 0.05 0.12 0.62 tall 0.2 '#(255 226 190) 0.0 0.0)) '(-0.55 -0.2 0.15) '(0.76 0.86 0.8))
     (box! s 0.0 0.66 0.16 0.2 0.5 0.9 0.8 white 0.0 0.0)
     (box! s 0.0 0.88 0.18 0.3 0.8 1.0 0.7 white 0.0 0.0)
     (box! s 0.0 -0.98 0.12 0.36 0.32 0.5 0.5 white 0.0 0.0)
     (for-each (lambda (x) (for-each (lambda (z) (box! s x z 0.11 0.13 foot 0.36 1.0 '#(214 206 200) 0.0 0.0)) '(-0.56 0.36))) '(-0.3 0.3)))))
(define (scattered! shape count seed add!) ; around a one-meter spot
  (do ((i 0 (+ i 1))) ((= i count))
    (let ((a (* 2.0 pi (hash seed i 1))) (r (sqrt (hash seed i 2)))) (add! (* 0.6 r (cos a)) (* 0.6 r (sin a)) i))))
(define tuft-mesh
  (make-things-mesh
   (lambda (s)
     (scattered! s 14 21 (lambda (x z i)
                           (let* ((a (* 6.3 (hash 21 i 3))) (dx (* 0.035 (cos a))) (dz (* 0.035 (sin a))) (tall (+ 0.5 (* 0.5 (hash 21 i 4)))))
                             ;; Lit like the ground it grows from.
                             (let ((k (vertex! s (vector (- x dx) -0.1 (- z dz)) #(0.0 1.0 0.0) '#(196 196 196) 0.0 0.0)))
                               (vertex! s (vector (+ x dx) -0.1 (+ z dz)) #(0.0 1.0 0.0) '#(196 196 196) 0.0 0.0)
                               (vertex! s (vector (+ x (* 5.0 dz)) tall (- z (* 5.0 dx))) #(0.0 1.0 0.0) white 0.0 0.0)
                               (triangle! s k (+ k 1) (+ k 2)))))))))
(define pebbles-mesh
  (make-things-mesh
   (lambda (s)
     (scattered! s 7 33 (lambda (x z i)
                          (let ((w (+ 0.03 (* 0.09 (hash 33 i 3))))) (box! s x z w (* 1.2 w) -0.1 (* 0.7 w) 0.55 white 0.0 0.0)))))))

(define ball-mesh (shape->mesh (ball-shape 10 16)))
(define small-ball-mesh (shape->mesh (ball-shape 6 9)))
(define planet-mesh (shape->mesh (ball-shape 32 64)))
;; A whole world from afar, in the colors of its ground.
(define (globe-mesh look seed)
  (let ((shape (ball-shape 24 48)))
    (define (patches p) ; from -1 to 1
      (let ((wave (lambda (k a b c) (sin (+ (* k (+ (* a (vector-ref p 0)) (* b (vector-ref p 1)) (* c (vector-ref p 2)))) (* 6.3 (hash seed k)))))))
        (* 0.4 (+ (wave 3 1.0 0.4 -0.7) (wave 5 -0.5 1.0 0.6) (* 0.5 (wave 11 0.7 -0.6 1.0))))))
    (define (color-of p) (vector-ref look (let ((n (patches p))) (cond ((> (abs (vector-ref p 1)) 0.93) 2) ((< n -0.05) 0) ((< n 0.25) 3) ((< n 0.55) 5) (else 7)))))
    (define (each-three xs f) (if (null? xs) '() (append (f (vector (list-ref xs 2) (cadr xs) (car xs))) (each-three (list-tail xs 3) f)))) ; they are stored backwards
    (vector-set! shape 2 (each-three (vector-ref shape 0) (lambda (p) (reverse (vector->list (color-of p))))))
    (shape->mesh shape)))
;; Small flat stars all over a ball around the eye, lit alike.
(define stars-mesh
  (let ((s (new-shape)))
    (do ((i 0 (+ i 1))) ((= i 420) (shape->mesh s))
      (let* ((z (- (* 2.0 (hash 31 i 0)) 1.0)) (turn (* 2.0 pi (hash 31 i 1))) (flat (sqrt (- 1.0 (* z z)))) (p (vector (* flat (cos turn)) z (* flat (sin turn))))
             (big (+ 0.0011 (* 0.0022 (expt (hash 31 i 2) 4.0)))) (c (vector-map (lambda (x) (exact (round (* x (+ 0.45 (* 0.55 (hash 31 i 3))))))) (if (< (hash 31 i 4) 0.2) '#(255 214 180) '#(214 224 255)))))
        (call-with-values (lambda () (across p))
          (lambda (a b)
            (let ((k (vertex! s (add p (scale a big)) '#(0.55 0.6 0.58) c 0.0 0.0)))
              (vertex! s (add p (scale b big)) '#(0.55 0.6 0.58) c 0.0 0.0)
              (vertex! s (minus p (scale a big)) '#(0.55 0.6 0.58) c 0.0 0.0)
              (vertex! s (minus p (scale b big)) '#(0.55 0.6 0.58) c 0.0 0.0)
              (triangle! s k (+ k 1) (+ k 2)) (triangle! s k (+ k 2) (+ k 3)))))))))
(define beam-mesh ; from y = 0 to 1, half a unit in radius
  (make-things-mesh (lambda (s) (stack! s 6 '((0.5 0.0) (0.5 1.0)) white even))))
(define disc-mesh
  (let ((s (new-shape)) (sides 24) (up #(0.0 1.0 0.0)))
    (vertex! s #(0.0 0.0 0.0) up white 0.0 0.0)
    (do ((k 0 (+ k 1))) ((= k sides) (shape->mesh s))
      (let ((a (/ (* 2.0 pi k) sides)))
        (vertex! s (vector (cos a) 0.0 (sin a)) up white 0.0 0.0)
        (triangle! s 0 (+ k 1) (+ 1 (modulo (+ k 1) sides)))))))
;; Ragged patches, for marks on the ground.
(define splat-meshes
  (map (lambda (seed)
         (let ((s (new-shape)) (up #(0.0 1.0 0.0)))
           (stack! s 11 '((1.0 0.0)) white (lambda (k y) (- 1.0 (* 0.34 (hash seed k)))))
           (shape->mesh s)))
       '(51 52 53)))
;; Jagged cracks that run out from the middle and narrow to a point.
(define crack-mesh
  (let ((s (new-shape)) (up #(0.0 1.0 0.0)) (rays 9))
    (define (point! a r) (vertex! s (vector (* r (cos a)) 0.0 (* r (sin a))) up white 0.0 0.0))
    (do ((k 0 (+ k 1))) ((= k rays) (shape->mesh s))
      (let* ((a (/ (* 2.0 pi (+ k (* 0.7 (hash 61 k)))) rays)) (far (+ 0.55 (* 0.45 (hash 62 k)))) (bend (* 0.5 (- (hash 63 k) 0.5)))
             (i (point! (- a 0.3) 0.09)))
        (point! (+ a 0.3) 0.09)
        (point! (- (+ a bend) 0.07) (* 0.5 far))
        (point! (+ a bend 0.07) (* 0.5 far))
        (point! (+ a (* 0.3 bend)) far)
        (triangle! s i (+ i 1) (+ i 2))
        (triangle! s (+ i 1) (+ i 3) (+ i 2))
        (triangle! s (+ i 2) (+ i 3) (+ i 4))))))
(define tri-mesh (km/create-mesh '(0 0 0 1 0 0 0 1 0) '(0 0 1 0 0 1 0 0 1) '(255 255 255 255 255 255 255 255 255) '(0 1 2)))
(define lump-mesh ; an asteroid
  (make-things-mesh (lambda (s) (stack! s 9 '((0.05 -1.0) (0.62 -0.8) (0.98 -0.3) (1.0 0.25) (0.7 0.75) (0.2 1.0)) white
                                        (lambda (k y) (+ 0.8 (* 0.34 (hash 7 k (exact (round (* 100.0 y)))))))))))
;; -- What stands in towns. Like buildings, they fill a box from -1 to 1 across and 0 to 1 high.
(define (posts! s w d thick y0 y1 color) (for-each (lambda (x) (for-each (lambda (z) (box! s x z thick thick y0 y1 1.0 color 0.0 0.0)) (list (- d) d))) (list (- w) w)))
(define drum-mesh (make-things-mesh (lambda (s) (stack! s 14 (list (list 1.0 foot) '(1.0 0.9) '(0.55 0.98) '(0.2 1.0)) white even)
                                            (stack! s 14 '((1.02 0.62) (1.02 0.66)) '#(170 170 170) even))))
(define chimney-mesh (make-things-mesh (lambda (s) (stack! s 10 (list (list 1.0 foot) '(0.62 0.8)) white even)
                                               (stack! s 10 '((0.63 0.8) (0.6 0.88)) '#(236 236 236) even)
                                               (stack! s 10 '((0.61 0.88) (0.58 1.0)) '#(170 120 110) even))))
(define crate-mesh (make-things-mesh (lambda (s) (box! s 0.0 0.0 0.99 0.99 foot 1.0 1.0 white 0.0 0.0)
                                             (do ((i 0 (+ i 1))) ((= i 9)) (box! s 0.0 (- (* 0.22 i) 0.88) 1.0 0.05 0.03 0.97 1.0 '#(196 196 196) 0.0 0.0))
                                             (box! s 0.0 0.0 1.003 1.003 0.49 0.51 1.0 '#(120 120 120) 0.0 0.0))))
(define crane-mesh ; on four legs, with an arm out over the water
  (make-things-mesh (lambda (s) (posts! s 0.85 0.85 0.1 foot 0.62 white)
                            (box! s 0.0 0.0 1.0 1.0 0.6 0.66 1.0 white 0.0 0.0) (box! s 0.0 0.0 0.94 0.94 0.24 0.27 1.0 white 0.0 0.0)
                            (box! s 0.0 -0.3 0.5 0.5 0.66 0.76 1.0 '#(220 220 224) 0.0 0.0)
                            (posts! s 0.4 0.5 0.07 0.66 1.0 white)
                            (box! s 0.0 1.6 0.16 4.6 0.77 0.81 1.0 white 0.0 0.0)
                            (box! s 0.0 4.0 0.03 0.03 0.45 0.77 1.0 '#(60 60 64) 0.0 0.0) (box! s 0.0 4.0 0.3 0.3 0.42 0.45 1.0 '#(70 70 76) 0.0 0.0))))
(define ship-mesh ; its deck is the top, and the bridge stands above it
  (make-things-mesh (lambda (s) (box! s 0.0 0.12 0.96 0.86 -0.1 1.0 1.0 white 0.0 0.0) (box! s 0.0 -0.8 0.55 0.2 -0.1 1.0 1.0 white 0.0 0.0)
                            (box! s 0.0 0.12 0.97 0.865 -0.1 0.35 1.0 '#(120 60 60) 0.0 0.0)
                            (box! s 0.0 0.8 0.8 0.12 1.0 2.4 1.0 '#(244 244 240) 0.0 0.0) (box! s 0.0 0.79 0.82 0.12 1.95 2.2 1.0 '#(70 86 104) 0.0 0.0)
                            (box! s 0.0 0.86 0.25 0.05 2.4 3.0 1.0 '#(190 80 66) 0.0 0.0))))
(define steeple-mesh (make-things-mesh (lambda (s) (box! s 0.0 0.0 1.0 1.0 foot 0.5 1.0 white 0.0 0.0) (box! s 0.0 0.0 1.06 1.06 0.48 0.51 1.0 '#(214 214 214) 0.0 0.0)
                                               (box! s 0.0 0.0 0.3 1.01 0.32 0.45 1.0 '#(80 84 96) 0.0 0.0) (box! s 0.0 0.0 1.01 0.3 0.32 0.45 1.0 '#(80 84 96) 0.0 0.0)
                                               (box! s 0.0 0.0 0.96 0.96 0.51 1.0 0.03 '#(120 132 128) 0.0 0.0))))
(define pier-mesh (make-things-mesh (lambda (s) (box! s 0.0 0.0 1.0 1.0 0.8 1.0 1.0 white 0.0 0.0)
                                            (do ((i 0 (+ i 1))) ((= i 7)) (for-each (lambda (x) (box! s x (- (* 0.3 i) 0.9) 0.09 0.012 foot 0.8 1.0 '#(150 130 112) 0.0 0.0)) '(-0.8 0.8))))))
;; A post with an arm that reaches out over the road, one for each side of a block: west, south, east, and north.
(define lamp-meshes
  (vector-map (lambda (x z)
                (make-things-mesh (lambda (s) (box! s 0.0 0.0 0.34 0.34 0.0 1.0 0.7 white 0.0 0.0) (box! s 0.0 0.0 0.8 0.8 0.0 0.06 1.0 white 0.0 0.0)
                                          (box! s (* 3.4 x) (* 3.4 z) (+ 0.24 (* 3.4 (abs x))) (+ 0.24 (* 3.4 (abs z))) 0.98 1.0 1.0 white 0.0 0.0)
                                          (box! s (* 6.0 x) (* 6.0 z) (if (= x 0.0) 0.7 1.5) (if (= z 0.0) 0.7 1.5) 0.965 0.985 1.0 '#(255 246 214) 0.0 0.0))))
              '#(-1.0 0.0 1.0 0.0) '#(0.0 1.0 0.0 -1.0)))
(define roof-tank-mesh (make-things-mesh (lambda (s) (posts! s 0.6 0.6 0.08 -0.02 0.4 '#(120 120 124)) (stack! s 10 '((0.95 0.36) (0.95 0.84) (0.1 1.0)) white even))))
(define vent-mesh (make-things-mesh (lambda (s) (box! s 0.0 0.0 0.9 0.9 -0.02 0.75 1.0 white 0.0 0.0) (box! s 0.0 0.0 1.0 1.0 0.75 1.0 0.9 '#(214 214 214) 0.0 0.0)
                                            (box! s 0.0 0.0 0.92 0.7 0.2 0.6 1.0 '#(90 94 98) 0.0 0.0))))
(define roof-shed-mesh (make-things-mesh (lambda (s) (box! s 0.0 0.0 0.94 0.94 -0.1 0.92 1.0 white 0.0 0.0) (box! s 0.0 0.0 1.0 1.0 0.92 1.0 1.0 '#(190 190 190) 0.0 0.0)
                                                 (box! s 0.0 0.0 0.34 0.96 -0.1 0.84 1.0 '#(84 74 68) 0.0 0.0))))
(define aerial-mesh (make-things-mesh (lambda (s) (box! s 0.0 0.0 0.12 0.12 -0.02 1.0 0.5 white 0.0 0.0)
                                              (for-each (lambda (y w) (box! s 0.0 0.0 w 0.06 y (+ y 0.012) 1.0 white 0.0 0.0)) '(0.7 0.8 0.9) '(1.6 1.2 0.8)))))
(define bin-mesh (make-things-mesh (lambda (s) (box! s 0.0 0.0 0.86 0.86 -0.02 0.88 1.0 white 0.0 0.0) (box! s 0.0 0.0 1.0 1.0 0.86 1.0 0.9 '#(170 170 170) 0.0 0.0))))
(define (flat! s x0 z0 x1 z1) (face! s #(0.0 -1.0 0.0) white 0.0 0.0 (vector x0 0.0 z0) (vector x1 0.0 z0) (vector x1 0.0 z1) (vector x0 0.0 z1)))
(define crossing-mesh (make-things-mesh (lambda (s) (do ((i 0 (+ i 1))) ((= i 5)) (let ((z (- (* 0.4 i) 0.95))) (flat! s -1.0 z 1.0 (+ z 0.22)))))))
(define manhole-mesh (make-things-mesh (lambda (s) (flat! s -0.75 -0.75 0.75 0.75) (flat! s -0.42 -1.0 0.42 1.0) (flat! s -1.0 -0.42 1.0 0.42)))) ; nearly round
(define dash-mesh (make-things-mesh (lambda (s) (flat! s -1.0 -1.0 1.0 1.0))))
(define (detail-mesh kind)
  (case kind
    ((car) street-car-mesh) ((tank) roof-tank-mesh) ((vent) vent-mesh) ((shed) roof-shed-mesh) ((antenna) aerial-mesh) ((bin) bin-mesh)
    ((crossing) crossing-mesh) ((dash) dash-mesh) ((manhole) manhole-mesh) (else cube-mesh)))

;; Boxes that narrow toward the top, made as they are asked for.
(define taper-meshes '())
(define (taper-mesh taper)
  (cond ((= taper 1.0) cube-mesh)
        ((assv taper taper-meshes) => cdr)
        (else (let ((mesh (make-things-mesh (lambda (s) (box! s 0.0 0.0 1.0 1.0 0.0 1.0 taper white 0.0 0.0)))))
                (set! taper-meshes (cons (cons taper mesh) taper-meshes))
                mesh))))

;; -- Placing them --------------------------------------------------------------------------------

(define tiny 1e-9)
;; Puts a mesh's x, y, and z axes at `a`, `b`, and `c`, and its origin at `p`.
(define (transform a b c p)
  (list (vector-ref a 0) (vector-ref b 0) (vector-ref c 0) (vector-ref p 0)
        (vector-ref a 1) (vector-ref b 1) (vector-ref c 1) (vector-ref p 1)
        (vector-ref a 2) (vector-ref b 2) (vector-ref c 2) (vector-ref p 2)))
(define (draw! mesh a b c p color light al)
  (when (> al 0)
    (km/draw-mesh mesh (transform a b c p) (tint color 0 light) (tint color 1 light) (tint color 2 light) (min 255 al))))

(define (ball! p radius color light al)
  (when (> al 0)
    (km/draw-mesh ball-mesh (list (vector-ref p 0) (vector-ref p 1) (vector-ref p 2) 0 0 0 radius radius radius)
                  (tint color 0 light) (tint color 1 light) (tint color 2 light) (min 255 al))))
(define (beam! a b width color light al)
  (let* ((way (minus b a)) (far (length-of way)))
    (when (> far tiny)
      (call-with-values (lambda () (across (scale way (/ 1.0 far))))
        (lambda (x z) (draw! beam-mesh (scale x width) way (scale z width) a color light al))))))
(define (tri! a b c color light al)
  (let* ((u (minus b a)) (v (minus c a)) (n (cross u v)) (size (length-of n)))
    (when (> size 0.0) (draw! tri-mesh u v (scale n (/ (sqrt size) size)) a color light al))))
(define (quad! a b c d color light al) (tri! a b c color light al) (tri! a c d color light al))
;; A hoop of beams around `p`. `a` and `b` point from it to the rim, at right angles.
(define (hoop! p a b width color light al)
  (let ((at (lambda (i) (add p (add (scale a (cos (* i (/ pi 10.0)))) (scale b (sin (* i (/ pi 10.0)))))))))
    (do ((i 0 (+ i 1))) ((= i 20)) (beam! (at i) (at (+ i 1)) width color light al))))
;; A flat disc facing `n`.
(define (disc! p n radius color light al)
  (call-with-values (lambda () (across n))
    (lambda (x z) (draw! disc-mesh (scale x radius) (scale n radius) (scale z radius) p color light al))))
;; A box on `at`, which turns (x y z) into a point: from x0 to x1, y0 to y1, and z0 up to z1.
(define (box-at! at x0 x1 y0 y1 z0 z1 taper color light al)
  (let* ((x (* 0.5 (+ x0 x1))) (y (* 0.5 (+ y0 y1))) (o (at x y z0)))
    (draw! (taper-mesh taper) (minus (at x1 y z0) o) (minus (at x y z1) o) (minus (at x y1 z0) o) o color light al)))

;; Which way the ground faces at `up`, judged over `span` meters.
(define (ground-normal up span)
  (let* ((d (/ span (planet-radius))) (fr (make-frame up (frame-ahead frame)))
         (at (lambda (x y) (let ((u (frame-up (frame-walk fr x y d)))) (scale u (terrain-radius world u)))))
         (n (normalize (cross (minus (at 1.0 0.0) (at -1.0 0.0)) (minus (at 0.0 1.0) (at 0.0 -1.0))))))
    (if (< (dot n up) 0.0) (scale n -1.0) n)))
(define shade-color '#(14 22 34))
;; A shadow lying on the ground or a roof, `land` meters from the planet's center.
(define (shadow! up land radius al)
  (let ((on-ground? (< (abs (- land (terrain-radius world up))) (* 0.05 radius))))
    (disc! (scale up (+ land 0.02 (* 0.06 radius))) (if on-ground? (ground-normal up radius) up) radius shade-color 1.0 al)))
