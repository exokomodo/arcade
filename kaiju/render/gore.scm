;; Drawing for blood stains, wall splatters, bloody footprints, flying spray, severed body pieces,
;; tumbling bodies, red smears, and whoever is being bitten in the jaws. Included by main.scm.

;; -- Meshes ------------------------------------------------------------------------------------
(define gore-red '#(148 16 22))
(define gore-dark '#(86 10 14))
(define bone-pale '#(224 206 196))
(define frost-ice '#(186 222 246))

;; Radial splatter for plasma bursts and violent impacts.
(define burst-splat-mesh
  (let ((s (new-shape)) (up #(0.0 1.0 0.0)) (rays 14))
    (stack! s 12 '((0.55 0.0)) white (lambda (k y) (- 1.0 (* 0.25 (hash 311 k)))))
    (define (pt! a r) (vertex! s (vector (* r (cos a)) 0.0 (* r (sin a))) up white 0.0 0.0))
    (do ((k 0 (+ k 1))) ((= k rays) (shape->mesh s))
      (let* ((a (/ (* 2.0 pi (+ k (* 0.6 (hash 312 k)))) rays))
             (far (+ 0.72 (* 0.48 (hash 313 k))))
             (i (pt! (- a 0.16) 0.35)))
        (pt! (+ a 0.16) 0.35)
        (pt! a far)
        (triangle! s i (+ i 1) (+ i 2))))))

;; Wall splatter: ragged blotch on the X-Z plane (Y = normal outward from wall, -Z = gravity down)
;; with downward blood drip streaks.
(define wall-splat-mesh
  (let ((s (new-shape)) (up #(0.0 1.0 0.0)))
    (stack! s 11 '((0.85 0.0)) white (lambda (k y) (- 1.0 (* 0.35 (hash 317 k)))))
    (for-each
     (lambda (x len wide)
       (let ((i (vertex! s (vector (- x wide) 0.002 -0.2) up white 0.0 0.0)))
         (vertex! s (vector (+ x wide) 0.002 -0.2) up white 0.0 0.0)
         (vertex! s (vector x 0.002 (- -0.2 len)) up white 0.0 0.0)
         (triangle! s i (+ i 1) (+ i 2))))
     '(-0.32 -0.04 0.26) '(0.95 1.35 0.80) '(0.09 0.11 0.08))
    (shape->mesh s)))

;; Three-toed kaiju footprint pointing along +Z.
(define footprint-mesh
  (let ((s (new-shape)) (up #(0.0 1.0 0.0)))
    ;; Heel pad
    (stack! s 9 '((0.46 0.0)) white (lambda (k y) (- 1.0 (* 0.15 (hash 321 k)))))
    ;; Three forward claw toes
    (for-each
     (lambda (ax tip-x tip-z)
       (let ((i (vertex! s (vector (- ax 0.16) 0.002 0.18) up white 0.0 0.0)))
         (vertex! s (vector (+ ax 0.16) 0.002 0.18) up white 0.0 0.0)
         (vertex! s (vector tip-x 0.002 tip-z) up white 0.0 0.0)
         (triangle! s i (+ i 1) (+ i 2))))
     '(-0.28 0.0 0.28) '(-0.46 0.0 0.46) '(0.88 1.02 0.88))
    (shape->mesh s)))

;; Elongated ragged smear along Z, for the `'dots` crowd scale.
(define smear-mesh
  (let ((s (new-shape)))
    (stack! s 12 '((1.0 0.0)) white
            (lambda (k y)
              (let ((a (/ (* 2.0 pi k) 12.0)))
                (* (- 1.0 (* 0.28 (hash 331 k))) (+ 0.32 (* 0.68 (abs (cos a))))))))
    (shape->mesh s)))

;; Sprawled broken/crushed person mesh (1 unit long along Z, lying flat on Y=0), per outfit.
(define (make-corpse-mesh skin coat legs crushed?)
  (make-things-mesh
   (lambda (s)
     (define h (if crushed? 0.075 0.13))
     ;; Blood pool / torn middle
     (box! s 0.0 -0.02 0.19 0.22 0.0 (* 0.45 h) 0.9 gore-red 0.0 0.0)
     ;; Torso
     (box! s 0.0 0.06 0.135 0.19 0.0 h 0.88 coat 0.0 0.0)
     ;; Head
     (box! s 0.03 0.31 0.065 0.065 0.0 (* 0.95 h) 0.92 skin 0.0 0.0)
     ;; Sprawled arms and legs
     (limb! s 0.12 (* 0.85 h) 0.16 0.28 0.005 0.34 0.034 coat)
     (limb! s -0.12 (* 0.85 h) 0.14 -0.27 0.005 -0.02 0.034 coat)
     (limb! s 0.07 (* 0.85 h) -0.13 0.20 0.005 -0.44 0.044 legs)
     (limb! s -0.07 (* 0.85 h) -0.13 -0.16 0.005 -0.40 0.044 legs))))

(define crushed-corpse-meshes
  (list->vector
   (map (lambda (i)
          (let ((pal (outfit-palette i)))
            (make-corpse-mesh (vector-ref pal 0) (vector-ref pal 1) (vector-ref pal 2) #t)))
        '(0 1 2 3 4 5 6 7 8))))

(define broken-corpse-meshes
  (list->vector
   (map (lambda (i)
          (let ((pal (outfit-palette i)))
            (make-corpse-mesh (vector-ref pal 0) (vector-ref pal 1) (vector-ref pal 2) #f)))
        '(0 1 2 3 4 5 6 7 8))))

;; Charred body (fire breath): blackened curled form with glowing ember cracks.
(define burned-corpse-mesh
  (make-things-mesh
   (lambda (s)
     (box! s 0.0 0.04 0.12 0.18 0.0 0.11 0.82 '#(30 22 20) 0.0 0.0)
     (box! s 0.02 0.25 0.058 0.058 0.0 0.10 0.85 '#(24 18 18) 0.0 0.0)
     (box! s 0.0 0.05 0.09 0.04 0.09 0.125 0.7 '#(186 46 22) 0.0 0.0)
     (limb! s 0.10 0.09 0.12 0.18 0.01 0.22 0.030 '#(34 24 22))
     (limb! s -0.08 0.09 -0.12 -0.16 0.01 -0.32 0.036 '#(28 20 20))
     (limb! s 0.08 0.09 -0.12 0.14 0.01 -0.28 0.036 '#(28 20 20)))))

;; Half-dissolved body (acid breath): sunken crimson-and-bone remains in slurry.
(define melted-corpse-mesh
  (make-things-mesh
   (lambda (s)
     (box! s 0.0 0.0 0.22 0.28 0.0 0.035 0.85 '#(122 24 22) 0.0 0.0)
     (box! s 0.0 0.05 0.11 0.14 0.02 0.075 0.75 '#(152 32 28) 0.0 0.0)
     (for-each (lambda (z) (box! s 0.0 z 0.085 0.014 0.05 0.095 0.8 bone-pale 0.0 0.0))
               '(-0.04 0.02 0.08))
     (box! s 0.03 0.24 0.05 0.05 0.01 0.065 0.8 bone-pale 0.0 0.0))))

;; Severed pieces: torso (white coat tinted per copy + crimson torn waist & bone), limb, head, frozen chunk.
(define gore-torso-mesh
  (make-things-mesh
   (lambda (s)
     (box! s 0.0 0.04 0.22 0.26 0.0 0.28 0.88 white 0.0 0.0)
     (box! s 0.0 -0.22 0.19 0.08 0.02 0.24 0.85 gore-red 0.0 0.0)
     (box! s 0.0 -0.29 0.05 0.06 0.08 0.18 0.8 bone-pale 0.0 0.0)
     (box! s 0.0 0.30 0.12 0.06 0.04 0.22 0.85 gore-dark 0.0 0.0))))

(define gore-limb-mesh
  (make-things-mesh
   (lambda (s)
     (box! s 0.0 -0.02 0.095 0.34 0.0 0.18 0.88 white 0.0 0.0)
     (box! s 0.0 -0.37 0.11 0.07 0.01 0.19 0.85 gore-red 0.0 0.0)
     (box! s 0.0 -0.44 0.045 0.06 0.05 0.14 0.85 bone-pale 0.0 0.0))))

(define gore-head-mesh
  (make-things-mesh
   (lambda (s)
     (box! s 0.0 0.04 0.34 0.36 0.06 0.68 0.92 white 0.0 0.0)
     (box! s 0.0 -0.24 0.24 0.14 0.04 0.44 0.8 gore-red 0.0 0.0))))

(define frozen-chunk-mesh
  (make-things-mesh
   (lambda (s)
     (stack! s 6 '((0.85 0.0) (1.0 0.32) (0.55 0.78) (0.12 1.0)) gore-red jagged)
     (box! s 0.15 0.1 0.55 0.45 0.05 0.65 0.5 frost-ice 0.0 0.0))))

;; -- Surface stains & footprints ---------------------------------------------------------------
(define (draw-gore-surfaces!)
  (let ((piles (list 'gore-surfaces))
        (flash (gentle (comfort-flash-scale comfort))))
    ;; Ground and wall blood stains
    (for-each
     (lambda (s)
       (let ((p (stain-point s))
             (r (stain-radius s)))
         (when (on-screen? p (* 1.6 r))
           (let* ((age (- now (stain-born s)))
                  ;; Fresh blood glistens bright; older blood dries darker.
                  (dry (clamp (/ age 35.0) 0.0 1.0))
                  (col (stain-color s))
                  (light (- 1.05 (* 0.30 dry)))
                  (al (exact (round (* 220 flash (stain-fade s now))))))
             (when (> al 2)
               (let ((mesh (cond ((eq? 'wall (stain-surface s)) wall-splat-mesh)
                                 ((eq? 'burst (stain-kind s)) burst-splat-mesh)
                                 (else (list-ref splat-meshes
                                                 (modulo (exact (round (* 100.0 (stain-born s))))
                                                         (length splat-meshes)))))))
                 (put-copy! piles mesh
                            (append (stain-matrix s)
                                    (list (tint col 0 light) (tint col 1 light) (tint col 2 light) al)))))))))
     (gore-stains gore))

    ;; Bloody footprints
    (for-each
     (lambda (f)
       (let ((p (footprint-point f))
             (sz (footprint-size f)))
         (when (on-screen? p (* 2.0 sz))
           (let ((al (exact (round (* 195 flash (footprint-strength f) (footprint-fade f now))))))
             (when (> al 2)
               (put-copy! piles footprint-mesh
                          (append (footprint-matrix f)
                                  (list 124 14 18 al))))))))
     (gore-footprints gore))

    (for-each (lambda (pile) (km/draw-meshes (car pile) (cdr pile))) (cdr piles))))

;; -- Bodies, severed pieces, smears, jaws morsel, and blood spray ------------------------------
(define (remain-mesh-and-tint kind outfit color)
  (let ((pal (outfit-palette outfit)))
    (case kind
      ((crushed) (values (vector-ref crushed-corpse-meshes outfit) white))
      ((broken)  (values (vector-ref broken-corpse-meshes outfit) white))
      ((burned)  (values burned-corpse-mesh white))
      ((melted)  (values melted-corpse-mesh white))
      ((torso)   (values gore-torso-mesh (vector-ref pal 1)))
      ((limb)    (values gore-limb-mesh (vector-ref pal 2)))
      ((head)    (values gore-head-mesh (vector-ref pal 0)))
      ((frozen-chunk) (values frozen-chunk-mesh white))
      ((smear)   (values smear-mesh color))
      (else      (values gore-torso-mesh gore-red)))))

(define (draw-gore-bodies! pose)
  (let ((piles (list 'gore-bodies)))
    ;; 1. Lying bodies, severed pieces, and red smears
    (for-each
     (lambda (r)
       (let ((p (remain-point r))
             (sz (remain-size r)))
         ;; Skip human-scale fragments once the camera has zoomed out to planetary/lights scale.
         (when (and (>= sz (* 0.008 camera-h)) (on-screen? p (* 2.0 sz)))
           (let ((al (exact (round (* 255 (remain-fade r now))))))
             (when (> al 3)
               (call-with-values (lambda () (remain-mesh-and-tint (remain-kind r) (remain-outfit r) (remain-color r)))
                 (lambda (mesh col)
                   (put-copy! piles mesh
                              (append (remain-matrix r)
                                      (list (vector-ref col 0) (vector-ref col 1) (vector-ref col 2) al))))))))))
     (gore-remains gore))

    ;; 2. Flying bodies and severed pieces
    (for-each
     (lambda (f)
       (let ((p (flyer-point f))
             (sz (flyer-size f)))
         (when (on-screen? p (* 2.0 sz))
           (let* ((up (normalize p))
                  (age (- now (flyer-born f)))
                  (spin (* (flyer-spin f) age))
                  (fr (frame-turn (level-frame up) (flyer-turn f)))
                  (a (frame-ahead fr))
                  (rt (frame-right fr))
                  (c (cos spin)) (s (sin spin))
                  (y (add (scale up c) (scale a s)))
                  (z (add (scale a c) (scale up (- s))))
                  (kind (flyer-kind f)))
             (cond
               ((eq? kind 'body)
                (let ((mesh (cdr (assq 'run (vector-ref person-meshes (modulo (flyer-outfit f) 6))))))
                  (put-copy! piles mesh
                             (append (transform (scale rt sz) (scale z sz) (scale y sz)
                                                (add p (scale z (* -0.5 sz))))
                                     plain))))
               ((eq? kind 'smear-drop)
                (put-copy! piles small-ball-mesh
                           (list (vector-ref p 0) (vector-ref p 1) (vector-ref p 2)
                                 0 0 0 (* 0.22 sz) (* 0.22 sz) (* 0.22 sz)
                                 156 18 24 255)))
               (else
                (call-with-values (lambda () (remain-mesh-and-tint kind (flyer-outfit f) (flyer-color f)))
                  (lambda (mesh col)
                    (put-copy! piles mesh
                               (append (transform (scale rt sz) (scale y sz) (scale z sz) p)
                                       (list (vector-ref col 0) (vector-ref col 1) (vector-ref col 2) 255)))))))))))
     (gore-flyers gore))

    ;; 3. Whoever is currently in the claw / jaws being bitten (`gore-morsel`)
    (let ((m (gore-morsel gore)))
      (when (and m (not flight) (not sewer?))
        (let* ((prog (morsel-progress m now))
               (place (car (morsel-pose-place m prog)))
               (at (pose-space pose))
               (px (vector-ref place 0)) (py (vector-ref place 1))
               (pz (- (vector-ref place 2) (pose-crouch pose)))
               (mid (at px py pz))
               (ax-r (normalize (minus (at (+ px 0.1) py pz) mid)))
               (ax-f (normalize (minus (at px (+ py 0.1) pz) mid)))
               (ax-u (normalize (minus (at px py (+ pz 0.1)) mid)))
               (tall (morsel-long m))
               (bitten? (>= prog 0.38))
               (kind (morsel-kind m)))
          (cond
            ((memq kind '(person soldier))
             (if bitten?
                 ;; Upper torso held in the jaws after the lower body was bitten off and dropped!
                 (let ((col (vector-ref (outfit-palette (morsel-outfit m)) 1))
                       (k (* 0.58 tall)))
                   (put-copy! piles gore-torso-mesh
                              (append (transform (scale ax-r k) (scale ax-u k) (scale ax-f k) mid)
                                      (list (vector-ref col 0) (vector-ref col 1) (vector-ref col 2) 255))))
                 (let ((mesh (cdr (assq 'run (vector-ref person-meshes (modulo (morsel-outfit m) 6))))))
                   (put-copy! piles mesh
                              (append (transform (scale ax-r tall) (scale ax-u tall) (scale ax-f tall)
                                                 (add mid (scale ax-u (* -0.5 tall))))
                                      plain)))))
            ((eq? kind 'cow)
             (let ((k (* (if bitten? 0.55 1.0) (morsel-wide m)))
                   (col (morsel-color m)))
               (put-copy! piles (if bitten? gore-torso-mesh cow-mesh)
                          (append (transform (scale ax-r k) (scale ax-u k) (scale ax-f k) mid)
                                  (list (vector-ref col 0) (vector-ref col 1) (vector-ref col 2) 255)))))
            (else
             (let ((k (* (if bitten? 0.55 1.0) (* 0.5 tall)))
                   (col (morsel-color m)))
               (put-copy! piles gore-torso-mesh
                          (append (transform (scale ax-r k) (scale ax-u k) (scale ax-f k) mid)
                                  (list (vector-ref col 0) (vector-ref col 1) (vector-ref col 2) 255)))))))))

    ;; 4. Flying blood spray droplets
    (for-each
     (lambda (d)
       (let ((p (drop-point d))
             (r (drop-size d)))
         (when (on-screen? p (* 3.0 r))
           (let ((col (drop-color d))
                 (al (exact (round (* 245 (drop-fade d now))))))
             (when (> al 4)
               (put-copy! piles small-ball-mesh
                          (list (vector-ref p 0) (vector-ref p 1) (vector-ref p 2)
                                0 0 0 r (* 1.25 r) r
                                (vector-ref col 0) (vector-ref col 1) (vector-ref col 2) al)))))))
     (gore-drops gore))

    (for-each (lambda (pile) (km/draw-meshes (car pile) (cdr pile))) (cdr piles))))
