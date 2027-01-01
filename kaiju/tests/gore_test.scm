;; Rules for blood, body pieces, stains, footprints, and scaling with crowd size.
(import (scheme base) (scheme inexact) (check) (kaiju sphere) (kaiju crowd) (kaiju tuning) (kaiju gore))

(reset-tuning!)
(use-planet-radius! 10000.0)

(define (const-rand lo hi) (* 0.5 (+ lo hi)))
(define up #(0.0 1.0 0.0))
(define east #(1.0 0.0 0.0))
(define north #(0.0 0.0 1.0))
(define ground (planet-radius))
(define spot (scale up ground))
(define (no-wall pt r) #f)
(define (never-seen x) #f)
(define (always-seen x) #t)

;; -- Living things vs vehicles and machines ---------------------------------------------------
(for-each (lambda (k) (check-true (symbol->string k) (living-unit? k))) '(soldier hunter))
(for-each (lambda (k) (check-false (symbol->string k) (living-unit? k)))
          '(police armed armored tank helicopter jet destroyer mech))
(for-each (lambda (k) (check-true (symbol->string k) (living-thing? k))) '(cow beast))
(for-each (lambda (k) (check-false (symbol->string k) (living-thing? k)))
          '(building tree rock car dome spire crystal lamp bin rubble))
(for-each (lambda (k) (check-true (symbol->string k) (living-kind? k)))
          '(person cow beast soldier hunter rival space-kaiju horror))
(for-each (lambda (k) (check-false (symbol->string k) (living-kind? k)))
          '(car van bus tram tank mech building rock))

;; -- Scaling with the crowd -------------------------------------------------------------------
(check-equal "whole bodies and pieces at 1.8 m" 'full (gore-detail 1.7 1.8))
(check-equal "whole bodies and pieces at 3 m" 'full (gore-detail 1.7 3.0))
(check-equal "red smears once people are dots at 30 m" 'smear (gore-detail 1.7 30.0))
(check-equal "only stains once people are lights" 'stain (gore-detail 1.7 150.0))
(check-equal "a giant beast or hunter still breaks into pieces" 'full (gore-detail 33.0 30.0))

;; -- Eviction: oldest out of view first, then oldest in view ----------------------------------
(let* ((items '(5 4 3 2 1)) ; newest (5) first, oldest (1) last
       ;; 1 and 2 are in view; 3 and 4 are out of view; 5 is in view.
       (seen? (lambda (x) (memv x '(1 2 5)))))
  (check-equal "drops oldest out-of-view first" '(5 2 1) (trim-pool items 3 seen?))
  (check-equal "then oldest in-view when needed" '(5 2) (trim-pool items 2 seen?))
  (check-equal "oldest goes first when all in view" '(5 4 3) (trim-pool items 3 always-seen))
  (check-equal "oldest goes first when none in view" '(5 4 3) (trim-pool items 3 never-seen)))

;; -- Feet / crushing: flat on the ground, never launched upward -------------------------------
(let ((g (make-gore)))
  (gore-crush! g spot up north 1.7 0 'person 3.0 no-wall 0.0 const-rand never-seen)
  (check-true "crush sprays blood" (> (length (gore-drops g)) 0))
  (check-true "crush leaves a ground stain" (> (length (gore-stains g)) 0))
  (check-equal "crush launches no flying bodies" '() (gore-flyers g))
  (check-true "crush leaves crushed body pieces on the ground"
              (and (pair? (gore-remains g))
                   (eq? 'crushed (remain-kind (car (reverse (gore-remains g))))))))

;; -- Claws: tear bodies apart into flying pieces that fall and lie in the street --------------
(let ((g (make-gore)))
  (gore-claw! g spot up north 1.7 2 'person 1.8 ground no-wall 0.0 const-rand never-seen)
  (check-true "claws get bloody" (> (gore-claws g) 0.5))
  (check-true "claws spray blood" (> (length (gore-drops g)) 0))
  (check-true "claws stain the street" (> (length (gore-stains g)) 0))
  (check-true "claws tear off flying body pieces" (>= (length (gore-flyers g)) 3))
  (do ((i 0 (+ i 1))) ((= i 120))
    (gore-step! g (* (+ i 1) (/ 1.0 60.0)) (/ 1.0 60.0) (lambda (u) ground) no-wall always-seen const-rand never-seen))
  (check-equal "pieces finish falling" '() (gore-flyers g))
  (check-true "and lie in the street" (>= (length (gore-remains g)) 3)))

;; -- Eating: visibly in claw/jaws, coats both, sprays blood, and drops pieces -----------------
(let ((g (make-gore)))
  (gore-start-bite! g 'person 'victim 1 #(180 60 50) 0.5 1.7 0.35 3.0 0.0)
  (check-true "morsel is active" (and (gore-morsel g) #t))
  (let ((p0 (morsel-pose-place (gore-morsel g) 0.0))
        (p1 (morsel-pose-place (gore-morsel g) 0.5)))
    (check-true "travels from claw height up toward jaws" (< (vector-ref (car p0) 2) (vector-ref (car p1) 2)))
    (check-true "claw hand target stays on the morsel" (pair? (cdr p0))))
  (let ((jaws (add (scale up (+ ground 2.2)) (scale north 1.8))))
    (do ((i 1 (+ i 1))) ((> i 25))
      (gore-step-bite! g jaws up north #(0.0 0.0 0.0) ground (* i 0.02) const-rand never-seen))
    (check-false "morsel finishes being swallowed" (gore-morsel g))
    (check-true "claws and jaws are bloody" (and (> (gore-claws g) 0.5) (> (gore-jaws g) 0.5)))
    (check-true "bite sprayed blood" (> (length (gore-drops g)) 0))
    (check-true "bite dropped pieces from the jaws"
                (> (+ (length (gore-flyers g)) (length (gore-remains g))) 0))))

;; -- Knocked away / launched: tumbles under gravity, breaks on wall or ground -----------------
(let ((g (make-gore)))
  (gore-launch! g (scale up (+ ground 0.2)) (add (scale north 12.0) (scale up 10.0)) up 1.7 0 'person 3.0 0.0 const-rand never-seen)
  (check-equal "one tumbling body in flight" '(body) (map flyer-kind (gore-flyers g)))
  (let ((top 0.0))
    (do ((i 1 (+ i 1))) ((> i 180))
      (when (pair? (gore-flyers g))
        (let ((p (flyer-point (car (gore-flyers g)))))
          (set! top (max top (- (sqrt (dot p p)) ground)))))
      (gore-step! g (* i (/ 1.0 60.0)) (/ 1.0 60.0) (lambda (u) ground) no-wall always-seen const-rand never-seen))
    (check-true "rose into an arc under gravity" (> top 2.0))
    (check-equal "landed" '() (gore-flyers g))
    (check-true "broke on the ground and stayed there"
                (and (pair? (gore-remains g)) (pair? (gore-stains g))))))

;; Hitting a wall mid-flight leaves a wall stain and drops broken pieces to the base.
(let* ((g (make-gore))
       (wall-at (lambda (pt radius)
                  ;; A wall 3 m north facing south (-north), 12 m high.
                  (and (> (vector-ref pt 2) 3.0)
                       (vector (add pt (scale north (- 3.0 (vector-ref pt 2))))
                               #(0.0 0.0 -1.0)
                               'wall-anchor)))))
  (gore-launch! g (scale up (+ ground 1.5)) (add (scale north 18.0) (scale up 4.0)) up 1.7 1 'person 3.0 0.0 const-rand never-seen)
  (do ((i 1 (+ i 1))) ((> i 120))
    (gore-step! g (* i (/ 1.0 60.0)) (/ 1.0 60.0) (lambda (u) ground) wall-at (lambda (a) #t) const-rand never-seen))
  (check-true "left a stain on the wall"
              (let loop ((ss (gore-stains g)))
                (and (pair? ss) (or (eq? 'wall (stain-surface (car ss))) (loop (cdr ss))))))
  (check-true "broken body pieces fell and stayed" (pair? (gore-remains g))))

;; If the wall's building is later demolished, the wall stain does not float in thin air.
(let* ((g (make-gore))
       (standing? #t)
       (wall-at (lambda (pt radius) (vector pt #(0.0 0.0 -1.0) 'bldg))))
  (gore-impact! g (scale up (+ ground 4.0)) (scale north 15.0) #(0.0 0.0 -1.0) 'wall 'bldg 1.7 0 'person 3.0 ground 0.0 const-rand never-seen)
  (check-true "wall stain present while wall stands"
              (pair? (gore-stains g)))
  (set! standing? #f)
  (gore-step! g 0.1 0.1 (lambda (u) ground) no-wall (lambda (a) standing?) const-rand never-seen)
  (check-false "wall stain cleared when building falls"
               (let loop ((ss (gore-stains g)))
                 (and (pair? ss) (or (eq? 'wall (stain-surface (car ss))) (loop (cdr ss)))))))

;; -- Breath: four distinct ways to die --------------------------------------------------------
(define (breath-outcome element)
  (let ((g (make-gore)))
    (gore-breath! g element spot up north 1.7 0 'person 3.0 ground no-wall 0.0 const-rand never-seen)
    (do ((i 1 (+ i 1))) ((> i 90))
      (gore-step! g (* i (/ 1.0 60.0)) (/ 1.0 60.0) (lambda (u) ground) no-wall always-seen const-rand never-seen))
    (list (stain-kind (car (reverse (gore-stains g))))
          (map remain-kind (gore-remains g)))))

(let ((fire-res (breath-outcome 'fire))
      (frost-res (breath-outcome 'frost))
      (acid-res (breath-outcome 'acid))
      (plasma-res (breath-outcome 'plasma)))
  (check-equal "fire burns" 'burn (car fire-res))
  (check-true "burned body stays" (memq 'burned (cadr fire-res)))
  (check-equal "frost freezes" 'frost (car frost-res))
  (check-true "and shatters into frozen chunks" (memq 'frozen-chunk (cadr frost-res)))
  (check-equal "acid melts" 'acid (car acid-res))
  (check-true "into melted remains" (memq 'melted (cadr acid-res)))
  (check-equal "plasma bursts" 'burst (car plasma-res))
  (check-true "into scattered pieces" (pair? (cadr plasma-res))))

;; -- Footprints and blood wearing off ---------------------------------------------------------
(let ((g (make-gore)))
  (gore-coat! g 'feet 1.0)
  (check-true "both feet bloody" (and (> (gore-left-foot g) 0.9) (> (gore-right-foot g) 0.9)))
  (gore-foot-step! g 'left spot up north 0.5 0.0 const-rand never-seen)
  (gore-foot-step! g 'right spot up north 0.5 0.2 const-rand never-seen)
  (check-equal "leaves footprints" 2 (length (gore-footprints g)))
  (check-true "stepping wears blood off" (< (gore-left-foot g) 1.0))
  (gore-step! g 200.0 200.0 (lambda (u) ground) no-wall always-seen const-rand never-seen)
  (check-equal "blood wears off completely over minutes" '(0.0 0.0 0.0 0.0)
               (list (gore-claws g) (gore-jaws g) (gore-left-foot g) (gore-right-foot g))))

;; -- Scaling at 30 m (smears) and 150 m (stains only) -----------------------------------------
(let ((g30 (make-gore)) (g150 (make-gore)))
  (gore-claw! g30 spot up north 1.7 0 'person 30.0 ground no-wall 0.0 const-rand never-seen)
  (check-true "at 30 m, red smears instead of limbs"
              (and (null? (gore-flyers g30))
                   (pair? (gore-remains g30))
                   (eq? 'smear (remain-kind (car (gore-remains g30))))))
  (gore-claw! g150 spot up north 1.7 0 'person 150.0 ground no-wall 0.0 const-rand never-seen)
  (check-equal "at 150 m, nothing finer than stains" '(() ())
               (list (gore-flyers g150) (gore-remains g150)))
  (check-true "but stains are still left" (pair? (gore-stains g150))))

;; -- Tuning: amount and duration, plus caps ---------------------------------------------------
(tune! 'blood-amount 0.0)
(let ((g (make-gore)))
  (gore-crush! g spot up north 1.7 0 'person 3.0 no-wall 0.0 const-rand never-seen)
  (check-equal "blood-amount 0 suppresses blood drops and stains" '(() () 0.0)
               (list (gore-drops g) (gore-stains g) (gore-left-foot g))))
(tune! 'blood-amount 1.0)
(tune! 'blood-seconds 30.0)
(let ((g (make-gore)))
  (gore-crush! g spot up north 1.7 0 'person 3.0 no-wall 0.0 const-rand never-seen)
  (gore-step! g 20.0 0.1 (lambda (u) ground) no-wall always-seen const-rand never-seen)
  (check-true "stains last while within blood-seconds" (pair? (gore-stains g)))
  (gore-step! g 40.0 0.1 (lambda (u) ground) no-wall always-seen const-rand never-seen)
  (check-equal "stains expire past blood-seconds" '() (gore-stains g)))
(reset-tuning!)

(let ((g (make-gore)))
  (do ((i 0 (+ i 1))) ((= i 300))
    (gore-claw! g spot up north 1.7 (modulo i 6) 'person 3.0 ground no-wall (* 0.01 i) const-rand never-seen))
  (check-true "drops capped" (<= (length (gore-drops g)) max-blood-drops))
  (check-true "stains capped" (<= (length (gore-stains g)) max-blood-stains))
  (check-true "flyers capped" (<= (length (gore-flyers g)) max-gore-flyers))
  (do ((i 0 (+ i 1))) ((= i 120))
    (gore-step! g (+ 4.0 (* i (/ 1.0 60.0))) (/ 1.0 60.0) (lambda (u) ground) no-wall always-seen const-rand never-seen))
  (check-true "remains capped" (<= (length (gore-remains g)) max-gore-remains))
  (clear-gore! g)
  (check-equal "clear-gore! empties everything" '(() () () () () 0.0 0.0 0.0 0.0 #f)
               (list (gore-drops g) (gore-stains g) (gore-footprints g) (gore-flyers g) (gore-remains g)
                     (gore-claws g) (gore-jaws g) (gore-left-foot g) (gore-right-foot g) (gore-morsel g))))

(check-done)
