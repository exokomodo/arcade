;; Everything that moves: the kaiju, its rival, the army, and what they throw. Included by main.scm,
;; whose state it reads.

;; -- The kaiju ---------------------------------------------------------------------------------

(define hurt-skin '#(#(198 154 216) #(255 230 246) #(162 128 182) #(166 255 255)))
(define dead-skin '#(#(104 92 108) #(140 130 132) #(78 68 82) #(110 140 138)))

;; On a wall the body turns to stand on it. `wall-tilt` is how far it has.
(define (my-pose)
  (cond
    (flight (swim-pose))
    ((< wall-tilt 0.01) (upright-pose))
    (else
      (let* ((t wall-tilt) (up (add (scale (frame-up frame) (- 1.0 t)) (scale wall-out t)))
             (ahead (add (scale (add (scale (frame-ahead frame) (cos look)) (scale (frame-right frame) (sin look))) (- 1.0 t)) (scale wall-way t)))
             (across (cross ahead up)) (level (cross (frame-up frame) wall-out)))
        (pose-in (make-frame up (if (> (dot across across) 0.01) ahead (cross up level))) 0.0
                 (minus (scale (frame-up frame) (- feet lag)) (scale wall-out (* t (wall-gap body-h)))))))))
;; Swimming, it stretches out toward where it looks, with its belly down, and turns over sideways in a roll.
(define (swim-pose)
  (let* ((turned (turn-in-space frame 0.0 0.0 (flight-roll flight) #f)) (up (frame-up turned)) (ahead (frame-ahead turned)) (c (cos swim-lean)) (s (sin swim-lean))
         (body (cons (add (scale up c) (scale ahead s)) (minus (scale ahead c) (scale up s)))))
    (pose-in body look (minus (body-point) (scale (frame-up body) (* 0.45 body-h))))))
(define (upright-pose) (pose-in frame look (scale (frame-up frame) (- feet lag))))
(define (pose-in fr look spot)
  (let ((m (gore-morsel gore)))
    (make-pose fr (- feet lag) body-h look stride move (if move (move-progress) 0.0)
               (+ (if down-until 0.45 0.0) (* 0.16 charge) (if (eq? move 'slam) 0.08 0.0))
               (if (gauge-burning? fire) 1.0 0.0)
               (cond ((or move (gauge-burning? fire)) 0.0)
                     (m (max 0.0 (sin (* pi (morsel-progress m now)))))
                     (else (max 0.0 (sin (* pi (/ (- bite-until now) 0.2))))))
               (if (and airborne? (not wall)) 1.0 0.0) (build-skin player-build) player-build
               (if (or gliding? (and flight (stats-glide? player-stats))) 1.0 0.0) bend
               (if (riding?) (add spot (scale (frame-up fr) (* board-thin (rubble-tall (held-piece))))) spot)
               (and (not editor-open?) (hands-on))
               (if editor-open? '#(0.0 0.0 0.0 0.0) (gore-coat-vector gore)))))
(define (rival-pose)
  (let* ((dead? (eq? (rival-mood rival) 'dead)) (kind (rival-move rival)) (p (if kind (rival-progress rival) 0.0))
         (stride (rival-stride rival)))
    (make-pose (rival-frame rival) rival-feet (rival-height rival) 0.0 stride
               (case kind ((claw) (if (odd? (exact (floor stride))) 'left 'right)) ((tail launch) kind) (else #f)) p
               (cond (dead? (min 0.5 (* 1.2 (- now rival-fell))))
                     ((rival-winding? rival) (* (if (eq? kind 'stomp) 0.6 0.25) p))
                     (else 0.0))
               (if (eq? kind 'fire) (min 1.0 (/ p 0.3)) 0.0) 0.0 0.0
               (cond (dead? dead-skin)
                     ((< (- now (rival-hurt-at rival)) 0.1) hurt-skin)
                     (else (build-skin rival-build)))
               rival-build 0.0 no-bend (scale (rival-up rival) rival-feet)
               (and foe-throw (eq? rival (vector-ref foe-throw 1)) '(#(0.26 0.15 0.98) . #(-0.26 0.15 0.98)))))) ; about to throw something

;; Draws `b`. `al` is how solid it is, up to 255.
(define (draw-kaiju! b al)
  (let ((body-h (pose-size b)) (plate (vector-ref (pose-skin b) 3)))
    (for-each
     (lambda (q)
       (case (vector-length q)
         ((3) (ball! (vector-ref q 0) (* body-h (vector-ref q 1)) (vector-ref q 2) 1.0 al))
         ((4) (tri! (vector-ref q 0) (vector-ref q 1) (vector-ref q 2) plate (if (> (vector-ref q 3) 0.0) 0.9 1.1) al))
         (else (tri! (vector-ref q 0) (vector-ref q 1) (vector-ref q 2) (vector-ref q 3) 1.0 (min al (vector-ref q 4))))))
     (kaiju-parts b (if editor-open? editor-time now)))))

;; Under the body and the tail, fading as it rises.
(define (draw-kaiju-shadow! b land)
  (let* ((frame (pose-frame b)) (body-h (pose-size b)) (look (pose-look b)) (up (max 0.0 (- (pose-feet b) land)))
         (spread (/ 1.0 (+ 1.0 (/ up (* 6.0 body-h))))))
    (for-each (lambda (along radius)
                (shadow! (frame-up (frame-walk frame (sin look) (cos look) (/ (* along body-h) (planet-radius))))
                         land (* radius spread body-h) (exact (round (* 100 spread)))))
              '(0.12 -0.35 -0.65) '(0.3 0.2 0.12))))

(define (draw-puff! p)
  (let* ((age (/ (- now (vector-ref p 1)) 0.6)) (r (* (vector-ref p 2) (+ 0.5 (* 1.1 (sqrt (max 0.0 age)))))))
    (ball! (vector-ref p 0) r (vector-ref p 3) 1.1 (exact (round (* 130 (max 0.0 (- 1.0 age))))))))

;; A ring of dust around a slam, as far out as its shockwave has got.
(define (draw-wave! w)
  (let* ((out (wave-reached w now)) (share (/ out (vector-ref w 2))) (fr (level-frame (vector-ref w 0))) (r (* 0.3 height (+ 0.4 share))) (count 36)
         (alpha (exact (round (* 150 (- 1.0 share))))))
    (do ((i 0 (+ i 1))) ((= i count))
      (let* ((a (/ (* 2.0 pi i) count)) (up (frame-up (frame-walk fr (sin a) (cos a) (/ out (planet-radius))))))
        (ball! (scale up (terrain-radius world up)) (* r (+ 0.8 (* 0.3 (sin (* 5.0 i))))) dust 1.1 alpha)))))

;; A chunk that spins as it flies.
(define (draw-shard! s)
  (let ((p (shard-point s)) (turn (* (shard-spin s) (- now (shard-born s)))) (r (* 0.55 (shard-size s))) (c (shard-color s)))
    (km/draw-mesh cube-mesh (list (vector-ref p 0) (vector-ref p 1) (vector-ref p 2) turn (* 1.7 turn) (* 0.6 turn) r (* 1.1 r) (* 0.7 r))
                  (vector-ref c 0) (vector-ref c 1) (vector-ref c 2) (exact (round (* 255 (shard-fade s now)))))))

;; Lying on the ground, just high enough to show.
(define (draw-decal! d)
  (let* ((ring (decal-ring d)) (up (decal-up d)) (r (decal-radius d)) (color (decal-color (decal-kind d)))
         (alpha (exact (round (* 190 (gentle (comfort-flash-scale comfort)) (decal-fade d now)))))
         (c (add (decal-center d) (scale up (+ 0.03 (* 0.03 r))))) (corner (lambda (i) (vector-ref ring i)))
         (n (normalize (cross (minus (corner 0) (corner 4)) (minus (corner 2) (corner 6))))))
    (when (on-screen? c r)
      (call-with-values (lambda () (across (if (< (dot n up) 0.0) (scale n -1.0) n)))
        (lambda (x z)
          (draw! (if (eq? (decal-kind d) 'crack) crack-mesh (list-ref splat-meshes (modulo (exact (round (* 100.0 (decal-born d)))) (length splat-meshes))))
                 (scale x r) (scale up r) (scale z r) c color 1.0 alpha)))
      (when (eq? (decal-kind d) 'acid)
        (do ((i 0 (+ i 1))) ((= i 3))
          (let ((a (+ (decal-born d) (* 2.1 i))) (fr (make-frame up (add (corner 0) (scale c -1.0))))
                (swell (+ 0.6 (* 0.4 (comfort-shake-scale comfort) (sin (+ (* 5.0 now) (* 2.0 i)))))))
            (ball! (add c (add (scale (frame-right fr) (* 0.45 r (cos a))) (scale (frame-ahead fr) (* 0.4 r (sin a)))))
                   (* 0.13 r swell) #(196 250 128) 1.0 alpha)))))))

;; -- Drawing the army --------------------------------------------------------------------------

(define (draw-units!)
  (for-each (lambda (u)
              (when (and (not (unit-hidden? u)) (on-screen? (unit-point u) (* 2.0 (unit-size u))))
                (draw-unit-shadow! u)
                (draw-unit-warning! u)
                (case (unit-kind u)
                  ((destroyer) (draw-destroyer! u))
                  ((mech) (draw-mech! u))
                  ((hunter) (draw-walker! u '#(92 98 116) '#(38 42 54) '#(226 62 58)))
                  ((soldier) (draw-soldier! u))
                  ((police armed armored) (draw-patrol! u))
                  ((jet) (draw-jet! u))
                  ((tank) (draw-tank! u))
                  (else (draw-helicopter! u)))))
            units))
(define (unit-hidden? u) (and (unit-ground? u) (> (sunk (unit-up u)) 0.0)))

(define speck 15.0) ; smallest a unit is drawn, in pixels, and less for those as small as people and cars
(define (unit-length u) (max (unit-size u) (/ (case (unit-kind u) ((soldier) 7.0) ((police armed armored) 10.0) (else speck)) (max 1e-6 (px (project cam (unit-point u)))))))
;; Turns `x` right, `y` ahead, and `z` above a unit, in unit lengths, into a point. One in somebody's hands or in the
;; air is where `unit-posed` says: #(unit point up ahead).
(define unit-posed #f)
(define (unit-space u size)
  (let*-values (((c up ahead) (if (and unit-posed (eq? u (vector-ref unit-posed 0))) (apply values (cdr (vector->list unit-posed))) (values (unit-point u) (unit-up u) (unit-heading u)))) ((side) (values (cross ahead up))))
    (lambda (x y z) (add c (add (scale up (* z size)) (add (scale side (* x size)) (scale ahead (* y size))))))))
;; From a unit to the kaiju, as unit lengths to its right, ahead, and up.
(define (unit-aim u)
  (let ((way (normalize (minus (body-point) (unit-point u)))))
    (values (dot way (cross (unit-heading u) (unit-up u))) (dot way (unit-heading u)) (dot way (unit-up u)))))

(define steel '#(112 126 142))
(define decking '#(168 178 188))
(define (draw-destroyer! u)
  (let* ((k (unit-length u)) (at (unit-space u k)) (box! (lambda (x0 x1 y0 y1 z0 z1 taper color) (box-at! at x0 x1 y0 y1 z0 z1 taper color 1.0 255))))
    (tri! (at 0.0 -0.4 0.01) (at -0.3 -1.15 0.01) (at 0.3 -1.15 0.01) #(226 242 250) 1.0 90) ; wake
    (box! -0.11 0.11 -0.5 0.25 -0.05 0.1 1.0 steel)
    (let ((bow (at 0.0 0.62 0.12)) (keel (at 0.0 0.52 -0.05)))
      (for-each (lambda (x)
                  (quad! (at x 0.25 -0.05) keel bow (at x 0.25 0.1) steel 0.95 255))
                '(-0.11 0.11))
      (tri! (at -0.11 0.25 0.1) (at 0.11 0.25 0.1) bow decking 0.8 255))
    (box! -0.05 0.05 -0.3 -0.18 0.1 0.24 0.8 steel)
    (box! -0.08 0.08 -0.12 0.08 0.1 0.26 0.85 decking)
    (beam! (at 0.0 -0.02 0.26) (at 0.0 -0.02 0.42) (* 0.015 k) steel 0.8 255)
    (ball! (at 0.0 0.24 0.12) (* 0.055 k) decking 1.0 255)
    (call-with-values (lambda () (unit-aim u))
      (lambda (side ahead up)
        (beam! (at 0.0 0.24 0.14) (at (* 0.2 side) (+ 0.24 (* 0.2 ahead)) (+ 0.14 (* 0.2 (max 0.05 up)))) (* 0.03 k) steel 0.7 255)))))

(define armor '#(150 156 168))
(define armor-dark '#(84 90 106))
(define hazard '#(236 172 52))
(define (draw-mech! u) (draw-walker! u armor armor-dark hazard))
;; A machine on two legs: a mech, or a special hunter in its armor.
(define (draw-walker! u armor armor-dark hazard)
  (let* ((k (unit-length u)) (at (unit-space u k)) (ready (unit-windup u))
         (box! (lambda (x0 x1 y0 y1 z0 z1 taper color) (box-at! at x0 x1 y0 y1 z0 z1 taper color 1.0 255)))
         ;; Its legs keep time with the ground they cover, and one lifts for a stomp.
         (swing (* 0.14 (sin (* 9.0 (/ (meters-from (frame-up frame) (unit-up u)) (unit-size u))))))
         (lift (if (and ready (eq? (unit-attack u) 'stomp)) (* 0.22 ready) 0.0))
         (leg (lambda (x y z)
                (let ((hip (at x 0.0 0.45)) (knee (at (* 1.2 x) (+ 0.08 y) (+ 0.24 z))) (foot (at (* 1.2 x) y (+ 0.04 z))))
                  (beam! hip knee (* 0.12 k) armor-dark 1.0 255)
                  (beam! knee foot (* 0.1 k) armor 0.9 255)
                  (ball! knee (* 0.075 k) hazard 1.0 255)
                  (box! (- (* 1.2 x) 0.08) (+ (* 1.2 x) 0.08) (- y 0.08) (+ y 0.13) z (+ z 0.07) 0.8 armor-dark)))))
    (leg -0.13 swing 0.0)
    (leg 0.13 (- swing) lift)
    (box! -0.14 0.14 -0.1 0.1 0.42 0.52 1.0 armor-dark)
    (box! -0.22 0.22 -0.13 0.15 0.52 0.82 0.92 armor)
    (box! -0.08 0.08 -0.02 0.14 0.82 0.96 0.8 hazard)
    (for-each
     (lambda (x)
       (let ((muzzle (at x 0.36 0.85)))
         (box! (- x 0.09) (+ x 0.09) -0.14 0.12 0.74 0.92 0.9 armor-dark)
         (beam! (at x 0.1 0.85) muzzle (* 0.07 k) armor 0.8 255)
         ;; The cannons glow as they charge.
         (when (and ready (eq? (unit-attack u) 'salvo))
           (ball! muzzle (* 0.11 ready k) #(255 90 60) 1.2 150)
           (ball! muzzle (* 0.05 ready k) #(255 236 190) 1.2 240))))
     '(-0.32 0.32))))

;; A patch of ground lit up in warning: `edge` is a closed list of (across . ahead) from `fr`, in
;; meters, and `middle` a spot inside it. It follows the ground and floats a little above it.
(define (draw-zone! fr edge middle lift alpha rim)
  (let ((at (lambda (spot)
              (let* ((x (car spot)) (y (cdr spot)) (d (max 1e-6 (sqrt (+ (* x x) (* y y)))))
                     (up (frame-up (frame-walk fr (/ x d) (/ y d) (/ d (planet-radius))))))
                (scale up (+ lift (terrain-radius world up)))))))
    (let loop ((ps (map at edge)) (c (at middle)))
      (when (pair? (cdr ps))
        (tri! (car ps) (cadr ps) c #(255 50 40) 1.0 alpha)
        (beam! (car ps) (cadr ps) (* 0.6 lift) rim 1.1 230)
        (loop (cdr ps) c)))))
(define (zone-circle ahead radius)
  (let loop ((i 0) (out '()))
    (if (> i 24) out
        (let ((a (* i (/ pi 12.0)))) (loop (+ i 1) (cons (cons (* radius (sin a)) (+ ahead (* radius (cos a)))) out))))))

;; Red ground under whatever is about to attack. A stomp's covers the ground it will hit. Guns light up as well, with a line to the kaiju.
(define (draw-unit-warning! u)
  (when (unit-windup u)
    (when (eq? (unit-attack u) 'shot)
      (let ((k (max (unit-length u) (* 0.2 height))) (ready (unit-windup u)) (gun (unit-point u 0.35)))
        (beam! gun (body-point) (* 0.008 height) #(255 70 50) 1.2 (exact (round (+ 50 (* 140 ready))))) ; where it aims
        (ball! gun (* 0.32 ready k) #(255 90 60) 1.2 130)
        (ball! gun (* 0.15 ready k) #(255 236 190) 1.3 240)))
    (draw-zone! (make-frame (unit-up u) (unit-heading u))
                (zone-circle 0.0 (case (unit-attack u) ((stomp) (stomp-radius u)) ((swipe) (* 0.8 (+ (unit-size u) (* 0.4 height)))) (else (* 0.6 (unit-size u))))) '(0.0 . 0.0)
                (* 0.03 (unit-size u)) (exact (round (+ 40 (* 90 (unit-windup u))))) #(255 90 70))))

;; Only for those that have been hurt. One that is weak enough to eat says so.
(define (draw-unit-health! u)
  (when (and (< (unit-hp u) (unit-max-hp u)) (not (unit-hidden? u)))
    (let ((p (project cam (unit-point u (if (mech? u) 1.15 0.8)))))
      (when (seen? p)
        (let ((x (- (sx p) 50)) (y (sy p)))
          (km/rect (- x 2) (- y 2) 104 12 8 12 22 200)
          (km/rect x y (* 100.0 (/ (unit-hp u) (unit-max-hp u))) 8 255 96 64 255)
          (when (and (unit-weak? u) (graspable? (unit-size u) height)) (draw-meal-hint! (sx p) (- y 12) "WEAK: T GRAB")))))))
(define (draw-meal-hint! x y text) (ed-text-cx text x y 1.3 150 236 150))
;; Corners around what it is locked on to.
(define (draw-lock!)
  (let ((p (project cam (foe-middle target))))
    (when (seen? p)
      (let ((r (clamp (* 0.6 (foe-height target) (px p)) 14.0 140.0)))
        (for-each (lambda (i j)
                    (let ((x (+ (sx p) (* i r))) (y (+ (sy p) (* j r))) (l (* 0.4 r)))
                      (km/line x y (- x (* i l)) y 2.5 255 214 90 240)
                      (km/line x y x (- y (* j l)) 2.5 255 214 90 240)))
                  '(-1.0 1.0 -1.0 1.0) '(-1.0 -1.0 1.0 1.0))))))

(define (draw-tank! u)
  (let* ((k (unit-length u)) (at (unit-space u k)) (box! (lambda (x0 x1 y0 y1 z0 z1 taper color) (box-at! at x0 x1 y0 y1 z0 z1 taper color 1.0 255))))
    (for-each (lambda (x) (box! (- x 0.09) (+ x 0.09) -0.54 0.54 -0.05 0.2 0.94 #(52 56 44))) '(-0.29 0.29)) ; tracks
    (box! -0.27 0.27 -0.5 0.5 0.1 0.3 0.9 #(112 122 74))
    (box! -0.18 0.18 -0.24 0.2 0.3 0.45 0.8 #(140 150 92))
    (call-with-values (lambda () (unit-aim u))
      (lambda (side ahead up)
        (beam! (at 0.0 0.0 0.38) (at (* 0.7 side) (* 0.7 ahead) (+ 0.38 (* 0.7 (max 0.0 up)))) (* 0.07 k) #(80 86 58) 1.0 255)))))

;; A police car, a van of armed police, or an armored car with a gun on top. The first two have a light bar that flashes.
(define (draw-patrol! u)
  (let* ((kind (unit-kind u)) (k (unit-length u)) (at (unit-space u k)) (box! (lambda (x0 x1 y0 y1 z0 z1 taper color) (box-at! at x0 x1 y0 y1 z0 z1 taper color 1.0 255)))
         (paint (case kind ((police) '#(236 240 246)) ((armed) '#(40 52 84)) (else '#(96 104 72)))) (dark '#(28 32 42)) (glass '#(120 160 190)))
    (for-each (lambda (y) (for-each (lambda (x) (box! (- x 0.04) (+ x 0.04) (- y 0.08) (+ y 0.08) 0.0 0.15 1.0 dark)) '(-0.18 0.18))) '(-0.3 0.3)) ; wheels
    (case kind
      ((police)
       (box! -0.2 0.2 -0.5 0.5 0.06 0.19 0.96 paint)
       (box! -0.205 0.205 -0.16 0.2 0.07 0.18 1.0 dark) ; doors
       (box! -0.18 0.18 -0.32 0.18 0.19 0.31 0.8 glass))
      ((armed)
       (box! -0.2 0.2 -0.5 0.5 0.06 0.4 0.94 paint)
       (box! -0.17 0.17 0.36 0.5 0.24 0.36 1.0 glass)
       (box! -0.205 0.205 -0.5 0.5 0.17 0.21 1.0 '#(236 240 246)))
      (else
       (box! -0.21 0.21 -0.5 0.5 0.08 0.3 0.8 paint)
       (box! -0.1 0.1 -0.14 0.12 0.3 0.4 0.8 '#(120 128 92))
       (call-with-values (lambda () (unit-aim u))
         (lambda (side ahead up) (beam! (at 0.0 0.0 0.36) (at (* 0.4 side) (* 0.4 ahead) (+ 0.36 (* 0.4 (max 0.0 up)))) (* 0.04 k) dark 1.0 255)))))
    (unless (eq? kind 'armored)
      (let ((top (if (eq? kind 'police) 0.31 0.4)) (left? (or (reduced-motion-on?) (< (- (* 2.0 now) (floor (* 2.0 now))) 0.5))))
        (box! -0.15 0.0 -0.1 -0.02 top (+ top 0.05) 1.0 (if left? '#(255 70 60) '#(96 30 34)))
        (box! 0.0 0.15 -0.1 -0.02 top (+ top 0.05) 1.0 (if left? '#(28 44 110) '#(80 130 255)))))))
;; A soldier with a rocket launcher over one shoulder.
(define (draw-soldier! u)
  (let* ((k (unit-length u)) (at (unit-space u k)) (green '#(86 98 66)) (step (* 0.12 (sin (* 5.0 (meters-from (frame-up frame) (unit-up u)))))))
    (for-each (lambda (x y) (beam! (at x y 0.0) (at x 0.0 0.45) (* 0.13 k) '#(62 70 50) 1.0 255)) '(-0.08 0.08) (list step (- step)))
    (box-at! at -0.16 0.16 -0.1 0.1 0.42 0.8 0.9 green 1.0 255)
    (ball! (at 0.0 0.0 0.89) (* 0.12 k) green 1.0 255)
    (call-with-values (lambda () (unit-aim u))
      (lambda (side ahead up)
        (beam! (at (- 0.17 (* 0.25 side)) (* -0.25 ahead) (- 0.82 (* 0.25 up))) (at (+ 0.17 (* 0.4 side)) (* 0.4 ahead) (+ 0.82 (* 0.4 up))) (* 0.12 k) '#(44 50 40) 1.0 255)))))

;; -- The hunt ----------------------------------------------------------------------------------
;; Where they last saw it, as a dashed ring on the ground with a line up from it.
(define (hunt-edge up radius)
  (let ((fr (level-frame up)))
    (lambda (i) (let* ((a (* i (/ pi 16.0))) (v (frame-up (frame-walk fr (sin a) (cos a) (/ radius (planet-radius)))))) (scale v (+ (terrain-radius world v) (* 0.05 height)))))))
(define (draw-hunt!)
  (when (and (eq? 'searched (hunt-mood hunt)) (can-hide? height))
    (let* ((last (hunt-last hunt)) (edge (hunt-edge last (max 2.0 (* 0.8 height)))) (wide (max 0.12 (* 0.05 height))) (at (scale last (terrain-radius world last))))
      (do ((i 0 (+ i 2))) ((>= i 32)) (beam! (edge i) (edge (+ i 1)) wide #(255 190 70) 1.2 220))
      (beam! at (add at (scale last (max 8.0 (* 2.0 height)))) wide #(255 190 70) 1.2 160))))
(define (draw-hunt-labels!)
  (define (label! point text r g b)
    (let ((p (project cam point))) (when (seen? p) (ed-text-cx text (sx p) (- (sy p) 12.0) 1.3 r g b))))
  (when (and (eq? 'searched (hunt-mood hunt)) (can-hide? height))
    (let ((last (hunt-last hunt))) (label! (scale last (+ (terrain-radius world last) (max 2.0 height))) "LAST SEEN HERE" 255 200 90)))
  (when caller
    (let ((p (project cam (street-point (person-x caller) (person-y caller) 2.4))) (part (clamp (/ (- now called-at) call-seconds) 0.0 1.0)))
      (when (seen? p)
        (ed-text-cx "CALLING THE POLICE" (sx p) (- (sy p) 24.0) 1.2 255 226 120)
        (km/rect (- (sx p) 30.0) (- (sy p) 10.0) 60 5 8 12 22 200)
        (km/rect (- (sx p) 30.0) (- (sy p) 10.0) (* 60.0 part) 5 255 190 70 255)))))
;; Under the street, all there is to see of it is where it is and which way it goes.
(define (draw-in-sewer!)
  (let* ((up (frame-up frame)) (edge (hunt-edge up (* 0.6 height))) (fr (frame-turn frame facing)) (color #(150 236 200))
         (at (lambda (x y) (let ((v (frame-up (frame-walk fr x y (/ (* height (sqrt (+ (* x x) (* y y)))) (planet-radius)))))) (scale v (+ (terrain-radius world v) (* 0.06 height)))))))
    (do ((i 0 (+ i 1))) ((= i 32)) (beam! (edge i) (edge (+ i 1)) (* 0.05 height) color 1.2 230))
    (tri! (at 0.0 0.45) (at -0.25 -0.25) (at 0.25 -0.25) color 1.2 230)))

(define (draw-unit-shadow! u)
  (when (or (mech? u) (not (unit-ground? u)))
    (shadow! (unit-up u) (terrain-radius world (unit-up u)) (* 0.32 (unit-size u)) 90)))

(define (draw-jet! u)
  (let* ((at (unit-space u (unit-length u))) (light '#(196 204 216)) (nose (at 0.0 0.6 0.0)) (tail (at 0.0 -0.45 0.05)) (top (at 0.0 -0.1 0.1)))
    (for-each (lambda (x)
                (tri! (at 0.0 0.25 0.02) (at x -0.4 0.0) (at 0.0 -0.35 0.02) light 0.85 255) ; wing
                (tri! nose (at (* 0.18 x) -0.1 0.0) top light 1.0 255)
                (tri! (at (* 0.18 x) -0.1 0.0) tail top light 0.9 255)
                (tri! nose (at (* 0.18 x) -0.1 0.0) (at 0.0 -0.1 -0.05) light 0.7 255)
                (tri! (at (* 0.18 x) -0.1 0.0) tail (at 0.0 -0.1 -0.05) light 0.7 255))
              '(-0.42 0.42))
    (tri! (at 0.0 -0.2 0.05) (at 0.0 -0.5 0.24) (at 0.0 -0.45 0.04) light 0.95 255)))
(define (draw-helicopter! u)
  (let* ((k (unit-length u)) (at (unit-space u k)) (a (* 31.0 now)) (x (* 0.5 (cos a))) (y (* 0.5 (sin a))) (green '#(92 110 98)))
    (beam! (at 0.0 0.0 0.02) (at 0.0 -0.6 0.08) (* 0.08 k) green 0.9 255)
    (tri! (at 0.0 -0.52 0.06) (at 0.0 -0.66 0.22) (at 0.0 -0.64 0.06) green 1.0 255)
    (ball! (at 0.0 0.0 0.0) (* 0.17 k) green 1.0 255)
    (ball! (at 0.0 0.12 0.0) (* 0.13 k) #(150 190 206) 1.0 255)
    (beam! (at 0.0 0.0 0.1) (at 0.0 0.0 0.24) (* 0.04 k) green 0.8 255)
    (beam! (at (- x) (- y) 0.24) (at x y 0.24) (* 0.035 k) #(30 34 38) 1.0 255)
    (beam! (at y (- x) 0.24) (at (- y) x 0.24) (* 0.035 k) #(30 34 38) 1.0 255)))

(define (draw-shell! s)
  (let* ((p (vector-ref s 0)) (px (max 1e-6 (px (project cam p)))) (r (max (/ 3.0 px) (* 0.022 height))))
    (beam! p (add p (scale (vector-ref s 1) -0.05)) (* 1.4 r) #(255 170 70) 1.2 170)
    (ball! p r #(255 240 190) 1.3 255)))

;; A marker at the edge of the screen for something at `point` that's out of view. Each kind has its
;; own shape and label, so color is never the only difference.
(define (draw-warning! kind point size hidden? r g b)
  (let* ((p (project cam point)) (w (km/width)) (h (- (km/height) 30)))
    (unless (and (not hidden?) (seen? p) (< 0 (sx p) w) (< 0 (sy p) h))
      (let* ((from (if flight (minus point (body-point)) point)) (x (dot from (frame-right frame))) (y (- (dot from (if flight (frame-up frame) (frame-ahead frame)))))
             (len (max 1e-9 (sqrt (+ (* x x) (* y y))))) (x (/ x len)) (y (/ y len))
             (k (min (/ (- (/ w 2.0) 26.0) (max 1e-6 (abs x))) (/ (- (/ h 2.0) 26.0) (max 1e-6 (abs y)))))
             (cx (+ (/ w 2.0) (* k x))) (cy (+ (/ h 2.0) (* k y))))
        ;; Corners are (outward, sideways) from the marker's center, in sizes.
        (define (tri! o1 s1 o2 s2 o3 s3)
          (define (at-x out side) (+ cx (* size (- (* out x) (* side y)))))
          (define (at-y out side) (+ cy (* size (+ (* out y) (* side x)))))
          (km/triangle (at-x o1 s1) (at-y o1 s1) (at-x o2 s2) (at-y o2 s2) (at-x o3 s3) (at-y o3 s3) r g b 230))
        (define (both! o1 s1 o2 s2 o3 s3) ; mirrored
          (tri! o1 s1 o2 s2 o3 s3)
          (tri! o1 (- s1) o2 (- s2) o3 (- s3)))
        (case kind
          ((army police) (both! 1.6 0.0 -0.8 1.1 0.1 0.0)) ; chevron
          ((rival) ; horned diamond
           (both! 0.9 0.0 -1.1 0.0 -0.1 0.9)
           (both! 1.6 0.95 -0.1 0.9 0.5 0.35))
          ((destination) ; ringed planet
           (km/circle cx cy (* 0.6 size) r g b 230)
           (km/circle-lines cx cy (* 1.1 size) 2.5 r g b 230))
          (else ; four-point star
           (both! 1.6 0.0 0.0 0.35 -1.6 0.0)
           (both! 0.0 1.4 0.35 0.0 -0.35 0.0)))
        (let ((inward (+ size 28.0)))
          (ed-text-cx (case kind ((army) "ARMY") ((police) "POLICE") ((rival) "RIVAL") ((destination) "GOAL") ((mission) "MISSION") ((devour) "DEVOUR") (else "SPACE"))
                      (- cx (* inward x)) (- cy (* inward y) 4.0) 1.0 r g b))))))

;; -- Drawing the rival -------------------------------------------------------------------------

(define (rival-point z) (scale (rival-up rival) (+ rival-feet (* z (rival-height rival)))))
;; How far past the horizon its feet are, in radians. Negative is in view.
(define (rival-sunk) (sunk (rival-up rival)))
(define (sunk up)
  (let ((eye (camera-eye cam)))
    (- (acos (clamp (/ (dot eye up) eye-radius) -1.0 1.0)) (acos (min 1.0 (/ (sea-radius) eye-radius))))))
(define (rival-hidden?) (> (rival-sunk) (* 0.7 (acos (/ (sea-radius) (+ (sea-radius) (rival-height rival)))))))

;; Outlines on the ground, for warnings and the dev menu. `at` projects a point `x` to the right of and `y`
;; ahead of a frame, in units of `h` meters, at radius `r`.
(define (ground-at fr r h)
  (lambda (x y)
    (let ((d (max 1e-6 (sqrt (+ (* x x) (* y y))))))
      (project cam (scale (frame-up (frame-walk fr (/ x d) (/ y d) (/ (* d h) r))) r)))))
(define (ring-outline at y radius sides)
  (let loop ((i 0) (out '()))
    (if (> i sides) out
        (let ((a (* i (/ (* 2.0 pi) sides)))) (loop (+ i 1) (cons (at (* radius (sin a)) (+ y (* radius (cos a)))) out))))))
;; The sides of the cone in `in-flames-scaled?`.
(define (flame-outline at len-m wid-m)
  (let ((side (lambda (way y) (at (* way wid-m (+ 0.12 (* 0.3 (- y 0.4)))) y)))
        (far (* 2.0 len-m)) (tip-x (* 0.32 len-m wid-m)) (tip-y (* 2.3 len-m)))
    (list (side -1.0 0.4) (side -1.0 far) (at (- tip-x) tip-y) (at 0.0 (* (flame-length) len-m))
          (at tip-x tip-y) (side 1.0 far) (side 1.0 0.4) (side -1.0 0.4))))

;; The ground an attack is about to hit lights up during the warning.
(define (draw-danger!)
  (when (and rival (rival-winding? rival) (< (rival-sunk) 0.0))
    (let*-values (((ahead-of arm-reach) (rival-spot (rival-move rival)))) (let* ((h (rival-height rival)) (kind (rival-move rival)) (ready (/ (rival-progress rival) 0.3))
           (len-m (stats-breath-length rival-stats)) (wid-m (stats-breath-width rival-stats))
           (spot (lambda (x y) (cons (* h x) (* h y)))))
      (draw-zone! (rival-frame rival)
                  (case kind
                    ((claw launch) (zone-circle (* h ahead-of) (* h arm-reach)))
                    ((tail) (zone-circle 0.0 (* h (tail-reach))))
                    ((stomp) (zone-circle 0.0 (* h stomp-reach)))
                    (else (flame-outline spot len-m wid-m)))
                  (spot 0.0 (case kind ((claw launch) ahead-of) ((tail stomp) 0.0) (else (* 1.3 len-m))))
                  (* 0.03 h) (exact (round (+ 50 (* 110 ready)))) #(255 130 90))))))

(define (draw-rival-health!)
  (let ((p (project cam (rival-point 1.1))))
    (when (and (seen? p) (rival-standing?) (or (eq? (rival-mood rival) 'fight) (< (rival-health rival) 100.0)))
      (let ((x (- (sx p) 70)) (y (sy p)))
        (km/text (string-append "RIVAL " (meters-text (rival-height rival))) x (- y 20) 1.5 226 180 250)
        (km/rect (- x 2) (- y 2) 144 14 8 12 22 200)
        (km/rect x y (* 1.4 (rival-health rival)) 10 196 96 232 255)
        (when (weak-rival? (rival-health rival)) (draw-meal-hint! (sx p) (- y 32) "WEAK: T DEVOUR"))))))

;; The name of a ruler or the boss, on screen for as long as the fight lasts.
(define (draw-nameplate!)
  (when (and (rival-apex rival) (eq? (rival-mood rival) 'fight))
    (let* ((boss? (rival-boss? rival)) (x 396) (y 50) (w 330))
      (km/rect x y w 46 8 12 22 200)
      (km/rect-lines x y w 46 (if boss? 2.0 1.2) (if boss? 255 196) (if boss? 196 96) (if boss? 90 232) 230)
      (km/text (apex-name (rival-apex rival)) (+ x 12) (+ y 9) 1.5 255 226 250)
      (when boss? (km/text (string-append "PHASE " (whole (rival-phase rival))) (+ x w -72) (+ y 11) 1.2 255 170 90))
      (km/rect (+ x 12) (+ y 28) (- w 24) 10 40 44 58 255)
      (km/rect (+ x 12) (+ y 28) (* 0.01 (- w 24) (rival-health rival)) 10 (if boss? 232 196) (if boss? 72 96) (if boss? 96 232) 255))))

;; Streaks that follow the claws, or the tail's tip.
(define (draw-slashes! b)
  (define move (pose-move b))
  (define frame (pose-frame b))
  (define body-h (pose-size b))
  (when (and move (not (eq? move 'slam)))
    (let* ((p (pose-progress b)) (look (pose-look b)) (tail? (eq? move 'tail)) (way (if (memq move '(left launch)) -1.0 1.0)) (upright? (memq move '(smash launch)))
           (alpha (exact (round (* 230 (max 0.0 (sin (* pi (min 1.0 (* 1.1 p)))))))))
           (at (lambda (angle radius)
                 (let ((a (if upright? look (+ look angle))) (radius (if upright? (* radius (cos angle)) radius)) (rise (if upright? (* 1.2 radius (sin angle)) 0.0)))
                   (add (add (pose-spot b) (scale (frame-up frame) (* (+ (if flight 0.45 0.3) rise) body-h)))
                        (scale (add (scale (frame-ahead frame) (cos a)) (scale (frame-right frame) (sin a))) (* radius body-h))))))
           (from (if tail? (+ pi (* 2.0 pi (max 0.0 (- p 0.45)))) (* way (- 0.85 (* 1.7 (max 0.0 (- p 0.5)))))))
           (to (if tail? (+ pi (* 2.0 pi p)) (* way (- 0.85 (* 1.7 p))))))
      (for-each
       (lambda (radius)
         (do ((i 0 (+ i 1))) ((= i 8))
           (beam! (at (+ from (* (/ i 8.0) (- to from))) radius) (at (+ from (* (/ (+ i 1) 8.0) (- to from))) radius)
                  (* 0.018 body-h (/ (+ i 2) 5.0)) #(255 244 214) 1.2 alpha)))
       (map (lambda (r) (* r (case (build-claws (pose-build b)) ((scythe) 1.25) ((whip) (if tail? 1.5 1.7)) (else 1.0)))) (if tail? '(0.72 0.8) '(0.84 0.95 1.06)))))))

(define (draw-flame! f)
  (let* ((age (- (if editor-open? editor-time now) (vector-ref f 2))) (p (/ age flame-seconds))
         (cols (breath-colors (if (>= (vector-length f) 5) (vector-ref f 4) 'fire))))
    (when (< p 1.0)
      (let ((at (add (vector-ref f 0) (scale (vector-ref f 1) age))) (r (* (vector-ref f 3) (+ 0.04 (* 0.2 p)))))
        (cond ((< p 0.3) (ball! at r (vector-ref cols 0) 1.25 220))
              ((< p 0.65) (ball! at r (vector-ref cols 1) 1.25 160))
              (else (ball! at r (vector-ref cols 2) 1.25 (exact (round (* 330 (- 1.0 p)))))))))))
