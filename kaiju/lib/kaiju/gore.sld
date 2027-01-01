;; Blood spray, ground and wall stains, bloody claws/jaws/feet and footprints, tumbling bodies,
;; and severed pieces. Kept in its own pools so it never evicts breath marks, cracks, or rubble.
(define-library (kaiju gore)
  (export max-blood-drops max-blood-stains max-footprints max-gore-flyers max-gore-remains
          living-unit? living-thing? living-kind? gore-detail trim-pool outfit-palette
          make-gore gore? clear-gore!
          gore-drops gore-stains gore-footprints gore-flyers gore-remains
          gore-claws gore-jaws gore-left-foot gore-right-foot gore-morsel gore-coat-vector
          drop-point drop-velocity drop-born drop-life drop-size drop-color drop-fade
          stain-kind stain-surface stain-point stain-normal stain-heading stain-radius stain-born stain-life stain-color stain-anchor stain-matrix stain-fade
          footprint-point footprint-normal footprint-heading footprint-side footprint-size footprint-born footprint-life footprint-strength footprint-matrix footprint-fade
          flyer-kind flyer-point flyer-velocity flyer-spin flyer-turn flyer-size flyer-outfit flyer-color flyer-born
          remain-kind remain-point remain-normal remain-heading remain-size remain-outfit remain-color remain-born remain-life remain-matrix remain-fade
          morsel-kind morsel-cargo morsel-outfit morsel-color morsel-wide morsel-long morsel-tall morsel-progress morsel-pose-place
          gore-coat! gore-wash! gore-foot-step!
          gore-crush! gore-claw! gore-start-bite! gore-step-bite!
          gore-launch! gore-impact! gore-breath! gore-bleed!
          gore-shift! gore-step!)
  (import (scheme base) (scheme inexact) (kaiju sphere) (kaiju grab) (kaiju crowd) (kaiju tuning) (kaiju math_util))
  (begin
    ;; -- Separate caps -------------------------------------------------------------------------
    (define max-blood-drops 128)
    (define max-blood-stains 180)
    (define max-footprints 72)
    (define max-gore-flyers 64)
    (define max-gore-remains 128)

    ;; -- Who bleeds and dies with gore ---------------------------------------------------------
    (define (living-unit? kind) (and (memq kind '(soldier hunter)) #t))
    (define (living-thing? kind) (and (memq kind '(cow beast)) #t))
    (define (living-kind? kind)
      (and (memq kind '(person cow beast soldier hunter rival space-kaiju horror)) #t))

    ;; Scales with the crowd, while creatures large next to the kaiju (hunters, giant beasts, rivals)
    ;; still break into full pieces.
    (define (gore-detail creature-size kaiju-height)
      (let ((form (crowd-form kaiju-height)))
        (cond ((or (eq? form 'people) (>= creature-size (* 0.08 kaiju-height))) 'full)
              ((eq? form 'dots) 'smear)
              (else 'stain))))

    ;; `items` is newest first. Drops the oldest out-of-view items first, then the oldest in-view ones.
    (define (trim-pool items cap seen?)
      (let ((n (length items)))
        (if (<= n cap)
            items
            (let* ((drop-total (- n cap))
                   ;; First pass from oldest to newest: drop out-of-view items.
                   (pass1
                    (let loop ((xs (reverse items)) (left drop-total) (kept '()))
                      (cond ((null? xs) (cons left kept)) ; `kept` is newest-first!
                            ((and (> left 0) (not (seen? (car xs))))
                             (loop (cdr xs) (- left 1) kept))
                            (else (loop (cdr xs) left (cons (car xs) kept))))))
                   (still (car pass1))
                   (after1 (cdr pass1)))
              (if (<= still 0)
                  after1
                  ;; Second pass from oldest to newest: drop remaining oldest even if in view.
                  (let loop ((xs (reverse after1)) (left still) (kept '()))
                    (cond ((null? xs) kept)
                          ((> left 0) (loop (cdr xs) (- left 1) kept))
                          (else (loop (cdr xs) 0 (cons (car xs) kept))))))))))

    ;; Batches out-of-view eviction so full pools scan at most once per `cap/8` additions,
    ;; while strictly keeping `(<= (length pool) cap)`.
    (define (trim-pool-batch items cap seen?)
      (if (<= (length items) cap)
          items
          (trim-pool items (max 1 (- cap (max 1 (quotient cap 8)))) seen?)))

    (define (take-at-most xs n)
      (if (or (<= n 0) (null? xs)) '() (cons (car xs) (take-at-most (cdr xs) (- n 1)))))

    (define (keep ok? xs)
      (let loop ((xs xs) (out '()))
        (cond ((null? xs) (reverse out))
              ((ok? (car xs)) (loop (cdr xs) (cons (car xs) out)))
              (else (loop (cdr xs) out)))))

    (define (vec-minus a b) (add a (scale b -1.0)))
    (define (vec-len v) (sqrt (dot v v)))
    (define (safe-norm v fallback)
      (let ((d (dot v v))) (if (> d 1e-12) (scale v (/ 1.0 (sqrt d))) fallback)))
    (define (tangent-axes up)
      (let* ((ref (if (< (abs (vector-ref up 1)) 0.9) #(0.0 1.0 0.0) #(1.0 0.0 0.0)))
             (a (normalize (cross up ref))))
        (values a (cross a up))))
    (define (tangent-heading up way)
      (let ((flat (vec-minus way (scale up (dot way up)))))
        (if (> (dot flat flat) 1e-10)
            (normalize flat)
            (call-with-values (lambda () (tangent-axes up)) (lambda (a b) a)))))
    (define (mat12 a b c p)
      (list (vector-ref a 0) (vector-ref b 0) (vector-ref c 0) (vector-ref p 0)
            (vector-ref a 1) (vector-ref b 1) (vector-ref c 1) (vector-ref p 1)
            (vector-ref a 2) (vector-ref b 2) (vector-ref c 2) (vector-ref p 2)))

    ;; -- Colors & outfits ----------------------------------------------------------------------
    ;; Matches render/crowd.scm's six outfits, plus soldier (6), hunter (7), and animal (8):
    ;; #(skin coat trousers).
    (define palettes
      '#(#(#(226 184 154) #(178 62 54) #(52 58 84))
         #(#(142 98 70)   #(232 206 92) #(70 74 82))
         #(#(238 202 176) #(74 122 168) #(196 184 160))
         #(#(104 70 52)   #(236 236 230) #(56 72 104))
         #(#(210 164 126) #(92 138 98) #(60 54 52))
         #(#(232 192 164) #(108 84 132) #(44 46 54))
         #(#(198 158 128) #(86 98 66) #(62 70 50))
         #(#(168 128 116) #(92 98 116) #(38 42 54))
         #(#(196 176 156) #(176 152 132) #(138 116 98))))
    (define (outfit-palette idx)
      (vector-ref palettes (modulo (max 0 (if (exact-integer? idx) idx 0)) (vector-length palettes))))

    (define arterial '#(156 18 24))
    (define venous   '#(112 12 18))
    (define clot-red '#(84 10 14))
    (define burn-red '#(58 18 16))
    (define frost-red '#(122 36 58))
    (define acid-red '#(116 32 22))
    (define burst-red '#(166 16 24))

    (define (pick-blood-color rand)
      (let ((r (rand 0.0 1.0)))
        (cond ((< r 0.45) arterial)
              ((< r 0.82) venous)
              (else clot-red))))

    (define (stain-color-for kind rand)
      (case kind
        ((burn) burn-red)
        ((frost) frost-red)
        ((acid) acid-red)
        ((burst) burst-red)
        (else (if (< (rand 0.0 1.0) 0.55) venous clot-red))))

    ;; -- Records -------------------------------------------------------------------------------
    (define-record-type <blood-drop>
      (make-drop point velocity born life size color floor stain? rate)
      drop?
      (point drop-point)
      (velocity drop-velocity)
      (born drop-born)
      (life drop-life)
      (size drop-size)
      (color drop-color)
      (floor drop-floor)   ; radius on planet, or #f in space
      (stain? drop-stain?) ; leaves a splatter stain where it lands
      (rate drop-rate))

    (define-record-type <blood-stain>
      (make-stain kind surface point normal heading radius born life color anchor matrix)
      stain?
      (kind stain-kind)       ; blood, burn, frost, acid, or burst
      (surface stain-surface) ; ground or wall
      (point stain-point)
      (normal stain-normal)
      (heading stain-heading)
      (radius stain-radius)
      (born stain-born)
      (life stain-life)
      (color stain-color)
      (anchor stain-anchor)   ; #f on ground, or wall anchor
      (matrix stain-matrix))

    (define-record-type <footprint>
      (make-footprint point normal heading side size born life strength matrix)
      footprint?
      (point footprint-point)
      (normal footprint-normal)
      (heading footprint-heading)
      (side footprint-side) ; left or right
      (size footprint-size)
      (born footprint-born)
      (life footprint-life)
      (strength footprint-strength)
      (matrix footprint-matrix))

    (define-record-type <gore-flyer>
      (make-flyer kind point velocity spin turn size outfit color born rate floor)
      flyer?
      (kind flyer-kind) ; body, torso, limb, head, chunk, frozen-chunk, smear-drop
      (point flyer-point)
      (velocity flyer-velocity)
      (spin flyer-spin)
      (turn flyer-turn)
      (size flyer-size)
      (outfit flyer-outfit)
      (color flyer-color)
      (born flyer-born)
      (rate flyer-rate)
      (floor flyer-floor))

    (define-record-type <gore-remain>
      (make-remain kind point normal heading size outfit color born life matrix)
      remain?
      (kind remain-kind) ; crushed, broken, torso, limb, head, chunk, burned, frozen-chunk, melted, smear
      (point remain-point)
      (normal remain-normal)
      (heading remain-heading)
      (size remain-size)
      (outfit remain-outfit)
      (color remain-color)
      (born remain-born)
      (life remain-life)
      (matrix remain-matrix))

    (define-record-type <morsel>
      (make-morsel kind cargo outfit color wide long tall kaiju-h started duration stage)
      morsel?
      (kind morsel-kind)
      (cargo morsel-cargo)
      (outfit morsel-outfit)
      (color morsel-color)
      (wide morsel-wide)
      (long morsel-long)
      (tall morsel-tall)
      (kaiju-h morsel-kaiju-h)
      (started morsel-started)
      (duration morsel-duration)
      (stage morsel-stage morsel-stage-set!)) ; 0 before crunch, 1 after crunch

    (define-record-type <gore>
      (%make-gore drops stains footprints flyers remains claws jaws left-foot right-foot morsel)
      gore?
      (drops gore-drops gore-drops-set!)
      (stains gore-stains gore-stains-set!)
      (footprints gore-footprints gore-footprints-set!)
      (flyers gore-flyers gore-flyers-set!)
      (remains gore-remains gore-remains-set!)
      (claws gore-claws gore-claws-set!)
      (jaws gore-jaws gore-jaws-set!)
      (left-foot gore-left-foot gore-left-foot-set!)
      (right-foot gore-right-foot gore-right-foot-set!)
      (morsel gore-morsel gore-morsel-set!))

    (define (make-gore) (%make-gore '() '() '() '() '() 0.0 0.0 0.0 0.0 #f))
    (define (clear-gore! g)
      (gore-drops-set! g '())
      (gore-stains-set! g '())
      (gore-footprints-set! g '())
      (gore-flyers-set! g '())
      (gore-remains-set! g '())
      (gore-claws-set! g 0.0)
      (gore-jaws-set! g 0.0)
      (gore-left-foot-set! g 0.0)
      (gore-right-foot-set! g 0.0)
      (gore-morsel-set! g #f))

    (define (gore-coat-vector g)
      (vector (gore-claws g) (gore-jaws g) (gore-left-foot g) (gore-right-foot g)))

    ;; -- Fading & tuning -----------------------------------------------------------------------
    (define (blood-mult) (max 0.0 (tuned 'blood-amount)))
    (define (stay-seconds rand) (* (max 5.0 (tuned 'blood-seconds)) (rand 0.85 1.15)))
    (define (fall-rate h) (max 1.0 (sqrt (/ (max 1.8 h) 2.5))))

    (define (smooth-fade age life)
      (let ((x (clamp (/ age (max 0.01 life)) 0.0 1.0)))
        (if (< x 0.7) 1.0
            (let ((u (/ (- x 0.7) 0.3))) (- 1.0 (* u u (- 3.0 (* 2.0 u))))))))
    (define (drop-fade d now)
      (clamp (* 2.2 (- 1.0 (/ (- now (drop-born d)) (max 0.05 (drop-life d))))) 0.0 1.0))
    (define (stain-fade s now) (smooth-fade (- now (stain-born s)) (stain-life s)))
    (define (footprint-fade f now) (smooth-fade (- now (footprint-born f)) (footprint-life f)))
    (define (remain-fade r now) (smooth-fade (- now (remain-born r)) (remain-life r)))

    ;; -- Coating the kaiju & footprints --------------------------------------------------------
    (define (gore-coat! g part amount)
      (let ((m (blood-mult)))
        (when (> m 0.0)
          (let ((add-coat (lambda (cur) (clamp (+ cur (* amount (min 1.5 (+ 0.5 (* 0.5 m))))) 0.0 1.0))))
            (case part
              ((claws) (gore-claws-set! g (add-coat (gore-claws g))))
              ((jaws) (gore-jaws-set! g (add-coat (gore-jaws g))))
              ((left-foot) (gore-left-foot-set! g (add-coat (gore-left-foot g))))
              ((right-foot) (gore-right-foot-set! g (add-coat (gore-right-foot g))))
              ((feet)
               (gore-left-foot-set! g (add-coat (gore-left-foot g)))
               (gore-right-foot-set! g (add-coat (gore-right-foot g)))))))))

    (define (gore-wash! g share)
      (let ((keep-part (clamp (- 1.0 share) 0.0 1.0)))
        (gore-claws-set! g (* keep-part (gore-claws g)))
        (gore-jaws-set! g (* keep-part (gore-jaws g)))
        (gore-left-foot-set! g (* keep-part (gore-left-foot g)))
        (gore-right-foot-set! g (* keep-part (gore-right-foot g)))))

    ;; Stepping in a fresh ground pool picks up blood; bloody feet leave footprints and wear off.
    (define (gore-foot-step! g side point normal heading foot-size now rand seen?)
      (when (> (blood-mult) 0.0)
        (let* ((left? (eq? side 'left))
               (cur (if left? (gore-left-foot g) (gore-right-foot g)))
               ;; Check if stepping in a fresh (< 25 s) ground blood stain.
               (soaked?
                (let loop ((ss (gore-stains g)))
                  (and (pair? ss)
                       (let ((s (car ss)))
                         (or (and (eq? 'ground (stain-surface s))
                                  (< (- now (stain-born s)) 25.0)
                                  (< (vec-len (vec-minus point (stain-point s))) (+ foot-size (stain-radius s))))
                             (loop (cdr ss)))))))
               (cur (if soaked? (max cur 0.65) cur)))
          (when (> cur 0.06)
            (let* ((sz (* foot-size (+ 0.85 (* 0.2 (min 2.0 (blood-mult))))))
                   (h (tangent-heading normal heading))
                   (x (safe-norm (cross normal h) h))
                   (lift (add point (scale normal (+ 0.036 (* 0.006 (min 4.0 sz))))))
                   (mat (mat12 (scale x (* (if left? -0.75 0.75) sz))
                               (scale normal sz)
                               (scale h (* 1.15 sz))
                               lift))
                   (fp (make-footprint point normal h side sz now (* 0.65 (stay-seconds rand)) cur mat)))
              (gore-footprints-set! g
                (trim-pool-batch (cons fp (gore-footprints g)) max-footprints
                                 (lambda (f) (seen? (footprint-point f))))))
            (let ((next (max 0.0 (- cur 0.075))))
              (if left? (gore-left-foot-set! g next) (gore-right-foot-set! g next)))))))

    ;; -- Internal pool builders ----------------------------------------------------------------
    (define (push-stain! g kind surface point normal heading radius anchor now rand seen?)
      (let ((m (blood-mult)))
        (when (> m 0.0)
          (let* ((r (* radius (sqrt (clamp m 0.25 2.5)) (rand 0.82 1.22)))
                 (h (tangent-heading normal heading))
                 (x (safe-norm (cross normal h) h))
                 (z (cross x normal))
                 (lift (add point (scale normal (if (eq? 'wall surface) 0.045 (+ 0.032 (* 0.008 (min 4.0 r)))))))
                 (mat (mat12 (scale x r) (scale normal r) (scale z r) lift))
                 (s (make-stain kind surface point normal h r now (stay-seconds rand)
                                (stain-color-for kind rand) anchor mat)))
            (gore-stains-set! g
              (trim-pool-batch (cons s (gore-stains g)) max-blood-stains
                               (lambda (st) (seen? (stain-point st)))))))))

    ;; Checks if `wall-at` sees a wall right beside `point`, and splashes it too.
    ;; `wall-at` takes `(point reach)` and returns `#(wall-point wall-normal anchor)` or `#f`.
    (define (splash-nearby-wall! g kind point up radius wall-at now rand seen?)
      (let ((hit (and wall-at (wall-at (add point (scale up (* 0.6 radius))) (* 1.6 radius)))))
        (when hit
          (push-stain! g kind 'wall (vector-ref hit 0) (vector-ref hit 1) up
                       (* 0.85 radius) (vector-ref hit 2) now rand seen?))))

    (define (spray-blood! g count point up bias speed drop-r floor kaiju-h now rand seen? . opt-color)
      (let* ((m (blood-mult))
             (n (exact (round (* count (clamp m 0.0 3.0)))))
             (rate (fall-rate kaiju-h)))
        (when (> n 0)
          (call-with-values (lambda () (tangent-axes up))
            (lambda (ax az)
              (let loop ((i 0) (pool (gore-drops g)))
                (if (>= i n)
                    (gore-drops-set! g (take-at-most pool max-blood-drops))
                    (let* ((a (rand 0.0 (* 2.0 pi)))
                           (out (* (rand 0.25 1.0) speed))
                           (lift (* (rand 0.35 1.15) speed))
                           (dir (add (add (scale ax (* (cos a) out)) (scale az (* (sin a) out)))
                                     (add (scale up (if floor lift (* (rand -0.8 0.8) speed)))
                                          (scale bias (* (rand 0.3 0.9) speed)))))
                           (col (if (pair? opt-color) (car opt-color) (pick-blood-color rand)))
                           (d (make-drop (add point (scale up (* 0.25 drop-r)))
                                         dir now (rand 0.9 1.8)
                                         (* drop-r (rand 0.65 1.45)) col floor
                                         (= 0 (modulo i 4)) rate)))
                      (loop (+ i 1) (cons d pool))))))))))

    (define (push-remain! g kind point normal heading size outfit color now rand seen?)
      (let* ((h (tangent-heading normal heading))
             (x (safe-norm (cross normal h) h))
             (lift (add point (scale normal (if (eq? kind 'smear) 0.042 0.025))))
             (sx (if (eq? kind 'smear) (* 0.35 size) size))
             (sy (if (eq? kind 'smear) (* 0.25 size) size))
             (sz2 (if (eq? kind 'smear) (* 1.15 size) size))
             (mat (mat12 (scale x sx) (scale normal sy) (scale h sz2) lift))
             (r (make-remain kind point normal h size outfit color now (stay-seconds rand) mat)))
        (gore-remains-set! g
          (trim-pool-batch (cons r (gore-remains g)) max-gore-remains
                           (lambda (rm) (seen? (remain-point rm)))))))

    (define (push-flyer! g kind point velocity size outfit color kaiju-h now rand seen?)
      (let ((f (make-flyer kind point velocity (rand 5.0 13.0) (rand 0.0 (* 2.0 pi))
                           size outfit color now (fall-rate kaiju-h) #f)))
        (gore-flyers-set! g
          (trim-pool-batch (cons f (gore-flyers g)) max-gore-flyers
                           (lambda (fl) (seen? (flyer-point fl)))))))

    (define (outfit-for kind outfit)
      (cond ((eq? kind 'soldier) 6)
            ((eq? kind 'hunter) 7)
            ((memq kind '(cow beast)) 8)
            ((exact-integer? outfit) outfit)
            (else 0)))

    (define (coat-color kind outfit)
      (vector-ref (outfit-palette (outfit-for kind outfit)) 1))
    ;; Keeps crowd-level stains and smears legible once the camera pulls back to 'dots / 'lights scale.
    (define (stain-scale size kaiju-h mult) (max (* mult size) (* 0.045 kaiju-h)))
    (define (smear-scale size kaiju-h mult) (max (* mult size) (* 0.16 kaiju-h)))

    ;; -- 1. Feet / Crushing (underfoot, falling buildings, thrown objects) ---------------------
    (define (gore-crush! g point up heading size outfit kind kaiju-h wall-at now rand seen?)
      (let* ((detail (gore-detail size kaiju-h))
             (o (outfit-for kind outfit))
             (col (coat-color kind outfit))
             (ground-pt (add point (scale up 0.02))))
        (push-stain! g 'blood 'ground ground-pt up heading (stain-scale size kaiju-h 0.85) #f now rand seen?)
        (splash-nearby-wall! g 'blood ground-pt up size wall-at now rand seen?)
        (spray-blood! g (case detail ((full) 10) ((smear) 5) (else 2))
                      (add point (scale up (* 0.2 size))) up #(0.0 0.0 0.0)
                      (max 3.5 (* 1.6 (sqrt (* 10.0 (max size (* 0.15 kaiju-h))))))
                      (max 0.06 (* 0.07 size)) (vec-len point) kaiju-h now rand seen?)
        (case detail
          ((full)
           ;; Flattened right on the ground: never launched upward into `flyers`.
           (call-with-values (lambda () (tangent-axes up))
             (lambda (ax az)
               (let ((ang (rand 0.0 (* 2.0 pi))))
                 (push-remain! g 'crushed ground-pt up
                               (add (scale ax (cos ang)) (scale az (sin ang)))
                               size o col now rand seen?)
                 (push-remain! g 'limb
                               (add ground-pt (add (scale ax (* 0.45 size (cos (+ ang 1.7))))
                                                   (scale az (* 0.45 size (sin (+ ang 1.7))))))
                               up (add (scale ax (sin ang)) (scale az (- (cos ang))))
                               (* 0.48 size) o col now rand seen?)))))
          ((smear)
           (when (> (blood-mult) 0.0)
             (push-remain! g 'smear ground-pt up heading (smear-scale size kaiju-h 1.8) o arterial now rand seen?)))
          (else #f))))

    ;; -- 2. Claws (tears bodies apart at any size, including 1.8 m) ----------------------------
    (define (gore-claw! g point up swing-way size outfit kind kaiju-h floor wall-at now rand seen?)
      (let* ((detail (gore-detail size kaiju-h))
             (o (outfit-for kind outfit))
             (col (coat-color kind outfit))
             (way (tangent-heading up swing-way))
             (side (cross way up))
             (speed (max 5.5 (* 0.55 (jump-speed (max size kaiju-h) 1.4)))))
        (gore-coat! g 'claws 0.55)
        (push-stain! g 'blood 'ground (scale (normalize point) floor) up way (stain-scale size kaiju-h 0.78) #f now rand seen?)
        (splash-nearby-wall! g 'blood point up size wall-at now rand seen?)
        (spray-blood! g (case detail ((full) 12) ((smear) 6) (else 3))
                      (add point (scale up (* 0.45 size))) up way (* 0.95 speed)
                      (max 0.055 (* 0.065 size)) floor kaiju-h now rand seen?)
        (case detail
          ((full)
           ;; Body comes apart into flying pieces that arc, fall, and lie in the street.
           (for-each
            (lambda (pkind s-mult up-mult piece-scale)
              (let ((vel (add (add (scale way (* (rand 0.45 1.05) speed))
                                   (scale side (* s-mult (rand 0.25 0.75) speed)))
                              (scale up (* up-mult (rand 0.45 0.95) speed)))))
                (push-flyer! g pkind (add point (scale up (* 0.45 size)))
                             vel (* piece-scale size) o col kaiju-h now rand seen?)))
            '(torso limb limb head)
            '(0.35 -1.0 1.0 -0.45)
            '(0.65 0.85 0.75 0.95)
            '(0.58 0.48 0.46 0.28)))
          ((smear)
           (when (> (blood-mult) 0.0)
             (push-remain! g 'smear (scale (normalize point) floor) up way (smear-scale size kaiju-h 2.2) o arterial now rand seen?)))
          (else #f))))

    ;; -- 3. Eating (visibly held in claw -> jaws, sprays blood, drops pieces) ------------------
    (define bite-duration 0.28)
    (define (gore-start-bite! g kind cargo outfit color wide long tall kaiju-h now)
      (gore-coat! g 'claws 0.6)
      (gore-coat! g 'jaws 0.45)
      (gore-morsel-set! g
        (make-morsel kind cargo (outfit-for kind outfit) color wide long tall kaiju-h now bite-duration 0)))

    (define (morsel-progress m now)
      (clamp (/ (- now (morsel-started m)) (max 0.05 (morsel-duration m))) 0.0 1.0))

    ;; Body-space position #(right ahead up) in body heights, paired with (right-hand . left-hand)
    ;; so the kaiju's claw carries the victim directly into the dipping jaws and holds them there.
    (define (morsel-pose-place m progress)
      (let* ((t (clamp (/ progress 0.48) 0.0 1.0))
             (s (* t t (- 3.0 (* 2.0 t))))
             ;; From hand hold (0.14, 0.60, 0.52) smoothly up into the dipped jaws (0.0, 0.59, 0.71).
             (x (* 0.14 (- 1.0 s)))
             (y (+ (* 0.60 (- 1.0 s)) (* 0.59 s)))
             (z (+ (* 0.52 (- 1.0 s)) (* 0.71 s)))
             (release (clamp (/ (- progress 0.65) 0.35) 0.0 1.0))
             (hx (+ (* (- 1.0 release) (+ x 0.08)) (* release 0.24)))
             (hy (+ (* (- 1.0 release) y) (* release 0.46)))
             (hz (+ (* (- 1.0 release) z) (* release 0.44))))
        (cons (vector x y z)
              (cons (vector hx hy hz)
                    (vector (- (+ 0.14 (* 0.10 release))) (- y 0.04) (- z 0.04))))))

    (define (gore-step-bite! g jaw-point up forward kaiju-vel floor now rand seen?)
      (let ((m (gore-morsel g)))
        (and m
             (let* ((p (morsel-progress m now))
                    (size (morsel-long m))
                    (kh (morsel-kaiju-h m))
                    (detail (gore-detail size kh))
                    (o (morsel-outfit m))
                    (col (morsel-color m))
                    (side (cross forward up))
                    (bite-now? (and (= 0 (morsel-stage m)) (>= p 0.38))))
               (when bite-now?
                 (morsel-stage-set! m 1)
                 (gore-coat! g 'jaws 0.9)
                 (gore-coat! g 'claws 0.75)
                 (spray-blood! g (case detail ((full) 14) ((smear) 8) (else 4))
                               jaw-point up forward (max 4.0 (* 1.1 (sqrt (* 10.0 kh))))
                               (max 0.06 (* 0.075 size)) floor kh now rand seen?)
                 (push-stain! g 'blood 'ground
                              (scale (normalize jaw-point) floor) up forward (* 0.85 size) #f now rand seen?)
                 ;; Severed pieces drop visibly from the jaws to the street.
                 (case detail
                   ((full)
                    (for-each
                     (lambda (pkind side-k piece-scale)
                       (push-flyer! g pkind jaw-point
                                    (add kaiju-vel
                                         (add (scale forward (* (rand 0.15 0.55) (sqrt (* 6.0 kh))))
                                              (add (scale side (* side-k (rand 0.2 0.6) (sqrt (* 5.0 kh))))
                                                   (scale up (* -0.2 (sqrt (* 6.0 kh)))))))
                                    (* piece-scale size) o col kh now rand seen?))
                     '(limb limb torso) '(-1.0 1.0 0.2) '(0.48 0.46 0.52)))
                   ((smear)
                    (when (> (blood-mult) 0.0)
                      (push-flyer! g 'smear-drop jaw-point
                                   (add kaiju-vel (scale forward (rand 1.0 3.0)))
                                   size o arterial kh now rand seen?)))
                   (else #f)))
               (when (>= p 1.0)
                 (gore-morsel-set! g #f))
               (and bite-now? 'bite)))))

    ;; -- 4. Knocked away, launched, or thrown --------------------------------------------------
    (define (gore-launch! g point velocity up size outfit kind kaiju-h now rand seen?)
      (let* ((detail (gore-detail size kaiju-h))
             (o (outfit-for kind outfit))
             (col (coat-color kind outfit)))
        (spray-blood! g (case detail ((full) 5) ((smear) 4) (else 2))
                      (add point (scale up (* 0.4 size))) up (safe-norm velocity up)
                      (max 3.5 (* 0.35 (vec-len velocity)))
                      (max 0.05 (* 0.055 size)) (- (vec-len point) 0.2) kaiju-h now rand seen?)
        (case detail
          ((full)
           (push-flyer! g 'body (add point (scale up (* 0.35 size)))
                        velocity size o col kaiju-h now rand seen?))
          ((smear)
           (when (> (blood-mult) 0.0)
             (push-flyer! g 'smear-drop (add point (scale up (* 0.35 size)))
                          velocity size o arterial kaiju-h now rand seen?)))
          (else
           (push-stain! g 'blood 'ground point up velocity (* 0.75 size) #f now rand seen?)))))

    ;; Breaks a thrown or tumbling body against `surface` ('wall or 'ground).
    (define (gore-impact! g point velocity normal surface anchor size outfit kind kaiju-h floor now rand seen?)
      (let* ((detail (gore-detail size kaiju-h))
             (o (outfit-for kind outfit))
             (col (coat-color kind outfit))
             (up (normalize point))
             (speed (max 4.0 (* 0.4 (vec-len velocity)))))
        (if (eq? surface 'wall)
            (begin
              (push-stain! g 'blood 'wall point normal up (* 0.95 size) anchor now rand seen?)
              (spray-blood! g (case detail ((full) 10) ((smear) 6) (else 2))
                            (add point (scale normal 0.15)) up normal speed
                            (max 0.055 (* 0.065 size)) floor kaiju-h now rand seen?)
              (case detail
                ((full)
                 ;; Broken body and severed limb drop from the wall impact point to the base of the wall.
                 (let ((side (safe-norm (cross normal up) up)))
                   (for-each
                    (lambda (pkind sk pscale)
                      (push-flyer! g pkind (add point (scale normal (* 0.25 size)))
                                   (add (scale normal (rand 1.0 2.8))
                                        (add (scale side (* sk (rand 0.6 1.8)))
                                             (scale up (rand -1.5 0.5))))
                                   (* pscale size) o col kaiju-h now rand seen?))
                    '(torso limb limb) '(0.2 -1.0 1.0) '(0.68 0.48 0.45))))
                ((smear)
                 (when (> (blood-mult) 0.0)
                   (push-remain! g 'smear (scale up floor) up normal (* 2.0 size) o arterial now rand seen?)))
                (else #f)))
            (let ((way (tangent-heading up velocity))
                  (ground-pt (scale up floor)))
              (push-stain! g 'blood 'ground ground-pt up way (* 0.9 size) #f now rand seen?)
              (spray-blood! g (case detail ((full) 10) ((smear) 5) (else 2))
                            (add ground-pt (scale up (* 0.15 size))) up way (* 0.7 speed)
                            (max 0.055 (* 0.06 size)) floor kaiju-h now rand seen?)
              (case detail
                ((full)
                 (let ((side (cross way up)))
                   (push-remain! g 'broken ground-pt up way size o col now rand seen?)
                   (push-remain! g 'limb
                                 (add ground-pt (add (scale way (* 0.5 size)) (scale side (* 0.35 size))))
                                 up (add way side) (* 0.48 size) o col now rand seen?)))
                ((smear)
                 (when (> (blood-mult) 0.0)
                   (push-remain! g 'smear ground-pt up way (* 2.1 size) o arterial now rand seen?)))
                (else #f))))))

    ;; -- 5. Breath: burned, frozen and shattered, melted, or burst -----------------------------
    (define (gore-breath! g element point up aim-way size outfit kind kaiju-h floor wall-at now rand seen?)
      (let* ((detail (gore-detail size kaiju-h))
             (o (outfit-for kind outfit))
             (col (coat-color kind outfit))
             (way (tangent-heading up aim-way))
             (side (cross way up))
             (ground-pt (scale (normalize point) floor)))
        (case element
          ((frost)
           (push-stain! g 'frost 'ground ground-pt up way (* 0.85 size) #f now rand seen?)
           (splash-nearby-wall! g 'frost ground-pt up size wall-at now rand seen?)
           (spray-blood! g (case detail ((full) 9) ((smear) 5) (else 2))
                         (add ground-pt (scale up (* 0.45 size))) up way 5.5
                         (max 0.055 (* 0.06 size)) floor kaiju-h now rand seen? frost-red)
           (case detail
             ((full)
              ;; Freezes solid and shatters into jagged crimson-and-ice chunks.
              (do ((i 0 (+ i 1))) ((= i 5))
                (let* ((a (+ (* i 1.2566) (rand -0.25 0.25)))
                       (dir (add (scale way (cos a)) (scale side (sin a))))
                       (vel (add (scale dir (rand 3.0 7.0)) (scale up (rand 2.5 5.8)))))
                  (push-flyer! g 'frozen-chunk (add ground-pt (scale up (* 0.45 size)))
                               vel (* (rand 0.30 0.46) size) o '#(166 54 78) kaiju-h now rand seen?))))
             ((smear)
              (when (> (blood-mult) 0.0)
                (push-remain! g 'smear ground-pt up way (* 1.9 size) o frost-red now rand seen?)))
             (else #f)))
          ((acid)
           (push-stain! g 'acid 'ground ground-pt up way (* 1.15 size) #f now rand seen?)
           (splash-nearby-wall! g 'acid ground-pt up size wall-at now rand seen?)
           (spray-blood! g (case detail ((full) 8) ((smear) 4) (else 2))
                         (add ground-pt (scale up (* 0.25 size))) up #(0.0 0.0 0.0) 3.6
                         (max 0.06 (* 0.07 size)) floor kaiju-h now rand seen? acid-red)
           (case detail
             ((full)
              (push-remain! g 'melted ground-pt up way size o acid-red now rand seen?))
             ((smear)
              (when (> (blood-mult) 0.0)
                (push-remain! g 'smear ground-pt up way (* 2.0 size) o acid-red now rand seen?)))
             (else #f)))
          ((plasma)
           ;; Violent internal burst: radial blood spray, wide splatter stain, and flung chunks.
           (push-stain! g 'burst 'ground ground-pt up way (* 1.25 size) #f now rand seen?)
           (splash-nearby-wall! g 'burst ground-pt up (* 1.4 size) wall-at now rand seen?)
           (spray-blood! g (case detail ((full) 16) ((smear) 8) (else 4))
                         (add ground-pt (scale up (* 0.5 size))) up #(0.0 0.0 0.0) 9.5
                         (max 0.06 (* 0.07 size)) floor kaiju-h now rand seen? burst-red)
           (case detail
             ((full)
              (for-each
               (lambda (pkind ang pscale)
                 (let ((dir (add (scale way (cos ang)) (scale side (sin ang)))))
                   (push-flyer! g pkind (add ground-pt (scale up (* 0.5 size)))
                                (add (scale dir (rand 5.0 10.5)) (scale up (rand 4.0 8.5)))
                                (* pscale size) o col kaiju-h now rand seen?)))
               '(chunk limb limb head) '(0.3 1.9 -1.8 3.1) '(0.44 0.45 0.42 0.28)))
             ((smear)
              (when (> (blood-mult) 0.0)
                (push-remain! g 'smear ground-pt up way (* 2.5 size) o burst-red now rand seen?)))
             (else #f)))
          (else ; fire -> burned
           (push-stain! g 'burn 'ground ground-pt up way (* 0.85 size) #f now rand seen?)
           (splash-nearby-wall! g 'burn ground-pt up size wall-at now rand seen?)
           (spray-blood! g (case detail ((full) 7) ((smear) 4) (else 2))
                         (add ground-pt (scale up (* 0.4 size))) up way 4.2
                         (max 0.05 (* 0.055 size)) floor kaiju-h now rand seen? '#(136 28 20))
           (case detail
             ((full)
              (push-remain! g 'burned ground-pt up way size o '#(42 26 24) now rand seen?))
             ((smear)
              (when (> (blood-mult) 0.0)
                (push-remain! g 'smear ground-pt up way (* 1.8 size) o burn-red now rand seen?)))
             (else #f))))))

    ;; -- 6. Living enemies bleeding where hit --------------------------------------------------
    (define (gore-bleed! g point up hit-way amount size kaiju-h floor wall-at now rand seen?)
      (let* ((share (clamp amount 0.15 2.0))
             (drop-r (max 0.05 (* 0.032 (min size (* 2.0 kaiju-h)))))
             (speed (max 4.0 (* 0.5 (jump-speed kaiju-h 1.0)))))
        (spray-blood! g (exact (ceiling (* 9.0 share)))
                      point up (safe-norm hit-way up) speed drop-r floor kaiju-h now rand seen?)
        (when floor
          (push-stain! g 'blood 'ground (scale (normalize point) floor) up hit-way
                       (* 0.28 (min size (* 1.6 kaiju-h)) (+ 0.6 (* 0.4 share))) #f now rand seen?)
          (splash-nearby-wall! g 'blood point up (* 0.4 size) wall-at now rand seen?))))

    ;; -- 7. Coordinate shift in space & frame step ---------------------------------------------
    (define (gore-shift! g by)
      (gore-drops-set! g
        (map (lambda (d)
               (make-drop (add (drop-point d) by) (drop-velocity d) (drop-born d) (drop-life d)
                          (drop-size d) (drop-color d) (drop-floor d) (drop-stain? d) (drop-rate d)))
             (gore-drops g))))

    (define (gore-step! g now dt floor-at wall-at anchor-ok? rand seen?)
      (define splatted? #f)
      ;; Blood on claws, jaws, and feet wears off smoothly, scaled by blood-seconds.
      (let ((wear (/ dt (max 8.0 (* 0.28 (tuned 'blood-seconds))))))
        (gore-claws-set! g (max 0.0 (- (gore-claws g) wear)))
        (gore-jaws-set! g (max 0.0 (- (gore-jaws g) wear)))
        (gore-left-foot-set! g (max 0.0 (- (gore-left-foot g) wear)))
        (gore-right-foot-set! g (max 0.0 (- (gore-right-foot g) wear))))

      ;; Step blood spray drops.
      (gore-drops-set! g
        (let loop ((ds (gore-drops g)) (out '()))
          (if (null? ds)
              (reverse out)
              (let ((d (car ds)))
                (if (>= (- now (drop-born d)) (drop-life d))
                    (loop (cdr ds) out)
                    (let* ((t (* dt (drop-rate d)))
                           (fl (drop-floor d)))
                      (if (not fl)
                          (loop (cdr ds)
                                (cons (make-drop (add (drop-point d) (scale (drop-velocity d) t))
                                                 (drop-velocity d) (drop-born d) (drop-life d)
                                                 (drop-size d) (drop-color d) #f #f (drop-rate d))
                                      out))
                          (let-values (((to v) (throw-step (drop-point d) (drop-velocity d) t (tuned 'gravity))))
                            (let ((r (vec-len to)))
                              (if (<= r fl)
                                  (begin
                                    (when (drop-stain? d)
                                      (let ((up (scale to (/ 1.0 (max 1e-9 r)))))
                                        (push-stain! g 'blood 'ground (scale up fl) up v
                                                     (* 4.2 (drop-size d)) #f now rand seen?)))
                                    (loop (cdr ds) out))
                                  (loop (cdr ds)
                                        (cons (make-drop to v (drop-born d) (drop-life d)
                                                         (drop-size d) (drop-color d) fl
                                                         (drop-stain? d) (drop-rate d))
                                              out))))))))))))

      ;; Step flying bodies and severed pieces.
      (let ((flying (gore-flyers g)))
        (gore-flyers-set! g '())
        (let loop ((fs (reverse flying))) ; preserve newest-first when re-consing
          (when (pair? fs)
            (let* ((f (car fs))
                   (age (- now (flyer-born f))))
              (when (< age 12.0)
                (let-values (((to v) (throw-step (flyer-point f) (flyer-velocity f)
                                                 (* dt (flyer-rate f)) (tuned 'gravity))))
                  (let* ((r (vec-len to))
                         (up (scale to (/ 1.0 (max 1e-9 r))))
                         (cached-fl (or (flyer-floor f) (floor-at up)))
                         (near-ground? (and (<= r (+ cached-fl 0.8)) (<= (dot v up) 0.0)))
                         (ground-r (if near-ground? (floor-at up) cached-fl))
                         (hit-w (and (eq? 'body (flyer-kind f)) (> r ground-r)
                                     wall-at (wall-at to (* 0.35 (flyer-size f)))))
                         (into-wall? (and hit-w (< (dot v (vector-ref hit-w 1)) -0.15))))
                    (cond
                      ;; Hit the ground!
                      ((and (<= r ground-r) (<= (dot v up) 0.0))
                       (set! splatted? #t)
                       (let ((gp (scale up ground-r))
                             (way (tangent-heading up v)))
                         (case (flyer-kind f)
                           ((body)
                            (gore-impact! g gp v up 'ground #f (flyer-size f) (flyer-outfit f)
                                          'person (flyer-size f) ground-r now rand seen?))
                           ((smear-drop)
                            (push-stain! g 'blood 'ground gp up way (* 0.85 (flyer-size f)) #f now rand seen?)
                            (push-remain! g 'smear gp up way (* 2.2 (flyer-size f))
                                          (flyer-outfit f) (flyer-color f) now rand seen?))
                           (else
                            (push-stain! g (if (eq? 'frozen-chunk (flyer-kind f)) 'frost 'blood)
                                         'ground gp up way (* 0.65 (flyer-size f)) #f now rand seen?)
                            (push-remain! g (flyer-kind f) gp up way (flyer-size f)
                                          (flyer-outfit f) (flyer-color f) now rand seen?)))))
                      ;; Hit a wall mid-flight!
                      (into-wall?
                       (set! splatted? #t)
                       (let ((wp (vector-ref hit-w 0))
                             (wn (vector-ref hit-w 1))
                             (anc (vector-ref hit-w 2)))
                         (gore-impact! g wp v wn 'wall anc (flyer-size f) (flyer-outfit f)
                                       'person (flyer-size f) ground-r now rand seen?)))
                      ;; Still flying.
                      (else
                       (gore-flyers-set! g
                         (cons (make-flyer (flyer-kind f) to v (flyer-spin f) (flyer-turn f)
                                           (flyer-size f) (flyer-outfit f) (flyer-color f)
                                           (flyer-born f) (flyer-rate f) cached-fl)
                               (gore-flyers g)))))))))
            (loop (cdr fs)))))

      ;; Expire stains, footprints, and lying remains; drop wall stains whose wall was demolished.
      (gore-stains-set! g
        (keep (lambda (s)
                (and (< (- now (stain-born s)) (stain-life s))
                     (or (not (eq? 'wall (stain-surface s)))
                         (not (stain-anchor s))
                         (anchor-ok? (stain-anchor s)))))
              (gore-stains g)))
      (gore-footprints-set! g
        (keep (lambda (f) (< (- now (footprint-born f)) (footprint-life f)))
              (gore-footprints g)))
      (gore-remains-set! g
        (keep (lambda (r) (< (- now (remain-born r)) (remain-life r)))
              (gore-remains g)))
      splatted?)))
