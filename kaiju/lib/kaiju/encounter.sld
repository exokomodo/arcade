;; Space-dwelling kaiju. Points and velocities are #(x y z) in meters, as in (kaiju space). Each keeps a `unit`, the
;; height of the kaiju it came for, and everything about its kind is counted in that.
(define-library (kaiju encounter)
  (export encounter-species-list species-size species-max-hp
          make-encounter encounter?
          encounter-species encounter-at encounter-at-set! encounter-velocity encounter-unit encounter-radius
          encounter-hp encounter-max-hp encounter-mood encounter-move
          encounter-move-time encounter-windup encounter-duration
          encounter-cooldown encounter-size encounter-recoil
          encounter-winding? encounter-progress encounter-active? encounter-dead?
          encounter-choose-move encounter-start-move! encounter-retreat!
          encounter-roll encounter-gap encounter-step!
          encounter-hurt! apply-recoil encounter-recoil!
          encounter-touches? encounter-breath-hits? encounter-hurl-damage encounter-ram-damage
          encounter-reward encounter->list list->encounter)
  (import (scheme base) (scheme inexact) (kaiju sphere)
          (only (kaiju world) hash))
  (begin
    (define encounter-species-list '(void-stalker nebula-leviathan moon-wurm))

    ;; #(size max-hp chase pref-gap attack-range
    ;;   ram-windup ram-dur breath-windup breath-dur hurl-windup hurl-dur
    ;;   base-cooldown ram-dmg breath-dps breath-range
    ;;   hurl-speed hurl-radius hurl-dmg ram-lunge-speed)
    ;; `chase` is its top speed next to what the kaiju swims without trying hard. Hard strokes, kicks, and swings outrun it.
    (define (species-spec species)
      (case species
        ((void-stalker)
         #(1.1 80.0 1.2 3.8 7.5
           0.55 0.95 0.75 1.75 0.65 1.05
           1.1 13.0 8.0 5.5
           8.0 0.45 9.0 7.5))
        ((nebula-leviathan)
         #(1.75 130.0 1.12 5.5 9.5
           0.75 1.25 0.85 2.15 0.75 1.20
           1.4 15.0 12.0 8.5
           7.0 0.75 11.0 5.5))
        ((moon-wurm)
         ;; Huge enough (6.4 kaiju across) to be mistaken for a moon.
         #(3.2 200.0 1.05 7.0 12.0
           0.95 1.55 1.05 2.45 0.85 1.35
           1.7 20.0 14.0 10.5
           6.5 1.25 16.0 4.5))
        (else (error "unknown space kaiju species" species))))

    (define (spec-ref species i) (vector-ref (species-spec species) i))
    (define (species-size species) (spec-ref species 0))
    (define (species-max-hp species) (spec-ref species 1))
    (define (species-chase species) (spec-ref species 2))
    (define (species-pref-gap species) (spec-ref species 3))
    (define (species-attack-range species) (spec-ref species 4))
    (define (species-cooldown species) (spec-ref species 11))
    (define (species-ram-damage species) (spec-ref species 12))
    (define (species-breath-dps species) (spec-ref species 13))
    (define (species-breath-range species) (spec-ref species 14))
    (define (species-hurl-speed species) (spec-ref species 15))
    (define (species-hurl-radius species) (spec-ref species 16))
    (define (species-hurl-damage species) (spec-ref species 17))
    (define (species-ram-lunge species) (spec-ref species 18))

    (define (move-windup species kind)
      (case kind
        ((ram) (spec-ref species 5))
        ((breath) (spec-ref species 7))
        ((hurl) (spec-ref species 9))
        (else 0.0)))

    (define (move-duration species kind)
      (case kind
        ((ram) (spec-ref species 6))
        ((breath) (spec-ref species 8))
        ((hurl) (spec-ref species 10))
        (else 0.0)))

    (define (clamp x lo hi) (max lo (min hi x)))
    (define (minus a b) (add a (scale b -1.0)))
    (define (far v) (sqrt (dot v v)))
    (define (ease from to rate dt) (add from (scale (minus to from) (- 1.0 (exp (- (* rate dt)))))))
    (define (at-most v limit) (let ((n (far v))) (if (> n limit) (scale v (/ limit n)) v)))
    (define (direction v) (let ((n (far v))) (if (> n 1e-6) (scale v (/ 1.0 n)) #(0.0 -1.0 0.0))))

    (define-record-type <encounter>
      (%make-encounter species at velocity unit hp max-hp mood move move-time windup duration
                       cooldown size recoil fired?)
      encounter?
      (species encounter-species)
      (at encounter-at encounter-at-set!)
      (velocity encounter-velocity encounter-velocity-set!)
      (unit encounter-unit)
      (hp encounter-hp encounter-hp-set!)
      (max-hp encounter-max-hp)
      (mood encounter-mood encounter-mood-set!)           ; 'approach, 'stalk, 'attack, 'retreat, 'dead
      (move encounter-move encounter-move-set!)           ; 'ram, 'breath, 'hurl, or #f
      (move-time encounter-move-time encounter-move-time-set!)
      (windup encounter-windup encounter-windup-set!)
      (duration encounter-duration encounter-duration-set!)
      (cooldown encounter-cooldown encounter-cooldown-set!)
      (size encounter-size)
      (recoil encounter-recoil encounter-recoil-set!)
      (fired? encounter-fired? encounter-fired?-set!))

    ;; For snapshots, in the order of the fields.
    (define (encounter->list e)
      (map (lambda (field) (field e))
           (list encounter-species encounter-at encounter-velocity encounter-unit encounter-hp encounter-max-hp encounter-mood
                 encounter-move encounter-move-time encounter-windup encounter-duration encounter-cooldown encounter-size
                 encounter-recoil encounter-fired?)))
    (define (list->encounter fields) (apply %make-encounter fields))

    (define (make-encounter species at unit)
      (let ((hp (species-max-hp species)))
        (%make-encounter species at #(0.0 0.0 0.0) unit hp hp 'approach #f 0.0 0.0 0.0
                         0.9 (species-size species) #(0.0 0.0 0.0) #f)))
    (define (encounter-radius enc) (* (encounter-size enc) (encounter-unit enc))) ; in meters

    (define (encounter-winding? enc)
      (and (encounter-move enc)
           (< (encounter-move-time enc) (encounter-windup enc))))

    ;; 0 to 1 through the active move; the windup occupies the slow first 0.3.
    (define (encounter-progress enc)
      (if (not (encounter-move enc))
          0.0
          (let ((t (encounter-move-time enc))
                (w (encounter-windup enc))
                (d (encounter-duration enc)))
            (if (< t w)
                (* 0.3 (/ t (max 1e-6 w)))
                (min 1.0 (+ 0.3 (* 0.7 (/ (- t w) (max 1e-6 (- d w))))))))))

    (define (encounter-dead? enc) (eq? (encounter-mood enc) 'dead))
    (define (encounter-active? enc) (not (memq (encounter-mood enc) '(dead retreat))))

    ;; Coerce hash inputs to non-negative exact integers for (kaiju world)'s modulo-based hash.
    (define (to-hash-int x) (abs (exact (round x))))

    ;; What comes on the `n`th stretch of open space, or #f. Bigger kaiju meet bigger ones.
    (define encounter-gap 400.0) ; body heights in each stretch
    (define (encounter-roll seed n height)
      (let* ((s (to-hash-int seed)) (r (hash s 911 n 1))
             (odds (lambda (stalker leviathan) (cond ((< r stalker) 'void-stalker) ((< r leviathan) 'nebula-leviathan) (else 'moon-wurm)))))
        (cond ((> (hash s 911 n 0) 0.75) #f)
              ((< height 3000.0) (odds 0.55 0.85))
              ((< height 125e3) (odds 0.30 0.70))
              (else (odds 0.20 0.50)))))

    ;; Equal and opposite pushes: on the player at `at`, and on what is at `enc-at`.
    (define (apply-recoil at enc-at push)
      (let ((u (direction (minus at enc-at)))) (values (scale u push) (scale u (- push)))))

    ;; Applies mutual recoil to `enc` and returns the player's.
    (define (encounter-recoil! enc at push)
      (call-with-values (lambda () (apply-recoil at (encounter-at enc) (* push (encounter-unit enc))))
        (lambda (mine its)
          (encounter-recoil-set! enc (add (encounter-recoil enc) its))
          mine)))

    (define (encounter-choose-move species dist roll) ; in units
      (if (> dist (species-attack-range species))
          #f
          (case species
            ((void-stalker)
             (if (< dist 4.8)
                 (cond ((< roll 0.65) 'ram)
                       ((< roll 0.85) 'breath)
                       (else 'hurl))
                 (cond ((< roll 0.50) 'ram)
                       ((< roll 0.75) 'hurl)
                       (else 'breath))))
            ((nebula-leviathan)
             (cond ((< dist 4.5) (if (< roll 0.35) 'breath 'ram))
                   ((and (< dist 8.5) (< roll 0.65)) 'breath)
                   (else (if (< roll 0.55) 'breath 'hurl))))
            ((moon-wurm)
             (if (< dist 5.0)
                 (cond ((< roll 0.55) 'ram)
                       ((< roll 0.80) 'breath)
                       (else 'hurl))
                 (cond ((< roll 0.60) 'hurl)
                       ((< roll 0.85) 'breath)
                       (else 'ram))))
            (else #f))))

    (define (clear-move! enc)
      (encounter-move-set! enc #f)
      (encounter-move-time-set! enc 0.0)
      (encounter-windup-set! enc 0.0)
      (encounter-duration-set! enc 0.0)
      (encounter-fired?-set! enc #f))

    (define (encounter-start-move! enc kind)
      (let ((sp (encounter-species enc)))
        (encounter-mood-set! enc 'attack)
        (encounter-move-set! enc kind)
        (encounter-move-time-set! enc 0.0)
        (encounter-windup-set! enc (move-windup sp kind))
        (encounter-duration-set! enc (move-duration sp kind))
        (encounter-fired?-set! enc #f)))

    ;; Gives up, once left this many units behind, or when the kaiju comes near a world.
    (define (escape-gap enc) (+ 22.0 (* 1.5 (encounter-size enc))))
    (define (encounter-retreat! enc)
      (when (encounter-active? enc) (encounter-mood-set! enc 'retreat) (clear-move! enc)))

    ;; Advances the encounter by dt seconds against a player at `at` with velocity `v`, who swims at `top` meters a second
    ;; without trying hard. Returns #f, (ram direction dmg), (breath direction range dps), or (hurl velocity radius dmg).
    (define (encounter-step! enc at v top dt roll)
      (let* ((unit (encounter-unit enc)) (gap (minus (encounter-at enc) at)) (dist (/ (far gap) unit)) (chase (* top (species-chase (encounter-species enc)))))
        (define (head-for! wanted rate) (encounter-velocity-set! enc (ease (encounter-velocity enc) wanted rate dt)))
        (define event
          (case (encounter-mood enc)
            ((dead) (head-for! #(0.0 0.0 0.0) 1.0) #f)
            ((retreat) (head-for! (scale (direction gap) (* 0.8 chase)) 2.0) #f)
            (else
             (cond ((> dist (if (eq? (encounter-mood enc) 'approach) 60.0 (escape-gap enc))) (encounter-retreat! enc) #f)
                   ((eq? (encounter-mood enc) 'attack) (step-attack! enc at v chase dt roll))
                   (else (step-stalk! enc gap dist at v chase head-for! dt roll) #f)))))
        (encounter-at-set! enc (add (encounter-at enc) (scale (add (encounter-velocity enc) (encounter-recoil enc)) dt)))
        (encounter-recoil-set! enc (scale (encounter-recoil enc) (exp (* -5.0 dt))))
        event))

    ;; Keeps its distance while it circles.
    (define (step-stalk! enc gap dist at v chase head-for! dt roll)
      (let* ((sp (encounter-species enc)) (out (direction gap)) (side (direction (cross out (if (< (abs (vector-ref out 1)) 0.9) #(0.0 1.0 0.0) #(1.0 0.0 0.0)))))
             (want (add at (scale (add (scale out (species-pref-gap sp)) (scale side (if (< dist 14.0) 2.0 0.0))) (encounter-unit enc)))))
        (head-for! (at-most (add v (scale (minus want (encounter-at enc)) 1.2)) chase) 2.5)
        (if (eq? (encounter-mood enc) 'approach)
            (when (<= dist (+ 8.5 (encounter-size enc))) (encounter-mood-set! enc 'stalk))
            (begin
              (encounter-cooldown-set! enc (max 0.0 (- (encounter-cooldown enc) dt)))
              (when (<= (encounter-cooldown enc) 0.0)
                (let ((kind (encounter-choose-move sp dist roll))) (when kind (encounter-start-move! enc kind))))))))

    (define (step-attack! enc at v chase dt roll)
      (let* ((sp (encounter-species enc)) (unit (encounter-unit enc)) (kind (encounter-move enc)) (w (encounter-windup enc)) (dur (encounter-duration enc))
             (t (+ (encounter-move-time enc) dt)) (pace (at-most v chase)) (way (direction (minus at (encounter-at enc))))
             (first? (and (>= t w) (not (encounter-fired? enc)))))
        (encounter-move-time-set! enc t)
        ;; It keeps up during the windup, which is the warning.
        (encounter-velocity-set! enc (if (and first? (eq? kind 'ram))
                                         (add pace (scale way (* unit (species-ram-lunge sp))))
                                         (ease (encounter-velocity enc) pace 2.5 dt)))
        (when first? (encounter-fired?-set! enc #t))
        (when (>= t dur)
          (clear-move! enc)
          (encounter-cooldown-set! enc (* (species-cooldown sp) (+ 0.8 (* 0.4 roll))))
          (encounter-mood-set! enc 'stalk))
        (cond ((< t w) #f)
              ((eq? kind 'breath) ; sweeps across
               (let* ((sweep (* 0.55 (- (clamp (/ (- t w) (max 1e-6 (- dur w))) 0.0 1.0) 0.5)))
                      (side (direction (cross way (if (< (abs (vector-ref way 1)) 0.9) #(0.0 1.0 0.0) #(1.0 0.0 0.0))))))
                 (list 'breath (add (scale way (cos sweep)) (scale side (sin sweep))) (* unit (species-breath-range sp)) (species-breath-dps sp))))
              ((not first?) #f)
              ((eq? kind 'ram) (list 'ram way (species-ram-damage sp)))
              (else (list 'hurl (add v (scale way (* unit (species-hurl-speed sp)))) (* unit (species-hurl-radius sp)) (species-hurl-damage sp))))))

    ;; Deals `damage` to `enc`. Returns #t only on the blow that defeats it.
    (define (encounter-hurt! enc damage)
      (if (or (eq? (encounter-mood enc) 'dead) (<= damage 0.0))
          #f
          (let ((left (max 0.0 (- (encounter-hp enc) damage))))
            (encounter-hp-set! enc left)
            (cond ((= left 0.0)
                   (encounter-mood-set! enc 'dead)
                   (clear-move! enc)
                   #t)
                  (else
                   (when (eq? (encounter-mood enc) 'approach)
                     (encounter-mood-set! enc 'stalk))
                   #f)))))

    (define (encounter-touches? enc at player-radius)
      (< (far (minus at (encounter-at enc))) (+ (encounter-radius enc) player-radius)))

    (define (encounter-breath-hits? enc event at player-radius)
      (and (pair? event) (eq? (car event) 'breath)
           (let* ((d (minus at (encounter-at enc))) (along (dot d (list-ref event 1))) (off (far (minus d (scale (list-ref event 1) along)))))
             (and (> along 0.0)
                  (< (- along player-radius) (list-ref event 2))
                  (< off (+ (* 0.35 (encounter-unit enc)) player-radius (* 0.25 along)))))))

    (define (encounter-hurl-damage enc) (species-hurl-damage (encounter-species enc)))

    (define (encounter-ram-damage enc) (species-ram-damage (encounter-species enc)))

    ;; What devouring a defeated space kaiju is worth, next to a usual one: from 0.5 to 1.5.
    (define (encounter-reward enc) (max 0.5 (min 1.5 (/ (encounter-size enc) 2.0))))))
