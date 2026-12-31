;; Space-dwelling kaiju encounters on the (kaiju space) flight plane.
;; Coordinates are in body heights at takeoff: x is lateral within [-lane, lane],
;; and y is progress along [0, trip-length].
(define-library (kaiju encounter)
  (export encounter-species-list species-size species-max-hp
          make-encounter encounter?
          encounter-species encounter-x encounter-y encounter-vx encounter-vy
          encounter-hp encounter-max-hp encounter-mood encounter-move
          encounter-move-time encounter-windup encounter-duration
          encounter-cooldown encounter-size
          encounter-recoil encounter-recoil-x encounter-recoil-y
          encounter-spawn-y
          encounter-winding? encounter-progress encounter-active? encounter-dead?
          encounter-choose-move encounter-start-move!
          encounter-spawn-for-trip encounter-step!
          encounter-hurt! apply-recoil encounter-recoil!
          encounter-touches? encounter-breath-hits? encounter-hurl-damage
          encounter-reward encounter->list list->encounter)
  (import (scheme base) (scheme inexact)
          (only (kaiju world) hash)
          (only (kaiju space) trip-length lane))
  (begin
    (define encounter-species-list '(void-stalker nebula-leviathan moon-wurm))

    ;; #(size max-hp speed-x speed-y pref-gap attack-range
    ;;   ram-windup ram-dur breath-windup breath-dur hurl-windup hurl-dur
    ;;   base-cooldown ram-dmg breath-dps breath-range
    ;;   hurl-speed hurl-radius hurl-dmg ram-lunge-speed)
    (define (species-spec species)
      (case species
        ((void-stalker)
         #(1.1 80.0 5.2 3.1 3.8 7.5
           0.55 0.95 0.75 1.75 0.65 1.05
           1.1 13.0 8.0 5.5
           8.0 0.45 9.0 7.5))
        ((nebula-leviathan)
         #(1.75 130.0 3.4 2.6 5.5 9.5
           0.75 1.25 0.85 2.15 0.75 1.20
           1.4 15.0 12.0 8.5
           7.0 0.75 11.0 5.5))
        ((moon-wurm)
         ;; Huge enough in the flight plane (diameter 6.4 takeoff heights) to be mistaken for a moon.
         #(3.2 200.0 2.1 2.2 7.0 12.0
           0.95 1.55 1.05 2.45 0.85 1.35
           1.7 20.0 14.0 10.5
           6.5 1.25 16.0 4.5))
        (else (error "unknown space kaiju species" species))))

    (define (spec-ref species i) (vector-ref (species-spec species) i))
    (define (species-size species) (spec-ref species 0))
    (define (species-max-hp species) (spec-ref species 1))
    (define (species-speed-x species) (spec-ref species 2))
    (define (species-speed-y species) (spec-ref species 3))
    (define (species-pref-gap species) (spec-ref species 4))
    (define (species-attack-range species) (spec-ref species 5))
    (define (species-cooldown species) (spec-ref species 12))
    (define (species-ram-damage species) (spec-ref species 13))
    (define (species-breath-dps species) (spec-ref species 14))
    (define (species-breath-range species) (spec-ref species 15))
    (define (species-hurl-speed species) (spec-ref species 16))
    (define (species-hurl-radius species) (spec-ref species 17))
    (define (species-hurl-damage species) (spec-ref species 18))
    (define (species-ram-lunge species) (spec-ref species 19))

    (define (move-windup species kind)
      (case kind
        ((ram) (spec-ref species 6))
        ((breath) (spec-ref species 8))
        ((hurl) (spec-ref species 10))
        (else 0.0)))

    (define (move-duration species kind)
      (case kind
        ((ram) (spec-ref species 7))
        ((breath) (spec-ref species 9))
        ((hurl) (spec-ref species 11))
        (else 0.0)))

    (define (clamp x lo hi) (max lo (min hi x)))
    (define (ease from to rate dt) (+ from (* (- to from) (- 1.0 (exp (- (* rate dt)))))))

    (define (unit-dir dx dy)
      (let ((dist (sqrt (+ (square dx) (square dy)))))
        (if (> dist 1e-6)
            (values (/ dx dist) (/ dy dist) dist)
            (values 0.0 -1.0 0.0))))

    (define-record-type <encounter>
      (%make-encounter species x y vx vy hp max-hp mood move move-time windup duration
                       cooldown size recoil-x recoil-y fired? spawn-y)
      encounter?
      (species encounter-species)
      (x encounter-x encounter-x-set!)
      (y encounter-y encounter-y-set!)
      (vx encounter-vx encounter-vx-set!)
      (vy encounter-vy encounter-vy-set!)
      (hp encounter-hp encounter-hp-set!)
      (max-hp encounter-max-hp)
      (mood encounter-mood encounter-mood-set!)           ; 'approach, 'stalk, 'attack, 'retreat, 'dead
      (move encounter-move encounter-move-set!)           ; 'ram, 'breath, 'hurl, or #f
      (move-time encounter-move-time encounter-move-time-set!)
      (windup encounter-windup encounter-windup-set!)
      (duration encounter-duration encounter-duration-set!)
      (cooldown encounter-cooldown encounter-cooldown-set!)
      (size encounter-size)
      (recoil-x encounter-recoil-x encounter-recoil-x-set!)
      (recoil-y encounter-recoil-y encounter-recoil-y-set!)
      (fired? encounter-fired? encounter-fired?-set!)
      (spawn-y encounter-spawn-y))

    ;; For snapshots, in the order of the fields.
    (define (encounter->list e)
      (map (lambda (field) (field e))
           (list encounter-species encounter-x encounter-y encounter-vx encounter-vy encounter-hp encounter-max-hp encounter-mood
                 encounter-move encounter-move-time encounter-windup encounter-duration encounter-cooldown encounter-size
                 encounter-recoil-x encounter-recoil-y encounter-fired? encounter-spawn-y)))
    (define (list->encounter fields) (apply %make-encounter fields))

    (define (make-encounter species x y)
      (let ((hp (species-max-hp species))
            (size (species-size species)))
        (%make-encounter species x y 0.0 0.0 hp hp 'approach #f 0.0 0.0 0.0
                         0.9 size 0.0 0.0 #f y)))

    (define (encounter-recoil enc)
      (vector (encounter-recoil-x enc) (encounter-recoil-y enc)))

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

    ;; Deterministic spawn: returns #f (quiet trip) or a single <encounter>.
    (define (encounter-spawn-for-trip seed from-idx to-idx height)
      (let* ((s (to-hash-int seed))
             (f (to-hash-int from-idx))
             (t (to-hash-int to-idx))
             (hb (max 1 (to-hash-int height)))
             (r0 (hash s 911 f t hb 0)))
        (if (> r0 0.75)
            #f
            (let* ((r1 (hash s 911 f t hb 1))
                   (species
                    (cond ((< height 500.0)
                           (cond ((< r1 0.55) 'void-stalker)
                                 ((< r1 0.85) 'nebula-leviathan)
                                 (else 'moon-wurm)))
                          ((< height 1500.0)
                           (cond ((< r1 0.30) 'void-stalker)
                                 ((< r1 0.70) 'nebula-leviathan)
                                 (else 'moon-wurm)))
                          (else
                           (cond ((< r1 0.20) 'void-stalker)
                                 ((< r1 0.50) 'nebula-leviathan)
                                 (else 'moon-wurm)))))
                   (spawn-y (+ 38.0 (* 44.0 (hash s 911 f t hb 2))))
                   (side (if (< (hash s 911 f t hb 3) 0.5) -1.0 1.0))
                   (spawn-x (* side (+ 6.0 (* 6.0 (hash s 911 f t hb 4))))))
              (make-encounter species spawn-x spawn-y)))))

    ;; Equal-and-opposite impulse pushing player (fx, fy) and encounter (ex, ey) apart.
    ;; Returns 4 values: player-rx player-ry encounter-rx encounter-ry.
    (define (apply-recoil fx fy ex ey push)
      (call-with-values (lambda () (unit-dir (- fx ex) (- fy ey)))
        (lambda (ux uy _dist)
          (values (* ux push) (* uy push) (* (- ux) push) (* (- uy) push)))))

    ;; Applies mutual recoil to `enc` and returns player recoil (values prx pry).
    (define (encounter-recoil! enc fx fy push)
      (call-with-values (lambda () (apply-recoil fx fy (encounter-x enc) (encounter-y enc) push))
        (lambda (prx pry erx ery)
          (encounter-recoil-x-set! enc (+ (encounter-recoil-x enc) erx))
          (encounter-recoil-y-set! enc (+ (encounter-recoil-y enc) ery))
          (values prx pry))))

    (define (encounter-choose-move species dx dy dist roll)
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
             (cond ((and (< (abs dx) 3.5) (< dist 8.5) (< roll 0.65)) 'breath)
                   ((< dist 4.5) (if (< roll 0.65) 'ram 'breath))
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

    (define (escape-gap enc) (+ 12.0 (* 1.5 (encounter-size enc))))

    ;; Advance the encounter by dt seconds against a player at (flight-x, flight-y) moving at flight-vy.
    ;; Returns #f, (ram dx dy dmg), (breath dx dy range dps), or (hurl vx vy radius).
    (define (encounter-step! enc flight-x flight-y flight-vy dt roll)
      (let* ((sp (encounter-species enc))
             (size (encounter-size enc))
             (sx (species-speed-x sp))
             (sy (species-speed-y sp))
             (pref-gap (species-pref-gap sp))
             (range (species-attack-range sp))
             (decay (exp (- (* 5.0 dt)))))
        ;; Integrate and decay any recoil impulse in every mood.
        (encounter-x-set! enc (+ (encounter-x enc) (* (encounter-recoil-x enc) dt)))
        (encounter-y-set! enc (+ (encounter-y enc) (* (encounter-recoil-y enc) dt)))
        (encounter-recoil-x-set! enc (* (encounter-recoil-x enc) decay))
        (encounter-recoil-y-set! enc (* (encounter-recoil-y enc) decay))
        (case (encounter-mood enc)
          ((dead)
           (encounter-vx-set! enc (ease (encounter-vx enc) 0.0 3.0 dt))
           (encounter-vy-set! enc (ease (encounter-vy enc) 0.0 3.0 dt))
           (encounter-x-set! enc (+ (encounter-x enc) (* (encounter-vx enc) dt)))
           (encounter-y-set! enc (+ (encounter-y enc) (* (encounter-vy enc) dt)))
           #f)
          ((retreat)
           (let ((out-vx (if (>= (encounter-x enc) 0.0) 4.0 -4.0)))
             (encounter-vx-set! enc (ease (encounter-vx enc) out-vx 2.0 dt))
             (encounter-vy-set! enc (ease (encounter-vy enc) 0.4 2.0 dt))
             (encounter-x-set! enc (+ (encounter-x enc) (* (encounter-vx enc) dt)))
             (encounter-y-set! enc (+ (encounter-y enc) (* (encounter-vy enc) dt)))
             #f))
          (else
           ;; Outrunning far ahead through the belt or nearing the destination triggers retreat.
           (if (or (> (- flight-y (encounter-y enc)) (escape-gap enc))
                   (>= flight-y (- trip-length 10.0)))
               (begin
                 (encounter-mood-set! enc 'retreat)
                 (clear-move! enc)
                 #f)
               (case (encounter-mood enc)
                 ((approach)
                  (step-approach! enc flight-x flight-y sx sy pref-gap size dt)
                  #f)
                 ((stalk)
                  (step-stalk! enc sp flight-x flight-y flight-vy sx sy pref-gap size range dt roll)
                  #f)
                 ((attack)
                  (step-attack! enc sp flight-x flight-y flight-vy sx sy dt roll))
                 (else #f)))))))

    (define (step-approach! enc flight-x flight-y sx sy pref-gap size dt)
      (if (> (- (encounter-y enc) flight-y) 18.0)
          (begin
            (encounter-vx-set! enc (ease (encounter-vx enc) 0.0 2.5 dt))
            (encounter-vy-set! enc (ease (encounter-vy enc) 0.0 2.5 dt))
            (encounter-x-set! enc (+ (encounter-x enc) (* (encounter-vx enc) dt)))
            (encounter-y-set! enc (+ (encounter-y enc) (* (encounter-vy enc) dt))))
          (let* ((side (if (< (encounter-x enc) flight-x) -1.0 1.0))
                 (want-x (clamp (+ flight-x (* side (+ 2.5 size))) (- lane) lane))
                 (want-y (+ flight-y pref-gap))
                 (tvx (clamp (* 1.6 (- want-x (encounter-x enc))) (- sx) sx))
                 (tvy (clamp (* 1.4 (- want-y (encounter-y enc))) (- sy) sy)))
            (encounter-vx-set! enc (ease (encounter-vx enc) tvx 3.0 dt))
            (encounter-vy-set! enc (ease (encounter-vy enc) tvy 2.5 dt))
            (encounter-x-set! enc (clamp (+ (encounter-x enc) (* (encounter-vx enc) dt)) (- lane) lane))
            (encounter-y-set! enc (+ (encounter-y enc) (* (encounter-vy enc) dt)))
            (let* ((dx (- flight-x (encounter-x enc)))
                   (dy (- flight-y (encounter-y enc)))
                   (dist (sqrt (+ (square dx) (square dy)))))
              (when (or (<= dist (+ 8.5 size))
                        (and (<= (abs dy) (+ pref-gap 2.0))
                             (<= (abs dx) 7.0)))
                (encounter-mood-set! enc 'stalk))))))

    (define (step-stalk! enc sp flight-x flight-y flight-vy sx sy pref-gap size range dt roll)
      (encounter-cooldown-set! enc (max 0.0 (- (encounter-cooldown enc) dt)))
      (let* ((weave (* (+ 1.5 size) (sin (* 0.35 (+ (encounter-y enc) (* 4.0 roll))))))
             (want-x (clamp (+ flight-x weave) (- lane) lane))
             (want-y (+ flight-y pref-gap))
             (tvx (clamp (* 1.6 (- want-x (encounter-x enc))) (- sx) sx))
             (tvy (clamp (+ flight-vy (* 1.2 (- want-y (encounter-y enc)))) (- sy) sy)))
        (encounter-vx-set! enc (ease (encounter-vx enc) tvx 3.0 dt))
        (encounter-vy-set! enc (ease (encounter-vy enc) tvy 2.5 dt))
        (encounter-x-set! enc (clamp (+ (encounter-x enc) (* (encounter-vx enc) dt)) (- lane) lane))
        (encounter-y-set! enc (+ (encounter-y enc) (* (encounter-vy enc) dt)))
        (let* ((dx (- flight-x (encounter-x enc)))
               (dy (- flight-y (encounter-y enc)))
               (dist (sqrt (+ (square dx) (square dy)))))
          (when (and (<= (encounter-cooldown enc) 0.0)
                     (<= dist range))
            (let ((kind (encounter-choose-move sp dx dy dist roll)))
              (when kind (encounter-start-move! enc kind)))))))

    (define (step-attack! enc sp flight-x flight-y flight-vy sx sy dt roll)
      (let* ((kind (encounter-move enc))
             (w (encounter-windup enc))
             (dur (encounter-duration enc))
             (t (+ (encounter-move-time enc) dt))
             (pace-y (min flight-vy sy)))
        (encounter-move-time-set! enc t)
        (call-with-values (lambda () (unit-dir (- flight-x (encounter-x enc))
                                               (- flight-y (encounter-y enc))))
          (lambda (ux uy dist)
            (let ((event
                   (if (< t w)
                       (begin
                         ;; Telegraph / windup tracks gently without snapping.
                         (encounter-vx-set! enc (ease (encounter-vx enc)
                                                      (clamp (* 0.8 (- flight-x (encounter-x enc)))
                                                             (* -0.5 sx) (* 0.5 sx))
                                                      2.5 dt))
                         (encounter-vy-set! enc (ease (encounter-vy enc) pace-y 2.5 dt))
                         #f)
                       (case kind
                         ((ram)
                          (if (not (encounter-fired? enc))
                              (let ((lunge (species-ram-lunge sp)))
                                (encounter-fired?-set! enc #t)
                                (encounter-vx-set! enc (* ux lunge))
                                (encounter-vy-set! enc (+ (* 0.5 pace-y) (* uy lunge)))
                                (list 'ram ux uy (species-ram-damage sp)))
                              (begin
                                (encounter-vx-set! enc (ease (encounter-vx enc) 0.0 3.0 dt))
                                (encounter-vy-set! enc (ease (encounter-vy enc) pace-y 2.5 dt))
                                #f)))
                         ((breath)
                          (let* ((frac (clamp (/ (- t w) (max 1e-6 (- dur w))) 0.0 1.0))
                                 (sweep (* 0.55 (- frac 0.5)))
                                 (cs (cos sweep))
                                 (sn (sin sweep))
                                 (bx (- (* ux cs) (* uy sn)))
                                 (by (+ (* ux sn) (* uy cs))))
                            (encounter-vx-set! enc (ease (encounter-vx enc) 0.0 3.0 dt))
                            (encounter-vy-set! enc (ease (encounter-vy enc) pace-y 2.5 dt))
                            (list 'breath bx by (species-breath-range sp) (species-breath-dps sp))))
                         ((hurl)
                          (if (not (encounter-fired? enc))
                              (let* ((hs (species-hurl-speed sp))
                                     (lead (min 0.6 (/ dist hs)))
                                     (ldx (- flight-x (encounter-x enc)))
                                     (ldy (- (+ flight-y (* flight-vy lead)) (encounter-y enc))))
                                (encounter-fired?-set! enc #t)
                                (encounter-vx-set! enc (ease (encounter-vx enc) 0.0 3.0 dt))
                                (encounter-vy-set! enc (ease (encounter-vy enc) pace-y 2.5 dt))
                                (call-with-values (lambda () (unit-dir ldx ldy))
                                  (lambda (hx hy _ldist)
                                    (list 'hurl (* hx hs) (* hy hs) (species-hurl-radius sp)))))
                              (begin
                                (encounter-vx-set! enc (ease (encounter-vx enc) 0.0 3.0 dt))
                                (encounter-vy-set! enc (ease (encounter-vy enc) pace-y 2.5 dt))
                                #f)))
                         (else #f)))))
              (encounter-x-set! enc (clamp (+ (encounter-x enc) (* (encounter-vx enc) dt)) (- lane) lane))
              (encounter-y-set! enc (+ (encounter-y enc) (* (encounter-vy enc) dt)))
              (when (>= t dur)
                (clear-move! enc)
                (encounter-cooldown-set! enc (* (species-cooldown sp) (+ 0.8 (* 0.4 roll))))
                (encounter-mood-set! enc 'stalk))
              event)))))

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

    (define (encounter-touches? enc fx fy player-radius)
      (< (+ (square (- fx (encounter-x enc)))
            (square (- fy (encounter-y enc))))
         (square (+ (encounter-size enc) player-radius))))

    (define (encounter-breath-hits? enc event fx fy player-radius)
      (if (not (and (pair? event) (eq? (car event) 'breath)))
          #f
          (let* ((bx (list-ref event 1))
                 (by (list-ref event 2))
                 (range (list-ref event 3))
                 (rx (- fx (encounter-x enc)))
                 (ry (- fy (encounter-y enc)))
                 (along (+ (* rx bx) (* ry by)))
                 (perp (abs (- (* rx by) (* ry bx)))))
            (and (> along 0.0)
                 (< (- along player-radius) range)
                 (< perp (+ 0.35 player-radius (* 0.25 along)))))))

    (define (encounter-hurl-damage enc) (species-hurl-damage (encounter-species enc)))

    ;; Devouring a defeated space kaiju returns (values height-mult bonus-meal).
    (define (encounter-reward enc player-height)
      (let* ((taper (+ 0.75 (* 0.25 (min 1.0 (/ 500.0 (max 8.0 player-height))))))
             (size (encounter-size enc))
             (height-mult (+ 1.0 (* (min 0.40 (* 0.13 size)) taper)))
             (bonus-meal (min 0.10 (* 0.032 size taper))))
        (values height-mult bonus-meal)))))
