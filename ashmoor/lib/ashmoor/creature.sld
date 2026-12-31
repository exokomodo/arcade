;; Barrow denizens & Lovecraftian horrors: stats, organ harvest tables,
;; telegraphed windups, special attacks, stagger states, and wake-on-sight AI.
(define-library (ashmoor creature)
  (export creature-kinds roam day-hour? sleeps-at? make-creature make-body creature? creature-kind creature-name creature-id
          creature-x creature-y creature-hp creature-max-hp creature-attack creature-defense
          creature-min-damage creature-max-damage creature-scale creature-height creature-flash
          creature-alive? creature-aggro? creature-hurt! creature-heal! creature-wake! creature-scare! creature-update! creature-walk! move-with-collision footing
          creature-drops creature-harvested? creature-harvest! creature-empty! creature-restore! creature-restore-slain! creature-place!
          creature-arrows creature-lodge! creature-pull-arrows!
          creature-windup creature-windup-duration creature-winding?
          creature-stagger creature-stagger! creature-staggered?
          creature-special creature-event hymn-radius
          creature-frenzy creature-frenzy! creature-frenzied?
          creature-dodge! creature-lean creature-push! creature-knock!
          creature-tire! creature-rest! creature-breath creature-down? creature-frame)
  (import (scheme base) (scheme inexact) (ashmoor world) (ashmoor raycast))
  (begin
    ;; kind name hp attack defense min-dmg max-dmg speed reach cooldown scale windup drops
    (define creature-kinds
      '((rat "Barrow Rat" 12 45 5 2 5 1.7 0.9 1.0 0.45 0.25 (rib-knuckle))
        (skeleton "Restless Dead" 28 55 12 4 9 1.1 1.1 1.4 0.95 0.4 (rib-spine))
        (wight "Aruun the Barrow-Wight" 70 65 18 6 13 1.25 1.2 1.6 1.1 0.55 (rib-spine hollow-bell))
        (gulp-hound "Gulp-Hound" 24 54 10 4 9 1.65 1.05 1.2 0.72 0.35 (gaping-maw))
        (chitin-stalker "Chitin-Stalker" 34 60 15 5 11 1.35 1.2 1.35 0.95 0.4 (serrated-mandible chitin-shard))
        (lantern-maw "Lantern-Maw" 42 58 12 6 13 0.95 1.3 1.6 1.05 0.55 (gaping-maw ichor-sac))
        (mire-shoggoth "Mire-Shoggoth" 64 62 11 7 15 0.85 1.45 1.75 1.2 0.65 (ichor-sac coiled-tendril))
        (sunken-thrall "Sunken Thrall" 30 52 10 4 10 1.05 1.15 1.45 0.95 0.45 (rib-knuckle coiled-tendril))
        (pale-choirist "Pale Choirist" 38 64 16 5 12 1.1 1.35 1.5 1.0 0.5 (whispering-tendril hollow-bell))
        (ocular-sentinel "Ocular Sentinel" 48 68 18 6 14 0.9 1.55 1.65 1.1 0.55 (vitreous-eye chitin-shard))
        (hollow-choir "The Hollow Choir" 95 72 22 9 18 1.15 1.5 1.7 1.3 0.7 (gaping-maw vitreous-eye hollow-bell))))

    ;; kind special min-range max-range windup cooldown. Specials need line of sight.
    ;; A pounce resolves here as a dash into a strike; the rest are creature-events.
    (define specials
      '((gulp-hound pounce 2.0 4.0 0.45 4.0)
        (lantern-maw enemy-bile 2.5 6.5 0.6 3.0)
        (mire-shoggoth enemy-bile 2.5 6.5 0.75 3.5)
        (ocular-sentinel gaze-orb 2.5 7.0 0.8 3.5)
        (pale-choirist hymn 0.0 3.0 1.2 6.5)
        (hollow-choir hymn 0.0 3.0 1.4 6.0)))

    ;; Out in the open the dead walk by night, and what hunts by sight does so by day. The rest never sleep.
    (define by-night '(rat skeleton sunken-thrall pale-choirist lantern-maw))
    (define by-day '(gulp-hound chitin-stalker ocular-sentinel))
    (define (day-hour? hours) (<= 6 (- hours (* 24 (floor (/ hours 24)))) 20))
    (define (sleeps-at? kind hours) (and (memq kind (if (day-hour? hours) by-night by-day)) #t))

    ;; Wider than the range that starts a hymn, so leaving takes a real retreat.
    (define hymn-radius 3.5)

    (define pounce-speed 9.0)
    (define pounce-time 0.4)

    ;; Landed blows wear a creature out; at zero fatigue it falls.
    (define (max-fatigue-for hp) (* 0.7 hp))
    (define creature-breath 3.0) ; fatigue regained per second
    (define down-seconds 1.6)

    (define circle-pace 0.35) ; of walking speed, while waiting to attack
    ;; These run, once, on dropping to a third of their health.
    (define skittish '(rat gulp-hound sunken-thrall pale-choirist))
    (define flee-seconds 3.5)

    (define-record-type <creature>
      (%make-creature kind stats x y hp aggro cooldown flash harvested windup stagger
                      special special-cooldown event dash dash-x dash-y
                      frenzy-timer dodge dodge-side
                      knock-x knock-y fatigue down side flee fled walked arrows
                      post homing)
      creature?
      (kind creature-kind)
      (stats %stats)
      (x creature-x %x-set!)
      (y creature-y %y-set!)
      (hp creature-hp %hp-set!)
      (aggro creature-aggro? %aggro-set!)
      (cooldown %cooldown %cooldown-set!)
      (flash creature-flash %flash-set!)
      (harvested creature-harvested? %harvested-set!)
      (windup creature-windup %windup-set!)
      (stagger creature-stagger %stagger-set!)
      ;; The special being wound up, or #f during a plain windup.
      (special creature-special %special-set!)
      (special-cooldown %special-cooldown %special-cooldown-set!)
      ;; The special released by the last creature-update!, or #f.
      (event creature-event %event-set!)
      ;; Seconds of pounce left, and its unit direction.
      (dash %dash %dash-set!)
      (dash-x %dash-x %dash-x-set!)
      (dash-y %dash-y %dash-y-set!)
      (frenzy-timer creature-frenzy %frenzy-set!)
      ;; Seconds left of a dodge, and the way it goes: 1 or -1.
      (dodge %dodge %dodge-set!)
      (dodge-side %dodge-side %dodge-side-set!)
      ;; What is left of a shove, in tiles.
      (knock-x %knock-x %knock-x-set!)
      (knock-y %knock-y %knock-y-set!)
      (fatigue %fatigue %fatigue-set!)
      (down %down %down-set!) ; seconds left on the ground
      (side %side %side-set!) ; the way it circles: 1 or -1
      (flee %flee %flee-set!) ; seconds left of running away, done only once
      (fled %fled? %fled-set!)
      (walked %walked %walked-set!) ; tiles
      (arrows creature-arrows %arrows-set!) ; whole ones stuck in it, newest first
      (post %post) ; #(id x y) of its entity in the outdoor world file, or #f in a dungeon
      (homing %homing? %homing-set!)) ; called off a chase that led too far from its post

    ;; Given an entity ID, one that lives at (x, y) in the open and stays around there.
    (define (make-creature kind x y . id)
      (let ((entry (assq kind creature-kinds)))
        (unless entry (error "unknown creature kind" kind))
        (apply make-body kind (cdr entry) x y id)))

    (define (creature-id c) (and (%post c) (vector-ref (%post c) 0)))

    ;; A creature with stats of its own, listed as in creature-kinds from the name on.
    (define (make-body kind stats x y . id)
      (%make-creature kind stats x y (list-ref stats 1) #f 0.5 0.0 #f 0.0 0.0
                      #f 2.0 #f 0.0 0.0 0.0 0.0 0.0 1
                      0.0 0.0 (max-fatigue-for (list-ref stats 1)) 0.0
                      (if (even? (exact (floor (+ x y)))) 1 -1) 0.0 #f 0.0 '()
                      (and (pair? id) (vector (car id) x y)) #f))

    ;; Shooters advance at half pace while the target is in their firing band.
    (define (walk-speed c dist)
      (let ((sp (usable-special c)))
        (if (and sp
                 (memq (list-ref sp 1) '(enemy-bile gaze-orb))
                 (<= (list-ref sp 2) dist (list-ref sp 3)))
            (* 0.5 (speed c))
            (speed c))))

    (define (stat c i) (list-ref (%stats c) i))
    (define (creature-name c) (stat c 0))
    (define (creature-max-hp c) (stat c 1))
    (define (creature-attack c) (stat c 2))
    (define (creature-defense c) (stat c 3))
    (define (creature-min-damage c) (stat c 4))
    (define (creature-max-damage c) (stat c 5))
    (define (speed c) (stat c 6))
    (define (reach c) (stat c 7))
    (define (attack-cooldown c) (stat c 8))
    (define (creature-scale c) (stat c 9))
    ;; Height in tiles now: about as low as its picture when crouched or fallen.
    (define (creature-height c)
      (* (creature-scale c)
         (cond ((creature-down? c) 0.4)
               ((eq? (creature-special c) 'pounce) 0.65)
               (else 1.0))))
    ;; Length of the windup in progress; the melee windup when idle.
    (define (creature-windup-duration c)
      (if (creature-special c) (list-ref (special-of c) 4) (stat c 10)))
    (define (creature-drops c) (stat c 11))

    (define (special-of c) (assq (creature-kind c) specials))

    ;; A frenzied horror can still pounce, but is too maddened to spit, gaze, or
    ;; sing: those only ever strike the player, and it may be after another horror.
    (define (usable-special c)
      (let ((sp (special-of c)))
        (and sp
             (or (not (creature-frenzied? c)) (eq? (list-ref sp 1) 'pounce))
             sp)))

    (define (interrupt! c)
      (%windup-set! c 0.0)
      (%special-set! c #f)
      (%dash-set! c 0.0))

    (define (creature-alive? c) (> (creature-hp c) 0))
    (define (creature-winding? c) (> (creature-windup c) 0.0))
    (define (creature-staggered? c) (> (creature-stagger c) 0.0))
    (define (creature-down? c) (> (%down c) 0.0))
    (define (creature-frenzied? c) (> (creature-frenzy c) 0.0))

    (define (creature-hurt! c amount)
      (%hp-set! c (max 0 (- (creature-hp c) amount)))
      (%aggro-set! c #t)
      (%homing-set! c #f)
      (%flash-set! c 0.2)
      (when (and (creature-alive? c)
                 (not (%fled? c))
                 (memq (creature-kind c) skittish)
                 (<= (* 3 (creature-hp c)) (creature-max-hp c)))
        (%fled-set! c #t)
        (%flee-set! c flee-seconds)
        (interrupt! c))
      (when (= (creature-hp c) 0)
        (interrupt! c)
        (%down-set! c 0.0)
        (%stagger-set! c 0.0)
        (%frenzy-set! c 0.0)))

    ;; Sets a living creature on the player, seen or not.
    (define (creature-wake! c)
      (when (creature-alive? c) (%aggro-set! c #t)))

    ;; Has a living creature run from its target for the next moments.
    (define (creature-scare! c)
      (when (creature-alive? c)
        (%flee-set! c flee-seconds)
        (interrupt! c)))

    (define (creature-heal! c amount)
      (when (creature-alive? c)
        (%hp-set! c (min (creature-max-hp c) (+ (creature-hp c) amount)))))

    ;; Harvests organ parts once from a slain creature; returns '() otherwise.
    (define (creature-harvest! c)
      (if (creature-alive? c) '() (creature-empty! c)))

    ;; Takes what a body holds, dead or alive.
    (define (creature-empty! c)
      (if (creature-harvested? c)
          '()
          (begin
            (%harvested-set! c #t)
            (creature-drops c))))

    ;; Puts a living creature back as a save left it.
    (define (creature-restore! c x y hp aggro? . emptied?)
      (%x-set! c x)
      (%y-set! c y)
      (%hp-set! c (min hp (creature-max-hp c)))
      (%aggro-set! c aggro?)
      (when (pair? emptied?) (%harvested-set! c (car emptied?))))

    ;; Puts a creature somewhere, whatever is in between.
    (define (creature-place! c x y)
      (%x-set! c x)
      (%y-set! c y))

    (define (creature-lodge! c arrow)
      (%arrows-set! c (cons arrow (creature-arrows c))))

    ;; Takes back every arrow stuck in a creature.
    (define (creature-pull-arrows! c)
      (let ((arrows (creature-arrows c)))
        (%arrows-set! c '())
        arrows))

    ;; Lays a creature dead where a save left its corpse.
    (define (creature-restore-slain! c x y harvested?)
      (%x-set! c x)
      (%y-set! c y)
      (%hp-set! c 0)
      (%harvested-set! c harvested?))

    ;; Staggers a living creature for duration seconds and interrupts any windup or pounce.
    (define (creature-stagger! c duration)
      (when (and (creature-alive? c) (> duration 0))
        (%stagger-set! c (max (creature-stagger c) duration))
        (interrupt! c)))

    ;; Drains a standing creature's fatigue. #t if that knocks it down.
    (define (creature-tire! c amount)
      (and (creature-alive? c)
           (not (creature-down? c))
           (begin
             (%fatigue-set! c (- (%fatigue c) amount))
             (<= (%fatigue c) 0))
           (begin
             (%fatigue-set! c (max-fatigue-for (creature-max-hp c)))
             (%down-set! c down-seconds)
             (interrupt! c)
             #t)))

    ;; Gives back fatigue beyond what creature-update! does, or takes it if negative,
    ;; without knocking the creature down.
    (define (creature-rest! c amount)
      (%fatigue-set! c (max 0.1 (min (max-fatigue-for (creature-max-hp c)) (+ (%fatigue c) amount)))))

    ;; Shoves a living creature by (dx, dy) tiles over the next moments.
    (define (creature-knock! c dx dy)
      (when (creature-alive? c)
        (%knock-x-set! c (+ (%knock-x c) dx))
        (%knock-y-set! c (+ (%knock-y c) dy))))

    ;; Maddens a living creature for duration seconds. The caller picks its target.
    (define (creature-frenzy! c duration)
      (when (and (creature-alive? c) (> duration 0))
        (%frenzy-set! c (max (creature-frenzy c) duration))
        (%aggro-set! c #t)))

    ;; Shows a living creature slipping a blow. The creature does not really move.
    (define dodge-seconds 0.35)
    (define (creature-dodge! c)
      (when (creature-alive? c)
        (%dodge-side-set! c (- (%dodge-side c)))
        (%dodge-set! c dodge-seconds)))

    ;; How far aside the creature is leaning, from -1 to 1.
    (define (creature-lean c)
      (if (creature-alive? c)
          (* (%dodge-side c) (sin (* 3.14159 (/ (%dodge c) dodge-seconds))))
          0.0))

    (define radius 0.25)

    ;; Whether a body whose feet are z up fits at (x, y): over whatever is no higher.
    (define (clear? w x y z)
      (define (open? x y) (or (not (solid? w x y)) (<= (ground-height w x y) z)))
      (and (open? (- x radius) (- y radius)) (open? (+ x radius) (- y radius))
           (open? (- x radius) (+ y radius)) (open? (+ x radius) (+ y radius))))

    ;; How high up a body at (x, y) stands: on the highest thing under any of it.
    (define (footing w x y)
      (define (under x y)
        (let ((h (ground-height w x y))) (if (< h 1e30) h 0.0)))
      (max (under (- x radius) (- y radius)) (under (+ x radius) (- y radius))
           (under (- x radius) (+ y radius)) (under (+ x radius) (+ y radius))))

    ;; Moves along each axis separately so bodies slide along walls. The body's feet are on
    ;; the ground, or as high as given. Returns the new position as a pair.
    (define (move-with-collision w x y dx dy . feet)
      (let* ((z (if (pair? feet) (car feet) 0.0))
             (nx (if (clear? w (+ x dx) y z) (+ x dx) x))
             (ny (if (clear? w nx (+ y dy) z) (+ y dy) y)))
        (cons nx ny)))

    ;; Moves a creature in steps too short to cross a wall.
    (define (creature-push! c w dx dy)
      (let* ((n (max 1 (exact (ceiling (/ (sqrt (+ (* dx dx) (* dy dy))) 0.1)))))
             (sx (/ dx n)) (sy (/ dy n)))
        (do ((i 0 (+ i 1))) ((= i n))
          (let ((p (move-with-collision w (creature-x c) (creature-y c) sx sy)))
            (%x-set! c (car p))
            (%y-set! c (cdr p))))))

    (define step-tiles 0.3) ; walked between changes of frame

    ;; The picture that shows what the creature is doing; see (ashmoor creature_art).
    (define (creature-frame c)
      (cond ((or (not (creature-alive? c)) (creature-down? c)) 'corpse)
            ((or (creature-staggered? c) (> (creature-flash c) 0.0)) 'hurt)
            ((or (creature-winding? c) (> (%dash c) 0.0)) 'attack)
            ((even? (exact (floor (/ (%walked c) step-tiles)))) 'walk-1)
            (else 'walk-2)))

    ;; Walks (dx, dy). #f if something took most of the step.
    (define (stride! c w dx dy)
      (let ((x (creature-x c)) (y (creature-y c)))
        (creature-push! c w dx dy)
        (let* ((mx (- (creature-x c) x)) (my (- (creature-y c) y))
               (moved (sqrt (+ (* mx mx) (* my my)))))
          (%walked-set! c (+ (%walked c) moved))
          (>= moved (* 0.5 (sqrt (+ (* dx dx) (* dy dy))))))))

    (define creature-walk! stride!) ; for the guards' beat

    ;; A shove starts fast and dies away.
    (define (glide! c dt w)
      (let ((kx (%knock-x c)) (ky (%knock-y c)))
        (unless (and (= kx 0) (= ky 0))
          (let ((left (if (< (+ (abs kx) (abs ky)) 0.005) 0.0 (exp (* -14 dt)))))
            (creature-push! c w (* (- 1 left) kx) (* (- 1 left) ky))
            (%knock-x-set! c (* left kx))
            (%knock-y-set! c (* left ky))))))

    ;; True when the creature's special is ready and the target is in its band.
    (define (special-ready? c w px py pz dist)
      (let ((sp (usable-special c)))
        (and sp
             (<= (%special-cooldown c) 0.0)
             (<= (list-ref sp 2) dist (list-ref sp 3))
             (line-of-sight? w (creature-x c) (creature-y c) px py 0.5 (+ 0.5 pz)))))

    ;; Dashes for up to dt in short steps, so a slow frame cannot cross a wall or
    ;; the target. Returns #t when the pounce reaches the target.
    (define (dash! c dt w px py pz)
      (let loop ((left (min dt (%dash c))))
        (let ((dx (- px (creature-x c))) (dy (- py (creature-y c))))
          (cond
            ((<= (sqrt (+ (* dx dx) (* dy dy) (* pz pz))) (* 0.8 (reach c)))
             (%dash-set! c 0.0)
             #t)
            ((<= left 0.0) #f)
            (else
             (let* ((t (min left 0.02))
                    (step (* pounce-speed t))
                    (p (move-with-collision w (creature-x c) (creature-y c)
                                            (* step (%dash-x c)) (* step (%dash-y c)))))
               (%x-set! c (car p))
               (%y-set! c (cdr p))
               (%dash-set! c (max 0.0 (- (%dash c) t)))
               (loop (- left t))))))))

    ;; Ends a windup. Returns #t for a melee strike that connects; specials
    ;; start their dash or post their event instead.
    (define (release! c dx dy dist)
      (let ((special (creature-special c)))
        (%windup-set! c 0.0)
        (%special-set! c #f)
        (%cooldown-set! c (attack-cooldown c))
        (case special
          ((#f) (<= dist (* 1.15 (reach c))))
          ((pounce)
           (let ((d (max dist 0.001)))
             (%dash-set! c pounce-time)
             (%dash-x-set! c (/ dx d))
             (%dash-y-set! c (/ dy d))
             #f))
          (else (%event-set! c special) #f))))

    (define roam 16) ; tiles from its post that a creature in the open will go

    ;; Walks a creature that is after nobody back to its post.
    ;; ponytail: in a straight line, sliding along walls; it stays wherever that gets it stuck
    (define (go-home! c dt w)
      (let ((post (%post c)))
        (when post
          (let* ((dx (- (vector-ref post 1) (creature-x c))) (dy (- (vector-ref post 2) (creature-y c)))
                 (left (sqrt (+ (* dx dx) (* dy dy)))))
            (if (or (< left 0.5)
                    (not (stride! c w (* (speed c) dt (/ dx left)) (* (speed c) dt (/ dy left)))))
                (%homing-set! c #f))))))

    (define (too-far-from-post? c)
      (let ((post (%post c)))
        (and post
             (> (+ (square (- (creature-x c) (vector-ref post 1))) (square (- (creature-y c) (vector-ref post 2))))
                (square roam)))))

    ;; Steps the creature toward (px, py), and pz up if given, with telegraphed windups and stagger. It
    ;; circles between attacks, and may run when badly hurt.
    ;; Returns #t when a melee strike or pounce lands; see creature-event for
    ;; the other specials.
    (define (creature-update! c dt w px py . up)
      (define pz (if (pair? up) (car up) 0.0))
      (%event-set! c #f)
      (%flash-set! c (max 0.0 (- (creature-flash c) dt)))
      (%dodge-set! c (max 0.0 (- (%dodge c) dt)))
      (%cooldown-set! c (max 0.0 (- (%cooldown c) dt)))
      (%special-cooldown-set! c (max 0.0 (- (%special-cooldown c) dt)))
      (%stagger-set! c (max 0.0 (- (creature-stagger c) dt)))
      (%frenzy-set! c (max 0.0 (- (creature-frenzy c) dt)))
      (%down-set! c (max 0.0 (- (%down c) dt)))
      (%flee-set! c (max 0.0 (- (%flee c) dt)))
      (%fatigue-set! c (min (max-fatigue-for (creature-max-hp c)) (+ (%fatigue c) (* creature-breath dt))))
      (when (creature-alive? c) (glide! c dt w))
      (cond
        ((or (not (creature-alive? c)) (creature-staggered? c) (creature-down? c))
         (interrupt! c)
         #f)
        (else
         (let* ((dx (- px (creature-x c))) (dy (- py (creature-y c)))
                (dist (sqrt (+ (* dx dx) (* dy dy) (* pz pz)))))
           (when (and (not (creature-aggro? c)) (not (%homing? c)) (< dist 8)
                      (line-of-sight? w (creature-x c) (creature-y c) px py 0.5 (+ 0.5 pz)))
             (%aggro-set! c #t))
           (when (too-far-from-post? c) (%homing-set! c #t))
           (when (or (> dist 14) (%homing? c))
             (%aggro-set! c #f)
             (interrupt! c))
           (unless (creature-aggro? c) (go-home! c dt w))
           (and (creature-aggro? c)
                (cond
                  ((and (> (%flee c) 0.0) (> dist 0.001) (not (creature-frenzied? c)))
                   (let ((step (/ (* (speed c) dt) dist)))
                     ;; Cornered, it turns to fight.
                     (unless (stride! c w (- (* step dx)) (- (* step dy)))
                       (%flee-set! c 0.0)))
                   #f)
                  ((> (%dash c) 0.0) (dash! c dt w px py pz))
                  ((creature-winding? c)
                   (let ((remaining (- (creature-windup c) dt)))
                     (if (<= remaining 0.0)
                         (release! c dx dy dist)
                         (begin
                           (%windup-set! c remaining)
                           #f))))
                  ((special-ready? c w px py pz dist)
                   (let ((sp (special-of c)))
                     (%special-set! c (list-ref sp 1))
                     (%windup-set! c (list-ref sp 4))
                     (%special-cooldown-set! c (list-ref sp 5))
                     #f))
                  ((> dist (* 0.8 (reach c)))
                   (let ((step (/ (* (walk-speed c dist) dt) dist)))
                     (stride! c w (* step dx) (* step dy))
                     #f))
                  ((<= (%cooldown c) 0.0)
                   (let ((wd (creature-windup-duration c)))
                     (if (<= wd 0.0)
                         (begin (%cooldown-set! c (attack-cooldown c)) #t)
                         (begin (%windup-set! c wd) #f))))
                  (else
                   (let ((step (/ (* circle-pace (speed c) (%side c) dt) (max dist 0.001))))
                     (unless (stride! c w (- (* step dy)) (* step dx))
                       (%side-set! c (- (%side c)))))
                   #f)))))))))
