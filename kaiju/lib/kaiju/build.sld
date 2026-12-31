;; Kaiju builds: body proportions, modular parts, paint palettes, budgets, presets, and derived stats.
(define-library (kaiju build)
  (export build? make-build default-build build-equal?
          build-bulk build-legs build-tail build-jaw
          build-crest build-claws build-back build-tail-tip build-breath build-stance
          build-hide-idx build-belly-idx build-plate-idx
          build-part build-with-prop build-with-part build-with-paint
          part-slots slot-label parts-for-slot
          part-id part-label part-cost part-stage part-summary find-part
          stage-budget build-cost build-min-stage build-valid? can-equip? build-fit-stage
          hide-palette belly-palette plate-palette build-skin breath-colors
          stats? build-stats
          stats-walk stats-jump stats-damage-taken stats-rival-melee-taken
          stats-claw-power stats-claw-reach stats-tail-power stats-tail-reach
          stats-slam-power stats-slam-reach stats-swing-speed stats-eat-reach
          stats-breath-power stats-breath-length stats-breath-width
          stats-breath-drain stats-breath-refill stats-breath-nutrition
          stats-frost-slow? stats-glide? stats-regen stats-alert-rate
          stats-space-speed stats-dodge-rate
          build-ratings build-presets random-build rival-build-for)
  (import (scheme base) (scheme inexact))
  (begin
    (define (clamp x lo hi) (max lo (min hi x)))

    ;; -- Build record (immutable updates for unlimited undo) ---------------------------------
    (define-record-type <build>
      (make-build bulk legs tail jaw crest claws back tail-tip breath stance
                  hide-idx belly-idx plate-idx)
      build?
      (bulk build-bulk)
      (legs build-legs)
      (tail build-tail)
      (jaw build-jaw)
      (crest build-crest)
      (claws build-claws)
      (back build-back)
      (tail-tip build-tail-tip)
      (breath build-breath)
      (stance build-stance)
      (hide-idx build-hide-idx)
      (belly-idx build-belly-idx)
      (plate-idx build-plate-idx))

    (define default-build
      (make-build 1.0 1.0 1.0 1.0 'none 'standard 'plates 'taper 'fire 'biped 0 0 0))

    (define (near? a b) (< (abs (- a b)) 1e-6))
    (define (build-equal? a b)
      (and (near? (build-bulk a) (build-bulk b))
           (near? (build-legs a) (build-legs b))
           (near? (build-tail a) (build-tail b))
           (near? (build-jaw a) (build-jaw b))
           (eq? (build-crest a) (build-crest b))
           (eq? (build-claws a) (build-claws b))
           (eq? (build-back a) (build-back b))
           (eq? (build-tail-tip a) (build-tail-tip b))
           (eq? (build-breath a) (build-breath b))
           (eq? (build-stance a) (build-stance b))
           (= (build-hide-idx a) (build-hide-idx b))
           (= (build-belly-idx a) (build-belly-idx b))
           (= (build-plate-idx a) (build-plate-idx b))))

    ;; -- Paint palettes (index 0 matches the prototype's original green skin) ----------------
    (define hide-palette
      (vector
       #("Moss"     #(92 122 74)   #(66 92 58))
       #("Obsidian" #(64 68 82)    #(40 44 56))
       #("Crimson"  #(148 56 58)   #(100 36 40))
       #("Amethyst" #(128 84 146)  #(92 58 112))
       #("Azure"    #(58 106 146)  #(38 72 104))
       #("Ochre"    #(162 124 62)  #(116 86 40))
       #("Glacier"  #(124 158 176) #(82 114 134))
       #("Ash"      #(116 112 108) #(78 74 72))))

    (define belly-palette
      (vector
       #("Olive"  #(150 150 98))
       #("Stone"  #(162 162 168))
       #("Sand"   #(216 196 148))
       #("Frost"  #(210 232 242))
       #("Rose"   #(196 160 176))
       #("Ember"  #(218 148 92))))

    (define plate-palette
      (vector
       #("Ember"    #(226 120 52))
       #("Bone"     #(232 224 202))
       #("Teal"     #(96 214 206))
       #("Gold"     #(242 204 78))
       #("Violet"   #(190 108 236))
       #("Crimson"  #(226 66 72))
       #("Ice"      #(150 226 250))))

    (define (build-skin b)
      (let ((h (vector-ref hide-palette (build-hide-idx b)))
            (bl (vector-ref belly-palette (build-belly-idx b)))
            (p (vector-ref plate-palette (build-plate-idx b))))
        (vector (vector-ref h 1) (vector-ref bl 1) (vector-ref h 2) (vector-ref p 1))))

    (define (breath-colors kind)
      (case kind
        ((frost)  '#(#(225 250 255) #(100 205 248) #(42 118 206)))
        ((plasma) '#(#(250 220 255) #(206 96 250)  #(108 42 190)))
        ((acid)   '#(#(232 255 156) #(134 236 64)  #(52 146 38)))
        (else     '#(#(255 236 150) #(250 150 44)  #(196 66 36)))))

    ;; -- Functional updates ------------------------------------------------------------------
    (define (build-part b slot)
      (case slot
        ((crest)    (build-crest b))
        ((claws)    (build-claws b))
        ((back)     (build-back b))
        ((tail-tip) (build-tail-tip b))
        ((breath)   (build-breath b))
        ((stance)   (build-stance b))
        (else (error "unknown build slot" slot))))

    (define (build-with-prop b prop val)
      (make-build
       (if (eq? prop 'bulk) (clamp val 0.7 1.4) (build-bulk b))
       (if (eq? prop 'legs) (clamp val 0.7 1.4) (build-legs b))
       (if (eq? prop 'tail) (clamp val 0.6 1.5) (build-tail b))
       (if (eq? prop 'jaw)  (clamp val 0.7 1.4) (build-jaw b))
       (build-crest b) (build-claws b) (build-back b)
       (build-tail-tip b) (build-breath b) (build-stance b)
       (build-hide-idx b) (build-belly-idx b) (build-plate-idx b)))

    (define (build-with-part b slot id)
      (make-build
       (build-bulk b) (build-legs b) (build-tail b) (build-jaw b)
       (if (eq? slot 'crest)    id (build-crest b))
       (if (eq? slot 'claws)    id (build-claws b))
       (if (eq? slot 'back)     id (build-back b))
       (if (eq? slot 'tail-tip) id (build-tail-tip b))
       (if (eq? slot 'breath)   id (build-breath b))
       (if (eq? slot 'stance)   id (build-stance b))
       (build-hide-idx b) (build-belly-idx b) (build-plate-idx b)))

    (define (build-with-paint b channel idx)
      (make-build
       (build-bulk b) (build-legs b) (build-tail b) (build-jaw b)
       (build-crest b) (build-claws b) (build-back b)
       (build-tail-tip b) (build-breath b) (build-stance b)
       (if (eq? channel 'hide)  (modulo idx (vector-length hide-palette))  (build-hide-idx b))
       (if (eq? channel 'belly) (modulo idx (vector-length belly-palette)) (build-belly-idx b))
       (if (eq? channel 'plate) (modulo idx (vector-length plate-palette)) (build-plate-idx b))))

    ;; -- Part catalog ------------------------------------------------------------------------
    ;; Each part is #(id label cost min-stage summary). Arms cost nothing, since they can be swapped in a fight.
    (define part-slots '(crest claws back tail-tip breath stance))

    (define (slot-label slot)
      (case slot
        ((crest)    "HEAD")
        ((claws)    "ARMS")
        ((back)     "BACK")
        ((tail-tip) "TAIL")
        ((breath)   "BREATH")
        ((stance)   "LEGS")
        (else "PART")))

    (define (parts-for-slot slot)
      (case slot
        ((crest)
         '(#(none  "Smooth"      0 1 "Balanced head")
           #(horns "Twin Horns"  1 1 "+15% melee power")
           #(frill "Crown Frill" 1 1 "+20% regen, -20% alert")
           #(visor "Armor Crest" 2 2 "-18% damage taken")))
        ((claws)
         '(#(standard  "Claws"      0 1 "Speed: the quickest blows")
           #(scythe    "Scythes"    0 2 "Groups: wide cuts, +20% power")
           #(crusher   "Crushers"   0 1 "Armor: slow & heavy, +40% slam")
           #(four-arms "Twin Pairs" 0 3 "+30% swing speed, +15% power")
           #(whip      "Whip"       0 2 "Reach: hits what is far ahead")))
        ((back)
         '(#(plates "Plates"      0 1 "Classic dorsal plates")
           #(spikes "Spines"      1 1 "+15% tail power, -20% rival melee")
           #(shell  "Carapace"    2 1 "-25% damage taken, -8% speed")
           #(wings  "Glide Wings" 3 2 "Glide much further, +15% flight")))
        ((tail-tip)
         '(#(taper    "Tapered"   0 1 "Balanced tail")
           #(club     "Bone Club" 2 1 "+35% tail power, +15% reach")
           #(whip     "Whip Tail" 2 2 "+35% tail reach, +15% swing speed")
           #(thresher "Twin Fins" 2 3 "+20% jump, +25% dodge recharge")))
        ((breath)
         '(#(fire   "Fire"   0 1 "Balanced flame cone")
           #(frost  "Frost"  2 1 "+25% range & gauge, slows rivals")
           #(plasma "Plasma" 3 2 "+45% breath power, +30% refill")
           #(acid   "Acid"   2 2 "+35% width, melts fast, 85% food")))
        ((stance)
         '(#(biped    "Biped"     0 1 "Balanced legs")
           #(sprinter "Raptor"    2 1 "+22% speed, +15% jump")
           #(quad     "Quadruped" 2 1 "+12% speed, -15% damage, +20% slam")
           #(hopper   "Spring"    3 2 "+30% jump height")))
        (else '())))

    (define (part-id p)      (vector-ref p 0))
    (define (part-label p)   (vector-ref p 1))
    (define (part-cost p)    (vector-ref p 2))
    (define (part-stage p)   (vector-ref p 3))
    (define (part-summary p) (vector-ref p 4))

    (define (find-part slot id)
      (let loop ((ps (parts-for-slot slot)))
        (cond ((null? ps) #f)
              ((eq? (part-id (car ps)) id) (car ps))
              (else (loop (cdr ps))))))

    ;; -- Stage complexity budget -------------------------------------------------------------
    (define (stage-budget stage)
      (cond ((<= stage 1) 6)
            ((= stage 2) 9)
            ((= stage 3) 12)
            (else 15)))

    (define (build-cost b)
      (let loop ((slots part-slots) (sum 0))
        (if (null? slots)
            sum
            (let ((p (find-part (car slots) (build-part b (car slots)))))
              (loop (cdr slots) (+ sum (if p (part-cost p) 0)))))))

    (define (build-min-stage b)
      (let loop ((slots part-slots) (hi 1))
        (if (null? slots)
            hi
            (let ((p (find-part (car slots) (build-part b (car slots)))))
              (loop (cdr slots) (max hi (if p (part-stage p) 1)))))))

    (define (build-valid? b stage)
      (and (<= (build-cost b) (stage-budget stage))
           (<= (build-min-stage b) stage)))

    (define (can-equip? b slot id stage)
      (let ((p (find-part slot id)))
        (and p
             (<= (part-stage p) stage)
             (<= (build-cost (build-with-part b slot id)) (stage-budget stage)))))

    (define (default-part-id slot) (part-id (car (parts-for-slot slot))))

    (define (build-fit-stage b stage)
      (define budget (stage-budget stage))
      (define unlocked
        (let loop ((slots part-slots) (cur b))
          (if (null? slots)
              cur
              (let* ((s (car slots)) (p (find-part s (build-part cur s))))
                (loop (cdr slots)
                      (if (or (not p) (> (part-stage p) stage))
                          (build-with-part cur s (default-part-id s))
                          cur))))))
      (let trim ((slots (reverse part-slots)) (cur unlocked))
        (if (or (null? slots) (<= (build-cost cur) budget))
            cur
            (let ((s (car slots)))
              (trim (cdr slots) (build-with-part cur s (default-part-id s)))))))

    ;; -- Derived gameplay stats --------------------------------------------------------------
    (define-record-type <stats>
      (make-stats walk jump damage-taken rival-melee-taken
                  claw-power claw-reach tail-power tail-reach
                  slam-power slam-reach swing-speed eat-reach
                  breath-power breath-length breath-width
                  breath-drain breath-refill breath-nutrition
                  frost-slow? glide? regen alert-rate space-speed dodge-rate)
      stats?
      (walk stats-walk)
      (jump stats-jump)
      (damage-taken stats-damage-taken)
      (rival-melee-taken stats-rival-melee-taken)
      (claw-power stats-claw-power)
      (claw-reach stats-claw-reach)
      (tail-power stats-tail-power)
      (tail-reach stats-tail-reach)
      (slam-power stats-slam-power)
      (slam-reach stats-slam-reach)
      (swing-speed stats-swing-speed)
      (eat-reach stats-eat-reach)
      (breath-power stats-breath-power)
      (breath-length stats-breath-length)
      (breath-width stats-breath-width)
      (breath-drain stats-breath-drain)
      (breath-refill stats-breath-refill)
      (breath-nutrition stats-breath-nutrition)
      (frost-slow? stats-frost-slow?)
      (glide? stats-glide?)
      (regen stats-regen)
      (alert-rate stats-alert-rate)
      (space-speed stats-space-speed)
      (dodge-rate stats-dodge-rate))

    (define (build-stats b)
      (let* ((db (- (build-bulk b) 1.0))
             (dl (- (build-legs b) 1.0))
             (dt (- (build-tail b) 1.0))
             (dj (- (build-jaw b) 1.0))
             (crest (build-crest b))
             (claws (build-claws b))
             (back (build-back b))
             (tail-tip (build-tail-tip b))
             (breath (build-breath b))
             (stance (build-stance b)))
        (make-stats
         ;; walk
         (* (+ 1.0 (* 0.35 dl) (* -0.22 db) (* -0.08 dt))
            (case stance ((sprinter) 1.22) ((quad) 1.12) (else 1.0))
            (if (eq? back 'shell) 0.92 1.0))
         ;; jump
         (* (+ 1.0 (* 0.30 dl) (* -0.15 db))
            (case stance ((sprinter) 1.15) ((hopper) 1.30) (else 1.0))
            (if (eq? tail-tip 'thresher) 1.20 1.0))
         ;; damage-taken
         (clamp (* (+ 1.0 (* -0.35 db) (* 0.15 dl))
                   (if (eq? crest 'visor) 0.82 1.0)
                   (if (eq? back 'shell) 0.75 1.0)
                   (if (eq? stance 'quad) 0.85 1.0))
                0.35 1.35)
         ;; rival-melee-taken
         (if (eq? back 'spikes) 0.80 1.0)
         ;; claw-power
         (* (+ 1.0 (* 0.25 db))
            (if (eq? crest 'horns) 1.15 1.0)
            (case claws ((scythe) 1.20) ((four-arms) 1.15) (else 1.0)))
         ;; claw-reach
         (if (eq? claws 'scythe) 1.25 1.0)
         ;; tail-power
         (* (+ 1.0 (* 0.30 dt) (* 0.15 db))
            (if (eq? crest 'horns) 1.15 1.0)
            (if (eq? back 'spikes) 1.15 1.0)
            (if (eq? tail-tip 'club) 1.35 1.0))
         ;; tail-reach
         (* (+ 1.0 (* 0.40 dt))
            (case tail-tip ((club) 1.15) ((whip) 1.35) (else 1.0)))
         ;; slam-power
         (* (+ 1.0 (* 0.35 db))
            (if (eq? crest 'horns) 1.15 1.0)
            (if (eq? claws 'crusher) 1.40 1.0)
            (if (eq? stance 'quad) 1.20 1.0))
         ;; slam-reach
         (* (+ 1.0 (* 0.25 db))
            (if (eq? claws 'crusher) 1.25 1.0))
         ;; swing-speed
         (* (if (eq? claws 'four-arms) 1.30 1.0)
            (if (eq? tail-tip 'whip) 1.15 1.0))
         ;; eat-reach
         (+ 1.0 (* 0.35 dj))
         ;; breath-power
         (* (+ 1.0 (* 0.25 dj))
            (case breath ((plasma) 1.45) ((acid) 1.35) (else 1.0)))
         ;; breath-length
         (case breath ((frost) 1.25) ((plasma) 1.15) (else 1.0))
         ;; breath-width
         (case breath ((acid) 1.35) ((plasma) 0.85) (else 1.0))
         ;; breath-drain
         (if (eq? breath 'frost) 0.80 1.0)
         ;; breath-refill
         (if (eq? breath 'plasma) 1.30 1.0)
         ;; breath-nutrition
         (if (eq? breath 'acid) 0.85 0.6)
         ;; frost-slow?
         (eq? breath 'frost)
         ;; glide?
         (eq? back 'wings)
         ;; regen
         (if (eq? crest 'frill) 1.20 1.0)
         ;; alert-rate
         (if (eq? crest 'frill) 0.80 1.0)
         ;; space-speed
         (if (eq? back 'wings) 1.15 1.0)
         ;; dodge-rate
         (if (eq? tail-tip 'thresher) 1.25 1.0))))

    ;; Normalized 0..1 ratings for editor stat bars: #(speed power armor jump breath).
    (define (build-ratings st)
      (let* ((speed-score (clamp (/ (- (stats-walk st) 0.65) 0.85) 0.05 1.0))
             (melee-avg (+ (* 0.4 (stats-claw-power st) (stats-claw-reach st) (stats-swing-speed st))
                           (* 0.35 (stats-tail-power st) (stats-tail-reach st))
                           (* 0.25 (stats-slam-power st))))
             (power-score (clamp (/ (- melee-avg 0.5) 1.5) 0.05 1.0))
             (armor-score (clamp (/ (- (/ 1.0 (stats-damage-taken st)) 0.5) 1.8) 0.05 1.0))
             (jump-score  (clamp (/ (- (stats-jump st) 0.6) 1.15) 0.05 1.0))
             (breath-raw  (* (stats-breath-power st)
                             (sqrt (* (stats-breath-length st) (stats-breath-width st)))
                             (/ (stats-breath-refill st) (stats-breath-drain st))))
             (breath-score (clamp (/ (- breath-raw 0.55) 1.6) 0.05 1.0)))
        (vector speed-score power-score armor-score jump-score breath-score)))

    ;; -- Presets, randomizer, and rivals -----------------------------------------------------
    (define build-presets
      (list
       (vector "Classic" "Balanced hatchling form" default-build)
       (vector "Juggernaut" "Armored brawler: visor, crushers, shell, club"
               (make-build 1.32 0.85 1.10 1.10 'visor 'crusher 'shell 'club 'fire 'quad 7 1 1))
       (vector "Raptor" "Fast hunter: horns, scythes, whip, acid"
               (make-build 0.82 1.30 1.25 1.15 'horns 'scythe 'spikes 'whip 'acid 'sprinter 2 2 3))
       (vector "Sky Drake" "Winged glider: frill, wings, twin fins, frost"
               (make-build 0.90 1.05 1.20 1.00 'frill 'standard 'wings 'thresher 'frost 'biped 4 3 6))))

    (define (filter-list pred xs)
      (let loop ((xs xs) (out '()))
        (cond ((null? xs) (reverse out))
              ((pred (car xs)) (loop (cdr xs) (cons (car xs) out)))
              (else (loop (cdr xs) out)))))

    (define (pick-random xs roll-fn)
      (let ((n (length xs)))
        (list-ref xs (min (- n 1) (max 0 (exact (floor (* (roll-fn) n))))))))

    (define (random-range lo hi roll-fn)
      (+ lo (* (- hi lo) (clamp (roll-fn) 0.0 0.9999))))

    (define (random-build stage roll-fn)
      (let* ((base (make-build
                    (random-range 0.78 1.32 roll-fn)
                    (random-range 0.78 1.32 roll-fn)
                    (random-range 0.72 1.40 roll-fn)
                    (random-range 0.78 1.32 roll-fn)
                    'none 'standard 'plates 'taper 'fire 'biped
                    (min (- (vector-length hide-palette) 1) (exact (floor (* (roll-fn) (vector-length hide-palette)))))
                    (min (- (vector-length belly-palette) 1) (exact (floor (* (roll-fn) (vector-length belly-palette)))))
                    (min (- (vector-length plate-palette) 1) (exact (floor (* (roll-fn) (vector-length plate-palette))))))))
        (let loop ((slots part-slots) (cur base))
          (if (null? slots)
              cur
              (let* ((slot (car slots))
                     (choices (filter-list (lambda (p) (can-equip? cur slot (part-id p) stage))
                                           (parts-for-slot slot))))
                (loop (cdr slots)
                      (if (null? choices)
                          cur
                          (build-with-part cur slot (part-id (pick-random choices roll-fn))))))))))

    ;; Planets in order: Home, Ember, Frost, Moon, Pelagia.
    (define (rival-build-for planet-idx)
      (case planet-idx
        ((1) (make-build 1.15 0.95 1.10 1.05 'horns 'crusher 'spikes 'club 'fire 'biped 2 5 3))
        ((2) (make-build 0.95 1.05 1.15 1.00 'visor 'scythe 'wings 'thresher 'frost 'biped 6 3 6))
        ((3) (make-build 0.85 1.35 1.10 0.95 'none 'scythe 'plates 'whip 'plasma 'hopper 7 1 4))
        ((4) (make-build 1.05 0.85 1.35 1.15 'frill 'standard 'wings 'thresher 'acid 'quad 4 2 2))
        (else (make-build 1.00 1.00 1.00 1.00 'horns 'standard 'plates 'taper 'fire 'biped 3 4 2))))))
