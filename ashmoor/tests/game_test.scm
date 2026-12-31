(import (scheme base) (scheme cxr) (scheme inexact) (check)
        (ashmoor world) (ashmoor character) (ashmoor combat) (ashmoor creature)
        (ashmoor weapons) (ashmoor magic) (ashmoor alchemy) (ashmoor factions)
        (ashmoor people) (ashmoor game))

(define pi (* 4 (atan 1)))
(define north (* -0.5 pi))
(define south (* 0.5 pi))

(define (press! g . keys) (for-each (lambda (k) (game-key! g k)) keys))

(define (find-item g kind)
  (let loop ((its (game-items g)))
    (cond ((null? its) #f)
          ((eq? (item-kind (car its)) kind) (car its))
          (else (loop (cdr its))))))

(define g (make-game))
(check-equal "starts on the title" 'title (game-state g))
(press! g #\4 #\2 'return)
(check-equal "seed typed" 42 (game-seed g))
(check-equal "then character creation" 'chargen (game-state g))
(press! g 'down 'up 'return)
(check-equal "exploring" 'explore (game-state g))
(check-equal "as an Ashguard" "Ashguard" (class-name (character-class (game-character g))))
(check-true "in town" (eq? (game-world g) (game-town g)))
(check-true "no creatures near town"
            (let far? ((cs (game-creatures g)))
              (or (null? cs)
                  (and (> (+ (abs (- (creature-x (car cs)) (game-px g))) (abs (- (creature-y (car cs)) (game-py g)))) 50)
                       (far? (cdr cs))))))

;; Walking north for a second from the spawn.
(let ((y0 (game-py g)))
  (do ((i 0 (+ i 1))) ((= i 60)) (game-update! g 1/60 1 0 0))
  (check-true "walked north" (< (game-py g) (- y0 2)))
  (check-near "kept to the column" 111.5 (game-px g)))
(check-true "time passes" (> (game-hours g) 9.0))

;; Ilsa Marrow gives the quest.
(game-teleport! g 109.5 106.0 north)
(check-equal "prompt to talk" "E: Talk to Ilsa Marrow" (game-prompt g))
(press! g 'e)
(check-equal "talking" 'dialogue (game-state g))
(press! g 'down 'return)
(check-equal "quest taken" 10 (game-quest-stage g))
(check-equal "journal entry" 1 (length (game-journal g)))
(press! g 'escape)
(check-equal "done talking" 'explore (game-state g))

;; Into the barrow.
(game-teleport! g 111.5 114.5 south)
(check-equal "prompt at the door" "E: Enter Vel Aruun Barrow" (game-prompt g))
(press! g 'e)
(check-true "in the barrow" (eq? (game-world g) (game-dungeon g)))
(check-true "creatures below" (> (length (game-creatures g)) 1))
(check-true "the wight waits"
            (let loop ((cs (game-creatures g)))
              (and (pair? cs) (or (eq? (creature-kind (car cs)) 'wight) (loop (cdr cs))))))

(let ((relic (find-item g 'reliquary)))
  (game-teleport! g (- (item-x relic) 0.3) (item-y relic) 0)
  (check-equal "prompt to take" "E: Take the Ember Reliquary" (game-prompt g))
  (press! g 'e)
  (check-true "reliquary in hand" (game-has-reliquary? g))
  (check-false "gone from the floor" (find-item g 'reliquary))
  (check-equal "journal updated" 20 (game-quest-stage g)))

(let ((d (game-dungeon g)))
  (game-teleport! g (world-spawn-x d) (world-spawn-y d) (+ pi (world-spawn-angle d)))
  (check-equal "prompt at the stairs" "E: Climb back to Cinderfell" (game-prompt g))
  (press! g 'e)
  (check-true "back in town" (eq? (game-world g) (game-town g)))
  (check-equal "outside the door" '(111.5 114.5) (list (game-px g) (game-py g))))

;; Returning the reliquary.
(game-teleport! g 109.5 106.0 north)
(press! g 'e 'down 'down 'return)
(check-equal "quest done" 30 (game-quest-stage g))
(check-false "reliquary handed over" (game-has-reliquary? g))
(check-equal "paid" 125 (character-gold (game-character g)))
(press! g 'escape)

;; Screens.
(press! g 'j)
(check-equal "journal open" 'journal (game-state g))
(press! g 'j 'c)
(check-equal "sheet open" 'sheet (game-state g))
(press! g 'escape 'escape)
(check-equal "paused" 'paused (game-state g))
(press! g 'return)

;; Resting in town is safe and passes eight hours.
(let ((h (game-hours g)))
  (press! g 'r)
  (check-near "slept" (+ h 8) (game-hours g)))

;; Potions.
(hurt! (game-character g) 40)
(press! g 'q)
(check-equal "potion heals" 40 (character-health (game-character g)))
(check-equal "potion used" 0 (game-potions g))

;; Ten skill increases, then sleep on it.
(do ((i 0 (+ i 1))) ((= i 10)) (exercise! (game-character g) 'blade 1000))
(press! g 'r)
(check-equal "resting brings the level-up" 'levelup (game-state g))
(press! g 'return 'down 'return 'down 'return)
(check-equal "leveled" 2 (character-level (game-character g)))
(check-equal "strength x5" 55 (character-attribute (game-character g) 'strength))
(check-equal "back to the moor" 'explore (game-state g))

;; A fight in the barrow: swing at the nearest creature until it falls.
(game-teleport! g 111.5 114.5 south)
(press! g 'e)
(let* ((cr (let loop ((cs (game-creatures g)) (best #f))
             (cond ((null? cs) best)
                   ((eq? (creature-kind (car cs)) 'wight) (loop (cdr cs) best))
                   (else (loop (cdr cs) (car cs))))))
       (blade (character-skill (game-character g) 'blade)))
  (let fight ((n 0))
    (when (and (< n 400) (creature-alive? cr) (eq? (game-state g) 'explore))
      (game-teleport! g (- (creature-x cr) 0.8) (creature-y cr) 0)
      (game-swing! g 0.5)
      (game-update! g 1/10 0 0 0)
      (fight (+ n 1))))
  (check-false "the foe falls" (creature-alive? cr))
  (check-equal "counted" 1 (game-kills g))
  (check-true "practice with the blade"
              (or (> (character-skill (game-character g) 'blade) blade)
                  (> (character-skill-xp (game-character g) 'blade) 0))))

;; Death.
(hurt! (game-character g) 1000)
(game-update! g 1/60 0 0 0)
(check-equal "died" 'dead (game-state g))
(press! g 'return)
(check-equal "back to the title" 'title (game-state g))

(check-equal "clock text" "Day 2, 05:07" (hours->clock 29.12))

;; ---- Wave 1 integration tests ----

;; 3-arg start-run! stays compatible and defaults to Ashlander / The Wanderer.
(let ((g3 (make-game)))
  (start-run! g3 42 (car classes))
  (check-equal "3-arg default race" 'ashlander (race-id (character-race (game-character g3))))
  (check-equal "3-arg default birthsign" 'the-wanderer (birthsign-id (character-birthsign (game-character g3))))
  (check-equal "starts with ash-iron longsword" 'ash-iron-longsword (weapon-id (game-weapon g3)))
  (check-true "starts with inventory record" (inventory? (game-inventory g3)))
  (check-true "starts with faction-state record" (faction-state? (game-factions g3))))

;; Expanded chargen cycles Class, Race, and Birthsign columns.
(let ((gc (make-game)))
  (press! gc #\9 #\9 'return)
  (check-equal "chargen starts in class column" 0 (game-chargen-column gc))
  (press! gc 'down 'right 'down 'right 'down 'return)
  (check-equal "selected Emberwright" "Emberwright" (class-name (character-class (game-character gc))))
  (check-equal "selected Tide-Born" 'tide-born (race-id (character-race (game-character gc))))
  (check-equal "selected The Hungry Star" 'the-hungry-star (birthsign-id (character-birthsign (game-character gc))))
  (check-true "Hungry Star gives stunted-magicka" (character-has-trait? (game-character gc) 'stunted-magicka))
  (check-equal "Hungry Star triples magicka"
               (* 3 (character-attribute (game-character gc) 'intelligence))
               (max-magicka (game-character gc))))

;; Eccentric Cinderfell townsfolk sit on walkable tiles and respond to E.
(let ((gt (make-game)))
  (start-run! gt 42 (car classes))
  (let ((town (game-town gt)))
    (for-each (lambda (p)
                (let ((b (person-body p)))
                  (check-false "town npc on walkable cell" (solid? town (creature-x b) (creature-y b)))))
              (game-people gt)))
  ;; Orlo the Bone-Graft opens the graft/shop screen.
  (game-teleport! gt 109.5 111.8 north)
  (check-equal "prompt for Orlo" "E: Talk to Orlo the Bone-Graft" (game-prompt gt))
  (press! gt 'e)
  (check-equal "talking to Orlo" 'orlo (game-dialogue-npc gt))
  (press! gt 'return)
  (check-equal "opened graft screen" 'graft (game-state gt))
  (press! gt 'escape)
  (check-equal "closed graft screen" 'explore (game-state gt))
  ;; Mirella the Odd-Broker sells a mending potion for 25 marks.
  (character-gold-set! (game-character gt) 40)
  (let ((p0 (game-potions gt)))
    (game-teleport! gt 116.5 109.8 north)
    (check-equal "prompt for Mirella" "E: Talk to Mirella the Odd-Broker" (game-prompt gt))
    (press! gt 'e 'return)
    (check-equal "bought potion" (+ p0 1) (game-potions gt))
    (check-equal "paid Mirella" 15 (character-gold (game-character gt)))
    (press! gt 'escape))
  ;; Brother Barnaby shares cosmic lore.
  (game-teleport! gt 114.5 107.8 north)
  (check-equal "prompt for Barnaby" "E: Talk to Brother Barnaby" (game-prompt gt))
  (press! gt 'e)
  (check-equal "talking to Barnaby" 'barnaby (game-dialogue-npc gt))
  (press! gt 'return 'escape)
  (check-equal "done with Barnaby" 'explore (game-state gt))

  ;; Directional strike kinds, hold-to-charge, and blocking.
  (game-update! gt 1/60 0 0 0)
  (game-swing! gt 0.2)
  (check-equal "standing swing is chop" 'chop (game-strike-kind gt))
  (game-update! gt 1.0 1 0 0)
  (game-swing! gt 0.2)
  (check-equal "forward swing is thrust" 'thrust (game-strike-kind gt))
  (game-update! gt 1.0 0 1 0)
  (game-swing! gt 0.2)
  (check-equal "strafing swing is slash" 'slash (game-strike-kind gt))
  (game-update! gt 1.0 0 0 0)
  (game-begin-charge! gt)
  (check-true "charging active" (game-charging? gt))
  (game-update! gt 0.4 0 0 0)
  (check-true "charge ramps up" (> (game-charge gt) 0.4))
  (game-release-charge! gt)
  (check-false "charge released" (game-charging? gt))
  (press! gt 'b)
  (check-true "block toggled on" (game-blocking? gt))
  (press! gt 'b)
  (check-false "block toggled off" (game-blocking? gt))

  ;; Enter dungeon, check Lovecraftian spawns, and harvest organs from a slain Gulp-Hound.
  (game-teleport! gt 111.5 114.5 south)
  (press! gt 'e)
  (let ((gh (let loop ((cs (game-creatures gt)))
              (cond ((null? cs) #f)
                    ((eq? (creature-kind (car cs)) 'gulp-hound) (car cs))
                    (else (loop (cdr cs)))))))
    (check-true "gulp-hound spawned in crypt" (and gh #t))
    (creature-hurt! gh 1000)
    (game-teleport! gt (- (creature-x gh) 0.7) (creature-y gh) 0)
    (check-equal "harvest prompt on slain gulp-hound" "E: Harvest Gulp-Hound" (game-prompt gt))
    (press! gt 'e)
    (check-true "gulp-hound harvested" (creature-harvested? gh))
    (check-true "gaping-maw added to organ pouch" (and (memq 'gaping-maw (game-organs gt)) #t)))

  ;; Graft a gaping-maw hilt weapon at Orlo and verify its sprite & trait.
  (let ((maw-weapon (game-graft! gt 'longsword 'gaping-maw 'ash-iron 'none)))
    (check-true "graft succeeded" (weapon? maw-weapon))
    (check-equal "equipped grafted weapon" (weapon-id maw-weapon) (weapon-id (game-weapon gt)))
    (check-equal "hilt is gaping-maw" 'gaping-maw (weapon-hilt-part (game-weapon gt)))
    (check-true "has leech trait" (weapon-has-trait? (game-weapon gt) 'leech))
    (check-false "gaping-maw consumed" (and (memq 'gaping-maw (game-organs gt)) #t))
    (let ((rows (weapon-sprite-rows (game-weapon gt))))
      (check-equal "weapon sprite has 24 rows" 24 (length rows))
      (check-equal "weapon sprite row width 16" 16 (string-length (car rows)))))

  ;; Also exercise grafting through the UI keys and buying from Orlo's shop.
  (game-add-organ! gt 'serrated-mandible)
  (game-teleport! gt 111.5 114.5 south)
  (let ((d (game-dungeon gt)))
    (game-teleport! gt (world-spawn-x d) (world-spawn-y d) (+ pi (world-spawn-angle d)))
    (press! gt 'e))
  (game-teleport! gt 109.5 111.8 north)
  (press! gt 'e 'return) ; open Orlo's graft bench
  (check-equal "on graft tab" 'graft (game-graft-tab gt))
  (press! gt 'down 'down 'return) ; select edge row (index 0 is serrated-mandible) and graft
  (check-equal "UI graft equipped serrated-mandible" 'serrated-mandible (weapon-edge-part (game-weapon gt)))
  (character-gold-set! (game-character gt) 500)
  (press! gt 'tab 'down 'return) ; switch to shop tab and buy weapon #1 (Whaler's Bone Spear)
  (check-equal "on shop tab" 'shop (game-graft-tab gt))
  (check-equal "bought Whaler's Bone Spear" 'whalers-bone-spear (weapon-id (game-weapon gt)))
  (check-true "marks deducted on weapon purchase" (< (character-gold (game-character gt)) 500))
  (press! gt 'escape))

;; Whimsical spells: Mark/Recall, Icarian Vault, Detect Horrors, Whisper-Veil,
;; Maddening Murmur, and Gulp-Bile Bolt.
(let ((gm (make-game)))
  (start-run! gm 42 (list-ref classes 1) default-race (find-birthsign 'the-hungry-star))
  (let ((c (game-character gm)))
    (do ((i 0 (+ i 1))) ((= i 60))
      (exercise! c 'mysticism 1000)
      (exercise! c 'alteration 1000)
      (exercise! c 'illusion 1000)
      (exercise! c 'destruction 1000))
    (restore-all! c)
    ;; Mark in town, go to dungeon, Recall back to town.
    (game-teleport! gm 111.5 112.5 north)
    (press! gm #\5)
    (check-equal "selected Mark" "Mark" (magic-spell-name (game-active-spell gm)))
    (check-true "cast Mark" (game-cast-spell! gm (game-active-spell gm)))
    (check-true "mark saved" (and (game-mark gm) #t))
    (game-teleport! gm 111.5 114.5 south)
    (press! gm 'e)
    (check-true "entered dungeon before recall" (eq? (game-world gm) (game-dungeon gm)))
    (game-update! gm 1.0 0 0 0)
    (press! gm #\6)
    (check-equal "selected Recall" "Recall" (magic-spell-name (game-active-spell gm)))
    (check-true "cast Recall" (game-cast-spell! gm (game-active-spell gm)))
    (check-true "recalled to town" (eq? (game-world gm) (game-town gm)))
    (check-near "recalled x" 111.5 (game-px gm))
    (check-near "recalled y" 112.5 (game-py gm))

    ;; Icarian Vault lifts player and boosts walk speed.
    (game-update! gm 1.0 0 0 0)
    (let ((y0 (game-py gm)))
      (do ((i 0 (+ i 1))) ((= i 15)) (game-update! gm 1/60 1 0 0))
      (check-true "cast Icarian Vault" (game-cast-spell! gm "Icarian Vault"))
      (check-true "vault buff active" (> (game-vault-time gm) 0.0))
      (do ((i 0 (+ i 1))) ((= i 15)) (game-update! gm 1/60 1 0 0))
      (check-true "vault lifted player" (> (game-vault-z gm) 0.0))
      (check-true "vault sped movement" (< (game-py gm) (- y0 0.8))))

    ;; Detect Horrors sets detect timer.
    (game-update! gm 1.0 0 0 0)
    (check-true "cast Detect Horrors" (game-cast-spell! gm "Detect Horrors"))
    (check-true "detect buff active" (> (game-detect-time gm) 0.0))

    ;; Enter dungeon for Whisper-Veil, Maddening Murmur, and Gulp-Bile Bolt.
    (game-teleport! gm 111.5 114.5 south)
    (press! gm 'e)
    (game-update! gm 1.0 0 0 0)
    (check-true "cast Whisper-Veil" (game-cast-spell! gm "Whisper-Veil"))
    (check-true "veil buff active" (> (game-veil-time gm) 0.0))
    ;; Test stealth against the nearest unaggroed creature by placing player ~5 tiles away if possible.
    (let ((target (let loop ((cs (game-creatures gm)))
                    (cond ((null? cs) #f)
                          ((and (creature-alive? (car cs)) (not (creature-aggro? (car cs)))) (car cs))
                          (else (loop (cdr cs)))))))
      (when target
        (let ((wx (- (creature-x target) 4.0)) (wy (creature-y target)))
          (when (not (solid? (game-world gm) wx wy))
            (game-teleport! gm wx wy 0)
            (game-update! gm 1/60 0 0 0)
            (check-false "Whisper-Veil suppresses distant aggro" (creature-aggro? target))))
        ;; Maddening Murmur staggers nearby target.
        (game-update! gm 1.0 0 0 0)
        (game-teleport! gm (- (creature-x target) 1.0) (creature-y target) 0)
        (check-true "cast Maddening Murmur" (game-cast-spell! gm "Maddening Murmur"))
        (check-true "target staggered by murmur" (creature-staggered? target))
        (check-true "murmur stagger is brief" (<= (creature-stagger target) 0.6))
        (check-true "target frenzied by murmur" (> (creature-frenzy target) 8.0))))

    ;; Gulp-Bile Bolt spawns a bile projectile.
    (game-update! gm 1.0 0 0 0)
    (check-true "cast Gulp-Bile Bolt" (game-cast-spell! gm "Gulp-Bile Bolt"))
    (check-true "bile projectile spawned"
                (let loop ((ps (game-projectiles gm)))
                  (and (pair? ps)
                       (or (eq? (projectile-kind (car ps)) 'bile)
                           (loop (cdr ps))))))))

;; Wave 3B-2 sanity: all 12 spells active with 0..8 order intact, and crypt depth transitions.
(let ((gw (make-game)))
  (start-run! gw 42 (car classes))
  (check-equal "12 active spells" 12 (length (game-spells gw)))
  (check-equal "spell 9 is Unlatch" "Unlatch" (magic-spell-name (list-ref (game-spells gw) 9)))
  (check-equal "spell 10 is Beckon Hand" "Beckon Hand" (magic-spell-name (list-ref (game-spells gw) 10)))
  (check-equal "spell 11 is Feather-Stride" "Feather-Stride" (magic-spell-name (list-ref (game-spells gw) 11)))
  (check-equal "depth 0 in town" 0 (game-crypt-depth gw))
  (game-teleport! gw 111.5 114.5 south)
  (press! gw 'e)
  (check-equal "depth 1 in Sunken Ossuary" 1 (game-crypt-depth gw))
  (check-true "tier 1 is game-dungeon" (eq? (game-world gw) (game-dungeon gw))))

;; Frenzied creatures turn on their neighbors.

;; Empties the first crypt level of life, then stands `brute` beside the player
;; and `prey` `gap` tiles further along the same open row or column.
(define (stage-infight! g brute-kind prey-kind gap)
  (start-run! g 42 (car classes))
  (game-teleport! g 111.5 114.5 south)
  (press! g 'e)
  (let* ((cs (game-creatures g)) (w (game-world g))
         (open? (lambda (x y dx dy)
                  (let loop ((i 0))
                    (or (> i (+ gap 1))
                        (and (not (solid? w (+ x (* i dx)) (+ y (* i dy))))
                             (loop (+ i 1))))))))
    (for-each (lambda (cr) (creature-hurt! cr 9999)) cs)
    (let loop ((x 1.5) (y 1.5))
      (cond ((> y (world-h w)) (error "no open row or column in the crypt"))
            ((> x (world-w w)) (loop 1.5 (+ y 1)))
            ((or (and (open? x y 1 0) '(1 0)) (and (open? x y 0 1) '(0 1)))
             => (lambda (d)
                  (let ((at (lambda (kind n)
                              (make-creature kind (+ x (* n (car d))) (+ y (* n (cadr d)))))))
                    (game-teleport! g x y 0)
                    (let ((brute (at brute-kind 1)) (prey (at prey-kind (+ 1 gap))))
                      (game-set-creatures! g (cons brute (cons prey (cddr cs))))
                      (values brute prey)))))
            (else (loop (+ x 1) y))))))

(define (step-until! g done?)
  (let loop ((n 0))
    (or (done?)
        (and (< n 1200)
             (begin (game-update! g 1/60 0 0 0) (loop (+ n 1)))))))

(let ((gf (make-game)))
  (let-values (((brute prey) (stage-infight! gf 'wight 'rat 3)))
    (let ((c (game-character gf)) (kills (game-kills gf)) (x0 (creature-x brute)) (y0 (creature-y brute)))
      (creature-frenzy! brute 60.0)
      (check-true "frenzied brute wounds its neighbor"
                  (step-until! gf (lambda () (< (creature-hp prey) (creature-max-hp prey)))))
      (check-true "frenzied brute left the player to chase"
                  (> (+ (abs (- (creature-x brute) x0)) (abs (- (creature-y brute) y0))) 0.1))
      (check-true "frenzied brute slays its neighbor"
                  (step-until! gf (lambda () (not (creature-alive? prey)))))
      (check-equal "infighting kill counts" (+ kills 1) (game-kills gf))
      (check-equal "infighting leaves a harvestable corpse" '(rib-knuckle) (creature-harvest! prey))
      ;; Alone now, the brute goes back to the player.
      (restore-all! c)
      (let ((hp (character-health c)))
        (check-true "lone frenzied brute attacks the player"
                    (step-until! gf (lambda () (< (character-health c) hp))))
        (check-true "brute was still frenzied" (creature-frenzied? brute))))))

;; Neighbors beyond six tiles are ignored, and calm creatures never infight.
(let ((gf (make-game)))
  (let-values (((brute prey) (stage-infight! gf 'wight 'rat 7)))
    (let* ((c (game-character gf)) (hp (character-health c)))
      (creature-frenzy! brute 60.0)
      (check-true "distant neighbor leaves the player as the target"
                  (step-until! gf (lambda () (< (character-health c) hp))))
      (check-equal "distant neighbor is unharmed" (creature-max-hp prey) (creature-hp prey)))))

(let ((gf (make-game)))
  (let-values (((brute prey) (stage-infight! gf 'wight 'skeleton 1)))
    (let ((c (game-character gf)))
      (creature-frenzy! brute 0.2)
      (do ((i 0 (+ i 1))) ((= i 600))
        (restore-all! c)
        (game-update! gf 1/60 0 0 0))
      (check-false "frenzy expired" (creature-frenzied? brute))
      (check-equal "calm brute spares its neighbor" (creature-max-hp prey) (creature-hp prey)))))

(check-done)
