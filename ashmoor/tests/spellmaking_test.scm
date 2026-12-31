;; Multi-effect casting, Barnaby's spellmaking menu, and custom-spell saves.
(import (scheme base) (scheme file) (scheme process-context) (check)
        (ashmoor character) (ashmoor creature) (ashmoor factions) (ashmoor magic)
        (ashmoor save) (ashmoor world) (ashmoor game))

(define pi (* 4 (atan 1)))
(define north (* -0.5 pi))
(define south (* 0.5 pi))

(define (press! g . keys) (for-each (lambda (k) (game-key! g k)) keys))

;; Types into the focused name field.
(define (type! g str) (string-for-each (lambda (ch) (game-key! g ch)) str))

(define (repeat n thunk)
  (when (> n 0) (thunk) (repeat (- n 1) thunk)))

;; A practiced caster in Cinderfell who never fizzles.
(define (new-caster)
  (let ((g (make-game)))
    (start-run! g 42 (list-ref classes 1) default-race (find-birthsign 'the-hungry-star))
    (for-each (lambda (s)
                (repeat 100 (lambda () (exercise! (game-character g) s 1000))))
              '(destruction restoration alteration illusion mysticism))
    (restore-all! (game-character g))
    (character-gold-set! (game-character g) 5000)
    g))

(define (ready! g)
  (restore-all! (game-character g))
  (game-update! g 1.0 0 0 0))

(define (enter-crypt! g)
  (game-teleport! g 111.5 114.5 south)
  (press! g 'e))

;; The toughest creature, with the player standing dist to its west, facing it.
(define (face-foe! g dist)
  (let ((foe (let loop ((cs (cdr (game-creatures g))) (best (car (game-creatures g))))
               (cond ((null? cs) best)
                     ((> (creature-hp (car cs)) (creature-hp best)) (loop (cdr cs) (car cs)))
                     (else (loop (cdr cs) best))))))
    (game-teleport! g (- (creature-x foe) dist) (creature-y foe) 0)
    foe))

(define (cast! g name . effects)
  (game-cast-spell! g (craft-custom-spell name effects)))

;; ---- Every effect executes ----

(let* ((g (new-caster)) (speed0 (game-walk-speed g)))
  (check-true "cast Feather-Stride" (game-cast-spell! g "Feather-Stride"))
  (check-near "feather lasts its duration" 11.0 (game-feather-time g))
  (check-near "fortify-speed also applies" 11.0 (game-swift-time g))
  (let ((both (game-walk-speed g)))
    (check-true "faster than before" (> both speed0))
    (let ((g2 (new-caster)))
      (cast! g2 "Moth" '(feather 30 11 self))
      (check-true "both effects beat feather alone" (> both (game-walk-speed g2)))))
  (repeat 12 (lambda () (game-update! g 1.0 0 0 0)))
  (check-near "speed returns to normal" speed0 (game-walk-speed g)))

(let* ((g (new-caster)) (c (game-character g)))
  (character-health-set! c 10)
  (check-true "cast heal and jump"
              (cast! g "Bounding Balm" '(restore-health 7 1 self) '(fortify-jump 100 6 self)))
  (check-equal "healed by exactly the magnitude" 17 (character-health c))
  (check-near "vault lasts its duration" 6.0 (game-vault-time g))
  (game-update! g 1/60 0 0 0)
  (check-true "lifted" (> (game-vault-z g) 0.0)))

(let* ((g (new-caster)) (c (game-character g)))
  (character-health-set! c 10)
  (cast! g "Slow Balm" '(restore-health 4 3 self))
  (check-equal "first second of healing" 14 (character-health c))
  (repeat 5 (lambda () (game-update! g 1.0 0 0 0)))
  (check-equal "heals once per second of duration" 22 (character-health c)))

;; ---- Magnitude matters ----

(define (speed-under . effects)
  (let ((g (new-caster)))
    (apply cast! g "Test" effects)
    (game-walk-speed g)))
(check-true "stronger fortify-speed is faster"
            (> (speed-under '(fortify-speed 60 5 self)) (speed-under '(fortify-speed 5 5 self))))
(check-true "stronger feather is faster"
            (> (speed-under '(feather 90 5 self)) (speed-under '(feather 5 5 self))))
(define (height-under mag)
  (let ((g (new-caster)))
    (cast! g "Hop" (list 'fortify-jump mag 2 'self))
    (repeat 20 (lambda () (game-update! g 1/60 0 0 0)))
    (game-vault-z g)))
(check-true "stronger fortify-jump is higher" (> (height-under 300) (height-under 50)))

(let ((g (new-caster)))
  (cast! g "Sense" '(detect-horrors 8 4 self) '(chameleon 20 5 self) '(telekinesis 5 6 self))
  (check-near "detect duration" 4.0 (game-detect-time g))
  (check-equal "detect range" 8 (game-detect-range g))
  (check-near "veil duration" 5.0 (game-veil-time g))
  (check-near "beckon duration" 6.0 (game-beckon-time g)))

;; ---- Ranges ----

;; Foes stand within 0.96 tiles, where Aruun strikes; from farther off, ready!'s one
;; long step would carry him past the player.

(let ((g (new-caster)))
  (enter-crypt! g)
  (let* ((foe (face-foe! g 0.9)) (hp0 (creature-hp foe)))
    (check-true "cast touch fire and frenzy"
                (cast! g "Spite" '(fire-damage 5 1 touch) '(frenzy 7 9 touch)))
    (check-equal "touch needs no projectile" '() (game-projectiles g))
    (check-equal "fire and frenzy both hurt" (- hp0 5 1) (creature-hp foe))
    (check-near "frenzy lasts its duration plus the skill bonus"
                (+ 9.0 (* 0.04 (character-skill (game-character g) 'illusion)))
                (creature-frenzy foe))
    (ready! g)
    (let ((hp1 (creature-hp foe)))
      (cast! g "Misplaced Mercy" '(restore-health 3 1 touch))
      (check-equal "touch healing mends the foe" (+ hp1 3) (creature-hp foe)))
    (game-turn! g pi)
    (ready! g)
    (let ((hp1 (creature-hp foe)))
      (cast! g "Spite" '(fire-damage 5 1 touch))
      (check-equal "touch misses behind you" hp1 (creature-hp foe)))))

(let ((g (new-caster)))
  (enter-crypt! g)
  (let* ((foe (face-foe! g 1.0)) (hp0 (creature-hp foe)))
    (cast! g "Cinder Rot" '(fire-damage 6 1 target) '(poison-damage 2 3 target)
           '(fortify-speed 10 20 self))
    (check-equal "damage shares one bolt" 1 (length (game-projectiles g)))
    (check-near "self effect lands at once" 20.0 (game-swift-time g))
    (repeat 20 (lambda () (game-update! g 1/60 0 0 0)))
    (check-equal "bolt carries both effects" (- hp0 6 2) (creature-hp foe))
    (repeat 5 (lambda () (game-update! g 1.0 0 0 0)))
    (check-equal "rot lasts its duration" (- hp0 6 6) (creature-hp foe))))

(let ((g (new-caster)))
  (cast! g "Far Balm" '(feather 10 5 touch))
  (check-near "with nobody in reach, touch settles on you" 5.0 (game-feather-time g)))

;; Recall is found wherever it sits in the spell, and costs nothing when refused.
(let* ((g (new-caster)) (m0 (character-magicka (game-character g))))
  (check-false "secondary Recall needs a Mark"
               (cast! g "Bolt Home" '(feather 5 5 self) '(recall 1 0 self)))
  (check-equal "no magicka spent" m0 (character-magicka (game-character g)))
  (check-true "Mark first satisfies Recall"
              (cast! g "Stay Put" '(mark 1 0 self) '(recall 1 0 self))))

;; ---- Spellmaking at Brother Barnaby ----

(define (visit-barnaby! g)
  (game-teleport! g 114.5 107.8 north)
  (press! g 'e)
  (let loop ((ts (game-current-dialogue-topics g)))
    (cond ((null? ts) (check-true "Barnaby offers spellmaking" #f))
          ((equal? (cdar ts) "Craft Custom Spell") (press! g 'return))
          (else (press! g 'down) (loop (cdr ts))))))

(let* ((g (new-caster)) (c (game-character g)))
  (visit-barnaby! g)
  (check-equal "opens spellmaking" 'spellmake (game-state g))
  (check-equal "default name" "Barnaby's Hex" (game-spellmake-name g))
  (check-equal "starts with one effect" 1 (length (game-spellmake-effects g)))

  ;; Row 0 is the name, and letters there are text rather than commands.
  (check-false "starts on an effect" (game-spellmake-naming? g))
  (type! g "zzz")
  (check-equal "typing elsewhere is ignored" "Barnaby's Hex" (game-spellmake-name g))
  (press! g 'up)
  (check-true "on the name" (game-spellmake-naming? g))
  (repeat 3 (lambda () (press! g 'backspace)))
  (type! g "Balm")
  (press! g 's 'w 'x)
  (check-equal "name edited" "Barnaby's Balm" (game-spellmake-name g))
  (check-true "letters do not leave the name" (game-spellmake-naming? g))
  (repeat 60 (lambda () (type! g "m")))
  (check-equal "name length is capped" 24 (string-length (game-spellmake-name g)))
  (repeat 30 (lambda () (press! g 'backspace)))
  (check-equal "name can be emptied" "" (game-spellmake-name g))
  (check-true "an empty name still previews" (spell-record? (game-spellmake-preview g)))
  (press! g 'up 'return)
  (check-equal "a nameless spell is refused" 'spellmake (game-state g))
  (check-true "and says why" (> (string-length (game-spellmake-note g)) 0))
  (press! g 'down)
  (type! g "Bounding Balm")

  ;; Tune the first effect to restore-health 12 for 1s on self.
  (press! g 'down 'right 'right)
  (check-equal "effect cycled" 'restore-health (spell-effect-id (car (game-spellmake-effects g))))
  (press! g 'tab 'next-spell 'left 'left 'left)
  (check-equal "magnitude tuned" 12 (spell-effect-magnitude (car (game-spellmake-effects g))))
  (press! g 'tab)
  (repeat 40 (lambda () (press! g 'left)))
  (check-equal "duration stops at its minimum" 1
               (spell-effect-duration (car (game-spellmake-effects g))))
  (press! g 'tab)
  (check-equal "range" 'touch (spell-effect-range (car (game-spellmake-effects g))))
  (press! g 'left)
  (check-equal "range cycles" 'self (spell-effect-range (car (game-spellmake-effects g))))

  ;; Add up to four distinct effects, then remove down to one.
  (press! g 'down 'return 'down 'return 'down 'return)
  (let ((ids (map spell-effect-id (game-spellmake-effects g))))
    (check-equal "four effects" 4 (length ids))
    (check-true "effects are distinct"
                (let loop ((ids ids))
                  (or (null? ids) (and (not (memq (car ids) (cdr ids))) (loop (cdr ids)))))))
  (press! g 'down)
  (check-equal "no room to add a fifth" 'craft (game-spellmake-row-kind g))
  (press! g 'up)
  (repeat 6 (lambda () (press! g 'backspace)))
  (check-equal "the last effect stays" 1 (length (game-spellmake-effects g)))
  (check-equal "removal keeps the first effect" 'restore-health
               (spell-effect-id (car (game-spellmake-effects g))))

  ;; Second effect: fortify-jump. Every catalog effect stays valid as it cycles.
  (press! g 'down 'return)
  (repeat 13 (lambda ()
               (press! g 'right)
               (check-true "cycled draft is craftable" (spell-record? (game-spellmake-preview g)))))
  (let loop ((n 0))
    (when (and (< n 13)
               (not (eq? 'fortify-jump (spell-effect-id (cadr (game-spellmake-effects g))))))
      (press! g 'right)
      (loop (+ n 1))))

  (let* ((p (game-spellmake-preview g))
         (price (game-spellmake-price g))
         (gold0 (character-gold c)))
    (check-equal "price uses Deep-Watchers barter"
                 (merchant-buy-price (magic-spell-value p) c (game-factions g) 'deep-watchers)
                 price)
    (adjust-rep! (game-factions g) 'deep-watchers 50)
    (check-true "standing lowers the price" (< (game-spellmake-price g) price))
    (adjust-rep! (game-factions g) 'deep-watchers -50)

    (press! g 'down 'down)
    (check-equal "on the craft row" 'craft (game-spellmake-row-kind g))
    (character-gold-set! c (- price 1))
    (press! g 'return)
    (check-equal "too poor: still crafting" 'spellmake (game-state g))
    (check-equal "too poor: gold kept" (- price 1) (character-gold c))
    (check-equal "too poor: no spell" 12 (length (game-spells g)))

    (character-gold-set! c gold0)
    (press! g 'return)
    (check-equal "crafted and back outside" 'explore (game-state g))
    (check-equal "gold deducted" (- gold0 price) (character-gold c))
    (check-equal "spellbook grew" 13 (length (game-spells g)))
    (check-equal "new spell selected" "Bounding Balm" (magic-spell-name (game-active-spell g))))

  ;; Selectable with [ and ], castable with F.
  (press! g 'next-spell)
  (check-equal "] wraps to the first" 0 (game-spell-index g))
  (press! g 'prev-spell)
  (check-equal "[ reaches the custom spell" 12 (game-spell-index g))
  (character-health-set! c 10)
  (game-turn! g 3.14) ; from Barnaby, or the gift would be his
  (press! g 'f)
  (check-equal "F casts the first effect" 22 (character-health c))
  (check-true "F casts the second effect" (> (game-vault-time g) 0.0))

  ;; Names stay unique.
  (let ((gold0 (character-gold c)))
    (check-false "duplicate name refused"
                 (game-craft-spell! g "Mend Flesh" '((feather 5 5 self))))
    (check-equal "nothing charged" gold0 (character-gold c)))
  (check-true "crafted by call" (game-craft-spell! g "Barnaby's Hex" '((feather 5 5 self))))
  (visit-barnaby! g)
  (check-equal "default name avoids known spells" "Barnaby's Hex 2" (game-spellmake-name g))
  (press! g 'escape)
  (check-equal "escape leaves" 'explore (game-state g))

  ;; ---- Save and load ----
  (let ((path (string-append (or (get-environment-variable "TEST_TMPDIR") "/tmp")
                             "/ashmoor-spellmaking.scm"))
        (g2 (make-game)))
    (check-true "saved" (game-save! g path))
    (check-true "loaded" (game-load! g2 path))
    (check-equal "custom spells survive" 14 (length (game-spells g2)))
    (let ((a (list-ref (game-spells g) 12)) (b (list-ref (game-spells g2) 12)))
      (for-each (lambda (field) (check-equal "spell field survives" (field a) (field b)))
                (list magic-spell-name magic-spell-school magic-spell-cost
                      magic-spell-value magic-spell-range magic-spell-desc))
      (check-equal "effects survive"
                   (map spell-effect-magnitude (magic-spell-effects a))
                   (map spell-effect-magnitude (magic-spell-effects b))))
    (character-health-set! (game-character g2) 10)
    (check-true "loaded spell casts by name" (game-cast-spell! g2 "Bounding Balm"))
    (check-equal "loaded spell heals" 22 (character-health (game-character g2)))
    ;; Loading a chronicle without custom spells drops them and the stale selection.
    (let ((plain (new-caster)))
      (game-save! plain path)
      (game-select-spell! g2 13)
      (game-load! g2 path)
      (check-equal "spellbook replaced" 12 (length (game-spells g2)))
      (check-true "selection in range" (< (game-spell-index g2) 12)))
    ;; A well-formed save holding an impossible spell is refused outright.
    (let* ((d (game->save-data g))
           (ch (map (lambda (e)
                      (if (eq? (car e) 'spells)
                          '(spells ((name . "Cheat") (effects (fire-damage 9999 1 target))))
                          e))
                    (save-data-character d))))
      (write-save-file! path
        (make-save-data (save-data-seed d) (save-data-location d) (save-data-x d) (save-data-y d)
                        (save-data-angle d) (save-data-hours d) ch (save-data-inventory d)
                        (save-data-organs d) (save-data-weapons d) (save-data-mark d)
                        (save-data-quest-stage d) (save-data-journal d) (save-data-kills d)
                        (save-data-potions d) (save-data-reliquary? d) (save-data-crypts d) (save-data-people d)

                        (save-data-shifting? d)))
      (check-false "impossible spell rejected" (game-load! g path))
      (check-equal "live spellbook untouched" 14 (length (game-spells g))))
    (delete-file path))

  (start-run! g 42 (car classes))
  (check-equal "a new run forgets custom spells" 12 (length (game-spells g))))

(check-done)
