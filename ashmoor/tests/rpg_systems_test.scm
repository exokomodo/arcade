(import (scheme base) (scheme cxr) (scheme inexact) (check)
        (ashmoor world) (ashmoor character) (ashmoor combat) (ashmoor creature)
        (ashmoor weapons) (ashmoor alchemy) (ashmoor factions) (ashmoor dialogue)
        (ashmoor game))

(define pi (* 4 (atan 1)))
(define north (* -0.5 pi))
(define south (* 0.5 pi))

(define (press! g . keys) (for-each (lambda (k) (game-key! g k)) keys))

(define (find-class name)
  (let loop ((cs classes))
    (cond ((null? cs) (error "missing class" name))
          ((string=? (class-name (car cs)) name) (car cs))
          (else (loop (cdr cs))))))

(define (train-skill! c skill target)
  (let loop ()
    (when (< (character-skill c skill) target)
      (exercise! c skill 10000)
      (loop))))

(define (message-contains? g substr)
  (let ((slen (string-length substr)))
    (let loop ((ms (game-messages g)))
      (and (pair? ms)
           (or (let ((s (caar ms)))
                 (let ((len (string-length s)))
                   (let scan ((i 0))
                     (and (<= (+ i slen) len)
                          (or (string=? (substring s i (+ i slen)) substr)
                              (scan (+ i 1)))))))
               (loop (cdr ms)))))))

(define (find-topic-index g pred)
  (let loop ((ts (game-current-dialogue-topics g)) (i 0))
    (cond ((null? ts) #f)
          ((pred (caar ts)) i)
          (else (loop (cdr ts) (+ i 1))))))

(define (move-dialogue-to! g pred)
  (let ((idx (find-topic-index g pred)))
    (check-true "dialogue topic exists" (and idx #t))
    (let loop ()
      (when (not (= (game-dialogue-index g) idx))
        (press! g 'down)
        (loop)))))

(define (brew-until-success! g o1 o2)
  (let loop ((n 0))
    (when (< n 40)
      (game-add-organ! g o1)
      (game-add-organ! g o2)
      (let ((p (game-brew-potion! g o1 o2)))
        (if p p (loop (+ n 1)))))))

;; ---- 1. Armor equipping, unequipping, rating, block bonus, and encumbrance ----
(let ((g (make-game)))
  (start-run! g 42 (find-class "Ashguard"))
  (let* ((c (game-character g))
         (inv (game-inventory g))
         (base-ar (armor-rating c))
         (start-ar (game-total-armor-rating g))
         (start-blk (game-block-chance g))
         (start-speed (game-walk-speed g)))
    (check-true "starter moor-hide cuirass equipped"
                (let ((hit (assq 'cuirass (inv-equipped inv))))
                  (and hit (eq? (armor-id (cdr hit)) 'moor-hide-cuirass))))
    (check-true "starter armor boosts total rating" (> start-ar base-ar))
    (check-near "total rating matches combat + set rating"
                (+ base-ar (armor-set-rating c inv))
                start-ar)
    ;; Unequip cuirass -> drops to base armor rating and moves to pack.
    (let ((removed (game-unequip-slot! g 'cuirass)))
      (check-true "unequipped cuirass" (and removed (eq? (armor-id removed) 'moor-hide-cuirass)))
      (check-near "unarmored rating equals base" base-ar (game-total-armor-rating g))
      (check-true "unarmored walk speed >= starter speed"
                  (>= (game-walk-speed g) start-speed))
      (check-true "cuirass now listed as pack entry"
                  (let loop ((es (game-armor-entries g)))
                    (and (pair? es)
                         (or (and (eq? (caar es) 'pack)
                                  (eq? (armor-id (cdar es)) 'moor-hide-cuirass))
                             (loop (cdr es)))))))
    ;; Re-equip cuirass -> rating restored.
    (check-true "re-equipped moor-hide cuirass"
                (and (game-equip-armor! g 'moor-hide-cuirass) #t))
    (check-near "rating restored after re-equip" start-ar (game-total-armor-rating g))
    ;; Unowned armor rejected.
    (check-false "cannot equip unowned armor" (game-equip-armor! g 'iron-plate-cuirass))
    ;; Buy full heavy set including shield: rating & block rise, speed gently slowed without freezing.
    (character-gold-set! c 2000)
    (for-each (lambda (aid)
                (check-true "bought heavy armor piece" (and (game-buy-armor! g aid) #t)))
              '(iron-plate-helm iron-plate-cuirass iron-plate-greaves iron-plate-shield))
    (check-true "heavy armor raises total rating significantly"
                (> (game-total-armor-rating g) (+ start-ar 20)))
    (check-true "shield increases equipped block bonus"
                (> (equipped-block-bonus inv) 0))
    (check-true "shield raises block chance"
                (> (game-block-chance g) start-blk))
    (check-true "heavy encumbrance slows walk speed"
                (< (game-walk-speed g) start-speed))
    (check-true "encumbrance never freezes movement"
                (> (game-walk-speed g) 1.0))
    (check-true "higher armor absorbs more damage"
                (< (absorb-damage 20 (game-total-armor-rating g))
                   (absorb-damage 20 base-ar)))))

;; ---- 2. Buying armor, selling organs, selling weapons, and Orlo UI tabs ----
(let ((g (make-game)))
  (start-run! g 77 (find-class "Ashguard"))
  (let ((c (game-character g)))
    (character-gold-set! c 5)
    (check-false "cannot buy armor without enough marks"
                 (game-buy-armor! g 'iron-plate-cuirass))
    ;; Cannot sell last remaining weapon.
    (check-false "cannot sell last weapon" (game-sell-weapon! g 'ash-iron-longsword))
    ;; Buy a spare weapon & sell the equipped one; remaining weapon stays equipped & synced.
    (character-gold-set! c 500)
    (let ((merc-xp0 (character-skill-xp c 'mercantile))
          (merc0 (character-skill c 'mercantile)))
      (check-true "bought spare spear" (and (game-buy-weapon! g 'whalers-bone-spear) #t))
      (check-equal "2 weapons owned" 2 (length (game-weapons g)))
      (let ((gold-before (character-gold c))
            (sold (game-sell-weapon! g 'whalers-bone-spear)))
        (check-true "sold equipped spare weapon" (and sold (> sold 0)))
        (check-equal "gold increased on weapon sale" (+ gold-before sold) (character-gold c))
        (check-equal "1 weapon remains" 1 (length (game-weapons g)))
        (check-equal "re-equipped surviving sword" 'ash-iron-longsword (weapon-id (game-weapon g)))
        (check-equal "inventory unequipped weapons empty" '() (inv-weapons (game-inventory g)))
        (check-true "mercantile exercised"
                    (or (> (character-skill c 'mercantile) merc0)
                        (> (character-skill-xp c 'mercantile) merc-xp0)))))
    ;; Add and sell an organ.
    (game-add-organ! g 'gaping-maw)
    (check-equal "organs synced with inventory"
                 (inv-organs (game-inventory g))
                 (game-organs g))
    (let ((gold-before (character-gold c))
          (expected (game-organ-sell-price g 'gaping-maw))
          (sold (game-sell-organ! g 'gaping-maw)))
      (check-equal "sold organ for exact mercantile price" expected sold)
      (check-equal "gold credited on organ sale" (+ gold-before expected) (character-gold c))
      (check-equal "organ removed from inventory" '() (game-organs g)))
    ;; Orlo UI tab cycle: graft -> shop -> armor -> sell -> graft.
    (game-add-organ! g 'ichor-sac)
    (character-gold-set! c 500)
    (game-teleport! g 109.5 111.8 north)
    (press! g 'e 'return)
    (check-equal "starts on graft tab" 'graft (game-graft-tab g))
    (press! g 'tab)
    (check-equal "tab 1 -> shop" 'shop (game-graft-tab g))
    (press! g 'tab)
    (check-equal "tab 2 -> armor" 'armor (game-graft-tab g))
    (let ((gold0 (character-gold c)))
      (press! g 'return)
      (check-true "bought moor-hide helm via armor shop UI"
                  (< (character-gold c) gold0))
      (check-true "moor-hide helm equipped"
                  (let ((hit (assq 'helm (inv-equipped (game-inventory g)))))
                    (and hit (eq? (armor-id (cdr hit)) 'moor-hide-helm)))))
    (press! g 'tab)
    (check-equal "tab 3 -> sell" 'sell (game-graft-tab g))
    (check-true "sell entries include ichor-sac"
                (and (pair? (game-sell-entries g))
                     (eq? (cdar (game-sell-entries g)) 'ichor-sac)))
    (let ((gold0 (character-gold c)))
      (press! g 'return)
      (check-true "sold organ via UI sell tab" (> (character-gold c) gold0))
      (check-equal "ichor-sac removed after UI sale" '() (game-organs g)))
    (press! g 'tab)
    (check-equal "tab 4 -> repair" 'repair (game-graft-tab g))
    (press! g 'tab)
    (check-equal "tab 5 wraps back to graft" 'graft (game-graft-tab g))
    (press! g 'escape)))

;; ---- 3. Organ harvest -> chitin-shard mapping -> brew (fizzle & success) -> drink + side effects ----
(let ((g (make-game)))
  (start-run! g 42 (find-class "Graft-Surgeon"))
  (let ((c (game-character g)))
    ;; Harvest a slain gulp-hound in the crypt.
    (game-teleport! g 111.5 114.5 south)
    (press! g 'e)
    (let ((gh (let loop ((cs (game-creatures g)))
                (cond ((null? cs) #f)
                      ((eq? (creature-kind (car cs)) 'gulp-hound) (car cs))
                      (else (loop (cdr cs)))))))
      (check-true "found gulp-hound" (and gh #t))
      (creature-hurt! gh 1000)
      (game-teleport! g (- (creature-x gh) 0.7) (creature-y gh) 0)
      (press! g 'e)
      (check-true "harvested gaping-maw synced into inv-organs"
                  (and (memq 'gaping-maw (inv-organs (game-inventory g))) #t)))
    ;; chitin-shard maps cleanly to pale-chitin for brewing.
    (check-equal "chitin-shard maps to pale-chitin" 'pale-chitin (organ->alchemical-id 'chitin-shard))
    (game-add-organ! g 'chitin-shard)
    (check-true "chitin-shard counts as brewable"
                (and (memq 'chitin-shard (game-brewable-organs g)) #t))
    (let ((p-chitin (brew-until-success! g 'chitin-shard 'gaping-maw)))
      (check-true "brewed potion with chitin-shard" (potion? p-chitin))
      (check-true "brewed potion stored in inventory"
                  (and (memq p-chitin (inv-potions (game-inventory g))) #t))
      (check-true "drank chitin potion" (and (game-drink-brewed-potion! g p-chitin) #t))
      (check-true "shield buff active from pale-chitin" (> (game-shield-time g) 0.0)))
    ;; Deterministic fizzle test with low-alchemy Ashguard.
    (let ((gf (make-game)))
      (start-run! gf 1 (find-class "Ashguard"))
      (let loop ((n 0) (saw-fizzle? #f))
        (if (or saw-fizzle? (>= n 40))
            (check-true "low-skill brewer experiences fizzle consuming organs" saw-fizzle?)
            (begin
              (game-add-organ! gf 'gaping-maw)
              (game-add-organ! gf 'ichor-sac)
              (let ((res (game-brew-potion! gf 'gaping-maw 'ichor-sac)))
                (check-equal "both organs consumed even on fizzle/success" '() (game-organs gf))
                (loop (+ n 1) (not res)))))))
    ;; Train alchemy high and test all key brewed potion primary & side effects.
    (train-skill! c 'alchemy 85)
    ;; Gullet-Bile Draught: restore-health + non-lethal caustic-sting.
    (let ((p1 (brew-until-success! g 'gaping-maw 'ichor-sac)))
      (check-true "brewed Gullet-Bile Draught" (potion? p1))
      (character-health-set! c 1)
      (check-true "drank Gullet-Bile Draught" (and (game-drink-brewed-potion! g p1) #t))
      (check-true "player remains alive (>= 1 HP)" (>= (character-health c) 1))
      (check-true "side effect logged" (message-contains? g "Side effect:"))
      (check-true "side effect timer active" (> (game-side-effect-time g) 0.0)))
    ;; Lantern-Whisper Tincture: detect-horrors + phantom-whispers.
    (let ((p2 (brew-until-success! g 'vitreous-eye 'whispering-tendril)))
      (check-true "brewed Lantern-Whisper Tincture" (potion? p2))
      (game-drink-brewed-potion! g p2)
      (check-true "detect horrors active" (> (game-detect-time g) 0.0))
      (check-true "phantom whispers triggered murmur flash" (> (game-murmur-time g) 0.0)))
    ;; Belfry Leap-Ichor: fortify-jump.
    (let ((p3 (brew-until-success! g 'hollow-bell 'coiled-tendril)))
      (check-true "brewed Belfry Leap-Ichor" (potion? p3))
      (game-drink-brewed-potion! g p3)
      (check-true "fortify jump set vault timer" (> (game-vault-time g) 0.0)))
    ;; Ossuary Titan-Brine: fortify-strength + lead-sluggishness.
    (let ((speed-before (game-walk-speed g))
          (p4 (brew-until-success! g 'rib-spine 'rib-knuckle)))
      (check-true "brewed Ossuary Titan-Brine" (potion? p4))
      (game-drink-brewed-potion! g p4)
      (check-true "fortify timer active" (> (game-fortify-time g) 0.0))
      (check-equal "lead-sluggishness side effect active"
                   'lead-sluggishness
                   (game-active-side-effect g))
      (check-true "lead-sluggishness slows walk speed"
                  (< (game-walk-speed g) speed-before)))))

;; ---- 4. Joining 3 factions, disposition shifts, and rank advancement gating ----
(let ((g (make-game)))
  (start-run! g 42 (find-class "Ashguard"))
  (let* ((c (game-character g))
         (fst (game-factions g))
         (hk0 (faction-disposition fst c 'hearth-keepers))
         (dw0 (faction-disposition fst c 'deep-watchers)))
    (check-true "joined graft-guild" (game-join-faction! g 'graft-guild))
    (check-false "double join graft-guild returns #f" (game-join-faction! g 'graft-guild))
    (check-true "joining graft-guild lowers hearth-keepers disp"
                (< (faction-disposition fst c 'hearth-keepers) hk0))
    (check-true "joining graft-guild lifts deep-watchers disp"
                (> (faction-disposition fst c 'deep-watchers) dw0))
    (check-true "joined hearth-keepers" (game-join-faction! g 'hearth-keepers))
    (check-true "joined deep-watchers" (game-join-faction! g 'deep-watchers))
    (for-each (lambda (fid)
                (check-true "member of all 3 factions" (faction-member? fst fid)))
              '(hearth-keepers graft-guild deep-watchers))
    ;; Rank advancement gated before rep meets threshold.
    (check-false "rank 2 blocked at rep 0" (game-advance-rank! g 'hearth-keepers))
    (adjust-rep! fst 'hearth-keepers 20)
    (check-equal "promoted to hearth-keepers rank 2" 2 (game-advance-rank! g 'hearth-keepers))
    (check-equal "rank 2 title" "Ember-Bearer" (faction-rank-name fst 'hearth-keepers))
    ;; Rank 2 unlocks lore and second quest on Ilsa's dynamic dialogue topics.
    (game-teleport! g 109.5 106.0 north)
    (press! g 'e)
    (check-true "shrine-rites lore unlocked at rank 2"
                (and (find-topic-index g (lambda (id) (equal? id '(faction-topic hearth-keepers shrine-rites)))) #t))
    (check-true "unquiet-bell quest unlocked at rank 2"
                (and (find-topic-index g (lambda (id) (equal? id '(faction-accept-quest unquiet-bell)))) #t))
    (press! g 'escape)))

;; ---- 5. Mercantile, Personality, and Disposition pricing ----
(let ((g-base (make-game))
      (g-low (make-game))
      (g-high (make-game))
      (g-rival (make-game)))
  (start-run! g-base 42 (find-class "Ashguard"))
  (start-run! g-low 42 (find-class "Ashguard") 'lantern-child)
  (start-run! g-high 42 (find-class "Ashguard") 'hollow-kin 'the-whisperer)
  (start-run! g-rival 42 (find-class "Ashguard"))
  (check-equal "default ashguard pays 25 at Mirella" 25 (game-potion-price g-base))
  (check-true "low personality pays more at Mirella"
              (> (game-potion-price g-low) (game-potion-price g-base)))
  (check-true "high personality + mercantile pays less at Mirella"
              (< (game-potion-price g-high) (game-potion-price g-base)))
  (train-skill! (game-character g-high) 'mercantile 60)
  (check-true "higher mercantile lowers Orlo weapon price"
              (< (game-weapon-price g-high 'whalers-bone-spear)
                 (game-weapon-price g-base 'whalers-bone-spear)))
  (check-true "higher mercantile lowers Orlo armor price"
              (< (game-armor-price g-high 'iron-plate-cuirass)
                 (game-armor-price g-base 'iron-plate-cuirass)))
  (check-true "higher mercantile raises organ sell price"
              (> (game-organ-sell-price g-high 'gaping-maw)
                 (game-organ-sell-price g-base 'gaping-maw)))
  (game-join-faction! g-rival 'hearth-keepers)
  (check-true "joining rival faction raises Orlo armor price"
              (> (game-armor-price g-rival 'iron-plate-cuirass)
                 (game-armor-price g-base 'iron-plate-cuirass))))

;; ---- 6. Branching faction quests across burn / spare / harvest + dialogue UI ----
(let ((g (make-game)))
  (start-run! g 42 (find-class "Ashguard"))
  (let ((c (game-character g))
        (fst (game-factions g)))
    ;; Hearth-Keepers 'cold-brazier -> 'burn via Ilsa dialogue UI.
    (game-teleport! g 109.5 106.0 north)
    (press! g 'e)
    (move-dialogue-to! g (lambda (id) (equal? id '(faction-join hearth-keepers))))
    (press! g 'return)
    (check-true "joined hearth-keepers via dialogue" (faction-member? fst 'hearth-keepers))
    (move-dialogue-to! g (lambda (id) (equal? id '(faction-accept-quest cold-brazier))))
    (press! g 'return)
    (check-equal "cold-brazier active stage 10" 10 (quest-stage fst 'cold-brazier))
    (press! g 'escape)
    ;; Burn it out at its shrine in the Sunken Ossuary, then report back.
    (game-teleport! g 111.5 114.5 south)
    (press! g 'e)
    (let ((site (car (game-quest-sites g))))
      (game-teleport! g (- (quest-site-x site) 0.7) (quest-site-y site) 0)
      (press! g 'e 'return))
    (check-equal "cold-brazier advanced to stage 20" 20 (quest-stage fst 'cold-brazier))
    (game-ascend-crypt! g)
    (game-teleport! g 109.5 106.0 north)
    (press! g 'e)
    (let ((gold0 (character-gold c)))
      (move-dialogue-to! g (lambda (id) (equal? id '(faction-report-quest cold-brazier))))
      (press! g 'return)
      (check-equal "cold-brazier completed" 'completed (quest-state fst 'cold-brazier))
      (check-equal "burn outcome recorded" 'burn (quest-outcome-choice (quest-outcome fst 'cold-brazier)))
      (check-equal "burn rep shift HK +20" 20 (faction-rep fst 'hearth-keepers))
      (check-equal "burn rep shift GG -5" -5 (faction-rep fst 'graft-guild))
      (check-true "burn gold paid" (> (character-gold c) gold0))
      (check-true "blessed-tinderbox granted ash-scale-helm"
                  (let loop ((es (game-armor-entries g)))
                    (and (pair? es)
                         (or (eq? (armor-id (cdar es)) 'ash-scale-helm)
                             (loop (cdr es)))))))
    (press! g 'escape)

    ;; Graft-Guild 'gilded-maw -> 'harvest.
    (game-join-faction! g 'graft-guild)
    (check-equal "accepted gilded-maw" 10 (game-accept-faction-quest! g 'gilded-maw))
    (let ((out (game-resolve-faction-quest! g 'gilded-maw 'harvest)))
      (check-true "harvest outcome returned" (quest-outcome? out))
      (check-equal "harvest outcome rep GG +15 net" 15 (faction-rep fst 'graft-guild))
      (check-equal "harvest outcome rep HK +10 net" 10 (faction-rep fst 'hearth-keepers))
      (check-true "harvest granted serrated-mandible organ"
                  (and (memq 'serrated-mandible (game-organs g)) #t)))

    ;; Deep-Watchers 'salt-lantern -> 'spare.
    (game-join-faction! g 'deep-watchers)
    (check-equal "accepted salt-lantern" 10 (game-accept-faction-quest! g 'salt-lantern))
    (let ((out (game-resolve-faction-quest! g 'salt-lantern 'spare)))
      (check-true "spare outcome returned" (quest-outcome? out))
      (check-equal "spare outcome rep DW +20" 20 (faction-rep fst 'deep-watchers))
      (check-true "spare granted pale-chitin-greaves"
                  (let loop ((es (game-armor-entries g)))
                    (and (pair? es)
                         (or (eq? (armor-id (cdar es)) 'pale-chitin-greaves)
                             (loop (cdr es)))))))))

;; ---- 7. Inventory & Alchemy menu state transitions + Mirella shortcut ----
(let ((g (make-game)))
  (start-run! g 42 (find-class "Graft-Surgeon"))
  (train-skill! (game-character g) 'alchemy 85)
  (press! g 'i)
  (check-equal "I opens inventory" 'inventory (game-state g))
  (check-equal "starts on armor tab" 'armor (game-inv-tab g))
  ;; Unequip & re-equip starter cuirass via ENTER on armor tab.
  (press! g 'return)
  (check-false "cuirass unequipped via inventory UI"
               (assq 'cuirass (inv-equipped (game-inventory g))))
  (press! g 'return)
  (check-true "cuirass re-equipped via inventory UI"
              (and (assq 'cuirass (inv-equipped (game-inventory g))) #t))
  ;; Cycle through all 5 tabs.
  (press! g 'tab)
  (check-equal "weapons tab" 'weapons (game-inv-tab g))
  (press! g 'return)
  (press! g 'tab)
  (check-equal "potions tab" 'potions (game-inv-tab g))
  (press! g 'tab)
  (check-equal "misc tab" 'misc (game-inv-tab g))
  (press! g 'tab)
  (check-equal "alchemy tab" 'alchemy (game-inv-tab g))
  ;; Close with I.
  (press! g 'i)
  (check-equal "I closes inventory" 'explore (game-state g))
  ;; Jump straight into Alchemy tab via Mirella's "Brew Organ Draught".
  (game-add-organ! g 'gaping-maw)
  (game-add-organ! g 'ichor-sac)
  (game-teleport! g 116.5 109.8 north)
  (press! g 'e 'down 'return)
  (check-equal "Mirella opens inventory" 'inventory (game-state g))
  (check-equal "Mirella jumps to alchemy tab" 'alchemy (game-inv-tab g))
  ;; Navigate slots and brew via ENTER (retry until success).
  (press! g 'down 'right 'up 'left)
  (let loop ((n 0))
    (when (and (< n 20) (null? (game-brewed-potions g)))
      (when (< (length (game-brewable-organs g)) 2)
        (game-add-organ! g 'gaping-maw)
        (game-add-organ! g 'ichor-sac))
      (press! g 'return)
      (loop (+ n 1))))
  (check-true "brewed a potion via alchemy UI" (pair? (game-brewed-potions g)))
  ;; Switch to potions tab (3 TABs from alchemy: armor -> weapons -> potions) and drink brewed potion.
  (press! g 'tab 'tab 'tab 'down 'return)
  (check-equal "drank brewed potion via potions UI" '() (game-brewed-potions g))
  (press! g 'escape)
  (check-equal "ESC closes inventory" 'explore (game-state g)))

(check-done)
