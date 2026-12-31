;; Session state machine:
;; title -> chargen (<-> custom-class) -> explore <-> dialogue / quest-site / graft / spellmake /
;; inventory / journal / sheet / levelup / arrest / chest / paused, explore -> dead.
;; Menus stop the clock, as in the old games.
(define-library (ashmoor game)
  (export make-game start-run! game-state game-seed game-shifting? game-seed-input game-new-shifting? game-class-index
          game-race-index game-birthsign-index game-chargen-column
          game-custom-name game-custom-specialization game-custom-favored
          game-custom-majors game-custom-minors game-custom-section game-custom-index
          game-custom-naming? game-custom-problem game-custom-preview
          game-character game-world game-town game-dungeon game-px game-py game-angle
          game-creatures near-creatures game-people near-people game-person service-provider
          game-items near-items game-furniture game-projectiles game-messages game-journal
          game-quest-stage game-hours game-potions game-has-reliquary? game-kills
          game-swing-time game-swing-progress game-pace game-stride
          game-down? game-down-time player-down-seconds game-hurt-time game-shake-time game-show-map?
          game-dialogue-npc game-dialogue-index game-dialogue-text
          game-levelup-index game-levelup-chosen
          game-weapon game-weapons game-organs
          game-inventory game-brewed-potions game-armor-entries
          game-total-armor-rating game-block-chance game-walk-speed game-jump-height
          game-equip-armor! game-unequip-slot!
          game-armor-shop-index game-sell-index game-sell-entries
          game-buy-armor! game-sell-organ! game-sell-weapon!
          shop-stock game-shop-stock arrow-bundle game-stock-price game-buy-arrows! quiver-size game-arrow-count game-arrow
          game-carry! game-drop-item! game-misc-stacks game-sell-item! game-item-sell-price stack-name
          game-stolen-count game-stolen-note
          game-bounty game-bounties chest-rows duty-objective arrest-choices arrest-title arrest-text
          game-inv-tab game-inv-index game-alchemy-row
          game-brewable-organs game-alchemy-slot-1 game-alchemy-slot-2
          game-brew-potion! game-drink-brewed-potion! organ->alchemical-id
          game-shield-time game-shield-bonus game-fortify-time game-fortify-bonus
          game-side-effect-time game-active-side-effect
          game-factions game-current-dialogue-topics
          game-join-faction! game-advance-rank!
          game-accept-faction-quest! game-resolve-faction-quest!
          game-quest-sites quest-site-quest quest-site-x quest-site-y
          game-site-choices game-site-quest game-site-index game-site-picked? game-quest-objective
          game-potion-price game-weapon-price game-armor-price game-offer game-disposition game-standing game-quarter
          game-organ-sell-price game-weapon-sell-price
          game-strike-kind game-charge game-charging? game-blocking? game-block-time
          game-begin-charge! game-release-charge! game-swing! game-set-block!
          game-set-sprint! game-sprinting? game-sneaking? game-seen?
          game-begin-leap! game-release-leap! game-leap-charge game-leap-full-time game-leap-distance game-leap-farthest
          game-add-organ! game-equip-weapon!
          mirella-potion-price weapon-shop-price
          game-graft-tab game-fence game-merchant game-graft-row game-graft-base-index
          game-graft-hilt-index game-graft-edge-index game-graft-catalyst-index
          game-shop-index game-graft-bases game-available-organs
          game-graft-preview game-graft-comparison game-graft! game-buy-weapon!
          game-spells game-spell-index game-active-spell game-select-spell! game-cast-spell!
          game-spellmake-name game-spellmake-effects game-spellmake-row game-spellmake-field
          game-spellmake-note game-spellmake-row-kind game-spellmake-naming?
          game-spellmake-preview game-spellmake-price game-craft-spell!
          game-spell-cost game-cast-chance
          game-mark game-location game-vault-time game-vault-z game-airborne? game-detect-time game-veil-time game-murmur-time
          game-crypt-depth game-crypt-tier game-crypt-tier-name game-place-name game-found-places game-asleep? person-asleep?
          game-tier-hp-scale game-creature-effective-max-hp
          game-locks game-traps game-secrets game-crypt-keys
          lock-entry? lock-entry-lock lock-entry-x lock-entry-y lock-entry-loot game-lock-state
          trap-entry? trap-entry-trap trap-entry-x trap-entry-y
          game-descend-crypt! game-ascend-crypt!
          game-beckon-time game-feather-time game-swift-time game-detect-range game-hearing game-notice-range
          game-trap-status game-trap-status-time
          game->save-data game-save! game-load! game-save-exists?
          game-drain-audio-cues!
          game-target game-weapon-frames
          game-callouts callout-text callout-kind callout-time callout-duration
          item-kind item-x item-y item-amount item-z item-thing projectile-x projectile-y projectile-z projectile-kind
          game-prompt game-prompt-detail game-key! game-click! game-list-top game-set-list-top!
          game-row-item game-worn-item game-compared-item game-item-stats
          game-reading game-repair-entries game-repair-price game-jar-price
          game-enchant-row game-enchant-item game-enchant-effect game-enchant-jar game-enchant-price
          game-topics game-transcript game-transcript-top game-set-transcript-top! game-turn! game-set-pitch! game-teleport! game-change-moor! game-visit! say! game-set-creatures! game-update! hours->clock)
  (import (scheme base) (scheme char) (scheme cxr) (scheme inexact)
          (only (komodo world) entity-id entity-kind entity-x entity-y entity-angle entity-prop) (ashmoor attitudes) (ashmoor rng) (ashmoor world) (ashmoor raycast)
          (ashmoor character) (ashmoor combat) (ashmoor creature) (ashmoor dialogue)
          (ashmoor people) (ashmoor weapons) (ashmoor magic) (ashmoor alchemy) (ashmoor factions)
          (ashmoor dungeon_interact) (ashmoor moor) (ashmoor place) (ashmoor items) (ashmoor game_crypt) (ashmoor game_map) (ashmoor game_state) (ashmoor game_body)
          (ashmoor game_trade) (ashmoor game_gear) (ashmoor game_social) (ashmoor game_law) (ashmoor game_guild) (ashmoor game_routine) (ashmoor game_theft) (ashmoor game_guard) (ashmoor game_save))
  (begin
    (define pi (* 4 (atan 1)))
    (define timescale 30) ; game seconds per real second

    ;; A projectile is a vector: #(x y dx dy kind speed cargo charge z vz), and the player's
    ;; have one more field: whether the player was sneaking unnoticed on launch.
    ;; speed is along the ground, z is its height, and vz how fast it rises. kind is
    ;; 'dart, 'bile, or 'arrow from the player, 'enemy-bile or 'gaze-orb from a
    ;; horror. An arrow's cargo is (weapon . arrow); a spell's, its effects; a
    ;; horror's shot's, the horror.
    (define spell-projectile-speed 8)

    ;; Heights in tiles: the eye of someone standing, and crypt ceilings.
    (define eye-height 0.5)
    (define crypt-height 1)

    ;; Names of the levels whose keys are carried, dungeon by dungeon.
    (define (game-crypt-keys g)
      (map level-name
           (filter (lambda (l) (matching-key-in-inventory g (crypt-key-id l))) (dungeon-levels))))

    ;; Where the player is, as the screen shows it: a dungeon's level, the place outdoors
    ;; they are beside, or else the region.
    (define (game-place-name g)
      (cond
        ((in-dungeon? g) (level-name (game-location g)))
        ((indoors? g) (world-name (game-world g)))
        (else
          (let ((spot (spot-here g)))
            (if spot
                (entity-prop spot 'name)
                (cdr (assq 'name (region-row region-rows (game-px g) (game-py g)))))))))

    ;; Discovery

    ;; The settlement, landmark, or small place outdoors that the player is at, or #f. Leaping
    ;; over one is not finding it.
    (define (spot-here g)
      (and (not (indoors? g)) (not (%leap g)) (place-at (game-px g) (game-py g) 'settlement 'landmark 'wayside)))

    ;; Names a place the first time the player comes to it, and marks it on the map for good.
    (define (discover! g)
      (let ((spot (spot-here g)))
        (when (and spot (not (memv (entity-id spot) (%found g))))
          (%found-set! g (cons (entity-id spot) (%found g)))
          (say! g (string-append "You have found " (entity-prop spot 'name) ".")))))

    ;; The entities of the places the player has found.
    (define (game-found-places g)
      (filter (lambda (e) (memv (entity-id e) (%found g))) (moor-entities 'settlement 'landmark 'wayside)))

    ;; Plants

    (define regrow-hours 72)

    ;; Puts back what was gathered long enough ago. Call it outdoors.
    (define (regrow! g)
      (define (grown? p) (>= (- (game-hours g) (cdr p)) regrow-hours))
      (when (any? grown? (%gathered g))
        (add-items! g (map entity->item
                           (filter (lambda (e) (let ((p (assv (entity-id e) (%gathered g)))) (and p (grown? p))))
                                   (moor-entities 'plant))))
        (%gathered-set! g (filter (lambda (p) (not (grown? p))) (%gathered g)))))

    (define (any? ok? xs) (and (pair? xs) (or (ok? (car xs)) (any? ok? (cdr xs)))))

    (define (plant? it) (and (memq (item-thing it) alchemical-plants) #t))

    ;; Runs

    (define (ensure-level! g location)
      (let ((existing (assoc location (%levels g))))
        (if existing
            (cdr existing)
            (let ((lvl (run-level (game-seed g) location (game-shifting? g))))
              (%levels-set! g (cons (cons location lvl) (%levels g)))
              lvl))))

    ;; Moves the player to a location, at (x y angle) or else where it is entered.
    (define (go-to! g location . spot)
      (let ((w (level-world (ensure-level! g location))) (falling (flying-arrows g)))
        (when (pair? falling) (add-items! g falling))
        (%location-set! g location)
        (apply enter-world! g w
               (if (pair? spot)
                   spot
                   (list (world-spawn-x w) (world-spawn-y w) (world-spawn-angle w))))
        (restock! g)
        (note-deed! g 'visit location)))

    ;; Where the current dungeon's first level comes out.
    ;; ponytail: always its first entrance, until a dungeon has two
    (define (way-out g)
      (car (place-entrances (find-place (car (game-location g))))))

    ;; Optional: a race, a birthsign, and whether every dungeon is generated from the seed
    ;; instead of loaded from its map.
    (define (start-run! g seed class . opts)
      (let* ((race (if (pair? opts) (car opts) default-race))
             (sign (if (and (pair? opts) (pair? (cdr opts))) (cadr opts) default-birthsign))
             (shifting? (and (= (length opts) 3) (list-ref opts 2)))
             (rng (make-rng seed))
             (levels (run-levels seed rng shifting?)))
        (%seed-set! g seed)
        (%rng-set! g rng)
        (%character-set! g (make-character class race sign))
        (%levels-set! g levels)
        (%shifting-set! g shifting?)
        (%everyone-set! g (make-people))
        (%projectiles-set! g '())
        (%dots-set! g '())
        (%stage-set! g 0)
        (%journal-set! g '())
        (%messages-set! g '())
        (%callouts-set! g '())
        (%hours-set! g 9.0)
        (%potions-set! g 1)
        (%reliquary-set! g #f)
        (%kills-set! g 0)
        (%swing-set! g 0.0)
        (%cooldown-set! g 0.0)
        (%hurt-set! g 0.0)
        (%shake-set! g 0.0)
        (%bile-ticks-set! g 0)
        (%bile-timer-set! g 0.0)
        (%walked-set! g 0.0)
        (%show-map-set! g #f)
        (%dialogue-npc-set! g 'ilsa)
        (%charging-set! g #f)
        (%charge-set! g 0.0)
        (%blocking-set! g #f)
        (%sprint-set! g #f)
        (%sneaking-set! g #f)
        (%stolen-set! g '())
        (%bounties-set! g '())
        (%assaulted-set! g '())
        (%trespassed-set! g #f)
        (%chaser-set! g #f)
        (%block-time-set! g 0.0)
        (%strike-kind-set! g 'chop)
        (%vault-z-set! g 0.0)
        (%vault-vz-set! g 0.0)
        (%vault-time-set! g 0.0)
        (%detect-time-set! g 0.0)
        (%veil-time-set! g 0.0)
        (%murmur-time-set! g 0.0)
        (%beckon-time-set! g 0.0)
        (%feather-time-set! g 0.0)
        (%swift-time-set! g 0.0)
        (%buff-mags-set! g '())
        (%trap-status-set! g #f)
        (%trap-status-time-set! g 0.0)
        (%trap-scan-cd-set! g 0.0)
        (%step-acc-set! g 0.0)
        (%audio-cues-set! g '())
        (%custom-spells-set! g '())
        (%spell-index-set! g 0)
        (%mark-set! g #f)
        (let ((weapon (plain-weapon (best-weapon-skill (game-character g)))))
          (%inventory-set! g (make-starter-inventory weapon))
          (%weapon-set! g weapon)
          (%weapons-set! g (list weapon))
          (%arrow-choice-set! g #f)
          (fill-quiver! g))
        (%factions-set! g (make-faction-state))
        (%last-forward-set! g 0)
        (%last-strafe-set! g 0)
        (%graft-tab-set! g 'graft)
        (%graft-row-set! g 0)
        (%graft-base-index-set! g 0)
        (%graft-hilt-index-set! g 0)
        (%graft-edge-index-set! g 0)
        (%graft-catalyst-index-set! g 0)
        (%shop-index-set! g 0)
        (%armor-shop-index-set! g 0)
        (%sell-index-set! g 0)
        (%inv-tab-set! g 'armor)
        (%inv-index-set! g 0)
        (%alchemy-row-set! g 0)
        (%alchemy-idx-1-set! g 0)
        (%alchemy-idx-2-set! g 0)
        (%shield-time-set! g 0.0)
        (%shield-bonus-set! g 0)
        (%fortify-time-set! g 0.0)
        (%fortify-bonus-set! g 0)
        (%side-effect-time-set! g 0.0)
        (%active-side-effect-set! g #f)
        (%blessed-at-set! g #f)
        (%topics-set! g '())
        (%likings-set! g '())
        (%standings-set! g '())
        (hush! g)
        (%regen-acc-set! g 0.0)
        (%gathered-set! g '())
        (%reading-set! g #f)
        (%read-set! g '())
        (%routine-at-set! g #f)
        (%supplies-set! g '())
        (%chests-set! g '())
        (go-to! g '(cinderfell . 0))
        (%found-set! g (let ((spot (spot-here g))) (if spot (list (entity-id spot)) '()))) ; nobody needs telling
        (say! g "You arrive in Cinderfell as the ash falls.")
        (say! g "Press E to speak with folk, J for your journal, C for yourself.")
        (set-state! g 'explore)))

    (define (game-descend-crypt! g)
      (let ((next (cons (car (game-location g)) (+ (game-crypt-depth g) 1))))
        (and (in-dungeon? g)
             (location? next)
             (begin
               (go-to! g next)
               (say! g (string-append "You descend into " (game-crypt-tier-name g)
                                      " (Depth " (number->string (cdr next)) ")."))
               (emit-cue! g 'step-stone)
               #t))))

    (define (game-ascend-crypt! g)
      (let ((d (if (in-dungeon? g) (game-crypt-depth g) 0)))
        (cond
          ((= d 1)
           (let ((e (way-out g)))
             (go-to! g (entrance-location e) (entrance-x e) (entrance-y e) (entrance-angle e)))
           (say! g "You climb back out into the ashfall.")
           (emit-cue! g 'step-ash)
           #t)
          ((> d 1)
           (let* ((above (cons (car (game-location g)) (- d 1)))
                  (ds (level-down-spot (ensure-level! g above))))
             (if ds
                 (go-to! g above (+ (list-ref ds 2) 0.5) (+ (list-ref ds 3) 0.5)
                         (atan (list-ref ds 5) (list-ref ds 4)))
                 (go-to! g above))
             (say! g (string-append "You ascend to " (game-crypt-tier-name g)
                                    " (Depth " (number->string (cdr above)) ")."))
             (emit-cue! g 'step-stone)
             #t))
          (else #f))))

    ;; Input. Keys are symbols, or characters for digits.

    (define (game-key! g key)
      (settle-stolen! g)
      (when (memq key '(up down w s)) (%list-top-set! g #f)) ; lists follow the selection again
      (case (game-state g)
        ((title) (title-key! g key))
        ((chargen) (chargen-key! g key))
        ((custom-class) (custom-class-key! g key))
        ((explore) (explore-key! g key))
        ((dialogue) (dialogue-key! g key))
        ((quest-site) (quest-site-key! g key))
        ((graft) ((if (eq? (game-graft-tab g) 'repair) repair-key! graft-key!) g key))
        ((enchant) (enchant-key! g key))
        ((book) (when (memq key '(escape return space e i tab)) (set-state! g 'inventory)))
        ((spellmake) (spellmake-key! g key))
        ((inventory) (inventory-key! g key))
        ((journal sheet)
         (when (memq key '(escape return j c tab)) (set-state! g 'explore)))
        ((levelup) (levelup-key! g key))
        ((arrest) (arrest-key! g key))
        ((chest) (chest-key! g key))
        ((paused)
         (case key
           ((escape return) (set-state! g 'explore))
           ((o) (game-save! g))
           ((l) (unless (game-load! g) (say! g "No valid chronicle found to load.")))
           ((q) (set-state! g 'title))))
        ((dead)
         (when (memq key '(return escape)) (set-state! g 'title)))))

    (define (game-set-list-top! g top) (%list-top-set! g top))
    (define (game-set-transcript-top! g top) (%transcript-top-set! g top))

    ;; Mouse actions from (ashmoor menu): (key k), (tab name), (chargen column index),
    ;; (custom section [index]), which picks in the class creator, (field row field) in
    ;; spellmaking, (doll slot), (wear), or (take-off slot) in the inventory,
    ;; or (row index key ...), which selects a row and then presses the keys.
    (define (game-click! g action)
      (case (car action)
        ((key) (game-key! g (cadr action)))
        ((tab) (select-tab! g (cadr action)))
        ((chargen)
         (%chargen-column-set! g (cadr action))
         ((case (cadr action)
            ((0) %class-index-set!)
            ((1) %race-index-set!)
            (else %birthsign-index-set!))
          g (caddr action)))
        ((doll) (select-worn! g (cadr action)))
        ((wear) (wear-selected! g))
        ((take-off) (take-off! g (cadr action)))
        ((custom) (apply pick-custom! g (cdr action)))
        ((field)
         (select-row! g (cadr action))
         (%spellmake-field-set! g (list-ref action 2)))
        ((row)
         (select-row! g (cadr action))
         (for-each (lambda (key) (game-key! g key)) (cddr action)))))

    (define (title-key! g key)
      (let ((input (game-seed-input g)))
        (cond ((char? key) (%seed-input-set! g (string-append input (string key))))
              ((and (eq? key 'backspace) (> (string-length input) 0))
               (%seed-input-set! g (substring input 0 (- (string-length input) 1))))
              ((eq? key 'l)
               (game-load! g))
              ((eq? key 'tab) (%new-shifting-set! g (not (game-new-shifting? g))))
              ((memq key '(return space))
               (%seed-set! g (or (string->number input) (clock-seed)))
               (%seed-input-set! g "")
               (%chargen-column-set! g 0)
               (set-state! g 'chargen)))))

    (define (chargen-key! g key)
      (case key
        ((left a) (%chargen-column-set! g (cycle (game-chargen-column g) -1 3)))
        ((right d tab) (%chargen-column-set! g (cycle (game-chargen-column g) 1 3)))
        ((up w)
         (case (game-chargen-column g)
           ((0) (%class-index-set! g (cycle (game-class-index g) -1 (+ 1 (length classes)))))
           ((1) (%race-index-set! g (cycle (game-race-index g) -1 (length races))))
           (else (%birthsign-index-set! g (cycle (game-birthsign-index g) -1 (length birthsigns))))))
        ((down s)
         (case (game-chargen-column g)
           ((0) (%class-index-set! g (cycle (game-class-index g) 1 (+ 1 (length classes)))))
           ((1) (%race-index-set! g (cycle (game-race-index g) 1 (length races))))
           (else (%birthsign-index-set! g (cycle (game-birthsign-index g) 1 (length birthsigns))))))
        ((return space e)
         (if (= (game-class-index g) (length classes))
             (begin
               (%draft-section-set! (%class-draft g) 'name)
               (%draft-index-set! (%class-draft g) 0)
               (set-state! g 'custom-class))
             (start-chosen-run! g (list-ref classes (game-class-index g)))))
        ((escape) (set-state! g 'title))))

    (define (start-chosen-run! g class)
      (start-run! g (game-seed g) class
                  (list-ref races (game-race-index g))
                  (list-ref birthsigns (game-birthsign-index g))
                  (game-new-shifting? g)))

    ;; Custom class creator

    (define custom-sections '(name specialization favored majors minors))
    (define custom-name-max 20)
    (define custom-class-desc "A self-made calling, stitched together from stubborn habits.")

    (define (game-custom-name g) (draft-name (%class-draft g)))
    (define (game-custom-specialization g) (draft-specialization (%class-draft g)))
    (define (game-custom-favored g) (draft-favored (%class-draft g)))
    (define (game-custom-majors g) (draft-majors (%class-draft g)))
    (define (game-custom-minors g) (draft-minors (%class-draft g)))
    (define (game-custom-section g) (draft-section (%class-draft g)))
    (define (game-custom-index g) (draft-index (%class-draft g)))

    ;; True while typed characters belong to the class name.
    (define (game-custom-naming? g)
      (and (eq? (game-state g) 'custom-class) (eq? (game-custom-section g) 'name)))

    (define (game-custom-problem g)
      (custom-class-problem (game-custom-name g) (game-custom-specialization g)
                            (game-custom-favored g) (game-custom-majors g) (game-custom-minors g)))

    ;; Vitals never depend on skills, so stand-in skills let the preview appear
    ;; as soon as two attributes are favored; #f before that.
    (define (game-custom-preview g)
      (and (= (length (game-custom-favored g)) 2)
           (make-character (make-custom-class "Preview" "" '(blade) '(armor) (game-custom-favored g))
                           (list-ref races (game-race-index g))
                           (list-ref birthsigns (game-birthsign-index g)))))

    ;; Removes x, or appends it so picks keep the order they were made.
    (define (toggle xs x)
      (if (memq x xs)
          (filter (lambda (y) (not (eq? x y))) xs)
          (append xs (list x))))

    (define (type-custom-name! d ch)
      (%draft-name-set! d (type-name (draft-name d) ch custom-name-max)))

    ;; Opens a section and toggles its option there; a specialization is just chosen.
    (define (pick-custom! g section . index)
      (let ((d (%class-draft g)))
        (%draft-section-set! d section)
        (when (pair? index)
          (if (eq? section 'specialization)
              (%draft-specialization-set! d (list-ref specializations (car index)))
              (begin
                (%draft-index-set! d (car index))
                (custom-class-key! g 'space))))))

    (define (custom-class-key! g key)
      (let* ((d (%class-draft g))
             (section (draft-section d))
             (options (case section
                        ((favored) attributes)
                        ((majors minors) skills)
                        (else '(#f))))
             (move-section!
               (lambda (delta)
                 (%draft-section-set! d (step-in custom-sections section delta))
                 (when (eq? (draft-section d) 'favored)
                   (%draft-index-set! d (min (draft-index d) (- (length attributes) 1))))))
             (move-row!
               (lambda (delta)
                 (if (eq? section 'specialization)
                     (%draft-specialization-set!
                       d (step-in specializations (draft-specialization d) delta))
                     (%draft-index-set! d (cycle (draft-index d) delta (length options)))))))
        (case key
          ((escape) (set-state! g 'chargen))
          ((return)
           (unless (game-custom-problem g)
             (start-chosen-run! g (make-custom-class (draft-name d) custom-class-desc
                                                     (draft-majors d) (draft-minors d)
                                                     (draft-favored d) (draft-specialization d)))))
          ((left) (move-section! -1))
          ((right tab) (move-section! 1))
          (else
           (if (eq? section 'name)
               (cond ((char? key) (type-custom-name! d key))
                     ((eq? key 'space) (type-custom-name! d #\space))
                     ((and (eq? key 'backspace) (> (string-length (draft-name d)) 0))
                      (%draft-name-set!
                        d (substring (draft-name d) 0 (- (string-length (draft-name d)) 1)))))
               (case key
                 ((a) (move-section! -1))
                 ((d) (move-section! 1))
                 ((up w) (move-row! -1))
                 ((down s) (move-row! 1))
                 ((space e)
                  (let ((choice (list-ref options (modulo (draft-index d) (length options)))))
                    (case section
                      ((specialization) (move-row! 1))
                      ((favored) (%draft-favored-set! d (toggle (draft-favored d) choice)))
                      ((majors) (%draft-majors-set! d (toggle (draft-majors d) choice)))
                      ((minors) (%draft-minors-set! d (toggle (draft-minors d) choice))))))))))))

    (define (explore-key! g key)
      (cond
        ((and (char? key) (char>=? key #\1) (char<=? key #\9))
         (game-select-spell! g (- (char->integer key) (char->integer #\1))))
        ((and (char? key) (char=? key #\0))
         (game-select-spell! g 9))
        (else
         (case key
           ((space) (jump! g))
           ((b) (game-set-block! g (not (game-blocking? g))))
           ((x) (cycle-weapon! g))
           ((z) (%sneaking-set! g (not (game-sneaking? g))))
           ((t) (cycle-arrow! g))
           ((prev-spell) (%spell-index-set! g (cycle (game-spell-index g) -1 (length (game-spells g)))))
           ((next-spell) (%spell-index-set! g (cycle (game-spell-index g) 1 (length (game-spells g)))))
           ((f) (game-cast-spell! g (game-active-spell g)))
           ((h) (game-cast-spell! g (find-magic-spell "Mend Flesh")))
           ((e) (unless (game-down? g) (activate! g)))
           ((q) (quaff! g))
           ((r) (rest! g))
           ((m) (%show-map-set! g (not (game-show-map? g))))
           ((o) (game-save! g))
           ((l) (unless (game-load! g) (say! g "No valid chronicle found to load.")))
           ((i)
            (%inv-tab-set! g 'armor)
            (%inv-index-set! g 0)
            (%alchemy-row-set! g 0)
            (set-state! g 'inventory))
           ((j) (set-state! g 'journal))
           ((c) (set-state! g 'sheet))
           ((escape) (set-state! g 'paused))))))

    ;; Factions & dynamic dialogue

    (define (rival-name fid) (faction-short-name (find-faction (rival-of fid))))
    ;; Whether the next rank is the one that closes the doors of a sworn rival.
    (define (makes-enemies? fst fid)
      (and (sworn-rival fid) (= (+ 1 (faction-rank fst fid)) oath-rank)))

    (define (game-join-faction! g fid)
      (let ((fst (game-factions g))
            (f (find-faction fid)))
        (if (join-faction! fst fid)
            (let ((msg (string-append "You joined " (faction-name f)
                                      " as " (faction-rank-name fst fid) ".")))
              (say! g msg)
              (add-journal! g msg)
              #t)
            (begin
              (say! g (string-append "You are already a member of " (faction-name f) "."))
              #f))))

    (define (game-advance-rank! g fid)
      (let* ((fst (game-factions g))
             (c (game-character g))
             (f (find-faction fid))
             (enemies? (makes-enemies? fst fid))
             (next (advance-rank! fst c fid)))
        (if next
            (let ((msg (string-append "Promoted to " (faction-rank-name fst fid)
                                      " in " (faction-name f) "!")))
              (say! g msg)
              (add-journal! g msg)
              (when enemies?
                (let ((news (string-append "The " (rival-name fid) " will have nothing more to do with you.")))
                  (say! g news)
                  (add-journal! g news)))
              next)
            (begin
              (say! g (faction-topic-response fst c fid 'advancement))
              #f))))

    (define (game-accept-faction-quest! g qid)
      (let* ((fst (game-factions g))
             (q (find-faction-quest qid))
             (res (accept-faction-quest! fst qid)))
        (if res
            (begin
              (add-journal! g (quest-journal fst qid))
              (say! g (string-append "Quest accepted: " (faction-quest-title q) "."))
              res)
            #f)))

    (define (reward->organ reward)
      (case reward
        ((ember-gullet) 'gaping-maw)
        ((chime-tendon) 'hollow-bell)
        ((gilded-jaw-gland) 'serrated-mandible)
        ((lamprey-hilt-graft) 'coiled-tendril)
        ((moth-veil-membrane) 'whispering-tendril)
        ((choir-larynx-organ) 'vitreous-eye)
        ((shed-chitin-vial) 'pale-chitin)
        ((dream-lens) 'vitreous-eye)
        (else #f)))

    (define (reward->armor reward)
      (case reward
        ((blessed-tinderbox) 'ash-scale-helm)
        ((warden-censer) 'iron-plate-helm)
        ((ash-brand-charm) 'ash-scale-shield)
        ((cinder-ward-ring) 'iron-plate-greaves)
        ((pitch-lantern) 'ash-scale-greaves)
        ((cinder-sigil-mantle) 'iron-plate-cuirass)
        ((fen-charm) 'moor-hide-shield)
        ((hush-wax-seal) 'pale-chitin-helm)
        ((salt-survey-map) 'pale-chitin-greaves)
        ((abyssal-tuning-fork) 'pale-chitin-shield)
        (else #f)))

    (define (game-resolve-faction-quest! g qid choice)
      (let* ((fst (game-factions g))
             (q (find-faction-quest qid))
             (stge (quest-stage fst qid)))
        (cond
          ((or (= stge 0) (= stge 30)) #f)
          (else
           (when (= stge 10)
             (advance-faction-quest! fst qid))
           (let* ((out (advance-faction-quest! fst qid choice (game-character g)))
                  (reward (quest-outcome-reward out))
                  (org (reward->organ reward))
                  (arm-id (reward->armor reward))
                  (inv (game-inventory g)))
             (cond
               (org
                (game-add-organ! g org)
                (inv-add-item! inv (list (cons 'name (title-words reward)) (cons 'weight 0.5))))
               (arm-id
                (let ((a (find-armor arm-id)))
                  (inv-add-item! inv a)
                  (inv-add-item! inv (list (cons 'name (title-words reward)) (cons 'weight 0.5)))))
               (else
                (inv-add-item! inv (list (cons 'name (title-words reward)) (cons 'weight 0.5)))))
             (add-journal! g (quest-outcome-journal out))
             (say! g (string-append "Quest complete: " (faction-quest-title q)
                                    " (+" (number->string (quest-outcome-gold out)) " marks)."))
             out)))))

    (define (price-topics g base-topics)
      (define refused? (refuses-service? g (game-dialogue-npc g)))
      (map (lambda (entry)
             (cond ((and refused? (service? (car entry)))
                    (cons (car entry) (string-append (cdr entry) " [refused]")))
                   ((and (shops-shut? g) (service? (car entry)))
                    (cons (car entry) (string-append (cdr entry) " [closed]")))
                   ((eq? (car entry) 'buy-potion)
                    (cons 'buy-potion
                          (string-append "Buy Mending Potion ("
                                         (number->string (or (game-offer g) (game-potion-price g)))
                                         " marks)")))
                   ((eq? (car entry) 'buy-jar)
                    (cons 'buy-jar (string-append "Buy Soul Jar (" (number->string (game-jar-price g)) " marks)")))
                   (else entry)))
           base-topics))

    ;; Adds a reply to the transcript, under the topic asked if any, and learns the
    ;; topics it names.
    (define (hear! g asked text)
      (let ((lines (link-lines text transcript-width)))
        (%transcript-set! g (append (game-transcript g)
                                    (if asked (list '() (list (list 0 asked 'asked))) '())
                                    lines))
        (%transcript-top-set! g #f)
        (for-each (lambda (line) (for-each (lambda (run) (learn-topic! g (caddr run))) line)) lines)))

    (define (learn-topic! g topic)
      (when (and topic (not (memq topic (game-topics g))))
        (%topics-set! g (cons topic (game-topics g)))))

    ;; What the current person can be asked: services and quest actions always,
    ;; the rest once heard of. A faction tells its own members what it knows.
    ;; Then come what anyone can be asked, persuasion, and training.
    (define (game-current-dialogue-topics g)
      (let* ((npc (game-dialogue-npc g))
             (stage (game-quest-stage g))
             (topics (apply npc-topics npc stage (feelings g npc)))
             (last? (lambda (t)
                      (and (everyday-topic? npc (car t)) (not (own-topic? npc (car t) stage))))))
        (append (known-topics g npc (filter (lambda (t) (not (last? t))) topics))
                (filter last? topics)
                (social-topics g npc))))

    (define (known-topics g npc topics)
      (let* ((stage (game-quest-stage g))
             (base (price-topics g (filter (lambda (t)
                                             (or (memq (car t) (game-topics g))
                                                 (everyday-topic? npc (car t))
                                                 (npc-topic-action npc (car t) stage)))
                                           topics)))
             (fid (npc-faction npc)))
        (if (not fid)
            base
            (let* ((fst (game-factions g))
                   (rank (active-rank fst fid))
                   (f (find-faction fid))
                   (actions
                     (if (= rank 0)
                         (if (or (faction-member? fst fid) (shut-out? fst fid)) ; in name alone, until they make amends
                             '()
                             (list (cons (list 'faction-join fid)
                                     (string-append "[Join " (faction-name f) "]"
                                                    (if (guild-admits? g npc fid)
                                                        ""
                                                        (string-append " (needs Disp " (number->string (join-terms g fid)) ")"))))))
                         (append
                           (if (< rank 5)
                               (list (cons (list 'faction-advance fid)
                                           (if (makes-enemies? fst fid)
                                               (string-append "[Request Advancement] (shuts out the " (rival-name fid) ")")
                                               "[Request Advancement]")))
                               '())
                           (let loop ((qs (quests-for-faction fid)) (acc '()))
                             (if (null? qs)
                                 (reverse acc)
                                 (let* ((q (car qs))
                                        (qid (faction-quest-id q))
                                        (qst (quest-state fst qid)))
                                   (cond
                                     ((and (eq? qst 'unheard) (>= rank (faction-quest-min-rank q)))
                                      (loop (cdr qs)
                                            (cons (cons (list 'faction-accept-quest qid)
                                                        (string-append "[Quest] " (faction-quest-title q)))
                                                  acc)))
                                     ((quest-choice fst qid)
                                      (loop (cdr qs)
                                            (cons (cons (list 'faction-report-quest qid)
                                                        (string-append "[Report] " (faction-quest-title q)))
                                                  acc)))
                                     (else (loop (cdr qs) acc)))))))))
                   (lore
                     (let loop ((ts (faction-dialogue-topics fst fid)) (acc '()))
                       (if (null? ts)
                           (reverse acc)
                           (let ((tid (caar ts)) (title (cdar ts)))
                             (if (or (memq tid '(join advancement))
                                     (and (memq tid (list fid 'rumors))
                                          (not (memq tid (game-topics g)))))
                                 (loop (cdr ts) acc)
                                 (loop (cdr ts)
                                       (cons (cons (list 'faction-topic fid tid) title) acc))))))))
              (append base (guild-topics g npc) actions lore)))))

    ;; The disposition a guild asks before it swears in the player.
    (define (join-terms g fid) (guild-asks fid (race-id (character-race (game-character g)))))

    ;; Keeps the topic just asked selected as the list grows around it.
    (define (select-topic! g id)
      (let ((ts (game-current-dialogue-topics g)))
        (let loop ((rest ts) (i 0))
          (cond ((null? rest)
                 (%dialogue-index-set! g (clamp (game-dialogue-index g) 0 (max 0 (- (length ts) 1)))))
                ((equal? (caar rest) id) (%dialogue-index-set! g i))
                (else (loop (cdr rest) (+ i 1)))))))

    ;; Living people of a guild, in the table's order.
    (define (guild-survivors g fid)
      (filter (lambda (p) (and (person-alive? p) (eq? (person-guild (person-id p)) fid)))
              (game-everyone g)))

    ;; Whether an unfinished quest is stuck without this person.
    (define (quests-need? g id)
      (let ((fst (game-factions g)) (fid (person-guild id)))
        (or (and (eq? id quest-giver) (< (game-quest-stage g) 30))
            (and fid
                 (null? (filter (lambda (p) (not (eq? (person-id p) id))) (guild-survivors g fid)))
                 (pair? (unfinished-quests fst fid))))))

    ;; Where an active quest leads next, for the journal; "" otherwise.
    (define (game-quest-objective g qid)
      (let ((fst (game-factions g)) (q (find-faction-quest qid)))
        (cond ((eq? (quest-state fst qid) 'closed) "Closed, for you are sworn to their enemies")
              ((not (eq? (quest-state fst qid) 'active)) "")
              ((quest-choice fst qid)
               (let ((members (guild-survivors g (faction-quest-faction q))))
                 (if (pair? members)
                     (string-append "Report to " (person-name (person-id (car members))))
                     "No one is left to report to")))
              (else
               (string-append "Seek: " (level-name (faction-quest-location q))
                              " (Depth " (number->string (faction-quest-depth q)) ")")))))

    ;; E opened this prompt and choices are final, so only ENTER or SPACE confirms.
    (define (quest-site-key! g key)
      (let ((n (length game-site-choices)))
        (case key
          ((up w) (select-row! g (cycle (game-site-index g) -1 n)))
          ((down s) (select-row! g (cycle (game-site-index g) 1 n)))
          ((return space)
           (let ((qid (game-site-quest g))
                 (choice (list-ref game-site-choices (game-site-index g))))
             (choose-faction-quest! (game-factions g) qid choice)
             (add-journal! g (quest-journal (game-factions g) qid))
             (say! g (string-append (game-quest-objective g qid) "."))
             (emit-cue! g (if (eq? choice 'harvest) 'harvest 'cast))
             (set-state! g 'explore)))
          ((escape tab) (set-state! g 'explore)))))

    (define (buy-potion! g price)
      (let ((c (game-character g)))
        (if (>= (character-gold c) price)
            (begin
              (character-gold-set! c (- (character-gold c) price))
              (%potions-set! g (+ (game-potions g) 1))
              (exercise-and-tell! g 'mercantile 8)
              (say! g (string-append "Bought a potion of mending for "
                                     (number->string price) " marks."))
              #t)
            (begin
              (say! g (string-append "You need " (number->string price)
                                     " marks for a potion of mending."))
              #f))))

    ;; What finishing the main quest does for the player's standing with the species of who set it.
    (define main-quest-deed 15)

    (define (dialogue-key! g key)
      (let* ((npc (game-dialogue-npc g))
             (stage (game-quest-stage g))
             (ts (game-current-dialogue-topics g))
             (n (length ts)))
        (case key
          ((up w) (%dialogue-index-set! g (cycle (game-dialogue-index g) -1 n)))
          ((down s) (%dialogue-index-set! g (cycle (game-dialogue-index g) 1 n)))
          ((left a) (haggle! g -1))
          ((right d) (haggle! g 1))
          ((return space e)
           (let* ((idx (modulo (game-dialogue-index g) n))
                  (id (car (list-ref ts idx))))
             (cond
               ((and (or (service? id) (and (pair? id) (memq (car id) '(train travel)))) (refuses-service? g npc))
                (%dialogue-text-set! g (shared-line npc 'refusal (feelings g npc))))
               ((and (or (service? id) (and (pair? id) (memq (car id) '(train travel)))) (shops-shut? g))
                (%dialogue-text-set! g "At this hour? I open at six in the morning, and I shut at eight in the evening. Come back then."))
               ((pair? id)
                 (case (car id)
                   ((persuade) (%dialogue-text-set! g (persuade! g npc (cadr id))))
                   ((duty-take duty-report duty-deliver stock amends clear-bounty) (%dialogue-text-set! g (guild-reply! g npc id)))
                   ((train) (%dialogue-text-set! g (train! g npc (cadr id))))
                   ((travel) (%dialogue-text-set! g (travel! g npc (cadr id))))
                   ((faction-join)
                    (let* ((fid (cadr id))
                           (fst (game-factions g)))
                      (%dialogue-text-set! g
                        (cond ((not (guild-admits? g npc fid))
                               (string-append "Not yet. " (faction-name (find-faction fid)) " would ask why I let in a "
                                              (race-name (character-race (game-character g)))
                                              ", and I have no answer. Earn my trust first. (Disposition "
                                              (number->string (join-terms g fid)) ")"))
                              ((game-join-faction! g fid)
                               (string-append "You swear the mark of "
                                              (faction-name (find-faction fid))
                                              " and stand as "
                                              (faction-rank-name fst fid) "." (rivalry-note fst fid)))
                              (else "You already walk in our ranks.")))))
                   ((faction-advance)
                    (let* ((fid (cadr id))
                           (fst (game-factions g))
                           (c (game-character g))
                           (res (game-advance-rank! g fid)))
                      (%dialogue-text-set! g
                        (if res
                            (string-append "Well earned. You rise to "
                                           (faction-rank-name fst fid) ".")
                            (faction-topic-response fst c fid 'advancement)))))
                   ((faction-accept-quest)
                    (let ((qid (cadr id)))
                      (if (game-accept-faction-quest! g qid)
                          (%dialogue-text-set! g (string-append (faction-quest-desc (find-faction-quest qid)) " "
                                                                (faction-quest-directions qid)))
                          (%dialogue-text-set! g "That task is not available to you."))))
                   ((faction-report-quest)
                    (let* ((qid (cadr id))
                           (choice (quest-choice (game-factions g) qid))
                           (out (game-resolve-faction-quest! g qid choice)))
                      (when out (change-standing! g (person-species npc) guild-quest-deed))
                      (%dialogue-text-set! g
                        (if out
                            (quest-outcome-journal out)
                            "That quest cannot be resolved right now."))))
                   ((faction-topic)
                    (let* ((fid (cadr id))
                           (tid (list-ref id 2))
                           (fst (game-factions g)))
                      (%dialogue-text-set! g
                        (faction-topic-response fst (game-character g) fid tid (game-favor g npc)))))))
               (else
                 (let ((action (npc-topic-action npc id stage)))
                   (%dialogue-text-set! g (apply npc-topic-response npc id stage (feelings g npc)))
                   (cond
                     ((integer? action)
                      (set-stage! g action)
                      (when (= action 30)
                        (%reliquary-set! g #f)
                        (let ((c (game-character g)))
                          (character-gold-set! c (+ (character-gold c) quest-reward)))
                        (change-standing! g (person-species npc) main-quest-deed)
                        (say! g "Quest complete: The Ember Reliquary.")))
                     ((eq? action 'open-graft)
                      (%graft-tab-set! g 'graft)
                      (%graft-row-set! g 0)
                      (%graft-base-index-set! g 0)
                      (%graft-hilt-index-set! g 0)
                      (%graft-edge-index-set! g 0)
                      (%graft-catalyst-index-set! g 0)
                      (%shop-index-set! g 0)
                      (set-state! g 'graft))
                     ((eq? action 'open-spellmake) (open-spellmake! g))
                     ((eq? action 'open-fence)
                      (cond ((= (active-rank (game-factions g) (person-guild npc)) 0)
                             (%dialogue-text-set! g "I would not know anything about that. Members might. I would not know any of those either."))
                            (else (set-state! g 'graft) (select-tab! g 'sell))))
                     ((eq? action 'open-enchant) (open-enchant! g))
                     ((eq? action 'buy-jar)
                      (unless (game-buy-jar! g) (%dialogue-text-set! g (caar (game-messages g)))))
                     ((eq? action 'guild-stores) (%dialogue-text-set! g (stores-reply g npc)))
                     ((eq? action 'open-alchemy)
                      (%inv-tab-set! g 'alchemy)
                      (%inv-index-set! g 0)
                      (%alchemy-row-set! g 0)
                      (set-state! g 'inventory))
                     ((eq? action 'buy-potion)
                      (unless (close-deal! g (lambda (offer) (buy-potion! g offer)))
                        (%dialogue-text-set! g (caar (game-messages g)))))))))
             (learn-topic! g (topic-key id))
             (hear! g (cdr (list-ref ts idx)) (game-dialogue-text g))
             (select-topic! g id)))
          ((escape tab) (set-state! g 'explore)))))

    (define (levelup-key! g key)
      (let ((n (length attributes)) (attr (list-ref attributes (game-levelup-index g))))
        (case key
          ((up w) (%levelup-index-set! g (cycle (game-levelup-index g) -1 n)))
          ((down s) (%levelup-index-set! g (cycle (game-levelup-index g) 1 n)))
          ((return space e)
           (let ((chosen (game-levelup-chosen g)))
             (cond ((memq attr chosen)
                    (%levelup-chosen-set! g (remove-eq attr chosen)))
                   ((< (length chosen) 2)
                    (%levelup-chosen-set! g (cons attr chosen)))
                   (else
                    (level-up! (game-character g) (cons attr chosen))
                    (say! g (string-append "You have reached level "
                                           (number->string (character-level (game-character g))) "."))
                    (set-state! g 'explore))))))))

    ;; Actions

    (define (facing-delta g x y)
      (let ((a (- (atan (- y (game-py g)) (- x (game-px g))) (game-angle g))))
        (abs (- a (* 2 pi (floor (/ (+ a pi) (* 2 pi))))))))

    (define (distance g x y)
      (let ((dx (- x (game-px g))) (dy (- y (game-py g))))
        (sqrt (+ (* dx dx) (* dy dy)))))

    ;; Whether nothing stands between the player's eyes and something at (x, y), z tiles up.
    (define (in-sight? g x y z)
      (line-of-sight? (game-world g) (game-px g) (game-py g) x y
                      (+ eye-height (game-vault-z g)) (+ eye-height z)))

    ;; Whether something at (x, y), on the ground or as high up as given, is within range
    ;; and cone of where the player faces, and in sight.
    (define (in-front? g x y range cone . up)
      (let ((z (if (pair? up) (car up) 0)))
        (and (<= (+ (square (distance g x y)) (square (- z (game-vault-z g)))) (square range))
             (<= (facing-delta g x y) cone)
             (in-sight? g x y z))))

    (define (nearest xs dist)
      (let loop ((xs xs) (best #f) (best-d 1e30))
        (cond ((null? xs) best)
              ((< (dist (car xs)) best-d) (loop (cdr xs) (car xs) (dist (car xs))))
              (else (loop (cdr xs) best best-d)))))

    ;; What can be struck within radius of (x, y), with some a little beyond: creatures,
    ;; and the bodies of people.
    (define (combatants-near g x y radius)
      (append (creatures-near g x y radius) (map person-body (people-near g x y radius))))

    ;; "the Gulp-Hound", or a person's bare name; "The" to begin a sentence.
    (define (the-name g cr . article)
      (if (body-owner g cr)
          (creature-name cr)
          (string-append (if (pair? article) (car article) "the") " " (creature-name cr))))

    ;; Someone attacked while calm thinks less of the player, and fights or runs.
    ;; Deeds also change the player's standing with the person's whole species.
    (define attack-offense 30)
    (define attack-deed -5)
    (define kill-deed -15)
    (define (provoke! g cr)
      (let ((p (body-owner g cr)))
        (when (and p (person-alive? p) (not (person-hostile? p)))
          (change-liking! g (person-id p) (- attack-offense))
          (change-standing! g (person-species (person-id p)) attack-deed)
          (calm-again! g p)
          (creature-wake! cr)
          (say! g (string-append (creature-name cr)
                                 (if (person-coward? p) " cries out and runs!" " turns on you!"))))))

    ;; Call once a blow of the player's has landed on someone, or missed them.
    (define (blame! g cr)
      (let ((p (body-owner g cr))) (when p (commit-violence! g p))))

    ;; Marks the death of whatever the player just killed.
    (define (count-kill! g cr)
      (let ((p (body-owner g cr)))
        (%kills-set! g (+ (game-kills g) 1))
        (if p
            (begin
              (change-standing! g (person-species (person-id p)) kill-deed)
              (note-deed! g 'kill (person-id p)))
            (note-deed! g 'slay (creature-kind cr)))
        (say! g (string-append (the-name g cr "The") " falls."))
        (unless p (catch-soul! g cr))
        (when (and p (quests-need? g (person-id p)))
          (say! g (string-append "With " (creature-name cr)
                                 " dies a thread of your story. A quest can no longer be finished.")))))

    ;; The nearest living creature or person under the crosshair, within seven tiles and in
    ;; sight, or #f. The aim allowance is about the width an arrow strikes. Looking up
    ;; or down does not matter, since far targets call for aiming high.
    (define (game-target g)
      (let ((gap (lambda (cr) (distance g (creature-x cr) (creature-y cr)))))
        (nearest (filter (lambda (cr)
                           (and (creature-alive? cr)
                                (in-front? g (creature-x cr) (creature-y cr)
                                           7.0 (atan 0.45 (gap cr)))))
                         (combatants-near g (game-px g) (game-py g) 7.0))
                 gap)))

    ;; Living weapon frames for weapon-sprite-rows at the given clock time, as
    ;; (hilt . catalyst). Jaws shut on a swing and while drinking life; an eye
    ;; darts about until it has a target; glands and bells pulse.
    (define (game-weapon-frames g seconds)
      (let ((phase (- seconds (* 2 (floor (/ seconds 2))))))
        (cons (if (or (> (game-swing-time g) 0.0)
                      (memq 'leech (map callout-kind (game-callouts g))))
                  1 0)
              (case (weapon-catalyst-part (game-weapon g))
                ((vitreous-eye) (if (and (< phase 0.6) (not (game-target g))) 1 0))
                ((ichor-sac hollow-bell) (if (or (< phase 0.5) (<= 1.0 phase 1.5)) 1 0))
                (else 0)))))

    ;; Combat: directional attacks, hold-to-charge, bows, blocking, living weapon traits.

    ;; A swing connects halfway through its animation, then recovers until the
    ;; cooldown ends. Seconds are for a weapon of speed 1.
    (define swing-seconds 0.3)
    (define attack-seconds 0.7)

    ;; 0 at release, 1/2 when the blow connects, and 1 when no swing is under way.
    (define (game-swing-progress g)
      (if (> (game-swing-time g) 0.0)
          (- 1.0 (/ (game-swing-time g) (%swing-length g)))
          1.0))

    ;; Starts charging, or while recovering or knocked down remembers the press.
    (define (game-begin-charge! g)
      (when (and (eq? (game-state g) 'explore) (not (game-charging? g)))
        (cond ((or (> (%cooldown g) 0.0) (game-down? g)) (%queued-attack-set! g 'held))
              ((can-attack? g)
               (%charging-set! g #t)
               (%charge-set! g 0.0)
               (%strike-kind-set! g (weapon-strike-kind g))))))

    ;; #f, having said so, for a bow with no arrows.
    (define (can-attack? g)
      (or (not (weapon-bow? (game-weapon g)))
          (and (game-arrow g) #t)
          (begin (say! g "You have no arrows left.") #f)))

    (define (game-release-charge! g)
      (cond ((game-charging? g)
             (let ((ch (game-charge g)))
               (%charging-set! g #f)
               (%charge-set! g 0.0)
               (game-swing! g ch)))
            ;; A bow let go before it is drawn looses nothing.
            ((eq? (%queued-attack g) 'held)
             (%queued-attack-set! g (if (weapon-bow? (game-weapon g)) #f 'tapped)))))

    (define (drawing-bow? g)
      (and (game-charging? g) (weapon-bow? (game-weapon g))))

    (define hold-fatigue 8) ; per second at full draw
    (define draw-pace 0.5)  ; of walking speed, while drawing

    ;; Share of a full charge gained per second.
    (define (charge-rate g)
      (let ((c (game-character g)) (w (game-weapon g)))
        (if (weapon-bow? w)
            (/ (draw-rate c w) (attack-pace c))
            1.25)))

    (define (attack-pace c)
      (if (character-has-trait? c 'fast-attacks) 0.85 1.0))

    ;; Lands a swing that has reached its contact time, and starts the attack
    ;; remembered from recovery. live is the part of dt that no hit pause froze;
    ;; the cooldown runs on, so pauses do not slow the attack rate.
    (define (update-swing! g dt live)
      (%swing-set! g (max 0.0 (- (game-swing-time g) live)))
      (when (and (%strike g) (>= (game-swing-progress g) 0.5))
        (let ((strike (%strike g)))
          (%strike-set! g #f)
          (connect-swing! g (car strike) (cadr strike) (cddr strike))))
      (%cooldown-set! g (max 0.0 (- (%cooldown g) dt)))
      (when (and (<= (%cooldown g) 0.0) (not (game-down? g)))
        (let ((queued (%queued-attack g)))
          (%queued-attack-set! g #f)
          (case queued
            ((held) (game-begin-charge! g))
            ((tapped) (game-swing! g 0.0))))))

    ;; Raising the guard lowers a drawn bow without loosing its arrow.
    (define (game-set-block! g flag)
      (when (and flag (weapon-bow? (game-weapon g)))
        (%charging-set! g #f)
        (%charge-set! g 0.0)
        (%queued-attack-set! g #f))
      (%blocking-set! g (and (eq? (game-state g) 'explore) (not (game-down? g)) flag #t)))

    ;; Holding Shift asks for a sprint. One that runs out of fatigue does not start
    ;; again until Shift is let go.
    (define (game-set-sprint! g flag)
      (cond ((not (and flag (eq? (game-state g) 'explore))) (%sprint-set! g #f))
            ((not (%sprint g)) (%sprint-set! g 'held))))

    ;; Whether the player is sprinting: forward, unhindered, and not out of breath.
    (define (game-sprinting? g)
      (and (eq? (%sprint g) 'held)
           (not (game-sneaking? g))
           (> (%last-forward g) 0)
           (not (game-down? g))
           (not (game-blocking? g))
           (not (game-charging? g))
           (not (overloaded? g))))

    (define (add-dot! g cr ticks interval damage label)
      (%dots-set! g (cons (vector cr ticks interval interval damage label) (%dots g))))

    ;; Bows always thrust; movement picks the strike for everything else.
    (define (weapon-strike-kind g)
      (if (weapon-bow? (game-weapon g))
          'thrust
          (strike-kind (%last-forward g) (%last-strafe g))))

    (define (game-swing! g charge)
      (when (and (eq? (game-state g) 'explore) (<= (%cooldown g) 0.0) (not (game-down? g)) (can-attack? g))
        (let* ((c (game-character g))
               (w (game-weapon g))
               (ch (clamp charge 0.0 1.0))
               (kind (weapon-strike-kind g))
               (pace (/ (attack-pace c) (weapon-speed w))))
          (%strike-kind-set! g kind)
          (%cooldown-set! g (* attack-seconds pace))
          (%swing-length-set! g (* swing-seconds pace))
          (%swing-set! g (%swing-length g))
          (emit-cue! g kind)
          (if (weapon-bow? w)
              (let ((arrow (car (game-arrow g))))
                (inv-remove-item! (game-inventory g) arrow)
                (launch! g 'arrow (+ 6.0 (* 12.0 ch)) (cons w arrow) ch (%pitch g)))
              (%strike-set! g (cons w (cons kind ch))))
          (spend-fatigue! c (charge-fatigue w ch)))))

    ;; Strikes the nearest creature now within the swing, if any.
    (define (connect-swing! g w kind ch)
      (let* ((cone (case kind ((slash) 0.6) ((thrust) 0.45) (else 0.5)))
             (arm (arm-reach g (game-character g)))
             (gap (lambda (cr) (distance g (creature-x cr) (creature-y cr))))
             (target (nearest (filter (lambda (cr)
                                        (and (creature-alive? cr)
                                             (in-front? g (creature-x cr) (creature-y cr)
                                                        (+ (weapon-reach w) arm) cone)))
                                      (combatants-near g (game-px g) (game-py g) (+ (weapon-reach w) arm)))
                              gap)))
        (when target (resolve-weapon-strike! g w target kind ch #f #f))))

    (define hit-pause-seconds 0.06)
    (define knock-tiles 0.02) ; per point of force
    (define max-knock 0.9)

    ;; How hard a landed blow shoves and tires: damage, more so from a heavy weapon.
    (define (blow-force w damage)
      (* damage (+ 0.5 (/ (weapon-weight w) 10))))

    (define (shove-creature! g cr force)
      (let ((d (distance g (creature-x cr) (creature-y cr)))
            (push (* (blow-mult g cr) (min max-knock (* knock-tiles force)))))
        (when (and (> d 0.001) (not (trait? g cr 'rooted)))
          (creature-knock! cr (* push (/ (- (creature-x cr) (game-px g)) d))
                           (* push (/ (- (creature-y cr) (game-py g)) d))))))

    ;; Resolves a blade or arrow that has reached its target. Blades still roll to
    ;; hit; an arrow that touches its target has hit. arrow is #f for a blade.
    ;; unseen? doubles the damage. #t if it did harm.
    (define (resolve-weapon-strike! g w target kind ch arrow unseen?)
      (let ((c (game-character g)))
        (if (or arrow
                (roll! (%rng g) (weapon-hit-chance c w (+ (creature-defense target) (dazzle g c)))))
            (let* ((base-damage (if arrow
                                    (bow-damage c w ch (%rng g) (arrow-damage arrow))
                                    (weapon-damage c w kind ch (%rng g))))
                   (raw (+ base-damage
                           (if (> (game-fortify-time g) 0.0)
                               (max 1 (quotient (game-fortify-bonus g) 4))
                               0)))
                   (damage (ward-damage! g target (if unseen? (* 2 raw) raw) '(blow))))
              (if (> damage 0)
                  (begin
                    (when unseen? (callout! g 'unseen "UNSEEN"))
                    (land-blow! g w target ch damage arrow))
                  (begin (emit-cue! g 'dodge) (blame! g target)))
              (> damage 0))
            (begin
              (provoke! g target)
              (blame! g target)
              (creature-dodge! target)
              (emit-cue! g 'dodge)
              (callout! g 'dodge "DODGE")
              (say! g (string-append (the-name g target "The") " dodges your blow."))
              #f))))

    ;; What a blade or arrow that bites does besides its damage.
    (define (land-blow! g w target ch damage arrow)
      (let ((c (game-character g)))
        (strike! g target (+ damage (if arrow 0 (scald g c target))))
        (unless arrow (prick! g target c))
        (%hit-pause-set! g hit-pause-seconds)
        (shove-creature! g target (blow-force w damage))
        ;; A full charge lands the top of the weapon's range.
        (when (>= ch 1.0) (callout! g 'crit "CRIT"))
        (emit-cue! g 'hit)
        (when (or (eq? (weapon-hilt-part w) 'gaping-maw)
                  (weapon-has-trait? w 'leech))
          (emit-cue! g 'maw-chomp))
        (exercise-and-tell! g (weapon-skill w) 6)
        (cond
          ((not (creature-alive? target)))
          ((and (not (trait? g target 'rooted))
                (creature-tire! target (* (blow-mult g target)
                                          (effective-tier-damage g (blow-force w damage)))))
           (callout! g 'knockdown "DOWN!")
           (emit-cue! g 'knockdown)
           (say! g (string-append (the-name g target "The") " is knocked off its feet!")))
          ((stagger-hit? damage (game-creature-effective-max-hp g target))
           (creature-stagger! target 1.0)
           (callout! g 'stagger "STAGGER!")
           (emit-cue! g 'stagger)
           (say! g (string-append (the-name g target "The") " staggers!"))))
        (apply-weapon-traits! g (strike-traits w arrow) target damage)
        (strike-enchantment! g (use-weapon! g w)
                             (lambda (n)
                               (when (creature-alive? target)
                                 (strike-extra! g target (resist-damage (traits-of g target) n '(magic fire)) "burns")))
                             (lambda (n)
                               (when (creature-alive? target)
                                 (add-dot! g target 4 1.0 (resist-damage (traits-of g target) n '(magic poison)) "rots"))))))

    ;; Sends a projectile from the player's eye along their facing, pitch radians
    ;; above level.
    (define (launch! g kind speed cargo charge pitch)
      (%projectiles-set! g (cons (vector (game-px g) (game-py g)
                                         (cos (game-angle g)) (sin (game-angle g))
                                         kind (* speed (cos pitch)) cargo charge
                                         (+ eye-height (game-vault-z g))
                                         (* speed (sin pitch))
                                         (and (game-sneaking? g) (not (game-seen? g))))
                                 (game-projectiles g))))

    ;; A trait shared by bow and arrow works once.
    (define (strike-traits w arrow)
      (append (weapon-traits w)
              (if arrow
                  (filter (lambda (t) (not (weapon-has-trait? w t))) (arrow-traits arrow))
                  '())))

    (define (apply-weapon-traits! g traits target damage)
      (let ((c (game-character g)))
        (for-each
          (lambda (trait)
            (case trait
              ((leech)
               (let ((amt (max 1 (quotient damage 3))))
                 (heal! c amt)
                 (callout! g 'leech (string-append "+" (number->string amt) " LEECH"))
                 (say! g (string-append "Your weapon drinks " (number->string amt) " life."))))
              ((siphon)
               (let ((amt (max 2 (quotient damage 2))))
                 (character-magicka-set! c (min (max-magicka c) (+ (character-magicka c) amt)))
                 (say! g (string-append "Your weapon siphons " (number->string amt) " magicka."))))
              ((bleed)
               (when (creature-alive? target)
                 (add-dot! g target 3 1.0 2 "bleeds")
                 (say! g (string-append (the-name g target "The") " bleeds."))))
              ((caustic)
               (when (creature-alive? target)
                 (let ((acid (resist-damage (traits-of g target) (max 2 (quotient damage 3)) '(poison))))
                   (strike-extra! g target acid "acid burns")
                   (when (creature-alive? target)
                     (add-dot! g target 2 1.0 (resist-damage (traits-of g target) 2 '(poison)) "sizzles with acid")))))
              ((whisper)
               (when (creature-alive? target)
                 ;; A heavy blow has already called out its own stagger.
                 (unless (creature-staggered? target)
                   (callout! g 'stagger "STAGGER!"))
                 (creature-stagger! target 1.2)
                 (say! g (string-append "Whispers unhinge " (the-name g target) "."))))
              (else #f)))
          traits)))

    (define (effective-tier-damage g damage)
      (let ((s (game-tier-hp-scale g)))
        (if (> s 1.0)
            (max 1 (exact (round (/ damage s))))
            damage)))

    (define (strike! g cr damage)
      (let ((eff (effective-tier-damage g damage)))
        (provoke! g cr)
        (creature-hurt! cr eff)
        (callout-damage! g damage)
        (if (creature-alive? cr)
            (say! g (string-append "You hit " (the-name g cr) " for " (number->string damage) "."))
            (count-kill! g cr))
        (blame! g cr)))

    ;; Harm that the player causes by other means, or, with a last argument of #f, only looks on at.
    (define (strike-extra! g cr damage label . guilty)
      (let ((eff (effective-tier-damage g damage)))
        (provoke! g cr)
        (creature-hurt! cr eff)
        (if (creature-alive? cr)
            (say! g (string-append (the-name g cr "The") " " label " for " (number->string damage) "."))
            (count-kill! g cr))
        (unless (equal? guilty '(#f)) (blame! g cr))))

    ;; Whimsical spells

    (define (resolve-spell g ref)
      (cond ((spell-record? ref) ref)
            ((string? ref) (or (find-known-spell g ref) (error "unknown spell" ref)))
            (else (error "invalid spell" ref))))

    (define (without-buff-mag g timer)
      (filter (lambda (e) (not (eq? (car e) timer))) (%buff-mags g)))

    ;; Overlapping casts keep the longer time and the greater magnitude.
    (define (start-buff! g timer set-timer! mag dur)
      (let ((mag (if (> (timer g) 0.0) (max mag (buff-mag g timer)) mag)))
        (%buff-mags-set! g (cons (cons timer mag) (without-buff-mag g timer)))
        (set-timer! g (max (timer g) (inexact dur)))))

    (define (expire-buff-mags! g)
      (%buff-mags-set! g (filter (lambda (e) (> ((car e) g) 0.0)) (%buff-mags g))))

    ;; How far, in tiles, Detect Horrors senses beasts.
    (define (game-detect-range g) (buff-mag g game-detect-time))

    (define (beckon-reach-mult g)
      (if (> (game-beckon-time g) 0.0) (+ 1.0 (/ (buff-mag g game-beckon-time) 8.0)) 1.0))

    (define touch-reach 2.0)
    (define target-reach 7.0)

    ;; The creature a touch or target effect lands on, or #f.
    (define (spell-victim g range)
      (define (nearest-living near?)
        (nearest (filter (lambda (cr) (and (creature-alive? cr) (near? cr)))
                         (combatants-near g (game-px g) (game-py g) target-reach))
                 (lambda (cr) (distance g (creature-x cr) (creature-y cr)))))
      (case range
        ((touch)
         (nearest-living
           (lambda (cr) (in-front? g (creature-x cr) (creature-y cr) touch-reach 0.75))))
        ((target)
         (or (nearest-living
               (lambda (cr) (in-front? g (creature-x cr) (creature-y cr) target-reach 0.55)))
             (nearest-living
               (lambda (cr)
                 (in-front? g (creature-x cr) (creature-y cr) 4.5 pi)))))
        (else #f)))

    ;; Fire and poison deal their magnitude at once, then again each further second.
    (define (damage-with-effect! g cr eff)
      (when (creature-alive? cr)
        (let* ((fire? (eq? (spell-effect-id eff) 'fire-damage))
               (base (spell-effect-magnitude eff))
               (mag (ward-damage! g cr
                                  (if (and fire? (character-has-trait? (game-character g) 'fire-power))
                                      (exact (round (* base 5/4)))
                                      base)
                                  (if fire? '(magic fire) '(magic poison))))
               (dur (spell-effect-duration eff)))
          (cond ((= mag 0) (blame! g cr))
                (fire? (strike! g cr mag))
                (else
                 (callout-damage! g mag)
                 (strike-extra! g cr mag "is splashed by bile")))
          (when (and (> mag 0) (creature-alive? cr) (> dur 1))
            (add-dot! g cr (- dur 1) 1.0 mag (if fire? "burns" "sizzles with bile"))))))

    ;; who is the player's character or a creature.
    (define (mend! g who amount)
      (if (character? who)
          (heal! who amount)
          (creature-heal! who (effective-tier-damage g (healing (traits-of g who) amount)))))

    (define (bolt-effect? eff)
      (and (memq (spell-effect-id eff) '(fire-damage poison-damage))
           (eq? (spell-effect-range eff) 'target)))

    ;; One projectile carries every fire and poison effect cast at target range.
    (define (launch-bolt! g effects)
      (let ((kind (if (eq? (spell-effect-id (car effects)) 'fire-damage) 'dart 'bile)))
        (launch! g kind spell-projectile-speed effects 0.0 0.0)
        (when (eq? kind 'bile)
          (say! g "You lob a wobbling sac of gulp-bile!"))))

    ;; Effects of one spell sound together, so each cue is queued once.
    (define (cast-cue! g cue)
      (unless (memq cue (%audio-cues g)) (emit-cue! g cue)))

    ;; Recall needs a Mark, either standing or made earlier in the same spell.
    (define (lacks-mark? g effects)
      (let loop ((es effects))
        (cond ((or (game-mark g) (null? es)) #f)
              ((eq? (spell-effect-id (car es)) 'mark) #f)
              ((eq? (spell-effect-id (car es)) 'recall) #t)
              (else (loop (cdr es))))))
    ;; An equipped staff takes 15% off the magicka cost, and the cheaper spell is
    ;; easier to cast.
    (define (game-spell-cost g spell)
      (let ((cost (magic-spell-cost spell)))
        (if (weapon-staff? (game-weapon g))
            (max 1 (quotient (* cost 85) 100))
            cost)))

    (define (game-cast-chance g spell)
      (magic-cast-chance (game-character g) spell (game-spell-cost g spell)))

    (define (game-cast-spell! g spell-ref)
      (let* ((c (game-character g))
             (spell (resolve-spell g spell-ref))
             (effects (magic-spell-effects spell)))
        (cond
          ((not (eq? (game-state g) 'explore)) #f)
          ((or (> (%cooldown g) 0.0) (game-down? g)) #f)
          ((lacks-mark? g effects)
           (say! g "You have no Mark to Recall to.")
           #f)
          ((< (character-magicka c) (game-spell-cost g spell))
           (say! g "You do not have enough magicka.")
           #f)
          (else
           (%cooldown-set! g 0.7)
           (character-magicka-set! c (- (character-magicka c) (game-spell-cost g spell)))
           (spend-fatigue! c cast-fatigue)
           (if (not (roll! (%rng g) (game-cast-chance g spell)))
               (begin
                 (emit-cue! g 'fizzle)
                 (say! g "Your spell fizzles.")
                 #f)
               (let ((bolt (filter bolt-effect? effects))
                     ;; Practice is shared out, so padding a spell teaches nothing extra.
                     (train! (lambda (skill amount)
                               (exercise-and-tell! g skill
                                                   (max 1 (quotient amount (length effects)))))))
                 (for-each
                   (lambda (eff)
                     (when (and (pair? bolt) (eq? eff (car bolt)))
                       (launch-bolt! g bolt))
                     (apply-spell-effect! g eff train!))
                   effects)
                 #t))))))

    ;; Applies one effect of a successful cast. Kindly effects at touch or target
    ;; range land on whatever creature is there, and otherwise settle on the caster.
    (define (apply-spell-effect! g eff train!)
      (let* ((c (game-character g))
             (id (spell-effect-id eff))
             (mag (spell-effect-magnitude eff))
             (dur (spell-effect-duration eff))
             (range (spell-effect-range eff))
             (gift? (memq id '(restore-health fortify-jump chameleon feather fortify-speed)))
             (gifted (and gift? (spell-victim g range))))
        (cast-cue! g (cond (gifted 'cast)
                           ((eq? id 'fortify-jump) 'icarian)
                           ((eq? id 'recall) 'recall)
                           (else 'cast)))
        (when gifted
          (say! g (string-append "Your " (effect-spec-name (find-effect-spec id))
                                 " settles on " (the-name g gifted) ".")))
        (case id
          ((fire-damage poison-damage)
           (unless (bolt-effect? eff)
             (let ((foe (spell-victim g range)))
               (if foe
                   (damage-with-effect! g foe eff)
                   (say! g "Your touch finds only air."))))
           (train! 'destruction 8))
          ((restore-health)
           (let ((who (or gifted c)))
             (mend! g who mag)
             (when (> dur 1) (add-dot! g who (- dur 1) 1.0 mag 'mend)))
           (unless gifted (say! g "Warmth knits your wounds."))
           (train! 'restoration 8))
          ((fortify-jump)
           (unless gifted
             (let ((before (game-walk-speed g)))
               (start-buff! g game-vault-time %vault-time-set! mag dur)
               (rise! g (vault-height g mag))
               (hasten! g (/ (game-walk-speed g) before))
               (say! g "The moor drops away! You bound skyward!")))
           (train! 'alteration 10)
           (train! 'acrobatics 6))
          ((mark)
           (%mark-set! g (vector (game-location g) (game-px g) (game-py g) (game-angle g)))
           (say! g "A thread of memory pins this stone.")
           (train! 'mysticism 8))
          ((recall)
           (let ((m (game-mark g)))
             (go-to! g (vector-ref m 0) (vector-ref m 1)
                     (vector-ref m 2) (vector-ref m 3))
             (say! g "The moor folds, yanking you back to your Mark.")
             (train! 'mysticism 10)))
          ((detect-horrors)
           (start-buff! g game-detect-time %detect-time-set! mag dur)
           (scan-detect-horrors! g)
           (say! g "Your teeth hum toward hidden horrors.")
           (train! 'mysticism 8))
          ((chameleon)
           (unless gifted
             (start-buff! g game-veil-time %veil-time-set! mag dur)
             (say! g "Pale swamp-static veils your silhouette."))
           (train! 'illusion 8))
          ((frenzy)
           (%murmur-time-set! g 0.4)
           (let ((foe (spell-victim g range)))
             (if foe
                 (let ((damage (ward-damage! g foe (max 1 (quotient mag 5)) '(magic))))
                   (when (= damage 0) (blame! g foe))
                   (when (> damage 0)
                     (creature-stagger! foe 0.6)
                     (creature-frenzy! foe (+ dur (* 0.04 (character-skill c 'illusion))))
                     (cast-cue! g 'stagger)
                     (callout! g 'stagger "STAGGER!")
                     (callout-damage! g damage)
                     (strike-extra! g foe damage "reels from maddening whispers")))
                 (say! g "A tiny bickering choir echoes into empty stone.")))
           (train! 'illusion 10))
          ((open-lock)
           (let* ((reach (max (if (eq? range 'target) 8.0 3.5) (* 2.2 (beckon-reach-mult g))))
                  (entry (nearest (filter (lambda (le)
                                            (and (eq? (game-lock-state g le) 'locked)
                                                 (lock-visible-in-front? g le reach 0.85)))
                                          (game-locks g))
                                  (lambda (le) (distance g (lock-entry-x le) (lock-entry-y le))))))
             (cond ((not entry)
                    (say! g "No lock lies ahead to unlatch.")
                    (train! 'alteration 2))
                   ((try-unlatch-spell! c (lock-entry-lock entry) (%rng g) mag)
                    (open-lock-entry! g entry)
                    (say! g "Unlatch springs the ward open!")
                    (train! 'alteration 10))
                   (else
                    (cast-cue! g 'fizzle)
                    (say! g "The lock resists your Unlatch spell.")
                    (train! 'alteration 4)))))
          ((telekinesis)
           (start-buff! g game-beckon-time %beckon-time-set! mag dur)
           (let* ((reach (* 2.0 (beckon-reach-mult g)))
                  (loot (aimed-item g reach 0.75)))
             (if loot
                 (take! g loot)
                 (say! g "A chilly phantom hand extends your reach.")))
           (train! 'mysticism 8))
          ((feather)
           (unless gifted
             (start-buff! g game-feather-time %feather-time-set! mag dur)
             (say! g "Your boots grow light as ash-down!"))
           (train! 'alteration 8))
          ((fortify-speed)
           (unless gifted
             (start-buff! g game-swift-time %swift-time-set! mag dur)
             (say! g "Your heels itch to be elsewhere!"))
           (train! 'restoration 8))
          (else (error "unhandled spell effect" id)))))

    ;; Creatures farther off than this many tiles keep their state until the player nears.
    ;; It is well past the 14 at which they give up a chase.
    (define active-radius 24)

    (define (active? g x y) (< (distance g x y) active-radius))

    (define (active-creatures g)
      (filter (lambda (cr) (active? g (creature-x cr) (creature-y cr)))
              (combatants-near g (game-px g) (game-py g) active-radius)))

    ;; False for people at peace or in flight.
    (define (threat? g cr)
      (let ((p (body-owner g cr)))
        (or (not p) (and (person-hostile? p) (not (person-coward? p))))))

    (define (enemies-near? g)
      (let ((radius (stealth-range g wake-range)))
        (let loop ((cs (active-creatures g)))
          (and (pair? cs)
               (or (let ((cr (car cs)))
                     (and (creature-alive? cr)
                          (threat? g cr)
                          (or (creature-aggro? cr)
                              (and (< (distance g (creature-x cr) (creature-y cr)) radius)
                                   (in-sight? g (creature-x cr) (creature-y cr) 0)))))
                   (loop (cdr cs)))))))

    (define (rest! g)
      (cond
        ((airborne? g) (say! g "You cannot rest in midair."))
        ((enemies-near? g) (say! g "You cannot rest with enemies nearby."))
        (else
          (let ((c (game-character g)))
            (if (and (not (indoors? g))
                     (not (settlement-at (game-px g) (game-py g)))
                     (roll! (%rng g) interruption-chance))
                (rest-badly! g)
                (begin
                  (%hours-set! g (+ (game-hours g) 8))
                  (restore-all! c)
                  (say! g "You rest for eight hours.")
                  (when (level-ready? c)
                    (%levelup-index-set! g 0)
                    (%levelup-chosen-set! g '())
                    (set-state! g 'levelup))))))))

    ;; A guild's bed does more than the floor: it clears what ails the player, and they wake stronger.
    (define well-rested-seconds 600.0)
    (define well-rested-bonus 10)
    (define (sleep-in-bed! g)
      (if (< (hall-rank g) bed-rank)
          (say! g "These beds are for members of a higher rank.")
          (let ((hours (game-hours g)))
            (rest! g)
            (when (> (game-hours g) hours)
              (clear-ailments! g)
              (%fortify-time-set! g (max (game-fortify-time g) well-rested-seconds))
              (%fortify-bonus-set! g (max (game-fortify-bonus g) well-rested-bonus))
              (say! g "You wake well rested, and stronger for it.")))))

    (define (clear-ailments! g)
      (%trap-status-set! g #f)
      (%trap-status-time-set! g 0.0)
      (%side-effect-time-set! g 0.0)
      (%active-side-effect-set! g #f)
      (%murmur-time-set! g 0.0))

    (define interruption-chance 30) ; percent, resting out on the moor
    (define prowl 20) ; tiles from which a creature comes to look at a sleeper
    (define wake-gap 5) ; how near it is when the sleeper wakes

    ;; A rest cut short, by the nearest creature if any lives about, which has walked over.
    (define (rest-badly! g)
      (let* ((c (game-character g)) (slept (rng-int! (%rng g) 1 6))
             (part (lambda (now most) (min most (+ now (quotient (* most slept) 8)))))
             (after (string-append " after " (number->string slept) (if (= slept 1) " hour." " hours."))))
        (%hours-set! g (+ (game-hours g) slept))
        (character-health-set! c (part (character-health c) (max-health c)))
        (character-magicka-set! c (part (character-magicka c) (max-magicka c)))
        (character-fatigue-set! c (part (character-fatigue c) (max-fatigue c)))
        (let ((prowler (nearest (filter (lambda (cr)
                                          (and (creature-alive? cr) (not (game-asleep? g cr))
                                               (< (distance g (creature-x cr) (creature-y cr)) prowl)))
                                        (near-creatures g prowl))
                                (lambda (cr) (distance g (creature-x cr) (creature-y cr))))))
          (if prowler
              (let* ((far (distance g (creature-x prowler) (creature-y prowler)))
                     (near (/ (max 0 (- far wake-gap)) (max far 0.01))))
                (creature-push! prowler (game-world g)
                                (* near (- (game-px g) (creature-x prowler))) (* near (- (game-py g) (creature-y prowler))))
                (settle-creatures! g active-radius)
                (creature-wake! prowler)
                (say! g (string-append (the-name g prowler "The") " wakes you" after)))
              (say! g (string-append "A noise in the dark wakes you" after))))))

    ;; Hearth's Warmth, the Hearth Shrine's blessing.

    (define blessing-interval 12) ; hours

    ;; Hours until the shrine will bless again; 0 when it will now.
    (define (blessing-cooldown g)
      (let ((at (%blessed-at g)))
        (if at (max 0 (- (+ at blessing-interval) (game-hours g))) 0)))

    ;; "7h 30m", rounded to the nearest minute but never down to nothing.
    (define (hours->duration hours)
      (let ((minutes (max 1 (exact (round (* 60 hours))))))
        (string-append (number->string (quotient minutes 60)) "h "
                       (number->string (modulo minutes 60)) "m")))

    (define (receive-blessing! g)
      (let ((c (game-character g))
            (left (blessing-cooldown g))
            (ember? (>= (game-quest-stage g) 30)))
        (if (> left 0)
            (say! g (string-append "Hearth's Warmth still clings to you. Return in "
                                   (hours->duration left) "."))
            (begin
              (clear-ailments! g)
              (character-health-set! c (max-health c))
              (character-fatigue-set! c (max-fatigue c))
              (unless (character-has-trait? c 'stunted-magicka)
                (character-magicka-set! c (max-magicka c)))
              (%shield-time-set! g (max (game-shield-time g) (if ember? 240.0 90.0)))
              (%shield-bonus-set! g (max (game-shield-bonus g) (if ember? 12 5)))
              (emit-cue! g 'cast)
              (unless (%blessed-at g)
                (add-journal! g "I warmed my hands at the Hearth Shrine in Cinderfell, and my hurts and ill humors left me. The coals will bless me again after twelve hours."))
              (%blessed-at-set! g (game-hours g))
              (say! g (if ember?
                          "Hearth's Warmth floods you. The Ember Reliquary's coal wards you fiercely."
                          "Hearth's Warmth settles over you, mending flesh and spirit."))))))

    ;; Crypt interactivity helpers: locks, traps, secret walls

    (define (lock-visible-in-front? g le range cone)
      (let* ((lx (lock-entry-x le))
             (ly (lock-entry-y le))
             (lock (lock-entry-lock le)))
        (if (not (eq? (lock-kind lock) 'door))
            (in-front? g lx ly range cone)
            (and (<= (distance g lx ly) range)
                 (<= (facing-delta g lx ly) cone)
                 (let* ((d (distance g lx ly))
                        (t (if (> d 0.01) (max 0.0 (/ (- d 0.6) d)) 0.0))
                        (bx (+ (game-px g) (* t (- lx (game-px g)))))
                        (by (+ (game-py g) (* t (- ly (game-py g))))))
                   (line-of-sight? (game-world g) (game-px g) (game-py g) bx by))))))

    ;; See lock-entry-state. A lock that goes by rank stands open to those who hold it.
    (define (game-lock-state g le)
      (let ((state (lock-entry-state le (game-hours g))) (hours (lock-entry-hours le)))
        (if (and (eq? state 'locked) (integer? hours) (not (barred? g hours))) 'open state)))

    (define (find-lock-at g cx cy)
      (let loop ((ls (game-locks g)))
        (cond ((null? ls) #f)
              ((and (eq? (game-lock-state g (car ls)) 'locked)
                    (= (exact (floor (lock-entry-x (car ls)))) cx)
                    (= (exact (floor (lock-entry-y (car ls)))) cy))
               (car ls))
              (else (loop (cdr ls))))))

    (define (find-secret-at g cx cy)
      (let loop ((ss (game-secrets g)))
        (cond ((null? ss) #f)
              ((and (not (secret-wall-revealed? (car ss)))
                    (= (secret-wall-x (car ss)) cx)
                    (= (secret-wall-y (car ss)) cy))
               (car ss))
              (else (loop (cdr ss))))))

    (define (matching-key-in-inventory g key-id)
      (and key-id
           (let loop ((its (inv-items (game-inventory g))))
             (cond ((null? its) #f)
                   ((and (pair? (car its))
                         (let ((p (assq 'id (car its))))
                           (and p (equal? (cdr p) key-id))))
                    key-id)
                   (else (loop (cdr its)))))))

    ;; "Locked Door", or plain "Barrel" for one that is not locked.
    (define (lock-title le)
      (string-append (if (eq? (lock-entry-hours le) 'never) "" "Locked ")
                     (title-words (lock-kind (lock-entry-lock le)))))

    (define (open-lock-entry! g le)
      (let* ((lock (lock-entry-lock le))
             (lx (lock-entry-x le))
             (ly (lock-entry-y le))
             (owner (container-owner g le)))
        (when (= (tile-at (game-world g) lx ly) tile:locked-door)
          (tile-set! (game-world g) lx ly tile:floor))
        (let ((beyond (passage-from (game-location g) (exact (floor lx)) (exact (floor ly)))))
          (when beyond (trespass! g (find-place (car (entrance-location beyond))))))
        (let ((loot (join-strings (collect-loot! g (lock-entry-loot le) owner))))
          (say! g (string-append "Opened the " (string-downcase (lock-title le))
                                 (if (string=? loot "") "." (string-append " (" loot ").")))))
        (note-supplies! g le)
        (when owner (commit-theft! g owner))))

    ;; Takes the arrows out of a body. Returns what to call them.
    (define (take-arrows! g body)
      (let ((arrows (creature-pull-arrows! body)))
        (for-each (lambda (a) (game-carry! g a 1)) arrows)
        (map (lambda (a) (stack-name a (length (filter (lambda (b) (eq? a b)) arrows))))
             (filter (lambda (a) (memq a arrows)) arrow-catalog))))

    (define (reveal-secret-wall! g sw)
      (unless (secret-wall-revealed? sw)
        (let* ((sx (secret-wall-x sw))
               (sy (secret-wall-y sw))
               (w (game-world g))
               (scale (tier-loot-scale (or (game-crypt-tier g) (tier-for-depth 1))))
               (gold (exact (round (* 25 scale))))
               (bonus (list (make-item 'gold (+ sx 0.5) (+ sy 0.5) gold)
                            (make-item 'potion (+ sx 0.5) (+ sy 0.5) 1))))
          (reveal-secret! sw)
          (tile-set! w sx sy tile:floor)
          (explore! w (+ sx 0.5) (+ sy 0.5) 2)
          (add-items! g bonus)
          (say! g (secret-wall-hint sw))
          (emit-cue! g 'cast))))

    (define (scan-detect-horrors! g)
      (when (indoors? g)
        (let ((c (game-character g))
              (range (game-detect-range g)))
          (for-each
            (lambda (te)
              (let ((tr (trap-entry-trap te)))
                (when (and (not (trap-detected? tr))
                           (not (trap-disarmed? tr))
                           (not (trap-triggered? tr))
                           (<= (distance g (trap-entry-x te) (trap-entry-y te)) (* 3/10 range)))
                  (when (detect-trap! c tr (%rng g) 100)
                    (say! g (string-append "You sense a " (title-words (trap-kind tr)) "!"))))))
            (game-traps g))
          (for-each
            (lambda (sw)
              (when (and (not (secret-wall-revealed? sw))
                         (<= (distance g (+ (secret-wall-x sw) 0.5) (+ (secret-wall-y sw) 0.5)) (* 9/40 range)))
                (reveal-secret-wall! g sw)))
            (game-secrets g)))))

    (define (scan-passive-traps! g)
      (let* ((c (game-character g))
             (reach (if (character-has-trait? c 'dark-sight) 3.5 2.5)))
        (for-each
          (lambda (te)
            (let ((tr (trap-entry-trap te)))
              (when (and (not (trap-detected? tr))
                         (not (trap-disarmed? tr))
                         (not (trap-triggered? tr))
                         (<= (distance g (trap-entry-x te) (trap-entry-y te)) reach))
                (when (detect-trap! c tr (%rng g))
                  (say! g (string-append "You spot a " (title-words (trap-kind tr)) " ahead!"))))))
          (game-traps g))))

    (define (check-step-traps! g)
      (when (and (indoors? g) (not (airborne? g)))
        (let ((c (game-character g)))
          (for-each
            (lambda (te)
              (let ((tr (trap-entry-trap te)))
                (when (and (not (trap-disarmed? tr))
                           (not (trap-triggered? tr))
                           (<= (distance g (trap-entry-x te) (trap-entry-y te)) 0.48))
                  (let ((res (trigger-trap! tr)))
                    (when (trap-result-triggered? res)
                      (let ((damage (ward-damage! g c (trap-result-damage res)
                                                  (if (eq? (trap-kind tr) 'ichor-vent)
                                                      '(magic poison)
                                                      '(magic)))))
                        (when (> damage 0)
                          (hurt! c damage)
                          (%hurt-set! g 0.3)))
                      (%trap-status-set! g (trap-result-status res))
                      (%trap-status-time-set! g (inexact (trap-result-duration res)))
                      (when (eq? (trap-result-status res) 'maddening-hum)
                        (%murmur-time-set! g (max (game-murmur-time g) 0.4)))
                      (emit-cue! g (if (eq? (trap-kind tr) 'maw-snare) 'maw-chomp 'hit))
                      (say! g (trap-result-desc res)))))))
            (game-traps g)))))

    ;; The loose item within reach that the player faces most squarely, or #f.
    (define (aimed-item g reach cone)
      (nearest (filter (lambda (it) (in-front? g (item-x it) (item-y it) reach cone (item-z it)))
                       (near-items g reach))
               (lambda (it) (+ (facing-delta g (item-x it) (item-y it))
                               (* 0.2 (distance g (item-x it) (item-y it)))))))

    ;; An item farther than this from the middle of the view, in radians, yields to
    ;; anything else in reach, so litter does not block a door, a lock, or a corpse.
    (define square-on 0.35)

    ;; What E would act on: (talk . person), (pick . person) while sneaking, (search . person), (site . quest-site), (take . item), (harvest . creature),
    ;; (lock . lock-entry), (trap . trap-entry), (secret . secret-wall), (passage . its far end),
    ;; (door . place), (stairs), (stairs-down), (shrine), (read . signpost or inscription),
    ;; (bed . furnishing) or (locker . furnishing) in a guild's hall, or #f.
    (define (activation-target g)
      (let* ((reach-mult (beckon-reach-mult g))
             (nearest-person
               (lambda (ok? range cone)
                 (nearest (filter (lambda (p)
                                    (let ((b (person-body p)))
                                      (and (ok? p) (in-front? g (creature-x b) (creature-y b) range cone))))
                                  (near-people g range))
                          (lambda (p) (distance g (creature-x (person-body p)) (creature-y (person-body p)))))))
             (npc (nearest-person (lambda (p) (and (person-alive? p) (not (person-hostile? p)))) 2.0 0.6))
             (body (nearest-person (lambda (p) (and (not (person-alive? p))
                                                    (or (not (creature-harvested? (person-body p))) ; or picked while alive
                                                        (pair? (creature-arrows (person-body p))))))
                                   1.8 0.75))
             (site (nearest (filter (lambda (s)
                                      (in-front? g (quest-site-x s) (quest-site-y s) 1.8 0.75))
                                    (game-quest-sites g))
                            (lambda (s) (distance g (quest-site-x s) (quest-site-y s)))))
             (loot (aimed-item g (* 1.4 reach-mult) 0.7))
             (corpse (nearest (filter (lambda (cr) (and (not (creature-alive? cr))
                                                        (not (creature-harvested? cr))
                                                        (in-front? g (creature-x cr) (creature-y cr) 1.8 0.75)))
                                      (near-creatures g 1.8))
                              (lambda (cr) (distance g (creature-x cr) (creature-y cr)))))
             (lock-t (nearest (filter (lambda (le)
                                        (and (not (eq? (game-lock-state g le) 'open))
                                             (lock-visible-in-front? g le (* 1.8 reach-mult) 0.75)))
                                      (game-locks g))
                              (lambda (le) (distance g (lock-entry-x le) (lock-entry-y le)))))
             (trap-t (nearest (filter (lambda (te)
                                        (let ((tr (trap-entry-trap te)))
                                          (and (trap-detected? tr)
                                               (not (trap-disarmed? tr))
                                               (not (trap-triggered? tr))
                                               (in-front? g (trap-entry-x te) (trap-entry-y te)
                                                          (* 2.0 reach-mult) 0.75))))
                                      (game-traps g))
                              (lambda (te) (distance g (trap-entry-x te) (trap-entry-y te)))))
             (sign (and (not (indoors? g))
                        (nearest (filter (lambda (e) (in-front? g (entity-x e) (entity-y e) 2.5 0.6))
                                         (moor-entities 'signpost 'inscription))
                                 (lambda (e) (distance g (entity-x e) (entity-y e))))))
             (ax (+ (game-px g) (* 0.9 (cos (game-angle g)))))
             (ay (+ (game-py g) (* 0.9 (sin (game-angle g)))))
             (cx (exact (floor ax)))
             (cy (exact (floor ay)))
             ;; A door under the player's feet is out of reach.
             (t (if (< (game-vault-z g) (ground-height (game-world g) ax ay))
                    (tile-at (game-world g) ax ay)
                    tile:floor))
             (own (and (hall-guild g)
                       (nearest (filter (lambda (f) (and (memq (furnishing-kind f) '(bed locker))
                                                         (in-front? g (furnishing-x f) (furnishing-y f) 1.6 0.6)))
                                        (game-furniture g))
                                (lambda (f) (distance g (furnishing-x f) (furnishing-y f))))))
             (fixture
               (cond (body (cons 'search body))
                    (corpse (cons 'harvest corpse))
                     (lock-t (cons 'lock lock-t))
                     (trap-t (cons 'trap trap-t))
                     (sign (cons 'read sign))
                     (own (cons (furnishing-kind own) own))
                     ((and (not (= t tile:floor)) (passage-from (game-location g) cx cy))
                      => (lambda (end)
                           ;; The lock counts even when seen too far aside to be found above.
                           (let ((le (find-lock-at g cx cy)))
                             (if le (cons 'lock le) (cons 'passage end)))))
                     ((= t tile:door)
                      (let ((dungeon (dungeon-at (game-location g) cx cy)))
                        (and dungeon (cons 'door dungeon))))
                     ((= t tile:stairs) (list 'stairs))
                     ((= t tile:stairs-down) (list 'stairs-down))
                     ((= t tile:shrine) (list 'shrine))
                     ((= t tile:secret)
                      (let ((sw (find-secret-at g cx cy)))
                        (and sw (cons 'secret sw))))
                     ((= t tile:locked-door)
                      (let ((le (find-lock-at g cx cy)))
                        (and le (cons 'lock le))))
                     (else #f))))
        (cond (npc (cons (if (game-sneaking? g) 'pick 'talk) npc))
              (site (cons 'site site))
              ((and loot (or (not fixture)
                             (<= (facing-delta g (item-x loot) (item-y loot)) square-on)))
               (cons 'take loot))
              (else fixture))))

    (define (game-prompt g)
      (let ((target (and (eq? (game-state g) 'explore) (activation-target g))))
        (and target
             (case (car target)
               ((talk) (string-append (if (person-asleep? g (cdr target)) "E: Wake " "E: Talk to ") (npc-title (person-id (cdr target)))))
               ((pick) (string-append "E: Pick " (npc-title (person-id (cdr target))) "'s Pocket"))
               ((search) (string-append "E: Search " (npc-title (person-id (cdr target)))))
               ((site)
                (string-append "E: Examine "
                               (faction-quest-title (find-faction-quest (quest-site-quest (cdr target))))))
               ((take)
                (string-append (cond ((owner-now g (item-owner (cdr target))) "E: Steal ")
                                     ((plant? (cdr target)) "E: Gather ")
                                     (else "E: Take "))
                               (item-title g (cdr target))))
               ((harvest) (string-append "E: Harvest " (creature-name (cdr target))))
               ((lock)
                (let* ((le (cdr target)) (l (lock-entry-lock le)) (owned? (container-owner g le)))
                  (if (eq? (game-lock-state g le) 'closed)
                      (string-append (if owned? "E: Steal from " "E: Open ") (lock-title le))
                      (string-append (if (matching-key-in-inventory g (lock-key-id l)) "E: Unlock " "E: Pick ")
                                     (lock-title le) " (Lv " (number->string (lock-level l)) ")"
                                     (if owned? " to Steal" "")))))
               ((trap)
                (string-append "E: Disarm " (title-words (trap-kind (trap-entry-trap (cdr target))))))
               ((secret) "E: Inspect Cracked Wall")
               ((bed) (if (>= (hall-rank g) bed-rank) "E: Sleep in a guild bed" "E: Guild bed (needs a higher rank)"))
               ((locker) "E: Open your own chest")
               ((read) (string-append "E: Read the " (symbol->string (entity-kind (cdr target)))))
               ((door) (string-append "E: Enter " (place-name (cdr target))))
               ((passage)
                (case (passage-way g (cdr target))
                  ((in) (string-append "E: Enter " (end-name (cdr target))))
                  ((out) (string-append "E: Go out to " (end-name (cdr target))))
                  ((up) "E: Go upstairs")
                  ((down) "E: Go downstairs")
                  (else "E: Go through the door")))
               ((shrine)
                (let ((left (blessing-cooldown g)))
                  (if (> left 0)
                      (string-append "E: Hearth Shrine (blessed, " (hours->duration left) " left)")
                      "E: Warm yourself at the Hearth Shrine")))
               ((stairs-down)
                (string-append "E: Descend to "
                               (level-name (cons (car (game-location g)) (+ (game-crypt-depth g) 1)))))
               (else
                (if (= (game-crypt-depth g) 1)
                    (string-append "E: Climb back to "
                                   (place-name (find-place (car (entrance-location (way-out g))))))
                    (string-append "E: Ascend to "
                                   (level-name (cons (car (game-location g)) (- (game-crypt-depth g) 1))))))))))

    ;; How a passage to its far end leads from here: in, out, up, down, or through.
    (define (passage-way g end)
      (let ((back (passage-from (entrance-location end) (entrance-door-x end) (entrance-door-y end))))
        (cond ((= (cdr (entrance-location end)) 0) 'out)
              ((not (eq? (car (entrance-location end)) (car (game-location g)))) 'in)
              (else
               (let ((t (tile-at (game-world g) (entrance-door-x back) (entrance-door-y back))))
                 (cond ((= t tile:stairs) 'up)
                       ((= t tile:stairs-down) 'down)
                       (else 'through)))))))

    (define (end-name end) (place-name (place-around (entrance-location end) (entrance-x end) (entrance-y end))))

    (define (take-passage! g end)
      (let ((way (passage-way g end)))
        (go-to! g (entrance-location end) (entrance-x end) (entrance-y end) (entrance-angle end))
        (emit-cue! g (if (indoors? g) 'step-stone 'step-ash))
        (say! g (case way
                  ((in) (string-append "You enter " (end-name end) "."))
                  ((out) (string-append "You step out into " (end-name end) "."))
                  ((up) "You climb the stairs.")
                  ((down) "You go down the stairs.")
                  (else "You go through the door.")))))

    (define (item-title g it)
      (case (item-kind it)
        ((reliquary) "the Ember Reliquary")
        ((gold) (string-append (number->string (item-amount it)) " marks"))
        ((crypt-key) (string-append "the " (crypt-key-name (cons (car (game-location g)) (item-amount it)))))
        (else (stack-name (item->thing g it) (item-count it)))))

    ;; What the player carries after taking an item, and how many. Not for gold or the
    ;; reliquary, which are kept apart from the pack.
    (define (item->thing g it)
      (case (item-kind it)
        ((potion) 'mending)
        ((crypt-key) (crypt-key (cons (car (game-location g)) (item-amount it))))
        (else (item-thing it))))
    (define (item-count it)
      (if (eq? (item-kind it) 'crypt-key) 1 (item-amount it)))

    ;; Weight and value of the item that E would take, or #f.
    (define (game-prompt-detail g)
      (let* ((target (and (eq? (game-state g) 'explore) (activation-target g)))
             (it (and target (eq? (car target) 'take) (cdr target))))
        (and it
             (case (item-kind it)
               ((gold) (string-append "Weight 0   Value " (number->string (item-amount it))))
               ((reliquary) "Weight 0   Priceless")
               (else
                (let ((thing (item->thing g it)) (n (item-count it)))
                  (string-append "Weight " (number->string (hundredths (* n (thing-weight thing))))
                                 "   Value " (number->string (* n (thing-value thing))))))))))

    (define (activate! g)
      (let ((target (activation-target g)))
        (when target
          (case (car target)
            ((talk)
             (let* ((p (cdr target)) (npc (person-id p)))
               (person-face! p (angle-to (person-body p) (game-px g) (game-py g)))
               (%dialogue-npc-set! g npc)
               (%dialogue-index-set! g 0)
               (%dialogue-text-set! g (apply npc-greeting npc (game-quest-stage g) (feelings g npc)))
               (%transcript-set! g '())
               (hear! g #f (game-dialogue-text g))
               (set-state! g 'dialogue)))
            ((site)
             (%site-quest-set! g (quest-site-quest (cdr target)))
             (%site-index-set! g 0)
             (%site-picked-set! g #f)
             (set-state! g 'quest-site))
            ((pick) (pick-pocket! g (cdr target)))
            ((take) (take! g (cdr target)))
            ((search)
             (let* ((b (person-body (cdr target)))
                    (loot (join-strings (append (collect-loot! g (creature-harvest! b) #f) (take-arrows! g b)))))
               (say! g (if (string=? loot "")
                           (string-append (creature-name b) " carried nothing.")
                           (string-append "You take " loot " from " (creature-name b) ".")))))
            ((harvest)
             (let* ((cr (cdr target))
                    (drops (creature-harvest! cr))
                    (arrows (take-arrows! g cr)))
               (when (pair? drops)
                 (for-each (lambda (id) (game-add-organ! g id)) drops)
                 (emit-cue! g 'harvest)
                 (exercise-and-tell! g 'grafting 6)
                 (say! g (string-append "Harvested "
                                        (join-strings
                                          (append
                                            (map (lambda (id)
                                                   (let ((p (find-organ-part id)))
                                                     (if p (organ-part-name p) (symbol->string id))))
                                                 drops)
                                            arrows))
                                        ".")))))
            ((lock)
             (let* ((le (cdr target))
                    (lock (lock-entry-lock le))
                    (c (game-character g))
                    (key (matching-key-in-inventory g (lock-key-id lock))))
               (cond
                 ((eq? (game-lock-state g le) 'closed)
                  (restore-opened! lock)
                  (open-lock-entry! g le))
                 ((and key (try-unlock-key! lock key))
                  (open-lock-entry! g le)
                  (emit-cue! g 'cast))
                 ((try-pick-lock! c lock (%rng g))
                  (open-lock-entry! g le)
                  (emit-cue! g 'cast))
                 (else
                  (emit-cue! g 'block)
                  (say! g "Your lockpick slips against the iron ward.")))))
            ((trap)
             (let* ((te (cdr target))
                    (tr (trap-entry-trap te))
                    (name (title-words (trap-kind tr))))
               (if (disarm-trap! (game-character g) tr (%rng g))
                   (begin
                     (emit-cue! g 'cast)
                     (exercise-and-tell! g 'acrobatics 4)
                     (say! g (string-append "You disarm the " name ".")))
                   (begin
                     (emit-cue! g 'miss)
                     (say! g (string-append "You fail to disarm the " name "."))))))
            ((secret)
             (reveal-secret-wall! g (cdr target)))
            ((bed) (sleep-in-bed! g))
            ((locker) (open-chest! g))
            ((read)
             (say! g (string-append "The " (symbol->string (entity-kind (cdr target))) " reads: "
                                    (entity-prop (cdr target) 'text) ".")))
            ((door)
             (go-to! g (cons (place-id (cdr target)) 1))
             (emit-cue! g 'step-stone)
             (say! g (string-append "You descend into " (place-name (cdr target)) ".")))
            ((passage) (take-passage! g (cdr target)))
            ((shrine) (receive-blessing! g))
            ((stairs-down) (game-descend-crypt! g))
            ((stairs) (game-ascend-crypt! g))))))

    (define (take! g it)
      (define owner (owner-now g (item-owner it)))
      (remove-item! g it)
      (say! g (string-append (cond (owner "You steal ") ((plant? it) "You gather ") (else "You take ")) (item-title g it) "."))
      (when (and (plant? it) (item-id it))
        (%gathered-set! g (cons (cons (item-id it) (game-hours g)) (%gathered g)))
        (exercise-and-tell! g 'alchemy 3))
      (case (item-kind it)
        ((gold)
         (let ((c (game-character g)))
           (character-gold-set! c (+ (character-gold c) (item-amount it)))))
        ((reliquary)
         (%reliquary-set! g #t)
         (when (< (game-quest-stage g) 20) (set-stage! g 20)))
        (else (game-carry! g (item->thing g it) (item-count it) owner)))
      (when owner (commit-theft! g owner)))

    ;; Simulation. forward and strafe are -1, 0, or 1; turn is radians.

    ;; Moves the player within the current world, for tests and debugging.
    (define (game-teleport! g x y angle)
      (%px-set! g x)
      (%py-set! g y)
      (%angle-set! g angle)
      (halt! g))

    ;; Runs change!, which changes the world file's contents, and builds the outdoors again from
    ;; it. What the player did there stays, as it does in a save.
    (define (game-change-moor! g change!)
      (let* ((here '(cinderfell . 0)) (old (assoc here (%levels g))) (outside? (equal? (game-location g) here))
             (delta (and old (apply encode-level (cdr old) (if outside? (flying-arrows g) '()))))
             (rows (map person->row (filter person-changed? (or (game-everyone g) '()))))
             (indoors (filter (lambda (e) (not (equal? (car e) here))) (%levels g)))
             (sources (map (lambda (e) (level-source (car e))) indoors)))
        (change!)
        (sync-townsfolk!)
        (when old
          (let ((lvl (town-level)) (everyone (make-people)))
            (apply-level-delta! (game-character g) lvl delta)
            (for-each (lambda (p)
                        (let ((row (assq (person-id p) rows))) (when row (restore-person! p row))))
                      everyone)
            (%levels-set! g (map (lambda (e) (if (eq? e old) (cons here lvl) e)) (%levels g)))
            (%everyone-set! g everyone)
            (%dots-set! g '())
            (unless (game-person g (game-dialogue-npc g))
              (%dialogue-npc-set! g 'ilsa)
              (when (memq (game-state g) '(dialogue arrest)) (set-state! g 'explore)))
            (when outside?
              (enter-world! g (level-world lvl) (game-px g) (game-py g) (game-angle g)))))
        (renew-levels! g indoors sources)))

    ;; Makes afresh the levels below ground and in buildings that are no longer made from the same
    ;; thing, and forgets those that are gone. Anyone in one of them starts over at its way in, or
    ;; at the start of the game.
    (define (renew-levels! g levels sources)
      (define (stale? location)
        (let loop ((ls levels) (ss sources))
          (cond ((null? ls) #f)
                ((equal? (car (car ls)) location) (or (not (location? location)) (not (equal? (car ss) (level-source location)))))
                (else (loop (cdr ls) (cdr ss))))))
      (let ((lost (filter stale? (map car levels))))
        (when (pair? lost)
          (%levels-set! g (filter (lambda (e) (not (member (car e) lost))) (%levels g)))
          (when (and (game-mark g) (member (vector-ref (game-mark g) 0) lost)) (%mark-set! g #f))
          (let ((first (and (member '(vel-aruun . 1) lost) (ensure-level! g '(vel-aruun . 1)))))
            (when (and first (game-has-reliquary? g))
              (%level-items-set! first (filter (lambda (it) (not (eq? (item-kind it) 'reliquary))) (level-items first)))))
          (when (member (game-location g) lost)
            (%projectiles-set! g '())
            (go-to! g (if (location? (game-location g)) (game-location g) '(cinderfell . 0)))))))

    ;; Puts the player somewhere, to look around where the editor's camera is.
    (define (game-visit! g location x y angle)
      (go-to! g location x y angle)
      (set-state! g 'explore))

    ;; Pays someone to take the player to the settlement that another carrier lives in, hours later.
    ;; Returns what they say.
    (define (travel! g npc to)
      (let ((price (travel-price g npc to)) (hours (travel-hours npc to)) (c (game-character g)) (town (carrier-settlement to)))
        (cond
          ((< (character-gold c) price)
           (string-append "It is " (number->string price) " marks to " (entity-prop town 'name) ". Come back when you have them, or start walking."))
          (else
           (character-gold-set! c (- (character-gold c) price))
           (%hours-set! g (+ (game-hours g) hours))
           (game-visit! g '(cinderfell . 0) (+ (floor (entity-x town)) 0.5) (+ (floor (entity-y town)) 0.5)
                        (degrees->radians (entity-angle town)))
           (say! g (string-append "You reach " (entity-prop town 'name) " after " (number->string hours)
                                  (if (= hours 1) " hour." " hours.")))
           "Hold on, and do not look down."))))

    ;; Replaces the current crypt level's creatures, for tests and debugging.
    (define (game-set-creatures! g creatures)
      (%level-creatures-set! (current-level g) creatures))

    (define (game-turn! g radians)
      (%angle-set! g (+ (game-angle g) radians)))

    (define (game-update! g dt forward strafe turn)
      (when (eq? (game-state g) 'explore)
        (let* ((c (game-character g))
               ;; A landed hit holds creatures and the swing still, but not the player.
               (frozen (min dt (%hit-pause g)))
               (live (- dt frozen))
               (up (if (game-down? g) 0 1)))
          (%hit-pause-set! g (- (%hit-pause g) frozen))
          (update-down! g dt)
          (%last-forward-set! g forward)
          (%last-strafe-set! g strafe)
          (%hours-set! g (+ (game-hours g) (/ (* dt timescale) 3600)))
          (%hurt-set! g (max 0.0 (- (game-hurt-time g) dt)))
          (%shake-set! g (max 0.0 (- (game-shake-time g) dt)))
          (%block-time-set! g (max 0.0 (- (game-block-time g) dt)))
          (%vault-time-set! g (max 0.0 (- (game-vault-time g) dt)))
          (%detect-time-set! g (max 0.0 (- (game-detect-time g) dt)))
          (%veil-time-set! g (max 0.0 (- (game-veil-time g) dt)))
          (%murmur-time-set! g (max 0.0 (- (game-murmur-time g) dt)))
          (%beckon-time-set! g (max 0.0 (- (game-beckon-time g) dt)))
          (%feather-time-set! g (max 0.0 (- (game-feather-time g) dt)))
          (%swift-time-set! g (max 0.0 (- (game-swift-time g) dt)))
          (expire-buff-mags! g)
          (%trap-status-time-set! g (max 0.0 (- (game-trap-status-time g) dt)))
          (when (<= (game-trap-status-time g) 0.0) (%trap-status-set! g #f))
          (when (and (eq? (game-trap-status g) 'ichor-slick)
                     (> (game-trap-status-time g) 0.0))
            (spend-fatigue! c (* 2.0 dt)))
          (%trap-scan-cd-set! g (max 0.0 (- (%trap-scan-cd g) dt)))
          (%shield-time-set! g (max 0.0 (- (game-shield-time g) dt)))
          (when (<= (game-shield-time g) 0.0) (%shield-bonus-set! g 0))
          (%fortify-time-set! g (max 0.0 (- (game-fortify-time g) dt)))
          (when (<= (game-fortify-time g) 0.0) (%fortify-bonus-set! g 0))
          (%side-effect-time-set! g (max 0.0 (- (game-side-effect-time g) dt)))
          (when (<= (game-side-effect-time g) 0.0) (%active-side-effect-set! g #f))
          (when (game-charging? g)
            (%charge-set! g (min 1.0 (+ (game-charge g) (* (charge-rate g) dt))))
            (%strike-kind-set! g (weapon-strike-kind g)))
          (%messages-set! g (filter (lambda (m) (> (cdr m) 0))
                                    (map (lambda (m) (cons (car m) (- (cdr m) dt)))
                                         (game-messages g))))
          (tick-callouts! g dt)
          (if (and (drawing-bow? g) (>= (game-charge g) 1.0))
              (spend-fatigue! c (* hold-fatigue dt))
              (character-fatigue-set! c (min (max-fatigue c)
                                             (+ (character-fatigue c)
                                                (* dt (fatigue-regen c) (breath-mult g (character-traits c)))))))
          (unless (character-has-trait? c 'stunted-magicka)
            (character-magicka-set!
              c (min (max-magicka c)
                     (+ (character-magicka c)
                        (* dt (+ 0.4 (/ (character-attribute c 'willpower) 80.0)))))))
          (when (character-has-trait? c 'slow-regen)
            (let ((acc (+ (%regen-acc g) (* dt knit-rate))))
              (if (>= acc 1.0)
                  (let ((whole (exact (floor acc))))
                    (heal! c whole)
                    (%regen-acc-set! g (- acc whole)))
                  (%regen-acc-set! g acc))))
          (game-turn! g (* turn 2.4 dt))
          (walk! g dt (* up forward) (* up strafe))
          (when (and (%leap-held g) (not (airborne? g)))
            (%leap-held-set! g (+ (%leap-held g) dt)))
          (update-swing! g dt live)
          (when (indoors? g)
            (when (> (game-detect-time g) 0.0)
              (scan-detect-horrors! g))
            (when (<= (%trap-scan-cd g) 0.0)
              (%trap-scan-cd-set! g 0.6)
              (scan-passive-traps! g))
            (check-step-traps! g))
          (update-projectiles! g dt)
          (update-dots! g dt)
          (update-burns! g dt)
          (tend-people! g dt)
          (mutter! g dt)
          (check-trespass! g)
          (unless (indoors? g)
            (discover! g)
            (regrow! g))
          (when (> live 0)
            (let ((creatures (active-creatures g)))
              (update-creatures! g creatures live)
              (space-creatures! g creatures live)
              (update-routines! g active-radius live)
              (update-guards! g active-radius live)
              (settle-creatures! g active-radius)))
          (unless (alive? c)
            (say! g "You have died.")
            (set-state! g 'dead)))))

    ;; Jumping and falling

    (define gravity 3.2) ; tiles per second squared
    (define ceiling-z 0.4) ; highest a dungeon lets the player rise, eyes just below the roof
    (define air-steer 1.5) ; tiles per second squared
    (define jump-fatigue 8)

    (define (floor-z g) (footing (game-world g) (game-px g) (game-py g)))

    (define (airborne? g)
      (or (> (%vault-vz g) 0.0) (> (game-vault-z g) (floor-z g))))
    (define game-airborne? airborne?)

    ;; Sends the player height tiles up, on top of any rise already under way.
    (define (rise! g height)
      (%vault-vz-set! g (sqrt (+ (square (max 0.0 (%vault-vz g))) (* 2 gravity height)))))

    (define (jump! g)
      (let ((c (game-character g)))
        (cond
          ((or (airborne? g) (game-down? g)) #f)
          ((< (character-fatigue c) jump-fatigue) (say! g "You are too winded to jump."))
          (else
           (rise! g (game-jump-height g))
           (spend-fatigue! c jump-fatigue)
           (exercise-and-tell! g 'acrobatics 2)))))

    ;; Leaping: Space held charges a jump that goes farther the longer it is held.

    ;; Acrobatics, seconds to a full charge, and tiles that it covers. Between rows both grow
    ;; by the same factor for each point.
    (define leap-table '((0 0.25 4) (25 0.5 6) (50 3 40) (75 8 250) (100 20 1280)))
    (define tap-time 0.2)          ; seconds within which Space let go is only a jump
    (define leap-tile-fatigue 0.1) ; for each tile, on top of jump-fatigue
    (define leap-steer 0.5)        ; tiles per second squared

    ;; What a column of leap-table holds for the player's Acrobatics.
    (define (leap-stat g column)
      (let ((skill (character-skill (game-character g) 'acrobatics)))
        (let loop ((rows leap-table))
          (let ((a (car rows)) (b (cadr rows)))
            (if (and (> skill (car b)) (pair? (cddr rows)))
                (loop (cdr rows))
                (* (column a)
                   (expt (inexact (/ (column b) (column a)))
                         (/ (- skill (car a)) (- (car b) (car a))))))))))

    (define (game-leap-full-time g) (leap-stat g cadr))

    ;; How charged the leap is, from 0 to 1. A tap is no charge.
    (define (game-leap-charge g)
      (let ((held (or (%leap-held g) 0.0)))
        (if (< held tap-time) 0.0 (min 1.0 (/ held (game-leap-full-time g))))))

    ;; Tiles that the player would cover, let go at some charge. Fortify Jump adds four tiles
    ;; for each that it lifts them, as at 45 degrees. Fatigue can fall short.
    (define (leap-tiles g charge)
      (min (+ (* charge (leap-stat g caddr)) (* 4 (fortify-height g)))
           (/ (max 0 (- (character-fatigue (game-character g)) jump-fatigue)) leap-tile-fatigue)))
    (define (game-leap-distance g) (leap-tiles g (game-leap-charge g)))
    (define (game-leap-farthest g) (leap-tiles g 1.0))

    ;; Space goes down. Under a roof there is no room for more than a jump.
    (define (game-begin-leap! g)
      (if (indoors? g) (jump! g) (%leap-held-set! g 0.0)))

    ;; Space comes up.
    (define (game-release-leap! g)
      (when (%leap-held g)
        (let ((charge (game-leap-charge g)))
          (%leap-held-set! g #f)
          (if (and (> charge 0.0) (> (leap-tiles g charge) 1) (not (airborne? g)) (not (game-down? g)))
              (leap! g charge)
              (jump! g)))))

    ;; Sends the player off at 45 degrees, the way they face. The skill that took them up brings
    ;; them down unhurt, but what Fortify Jump adds is theirs to land.
    (define (leap! g charge)
      (let* ((tiles (leap-tiles g charge))
             (speed (sqrt (* 0.5 gravity tiles)))
             (cost (+ jump-fatigue (* leap-tile-fatigue tiles))))
        (%leap-set! g (max 0.0 (- (/ tiles 4) (fortify-height g))))
        (rise! g (/ tiles 4))
        (%vx-set! g (* speed (cos (game-angle g))))
        (%vy-set! g (* speed (sin (game-angle g))))
        (spend-fatigue! (game-character g) cost)
        (exercise-and-tell! g 'acrobatics (exact (round (/ cost 4))))))

    ;; Multiplies the player's velocity, up to their sprinting speed.
    (define (hasten! g factor)
      (let* ((v (sqrt (+ (square (%vx g)) (square (%vy g)))))
             (k (if (> v 0) (max 1.0 (min factor (/ (* sprint-speed (game-walk-speed g)) v))) 1.0)))
        (%vx-set! g (* k (%vx g)))
        (%vy-set! g (* k (%vy g)))))

    ;; Falls for h seconds, onto whatever is under the player now.
    (define (fall! g h)
      (let ((under (floor-z g))
            (z (+ (game-vault-z g) (* h (- (%vault-vz g) (* 0.5 gravity h)))))
            (vz (- (%vault-vz g) (* gravity h))))
        (cond
          ((<= z under)
           (let ((height (- (+ (game-vault-z g) (/ (square (%vault-vz g)) (* 2 gravity))) under)))
             (%vault-z-set! g under)
             (%vault-vz-set! g 0.0)
             (land! g height)
             (%leap-set! g #f)))
          ((and (indoors? g) (> z ceiling-z))
           (%vault-z-set! g ceiling-z)
           (%vault-vz-set! g (min vz 0.0)))
          (else
           (%vault-z-set! g z)
           (%vault-vz-set! g vz)))))

    ;; Ends a fall of height tiles. No one is hurt by a jump of their own. A leap is as safe,
    ;; measured from where it began.
    (define (land! g height)
      (let* ((c (game-character g))
             (safe (+ 1.5 (* 0.025 (character-skill c 'acrobatics)) (or (%leap g) 0)))
             (damage (exact (round (* 12 (max 0.0 (- height safe)))))))
        (when (character-has-trait? c 'fragile-landing)
          (character-health-set! c (max 1 (- (character-health c) 3)))
          (say! g "Your knees protest the landing!"))
        (when (> damage 0)
          (hurt! c damage)
          (%hurt-set! g 0.3)
          (emit-cue! g 'hit)
          (say! g (string-append "You land hard for " (number->string damage) ".")))))

    (define walk-ramp 0.12)   ; seconds from rest to full speed, and back
    (define stride-tiles 0.85) ; between footfalls
    (define discover-height 3) ; tiles above the ground past which the player only passes over

    (define sprint-speed 1.6)   ; times walking speed
    (define sneak-pace 0.5)     ; the same
    (define sprint-practice 2)  ; Athletics taught per tile, for each one walked
    (define sprint-noise 10)    ; tiles at which sprinting footfalls wake creatures, through walls

    ;; Speed as a fraction of the top walking speed; above 1 in a sprint.
    (define (game-pace g)
      (min sprint-speed (/ (sqrt (+ (square (%vx g)) (square (%vy g)))) (game-walk-speed g))))

    ;; How far through the current stride the player is, in [0, 1).
    (define (game-stride g) (/ (%step-acc g) stride-tiles))

    ;; Eases the velocity toward the direction asked for, in steps short enough to
    ;; stay out of walls and to take the same path at 30 and 60 frames per second.
    ;; A wall stops only the motion into it. In the air the velocity is kept, and
    ;; input only nudges it.
    (define (walk! g dt forward strafe)
      (unless (and (= forward 0) (= strafe 0) (= (%vx g) 0) (= (%vy g) 0) (not (airborne? g)))
        (let* ((walk (* (game-walk-speed g) (if (drawing-bow? g) draw-pace 1) (if (game-sneaking? g) sneak-pace 1)))
               (sprinting? (game-sprinting? g))
               (f (if (< forward 0) (* 0.6 forward) forward))
               (len (sqrt (+ (* f f) (* strafe strafe))))
               (a (game-angle g))
               (k (if (= len 0) 0.0 (/ 1 len)))
               (dir-x (* k (- (* f (cos a)) (* strafe (sin a)))))
               (dir-y (* k (+ (* f (sin a)) (* strafe (cos a)))))
               ;; In a leap, no step is longer than the player is wide.
               (stride (if (%leap g) (* 2 (sqrt (+ (square (%vx g)) (square (%vy g))))) 0))
               (steps (max 1 (exact (ceiling (- (* (max 60 stride) dt) 0.01)))))
               (h (/ dt steps))
               (practice 0.0)
               (dist 0.0))
          (do ((i 0 (+ i 1))) ((= i steps))
            (let* ((x (game-px g)) (y (game-py g)) (vx (%vx g)) (vy (%vy g))
                   (air? (airborne? g))
                   (leap? (%leap g))
                   (climbing? (and leap? (> (%vault-vz g) 0.0))) ; up a wall, and then over it
                   (keep? (and air? (= len 0)))
                   (fast? (and sprinting? (not air?) (sprint-step! g h)))
                   (top (cond (air? (max walk (sqrt (+ (square vx) (square vy)))))
                              (fast? (* sprint-speed walk))
                              (else walk)))
                   (goal-x (if keep? vx (* top dir-x)))
                   (goal-y (if keep? vy (* top dir-y)))
                   (gain (* h (cond (leap? leap-steer) (air? air-steer) (else (/ top walk-ramp)))))
                   (off (sqrt (+ (square (- goal-x vx)) (square (- goal-y vy)))))
                   (t (if (<= off gain) 1 (/ gain off)))
                   (nvx (if (= t 1) goal-x (+ vx (* t (- goal-x vx)))))
                   (nvy (if (= t 1) goal-y (+ vy (* t (- goal-y vy)))))
                   (dx (* 0.5 h (+ vx nvx)))
                   (dy (* 0.5 h (+ vy nvy)))
                   (p (move-with-collision (game-world g) x y dx dy (game-vault-z g)))
                   (moved (sqrt (+ (square (- (car p) x)) (square (- (cdr p) y))))))
              (%px-set! g (car p))
              (%py-set! g (cdr p))
              (when air? (fall! g h))
              (let ((landed? (and leap? (not (%leap g)))))
                (define (keep v moved? step)
                  (if (or landed? (not (or moved? climbing? (= step 0)))) 0.0 v))
                (%vx-set! g (keep nvx (not (= (car p) x)) dx))
                (%vy-set! g (keep nvy (not (= (cdr p) y)) dy)))
              (set! dist (+ dist moved))
              (set! practice (+ practice (if fast? (* sprint-practice moved) moved)))))
          (unless (or (%leap g) (> (- (game-vault-z g) (floor-z g)) discover-height))
            (explore! (game-world g) (game-px g) (game-py g) 3))
          (%walked-set! g (+ (%walked g) (if (%leap g) 0 practice)))
          (unless (airborne? g)
            (let ((next-acc (+ (%step-acc g) dist)))
              (if (>= next-acc stride-tiles)
                  (begin
                    (%step-acc-set! g (- next-acc (* stride-tiles (floor (/ next-acc stride-tiles)))))
                    (unless (game-sneaking? g) (emit-cue! g (if (indoors? g) 'step-stone 'step-ash)))
                    (when (game-sprinting? g) (wake-in-earshot! g sprint-noise)))
                  (%step-acc-set! g next-acc))))
          (when (>= (%walked g) 1)
            (%walked-set! g (- (%walked g) 1))
            (exercise-and-tell! g (if (creeping? g) 'sneak 'athletics) 1)))))

    ;; Pays for h seconds of sprinting. #f once out of breath.
    (define (sprint-step! g h)
      (let ((c (game-character g)))
        (and (eq? (%sprint g) 'held)
             (begin
               (spend-fatigue! c (* h (sprint-fatigue c)))
               (when (<= (character-fatigue c) 0) (%sprint-set! g 'winded))
               #t))))

    (define (wake-in-earshot! g radius)
      (for-each (lambda (cr)
                  (when (< (distance g (creature-x cr) (creature-y cr)) radius)
                    (creature-wake! cr)))
                (near-creatures g radius)))

    (define (update-projectiles! g dt)
      (%projectiles-set! g (filter (lambda (p) (fly-projectile! g p dt))
                                   (game-projectiles g))))

    ;; Leaves an arrow where it landed, to be picked up.
    (define (stick-arrow! g p x y z)
      (let ((it (arrow-item (game-world g) (cdr (vector-ref p 6)) x y z)))
        (when it (add-items! g (list it)))))

    (define arrow-survival 60) ; percent of arrows that hit and do not break

    ;; Flies one projectile for dt, in steps short enough that a slow frame cannot
    ;; carry it through its target or a wall, and that 30 and 60 frames per second
    ;; give the same path. Horrors' shots pass other horrors and strike only the
    ;; player. Only arrows drop, and only they pass over creatures: spells strike
    ;; whatever stands in their way. False once it has struck something. Past the active
    ;; creatures a spell is spent, and an arrow flies on but strikes only the ground.
    (define (fly-projectile! g p dt)
      (let* ((arrow? (eq? (projectile-kind p) 'arrow))
             (steps (max 1 (exact (ceiling (- (* 120 dt) 0.01)))))
             (h (/ dt steps))
             (step (* h (vector-ref p 5))))
        (let loop ((i 0))
          (or (= i steps)
              (let* ((x0 (projectile-x p)) (y0 (projectile-y p)) (z0 (projectile-z p))
                     (x (+ x0 (* step (vector-ref p 2))))
                     (y (+ y0 (* step (vector-ref p 3))))
                     (vz (vector-ref p 9))
                     (z (+ z0 (* h (- vz (if arrow? (* 0.5 gravity h) 0)))))
                     (victim (if (enemy-projectile? p)
                                 (and (< (distance g x y) 0.4)
                                      (< (abs (- z eye-height (game-vault-z g))) 0.8)
                                      'player)
                                 (let find ((cs (if (active? g x y) (combatants-near g x y 0.5) '())))
                                   (cond ((null? cs) #f)
                                         ((and (creature-alive? (car cs))
                                               (< (+ (square (- x (creature-x (car cs))))
                                                     (square (- y (creature-y (car cs)))))
                                                  0.2)
                                               (or (not arrow?) (<= z (creature-height (car cs)))))
                                          (car cs))
                                         (else (find (cdr cs))))))))
                (vector-set! p 0 x)
                (vector-set! p 1 y)
                (vector-set! p 8 z)
                (when arrow? (vector-set! p 9 (- vz (* gravity h))))
                (cond (victim (projectile-hit! g p victim) #f)
                      ((and (solid? (game-world g) x y)
                            (< z (ground-height (game-world g) x y)))
                       (when arrow? (stick-arrow! g p x0 y0 (max 0 z0)))
                       #f)
                      ((and arrow? (<= z 0)) (stick-arrow! g p x y 0) #f)
                      ((and arrow? (indoors? g) (>= z crypt-height)) (stick-arrow! g p x y crypt-height) #f)
                      ((not (or arrow? (active? g x y))) #f)
                      (else (loop (+ i 1)))))))))

    (define (projectile-hit! g p victim)
      (case (projectile-kind p)
        ((arrow)
         (let ((bow (car (vector-ref p 6))) (arrow (cdr (vector-ref p 6))))
           (let ((bit? (resolve-weapon-strike! g bow victim 'thrust (vector-ref p 7) arrow (vector-ref p 10))))
             (when (roll! (%rng g) arrow-survival)
               (if bit?
                   (creature-lodge! victim arrow)
                   (stick-arrow! g p (creature-x victim) (creature-y victim) 0))))))
        ((enemy-bile)
         (when (take-blow! g (vector-ref p 6)
                           (absorb-damage (rng-int! (%rng g) 4 8) (game-total-armor-rating g))
                           '(poison) "'s bile" "'s bile splashes you for ")
           (%bile-ticks-set! g (resist-damage (game-character g) 3 '(poison)))
           (%bile-timer-set! g 0.8)))
        ((gaze-orb) ; arcane and searing, so armor does not help
         (when (take-blow! g (vector-ref p 6) (rng-int! (%rng g) 4 8)
                           '(magic fire) "'s gaze" "'s gaze sears you for ")
           (tire-player! g 25)))
        (else
         (emit-cue! g 'hit)
         (for-each (lambda (eff) (damage-with-effect! g victim eff)) (vector-ref p 6)))))

    (define (living? who)
      (if (character? who) (alive? who) (creature-alive? who)))

    (define (enemy-projectile? p)
      (and (memq (projectile-kind p) '(enemy-bile gaze-orb)) #t))

    ;; Sends a horror's shot at where the player stands now.
    (define (launch-at-player! g cr kind speed)
      (let* ((d (max 0.001 (distance g (creature-x cr) (creature-y cr))))
             (dx (/ (- (game-px g) (creature-x cr)) d))
             (dy (/ (- (game-py g) (creature-y cr)) d)))
        (%projectiles-set! g (cons (vector (creature-x cr) (creature-y cr)
                                           dx dy kind speed cr 0.0 eye-height
                                           (* speed (/ (game-vault-z g) d)))
                                   (game-projectiles g)))))

    ;; Damage left after the traits of who, a character or a creature; kinds as in
    ;; resist-damage. 0 when hollow ribs drink the spell, which feeds a player's magicka,
    ;; or when a blow slides off slick skin.
    (define (ward-damage! g who damage kinds)
      (let ((left (resist-damage (traits-of g who) damage kinds))
            (player? (character? who)))
        (define (escapes? kind trait chance)
          (and (memq kind kinds) (trait? g who trait) (roll! (%rng g) chance)
               (begin (unless player? (provoke! g who)) #t)))
        (cond ((escapes? 'magic 'spell-absorption absorb-chance)
               (when player?
                 (character-magicka-set! who (min (max-magicka who) (+ (character-magicka who) left))))
               (emit-cue! g 'cast)
               (say! g (if player?
                           "Your hollow ribs drink the spell!"
                           (string-append (creature-name who) "'s hollow ribs drink the spell!")))
               0)
              ((escapes? 'blow 'slick-skin slick-chance)
               (say! g (string-append "The blow slides off "
                                      (if player? "your" (string-append (creature-name who) "'s"))
                                      " slick skin."))
               0)
              (else left))))

    ;; Fire that a blow from hot hands adds, after its target's traits.
    (define (scald g from to)
      (if (trait? g from 'hot-hands)
          (resist-damage (traits-of g to) ember-damage '(fire))
          0))

    ;; Hurts whoever has just struck someone quilled with a hand weapon.
    (define (prick! g struck striker)
      (when (trait? g struck 'quills)
        (if (character? striker)
            (begin
              (hurt! striker quill-damage)
              (%hurt-set! g 0.3)
              (say! g (string-append (creature-name struck) "'s quills prick you for "
                                     (number->string quill-damage) ".")))
            (strike-extra! g striker quill-damage "is pricked by quills" #f))))

    ;; What traits do to people as time passes: wounds knit, and breath comes faster or slower.
    (define (tend-people! g dt)
      (define (knits seconds) (floor (* knit-rate seconds)))
      (let* ((now (* 3600 (/ (game-hours g) timescale)))
             (knit (exact (- (knits now) (knits (- now dt))))))
        (for-each
          (lambda (p)
            (let ((b (person-body p)) (traits (species-traits (person-id p))))
              (when (and (> knit 0) (memq 'slow-regen traits)) (creature-heal! b knit))
              (creature-rest! b (* dt creature-breath (- (breath-mult g traits) 1)))))
          (filter person-alive? (near-people g active-radius)))))

    ;; Deals an enemy's blow, which traits may lessen or absorb and a raised guard
    ;; may turn. kinds is as in resist-damage; blocked and landed follow the
    ;; creature's name in the message. #t if it landed.
    (define (take-blow! g cr raw kinds blocked landed)
      (let* ((c (game-character g))
             (damage (ward-damage! g c raw kinds)))
        (cond
          ((= damage 0) #f)
          ((and (game-blocking? g)
                (> (character-fatigue c) 0)
                (roll! (%rng g) (game-block-chance g)))
           (let ((reduced (exact (floor (* damage 0.25)))))
             (%block-time-set! g 0.25)
             (spend-fatigue! c 4)
             (emit-cue! g 'block)
             (callout! g 'block "BLOCK")
             (when (> reduced 0) (hurt! c reduced))
             (let ((shield (game-worn-item g 'shield))) (when shield (wear-gear! g shield 1)))
             (exercise-and-tell! g 'block 6)
             (say! g (string-append "You block " (the-name g cr) blocked
                                    "! (" (number->string reduced) " damage)"))
             #f))
          (else
           (hurt! c damage)
           (%hurt-set! g 0.3)
           (emit-cue! g 'hit)
           (say! g (string-append (the-name g cr "The") landed
                                  (number->string damage) "."))
           (exercise-and-tell! g 'armor 4)
           (tire-player! g damage)
           (when (alive? c)
             (for-each (lambda (fired) (strike-extra! g cr (resist-damage (traits-of g cr) (cadr fired) '(magic fire)) "is burned" #f))
                       (struck-armor! g cr kinds)))
           #t))))

    (define player-down-seconds 1.2)

    ;; Tires the player with a blow, which fells them if it leaves them no fatigue.
    (define (tire-player! g amount)
      (let ((c (game-character g)))
        (spend-fatigue! c (* (blow-mult g c) amount))
        (when (and (<= (character-fatigue c) 0) (not (trait? g c 'rooted)) (alive? c) (not (game-down? g)))
          (%down-set! g player-down-seconds)
          (%charging-set! g #f)
          (%charge-set! g 0.0)
          (%leap-held-set! g #f)
          (%strike-set! g #f)
          (%queued-attack-set! g #f)
          (game-set-block! g #f)
          (emit-cue! g 'knockdown)
          (say! g "You are knocked off your feet!"))))

    ;; The player gets up with a little wind back, so one fall does not lead to another.
    (define (update-down! g dt)
      (when (game-down? g)
        (%down-set! g (max 0.0 (- (game-down-time g) dt)))
        (unless (game-down? g)
          (let ((c (game-character g)))
            (character-fatigue-set! c (max (character-fatigue c) (* 1/4 (max-fatigue c))))))))

    (define (in-lava? g)
      (and (= tile:lava (tile-at (game-world g) (game-px g) (game-py g))) (<= (game-vault-z g) 0)))

    ;; Burns from bile, and from lava, which goes on burning for a while after one steps out of it.
    (define (update-burns! g dt)
      (when (in-lava? g)
        (when (<= (%bile-ticks g) 0) (say! g "The lava burns you!"))
        (%bile-ticks-set! g (max 3 (%bile-ticks g))))
      (when (> (%bile-ticks g) 0)
        (let ((timer (- (%bile-timer g) dt)))
          (if (<= timer 0.0)
              (begin
                (hurt! (game-character g) (if (in-lava? g) (resist-damage (game-character g) 6 '(fire)) 1))
                (%hurt-set! g 0.3)
                (%bile-ticks-set! g (- (%bile-ticks g) 1))
                (%bile-timer-set! g (+ timer 0.8)))
              (%bile-timer-set! g timer)))))

    (define (resolve-creature-event! g cr)
      (case (creature-event cr)
        ((enemy-bile)
         (launch-at-player! g cr 'enemy-bile 5.0)
         (emit-cue! g 'maw-chomp)
         (say! g (string-append (the-name g cr "The") " spits caustic bile!")))
        ((gaze-orb)
         (launch-at-player! g cr 'gaze-orb 3.5)
         (emit-cue! g 'cast)
         (say! g (string-append (the-name g cr "The") " looses its gaze!")))
        ((hymn)
         (emit-cue! g 'stagger)
         (when (and (<= (distance g (creature-x cr) (creature-y cr)) hymn-radius)
                    (in-sight? g (creature-x cr) (creature-y cr) 0))
           (%shake-set! g 0.5)
           (when (take-blow! g cr (rng-int! (%rng g) 6 12)
                             '(magic) "'s hymn" "'s hymn rattles you for ")
             (push-player! g cr 1.2))))
        (else #f)))

    ;; Shoves the player away from a creature, in steps too short to cross a wall.
    (define (push-player! g cr amount)
      (let* ((d (max 0.001 (distance g (creature-x cr) (creature-y cr))))
             (dx (* 0.1 (/ (- (game-px g) (creature-x cr)) d)))
             (dy (* 0.1 (/ (- (game-py g) (creature-y cr)) d))))
        (do ((left (if (trait? g (game-character g) 'rooted) 0 (* (blow-mult g (game-character g)) amount))
                   (- left 0.1)))
            ((< left 0.05))
          (let ((p (move-with-collision (game-world g) (game-px g) (game-py g) dx dy (game-vault-z g))))
            (%px-set! g (car p))
            (%py-set! g (cdr p))))
        (explore! (game-world g) (game-px g) (game-py g) 3)))

    (define (update-dots! g dt)
      (%dots-set!
        g
        (filter
          (lambda (d)
            (let ((cr (vector-ref d 0))
                  (ticks (vector-ref d 1))
                  (interval (vector-ref d 2))
                  (timer (- (vector-ref d 3) dt))
                  (dmg (vector-ref d 4))
                  (label (vector-ref d 5)))
              (cond
                ((or (not (living? cr)) (<= ticks 0)) #f)
                ((and (creature? cr) (not (active? g (creature-x cr) (creature-y cr)))) #t)
                ((<= timer 0.0)
                 (if (eq? label 'mend)
                     (mend! g cr dmg)
                     (strike-extra! g cr dmg label))
                 (vector-set! d 1 (- ticks 1))
                 (vector-set! d 3 (+ timer interval))
                 (and (living? cr) (> (vector-ref d 1) 0)))
                (else
                 (vector-set! d 3 timer)
                 #t))))
          (%dots g))))

    ;; The nearest other living creature a frenzied one can reach: in sight within
    ;; six tiles, or close enough that a corner between them does not matter.
    (define (frenzy-target g cr)
      (let* ((x (creature-x cr)) (y (creature-y cr))
             (gap (lambda (o)
                    (sqrt (+ (square (- (creature-x o) x)) (square (- (creature-y o) y)))))))
        (nearest (filter (lambda (o)
                           (and (not (eq? o cr))
                                (creature-alive? o)
                                (let ((d (gap o)))
                                  (or (< d 1.4)
                                      (and (<= d 6.0)
                                           (line-of-sight? (game-world g) x y
                                                           (creature-x o) (creature-y o)))))))
                         (combatants-near g x y 6.0))
                 gap)))

    (define creature-gap 0.6)
    (define player-gap 0.5)

    ;; Eases waking creatures apart from one another, and off the player.
    ;; ponytail: checks every waking pair; use a grid if packs reach dozens.
    (define (space-creatures! g creatures dt)
      (define w (game-world g))
      (define step (* 3.0 dt))
      ;; Slides cr away from (x, y) by up to amount.
      (define (part! cr x y amount)
        (let* ((dx (- (creature-x cr) x)) (dy (- (creature-y cr) y))
               (d (sqrt (+ (* dx dx) (* dy dy)))))
          (if (< d 0.001)
              (creature-push! cr w amount 0)
              (creature-push! cr w (* amount (/ dx d)) (* amount (/ dy d))))))
      (let loop ((cs (filter (lambda (cr) (and (creature-alive? cr) (creature-aggro? cr)))
                             creatures)))
        (when (pair? cs)
          (let* ((a (car cs))
                 (near (- player-gap (distance g (creature-x a) (creature-y a)))))
            (for-each
              (lambda (b)
                (let* ((ax (creature-x a)) (ay (creature-y a))
                       (bx (creature-x b)) (by (creature-y b))
                       (short (- creature-gap (sqrt (+ (square (- ax bx)) (square (- ay by)))))))
                  (when (> short 0)
                    (part! a bx by (min step (/ short 2)))
                    (part! b (creature-x a) (creature-y a) (min step (/ short 2))))))
              (cdr cs))
            (when (> near 0)
              (part! a (game-px g) (game-py g) (min (* 2 step) near))))
          (loop (cdr cs)))))

    (define (angle-to cr x y)
      (atan (- y (creature-y cr)) (- x (creature-x cr))))

    ;; Creatures hunt what they see. People keep to themselves until attacked, and turn
    ;; to whatever they are fighting, or away from what they flee.
    (define (update-creatures! g creatures dt)
      (let* ((c (game-character g))
             (stealth-r (stealth-range g wake-range)))
        (for-each
          (lambda (cr)
            (let* ((person (body-owner g cr))
                   (prey (and (creature-frenzied? cr) (frenzy-target g cr)))
                   (fleeing? (and person
                                  (person-coward? person)
                                  (person-hostile? person)
                                  (not (creature-frenzied? cr))))
                   (hidden? (and (not (creature-aggro? cr))
                                 (or person
                                     (dozing? g cr)
                                     (and (< stealth-r wake-range)
                                          (> (distance g (creature-x cr) (creature-y cr)) stealth-r)))))
                   (lost? (and person
                               (> (distance g (creature-x cr) (creature-y cr))
                                  (game-notice-range g (person-id person)))))
                   (tx (cond (prey (creature-x prey)) ((or hidden? lost?) 9999.0) (else (game-px g))))
                   (ty (cond (prey (creature-y prey)) ((or hidden? lost?) 9999.0) (else (game-py g)))))
              (define singing? (eq? (creature-special cr) 'hymn))
              (when fleeing? (creature-scare! cr))
              (when (and person (person-hostile? person) (not lost?))
                (person-face! person (+ (angle-to cr tx ty) (if fleeing? pi 0))))
              (when (creature-update! cr (* dt (pace-mult g cr)) (game-world g) tx ty (if (or prey hidden?) 0.0 (game-vault-z g)))
                (cond
                  (prey
                   (emit-cue! g 'hit)
                   (let ((damage (ward-damage! g prey
                                               (rng-int! (%rng g) (creature-min-damage cr) (creature-max-damage cr))
                                               '(blow))))
                     (when (> damage 0)
                       (strike-extra! g prey (+ damage (scald g cr prey))
                                      (string-append "is mauled by " (the-name g cr)) #f)
                       (prick! g prey cr))))
                  ((roll! (%rng g) (defense-chance c (- (creature-attack cr) (dazzle g cr))))
                   (let ((damage (absorb-damage
                                   (rng-int! (%rng g) (creature-min-damage cr) (creature-max-damage cr))
                                   (game-total-armor-rating g))))
                     (if (take-blow! g cr (+ damage (scald g cr c)) '(blow) "'s blow" " hits you for ")
                         (prick! g c cr)
                         (creature-stagger! cr 0.35))))
                  (else
                   (emit-cue! g 'miss)
                   (say! g (string-append (the-name g cr "The") " misses you.")))))
              (when (and (not singing?) (eq? (creature-special cr) 'hymn))
                (say! g "A discordant hymn swells! Stagger the singer or fall back!"))
              (resolve-creature-event! g cr)))
          creatures)))))
