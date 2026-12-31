;; The mutable session record shared by the (ashmoor game*) libraries, with the accessors
;; and small helpers that more than one of them needs. Cartridges import (ashmoor game).
(define-library (ashmoor game_state)
  (export projectile-x projectile-y projectile-z projectile-kind draft-name %draft-name-set!
          draft-specialization %draft-specialization-set! draft-favored %draft-favored-set!
          draft-majors %draft-majors-set! draft-minors %draft-minors-set! draft-section
          %draft-section-set! draft-index %draft-index-set! game-state game-seed-input
          %seed-input-set! game-new-shifting? %new-shifting-set! game-class-index %class-index-set! game-race-index
          %race-index-set! game-birthsign-index %birthsign-index-set! game-chargen-column
          %chargen-column-set! game-seed %seed-set! %rng %rng-set! game-character
          %character-set! game-town game-dungeon game-world game-projectiles
          %projectiles-set! %arrow-choice %arrow-choice-set! flying-arrows %pitch game-set-pitch!
          game-px %px-set! game-py %py-set! game-angle %angle-set!
          game-quest-stage %stage-set! game-journal %journal-set! game-messages
          %messages-set! game-callouts %callouts-set! game-hours %hours-set! game-potions
          %potions-set! game-has-reliquary? %reliquary-set! game-kills %kills-set!
          game-swing-time %swing-set! %swing-length %swing-length-set! %strike %strike-set!
          %queued-attack %queued-attack-set! %vx %vx-set! %vy %vy-set! halt! %hit-pause %hit-pause-set!
          %sprint %sprint-set! game-sneaking? %sneaking-set! %stolen %stolen-set!
          %bounties %bounties-set! %assaulted %assaulted-set! %trespassed %trespassed-set! %chaser %chaser-set!
          game-down-time %down-set! game-down? %cooldown %cooldown-set! game-hurt-time %hurt-set!
          game-shake-time %shake-set! %bile-ticks %bile-ticks-set! %bile-timer
          %bile-timer-set! %walked %walked-set! game-show-map? %show-map-set!
          game-dialogue-npc %dialogue-npc-set! game-dialogue-index %dialogue-index-set!
          game-dialogue-text %dialogue-text-set! game-site-quest %site-quest-set!
          game-site-index %site-index-set! game-levelup-index %levelup-index-set!
          game-levelup-chosen %levelup-chosen-set! game-charging? %charging-set! game-charge
          %charge-set! game-blocking? %blocking-set! game-block-time %block-time-set!
          game-strike-kind %strike-kind-set! game-vault-z %vault-z-set! %leap-held %leap-held-set! %leap %leap-set! %vault-vz
          %vault-vz-set! game-vault-time %vault-time-set! game-detect-time %detect-time-set!
          game-veil-time %veil-time-set! game-murmur-time %murmur-time-set! game-spell-index
          %spell-index-set! game-mark %mark-set! game-inventory %inventory-set!
          game-factions %factions-set! game-weapon %weapon-set! game-weapons %weapons-set!
          %dots %dots-set! %last-forward %last-forward-set! %last-strafe %last-strafe-set!
          game-graft-tab %graft-tab-set! game-graft-row %graft-row-set!
          game-graft-base-index %graft-base-index-set! game-graft-hilt-index
          %graft-hilt-index-set! game-graft-edge-index %graft-edge-index-set!
          game-graft-catalyst-index %graft-catalyst-index-set! game-shop-index
          %shop-index-set! game-armor-shop-index %armor-shop-index-set! game-sell-index
          %sell-index-set! game-inv-tab %inv-tab-set! game-inv-index %inv-index-set!
          game-alchemy-row %alchemy-row-set! %alchemy-idx-1 %alchemy-idx-1-set!
          %alchemy-idx-2 %alchemy-idx-2-set! game-shield-time %shield-time-set!
          game-shield-bonus %shield-bonus-set! game-fortify-time %fortify-time-set!
          game-fortify-bonus %fortify-bonus-set! game-side-effect-time
          %side-effect-time-set! game-active-side-effect %active-side-effect-set! %regen-acc
          %regen-acc-set! game-location %location-set! game-crypt-depth %levels
          %levels-set! game-beckon-time %beckon-time-set! game-feather-time
          %feather-time-set! game-trap-status %trap-status-set! game-trap-status-time
          %trap-status-time-set! %trap-scan-cd %trap-scan-cd-set! %step-acc %step-acc-set!
          %audio-cues %audio-cues-set! %custom-spells %custom-spells-set! game-swift-time
          %swift-time-set! %buff-mags %buff-mags-set! game-spellmake-name
          %spellmake-name-set! game-spellmake-effects %spellmake-effects-set!
          game-spellmake-row %spellmake-row-set! game-spellmake-field %spellmake-field-set!
          game-spellmake-note %spellmake-note-set! %class-draft %blessed-at %blessed-at-set!
          game-list-top %list-top-set! game-site-picked? %site-picked-set!
          %levels %levels-set! game-shifting? %shifting-set! game-topics %topics-set! game-transcript %transcript-set!
          game-transcript-top %transcript-top-set! %likings %likings-set! %standings %standings-set! %muttered %muttered-set!
          %mutter-wait %mutter-wait-set! %found %found-set! game-reading %reading-set! %read %read-set! %routine-at %routine-at-set! forget-places!
          game-enchant-row %enchant-row-set! %enchant-item %enchant-item-set! %enchant-effect %enchant-effect-set! %enchant-soul %enchant-soul-set!
          %gathered %gathered-set! %supplies %supplies-set! %chests %chests-set! %offer %offer-set! make-starter-inventory
          make-game emit-cue! game-drain-audio-cues! game-organs game-brewed-potions
          game-spells game-active-spell game-select-spell! indoors? in-dungeon? current-level
          game-crypt-tier game-crypt-tier-name game-tier-hp-scale
          game-creature-effective-max-hp game-creatures creatures-near near-creatures
          settle-creatures! game-items items-near near-items add-items! remove-item!
          game-furniture game-locks
          game-traps game-secrets game-quest-sites set-state! say! callout-duration
          callout-text callout-kind callout-time callout! callout-damage! tick-callouts!
          clamp hours->clock game-everyone %everyone-set! game-people people-near near-people
          game-person service-provider enter-world! add-journal! set-stage!
          cycle step-in type-name title-words remove-eq exercise-and-tell! spend-fatigue!
          buff-mag)
  (import (scheme base) (scheme char) (scheme cxr) (ashmoor world) (ashmoor character)
          (ashmoor creature) (ashmoor dialogue) (ashmoor people) (ashmoor weapons) (ashmoor magic)
          (ashmoor alchemy) (ashmoor factions) (ashmoor grid) (ashmoor dungeon_interact)
          (ashmoor place) (ashmoor game_crypt))
  (begin
    (define (projectile-x p) (vector-ref p 0))
    (define (projectile-y p) (vector-ref p 1))
    (define (projectile-kind p) (vector-ref p 4))
    (define (projectile-z p) (vector-ref p 8))

    ;; The custom class being built; section is one of custom-sections.
    (define-record-type <class-draft>
      (make-class-draft name specialization favored majors minors section index)
      class-draft?
      (name draft-name %draft-name-set!)
      (specialization draft-specialization %draft-specialization-set!)
      (favored draft-favored %draft-favored-set!)
      (majors draft-majors %draft-majors-set!)
      (minors draft-minors %draft-minors-set!)
      (section draft-section %draft-section-set!)
      (index draft-index %draft-index-set!))

    ;; A DoT entry is a vector: #(creature ticks interval timer damage label).
    ;; With the label 'mend it heals instead, and may hold the player's character.
    (define-record-type <game>
      (%make-game state seed-input new-shifting? class-index race-index birthsign-index chargen-column
                  dialogue-npc charging? charge blocking? block-time strike-kind
                  vault-z vault-vz vault-time detect-time veil-time murmur-time
                  spell-index mark inventory factions weapon weapons dots
                  last-forward last-strafe
                  graft-tab graft-row graft-base-index graft-hilt-index
                  graft-edge-index graft-catalyst-index shop-index
                  armor-shop-index sell-index
                  inv-tab inv-index alchemy-row alchemy-idx-1 alchemy-idx-2
                  shield-time shield-bonus fortify-time fortify-bonus
                  side-effect-time active-side-effect
                  regen-acc
                  location levels shifting?
                  beckon-time feather-time
                  trap-status trap-status-time trap-scan-cd
                  step-acc audio-cues
                  custom-spells swift-time buff-mags class-draft blessed-at
                  list-top site-picked topics transcript transcript-top likings offer
                  arrow-choice pitch everyone people-index standings muttered mutter-wait
                  sneaking stolen leap-held leap bounties assaulted trespassed chaser found gathered supplies chests
                  reading read enchant-row enchant-item enchant-effect enchant-soul routine-at)
      game?
      (state game-state %state-set!)
      (seed-input game-seed-input %seed-input-set!)
      (new-shifting? game-new-shifting? %new-shifting-set!) ; whether the next new game is a shifting one
      (class-index game-class-index %class-index-set!)
      (race-index game-race-index %race-index-set!)
      (birthsign-index game-birthsign-index %birthsign-index-set!)
      (chargen-column game-chargen-column %chargen-column-set!)
      (seed game-seed %seed-set!)
      (rng %rng %rng-set!)
      (character game-character %character-set!)
      (world game-world %world-set!)
      (projectiles game-projectiles %projectiles-set!)
      (arrow-choice %arrow-choice %arrow-choice-set!) ; ID of the arrow picked to shoot, or #f
      (px game-px %px-set!)
      (py game-py %py-set!)
      (angle game-angle %angle-set!)
      (pitch %pitch game-set-pitch!) ; radians above level that the crosshair points
      (stage game-quest-stage %stage-set!)
      (journal game-journal %journal-set!) ; newest first: (hours . text)
      (messages game-messages %messages-set!) ; (text . seconds-left)
      (callouts game-callouts %callouts-set!) ; newest first
      (hours game-hours %hours-set!)
      (potions game-potions %potions-set!)
      (reliquary game-has-reliquary? %reliquary-set!)
      (kills game-kills %kills-set!)
      (swing game-swing-time %swing-set!) ; seconds left of the swing being drawn
      (swing-length %swing-length %swing-length-set!)
      (strike %strike %strike-set!) ; (weapon kind . charge) still to connect, or #f
      (vx %vx %vx-set!) ; walking velocity in tiles per second
      (vy %vy %vy-set!)
      (sprint %sprint %sprint-set!) ; held, winded until Shift is let go, or #f
      (hit-pause %hit-pause %hit-pause-set!) ; seconds that creatures and the swing stay frozen
      (down game-down-time %down-set!) ; seconds left on the ground
      (queued-attack %queued-attack %queued-attack-set!) ; held, tapped, or #f
      (cooldown %cooldown %cooldown-set!)
      (hurt game-hurt-time %hurt-set!)
      (shake game-shake-time %shake-set!) ; seconds left of a hymn rattling the view
      (bile-ticks %bile-ticks %bile-ticks-set!) ; burns left from enemy bile
      (bile-timer %bile-timer %bile-timer-set!)
      (walked %walked %walked-set!)
      (show-map game-show-map? %show-map-set!)
      (dialogue-npc game-dialogue-npc %dialogue-npc-set!)
      (dialogue-index game-dialogue-index %dialogue-index-set!)
      (dialogue-text game-dialogue-text %dialogue-text-set!)
      (site-quest game-site-quest %site-quest-set!)
      (site-index game-site-index %site-index-set!)
      (levelup-index game-levelup-index %levelup-index-set!)
      (levelup-chosen game-levelup-chosen %levelup-chosen-set!)
      (charging? game-charging? %charging-set!)
      (charge game-charge %charge-set!)
      (blocking? game-blocking? %blocking-set!)
      (block-time game-block-time %block-time-set!)
      (strike-kind game-strike-kind %strike-kind-set!)
      (vault-z game-vault-z %vault-z-set!) ; how high the player's feet are, in tiles above the ground
      (vault-vz %vault-vz %vault-vz-set!)
      (leap-held %leap-held %leap-held-set!) ; seconds that a leap has been charging, or #f
      (leap %leap %leap-set!) ; how far the player can fall unhurt from the leap they are in, or #f
      (vault-time game-vault-time %vault-time-set!)
      (detect-time game-detect-time %detect-time-set!)
      (veil-time game-veil-time %veil-time-set!)
      (murmur-time game-murmur-time %murmur-time-set!)
      (spell-index game-spell-index %spell-index-set!)
      (mark game-mark %mark-set!) ; #(location x y angle), or #f
      (inventory game-inventory %inventory-set!)
      (factions game-factions %factions-set!)
      (weapon game-weapon %weapon-set!)
      (weapons game-weapons %weapons-set!)
      (dots %dots %dots-set!)
      (last-forward %last-forward %last-forward-set!)
      (last-strafe %last-strafe %last-strafe-set!)
      (graft-tab game-graft-tab %graft-tab-set!)
      (graft-row game-graft-row %graft-row-set!)
      (graft-base-index game-graft-base-index %graft-base-index-set!)
      (graft-hilt-index game-graft-hilt-index %graft-hilt-index-set!)
      (graft-edge-index game-graft-edge-index %graft-edge-index-set!)
      (graft-catalyst-index game-graft-catalyst-index %graft-catalyst-index-set!)
      (shop-index game-shop-index %shop-index-set!)
      (armor-shop-index game-armor-shop-index %armor-shop-index-set!)
      (sell-index game-sell-index %sell-index-set!)
      (inv-tab game-inv-tab %inv-tab-set!)
      (inv-index game-inv-index %inv-index-set!)
      (alchemy-row game-alchemy-row %alchemy-row-set!)
      (alchemy-idx-1 %alchemy-idx-1 %alchemy-idx-1-set!)
      (alchemy-idx-2 %alchemy-idx-2 %alchemy-idx-2-set!)
      (shield-time game-shield-time %shield-time-set!)
      (shield-bonus game-shield-bonus %shield-bonus-set!)
      (fortify-time game-fortify-time %fortify-time-set!)
      (fortify-bonus game-fortify-bonus %fortify-bonus-set!)
      (side-effect-time game-side-effect-time %side-effect-time-set!)
      (active-side-effect game-active-side-effect %active-side-effect-set!)
      (regen-acc %regen-acc %regen-acc-set!)
      (location game-location %location-set!) ; (place-id . depth), see (ashmoor place)
      (levels %levels %levels-set!) ; built so far: ((location . level) ...)
      (shifting? game-shifting? %shifting-set!) ; dungeons are generated from the seed, not loaded
      (beckon-time game-beckon-time %beckon-time-set!)
      (feather-time game-feather-time %feather-time-set!)
      (trap-status game-trap-status %trap-status-set!)
      (trap-status-time game-trap-status-time %trap-status-time-set!)
      (trap-scan-cd %trap-scan-cd %trap-scan-cd-set!)
      (step-acc %step-acc %step-acc-set!)
      (audio-cues %audio-cues %audio-cues-set!)
      (custom-spells %custom-spells %custom-spells-set!)
      (swift-time game-swift-time %swift-time-set!) ; fortify-speed
      (buff-mags %buff-mags %buff-mags-set!)
      (spellmake-name game-spellmake-name %spellmake-name-set!)
      (spellmake-effects game-spellmake-effects %spellmake-effects-set!)
      (spellmake-row game-spellmake-row %spellmake-row-set!)
      (spellmake-field game-spellmake-field %spellmake-field-set!) ; effect magnitude duration range
      (spellmake-note game-spellmake-note %spellmake-note-set!)
      (class-draft %class-draft)
      (blessed-at %blessed-at %blessed-at-set!) ; hours at the last Hearth's Warmth, or #f
      (list-top game-list-top %list-top-set!) ; first row the wheel left on screen, or #f to follow the selection
      (site-picked game-site-picked? %site-picked-set!) ; a shrine choice was marked, so it can be confirmed
      (topics game-topics %topics-set!) ; topics heard of, newest first
      (transcript game-transcript %transcript-set!) ; this conversation's lines, oldest first; see link-lines
      (transcript-top game-transcript-top %transcript-top-set!) ; first line the wheel left on screen, or #f for the newest
      (likings %likings %likings-set!) ; what persuasion added to dispositions, as (npc . points)
      (offer %offer %offer-set!) ; marks offered for the item being traded, or #f for the asking price
      (everyone game-everyone %everyone-set!) ; people everywhere, dead or alive
      (people-index %people-index %people-index-set!) ; see people-grid
      (standings %standings %standings-set!) ; what each species makes of the player's deeds, as (species . points)
      (muttered %muttered %muttered-set!) ; IDs of people already overheard
      (mutter-wait %mutter-wait %mutter-wait-set!) ; seconds until someone else is
      (sneaking game-sneaking? %sneaking-set!)
      (stolen %stolen %stolen-set!) ; a (thing . owner) for each stolen thing carried
      (found %found %found-set!) ; entity IDs of the places outdoors the player has been to
      (supplies %supplies %supplies-set!) ; what was opened in guild halls, as ((location x y) . hours when)
      (chests %chests %chests-set!) ; the player's own chest with each guild, as (guild item ...); see (ashmoor game_guild)
      (gathered %gathered %gathered-set!) ; plants yet to grow back, as (entity ID . hours when taken)
      (bounties %bounties %bounties-set!) ; (settlement entity ID . marks), see (ashmoor game_law)
      (assaulted %assaulted %assaulted-set!) ; IDs of people whose assault in this fight was seen
      (trespassed %trespassed %trespassed-set!) ; (place ID . hours) of the last trespass seen, or #f
      (chaser %chaser %chaser-set!) ; ID of the guard coming for the player, or #f
      (reading game-reading %reading-set!) ; the open book
      (read %read %read-set!) ; IDs of the books that have taught what they can
      (enchant-row game-enchant-row %enchant-row-set!) ; of the enchanter's table, 0 to 2
      (enchant-item %enchant-item %enchant-item-set!) ; what each row is turned to, as a count of steps
      (enchant-effect %enchant-effect %enchant-effect-set!)
      (enchant-soul %enchant-soul %enchant-soul-set!)
      (routine-at %routine-at %routine-at-set!)) ; #(location hours) when people last went about their day, or #f

    (define (make-starter-inventory weapon)
      (let ((inv (make-inventory))
            (cuirass (find-armor 'moor-hide-cuirass)))
        (inv-add-weapon! inv weapon)
        (inv-equip! inv 'weapon weapon)
        (inv-add-item! inv cuirass)
        (inv-equip! inv cuirass)
        inv))

    (define (make-game)
      (%make-game 'title "" #f 0 0 0 0
                  'ilsa #f 0.0 #f 0.0 'chop
                  0.0 0.0 0.0 0.0 0.0 0.0
                  0 #f (make-starter-inventory starting-weapon) (make-faction-state)
                  starting-weapon (list starting-weapon) '()
                  0 0
                  'graft 0 0 0 0 0 0
                  0 0
                  'armor 0 0 0 0
                  0.0 0 0.0 0
                  0.0 #f
                  0.0
                  '(cinderfell . 0) '() #f
                  0.0 0.0
                  #f 0.0 0.0
                  0.0 '()
                  '() 0.0 '()
                  (make-class-draft "Oath-Stitcher" 'combat '() '() '() 'name 0) #f
                  #f #f '() '() #f '() #f
                  #f 0.0 '() #f '() '() 0.0
                  #f '() #f #f '() '() #f #f '() '() '() '()
                  #f '() 0 0 0 0 #f))

    (define (emit-cue! g cue)
      (%audio-cues-set! g (cons cue (%audio-cues g))))

    (define (game-drain-audio-cues! g)
      (let ((cues (reverse (%audio-cues g))))
        (%audio-cues-set! g '())
        cues))

    (define (game-organs g) (inv-organs (game-inventory g)))
    (define (game-brewed-potions g) (inv-potions (game-inventory g)))

    (define (game-spells g) (append magic-spells (%custom-spells g)))
    (define (game-active-spell g) (list-ref (game-spells g) (game-spell-index g)))

    (define (game-select-spell! g idx)
      (let ((n (length (game-spells g))))
        (when (and (>= idx 0) (< idx n))
          (%spell-index-set! g idx))))

    (define (game-crypt-depth g) (cdr (game-location g)))
    (define (indoors? g) (> (game-crypt-depth g) 0)) ; in a dungeon or an interior
    (define (in-dungeon? g) (eq? (place-kind (find-place (car (game-location g)))) 'dungeon))

    (define (current-level g)
      (let ((entry (assoc (game-location g) (%levels g))))
        (and entry (cdr entry))))

    (define (world-of g location)
      (let ((entry (assoc location (%levels g))))
        (and entry (level-world (cdr entry)))))

    (define (game-town g) (world-of g '(cinderfell . 0)))
    (define (game-dungeon g) (world-of g '(vel-aruun . 1)))

    (define (game-crypt-tier g)
      (and (in-dungeon? g)
           (tier-for-depth (location-danger (game-location g)))))

    (define (game-crypt-tier-name g)
      (and (in-dungeon? g) (level-name (game-location g))))

    (define (game-tier-hp-scale g)
      (let ((t (game-crypt-tier g)))
        (if t (tier-hp-scale t) 1.0)))

    (define (game-creature-effective-max-hp g cr)
      (exact (round (* (creature-max-hp cr) (game-tier-hp-scale g)))))

    (define (game-creatures g)
      (let ((lvl (current-level g)))
        (if lvl (level-creatures lvl) '())))

    (define (game-items g)
      (let ((lvl (current-level g)))
        (if lvl (level-items lvl) '())))

    ;; What is within radius of (x, y) on this level, with some a little beyond. Each frame
    ;; uses these, so that its cost does not grow with the map.
    (define (creatures-near g x y radius)
      (let ((lvl (current-level g)))
        (if lvl (grid-near (level-creature-grid lvl) x y radius) '())))

    (define (items-near g x y radius)
      (let ((lvl (current-level g)))
        (if lvl (grid-near (level-item-grid lvl) x y radius) '())))

    ;; The same around the player.
    (define (near-creatures g radius) (creatures-near g (game-px g) (game-py g) radius))
    (define (near-items g radius) (items-near g (game-px g) (game-py g) radius))

    ;; Call after creatures or people within radius of the player move.
    (define (settle-creatures! g radius)
      (let ((lvl (current-level g)))
        (when lvl
          (grid-settle! (level-creature-grid lvl) (game-px g) (game-py g) radius)
          (grid-settle! (people-grid g lvl) (game-px g) (game-py g) radius))))

    (define (add-items! g items)
      (for-each (lambda (it) (grid-add! (level-item-grid (current-level g)) it)) items))

    (define (remove-item! g it)
      (grid-remove! (level-item-grid (current-level g)) it))

    ;; The player's arrows in the air, as items on the ground below them.
    (define (flying-arrows g)
      (filter (lambda (it) it)
              (map (lambda (p)
                     (arrow-item (game-world g) (cdr (vector-ref p 6)) (projectile-x p) (projectile-y p) 0))
                   (filter (lambda (p) (eq? (projectile-kind p) 'arrow)) (game-projectiles g)))))

    (define (game-furniture g)
      (let ((lvl (current-level g)))
        (if lvl (level-furniture lvl) '())))

    (define (game-locks g)
      (let ((lvl (current-level g)))
        (if lvl (level-locks lvl) '())))

    (define (game-traps g)
      (let ((lvl (current-level g)))
        (if lvl (level-traps lvl) '())))

    (define (game-secrets g)
      (let ((lvl (current-level g)))
        (if lvl (level-secrets lvl) '())))

    ;; Sites on the current level whose quest is accepted but not yet decided.
    (define (game-quest-sites g)
      (let ((loc (game-location g)) (lvl (current-level g)) (fst (game-factions g)))
        (map (lambda (q)
               (let ((spot (cdr (assq (faction-quest-anchor q) (level-anchors lvl)))))
                 (make-quest-site (faction-quest-id q) (car spot) (cadr spot))))
             (filter (lambda (q)
                       (and (equal? (faction-quest-location q) loc)
                            (eq? (quest-state fst q) 'active)
                            (not (quest-choice fst q))))
                     faction-quests))))

    (define (clear-combat-holds! g)
      (%charging-set! g #f)
      (%charge-set! g 0.0)
      (%queued-attack-set! g #f)
      (%blocking-set! g #f)
      (%leap-held-set! g #f)
      (%sprint-set! g #f))

    (define (set-state! g new-state)
      (unless (eq? new-state 'explore)
        (clear-combat-holds! g))
      (%list-top-set! g #f)
      (%offer-set! g #f)
      (%state-set! g new-state))

    (define (say! g text)
      (%messages-set! g (cons (cons text 6.0) (game-messages g))))

    ;; Brief combat feedback floated by the reticle. A callout is a list
    ;; (text kind seconds-left); kind is damage, crit, dodge, block, stagger,
    ;; knockdown, or leech.
    (define callout-duration 0.75)
    (define callout-text car)
    (define callout-kind cadr)
    (define callout-time caddr)

    (define (callout! g kind text)
      (%callouts-set! g (cons (list text kind callout-duration) (game-callouts g))))

    (define (callout-damage! g damage)
      (callout! g 'damage (string-append (number->string damage) "!")))

    (define (tick-callouts! g dt)
      (%callouts-set! g (filter (lambda (c) (> (callout-time c) 0))
                                (map (lambda (c)
                                       (list (callout-text c) (callout-kind c)
                                             (- (callout-time c) dt)))
                                     (game-callouts g)))))

    (define (clamp v lo hi) (max lo (min hi v)))

    ;; "Day 2, 14:05"
    (define (hours->clock hours)
      (let* ((minutes (exact (floor (* 60 hours))))
             (day (+ 1 (quotient minutes 1440)))
             (hh (quotient (modulo minutes 1440) 60))
             (mm (modulo minutes 60)))
        (string-append "Day " (number->string day) ", "
                       (if (< hh 10) "0" "") (number->string hh) ":"
                       (if (< mm 10) "0" "") (number->string mm))))

    ;; People

    ;; Those where the player is, dead or alive.
    (define (game-people g)
      (filter (lambda (p) (equal? (person-location p) (game-location g))) (game-everyone g)))

    ;; The same people, by area. Made anew when the player changes levels, and when a run
    ;; begins or is loaded; people-index is #(level everyone grid), or #f.
    (define (people-grid g lvl)
      (let ((index (%people-index g)))
        (if (and index (eq? lvl (vector-ref index 0)) (eq? (game-everyone g) (vector-ref index 1)))
            (vector-ref index 2)
            (let* ((w (level-world lvl))
                   (grid (make-grid (world-w w) (world-h w)
                                    (lambda (p) (creature-x (person-body p)))
                                    (lambda (p) (creature-y (person-body p)))
                                    (game-people g))))
              (%people-index-set! g (vector lvl (game-everyone g) grid))
              grid))))

    ;; Call after someone goes to another place.
    (define (forget-places! g) (%people-index-set! g #f))

    ;; As creatures-near and near-creatures.
    (define (people-near g x y radius)
      (let ((lvl (current-level g)))
        (if lvl (grid-near (people-grid g lvl) x y radius) '())))

    (define (near-people g radius) (people-near g (game-px g) (game-py g) radius))

    (define (game-person g id)
      (let loop ((ps (game-everyone g)))
        (cond ((null? ps) #f)
              ((eq? (person-id (car ps)) id) (car ps))
              (else (loop (cdr ps))))))

    ;; Who the player is dealing with for a service: whoever they spoke to last, or the
    ;; first person in the table to offer it.
    (define (service-provider g service)
      (let loop ((ids (cons (game-dialogue-npc g) (people-ids))))
        (if (memq service (person-services (car ids)))
            (car ids)
            (loop (cdr ids)))))

    (define (game-down? g) (> (game-down-time g) 0.0))

    (define (halt! g)
      (%vx-set! g 0.0)
      (%vy-set! g 0.0)
      (%vault-z-set! g (footing (game-world g) (game-px g) (game-py g)))
      (%vault-vz-set! g 0.0)
      (%leap-held-set! g #f)
      (%leap-set! g #f))

    ;; A saved or marked spot can be wall if the crypt's layout has changed since;
    ;; the player lands at the stairs instead. Outdoors they stand on top of the wall.
    (define (enter-world! g w x y angle)
      (let ((stuck? (>= (ground-height w x y) 1e30)))
        (%world-set! g w)
        (%px-set! g (if stuck? (world-spawn-x w) x))
        (%py-set! g (if stuck? (world-spawn-y w) y))
        (%angle-set! g (if stuck? (world-spawn-angle w) angle))
        (%projectiles-set! g '())
        (halt! g)
        (%hit-pause-set! g 0.0)
        (%down-set! g 0.0)
        (%strike-set! g #f)
        (%queued-attack-set! g #f)
        (explore! w (game-px g) (game-py g) 3)))

    (define (add-journal! g text)
      (%journal-set! g (cons (cons (game-hours g) text) (game-journal g)))
      (say! g "Your journal has been updated."))

    (define (set-stage! g stage)
      (%stage-set! g stage)
      (add-journal! g (journal-text stage)))

    (define (cycle i delta n) (modulo (+ i delta) n))

    (define (step-in xs x delta)
      (let loop ((rest xs) (i 0))
        (if (eq? (car rest) x)
            (list-ref xs (cycle i delta (length xs)))
            (loop (cdr rest) (+ i 1)))))

    ;; The name with ch typed onto it, or unchanged if ch does not fit. Letters
    ;; that begin a word are capitalized, so names need no Shift key.
    (define (type-name name ch limit)
      (let* ((n (string-length name))
             (word-start? (or (= n 0) (memv (string-ref name (- n 1)) '(#\space #\-)))))
        (if (and (< n limit)
                 (or (char<=? #\a (char-downcase ch) #\z)
                     (char<=? #\0 ch #\9)
                     (memv ch '(#\- #\'))
                     (and (char=? ch #\space) (> n 0))))
            (string-append name (string (if word-start? (char-upcase ch) ch)))
            name)))

    (define (ascii-upcase ch)
      (if (and (char>=? ch #\a) (char<=? ch #\z))
          (integer->char (- (char->integer ch) 32))
          ch))

    (define (title-words sym)
      (let ((s (symbol->string sym)))
        (let loop ((i 0) (cap? #t) (acc '()))
          (if (= i (string-length s))
              (list->string (reverse acc))
              (let ((ch (string-ref s i)))
                (if (char=? ch #\-)
                    (loop (+ i 1) #t (cons #\space acc))
                    (loop (+ i 1) #f (cons (if cap? (ascii-upcase ch) ch) acc))))))))

    (define (remove-eq x xs)
      (cond ((null? xs) '())
            ((eq? x (car xs)) (cdr xs))
            (else (cons (car xs) (remove-eq x (cdr xs))))))

    (define (exercise-and-tell! g skill amount)
      (let ((c (game-character g)))
        (when (exercise! c skill amount)
          (say! g (string-append "Your " (skill-title skill) " skill increased to "
                                 (number->string (character-skill c skill)) "."))
          (when (= (character-level-progress c) 10)
            (say! g "You should rest and reflect on what you have learned.")))))

    (define (skill-title skill)
      (case skill
        ((blade) "Blade")
        ((armor) "Armor")
        ((athletics) "Athletics")
        ((destruction) "Destruction")
        ((restoration) "Restoration")
        ((short-blade) "Short Blade")
        ((blunt) "Blunt")
        ((spear) "Spear")
        ((marksman) "Marksman")
        ((block) "Block")
        ((acrobatics) "Acrobatics")
        ((alteration) "Alteration")
        ((illusion) "Illusion")
        ((mysticism) "Mysticism")
        ((alchemy) "Alchemy")
        ((mercantile) "Mercantile")
        ((grafting) "Grafting")
        ((sneak) "Sneak")
        (else "Skill")))

    (define (spend-fatigue! c amount)
      (character-fatigue-set! c (max 0 (- (character-fatigue c) amount))))

    ;; Buffs from spells. A buff is named by its timer getter; its magnitude lives
    ;; in buff-mags while the timer runs. Defaults apply to potion-granted buffs.

    (define buff-default-mags
      (list (cons game-detect-time 20) (cons game-veil-time 35)
            (cons game-beckon-time 12) (cons game-feather-time 30)
            (cons game-swift-time 0) (cons game-vault-time 40)))

    (define (buff-mag g timer)
      (cdr (or (assq timer (%buff-mags g)) (assq timer buff-default-mags))))))
