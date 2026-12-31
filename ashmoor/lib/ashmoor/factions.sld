;; Joinable factions, cross-faction reputation and disposition, Morrowind-style
;; rank advancement, Mercantile/Personality trading prices, branching multi-stage
;; quests, and rank/quest-gated keyword dialogue.
(define-library (ashmoor factions)
  (export faction-ids factions faction? find-faction
          faction-id faction-name faction-desc faction-npc-name
          faction-ranks faction-favored-skills faction-favored-attributes
          faction-reactions faction-reaction faction-rank-requirements
          make-faction-state faction-state?
          faction-member? join-faction! faction-rank faction-rank-name
          faction-rep adjust-rep! faction-disposition
          can-advance-rank? advance-rank!
          faction-title faction-standing active-rank rank-relation punish-member! amends-fee amends-left make-amends! restore-standing!
          duties find-duty duty-id duty-giver duty-guild duty-rank duty-kind duty-target duty-count duty-rep duty-gold
          duty-title duty-text duty-rest duty-state duty-progress accept-duty! count-duties! finish-duty! duty-code restore-duty!
          merchant-buy-price merchant-sell-price
          faction-quests quests-for-faction faction-quest? find-faction-quest
          faction-quest-id faction-quest-faction faction-quest-title
          faction-quest-desc faction-quest-min-rank faction-quest-choices
          faction-quest-location faction-quest-depth faction-quest-anchor faction-quest-scene faction-quest-directions
          faction-quest-outcome
          quest-outcome? quest-outcome-choice quest-outcome-rep-changes
          quest-outcome-gold quest-outcome-reward quest-outcome-journal
          quest-state quest-stage quest-choice quest-outcome quest-journal
          accept-faction-quest! choose-faction-quest! advance-faction-quest!
          faction-dialogue-topics faction-topic-response)
  (import (scheme base) (scheme cxr) (ashmoor character) (ashmoor place))
  (begin
    (define (clamp v lo hi) (max lo (min hi v)))

    (define (index-of x xs)
      (let loop ((i 0) (xs xs))
        (cond ((null? xs) (error "unknown identifier" x))
              ((eq? (car xs) x) i)
              (else (loop (+ i 1) (cdr xs))))))

    (define (assert-state st)
      (when (not (faction-state? st))
        (error "expected a faction-state record" st)))

    (define (assert-character char)
      (when (not (character? char))
        (error "expected a character record" char)))

    ;; Faction metadata

    (define-record-type <faction>
      (make-faction id name desc npc-name ranks favored-skills favored-attributes reactions)
      faction?
      (id faction-id)
      (name faction-name)
      (desc faction-desc)
      (npc-name faction-npc-name)
      (ranks faction-ranks)
      (favored-skills faction-favored-skills)
      (favored-attributes faction-favored-attributes)
      (reactions faction-reactions))

    (define faction-ids '(hearth-keepers graft-guild deep-watchers))

    (define factions
      (list
        (make-faction
          'hearth-keepers
          "The Hearth-Keepers"
          "Custodians of Cinderfell's ember-shrines and road-cairns, sworn to keep the moor warm and the dead asleep under stone."
          "Hearth-Warden Orla"
          '("Kindler" "Ember-Bearer" "Shrine-Warden" "Ash-Deacon" "Hearth-Archon")
          '(blade armor restoration blunt block athletics)
          '(strength endurance)
          '((hearth-keepers . 6) (graft-guild . -8) (deep-watchers . -2)))
        (make-faction
          'graft-guild
          "The Graft-Guild"
          "Barrow-barbers and flesh-artificers who harvest eldritch organs from the crypts and stitch living weapons from the spoil."
          "Chirurgeon Vex"
          '("Suture-Apprentice" "Vial-Runner" "Organ-Stitcher" "Chitin-Chirurgeon" "Prime Grafter")
          '(grafting alchemy short-blade mercantile restoration mysticism)
          '(intelligence agility)
          '((hearth-keepers . -6) (graft-guild . 6) (deep-watchers . 2)))
        (make-faction
          'deep-watchers
          "The Deep-Watchers"
          "Lantern-bearing crypt-cartographers and murmur-scholars who map the drowned barrows and keep vigil over what wakes below."
          "Lamplighter Soren"
          '("Tallow-Scout" "Lamplighter" "Barrow-Cartographer" "Veil-Keeper" "Abyss-Warden")
          '(illusion mysticism alteration spear marksman mercantile)
          '(willpower personality)
          '((hearth-keepers . 2) (graft-guild . 2) (deep-watchers . 6)))))

    (define (find-faction ref)
      (cond ((faction? ref) ref)
            ((symbol? ref)
             (let loop ((fs factions))
               (cond ((null? fs) (error "unknown faction" ref))
                     ((eq? (faction-id (car fs)) ref) (car fs))
                     (else (loop (cdr fs))))))
            (else (error "unknown faction" ref))))

    (define (faction-reaction observer target)
      (let* ((obs (find-faction observer))
             (tgt (find-faction target))
             (entry (assq (faction-id tgt) (faction-reactions obs))))
        (if entry (cdr entry) 0)))

    ;; Rank requirements (Morrowind-style: rep + favored attrs + top 2 favored skills)

    (define rank-requirements-table
      '((1 . ((rep . 0)  (attribute . 0)  (primary-skill . 0)  (secondary-skill . 0)))
        (2 . ((rep . 15) (attribute . 45) (primary-skill . 30) (secondary-skill . 15)))
        (3 . ((rep . 35) (attribute . 50) (primary-skill . 45) (secondary-skill . 25)))
        (4 . ((rep . 60) (attribute . 60) (primary-skill . 60) (secondary-skill . 35)))
        (5 . ((rep . 85) (attribute . 70) (primary-skill . 75) (secondary-skill . 50)))))

    (define (faction-rank-requirements rank)
      (when (not (and (exact-integer? rank) (<= 1 rank 5)))
        (error "faction rank must be an integer from 1 to 5" rank))
      (let ((entry (assv rank rank-requirements-table)))
        (list-copy (cdr entry))))

    ;; Branching multi-stage quests (3 per faction = 9 total)

    (define-record-type <quest-outcome>
      (make-quest-outcome choice rep-changes gold reward journal)
      quest-outcome?
      (choice quest-outcome-choice)
      (rep-changes quest-outcome-rep-changes)
      (gold quest-outcome-gold)
      (reward quest-outcome-reward)
      (journal quest-outcome-journal))

    (define-record-type <faction-quest>
      (make-faction-quest id faction title desc min-rank location anchor directions
                          stage10-journal stage20-journal
                          clue-topic-id clue-topic-title clue-topic-text
                          outcomes)
      faction-quest?
      (id faction-quest-id)
      (faction faction-quest-faction)
      (title faction-quest-title)
      (desc faction-quest-desc)
      (min-rank faction-quest-min-rank)
      (location %quest-location) ; the level where the quest is decided
      (anchor %quest-anchor)     ; and the named spot on it
      (directions %quest-directions) ; the way there from Cinderfell, as whoever gives it says it, or #f if it is in Vel Aruun
      (stage10-journal %quest-stage10-journal)
      (stage20-journal %quest-stage20-journal)
      (clue-topic-id %quest-clue-topic-id)
      (clue-topic-title %quest-clue-topic-title)
      (clue-topic-text %quest-clue-topic-text)
      (outcomes %quest-outcomes))

    (define faction-quests
      (list
        (make-faction-quest
          'cold-brazier
          'hearth-keepers
          "The Cold Brazier"
          "A wayside shrine brazier has gone dark beneath the east cairn; something wet and breathing has curled around the grate."
          1 '(vel-aruun . 1) 'shrine-1 #f
          "Hearth-Warden Orla sent me to the east cairn where the shrine brazier died. I am to find what snuffed the coal and decide its fate."
          "A bloated barrow-leech sleeps coiled around the cold brazier, pulsing faintly with swallowed hearth-heat. I can burn it out, spare it in the damp, or harvest its glowing gullet."
          'barrow-leech
          "barrow-leech"
          "Orla crosses two ash-stained fingers. 'If it drank the coal, cinder should purge it. Leave the beast alive and the cairn stays uneasy — or worse, let Vex's cutthroats butcher it.'"
          (list
            (make-quest-outcome
              'burn
              '((hearth-keepers . 20) (graft-guild . -5))
              80
              'blessed-tinderbox
              "I burned the barrow-leech from the east cairn and relit the brazier. Orla rewarded me with 80 marks and a blessed tinderbox, though the Graft-Guild scowled at the wasted specimen.")
            (make-quest-outcome
              'spare
              '((hearth-keepers . 10) (deep-watchers . 10))
              50
              'fen-charm
              "I coaxed the barrow-leech safely into the fen and coaxed the brazier back to a low glow. Orla grumbled but paid 50 marks, and Lamplighter Soren sent a fen-charm for the mercy.")
            (make-quest-outcome
              'harvest
              '((hearth-keepers . -10) (graft-guild . 20))
              110
              'ember-gullet
              "I carved the ember-gullet straight from the barrow-leech before relighting the stone. Orla condemned the desecration, while the Graft-Guild cheerfully paid 110 marks for the living organ.")))
        (make-faction-quest
          'unquiet-bell
          'hearth-keepers
          "The Unquiet Bell"
          "The sunken chapel bell south of Cinderfell tolls on its own at midnight, calling skeletons upright in their muddy trenches."
          2 '(vel-aruun . 2) 'shrine-1 #f
          "Hearth-Warden Orla bade me enter the sunken chapel and silence the bell that wakes the moor dead at midnight."
          "The bell's iron clapper has been replaced with a twitching bone-clapper humming in a choir-chord. I can melt it with shrine-fire, spare it muffled in hush-wax, or harvest its singing tendon."
          'bone-clapper
          "bone-clapper"
          "Orla's jaw tightens. 'A bone-clapper? Somebody stitched a dead saint's knuckle into bronze. Melt it to slag before the whole hill marches.'"
          (list
            (make-quest-outcome
              'burn
              '((hearth-keepers . 30) (deep-watchers . -10) (graft-guild . -10))
              160
              'warden-censer
              "I shattered and burned the bone-clapper in consecrated pitch. The bell fell silent, Orla granted me 160 marks and a warden censer, and both rival orders cursed the lost relic.")
            (make-quest-outcome
              'spare
              '((hearth-keepers . 15) (deep-watchers . 20))
              120
              'hush-wax-seal
              "I swaddled the humming bone-clapper in hush-wax rather than breaking it. The moor sleeps peacefully, Orla gave me 120 marks, and the Deep-Watchers rewarded the intact mystery.")
            (make-quest-outcome
              'harvest
              '((hearth-keepers . -20) (graft-guild . 25))
              200
              'chime-tendon
              "I sliced the resonant chime-tendon loose from the chapel bell. Orla denounced my sacrilege, yet the Graft-Guild paid 200 marks to bind the singing sinew to a blade.")))
        (make-faction-quest
          'gilded-maw
          'graft-guild
          "The Gilded Maw"
          "Chirurgeon Vex wants the jaw-gland of a gold-toothed stalker rumored to gnaw tombstones behind the ash-dike."
          1 '(vel-aruun . 1) 'shrine-2 #f
          "Chirurgeon Vex hired me to track the gilded stalker beyond the ash-dike and inspect the rumored gold-plated jaw-gland."
          "The gilded stalker lies cornered in a shallow crypt alcove, clicking golden molars like coins. I can harvest its gland, spare it after taking a shed fang, or burn its den to ash."
          'gilded-stalker
          "gilded stalker"
          "Vex taps a jar of amber brine. 'Mind the hinge-muscles! Cut cleanly behind the second tooth, or the gland sours like bad cheese.'"
          (list
            (make-quest-outcome
              'harvest
              '((graft-guild . 20) (hearth-keepers . -10))
              100
              'gilded-jaw-gland
              "I harvested the gilded stalker's jaw-gland intact for Vex's brining vat. He beamed, handed over 100 marks, and muttered that the Hearth-Keepers can keep crying about grave-robbery.")
            (make-quest-outcome
              'spare
              '((graft-guild . 5) (deep-watchers . 15))
              45
              'shed-chitin-vial
              "I spared the cornered stalker and gathered only shed chitin from its nest. Vex sniffed at the meager haul and paid 45 marks, while the Deep-Watchers admired the restraint.")
            (make-quest-outcome
              'burn
              '((graft-guild . -15) (hearth-keepers . 20))
              75
              'ash-brand-charm
              "I burned the gilded stalker's den to clean cinder instead of feeding Vex's table. Vex hissed at the ruined prize, and Orla slipped me 75 marks and an ash-brand charm.")))
        (make-faction-quest
          'living-hilt
          'graft-guild
          "The Living Hilt"
          "A dreaming lamprey nests inside a flooded cistern beneath Cinderfell; Vex claims its sucker-ring would make an unforgettable sword hilt."
          2 '(vel-aruun . 3) 'shrine-1 #f
          "Chirurgeon Vex sent me down into the flooded cistern to locate the dreaming lamprey and secure what he calls a living hilt."
          "The dreaming lamprey blinks sleepy pearl eyes around a rusted dagger, humming lullabies into the dark water. I can harvest its hilt-ring, spare the creature, or burn the cistern oil."
          'dreaming-lamprey
          "dreaming lamprey"
          "Vex wipes fog from his spectacles. 'A hilt that bites back when your grip slips — think of the craftsmanship! Keep the nerve-cord moist, friend.'"
          (list
            (make-quest-outcome
              'harvest
              '((graft-guild . 30) (hearth-keepers . -15) (deep-watchers . -5))
              220
              'lamprey-hilt-graft
              "I harvested the dreaming lamprey's living ring and delivered it pulsing to Vex. He paid 220 marks and prepared a terrifying new hilt, infuriating the Hearth-Keepers.")
            (make-quest-outcome
              'spare
              '((graft-guild . 10) (deep-watchers . 25))
              130
              'dream-lens
              "I left the dreaming lamprey curled in the cistern and sketched its lullaby ripples. Vex grumbled out 130 marks, while the Deep-Watchers prized the dream-lens I brought back.")
            (make-quest-outcome
              'burn
              '((graft-guild . -25) (hearth-keepers . 25))
              140
              'cinder-ward-ring
              "I purged the flooded cistern with burning oil, erasing the lamprey and its whispers. Vex vowed to remember the loss, while the Hearth-Keepers hailed me with 140 marks.")))
        (make-faction-quest
          'salt-lantern
          'deep-watchers
          "The Salt Lantern"
          "A pale lantern-moth queen has nested inside the north survey shaft, illuminating hidden runes with her wings."
          1 '(vel-aruun . 2) 'shrine-2 #f
          "Lamplighter Soren asked me to survey the north shaft where a lantern-moth queen lights forgotten barrow runes."
          "The moth queen clings to a salt-encrusted pillar, dusting pale runes across the ceiling with every wingbeat. I can spare and chart her, harvest her veil-membrane, or burn the nest."
          'moth-queen
          "lantern-moth queen"
          "Soren lowers his oil wick. 'Keep the flame hooded. Dead wings tell half the story; living wings still read the stone for us.'"
          (list
            (make-quest-outcome
              'spare
              '((deep-watchers . 20) (hearth-keepers . 5))
              85
              'salt-survey-map
              "I left the lantern-moth queen undisturbed and copied the glowing runes she revealed. Soren rewarded me with 85 marks and a salt survey map, and even Orla nodded at the clean work.")
            (make-quest-outcome
              'harvest
              '((deep-watchers . 5) (graft-guild . 20))
              125
              'moth-veil-membrane
              "I sheared the luminous veil-membrane from the moth queen's wings. Soren sighed over the dim shaft and gave me 125 marks total credit once the Graft-Guild bought the scrap.")
            (make-quest-outcome
              'burn
              '((deep-watchers . -10) (hearth-keepers . 15))
              70
              'pitch-lantern
              "I torched the moth nest and smoked the runes black. Soren mourned the lost readings, while the Hearth-Keepers praised my caution and pressed 70 marks into my palm.")))
        (make-faction-quest
          'drowned-choir
          'deep-watchers
          "The Drowned Choir"
          "Three levels down in the salt barrow, a black-glass obelisk hums like a choir warming up for a funeral that has not happened yet."
          2 '(vel-aruun . 3) 'shrine-2 #f
          "Lamplighter Soren entrusted me with the descent to the salt barrow's black-glass obelisk to record or end the Drowned Choir."
          "The black-glass obelisk vibrates beside a ring of damp brass pipes, whispering names nobody alive should know. I can spare and attune it, harvest its voice-organ, or burn it cracked."
          'tuning-obelisk
          "black-glass obelisk"
          "Soren presses two fingers to his temple. 'Do not answer the low note. Tune it gently, and the whole drowned crypt lays out its hallways in your ear.'"
          (list
            (make-quest-outcome
              'spare
              '((deep-watchers . 30) (hearth-keepers . 5) (graft-guild . 5))
              180
              'abyssal-tuning-fork
              "I spared the black-glass obelisk and coaxed its choir into a steady hush. Soren awarded 180 marks and an abyssal tuning fork, earning quiet respect from every order in Cinderfell.")
            (make-quest-outcome
              'harvest
              '((deep-watchers . -15) (graft-guild . 30))
              240
              'choir-larynx-organ
              "I pried the trembling choir-larynx organ from the obelisk's base. Soren barred me from the lectern, while the Graft-Guild paid a princely 240 marks for the humming throat.")
            (make-quest-outcome
              'burn
              '((deep-watchers . -20) (hearth-keepers . 30))
              170
              'cinder-sigil-mantle
              "I packed the black-glass obelisk with cinder-pitch and cracked it silent. Soren wept for the archive, while the Hearth-Keepers celebrated with 170 marks and a cinder-sigil mantle.")))
        ;; These lie across the moor, so finding the way is most of the work. directions_test checks each turn.
        (make-faction-quest
          'unlit-lamp
          'hearth-keepers
          "The Unlit Lamp"
          "One lamp in the drowned works past Nobody's Gate has gone out, and it was the one the drowned walked home by. Now they walk anywhere."
          1 '(drowned-lamps . 2) 'shrine-1
          "Leave Cinderfell by the east gate and stay on the road. It passes under The Broken Finger, then splits at a signpost. Take the south road, past The Ribs, and follow it around to Nobody's Gate. Leave the road there. The Drowned Lamps lie southeast of the Gate, across open ground, and the lamp you want is at depth 2."
          "The Hearth-Keepers sent me across the moor to find the lamp that went out in The Drowned Lamps, and to decide what becomes of it."
          "The lamp is not empty. Something small and pale has curled up in the oil to sleep, and it glows when I breathe on it. I can burn it for a wick, spare it and let it keep the light, or harvest the gland it shines with."
          'lamp-sleeper
          "sleeper in the lamp"
          "'It moved in when the oil went cold, then. Things do. The Keepers would light it and be done. I would ask whether it minds the dark.'"
          (list
            (make-quest-outcome
              'burn
              '((hearth-keepers . 20) (deep-watchers . -5))
              120
              'drowned-wick
              "I lit the sleeper in the lamp and it burned like any other wick. The drowned turned for home, and the Hearth-Keepers paid me 120 marks and gave me the wick that was left.")
            (make-quest-outcome
              'spare
              '((hearth-keepers . 10) (deep-watchers . 10))
              95
              'sleepers-oil
              "I left the sleeper its oil, and it kept the lamp lit out of courtesy. The Hearth-Keepers paid me 95 marks and did not ask why the light hums.")
            (make-quest-outcome
              'harvest
              '((hearth-keepers . -10) (graft-guild . 20))
              150
              'glow-gland
              "I cut the glowing gland from the sleeper in the lamp. The Hearth-Keepers had to hang a lantern there instead, and the Graft-Guild made my pay up to 150 marks.")))
        (make-faction-quest
          'cooling-heart
          'graft-guild
          "The Cooling Heart"
          "The miners of Anvil Delve dug into something with a pulse and left in a hurry. The Guild would like to know how large it is, and whether it is attached."
          1 '(anvil-delve . 2) 'shrine-1
          "Leave Cinderfell by the west gate. Where the road splits, at the signpost short of The Three Sisters, take the south road. Follow it until it turns east at another signpost, and there you leave it. Anvil Crag is the great rock to the southwest, and Anvil Delve is the door at its foot. What the miners found is at depth 2."
          "The Graft-Guild sent me to the bottom of Anvil Delve, where the miners struck something that beats, to see what it is and bring back what I can."
          "A heart as big as an anvil sits in the rock face, still warm, beating about once a minute. The seam runs into it like veins. I can harvest it, spare it and cover the hole, or burn it where it sits."
          'stone-heart
          "heart in the seam"
          "'Once a minute? Then it is asleep. Do not hurry it. Anything that size, you want to be holding the knife when it wakes, and not the lamp.'"
          (list
            (make-quest-outcome
              'harvest
              '((graft-guild . 20) (hearth-keepers . -10))
              150
              'stone-heart
              "I cut the heart out of the seam and carried it back across the moor, still beating. The Graft-Guild paid me 150 marks, gave me a piece to keep, and has asked everyone to walk softly near the crate.")
            (make-quest-outcome
              'spare
              '((graft-guild . 5) (deep-watchers . 15))
              90
              'warm-pebble
              "I packed the hole with rubble and left the heart to its slow business. The Graft-Guild paid me 90 marks for the measurements, and the Deep-Watchers copied them twice.")
            (make-quest-outcome
              'burn
              '((graft-guild . -15) (hearth-keepers . 20))
              110
              'heart-cinder
              "I burned the heart in its seam, and the whole crag sighed. The Graft-Guild counted out what it owed in silence, and the Hearth-Keepers made it up to 110 marks.")))
        (make-faction-quest
          'long-swallow
          'deep-watchers
          "The Long Swallow"
          "The Gullet has begun to swallow at night, one gulp each hour. Something down there is keeping time, and the Watchers want to know for whom."
          1 '(gullet . 2) 'shrine-2
          "Leave Cinderfell by the east gate and stay on the road, past The Broken Finger, to the signpost where it splits. Take the south road until bones as tall as houses stand up beside it. Those are The Ribs. Leave the road and walk between them. The Gullet opens on their east side, and the sound comes from depth 2."
          "The Deep-Watchers asked me to go down The Gullet, past The Ribs, and find what makes it swallow every hour."
          "A brass clock is lodged in the wall of the throat, and the flesh around it has learned to move with the ticks. It is an hour fast. I can spare it and set it right, harvest the muscle that keeps time, or burn the lot."
          'brass-clock
          "clock in the throat"
          "'A clock. Of course it is. We lost one down there the winter before last, on a string, to see how deep it went.'"
          (list
            (make-quest-outcome
              'spare
              '((deep-watchers . 20) (graft-guild . 5))
              110
              'borrowed-hour
              "I set the clock right and left it ticking in The Gullet. It swallows on the hour now, which the Deep-Watchers call progress. They paid me 110 marks and said I was owed an hour.")
            (make-quest-outcome
              'harvest
              '((deep-watchers . 5) (graft-guild . 20))
              150
              'timekeeping-muscle
              "I cut out the muscle that had learned to tell time. The Deep-Watchers took back their clock, the Graft-Guild took the muscle, and between them they paid me 150 marks.")
            (make-quest-outcome
              'burn
              '((deep-watchers . -10) (hearth-keepers . 15))
              100
              'stopped-clock
              "I burned the throat around the clock until both of them stopped. The Deep-Watchers wrote down the hour and would not look at me. The Hearth-Keepers made my pay up to 100 marks.")))))

    (define quest-ids (map faction-quest-id faction-quests))

    (define (find-faction-quest ref)
      (cond ((faction-quest? ref) ref)
            ((symbol? ref)
             (let loop ((qs faction-quests))
               (cond ((null? qs) (error "unknown faction quest" ref))
                     ((eq? (faction-quest-id (car qs)) ref) (car qs))
                     (else (loop (cdr qs))))))
            (else (error "unknown faction quest" ref))))

    (define (quests-for-faction ref)
      (let ((fid (faction-id (find-faction ref))))
        (let loop ((qs faction-quests) (acc '()))
          (cond ((null? qs) (reverse acc))
                ((eq? (faction-quest-faction (car qs)) fid)
                 (loop (cdr qs) (cons (car qs) acc)))
                (else (loop (cdr qs) acc))))))

    (define (faction-quest-location q-ref) (%quest-location (find-faction-quest q-ref)))
    (define (faction-quest-depth q-ref) (cdr (faction-quest-location q-ref)))
    (define (faction-quest-anchor q-ref) (%quest-anchor (find-faction-quest q-ref)))

    ;; The way there, in the words of whoever gives the quest. The journal keeps them, and the map shows nothing.
    (define (faction-quest-directions q-ref)
      (let ((q (find-faction-quest q-ref)))
        (or (%quest-directions q)
            (string-append "The trail leads to depth " (number->string (faction-quest-depth q)) " of "
                           (place-name (find-place (car (faction-quest-location q))))
                           ", through the door in the hill south of Cinderfell's shrine."))))

    ;; What the player finds at the quest's site, before choosing.
    (define (faction-quest-scene q-ref) (%quest-stage20-journal (find-faction-quest q-ref)))

    (define (faction-quest-choices q-ref)
      (map quest-outcome-choice (%quest-outcomes (find-faction-quest q-ref))))

    (define (faction-quest-outcome q-ref choice)
      (let loop ((os (%quest-outcomes (find-faction-quest q-ref))))
        (cond ((null? os) #f)
              ((eq? (quest-outcome-choice (car os)) choice) (car os))
              (else (loop (cdr os))))))

    ;; Mutable faction state

    (define-record-type <faction-state>
      (%make-faction-state ranks reps quest-stages quest-outcomes standings amends duty-codes)
      faction-state?
      (ranks %ranks)
      (reps %reps)
      (quest-stages %quest-stages)
      (quest-outcomes %quest-outcomes-vec)
      (standings %standings) ; good, suspended, or expelled
      (amends %amends)       ; how many times amends have been made
      (duty-codes %duty-codes %duty-codes-set!)) ; (duty ID . code); see duty-code

    (define (make-faction-state)
      (%make-faction-state
        (make-vector (length faction-ids) 0)
        (make-vector (length faction-ids) 0)
        (make-vector (length quest-ids) 0)
        (make-vector (length quest-ids) #f)
        (make-vector (length faction-ids) 'good)
        (make-vector (length faction-ids) 0)
        '()))

    (define (faction-index ref)
      (index-of (faction-id (find-faction ref)) faction-ids))

    (define (quest-index ref)
      (index-of (faction-quest-id (find-faction-quest ref)) quest-ids))

    (define (faction-rank st ref)
      (assert-state st)
      (vector-ref (%ranks st) (faction-index ref)))

    ;; Standing. A suspended or expelled member keeps their rank in name, to come back to.

    (define (faction-standing st ref) (vector-ref (%standings st) (faction-index ref)))

    ;; The rank that counts for anything: 0 outside good standing.
    (define (active-rank st ref)
      (if (eq? (faction-standing st ref) 'good) (faction-rank st ref) 0))

    ;; How the player stands to a member of this rank, or #f for no guild: outsider, suspended,
    ;; expelled, or below, level with, or above them.
    (define (rank-relation st ref their-rank)
      (and ref
           (let ((rank (faction-rank st ref)) (standing (faction-standing st ref)))
             (cond ((not (eq? standing 'good)) standing)
                   ((= rank 0) 'outsider)
                   ((< rank their-rank) 'below)
                   ((> rank their-rank) 'above)
                   (else 'level)))))

    ;; For the screen: the rank, or Outsider, with any trouble in front.
    (define (faction-title st ref)
      (let ((name (or (faction-rank-name st ref) "Outsider")))
        (case (faction-standing st ref)
          ((suspended) (string-append "Suspended " name))
          ((expelled) (string-append "Expelled " name))
          (else name))))

    ;; For a crime against the guild. The new standing, or #f if there is nothing left to take.
    (define (punish-member! st ref)
      (let ((i (faction-index ref)) (standing (faction-standing st ref)))
        (and (faction-member? st ref)
             (not (eq? standing 'expelled))
             (let ((next (if (eq? standing 'good) 'suspended 'expelled)))
               (vector-set! (%standings st) i next)
               next))))

    (define most-amends 2)
    (define (amends-left st ref) (- most-amends (vector-ref (%amends st) (faction-index ref))))

    ;; In marks.
    (define (amends-fee st ref)
      (* (if (eq? (faction-standing st ref) 'expelled) 150 50) (faction-rank st ref)))

    ;; good, or #f with nothing to amend or no chances left. The fee is up to the caller.
    (define (make-amends! st ref)
      (let ((i (faction-index ref)))
        (and (not (eq? (faction-standing st ref) 'good))
             (> (amends-left st ref) 0)
             (begin
               (vector-set! (%amends st) i (+ 1 (vector-ref (%amends st) i)))
               (vector-set! (%standings st) i 'good)
               'good))))

    ;; From a save.
    (define (restore-standing! st ref standing amends)
      (vector-set! (%standings st) (faction-index ref) standing)
      (vector-set! (%amends st) (faction-index ref) (min most-amends amends)))

    ;; Duties: work that comes round again, from the people of the guild halls.

    ;; giver is someone in (ashmoor people). A duty is to slay count of a creature, to bring count
    ;; of a thing (an organ or plant, or mending for potions), to visit a location, or to deliver
    ;; word to a member in a settlement.
    (define-record-type <duty>
      (make-duty id guild giver rank kind target count rep gold title text)
      duty?
      (id duty-id) (guild duty-guild) (giver duty-giver)
      (rank duty-rank) ; the lowest that is asked
      (kind duty-kind) (target duty-target) (count duty-count)
      (rep duty-rep) (gold duty-gold) (title duty-title) (text duty-text))

    (define duties
      (map (lambda (row) (apply make-duty row))
        '((rout-the-dead hearth-keepers orla 1 slay skeleton 3 8 60 "Rout the Dead"
           "Three of the restless dead are up again, in Vel Aruun or wherever you find them. Lay them down, and do it properly this time.")
          (heather-for-the-hearth hearth-keepers wick 1 bring ember-heather 3 5 20 "Heather for the Hearth"
           "The coals want ember-heather. Three sprigs from the open moor, dry, with the roots left in.")
          (mend-the-menders hearth-keepers wick 2 bring mending 2 6 60 "Mend the Menders"
           "The shelf is short two mending potions. Buy them or brew an excuse, but bring them here.")
          (word-to-orla hearth-keepers sorrel 1 deliver cinderfell 1 6 45 "Hushwick's Tally"
           "Take our count of the graves to the hall in Cinderfell. It is one more than last month, and nobody died.")
          (cold-flues hearth-keepers edda 3 visit (skarn-kiln . 1) 1 9 90 "Look at the Cold Flues"
           "Go down to the Cold Flues in Skarn Kiln and see whether they are still cold. Come back and say so.")
          (knuckles-by-the-bag graft-guild vex 1 bring rib-knuckle 2 6 45 "Knuckles by the Bag"
           "Two rib-knuckles, from rats or thralls. I do not mind which, and neither do they.")
          (moss-for-packing graft-guild nib 1 bring grave-moss 3 5 20 "Moss for Packing"
           "Grave-moss, three handfuls. It keeps a liver fresh for a week and quiet for two.")
          (fresh-maws graft-guild vex 3 slay gulp-hound 3 9 90 "Thin the Hounds"
           "Three gulp-hounds, felled. What you cut out of them is yours. I only want the howling to stop.")
          (stalkers-in-the-dunes graft-guild marl 2 slay chitin-stalker 2 8 80 "Stalkers in the Dunes"
           "Two chitin-stalkers have been at the drying racks. Kill two. They need not be the same two.")
          (a-jar-for-vex graft-guild pinch 1 deliver cinderfell 1 6 45 "A Jar for Vex"
           "Carry this jar to the hall in Cinderfell. Do not shake it, and if it speaks, do not agree to anything.")
          (count-the-catacombs deep-watchers soren 1 visit (vel-aruun . 2) 1 8 60 "Count the Catacombs"
           "Stand in the Whispering Catacombs, count the doors, and come back. Do not write the number down until you are out.")
          (lanterns-from-the-bog deep-watchers taper 1 bring bog-lantern 3 5 20 "Lanterns from the Bog"
           "Three bog-lanterns, picked while lit. We put them in the windows so that it knows we are awake.")
          (close-an-eye deep-watchers soren 3 slay ocular-sentinel 2 9 90 "Close an Eye"
           "Two ocular sentinels are watching us watch. Close them.")
          (sing-less deep-watchers hark 2 slay pale-choirist 2 8 80 "Fewer Voices"
           "The choir was two voices louder at the new moon. Make it two quieter.")
          (the-hushwick-chart deep-watchers mim 1 deliver cinderfell 1 6 45 "The Hushwick Chart"
           "Take this chart to the hall in Cinderfell, folded. If it has more rooms when you arrive, say so."))))

    (define (find-duty id)
      (let loop ((ds duties)) (and (pair? ds) (if (eq? (duty-id (car ds)) id) (car ds) (loop (cdr ds))))))

    (define duty-rest 72) ; hours from a report until the same duty comes round again

    ;; One whole number, for saves: 0 before anyone takes it, 1 and up for what is done so far
    ;; plus one, or 1000 plus the hour it was last reported.
    (define (duty-code st d) (let ((e (assq (duty-id d) (%duty-codes st)))) (if e (cdr e) 0)))
    (define (restore-duty! st d code)
      (%duty-codes-set! st (cons (cons (duty-id d) code)
                                 (let drop ((es (%duty-codes st)))
                                   (cond ((null? es) '()) ((eq? (caar es) (duty-id d)) (cdr es)) (else (cons (car es) (drop (cdr es)))))))))

    ;; open to take, active, done but not reported, or resting. What someone is to bring is done
    ;; when it is handed over, so that stays active.
    (define (duty-state st d hours)
      (let ((code (duty-code st d)))
        (cond ((= code 0) 'open)
              ((>= code 1000) (if (>= hours (+ (- code 1000) duty-rest)) 'open 'resting))
              ((and (> code (duty-count d)) (not (eq? (duty-kind d) 'bring))) 'done)
              (else 'active))))

    (define (duty-progress st d) (max 0 (- (modulo (duty-code st d) 1000) 1)))

    (define (accept-duty! st d hours)
      (and (>= (active-rank st (duty-guild d)) (duty-rank d))
           (eq? (duty-state st d hours) 'open)
           (begin (restore-duty! st d 1) #t)))

    ;; Counts a deed toward every active duty that asks for it. Returns those.
    (define (count-duties! st kind target)
      (let loop ((ds duties) (counted '()))
        (cond ((null? ds) (reverse counted))
              ((and (eq? (duty-kind (car ds)) kind) (equal? (duty-target (car ds)) target)
                    (<= 1 (duty-code st (car ds)) (duty-count (car ds))))
               (restore-duty! st (car ds) (+ 1 (duty-code st (car ds))))
               (loop (cdr ds) (cons (car ds) counted)))
              (else (loop (cdr ds) counted)))))

    ;; Reports one that is done, or whose things have just been handed over. The gold is up to the caller.
    (define (finish-duty! st d hours)
      (and (> (active-rank st (duty-guild d)) 0)
           (eq? (duty-state st d hours) (if (eq? (duty-kind d) 'bring) 'active 'done))
           (begin
             (restore-duty! st d (+ 1000 (exact (floor hours))))
             (adjust-rep! st (duty-guild d) (duty-rep d))
             #t)))

    (define (faction-member? st ref)
      (> (faction-rank st ref) 0))

    (define (join-faction! st ref)
      (assert-state st)
      (let ((i (faction-index ref)))
        (if (> (vector-ref (%ranks st) i) 0)
            #f
            (begin
              (vector-set! (%ranks st) i 1)
              #t))))

    (define (faction-rank-name st ref)
      (assert-state st)
      (let* ((f (find-faction ref))
             (r (vector-ref (%ranks st) (index-of (faction-id f) faction-ids))))
        (if (= r 0)
            #f
            (list-ref (faction-ranks f) (- r 1)))))

    (define (faction-rep st ref)
      (assert-state st)
      (vector-ref (%reps st) (faction-index ref)))

    (define (adjust-rep! st ref delta)
      (assert-state st)
      (when (not (exact-integer? delta))
        (error "reputation delta must be an exact integer" delta))
      (let* ((i (faction-index ref))
             (next (clamp (+ (vector-ref (%reps st) i) delta) -100 100)))
        (vector-set! (%reps st) i next)
        next))

    ;; ref is #f for someone outside every faction. liking is what this person in
    ;; particular adds.
    (define (faction-disposition st char ref . liking)
      (assert-state st)
      (assert-character char)
      (let* ((fid (and ref (faction-id (find-faction ref))))
             (rep-term (if fid (exact (floor (/ (faction-rep st fid) 2))) 0))
             (pers-term (exact (floor (/ (- (character-attribute char 'personality) 40) 2))))
             (matrix-term
               (let loop ((ids (if fid faction-ids '())) (sum 0))
                 (if (null? ids)
                     sum
                     (let ((gid (car ids)))
                       (loop (cdr ids)
                             (+ sum (* (faction-reaction fid gid)
                                       (active-rank st gid))))))))
             (standing-term (case (if fid (faction-standing st fid) 'good) ((suspended) -20) ((expelled) -40) (else 0))))
        (clamp (apply + 50 rep-term matrix-term pers-term standing-term liking) 0 100)))

    ;; Morrowind-style rank advancement

    (define (top-two-skills char skill-list)
      (let loop ((ss skill-list) (best1 0) (best2 0))
        (if (null? ss)
            (cons best1 best2)
            (let ((v (character-skill char (car ss))))
              (cond ((>= v best1) (loop (cdr ss) v best1))
                    ((> v best2) (loop (cdr ss) best1 v))
                    (else (loop (cdr ss) best1 best2)))))))

    (define (all-attrs-at-least? char attrs min-val)
      (let loop ((as attrs))
        (cond ((null? as) #t)
              ((>= (character-attribute char (car as)) min-val) (loop (cdr as)))
              (else #f))))

    (define (can-advance-rank? st char ref)
      (assert-state st)
      (assert-character char)
      (let* ((f (find-faction ref))
             (fid (faction-id f))
             (rank (active-rank st fid)))
        (if (or (= rank 0) (>= rank 5))
            #f
            (let* ((reqs (faction-rank-requirements (+ rank 1)))
                   (min-rep (cdr (assq 'rep reqs)))
                   (min-attr (cdr (assq 'attribute reqs)))
                   (min-primary (cdr (assq 'primary-skill reqs)))
                   (min-secondary (cdr (assq 'secondary-skill reqs)))
                   (top2 (top-two-skills char (faction-favored-skills f))))
              (and (>= (faction-rep st fid) min-rep)
                   (all-attrs-at-least? char (faction-favored-attributes f) min-attr)
                   (>= (car top2) min-primary)
                   (>= (cdr top2) min-secondary))))))

    (define (advance-rank! st char ref)
      (if (can-advance-rank? st char ref)
          (let* ((i (faction-index ref))
                 (next (+ (vector-ref (%ranks st) i) 1)))
            (vector-set! (%ranks st) i next)
            next)
          #f))

    ;; Mercantile & Personality trading prices

    (define (barter-score char st faction-ref liking)
      (assert-character char)
      (assert-state st)
      (let* ((pers (character-attribute char 'personality))
             (merc (character-skill char 'mercantile))
             (disp (apply faction-disposition st char faction-ref liking)))
        (/ (+ (* 50 merc) (* 25 pers) (* 25 disp)) 10000)))

    (define (validate-base-value base-value)
      (when (not (and (real? base-value) (> base-value 0)))
        (error "base item value must be a positive real number" base-value)))

    ;; A guild takes this much off for its own, per rank, but never sells below what a thing is worth.
    (define rank-discount 1/25)

    (define (merchant-buy-price base-value char st faction-ref . liking)
      (validate-base-value base-value)
      (let* ((score (barter-score char st faction-ref liking))
             (rank (if faction-ref (active-rank st faction-ref) 0))
             (buy-mult (max 1 (* (- 7/4 (* 7/10 score)) (- 1 (* rank-discount rank))))))
        (max 1 (exact (ceiling (* base-value buy-mult))))))

    (define (merchant-sell-price base-value char st faction-ref . liking)
      (validate-base-value base-value)
      (let* ((score (barter-score char st faction-ref liking))
             (buy-mult (- 7/4 (* 7/10 score)))
             (sell-mult (+ 1/4 (* 7/10 score)))
             (buy (max 1 (exact (ceiling (* base-value buy-mult))))))
        (max 1 (min buy (exact (floor (* base-value sell-mult)))))))

    ;; Quest state & progression

    (define (quest-stage st q-ref)
      (assert-state st)
      (vector-ref (%quest-stages st) (quest-index q-ref)))

    (define (quest-state st q-ref)
      (let ((stage (quest-stage st q-ref)))
        (cond ((= stage 0) 'unheard)
              ((= stage 30) 'completed)
              (else 'active))))

    ;; The choice made in the crypt but not yet reported, or #f.
    (define (quest-choice st q-ref)
      (let ((out (vector-ref (%quest-outcomes-vec st) (quest-index q-ref))))
        (and out (= (quest-stage st q-ref) 20) (quest-outcome-choice out))))

    (define (quest-outcome st q-ref)
      (assert-state st)
      (let ((i (quest-index q-ref)))
        (if (= (vector-ref (%quest-stages st) i) 30)
            (vector-ref (%quest-outcomes-vec st) i)
            #f)))

    (define (quest-journal st q-ref)
      (let* ((q (find-faction-quest q-ref))
             (stage (quest-stage st q)))
        (case stage
          ((10) (string-append (%quest-stage10-journal q) " I was told: \"" (faction-quest-directions q) "\""))
          ((20)
           (let ((choice (quest-choice st q)))
             (if choice
                 (string-append (%quest-stage20-journal q) " I chose to " (symbol->string choice)
                                " it, and must report back to "
                                (faction-name (find-faction (faction-quest-faction q))) ".")
                 (%quest-stage20-journal q))))
          ((30)
           (let ((out (quest-outcome st q)))
             (if out (quest-outcome-journal out) "")))
          (else ""))))

    (define (accept-faction-quest! st q-ref)
      (assert-state st)
      (let* ((q (find-faction-quest q-ref))
             (i (index-of (faction-quest-id q) quest-ids))
             (stage (vector-ref (%quest-stages st) i))
             (rank (active-rank st (faction-quest-faction q))))
        (if (and (= stage 0) (>= rank (faction-quest-min-rank q)))
            (begin
              (vector-set! (%quest-stages st) i 10)
              10)
            #f)))

    ;; Records the branch taken at the quest's site; rewards wait for the report.
    ;; Returns stage 20, or #f if the quest is not awaiting a choice.
    (define (choose-faction-quest! st q-ref choice)
      (assert-state st)
      (let ((i (quest-index q-ref))
            (out (faction-quest-outcome q-ref choice)))
        (unless out
          (error "invalid quest choice" q-ref choice))
        (if (and (memv (quest-stage st q-ref) '(10 20)) (not (quest-choice st q-ref)))
            (begin
              (vector-set! (%quest-stages st) i 20)
              (vector-set! (%quest-outcomes-vec st) i out)
              20)
            #f)))

    (define (advance-faction-quest! st q-ref . rest)
      (assert-state st)
      (let* ((q (find-faction-quest q-ref))
             (i (index-of (faction-quest-id q) quest-ids))
             (stage (vector-ref (%quest-stages st) i)))
        (cond
          ((or (= stage 0) (= stage 30)) #f)
          ((= stage 10)
           (cond ((or (null? rest) (and (null? (cdr rest)) (not (car rest))))
                  (vector-set! (%quest-stages st) i 20)
                  20)
                 (else (error "stage 10 does not accept a branching choice" q-ref rest))))
          ((= stage 20)
           (when (or (null? rest) (not (car rest)))
             (error "stage 20 requires a branching choice symbol" q-ref))
           (when (and (pair? (cdr rest)) (pair? (cddr rest)))
             (error "too many arguments to advance-faction-quest!" rest))
           (let* ((choice (car rest))
                  (opt-char (if (null? (cdr rest)) #f (cadr rest)))
                  (out (faction-quest-outcome q choice)))
             (when (not out)
               (error "invalid quest choice" (faction-quest-id q) choice))
             (when opt-char
               (assert-character opt-char))
             (for-each (lambda (rc)
                         (adjust-rep! st (car rc) (cdr rc)))
                       (quest-outcome-rep-changes out))
             (vector-set! (%quest-stages st) i 30)
             (vector-set! (%quest-outcomes-vec st) i out)
             (when opt-char
               (character-gold-set! opt-char
                                    (+ (character-gold opt-char)
                                       (quest-outcome-gold out))))
             out))
          (else (error "corrupt quest stage" q-ref stage)))))

    ;; Dialogue topics & responses

    (define (join-topic-title fid)
      (case fid
        ((hearth-keepers) "join the Hearth-Keepers")
        ((graft-guild) "join the Graft-Guild")
        ((deep-watchers) "join the Deep-Watchers")
        (else "join")))

    (define (lore-topic fid)
      (case fid
        ((hearth-keepers) '(shrine-rites . "shrine rites"))
        ((graft-guild) '(organ-trade . "organ trade"))
        ((deep-watchers) '(crypt-charts . "crypt charts"))
        (else #f)))

    (define (secret-topic fid)
      (case fid
        ((hearth-keepers) '(first-coal . "the first coal"))
        ((graft-guild) '(living-arms . "living arms"))
        ((deep-watchers) '(sunken-roots . "sunken roots"))
        (else #f)))

    (define (faction-dialogue-topics st ref)
      (assert-state st)
      (let* ((f (find-faction ref))
             (fid (faction-id f))
             (rank (active-rank st fid))
             (base (list (cons fid (faction-name f))))
             (mid
               (if (= rank 0)
                   (list (cons 'join (join-topic-title fid)))
                   (let* ((role (if (< rank 5)
                                    (cons 'advancement "advancement")
                                    (cons 'inner-circle "inner circle")))
                          (lore (if (>= rank 2) (list (lore-topic fid)) '()))
                          (secret (if (>= rank 4) (list (secret-topic fid)) '()))
                          (q-topics
                            (let loop ((qs (quests-for-faction fid)) (acc '()))
                              (if (null? qs)
                                  (reverse acc)
                                  (let* ((q (car qs))
                                         (qid (faction-quest-id q))
                                         (stge (quest-stage st qid)))
                                    (if (< rank (faction-quest-min-rank q))
                                        (loop (cdr qs) acc)
                                        (let ((with-q (cons (cons qid (faction-quest-title q)) acc)))
                                          (loop (cdr qs)
                                                (if (>= stge 20)
                                                    (cons (cons (%quest-clue-topic-id q)
                                                                (%quest-clue-topic-title q))
                                                          with-q)
                                                    with-q)))))))))
                     (append (list (cons 'duties "duties") role)
                             lore secret q-topics)))))
        (append base mid (list (cons 'rumors "moor rumors")))))

    ;; What a rank has earned, for the duties topic. (ashmoor game_guild) holds to it.
    (define (rank-privileges rank)
      (string-append
        "Your rank takes a little off every price of ours, and opens the members' floor and its supply chests"
        (if (>= rank 2) ", and a bed" ". The next gives you a bed there")
        (cond ((>= rank 4) ", a chest of your own, and the inner room.")
              ((= rank 3) ", and a chest of your own. The next opens the inner room.")
              ((= rank 2) ". The next gives you a chest of your own.")
              (else "."))))

    (define (find-quest-by-clue fid topic-id)
      (let loop ((qs (quests-for-faction fid)))
        (cond ((null? qs) #f)
              ((eq? (%quest-clue-topic-id (car qs)) topic-id) (car qs))
              (else (loop (cdr qs))))))

    (define (faction-topic-response st char ref topic-id . liking)
      (assert-state st)
      (assert-character char)
      (let* ((f (find-faction ref))
             (fid (faction-id f))
             (rank (active-rank st fid))
             (disp (apply faction-disposition st char fid liking))
             (npc (faction-npc-name f)))
        (cond
          ((eq? topic-id fid)
           (string-append
             (faction-desc f)
             (if (>= disp 65)
                 " You carry yourself like a friend to our cause."
                 (if (< disp 35)
                     " Keep your hands in sight while we speak."
                     ""))))
          ((eq? topic-id 'join)
           (if (= rank 0)
               (string-append npc " sizes you up. \"Speak the oath if you mean to carry our mark.\"")
               (string-append "You already walk among us as " (faction-rank-name st fid) ".")))
          ((eq? topic-id 'duties)
           (if (= rank 0)
               "Only sworn members bear our duties."
               (string-append "As " (faction-rank-name st fid)
                              ", you answer the call of " (faction-name f)
                              " across Cinderfell and the barrows beneath. Ask in our halls for work. "
                              (rank-privileges rank))))
          ((eq? topic-id 'advancement)
           (cond ((= rank 0) "Join first before asking for a higher seat.")
                 ((>= rank 5) "None stand higher within our order.")
                 ((can-advance-rank? st char fid)
                  (string-append "You have proven yourself ready for "
                                 (list-ref (faction-ranks f) rank) "."))
                 (else
                  (let ((reqs (faction-rank-requirements (+ rank 1))))
                    (string-append "To reach " (list-ref (faction-ranks f) rank)
                                   ", earn reputation " (number->string (cdr (assq 'rep reqs)))
                                   ", favored attributes " (number->string (cdr (assq 'attribute reqs)))
                                   ", and two favored skills at "
                                   (number->string (cdr (assq 'primary-skill reqs)))
                                   " and "
                                   (number->string (cdr (assq 'secondary-skill reqs)))
                                   ".")))))
          ((eq? topic-id 'inner-circle)
           (if (>= rank 5)
               (string-append "The inner circle hears you, " (faction-rank-name st fid)
                              ". Even the ash-winds yield to your decree.")
               "Only the highest seat speaks in the inner circle."))
          ((eq? topic-id 'rumors)
           (case fid
             ((hearth-keepers) "Folks swear Chirurgeon Vex buys teeth by the bucket while Lamplighter Soren sketches rooms that move overnight.")
             ((graft-guild) "A collector from the south road claims a barrow-rat swallowed a pocket watch and started keeping perfect hours.")
             ((deep-watchers) "Hear the dry humming under the well? Someone insists it is water; I insist water does not know harmony.")
             (else "")))
          ((and (lore-topic fid) (eq? topic-id (car (lore-topic fid))))
           (if (< rank 2)
               "Earn a second step before asking for our craft."
               (case fid
                 ((hearth-keepers) "Every shrine coal is lit from the hearth before it. Let the chain go cold, and old names start climbing back up the steps.")
                 ((graft-guild) "Rinse twice in brine, once in ash-vinegar, and never suture an organ while it is still humming in B-flat.")
                 ((deep-watchers) "Never draw a hallway only once. Check the door after you blink; salt barrows lie to impatient ink.")
                 (else ""))))
          ((and (secret-topic fid) (eq? topic-id (car (secret-topic fid))))
           (if (< rank 4)
               "That whisper is kept for our senior ranks."
               (case fid
                 ((hearth-keepers) "The first coal did not fall from the sky. Something under the volcano handed it over and asked us to keep it awake.")
                 ((graft-guild) "The finest living blade ever stitched learned to parley with its owner's elbow. It won three duels while he slept.")
                 ((deep-watchers) "All three barrows under Cinderfell share one cellar floor. We stopped counting doors after door forty-nine.")
                 (else ""))))
          ((let loop ((qs (quests-for-faction fid)))
             (and (pair? qs)
                  (if (eq? (faction-quest-id (car qs)) topic-id)
                      (car qs)
                      (loop (cdr qs)))))
           => (lambda (q)
                (let ((stge (quest-stage st q))
                      (out (quest-outcome st q)))
                  (cond ((< rank (faction-quest-min-rank q))
                         "That task is reserved for higher ranks.")
                        ((= stge 0) (faction-quest-desc q))
                        ((< stge 30) (quest-journal st q))
                        ((and (= stge 30) out)
                         (string-append
                           (case (quest-outcome-choice out)
                             ((burn) "You put it to the flame. ")
                             ((spare) "You stayed your hand and spared it. ")
                             ((harvest) "You took the organ for the knife. ")
                             (else ""))
                           (quest-outcome-journal out)))
                        (else "")))))
          ((find-quest-by-clue fid topic-id)
           => (lambda (q)
                (if (>= (quest-stage st q) 20)
                    (%quest-clue-topic-text q)
                    "")))
          (else ""))))))
