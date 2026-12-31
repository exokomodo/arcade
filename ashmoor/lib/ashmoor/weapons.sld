;; Organ-forged weapons, Morrowind-style directional damage profiles,
;; modular organ parts, grafting rules, and 16x24 ASCII pixel-art sprites.
(define-library (ashmoor weapons)
  (export weapon-skills living-traits
          organ-parts shop-weapons guild-weapons relics starting-weapon plain-weapon weapon-palette
          make-organ-part organ-part?
          organ-part-id organ-part-name organ-part-category organ-part-title organ-part-desc
          organ-part-chop-mod organ-part-slash-mod organ-part-thrust-mod
          organ-part-reach-mod organ-part-speed-mod organ-part-weight-mod
          organ-part-value organ-part-traits
          find-organ-part organ-parts-by-category
          make-weapon weapon? weapon-with weapon-wear weapon-enchant weapon-condition weapon-base-name
          weapon-id weapon-name weapon-skill
          weapon-chop-range weapon-slash-range weapon-thrust-range weapon-range
          weapon-reach weapon-speed weapon-weight weapon-value weapon-traits
          weapon-hilt-part weapon-edge-part weapon-catalyst-part
          weapon-has-trait? weapon-staff? weapon-bow? find-weapon
          graft-weapon weapon-sprite-rows)
  (import (scheme base) (ashmoor gear))
  (begin
    (define weapon-skills '(blade short-blade blunt spear marksman))
    (define living-traits '(leech bleed true-sight siphon caustic whisper))

    ;; Palette matching ashmoor/main.scm; '.' is transparent in sprite rows.
    (define weapon-palette
      '((#\k 20 16 14) (#\r 110 40 30) (#\R 150 60 40) (#\s 210 170 130) (#\h 70 50 40)
        (#\w 225 220 200) (#\g 160 155 140) (#\e 255 140 40) (#\b 110 85 60) (#\B 70 55 40)
        (#\p 220 140 140) (#\y 240 200 60) (#\Y 170 130 30) (#\o 255 120 30) (#\O 255 220 120)
        (#\c 90 200 140) (#\C 190 230 220) (#\m 140 140 150) (#\M 80 80 90) (#\v 50 40 60)
        (#\V 80 65 95) (#\G 150 255 170)))

    (define (filter keep? xs)
      (cond ((null? xs) '())
            ((keep? (car xs)) (cons (car xs) (filter keep? (cdr xs))))
            (else (filter keep? (cdr xs)))))

    (define (unique-syms . lists)
      (let loop ((ls lists) (acc '()))
        (if (null? ls)
            (reverse acc)
            (let inner ((xs (car ls)) (acc acc))
              (cond ((null? xs) (loop (cdr ls) acc))
                    ((memq (car xs) acc) (inner (cdr xs) acc))
                    (else (inner (cdr xs) (cons (car xs) acc))))))))

    (define (clamp v lo hi) (max lo (min hi v)))

    (define (add-range . rs)
      (let loop ((rs rs) (lo 0) (hi 0))
        (if (null? rs)
            (let ((nlo (max 1 lo)))
              (cons nlo (max nlo hi)))
            (loop (cdr rs) (+ lo (caar rs)) (+ hi (cdar rs))))))

    (define (sub-range base . mods)
      (let loop ((ms mods) (lo (car base)) (hi (cdr base)))
        (if (null? ms)
            (let ((nlo (max 1 lo)))
              (cons nlo (max nlo hi)))
            (loop (cdr ms) (- lo (caar ms)) (- hi (cdar ms))))))

    ;; Organ parts

    (define-record-type <organ-part>
      (make-organ-part id name category title desc
                       chop-mod slash-mod thrust-mod
                       reach-mod speed-mod weight-mod
                       value traits)
      organ-part?
      (id organ-part-id)
      (name organ-part-name)
      (category organ-part-category)
      (title organ-part-title)
      (desc organ-part-desc)
      (chop-mod organ-part-chop-mod)
      (slash-mod organ-part-slash-mod)
      (thrust-mod organ-part-thrust-mod)
      (reach-mod organ-part-reach-mod)
      (speed-mod organ-part-speed-mod)
      (weight-mod organ-part-weight-mod)
      (value organ-part-value)
      (traits organ-part-traits))

    (define organ-parts
      (list
        ;; Hilts
        (make-organ-part
          'gaping-maw "Gaping Maw" 'hilt "Gulp-Hilt"
          "An open toothed gullet whose jaws clamp around the tang, letting the blade jut wetly from its throat."
          '(2 . 4) '(1 . 2) '(1 . 3) 0.05 -0.05 1.5 55 '(leech))
        (make-organ-part
          'coiled-tendril "Coiled Tendril" 'hilt "Tendril-Grip"
          "A cold, prehensile tentacle that braids itself tight around the wielder's wrist."
          '(0 . 1) '(1 . 3) '(1 . 2) 0.15 0.15 -0.5 45 '(siphon))
        (make-organ-part
          'rib-knuckle "Rib-Knuckle" 'hilt "Rib-Knuckle"
          "Fused pale ribs forming a serrated basket guard that punishes careless parries."
          '(1 . 3) '(2 . 3) '(0 . 1) 0.0 0.05 0.5 35 '(bleed))
        (make-organ-part
          'brass-shrine "Brass Shrine-Hilt" 'hilt "Shrine-Hilt"
          "Honest Cinderfell brass wrapped in ash-cured leather; quiet and unliving."
          '(0 . 0) '(0 . 0) '(0 . 0) 0.0 0.0 0.0 12 '())
        ;; Edges
        (make-organ-part
          'serrated-mandible "Serrated Mandible" 'edge "Mandible"
          "A curved insectile jaw saw-toothed along the belly to tear on the draw."
          '(1 . 3) '(3 . 6) '(1 . 2) 0.1 0.05 1.0 60 '(bleed))
        (make-organ-part
          'rib-spine "Rib-Spine" 'edge "Rib-Spine"
          "A needle-tapered dorsal spine fluted to drive deep through mail and marrow."
          '(0 . 2) '(1 . 2) '(3 . 6) 0.25 0.1 0.5 55 '(bleed))
        (make-organ-part
          'chitin-shard "Chitin Shard" 'edge "Chitin"
          "Black iridescent carapace honed to an oily edge that sweats pale acid."
          '(2 . 5) '(2 . 4) '(2 . 3) 0.05 -0.05 1.5 65 '(caustic))
        (make-organ-part
          'ash-iron "Ash-Iron" 'edge "Ash-Iron"
          "Smelted from moor-bog iron and quenched in grey cinder; plain, reliable steel."
          '(0 . 0) '(0 . 0) '(0 . 0) 0.0 0.0 0.0 15 '())
        ;; Catalysts
        (make-organ-part
          'vitreous-eye "Vitreous Eye" 'catalyst "Ocular"
          "A cloudy abyssal eye wedged into the pommel that swivels toward hidden horrors."
          '(0 . 1) '(0 . 1) '(1 . 3) 0.05 0.1 0.2 70 '(true-sight))
        (make-organ-part
          'ichor-sac "Ichor Sac" 'catalyst "Ichor-Gland"
          "A pulsing bladder that weeps caustic emerald bile along the fuller on impact."
          '(1 . 3) '(1 . 3) '(1 . 2) 0.0 -0.05 0.8 65 '(caustic))
        (make-organ-part
          'whispering-tendril "Whispering Tendril" 'catalyst "Whispering"
          "Hair-fine cilia along the fuller that hum low prayers to unhinge mortal minds."
          '(0 . 1) '(1 . 2) '(0 . 2) 0.1 0.1 0.1 60 '(whisper))
        (make-organ-part
          'hollow-bell "Hollow Bell" 'catalyst "Bell-Crowned"
          "A tarnished choir-bell fused to the pommel whose dry chime drinks warmth and magicka."
          '(1 . 2) '(0 . 1) '(0 . 1) 0.0 -0.05 1.0 75 '(siphon whisper))
        (make-organ-part
          'none "None" 'catalyst ""
          "No grafted catalyst; empty socket."
          '(0 . 0) '(0 . 0) '(0 . 0) 0.0 0.0 0.0 0 '())))

    (define (find-organ-part id)
      (let loop ((ps organ-parts))
        (cond ((null? ps) #f)
              ((eq? (organ-part-id (car ps)) id) (car ps))
              (else (loop (cdr ps))))))

    (define (organ-parts-by-category category)
      (filter (lambda (p) (eq? (organ-part-category p) category)) organ-parts))

    (define mundane-parts '(brass-shrine ash-iron none))

    (define (eldritch-part? p)
      (not (memq (organ-part-id p) mundane-parts)))

    (define (resolve-part part expected-category default-id)
      (let ((p (cond ((not part) (find-organ-part default-id))
                     ((organ-part? part) part)
                     ((symbol? part) (find-organ-part part))
                     (else (error "invalid organ part" part)))))
        (unless p (error "unknown organ part" part))
        (unless (eq? (organ-part-category p) expected-category)
          (error "organ part has wrong category" (organ-part-id p) expected-category))
        p))

    ;; Weapons

    (define-record-type <weapon>
      (%make-weapon id name skill
                    chop-range slash-range thrust-range
                    reach speed weight value traits
                    hilt-part edge-part catalyst-part wear enchant)
      weapon?
      (id weapon-id)
      (name weapon-base-name)
      (skill weapon-skill)
      (chop-range weapon-chop-range)
      (slash-range weapon-slash-range)
      (thrust-range weapon-thrust-range)
      (reach weapon-reach)
      (speed weapon-speed)
      (weight weapon-weight)
      (value weapon-value)
      (traits weapon-traits)
      (hilt-part weapon-hilt-part)
      (edge-part weapon-edge-part)
      (catalyst-part weapon-catalyst-part)
      (wear weapon-wear)        ; hits since it was whole, up to weapon-durability
      (enchant weapon-enchant)) ; see (ashmoor gear)

    ;; A new weapon, whole and plain.
    (define (make-weapon id name skill chop slash thrust reach speed weight value traits hilt edge catalyst)
      (%make-weapon id name skill chop slash thrust reach speed weight value traits hilt edge catalyst 0 #f))

    ;; The same weapon in another condition. Weapons never change, since the catalogs share them.
    (define (weapon-with w wear enchant)
      (%make-weapon (weapon-id w) (weapon-base-name w) (weapon-skill w)
                    (weapon-chop-range w) (weapon-slash-range w) (weapon-thrust-range w)
                    (weapon-reach w) (weapon-speed w) (weapon-weight w) (weapon-value w) (weapon-traits w)
                    (weapon-hilt-part w) (weapon-edge-part w) (weapon-catalyst-part w) wear enchant))

    (define (weapon-name w) (enchanted-name (weapon-base-name w) (weapon-enchant w)))

    ;; What wear leaves of its damage, from 1/2 to 1.
    (define (weapon-condition w) (wear-factor (weapon-wear w) weapon-durability))

    (define (weapon-range w kind)
      (case kind
        ((chop) (weapon-chop-range w))
        ((slash) (weapon-slash-range w))
        ((thrust) (weapon-thrust-range w))
        (else (error "unknown strike kind" kind))))

    (define (weapon-has-trait? w trait)
      (and (memq trait (weapon-traits w)) #t))

    (define (weapon-bow? w) (eq? (weapon-skill w) 'marksman))

    ;; Staves share the blunt skill with maces, so the id tells them apart:
    ;; "staff:..." when grafted, "...-staff" when bought.
    (define (weapon-staff? w)
      (let* ((id (symbol->string (weapon-id w))) (n (string-length id)))
        (or (and (>= n 6) (string=? (substring id 0 6) "staff:"))
            (and (>= n 6) (string=? (substring id (- n 6) n) "-staff")))))

    (define starting-weapon
      (make-weapon 'ash-iron-longsword "Ash-Iron Longsword" 'blade
                   '(4 . 11) '(3 . 9) '(2 . 7)
                   1.5 1.0 8.0 35 '()
                   'brass-shrine 'ash-iron 'none))

    ;; An untreated weapon of the given skill, to start out with.
    (define (plain-weapon skill)
      (if (eq? skill 'blade)
          starting-weapon
          (graft-weapon (skill->base-key skill) #f #f #f)))

    (define shop-weapons
      (list
        starting-weapon
        (make-weapon 'whalers-bone-spear "Whaler's Bone Spear" 'spear
                     '(1 . 5) '(2 . 6) '(6 . 16)
                     2.25 1.05 7.5 90 '(bleed)
                     'brass-shrine 'rib-spine 'none)
        (make-weapon 'maw-hilt-dirk "Maw-Hilt Dirk" 'short-blade
                     '(4 . 8) '(3 . 8) '(4 . 11)
                     1.2 1.4 4.0 95 '(leech)
                     'gaping-maw 'ash-iron 'none)
        (make-weapon 'iron-claw-mace "Iron-Claw Mace" 'blunt
                     '(6 . 15) '(4 . 9) '(1 . 5)
                     1.35 0.9 11.5 70 '(bleed)
                     'rib-knuckle 'ash-iron 'none)
        (make-weapon 'ocular-ash-staff "Ocular Ash-Staff" 'blunt
                     '(3 . 9) '(3 . 8) '(4 . 11)
                     1.95 1.15 4.8 145 '(siphon true-sight)
                     'coiled-tendril 'ash-iron 'vitreous-eye)
        (make-weapon 'chitin-longblade "Chitin Longblade" 'blade
                     '(6 . 15) '(5 . 13) '(4 . 10)
                     1.55 0.95 9.5 110 '(caustic)
                     'brass-shrine 'chitin-shard 'none)
        (make-weapon 'gullet-mandible-blade "Gulp-Hilt Mandible Blade" 'blade
                     '(8 . 20) '(8 . 19) '(5 . 13)
                     1.65 0.95 11.3 235 '(leech bleed caustic)
                     'gaping-maw 'serrated-mandible 'ichor-sac)
        (make-weapon 'sinew-shortbow "Sinew Shortbow" 'marksman
                     '(1 . 3) '(2 . 5) '(7 . 16)
                     6.2 1.0 4.5 120 '(siphon bleed)
                     'coiled-tendril 'rib-spine 'none)))

    ;; Made by the guilds for their own, and sold only in their halls; see (ashmoor game_guild).
    (define guild-weapons
      (list
        (make-weapon 'cairn-maul "Cairn Maul" 'blunt
                     '(9 . 19) '(5 . 11) '(2 . 6)
                     1.4 0.9 11.0 210 '(bleed)
                     'brass-shrine 'ash-iron 'none)
        (make-weapon 'archons-coal "Archon's Coal" 'blade
                     '(8 . 21) '(8 . 20) '(5 . 13)
                     1.65 1.05 8.5 320 '(caustic siphon)
                     'brass-shrine 'ash-iron 'ichor-sac)
        (make-weapon 'bedside-manner "Bedside Manner" 'short-blade
                     '(4 . 9) '(5 . 11) '(5 . 13)
                     1.2 1.5 2.5 200 '(bleed)
                     'rib-knuckle 'serrated-mandible 'none)
        (make-weapon 'second-opinion "The Second Opinion" 'short-blade
                     '(5 . 11) '(6 . 13) '(8 . 16)
                     1.25 1.5 3.0 330 '(leech bleed)
                     'gaping-maw 'serrated-mandible 'ichor-sac)
        (make-weapon 'plumb-line "Plumb Line" 'spear
                     '(2 . 6) '(3 . 8) '(8 . 19)
                     2.35 1.05 7.0 210 '(true-sight)
                     'coiled-tendril 'rib-spine 'none)
        (make-weapon 'deep-sounding "The Deep Sounding" 'marksman
                     '(1 . 4) '(2 . 6) '(10 . 20)
                     6.4 1.05 4.5 320 '(true-sight whisper)
                     'coiled-tendril 'rib-spine 'vitreous-eye)
        (make-weapon 'oath-sergeant "Oath-Sergeant" 'blade
                     '(6 . 16) '(7 . 17) '(4 . 10)
                     1.6 1.0 9.0 215 '(bleed)
                     'brass-shrine 'ash-iron 'none)
        (make-weapon 'last-word-but-one "Last Word but One" 'blunt
                     '(12 . 24) '(6 . 13) '(3 . 8)
                     1.5 0.85 13.0 330 '(bleed whisper)
                     'brass-shrine 'ash-iron 'hollow-bell)
        (make-weapon 'marking-pen "Marking Pen" 'spear
                     '(2 . 6) '(3 . 8) '(7 . 18)
                     2.3 1.1 6.0 205 '(caustic)
                     'brass-shrine 'ash-iron 'ichor-sac)
        (make-weapon 'final-draft "The Final Draft" 'blade
                     '(7 . 18) '(8 . 20) '(6 . 14)
                     1.65 1.15 6.5 325 '(siphon true-sight)
                     'brass-shrine 'ash-iron 'vitreous-eye)
        (make-weapon 'borrowed-knife "Borrowed Knife" 'short-blade
                     '(4 . 10) '(4 . 10) '(6 . 13)
                     1.2 1.55 2.0 205 '(siphon)
                     'coiled-tendril 'ash-iron 'none)
        (make-weapon 'empty-hand "The Empty Hand" 'marksman
                     '(1 . 4) '(2 . 6) '(9 . 21)
                     6.5 1.15 4.0 330 '(whisper leech)
                     'coiled-tendril 'rib-spine 'none)
        (make-weapon 'tally-stick "Tally Stick" 'blunt
                     '(8 . 17) '(5 . 12) '(3 . 7)
                     1.5 1.0 8.0 205 '(true-sight)
                     'coiled-tendril 'ash-iron 'none)
        (make-weapon 'bottom-line "The Bottom Line" 'spear
                     '(3 . 8) '(4 . 10) '(10 . 22)
                     2.4 1.05 7.0 325 '(leech siphon)
                     'coiled-tendril 'rib-spine 'vitreous-eye)
        (make-weapon 'house-key "House Key" 'short-blade
                     '(4 . 9) '(5 . 11) '(6 . 14)
                     1.2 1.5 2.5 215 '(whisper)
                     'rib-knuckle 'ash-iron 'none)
        (make-weapon 'parting-gift "The Parting Gift" 'marksman
                     '(1 . 4) '(2 . 6) '(11 . 22)
                     6.6 1.0 4.5 335 '(caustic bleed)
                     'coiled-tendril 'rib-spine 'ichor-sac)))

    ;; One of a kind. Each lies in one dungeon's map and is never sold.
    (define relics
      (list
        (make-weapon 'skarns-ember "Skarn's Ember" 'blade
                     '(8 . 18) '(7 . 16) '(4 . 11)
                     1.6 1.0 9.0 260 '(caustic)
                     'brass-shrine 'chitin-shard 'ichor-sac)
        (make-weapon 'last-shift "The Last Shift" 'blunt
                     '(9 . 21) '(5 . 11) '(2 . 6)
                     1.4 0.85 13.0 250 '(bleed)
                     'rib-knuckle 'chitin-shard 'none)
        (make-weapon 'runts-tooth "Runt's Tooth" 'short-blade
                     '(4 . 9) '(5 . 11) '(5 . 12)
                     1.2 1.55 2.0 210 '(leech bleed)
                     'gaping-maw 'serrated-mandible 'none)
        (make-weapon 'exact-change "Exact Change" 'short-blade
                     '(3 . 9) '(4 . 10) '(7 . 15)
                     1.25 1.45 3.0 300 '(siphon)
                     'brass-shrine 'rib-spine 'hollow-bell)
        (make-weapon 'fishbone "The Fishbone" 'spear
                     '(2 . 7) '(3 . 9) '(10 . 22)
                     2.4 1.0 8.0 340 '(bleed whisper)
                     'coiled-tendril 'rib-spine 'whispering-tendril)
        (make-weapon 'fourth-sisters-staff "The Fourth Sister's Staff" 'blunt
                     '(4 . 11) '(5 . 12) '(4 . 10)
                     2.0 1.2 4.5 290 '(siphon whisper)
                     'brass-shrine 'ash-iron 'whispering-tendril)
        (make-weapon 'long-marrow "Long Marrow" 'marksman
                     '(1 . 4) '(2 . 6) '(9 . 20)
                     6.4 1.0 5.0 330 '(true-sight bleed)
                     'rib-knuckle 'rib-spine 'vitreous-eye)
        (make-weapon 'wick "Wick" 'blade
                     '(6 . 14) '(7 . 17) '(4 . 11)
                     1.55 1.15 6.0 280 '(true-sight leech)
                     'gaping-maw 'ash-iron 'vitreous-eye)))

    (define (find-weapon id)
      (let loop ((ws (append shop-weapons guild-weapons relics)))
        (cond ((null? ws) #f)
              ((eq? (weapon-id (car ws)) id) (car ws))
              (else (loop (cdr ws))))))

    ;; Base chassis table: (key skill noun chop slash thrust reach speed weight value)
    (define weapon-bases
      '((longsword blade "Blade" (4 . 11) (3 . 9) (2 . 7) 1.5 1.0 8.0 30)
        (dirk short-blade "Dirk" (2 . 5) (2 . 6) (3 . 8) 1.15 1.45 2.5 20)
        (mace blunt "Mace" (5 . 13) (3 . 7) (1 . 4) 1.35 0.85 11.0 32)
        (staff blunt "Staff" (3 . 8) (2 . 6) (2 . 7) 1.85 1.05 5.0 28)
        (spear spear "Spear" (1 . 4) (2 . 5) (5 . 13) 2.1 1.05 7.0 34)
        (bow marksman "Bow" (1 . 3) (1 . 4) (4 . 11) 6.0 0.95 4.5 36)))

    (define (canonical-base-key sym)
      (case sym
        ((longsword blade) 'longsword)
        ((dirk dagger short-blade) 'dirk)
        ((mace club blunt) 'mace)
        ((staff) 'staff)
        ((spear halberd) 'spear)
        ((bow marksman) 'bow)
        (else #f)))

    (define (skill->noun skill)
      (case skill
        ((blade) "Blade")
        ((short-blade) "Dirk")
        ((blunt) "Mace")
        ((spear) "Spear")
        ((marksman) "Bow")
        (else "Blade")))

    (define (skill->base-key skill)
      (case skill
        ((blade) 'longsword)
        ((short-blade) 'dirk)
        ((blunt) 'mace)
        ((spear) 'spear)
        ((marksman) 'bow)
        (else 'longsword)))

    (define (count-eldritch hilt edge cat)
      (+ (if (eldritch-part? hilt) 1 0)
         (if (eldritch-part? edge) 1 0)
         (if (eldritch-part? cat) 1 0)))

    (define (weapon->base w)
      (let* ((old-h (resolve-part (weapon-hilt-part w) 'hilt 'brass-shrine))
             (old-e (resolve-part (weapon-edge-part w) 'edge 'ash-iron))
             (old-c (resolve-part (weapon-catalyst-part w) 'catalyst 'none))
             (old-synergy (if (>= (count-eldritch old-h old-e old-c) 2) 25 0)))
        (list (if (weapon-staff? w) 'staff (skill->base-key (weapon-skill w)))
              (weapon-skill w)
              (if (weapon-staff? w) "Staff" (skill->noun (weapon-skill w)))
              (sub-range (weapon-chop-range w)
                         (organ-part-chop-mod old-h)
                         (organ-part-chop-mod old-e)
                         (organ-part-chop-mod old-c))
              (sub-range (weapon-slash-range w)
                         (organ-part-slash-mod old-h)
                         (organ-part-slash-mod old-e)
                         (organ-part-slash-mod old-c))
              (sub-range (weapon-thrust-range w)
                         (organ-part-thrust-mod old-h)
                         (organ-part-thrust-mod old-e)
                         (organ-part-thrust-mod old-c))
              (max 0.8 (- (weapon-reach w)
                          (organ-part-reach-mod old-h)
                          (organ-part-reach-mod old-e)
                          (organ-part-reach-mod old-c)))
              (clamp (- (weapon-speed w)
                        (organ-part-speed-mod old-h)
                        (organ-part-speed-mod old-e)
                        (organ-part-speed-mod old-c))
                     0.4 2.0)
              (max 0.5 (- (weapon-weight w)
                          (organ-part-weight-mod old-h)
                          (organ-part-weight-mod old-e)
                          (organ-part-weight-mod old-c)))
              (max 0 (- (weapon-value w)
                        (organ-part-value old-h)
                        (organ-part-value old-e)
                        (organ-part-value old-c)
                        old-synergy)))))

    (define (resolve-base base-or-kind)
      (cond ((weapon? base-or-kind) (weapon->base base-or-kind))
            ((symbol? base-or-kind)
             (let* ((key (canonical-base-key base-or-kind))
                    (entry (and key (assq key weapon-bases))))
               (if entry entry (error "unknown weapon base" base-or-kind))))
            (else (error "invalid weapon base" base-or-kind))))

    (define (grafted-name hilt edge cat noun)
      (let* ((h-id (organ-part-id hilt))
             (c-id (organ-part-id cat))
             (e-title (organ-part-title edge))
             (h-title (organ-part-title hilt))
             (c-title (organ-part-title cat)))
        (cond ((eq? c-id 'none)
               (if (eq? h-id 'brass-shrine)
                   (string-append e-title " " noun)
                   (string-append h-title " " e-title " " noun)))
              ((eq? h-id 'brass-shrine)
               (string-append c-title " " e-title " " noun))
              (else
               (string-append c-title " " h-title " " e-title " " noun)))))

    (define (graft-weapon base-or-kind hilt edge catalyst)
      (let* ((base (resolve-base base-or-kind))
             (h (resolve-part hilt 'hilt 'brass-shrine))
             (e (resolve-part edge 'edge 'ash-iron))
             (c (resolve-part catalyst 'catalyst 'none))
             (base-key (list-ref base 0))
             (skill (list-ref base 1))
             (noun (list-ref base 2))
             (chop (add-range (list-ref base 3)
                              (organ-part-chop-mod h)
                              (organ-part-chop-mod e)
                              (organ-part-chop-mod c)))
             (slash (add-range (list-ref base 4)
                               (organ-part-slash-mod h)
                               (organ-part-slash-mod e)
                               (organ-part-slash-mod c)))
             (thrust (add-range (list-ref base 5)
                                (organ-part-thrust-mod h)
                                (organ-part-thrust-mod e)
                                (organ-part-thrust-mod c)))
             (reach (max 0.8 (+ (list-ref base 6)
                                (organ-part-reach-mod h)
                                (organ-part-reach-mod e)
                                (organ-part-reach-mod c))))
             (speed (clamp (+ (list-ref base 7)
                              (organ-part-speed-mod h)
                              (organ-part-speed-mod e)
                              (organ-part-speed-mod c))
                           0.4 2.0))
             (weight (max 0.5 (+ (list-ref base 8)
                                 (organ-part-weight-mod h)
                                 (organ-part-weight-mod e)
                                 (organ-part-weight-mod c))))
             (synergy (if (>= (count-eldritch h e c) 2) 25 0))
             (value (+ (list-ref base 9)
                       (organ-part-value h)
                       (organ-part-value e)
                       (organ-part-value c)
                       synergy))
             (traits (unique-syms (organ-part-traits h)
                                  (organ-part-traits e)
                                  (organ-part-traits c)))
             (id (string->symbol
                   (string-append (symbol->string base-key) ":"
                                  (symbol->string (organ-part-id h)) ":"
                                  (symbol->string (organ-part-id e)) ":"
                                  (symbol->string (organ-part-id c)))))
             (name (grafted-name h e c noun)))
        (make-weapon id name skill chop slash thrust reach speed weight value traits
                     (organ-part-id h) (organ-part-id e) (organ-part-id c))))

    ;; Modular 16x24 ASCII pixel-art composer.
    ;; Rows 0..13: edge/blade/head silhouette + edge material + serrations.
    ;; Rows 14..19: hilt/guard (e.g. open toothy maw whose gullet holds the blade).
    ;; Rows 20..23: catalyst/pommel (eye, ichor sac, whispering cilia, bell, or cap).

    (define edge-blade-rows
      '(".......33......."
        "......3113......"
        "......3123......"
        ".....312213....."
        ".....312213....."
        ".....314213....."
        ".....312213....."
        ".....314213....."
        ".....312213....."
        ".....314213....."
        ".....312213....."
        ".....314213....."
        ".....312213....."
        "......2112......"))

    (define edge-short-blade-rows
      '("................"
        "................"
        "................"
        "................"
        ".......33......."
        "......3113......"
        "......3123......"
        "......3143......"
        ".....312213....."
        ".....314213....."
        ".....312213....."
        ".....314213....."
        "......2112......"
        "......2112......"))

    (define edge-spear-rows
      '(".......33......."
        "......3113......"
        "......3123......"
        ".....314213....."
        ".....312213....."
        "......2442......"
        ".......12......."
        ".......12......."
        ".......12......."
        ".......12......."
        ".......12......."
        ".......12......."
        ".......12......."
        ".......12......."))

    (define edge-blunt-rows
      '("................"
        ".....341143....."
        "....31211213...."
        "...3141221413..."
        "...3121441213..."
        "...3141221413..."
        "....31211213...."
        ".....241142....."
        "......2112......"
        ".......12......."
        ".......12......."
        ".......12......."
        ".......12......."
        ".......12......."))

    (define edge-marksman-rows
      '("......312......."
        ".....312w......."
        "....312.w......."
        "...312..w......."
        "...312..w......."
        "...312..w......."
        "..312224w4443..."
        "...312..w......."
        "...312..w......."
        "...312..w......."
        "....312.w......."
        ".....312w......."
        "......312......."
        "......2112......"))

    ;; The string half drawn, fully drawn, and bare just after release.
    (define edge-half-drawn-rows
      '("......312......."
        ".....312w......."
        "....312.w......."
        "...312...w......"
        "...312...w......"
        "...312....w....."
        "..31224444w43..."
        "...312....w....."
        "...312...w......"
        "...312...w......"
        "....312.w......."
        ".....312w......."
        "......312......."
        "......2112......"))

    (define edge-full-drawn-rows
      '("......312......."
        ".....312w......."
        "....312..w......"
        "...312....w....."
        "...312.....w...."
        "...312......w..."
        "..31244444444w3."
        "...312......w..."
        "...312.....w...."
        "...312....w....."
        "....312..w......"
        ".....312w......."
        "......312......."
        "......2112......"))

    (define edge-loosed-rows
      (let loop ((rows edge-marksman-rows) (i 0))
        (if (null? rows)
            '()
            (cons (if (= i 6) (list-ref edge-marksman-rows 5) (car rows))
                  (loop (cdr rows) (+ i 1))))))

    (define (edge-template skill bow-frame)
      (case skill
        ((short-blade) edge-short-blade-rows)
        ((spear) edge-spear-rows)
        ((blunt) edge-blunt-rows)
        ((marksman)
         (case bow-frame
           ((1) edge-half-drawn-rows)
           ((2) edge-full-drawn-rows)
           ((3) edge-loosed-rows)
           (else edge-marksman-rows)))
        (else edge-blade-rows)))

    (define (edge-material-char edge-id ch)
      (case edge-id
        ((serrated-mandible)
         (case ch ((#\1) #\w) ((#\2) #\g) ((#\3) #\r) ((#\4) #\k) (else ch)))
        ((rib-spine)
         (case ch ((#\1) #\w) ((#\2) #\g) ((#\3) #\s) ((#\4) #\k) (else ch)))
        ((chitin-shard)
         (case ch ((#\1) #\v) ((#\2) #\V) ((#\3) #\G) ((#\4) #\c) (else ch)))
        (else
         (case ch ((#\1) #\m) ((#\2) #\M) ((#\3) #\w) ((#\4) #\M) (else ch)))))

    (define (edge-left-border s)
      (let loop ((i 0))
        (cond ((= i (string-length s)) #f)
              ((not (char=? (string-ref s i) #\.)) i)
              (else (loop (+ i 1))))))

    (define (edge-right-border s)
      (let loop ((i (- (string-length s) 1)))
        (cond ((< i 0) #f)
              ((not (char=? (string-ref s i) #\.)) i)
              (else (loop (- i 1))))))

    (define (string-with-char s idx ch)
      (let ((out (string-copy s)))
        (string-set! out idx ch)
        out))

    (define (decorate-edge-row edge-id idx rendered)
      (cond ((and (eq? edge-id 'serrated-mandible)
                  (odd? idx)
                  (>= idx 1)
                  (<= idx 11))
             (let ((l (edge-left-border rendered)))
               (if (and l (> l 0))
                   (string-with-char rendered (- l 1) #\w)
                   rendered)))
            ((and (eq? edge-id 'rib-spine)
                  (memv idx '(3 7 11)))
             (let ((r (edge-right-border rendered)))
               (if (and r (< r (- (string-length rendered) 1)))
                   (string-with-char rendered (+ r 1) #\s)
                   rendered)))
            ((and (eq? edge-id 'chitin-shard)
                  (memv idx '(2 6 10)))
             (let ((l (edge-left-border rendered)))
               (if (and l (> l 0))
                   (string-with-char rendered (- l 1) #\G)
                   rendered)))
            (else rendered)))

    (define (render-edge-rows skill edge-id bow-frame)
      (let loop ((rows (edge-template skill bow-frame)) (i 0) (acc '()))
        (if (null? rows)
            (reverse acc)
            (let* ((raw (car rows))
                   (n (string-length raw))
                   (buf (make-string n #\.)))
              (do ((x 0 (+ x 1))) ((= x n))
                (string-set! buf x (edge-material-char edge-id (string-ref raw x))))
              (loop (cdr rows)
                    (+ i 1)
                    (cons (decorate-edge-row edge-id i buf) acc))))))

    ;; Living parts have a second frame, frame 1; the rest look the same in both.
    (define (hilt-rows hilt-id frame)
      (case (if (eqv? frame 1) (alternate hilt-id) hilt-id)
        ((gaping-maw-1)
         ;; Jaws clamped shut, teeth interlocked.
         '("....rRRRRRRr...."
           "..rRRRRRRRRRRr.."
           "..RwkwkwkwkwkR.."
           "..RkwkwkwkwkwR.."
           "..rRRRRRRRRRRr.."
           "...rRRbbbbRRr..."))
        ((gaping-maw)
         ;; Open crimson mouth with ivory teeth framing a black gullet under the blade.
         '("...rRRRRRRRRr..."
           "..rRwkwkwkwkRr.."
           "..RkpkkkkkkpkR.."
           "..RkpkkppkkpkR.."
           "..rRkwkwkwkwRr.."
           "...rRRbbbbRRr..."))
        ((coiled-tendril)
         '("...vVVvvvvVVv..."
           "..vVpVVvvVVpVv.."
           "..Vv..vVVv..vV.."
           "...vVVvpvVVv...."
           ".....vVvvVv....."
           "......vVVv......"))
        ((rib-knuckle)
         '("..wgwwwwwwwwgw.."
           "..wk.gwwwwg.kw.."
           "..w..kbbbbk..w.."
           "..gk.kbbbbk.kg.."
           "...gw.bbbb.wg..."
           "......gbbg......"))
        (else
         '("..YyyyyyyyyyyY.."
           "..YyyYYyyYYyyY.."
           "......bhhb......"
           "......hbbh......"
           "......bhhb......"
           "......hbbh......"))))

    (define (alternate part-id)
      (case part-id
        ((gaping-maw) 'gaping-maw-1)
        ((vitreous-eye) 'vitreous-eye-1)
        ((ichor-sac) 'ichor-sac-1)
        ((hollow-bell) 'hollow-bell-1)
        (else part-id)))

    (define (catalyst-rows cat-id hilt-id frame)
      (case (if (eqv? frame 1) (alternate cat-id) cat-id)
        ((vitreous-eye-1) ; pupil darted aside
         '("....kCCCCCCk...."
           "...kCwyyCCwCk..."
           "...kCwkkCCwCk..."
           "....kCCCCCCk...."))
        ((ichor-sac-1) ; swollen and dripping
         '(".....kcGGck....."
           "....kGGGGGGk...."
           "....kcGGGGck...."
           "......kGGk......"))
        ((hollow-bell-1) ; the gleam slides as it swings
         '("......yYYy......"
           ".....YywwyY....."
           "....YwwyyyyY...."
           "....kkkwwkkk...."))
        ((vitreous-eye)
         '("....kCCCCCCk...."
           "...kCwCyyCwCk..."
           "...kCwCkkCwCk..."
           "....kCCCCCCk...."))
        ((ichor-sac)
         '(".....kcccck....."
           "....kcGcGGck...."
           "....kcGGGcck...."
           ".....kcccck....."))
        ((whispering-tendril)
         '(".....kVVVVk....."
           "....VCv..vCV...."
           "...C.v.CC.v.C..."
           "..C...C..C...C.."))
        ((hollow-bell)
         '("......yYYy......"
           ".....YyyyyY....."
           "....YyywwyyY...."
           "....kkkyykkk...."))
        (else
         (case hilt-id
           ((gaping-maw)
            '(".....rRRRRr....."
              "......rkkr......"
              ".......rr......."
              "................"))
           ((coiled-tendril)
            '("......vVVv......"
              ".....vV..Vv....."
              "......v..v......"
              "................"))
           ((rib-knuckle)
            '("......wggw......"
              "......gbbg......"
              ".......gg......."
              "................"))
           (else
            '(".....YyyyyY....."
              "......yYYy......"
              ".......YY......."
              "................"))))))

    ;; Optional frames, 0 (the default) or 1: one for the hilt, then one for the
    ;; catalyst, which follows the hilt when omitted. A third is for the string of
    ;; a bow: 0 at rest, 1 half drawn, 2 fully drawn, or 3 just loosed.
    (define (weapon-sprite-rows weapon . frames)
      (let* ((hilt-frame (if (pair? frames) (car frames) 0))
             (catalyst-frame (if (and (pair? frames) (pair? (cdr frames)))
                                 (cadr frames)
                                 hilt-frame))
             (bow-frame (if (= (length frames) 3) (list-ref frames 2) 0)))
        (append (render-edge-rows (weapon-skill weapon) (weapon-edge-part weapon) bow-frame)
                (hilt-rows (weapon-hilt-part weapon) hilt-frame)
                (catalyst-rows (weapon-catalyst-part weapon) (weapon-hilt-part weapon)
                               catalyst-frame))))))
