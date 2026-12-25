(import (scheme base) (check) (ashmoor character))

(define (raises-error? thunk)
  (guard (e (#t #t))
    (thunk)
    #f))

(define ashguard (car classes))
(define (fresh) (make-character ashguard))

(let ((c (fresh)))
  (check-equal "favored attribute" 50 (character-attribute c 'strength))
  (check-equal "plain attribute" 40 (character-attribute c 'agility))
  (check-equal "major skill" 30 (character-skill c 'blade))
  (check-equal "minor skill" 20 (character-skill c 'restoration))
  (check-equal "health from strength and endurance" 50 (max-health c))
  (check-equal "magicka from intelligence" 40 (max-magicka c))
  (check-equal "fatigue from four attributes" 180 (max-fatigue c))
  (check-equal "starts rested" 180 (character-fatigue c))
  (check-equal "level 1" 1 (character-level c)))

(let ((c (fresh)))
  (check-false "not yet" (exercise! c 'blade 29))
  (check-true "practice pays off" (exercise! c 'blade 1))
  (check-equal "blade rose" 31 (character-skill c 'blade))
  (check-equal "practice resets" 0 (character-skill-xp c 'blade))
  (check-equal "counts toward level" 1 (character-level-progress c))
  (check-equal "minors learn slower" 30 (skill-needed c 'restoration))
  (check-equal "strength bonus grows" 2 (attribute-multiplier c 'strength))
  (check-equal "ungoverned stays x1" 1 (attribute-multiplier c 'agility)))

(let ((c (fresh)))
  (do ((i 0 (+ i 1))) ((= i 10)) (exercise! c 'blade 1000))
  (check-true "ready after ten increases" (level-ready? c))
  (check-equal "x5 after ten" 5 (attribute-multiplier c 'strength))
  (check-equal "luck is always x1" 1 (attribute-multiplier c 'luck))
  (hurt! c 30)
  (level-up! c '(strength endurance luck))
  (check-equal "level 2" 2 (character-level c))
  (check-equal "strength +5" 55 (character-attribute c 'strength))
  (check-equal "endurance +1" 51 (character-attribute c 'endurance))
  (check-equal "luck +1" 41 (character-attribute c 'luck))
  (check-equal "health grows by endurance / 10" 55 (max-health c))
  (check-equal "level-up restores" 55 (character-health c))
  (check-false "progress spent" (level-ready? c)))

(let ((c (fresh)))
  (hurt! c 500)
  (check-equal "health floors at zero" 0 (character-health c))
  (check-false "dead" (alive? c))
  (heal! c 500)
  (check-equal "health caps at max" 50 (character-health c)))

;; 17 skills, governors, specializations, and misc skill advancement.
(check-equal "17 skills total" 17 (length skills))
(check-equal "specializations list" '(combat magic stealth) specializations)
(for-each (lambda (s)
            (check-true "skill governor is valid attribute"
                        (and (memq (skill-governor s) attributes) #t))
            (check-true "skill specialization is valid"
                        (and (memq (skill-specialization s) specializations) #t)))
          skills)
(check-equal "grafting governed by intelligence" 'intelligence (skill-governor 'grafting))
(check-equal "mercantile governed by personality" 'personality (skill-governor 'mercantile))
(check-equal "spear governed by endurance" 'endurance (skill-governor 'spear))
(check-true "unknown skill governor errors" (raises-error? (lambda () (skill-governor 'basketweaving))))
(check-true "unknown skill spec errors" (raises-error? (lambda () (skill-specialization 'basketweaving))))

(let ((c (fresh)))
  (check-equal "misc skill starts at 5" 5 (character-skill c 'grafting))
  (check-equal "misc skill needs 2x level" 10 (skill-needed c 'grafting))
  (check-false "misc not yet" (exercise! c 'grafting 9))
  (check-true "misc skill rises" (exercise! c 'grafting 1))
  (check-equal "grafting rose to 6" 6 (character-skill c 'grafting))
  (check-equal "misc rise does not count toward level" 0 (character-level-progress c))
  (check-equal "misc rise still feeds governor multiplier" 2 (attribute-multiplier c 'intelligence)))

;; 5 weird races.
(check-equal "5 races" 5 (length races))
(check-equal "default race is ashlander" 'ashlander (race-id default-race))
(check-equal "race ids"
             '(ashlander tide-born hollow-kin spore-folk lantern-child)
             (map race-id races))
(for-each (lambda (r)
            (check-true "race predicate" (race? r))
            (check-true "race name non-empty" (> (string-length (race-name r)) 0))
            (check-true "race desc non-empty" (> (string-length (race-desc r)) 0))
            (check-true "race traits list" (list? (race-traits r)))
            (check-true "race mods list" (list? (race-mods r)))
            (check-true "find-race by id" (eq? r (find-race (race-id r)))))
          races)
(check-true "unknown race errors" (raises-error? (lambda () (find-race 'mud-crab))))

(let ((legacy (fresh)))
  (check-true "legacy defaults to ashlander" (eq? default-race (character-race legacy)))
  (check-true "legacy defaults to the-wanderer" (eq? default-birthsign (character-birthsign legacy)))
  (check-equal "legacy magicka mult is 1" 1 (character-magicka-mult legacy))
  (check-true "legacy has ash-lungs trait" (character-has-trait? legacy 'ash-lungs)))

(let ((tb (make-character ashguard 'tide-born)))
  (check-equal "tide-born agility +10" 50 (character-attribute tb 'agility))
  (check-equal "tide-born willpower +10" 50 (character-attribute tb 'willpower))
  (check-equal "tide-born endurance -10" 40 (character-attribute tb 'endurance))
  (check-true "tide-born water-breath" (character-has-trait? tb 'water-breath))
  (check-true "tide-born cold-resistance" (character-has-trait? tb 'cold-resistance)))

(let ((hk (make-character ashguard (find-race 'hollow-kin))))
  (check-equal "hollow-kin intelligence +10" 50 (character-attribute hk 'intelligence))
  (check-equal "hollow-kin personality +10" 50 (character-attribute hk 'personality))
  (check-equal "hollow-kin strength -10" 40 (character-attribute hk 'strength))
  (check-true "hollow-kin spell-absorption" (character-has-trait? hk 'spell-absorption)))

(let ((sf (make-character ashguard 'spore-folk)))
  (check-equal "spore-folk endurance +10" 60 (character-attribute sf 'endurance))
  (check-equal "spore-folk willpower +10" 50 (character-attribute sf 'willpower))
  (check-equal "spore-folk speed -10" 30 (character-attribute sf 'speed))
  (check-true "spore-folk fire-weakness" (character-has-trait? sf 'fire-weakness)))

(let ((lc (make-character ashguard 'lantern-child)))
  (check-equal "lantern-child speed +10" 50 (character-attribute lc 'speed))
  (check-equal "lantern-child luck +10" 50 (character-attribute lc 'luck))
  (check-equal "lantern-child personality -10" 30 (character-attribute lc 'personality))
  (check-true "lantern-child dark-sight" (character-has-trait? lc 'dark-sight))
  (check-true "lantern-child jump-bonus" (character-has-trait? lc 'jump-bonus)))

;; 6 trade-off birthsigns.
(check-equal "6 birthsigns" 6 (length birthsigns))
(check-equal "default birthsign is the-wanderer" 'the-wanderer (birthsign-id default-birthsign))
(check-equal "birthsign ids"
             '(the-wanderer the-hungry-star the-leap-frog
               the-sunken-bell the-whisperer the-cinder-moth)
             (map birthsign-id birthsigns))
(for-each (lambda (b)
            (check-true "birthsign predicate" (birthsign? b))
            (check-true "birthsign name non-empty" (> (string-length (birthsign-name b)) 0))
            (check-true "birthsign desc non-empty" (> (string-length (birthsign-desc b)) 0))
            (check-true "birthsign power non-empty" (> (string-length (birthsign-power b)) 0))
            (check-true "birthsign drawback non-empty" (> (string-length (birthsign-drawback b)) 0))
            (check-true "find-birthsign by id" (eq? b (find-birthsign (birthsign-id b)))))
          birthsigns)
(check-true "unknown birthsign errors" (raises-error? (lambda () (find-birthsign 'the-potato))))

(let ((hs (make-character ashguard 'hollow-kin 'the-hungry-star)))
  (check-equal "hungry star + hollow-kin intel 50" 50 (character-attribute hs 'intelligence))
  (check-equal "hungry star magicka mult 3" 3 (character-magicka-mult hs))
  (check-equal "hungry star triples max magicka" 150 (max-magicka hs))
  (check-equal "starts at full tripled magicka" 150 (character-magicka hs))
  (check-true "race trait kept" (character-has-trait? hs 'spell-absorption))
  (check-true "birthsign stunted-magicka trait" (character-has-trait? hs 'stunted-magicka)))

(let ((lf (make-character ashguard 'lantern-child 'the-leap-frog)))
  (check-equal "leap-frog +25 acrobatics" 30 (character-skill lf 'acrobatics))
  (check-equal "lantern-child + leap-frog speed" 55 (character-attribute lf 'speed))
  (check-true "leap-frog high-jump" (character-has-trait? lf 'high-jump))
  (check-true "leap-frog fragile-landing" (character-has-trait? lf 'fragile-landing)))

(let ((sb (make-character ashguard 'spore-folk 'the-sunken-bell)))
  (check-equal "spore-folk + sunken-bell endurance" 75 (character-attribute sb 'endurance))
  (check-equal "spore-folk + sunken-bell speed" 20 (character-attribute sb 'speed))
  (check-true "sunken-bell spell-resistance" (character-has-trait? sb 'spell-resistance))
  (check-true "sunken-bell slow-walk" (character-has-trait? sb 'slow-walk)))

(let ((wh (make-character ashguard 'ashlander 'the-whisperer)))
  (check-equal "whisperer personality +15" 55 (character-attribute wh 'personality))
  (check-equal "whisperer illusion +15" 20 (character-skill wh 'illusion))
  (check-equal "whisperer mercantile +15" 20 (character-skill wh 'mercantile))
  (check-equal "whisperer blunt floors at 1" 1 (character-skill wh 'blunt))
  (check-equal "whisperer armor -10" 20 (character-skill wh 'armor))
  (check-true "whisperer silver-tongue" (character-has-trait? wh 'silver-tongue)))

(let ((cm (make-character ashguard 'ashlander 'the-cinder-moth)))
  (check-equal "cinder-moth speed +10" 50 (character-attribute cm 'speed))
  (check-equal "cinder-moth endurance -10" 40 (character-attribute cm 'endurance))
  (check-equal "cinder-moth destruction +15" 35 (character-skill cm 'destruction))
  (check-equal "cinder-moth fragile HP" 35 (max-health cm))
  (check-true "cinder-moth bright-aura" (character-has-trait? cm 'bright-aura))
  (check-true "cinder-moth fire-power" (character-has-trait? cm 'fire-power)))

;; 6 preset classes.
(check-equal "6 preset classes" 6 (length classes))
(check-equal "preset class names"
             '("Ashguard" "Emberwright" "Moorrunner"
               "Graft-Surgeon" "Choir-Breaker" "Tide-Pilgrim")
             (map class-name classes))
(for-each (lambda (cls)
            (check-true "class predicate" (class? cls))
            (check-true "class spec valid" (and (memq (class-specialization cls) specializations) #t))
            (let ((c (make-character cls)))
              (check-true "character predicate" (character? c))
              (check-equal "class preserved" cls (character-class c))
              (check-equal "first major starts at 30" 30 (character-skill c (car (class-majors cls))))
              (check-equal "first minor starts at 20" 20 (character-skill c (car (class-minors cls))))))
          classes)

;; Custom class builder.
(let ((cc (make-custom-class "Bog-Cantor"
                             "Sings drowned psalms over salt-iron spears."
                             '(illusion mysticism alteration)
                             '(spear mercantile)
                             '(intelligence personality))))
  (check-true "custom class record" (class? cc))
  (check-equal "custom class inferred magic spec" 'magic (class-specialization cc))
  (let ((c (make-character cc 'tide-born 'the-whisperer)))
    (check-equal "custom class major boosted by sign" 45 (character-skill c 'illusion))
    (check-equal "custom class minor boosted by sign" 35 (character-skill c 'mercantile))
    (check-equal "custom class favored + race + sign personality" 65 (character-attribute c 'personality))))

(let ((cc (make-custom-class "Alley-Cut"
                             "Prefers knives despite strange schooling."
                             '(short-blade acrobatics mercantile)
                             '(alteration alchemy)
                             '(agility speed)
                             'stealth)))
  (check-equal "explicit spec override" 'stealth (class-specialization cc)))

(check-true "empty class name errors"
            (raises-error? (lambda ()
                             (make-custom-class "" "d" '(blade) '(armor) '(strength endurance)))))
(check-true "duplicate favored attributes error"
            (raises-error? (lambda ()
                             (make-custom-class "Bad" "d" '(blade) '(armor) '(strength strength)))))
(check-true "wrong favored count errors"
            (raises-error? (lambda ()
                             (make-custom-class "Bad" "d" '(blade) '(armor) '(strength)))))
(check-true "unknown favored attribute errors"
            (raises-error? (lambda ()
                             (make-custom-class "Bad" "d" '(blade) '(armor) '(strength vibes)))))
(check-true "overlapping major and minor errors"
            (raises-error? (lambda ()
                             (make-custom-class "Bad" "d" '(blade) '(blade) '(strength endurance)))))
(check-true "duplicate skill errors"
            (raises-error? (lambda ()
                             (make-custom-class "Bad" "d" '(blade blade) '(armor) '(strength endurance)))))
(check-true "unknown skill errors"
            (raises-error? (lambda ()
                             (make-custom-class "Bad" "d" '(flute) '(armor) '(strength endurance)))))
(check-true "empty majors error"
            (raises-error? (lambda ()
                             (make-custom-class "Bad" "d" '() '(armor) '(strength endurance)))))
(check-true "empty minors error"
            (raises-error? (lambda ()
                             (make-custom-class "Bad" "d" '(blade) '() '(strength endurance)))))
(check-true "invalid specialization errors"
            (raises-error? (lambda ()
                             (make-custom-class "Bad" "d" '(blade) '(armor) '(strength endurance) 'vibes))))

(check-done)
