;; Rolls for swings, spells, and armor. Chances are percentages; tired
;; fighters miss more, as in the old games.
(define-library (ashmoor combat)
  (export spells spell-name spell-school spell-cost spell-min spell-max
          fatigue-term melee-chance melee-damage armor-rating absorb-damage
          defense-chance cast-chance roll! swing-fatigue cast-fatigue fatigue-regen)
  (import (scheme base) (ashmoor rng) (ashmoor character))
  (begin
    (define-record-type <spell>
      (make-spell name school cost min max)
      spell?
      (name spell-name)
      (school spell-school)
      (cost spell-cost)
      (min spell-min)
      (max spell-max))

    (define spells
      (list (make-spell "Cinder Dart" 'destruction 10 6 14)
            (make-spell "Mend Flesh" 'restoration 8 12 20)))

    (define swing-fatigue 6)
    (define cast-fatigue 4)

    (define (clamp v lo hi) (max lo (min hi v)))

    (define (fatigue-term c)
      (+ 0.75 (* 0.5 (/ (character-fatigue c) (max-fatigue c)))))

    (define (attr/ c a n) (/ (character-attribute c a) n))

    ;; Chance to land a blade swing on a foe with the given defense.
    (define (melee-chance c defense)
      (clamp (exact (round (- (* (+ 15 (character-skill c 'blade) (attr/ c 'agility 5) (attr/ c 'luck 10))
                                 (fatigue-term c))
                              defense)))
             5 95))

    ;; An ash-iron longsword, scaled by strength.
    (define (melee-damage c rng)
      (max 1 (exact (round (* (rng-int! rng 3 9)
                              (+ 0.5 (/ (character-attribute c 'strength) 100)))))))

    ;; Starting mail; better worn by the practiced.
    (define (armor-rating c)
      (* 8 (/ (character-skill c 'armor) 30)))

    (define (absorb-damage damage rating)
      (max 1 (exact (round (/ (* damage damage) (+ damage rating))))))

    ;; Chance a foe with the given attack skill strikes the character.
    (define (defense-chance c attack)
      (clamp (exact (round (- attack (* (+ (attr/ c 'agility 5) (attr/ c 'luck 10))
                                        (fatigue-term c)))))
             5 95))

    (define (cast-chance c spell)
      (clamp (exact (round (* (- (+ (* 2 (character-skill c (spell-school spell)))
                                    (attr/ c 'willpower 5) (attr/ c 'luck 10))
                                 (spell-cost spell))
                              (fatigue-term c))))
             0 100))

    (define (roll! rng chance)
      (< (rng-int! rng 0 99) chance))

    (define (fatigue-regen c)
      (+ 3 (attr/ c 'endurance 10)))))
