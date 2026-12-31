;; Rolls for swings, directional weapon strikes, spells, block, stagger, and armor.
;; Chances are percentages; tired fighters miss more, as in the old games.
(define-library (ashmoor combat)
  (export spells spell-name spell-school spell-cost spell-min spell-max
          fatigue-term melee-chance melee-damage armor-rating absorb-damage resist-damage
          defense-chance cast-chance roll! swing-fatigue cast-fatigue fatigue-regen sprint-fatigue
          strike-kind weapon-damage bow-damage draw-rate weapon-hit-chance charge-fatigue
          block-chance stagger-hit? best-weapon-skill)
  (import (scheme base) (ashmoor rng) (ashmoor character) (ashmoor weapons))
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

    ;; Look up a skill safely while keeping compatibility before #62 adds new skills.
    (define (safe-skill c skill fallback)
      (cond ((memq skill skills) (character-skill c skill))
            ((memq fallback skills) (character-skill c fallback))
            (else 15)))

    ;; What every fighter knows of landing a blow. A rested level 1 character with
    ;; a major weapon skill hits a skeleton about two times in three.
    (define hit-base 22)

    ;; Chance to land a blade swing on a foe with the given defense.
    (define (melee-chance c defense)
      (clamp (exact (round (- (* (+ hit-base (character-skill c 'blade) (attr/ c 'agility 5) (attr/ c 'luck 10))
                                 (fatigue-term c))
                              defense)))
             5 95))

    ;; An ash-iron longsword, scaled by strength.
    (define (melee-damage c rng)
      (max 1 (exact (round (* (rng-int! rng 3 9)
                              (+ 0.5 (/ (character-attribute c 'strength) 100)))))))

    ;; Morrowind-style directional strike selection driven by movement axes.
    (define (strike-kind forward strafe)
      (cond ((not (= strafe 0)) 'slash)
            ((not (= forward 0)) 'thrust)
            (else 'chop)))

    ;; Directional weapon damage interpolated by hold-to-charge fraction in [0.0, 1.0].
    (define (weapon-damage c weapon kind charge rng)
      (max 1 (exact (round (raw-damage c weapon kind charge rng)))))

    (define (raw-damage c weapon kind charge rng)
      (let* ((range (weapon-range weapon kind))
             (lo (car range))
             (hi (cdr range))
             (ch (clamp charge 0.0 1.0))
             (base (+ lo (* (- hi lo) ch)))
             (str-mult (+ 0.5 (/ (character-attribute c 'strength) 100)))
             (jitter (+ 0.9 (* 0.2 (rng-float! rng)))))
        (* base str-mult jitter (weapon-condition weapon))))

    ;; Damage of an arrow loosed at the given draw in [0.0, 1.0]; arrow-damage is what
    ;; the arrow itself adds. Arrows never roll to hit, so Marksman counts here instead.
    (define (bow-damage c weapon draw rng arrow-damage)
      (max 1 (exact (round (* (+ arrow-damage (raw-damage c weapon 'thrust draw rng))
                              (clamp draw 0.0 1.0)
                              (+ 0.5 (/ (character-skill c 'marksman) 100))
                              (+ 0.8 (/ (weapon-weight weapon) 22.5)))))))

    ;; Share of a full draw gained per second; 0.8 for a plain bow at Marksman 30.
    (define (draw-rate c weapon)
      (* 0.8 (weapon-speed weapon)
         (+ 0.7 (/ (character-skill c 'marksman) 100))
         (/ 9.0 (+ 4.5 (weapon-weight weapon)))))

    ;; Hit chance using the weapon's skill class (with safe fallback) and traits.
    (define (weapon-hit-chance c weapon defense)
      (let ((skill (safe-skill c (weapon-skill weapon) 'blade))
            (sight-bonus (if (weapon-has-trait? weapon 'true-sight) 8 0)))
        (clamp (exact (round (- (* (+ hit-base skill sight-bonus (attr/ c 'agility 5) (attr/ c 'luck 10))
                                   (fatigue-term c))
                                defense)))
               5 95)))

    ;; The highest weapon skill; among equals, the earliest the class names.
    (define (best-weapon-skill c)
      (let* ((cls (character-class c))
             (rank (lambda (s) (character-skill c s))))
        (let loop ((ss (append (class-majors cls) (class-minors cls) weapon-skills)) (best #f))
          (cond ((null? ss) best)
                ((and (memq (car ss) weapon-skills)
                      (or (not best) (> (rank (car ss)) (rank best))))
                 (loop (cdr ss) (car ss)))
                (else (loop (cdr ss) best))))))

    ;; Fatigue cost for releasing a directional weapon swing at the given charge.
    (define (charge-fatigue weapon charge)
      (+ 2 (* swing-fatigue
              (+ 0.5 (* 0.5 (clamp charge 0.0 1.0)))
              (+ 0.7 (/ (weapon-weight weapon) 20.0)))))

    ;; Starting mail; better worn by the practiced.
    (define (armor-rating c)
      (* 8 (/ (character-skill c 'armor) 30)))

    (define (absorb-damage damage rating)
      (max 1 (exact (round (/ (* damage damage) (+ damage rating))))))

    ;; Damage left after racial and birthsign traits. who is a character or a list of
    ;; traits. kinds lists what the harm is made of: magic, poison, fire, or blow for
    ;; steel, teeth, and arrows.
    (define (resist-damage who damage kinds)
      (define traits (if (character? who) (character-traits who) who))
      (define (factor kind trait scale)
        (if (and (memq kind kinds) (memq trait traits)) scale 1))
      (max 1 (exact (round (* damage
                              (factor 'magic 'spell-resistance 3/5)
                              (factor 'magic 'tender-ears 5/4)
                              (factor 'blow 'soft-belly 6/5)
                              (factor 'poison 'poison-resistance 1/2)
                              (factor 'fire 'fire-weakness 5/4))))))

    ;; Chance a foe with the given attack skill strikes the character.
    (define (defense-chance c attack)
      (clamp (exact (round (- attack (* (+ (attr/ c 'agility 5) (attr/ c 'luck 10))
                                        (fatigue-term c)))))
             5 95))

    ;; Chance to deflect an incoming strike using block (or armor before #62 merges).
    (define (block-chance c shield-bonus)
      (let ((block-skill (safe-skill c 'block 'armor)))
        (clamp (exact (round (* (+ (* 0.5 block-skill)
                                   (attr/ c 'agility 5)
                                   (attr/ c 'luck 10)
                                   shield-bonus)
                                (fatigue-term c))))
               0 75)))

    ;; A heavy blow dealing at least 25% of max HP staggers the target.
    (define (stagger-hit? damage max-hp)
      (and (> max-hp 0) (> damage 0) (>= (* damage 4) max-hp)))

    (define (cast-chance c spell)
      (clamp (exact (round (* (- (+ (* 2 (character-skill c (spell-school spell)))
                                    (attr/ c 'willpower 5) (attr/ c 'luck 10))
                                 (spell-cost spell))
                              (fatigue-term c))))
             0 100))

    (define (roll! rng chance)
      (< (rng-int! rng 0 99) chance))

    (define (fatigue-regen c)
      (+ 3 (attr/ c 'endurance 10)))

    ;; Fatigue a sprint costs per second. Even a master's cost outruns the best recovery.
    (define (sprint-fatigue c)
      (- 28 (* 0.1 (character-skill c 'athletics))))))
