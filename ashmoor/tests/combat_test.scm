(import (scheme base) (scheme inexact) (check) (ashmoor rng) (ashmoor character)
        (ashmoor weapons) (ashmoor combat) (ashmoor world) (ashmoor creature))

(define ashguard (make-character (car classes)))
(define emberwright (make-character (cadr classes)))
(define cinder-dart (car spells))

;; (15 + 30 + 8 + 4) * 1.25 - 5
(check-equal "rested swing" 66 (melee-chance ashguard 5))
(check-equal "chance floors at 5" 5 (melee-chance ashguard 500))
(check-equal "chance caps at 95" 95 (melee-chance ashguard -500))

(let ((tired (make-character (car classes))))
  (character-fatigue-set! tired 0)
  (check-true "tired arms miss more" (< (melee-chance tired 5) (melee-chance ashguard 5))))

(check-equal "armor absorbs" 2 (absorb-damage 5 8))
(check-equal "always at least 1" 1 (absorb-damage 1 100))
(check-equal "no armor, full damage" 7 (absorb-damage 7 0))
(check-near "mail rating" 8 (armor-rating ashguard))

(check-true "battlemages cast more surely"
            (> (cast-chance emberwright cinder-dart) (cast-chance ashguard cinder-dart)))
;; (2 * 30 + 50 / 5 + 40 / 10 - 10) * 1.25
(check-equal "emberwright dart" 80 (cast-chance emberwright cinder-dart))

(check-true "damage in range"
            (let ((rng (make-rng 3)))
              (let loop ((i 0))
                (or (= i 50)
                    (let ((d (melee-damage ashguard rng)))
                      (and (<= 3 d 9) (loop (+ i 1))))))))

(check-true "rolls are seeded"
            (equal? (map (lambda (i) (roll! (make-rng 11) 50)) '(1 2 3))
                    (map (lambda (i) (roll! (make-rng 11) 50)) '(1 2 3))))
(check-false "0% never lands" (roll! (make-rng 4) 0))
(check-true "100% always lands" (roll! (make-rng 4) 100))

;; Directional strike selection
(check-equal "standing still chops" 'chop (strike-kind 0 0))
(check-equal "forward thrusts" 'thrust (strike-kind 1 0))
(check-equal "backward thrusts" 'thrust (strike-kind -1 0))
(check-equal "strafing left slashes" 'slash (strike-kind 0 -1))
(check-equal "strafing right slashes" 'slash (strike-kind 0 1))
(check-equal "diagonal strafe slashes" 'slash (strike-kind 1 1))

;; Directional charged weapon damage
(let ((spear (find-weapon 'whalers-bone-spear))
      (mace (find-weapon 'iron-claw-mace)))
  (check-true "charged attack beats quick tap"
              (> (weapon-damage ashguard spear 'thrust 1.0 (make-rng 7))
                 (weapon-damage ashguard spear 'thrust 0.0 (make-rng 7))))
  (check-true "spear thrust beats spear chop"
              (> (weapon-damage ashguard spear 'thrust 1.0 (make-rng 7))
                 (weapon-damage ashguard spear 'chop 1.0 (make-rng 7))))
  (check-true "mace chop beats mace thrust"
              (> (weapon-damage ashguard mace 'chop 1.0 (make-rng 7))
                 (weapon-damage ashguard mace 'thrust 1.0 (make-rng 7))))
  (check-equal "charge clamps below 0"
               (weapon-damage ashguard spear 'thrust 0.0 (make-rng 13))
               (weapon-damage ashguard spear 'thrust -2.0 (make-rng 13)))
  (check-equal "charge clamps above 1"
               (weapon-damage ashguard spear 'thrust 1.0 (make-rng 13))
               (weapon-damage ashguard spear 'thrust 3.0 (make-rng 13)))
  (check-equal "weapon-damage is seeded"
               (weapon-damage ashguard spear 'thrust 0.75 (make-rng 19))
               (weapon-damage ashguard spear 'thrust 0.75 (make-rng 19)))
  (check-true "strength raises weapon damage"
              (> (weapon-damage ashguard mace 'chop 1.0 (make-rng 5))
                 (weapon-damage emberwright mace 'chop 1.0 (make-rng 5))))
  (check-true "charged swing costs more fatigue"
              (> (charge-fatigue mace 1.0) (charge-fatigue mace 0.0)))
  (check-true "heavier weapon costs more fatigue"
              (> (charge-fatigue mace 0.5) (charge-fatigue spear 0.5))))

;; Weapon hit chance with safe skill fallback and traits
(check-equal "mundane blade matches melee-chance"
             (melee-chance ashguard 5)
             (weapon-hit-chance ashguard starting-weapon 5))

(let ((eye-blade (graft-weapon 'longsword 'brass-shrine 'ash-iron 'vitreous-eye))
      (tired (make-character (car classes))))
  (character-fatigue-set! tired 0)
  (check-true "true-sight improves hit chance"
              (> (weapon-hit-chance ashguard eye-blade 5)
                 (weapon-hit-chance ashguard starting-weapon 5)))
  (check-true "tired weapon swing misses more"
              (< (weapon-hit-chance tired starting-weapon 5)
                 (weapon-hit-chance ashguard starting-weapon 5)))
  (check-equal "weapon-hit-chance floors at 5" 5 (weapon-hit-chance ashguard eye-blade 500))
  (check-equal "weapon-hit-chance caps at 95" 95 (weapon-hit-chance ashguard eye-blade -500))
  ;; All shop weapon skill classes resolve safely before #62 expands skills.
  (check-true "all shop weapons compute hit chance safely"
              (let loop ((ws shop-weapons))
                (or (null? ws)
                    (let ((ch (weapon-hit-chance ashguard (car ws) 10)))
                      (and (<= 5 ch 95) (loop (cdr ws))))))))

;; Block chance & stagger threshold
(let ((tired (make-character (car classes))))
  (character-fatigue-set! tired 0)
  (check-true "shield improves block chance"
              (> (block-chance ashguard 15) (block-chance ashguard 0)))
  (check-true "tired blocker deflects less"
              (< (block-chance tired 10) (block-chance ashguard 10)))
  (check-equal "block chance caps at 75" 75 (block-chance ashguard 500))
  (check-equal "block chance floors at 0" 0 (block-chance ashguard -500)))

(check-true "25% damage staggers" (stagger-hit? 10 40))
(check-true "over 25% staggers" (stagger-hit? 15 40))
(check-false "under 25% does not stagger" (stagger-hit? 9 40))
(check-false "zero damage does not stagger" (stagger-hit? 0 40))
(check-false "zero max-hp does not stagger" (stagger-hit? 5 0))

;; Lovecraftian bestiary, harvesting, windup telegraphing, and stagger
(define open-arena
  (parse-world 'dungeon "Arena"
               '("#########"
                 "#.......#"
                 "#.......#"
                 "#.......#"
                 "#.......#"
                 "#.......#"
                 "#.......#"
                 "#.......#"
                 "#########")))

(define expected-species
  '(rat skeleton wight
    gulp-hound chitin-stalker lantern-maw mire-shoggoth
    sunken-thrall pale-choirist ocular-sentinel hollow-choir))

(check-true "all legacy and Lovecraftian species present"
            (let loop ((ks expected-species))
              (or (null? ks)
                  (and (assq (car ks) creature-kinds)
                       (let* ((cr (make-creature (car ks) 4.5 4.5))
                              (drops (creature-drops cr)))
                         (and (creature? cr)
                              (creature-alive? cr)
                              (not (creature-harvested? cr))
                              (not (creature-winding? cr))
                              (not (creature-staggered? cr))
                              (> (creature-windup-duration cr) 0)
                              (pair? drops)
                              (let dloop ((ds drops))
                                (or (null? ds)
                                    (and (organ-part? (find-organ-part (car ds)))
                                         (dloop (cdr ds)))))))
                       (loop (cdr ks))))))

;; Harvesting lifecycle & end-to-end graft from harvested parts
(let ((hound (make-creature 'gulp-hound 4.5 4.5))
      (stalker (make-creature 'chitin-stalker 4.5 4.5)))
  (check-equal "cannot harvest alive creature" '() (creature-harvest! hound))
  (check-false "alive harvest leaves flag false" (creature-harvested? hound))
  (creature-hurt! hound 999)
  (check-false "hound slain" (creature-alive? hound))
  (let ((h-drops (creature-harvest! hound)))
    (check-equal "hound drops gaping-maw" '(gaping-maw) h-drops)
    (check-true "hound marked harvested" (creature-harvested? hound))
    (check-equal "repeat harvest returns empty" '() (creature-harvest! hound))
    (creature-hurt! stalker 999)
    (let* ((s-drops (creature-harvest! stalker))
           (forged (graft-weapon 'longsword (car h-drops) (car s-drops) 'none)))
      (check-equal "grafted from harvested parts" "Gulp-Hilt Mandible Blade" (weapon-name forged)))))

;; Windup telegraphing & dodge during windup
(let ((cr (make-creature 'gulp-hound 4.5 4.5)))
  ;; First step while player is close wakes creature and waits out initial 0.5s cooldown.
  (check-false "wakes without instant hit" (creature-update! cr 0.1 open-arena 5.0 4.5))
  (check-false "still cooling down" (creature-update! cr 0.4 open-arena 5.0 4.5))
  ;; Next step starts telegraphed windup instead of hitting immediately.
  (check-false "begins windup" (creature-update! cr 0.1 open-arena 5.0 4.5))
  (check-true "is winding up" (creature-winding? cr))
  ;; Stepping slightly before windup finishes stays telegraphed.
  (check-false "still winding up" (creature-update! cr 0.2 open-arena 5.0 4.5))
  (check-true "still winding flag set" (creature-winding? cr))
  ;; Completing windup in reach lands the strike.
  (check-true "windup strike lands" (creature-update! cr 0.2 open-arena 5.0 4.5))
  (check-false "windup cleared after strike" (creature-winding? cr)))

(let ((cr (make-creature 'lantern-maw 4.5 4.5)))
  (creature-update! cr 0.6 open-arena 5.0 4.5)
  (creature-update! cr 0.1 open-arena 5.0 4.5)
  (check-true "lantern-maw winding" (creature-winding? cr))
  ;; Player steps well out of reach before the windup resolves.
  (check-false "dodge avoids windup strike" (creature-update! cr 0.7 open-arena 7.5 4.5))
  (check-false "windup cleared after whiff" (creature-winding? cr)))

;; Stagger interrupts windup, halts movement, and recovers after timer expires
(let ((cr (make-creature 'ocular-sentinel 4.5 4.5)))
  (creature-update! cr 0.6 open-arena 5.0 4.5)
  (creature-update! cr 0.1 open-arena 5.0 4.5)
  (check-true "sentinel winding before stagger" (creature-winding? cr))
  (creature-stagger! cr 0.5)
  (check-true "sentinel staggered" (creature-staggered? cr))
  (check-false "stagger cancels windup" (creature-winding? cr))
  (let ((x0 (creature-x cr)))
    (check-false "staggered cannot strike or move" (creature-update! cr 0.2 open-arena 7.0 4.5))
    (check-equal "staggered stays in place" x0 (creature-x cr)))
  (creature-update! cr 0.4 open-arena 7.0 4.5)
  (check-false "stagger expires" (creature-staggered? cr))
  (let ((x1 (creature-x cr)))
    (creature-update! cr 0.2 open-arena 7.0 4.5)
    (check-true "resumes chasing after stagger" (> (creature-x cr) x1))))

;; Frenzy ticks down on update, dies with the creature, and never lands on a corpse.
(let ((cr (make-creature 'skeleton 4.5 4.5)))
  (check-equal "calm by default" 0.0 (creature-frenzy cr))
  (check-false "not frenzied by default" (creature-frenzied? cr))
  (creature-frenzy! cr 1.0)
  (check-true "frenzied" (creature-frenzied? cr))
  (creature-frenzy! cr 0.5)
  (check-near "a shorter frenzy does not cut a longer one" 1.0 (creature-frenzy cr))
  (creature-stagger! cr 0.6)
  (creature-update! cr 0.4 open-arena 5.0 4.5)
  (check-near "frenzy ticks while staggered" 0.6 (creature-frenzy cr))
  (creature-update! cr 0.7 open-arena 5.0 4.5)
  (check-false "frenzy expires" (creature-frenzied? cr))
  (creature-frenzy! cr 5.0)
  (creature-hurt! cr 999)
  (check-false "death ends frenzy" (creature-frenzied? cr))
  (creature-frenzy! cr 5.0)
  (check-false "corpses cannot be frenzied" (creature-frenzied? cr)))

;; Special attacks: each horror telegraphs its own, then reports it via creature-event.
(define (dist-to cr x y)
  (sqrt (+ (square (- (creature-x cr) x)) (square (- (creature-y cr) y)))))

;; Steps until pred holds; #f if it never does within n frames.
(define (step-until! cr px py n pred)
  (let loop ((i 0))
    (cond ((pred cr) #t)
          ((= i n) #f)
          (else (creature-update! cr 1/60 open-arena px py) (loop (+ i 1))))))

(define (winds-up? kind x px)
  (let ((cr (make-creature kind x 4.5)))
    (and (step-until! cr px 4.5 240 creature-special) (creature-special cr))))

(check-equal "legacy foes have no special" #f (winds-up? 'skeleton 1.5 6.5))
(check-equal "hound crouches" 'pounce (winds-up? 'gulp-hound 1.5 7.0))
(check-equal "maw gathers bile" 'enemy-bile (winds-up? 'lantern-maw 1.5 6.5))
(check-equal "shoggoth gathers bile" 'enemy-bile (winds-up? 'mire-shoggoth 1.5 6.5))
(check-equal "sentinel focuses" 'gaze-orb (winds-up? 'ocular-sentinel 1.5 6.5))
(check-equal "choirist inhales" 'hymn (winds-up? 'pale-choirist 2.5 4.5))
(check-equal "hollow choir inhales" 'hymn (winds-up? 'hollow-choir 2.5 4.5))

;; Pounce: rooted crouch, then a dash far beyond walking pace.
(let ((cr (make-creature 'gulp-hound 1.5 4.5)))
  (check-true "hound crouches in range"
              (step-until! cr 7.0 4.5 240 (lambda (c) (eq? (creature-special c) 'pounce))))
  (let ((x0 (creature-x cr)))
    (check-true "pounces at mid range" (<= 2.0 (dist-to cr 7.0 4.5) 4.0))
    (creature-update! cr 0.1 open-arena 7.0 4.5)
    (check-equal "crouch holds still" x0 (creature-x cr))
    (let loop ((i 0) (hit? #f))
      (if (or hit? (= i 60))
          (begin
            (check-true "pounce lands as a strike" hit?)
            (check-true "pounce closes distance" (> (- (creature-x cr) x0) 1.5)))
          (loop (+ i 1) (creature-update! cr 1/60 open-arena 7.0 4.5))))))

;; The leap is aimed at takeoff, so a sidestep makes it miss.
(let ((cr (make-creature 'gulp-hound 1.5 4.5)))
  (step-until! cr 7.0 4.5 240 creature-special)
  (step-until! cr 7.0 4.5 60 (lambda (c) (not (creature-special c))))
  (let loop ((i 0) (hit? #f))
    (if (= i 18)
        (check-false "sidestepped pounce misses" hit?)
        (loop (+ i 1) (or (creature-update! cr 1/60 open-arena 7.0 7.4) hit?)))))

;; Walls stop a pounce even on a slow frame.
(let ((cr (make-creature 'gulp-hound 4.5 4.5)))
  (step-until! cr 7.4 4.5 240 creature-special)
  (creature-update! cr 1.0 open-arena 7.4 4.5)
  (creature-update! cr 1.0 open-arena 7.4 7.4)
  (check-false "pounce stays out of walls" (solid? open-arena (creature-x cr) (creature-y cr))))

;; Ranged specials are released once, and never count as a melee strike.
(for-each
  (lambda (kind)
    (let ((cr (make-creature kind 1.5 4.5)))
      (step-until! cr 6.5 4.5 240 creature-special)
      (let ((special (creature-special cr)))
        (check-false "release is not a melee hit" (creature-update! cr 1.0 open-arena 6.5 4.5))
        (check-equal "release reports the special" special (creature-event cr))
        (creature-update! cr 1/60 open-arena 6.5 4.5)
        (check-false "event lasts one update" (creature-event cr))
        (check-false "special goes on cooldown" (creature-special cr)))))
  '(lantern-maw mire-shoggoth ocular-sentinel))

(define split-arena
  (parse-world 'dungeon "Split" '("#########" "#...#...#" "#########")))
(let ((cr (make-creature 'lantern-maw 1.5 1.5)))
  (creature-hurt! cr 1)
  (do ((i 0 (+ i 1))) ((= i 240)) (creature-update! cr 1/60 split-arena 7.0 1.5))
  (check-false "no spitting through walls" (creature-special cr)))

;; Stagger interrupts a hymn, and the choir must wait to try again.
(for-each
  (lambda (kind)
    (let ((cr (make-creature kind 2.5 4.5)))
      (check-true "hymn begins"
                  (step-until! cr 4.5 4.5 240 (lambda (c) (eq? (creature-special c) 'hymn))))
      (creature-stagger! cr 0.5)
      (check-false "stagger ends the hymn" (creature-special cr))
      (check-false "stagger ends the telegraph" (creature-winding? cr))
      (let loop ((i 0) (sang? #f))
        (if (= i 150)
            (check-false "interrupted hymn never sounds" sang?)
            (begin
              (creature-update! cr 1/60 open-arena 4.5 4.5)
              (loop (+ i 1) (or sang? (eq? (creature-event cr) 'hymn))))))))
  '(pale-choirist hollow-choir))
;; Frenzy leaves the pounce but silences attacks that could only strike the player.
(for-each
  (lambda (entry)
    (let ((cr (make-creature (car entry) 1.5 4.5)))
      (creature-frenzy! cr 60)
      (check-equal "special while frenzied" (cdr entry)
                   (and (step-until! cr 7.0 4.5 600 creature-special) (creature-special cr)))))
  '((gulp-hound . pounce) (lantern-maw . #f) (ocular-sentinel . #f) (pale-choirist . #f)))


(check-done)
