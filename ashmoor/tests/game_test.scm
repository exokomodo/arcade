(import (scheme base) (scheme cxr) (scheme inexact) (check)
        (ashmoor world) (ashmoor character) (ashmoor creature) (ashmoor game))

(define pi (* 4 (atan 1)))
(define north (* -0.5 pi))
(define south (* 0.5 pi))

(define (press! g . keys) (for-each (lambda (k) (game-key! g k)) keys))

(define (find-item g kind)
  (let loop ((its (game-items g)))
    (cond ((null? its) #f)
          ((eq? (item-kind (car its)) kind) (car its))
          (else (loop (cdr its))))))

(define g (make-game))
(check-equal "starts on the title" 'title (game-state g))
(press! g #\4 #\2 'return)
(check-equal "seed typed" 42 (game-seed g))
(check-equal "then character creation" 'chargen (game-state g))
(press! g 'down 'up 'return)
(check-equal "exploring" 'explore (game-state g))
(check-equal "as an Ashguard" "Ashguard" (class-name (character-class (game-character g))))
(check-true "in town" (eq? (game-world g) (game-town g)))
(check-equal "no creatures in town" '() (game-creatures g))

;; Walking north for a second from the spawn.
(let ((y0 (game-py g)))
  (do ((i 0 (+ i 1))) ((= i 60)) (game-update! g 1/60 1 0 0))
  (check-true "walked north" (< (game-py g) (- y0 2)))
  (check-near "kept to the column" 11.5 (game-px g)))
(check-true "time passes" (> (game-hours g) 9.0))

;; Ilsa Marrow gives the quest.
(game-teleport! g 9.5 6.0 north)
(check-equal "prompt to talk" "E: Talk to Ilsa Marrow" (game-prompt g))
(press! g 'e)
(check-equal "talking" 'dialogue (game-state g))
(press! g 'down 'return)
(check-equal "quest taken" 10 (game-quest-stage g))
(check-equal "journal entry" 1 (length (game-journal g)))
(press! g 'escape)
(check-equal "done talking" 'explore (game-state g))

;; Into the barrow.
(game-teleport! g 11.5 14.5 south)
(check-equal "prompt at the door" "E: Enter Vel Aruun Barrow" (game-prompt g))
(press! g 'e)
(check-true "in the barrow" (eq? (game-world g) (game-dungeon g)))
(check-true "creatures below" (> (length (game-creatures g)) 1))
(check-true "the wight waits"
            (let loop ((cs (game-creatures g)))
              (and (pair? cs) (or (eq? (creature-kind (car cs)) 'wight) (loop (cdr cs))))))

(let ((relic (find-item g 'reliquary)))
  (game-teleport! g (- (item-x relic) 0.3) (item-y relic) 0)
  (check-equal "prompt to take" "E: Take the Ember Reliquary" (game-prompt g))
  (press! g 'e)
  (check-true "reliquary in hand" (game-has-reliquary? g))
  (check-false "gone from the floor" (find-item g 'reliquary))
  (check-equal "journal updated" 20 (game-quest-stage g)))

(let ((d (game-dungeon g)))
  (game-teleport! g (world-spawn-x d) (world-spawn-y d) (+ pi (world-spawn-angle d)))
  (check-equal "prompt at the stairs" "E: Climb back to Cinderfell" (game-prompt g))
  (press! g 'e)
  (check-true "back in town" (eq? (game-world g) (game-town g)))
  (check-equal "outside the door" '(11.5 14.5) (list (game-px g) (game-py g))))

;; Returning the reliquary.
(game-teleport! g 9.5 6.0 north)
(press! g 'e 'down 'down 'return)
(check-equal "quest done" 30 (game-quest-stage g))
(check-false "reliquary handed over" (game-has-reliquary? g))
(check-equal "paid" 125 (character-gold (game-character g)))
(press! g 'escape)

;; Screens.
(press! g 'j)
(check-equal "journal open" 'journal (game-state g))
(press! g 'j 'c)
(check-equal "sheet open" 'sheet (game-state g))
(press! g 'escape 'escape)
(check-equal "paused" 'paused (game-state g))
(press! g 'return)

;; Resting in town is safe and passes eight hours.
(let ((h (game-hours g)))
  (press! g 'r)
  (check-near "slept" (+ h 8) (game-hours g)))

;; Potions.
(hurt! (game-character g) 40)
(press! g 'q)
(check-equal "potion heals" 40 (character-health (game-character g)))
(check-equal "potion used" 0 (game-potions g))

;; Ten skill increases, then sleep on it.
(do ((i 0 (+ i 1))) ((= i 10)) (exercise! (game-character g) 'blade 1000))
(press! g 'r)
(check-equal "resting brings the level-up" 'levelup (game-state g))
(press! g 'return 'down 'return 'down 'return)
(check-equal "leveled" 2 (character-level (game-character g)))
(check-equal "strength x5" 55 (character-attribute (game-character g) 'strength))
(check-equal "back to the moor" 'explore (game-state g))

;; A fight in the barrow: swing at the nearest creature until it falls.
(game-teleport! g 11.5 14.5 south)
(press! g 'e)
(let* ((cr (let loop ((cs (game-creatures g)) (best #f))
             (cond ((null? cs) best)
                   ((eq? (creature-kind (car cs)) 'wight) (loop (cdr cs) best))
                   (else (loop (cdr cs) (car cs))))))
       (blade (character-skill (game-character g) 'blade)))
  (let fight ((n 0))
    (when (and (< n 400) (creature-alive? cr) (eq? (game-state g) 'explore))
      (game-teleport! g (- (creature-x cr) 0.8) (creature-y cr) 0)
      (press! g 'space)
      (game-update! g 1/10 0 0 0)
      (fight (+ n 1))))
  (check-false "the foe falls" (creature-alive? cr))
  (check-equal "counted" 1 (game-kills g))
  (check-true "practice with the blade"
              (or (> (character-skill (game-character g) 'blade) blade)
                  (> (character-skill-xp (game-character g) 'blade) 0))))

;; Death.
(hurt! (game-character g) 1000)
(game-update! g 1/60 0 0 0)
(check-equal "died" 'dead (game-state g))
(press! g 'return)
(check-equal "back to the title" 'title (game-state g))

(check-equal "clock text" "Day 2, 05:07" (hours->clock 29.12))

(check-done)
