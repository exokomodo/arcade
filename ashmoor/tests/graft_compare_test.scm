;; The Graft Bench beside the equipped weapon: numbers, traits, skill, and fit.
;; include resolves against the runfiles root, where Bazel runs tests.
(import (scheme base) (check) (only (ashmoor game_state) set-state! %graft-row-set! %weapons-set!))
(include "ashmoor/main.scm")

(define drawn '()) ; (string x y scale red green blue)
(define base-text text)
(set! text (lambda (str x y scale r g b a)
             (set! drawn (cons (list str x y scale r g b) drawn))
             (base-text str x y scale r g b a)))
(define (draw!)
  (set! drawn '())
  (km-draw))
(define (drew str) (assoc str drawn))

(define (row label) (assoc label (game-graft-comparison game)))

(km-init)
(start-run! game 42 (car classes))
(for-each (lambda (id) (game-add-organ! game id))
          '(gaping-maw coiled-tendril serrated-mandible rib-spine hollow-bell))
(game-teleport! game 109.5 111.8 (* -0.5 pi))
(game-key! game 'e)
(game-key! game 'return)
(check-equal "at the bench" 'graft (game-state game))

;; Rows are (label graft-text delta quality equipped-text).
(define sword (game-weapon game))
(define maw-blade (graft-weapon 'longsword 'gaping-maw 'serrated-mandible 'hollow-bell))
(check-equal "chop" '("Chop" "8-20" 6.5 1 "4-11") (row "Chop"))
(check-equal "reach is rounded" '("Reach" "1.65" 0.15 1 "1.5") (row "Reach"))
(check-equal "slower is worse" '("Speed" "0.95" -0.05 -1 "1") (row "Speed"))
(check-equal "heavier is worse" '("Weight" "11.5" 3.5 -1 "8") (row "Weight"))
(define blade-level (character-skill (game-character game) 'blade))
(check-equal "one skill" (list "Skill" (string-append "Blade " (number->string blade-level)) 0 0
                               (string-append "Blade " (number->string blade-level)))
             (row "Skill"))

(draw!)
(for-each (lambda (s) (check-true s (drew s)))
          '("+6.5 avg" "-0.05" "+3.5" "+Leech" "+Bleed" "Ash-Iron Longsword"
            "Bell-Crowned Gulp-Hilt Mandible Blade"))
(check-false "gains and losses differ in color"
             (equal? (list-tail (drew "+6.5 avg") 4) (list-tail (drew "-0.05") 4)))

;; Every part changes the comparison.
(for-each
  (lambda (i)
    (let ((before (game-graft-comparison game)))
      (%graft-row-set! game i)
      (game-key! game 'right)
      (check-false (list "row" i "updates") (equal? before (game-graft-comparison game)))
      (game-key! game 'left)
      (check-equal (list "row" i "restores") before (game-graft-comparison game))))
  '(0 1 2 3))

;; Another skill is pointed out with both levels.
(define (pick-base! base)
  (%graft-row-set! game 0)
  (let loop ()
    (unless (eq? base (list-ref game-graft-bases (game-graft-base-index game)))
      (game-key! game 'right)
      (loop))))
(define (set-skill! skill level)
  (let loop ()
    (when (< (character-skill (game-character game) skill) level)
      (exercise! (game-character game) skill 100)
      (loop))))
(pick-base! 'mace)
(define blunt-level (character-skill (game-character game) 'blunt))
(check-equal "both levels"
             (list "Skill" (string-append "Blunt " (number->string blunt-level))
                   (- blunt-level blade-level) (if (< blunt-level blade-level) -1 1)
                   (string-append "Blade " (number->string blade-level)))
             (row "Skill"))
(draw!)
(check-true "warned" (drew "Different skill: your lower level hurts your aim."))
(set-skill! 'blunt (+ blade-level 1))
(draw!)
(check-true "praised" (drew "Different skill: your higher level helps you hit."))
(pick-base! 'longsword)

;; Traits already held are unmarked, and the ones given up are marked on the old weapon.
(game-equip-weapon! game (find-weapon 'gullet-mandible-blade))
(draw!)
(check-true "kept" (drew "Leech"))
(check-true "lost" (drew "-Caustic"))
(check-true "gained" (drew "+Siphon"))

;; A graft with the equipped weapon's ID is compared by its numbers.
(game-equip-weapon! game maw-blade)
(check-true "no change" (let loop ((rows (game-graft-comparison game)))
                          (or (null? rows)
                              (and (equal? 0 (list-ref (car rows) 2))
                                   (equal? (cadr (car rows)) (list-ref (car rows) 4))
                                   (loop (cdr rows))))))
(draw!)
(check-true "same" (drew "same"))
(check-true "said so" (drew "You already hold this weapon."))
(check-true "traits kept" (drew "Leech"))
(check-false "none gained" (drew "+Leech"))
(set-state! game 'explore)
(game-equip-weapon! game sword)
(%weapons-set! game (list sword))
(define worn-blade ; same ID, other numbers, as an old save may hold
  (make-weapon (weapon-id maw-blade) (weapon-name maw-blade) 'blade '(7 . 19) '(8 . 19) '(4 . 13)
               1.65 0.95 11.5 200 '(leech) 'gaping-maw 'serrated-mandible 'hollow-bell))
(game-equip-weapon! game worn-blade)
(set-state! game 'graft)
(check-equal "real difference" '("Chop" "8-20" 1 1 "7-19") (row "Chop"))

;; All text stays inside its box, for the longest names against each other.
(define (check-fit w h)
  (set! km/width (lambda () w))
  (set! km/height (lambda () h))
  (draw!)
  (let* ((box (graft-compare-rect game w h)) (x (car box)) (y (cadr box))
         (right (+ x (caddr box))) (bottom (+ y (cadddr box))) (inside 0))
    (for-each
      (lambda (d)
        (when (and (>= (cadr d) x) (>= (caddr d) y) (< (caddr d) bottom))
          (set! inside (+ inside 1))
          (let ((end (+ (cadr d) (* 6 (cadddr d) (string-length (car d))))))
            (check-true (list w (car d) 'fits)
                        (and (<= end right) (<= (+ (caddr d) (* 8 (cadddr d))) bottom)))
            (for-each
              (lambda (o)
                (check-false (list w (car d) 'overlaps (car o))
                             (and (= (caddr o) (caddr d)) (> (cadr o) (cadr d)) (< (cadr o) end))))
              drawn))))
      drawn)
    (check-true "text in the box" (> inside 30))))
(set-skill! 'short-blade 100)
(set-skill! 'marksman 100)
(for-each
  (lambda (equipped)
    (%weapons-set! game (list sword))
    (game-equip-weapon! game equipped)
    (for-each
      (lambda (base)
        (pick-base! base)
        (for-each (lambda (size) (check-fit (car size) (cdr size))) '((960 . 540) (1920 . 1080))))
      game-graft-bases))
  (list sword
        (graft-weapon 'dirk 'coiled-tendril 'serrated-mandible 'hollow-bell)
        (graft-weapon 'bow 'coiled-tendril 'serrated-mandible 'hollow-bell)
        (graft-weapon 'staff 'gaping-maw 'serrated-mandible 'hollow-bell)))
;; Longest graft name, too.
(%graft-row-set! game 1)
(game-key! game 'right)
(check-equal "longest name" 40
             (string-length (weapon-name (begin (pick-base! 'staff) (game-graft-preview game)))))
(check-fit 960 540)
(check-fit 1920 1080)

(check-done)
