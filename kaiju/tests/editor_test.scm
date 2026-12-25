;; Drives the kaiju editor UI and verifies live build effects in the cartridge.
(import (scheme base) (scheme inexact) (scheme load) (check) (kaiju sphere) (kaiju world) (kaiju attack) (kaiju army) (kaiju space) (kaiju rival) (kaiju build))
(load "kaiju/tests/driver.scm")

(define pressed '())
(define mouse-x 0.0)
(define mouse-y 0.0)
(define mouse-click? #f)
(define mouse-down? #f)
(set! km/key-pressed? (lambda (k) (and (memv k pressed) #t)))
(set! km/mouse-x (lambda () mouse-x))
(set! km/mouse-y (lambda () mouse-y))
(set! km/mouse-pressed? (lambda (b) (and mouse-click? (= b 0))))
(set! km/mouse-down? (lambda (b) (and mouse-down? (= b 0))))

(define (tap-key! k)
  (set! pressed (list k))
  (km-update (/ 1.0 60.0))
  (set! pressed '()))

(define (click-rect! rc)
  (set! mouse-x (+ (vector-ref rc 0) (* 0.5 (vector-ref rc 2))))
  (set! mouse-y (+ (vector-ref rc 1) (* 0.5 (vector-ref rc 3))))
  (set! mouse-click? #t)
  (set! mouse-down? #t)
  (km-update (/ 1.0 60.0))
  (set! mouse-click? #f)
  (set! mouse-down? #f))

;; Open editor with C (99), confirm world pauses while W is held.
(grow-to! 8.0)
(let ((pos-before (frame-up frame))
      (now-before now))
  (tap-key! 99)
  (check-true "C opens editor" editor-open?)
  (run! 1.0 '(119))
  (check-true "position frozen while editing" (> (dot pos-before (frame-up frame)) 0.99999999))
  (check-near "game clock frozen while editing" now-before now))

;; Render all 4 tabs and click through them.
(define lay (ed-layout))
(do ((t 0 (+ t 1))) ((= t 4))
  (click-rect! (ed-tab-rect lay t))
  (check-equal "tab switched" t editor-tab)
  (km-draw))

;; Switch to PARTS tab (1) and equip scythes (row 1, col 1), allowed at Stage 1.
(click-rect! (ed-tab-rect lay 1))
(click-rect! (ed-part-rect lay 1 1))
(check-equal "scythes equipped" 'scythe (build-claws player-build))
(check-near "claw reach stat updated" 1.25 (stats-claw-reach player-stats))

;; Stage 2 part (wings, row 2, col 3) is blocked at Stage 1.
(click-rect! (ed-part-rect lay 2 3))
(check-equal "wings blocked at stage 1" 'plates (build-back player-build))

;; Grow to Stage 2 (30 m) and equip wings.
(grow-to! 30.0)
(click-rect! (ed-part-rect lay 2 3))
(check-equal "wings equipped at stage 2" 'wings (build-back player-build))
(check-true "glide stat enabled" (stats-glide? player-stats))

;; Undo via Z key and via UNDO button.
(tap-key! 122)
(check-equal "Z undoes wings" 'plates (build-back player-build))
(click-rect! (ed-util-rect lay 0))
(check-equal "UNDO button undoes scythes" 'standard (build-claws player-build))

;; Random stays within current stage budget.
(click-rect! (ed-util-rect lay 1))
(check-true "RANDOM build valid for stage" (build-valid? player-build (stage-of height)))

;; Preview moves animate and render cleanly.
(click-rect! (ed-preview-rect lay 0)) (run! 0.1 '()) (km-draw)
(click-rect! (ed-preview-rect lay 1)) (run! 0.1 '()) (km-draw)
(click-rect! (ed-preview-rect lay 2)) (run! 0.1 '()) (km-draw)

;; Close with Esc (27) and toggle with Tab (9) / C (99).
(tap-key! 27)
(check-false "Esc closes editor" editor-open?)
(tap-key! 9)
(check-true "Tab opens editor" editor-open?)
(tap-key! 99)
(check-false "C closes editor" editor-open?)

;; -- Live gameplay effect checks -----------------------------------------------------------
(grow-to! 8.0)
(set! split-budget 100000)
(define low (begin (go-to! town) (find (lambda (n) (and (building? n) (< 10.0 (thing-height (node-thing n)) 14.0))))))
(define (place! h kind-height bodies)
  (let* ((node low) (t (node-thing node)) (c (node-center node)))
    (thing-revive! t)
    (thing-height-set! t kind-height)
    (set! height h) (set! body-h h) (set! facing 0.0) (set! airborne? #f) (set! perched? #f)
    (set! rise 0.0) (set! gliding? #f) (set! down-until #f) (set! health 100.0) (set! meal 0.0)
    (set! fire full-gauge) (set! units '()) (set! alert 0.0)
    (set! frame (frame-walk (make-frame c (frame-ahead frame)) 0.0 -1.0
                            (/ (+ (* bodies h) (collision-radius node)) (planet-radius))))
    (set! feet (ground-here))
    (set! things (list node))))

;; 1. Scythe claws hit a tall building where default claws miss.
(set-player-build! default-build)
(place! 80.0 120.0 1.2)
(claw!)
(check-false "default claw misses at 1.2 bodies" (< (thing-height (node-thing low)) 120.0))
(set-player-build! (build-with-part default-build 'claws 'scythe))
(place! 80.0 120.0 1.2)
(claw!)
(check-true "scythe claw hits at 1.2 bodies" (< (thing-height (node-thing low)) 120.0))

;; 2. Glide wings slow fall when Space is held midair.
(set-player-build! (build-with-part default-build 'back 'wings))
(place! 40.0 10.0 9.0)
(set! airborne? #t)
(set! feet (+ feet 300.0))
(set! rise -100.0)
(run! 0.5 '())
(let ((fast-fall (abs rise)))
  (set! feet (+ (ground-here) 300.0))
  (set! rise -100.0)
  (run! 0.5 '(32))
  (check-true "gliding activates with Space held" gliding?)
  (check-true "glide wings slow fall speed" (< (abs rise) (* 0.5 fast-fall))))

;; 3. Carapace + Armor Crest reduce damage taken.
(set-player-build! default-build)
(place! 40.0 10.0 9.0)
(hurt! 40.0)
(let ((def-hp health))
  (set-player-build! (build-with-part (build-with-part default-build 'back 'shell) 'crest 'visor))
  (set! health 100.0)
  (hurt! 40.0)
  (check-true "armored build takes less damage" (> health def-hp)))

;; 4. Frost breath drains slower than fire and slows rivals.
(set-player-build! default-build)
(place! 40.0 10.0 9.0)
(run! 1.0 '(101))
(let ((fire-left (gauge-level fire)))
  (set-player-build! (build-with-part default-build 'breath 'frost))
  (place! 40.0 10.0 9.0)
  (set! rival (make-rival (frame-turn (frame-walk frame 0.0 1.0 (/ (* 1.0 40.0) (planet-radius))) pi) 40.0))
  (set! rival-slow-until -100.0)
  (run! 1.0 '(101))
  (check-true "frost drains gauge slower than fire" (> (gauge-level fire) fire-left))
  (check-true "frost slows rival" (> rival-slow-until now))
  (set! rival #f))

;; 5. Acid spray yields more growth from burning a building than fire.
(set-player-build! default-build)
(place! 16.0 13.0 1.0)
(run! 1.0 '(101))
(let ((fire-gain (+ meal (/ (- height 16.0) 16.0))))
  (set-player-build! (build-with-part default-build 'breath 'acid))
  (place! 16.0 13.0 1.0)
  (run! 1.0 '(101))
  (let ((acid-gain (+ meal (/ (- height 16.0) 16.0))))
    (check-true "acid yields more meal than fire" (> acid-gain fire-gain))))

;; 6. Raptor legs cover more ground than default biped.
(set-player-build! default-build)
(place! 40.0 10.0 9.0)
(set! things '())
(let ((start (frame-up frame)))
  (run! 1.0 '(119))
  (let ((def-dist (meters-from start (frame-up frame))))
    (set-player-build! (build-with-part default-build 'stance 'sprinter))
    (place! 40.0 10.0 9.0)
    (set! things '())
    (let ((start2 (frame-up frame)))
      (run! 1.0 '(119))
      (check-true "raptor legs outrun biped" (> (meters-from start2 (frame-up frame)) (* 1.15 def-dist))))))

(check-done)
