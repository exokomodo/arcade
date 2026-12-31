;; Drives the kaiju editor UI and verifies live build effects in the cartridge.
(import (scheme base) (scheme char) (scheme file) (scheme inexact) (scheme load) (check) (kaiju sphere) (kaiju world) (kaiju attack) (kaiju army) (kaiju space) (kaiju rival) (kaiju build) (kaiju campaign) (kaiju save))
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
(grow-to! 5.0)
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

;; -- Importing build codes and saving rivals (PRESETS tab) ----------------------------------
(define (type! str)
  (string-for-each (lambda (ch) (tap-key! (char->integer (char-downcase ch)))) str))
(define (clear-import!) (do ((i 0 (+ i 1))) ((= i 20)) (tap-key! 8)))
(when (file-exists? (rival-pool-path)) (delete-file (rival-pool-path)))

(define fancy (vector-ref (list-ref build-presets 1) 2)) ; needs more than Stage 1's budget
(define plain (build-with-prop default-build 'bulk 1.2))
(grow-to! 8.0)
(set-player-build! default-build)
(tap-key! 99)
(click-rect! (ed-tab-rect lay 3))
(type! "K")
(check-equal "typing without focus does nothing" "" import-text)

;; Keys that mean something else in the editor are only text while the box has focus.
(click-rect! (ed-import-rect lay))
(check-true "click focuses import box" import-focus?)
(let ((yaw editor-yaw) (spin? editor-spin?) (muted? (comfort-muted? comfort)) (undo editor-undo))
  (set! editor-spin? #f)
  (type! "mzcadqr-7")
  (check-equal "typed text is uppercased" "MZCADQR-7" import-text)
  (check-true "C types instead of closing editor" editor-open?)
  (check-equal "M types instead of muting" muted? (comfort-muted? comfort))
  (check-equal "Z types instead of undoing" undo editor-undo)
  (run! 0.1 '(97))
  (check-equal "A types instead of turning" yaw editor-yaw)
  (set! editor-spin? spin?))
(type! "ilou")
(check-equal "letters outside Crockford Base32 are ignored" "MZCADQR-7" import-text)
(tap-key! 8)
(check-equal "Backspace deletes" "MZCADQR-" import-text)
(clear-import!)
(check-equal "Backspace on empty text is harmless" "" import-text)

;; A valid code.
(type! (encode-build plain))
(check-equal "whole code fits" (encode-build plain) import-text)
(type! "00")
(check-equal "text is no longer than a code" (encode-build plain) import-text)
(km-draw)
(tap-key! 13)
(check-true "Enter imports build" (build-equal? plain player-build))
(check-equal "import feedback" "Imported!" preset-note)
(check-true "import feedback is green" preset-note-ok?)
(km-draw)
(tap-key! 122)
(check-true "import can be undone" (build-equal? default-build player-build))

;; Invalid codes leave the build and undo history alone.
(let ((undo editor-undo) (good (encode-build plain)))
  (for-each
   (lambda (bad)
     (click-rect! (ed-import-rect lay))
     (clear-import!)
     (type! bad)
     (tap-key! 13)
     (check-equal "invalid feedback" "Invalid build code" preset-note)
     (check-false "invalid feedback is red" preset-note-ok?)
     (check-true "invalid code keeps build" (build-equal? default-build player-build))
     (check-equal "invalid code keeps undo history" undo editor-undo)
     (check-true "invalid code keeps focus for fixing" import-focus?)
     (km-draw))
   (list "" "KJ1-" "KJ1-0000-0000-0000"
         (string-append (substring good 0 17) (if (char=? (string-ref good 17) #\0) "1" "0")))))
(tap-key! 8)
(check-equal "editing clears old feedback" "" preset-note)

;; A code for a later stage is trimmed, and says so.
(grow-to! 5.0)
(clear-import!)
(type! (encode-build fancy))
(tap-key! 13)
(check-true "trimmed import fits stage" (build-valid? player-build 1))
(check-equal "trimmed import feedback" "Imported! Trimmed to Stage 1 budget" preset-note)

;; Esc blurs first and closes second; clicking elsewhere blurs too.
(click-rect! (ed-import-rect lay))
(tap-key! 27)
(check-true "Esc keeps editor open while typing" editor-open?)
(check-false "Esc blurs import box" import-focus?)
(click-rect! (ed-import-rect lay))
(click-rect! (ed-tab-rect lay 3))
(check-false "clicking elsewhere blurs import box" import-focus?)
(click-rect! (ed-import-rect lay))
(click-rect! (ed-util-rect lay 3))
(check-false "DONE closes editor" editor-open?)
(check-false "closing editor blurs import box" import-focus?)

;; Nothing in the PRESETS tab overlaps, even in the smallest window we test with.
(define (below? a b) (<= (+ (vector-ref a 1) (vector-ref a 3)) (vector-ref b 1)))
(let ((w km/width) (h km/height))
  (set! km/width (lambda () 960))
  (set! km/height (lambda () 540))
  (let ((small (ed-layout)))
    (check-true "presets end above import box" (below? (ed-preset-rect small 3) (ed-import-rect small)))
    (check-true "import box ends above rival button" (below? (ed-import-rect small) (ed-save-rival-rect small)))
    (check-true "rival button ends above utility bar" (below? (ed-save-rival-rect small) (ed-util-rect small 0))))
  (set! km/width w)
  (set! km/height h))

;; With the ruler beaten and no pool, rivals keep their planet's own build.
(set! campaign (campaign-mark (campaign-mark campaign 'rulers here) 'moves (move-id (ruler-move here))))
(define (spawn-stray!)
  (set! rival #f)
  (set! next-rival (- now 1.0))
  (update-rival! (/ 1.0 60.0))
  (check-true "rival spawned" (and rival #t)))
(grow-to! 40.0)
(spawn-stray!)
(check-true "empty pool falls back to planet rival" (build-equal? (rival-build-for here) rival-build))
(for-each
 (lambda (planet)
   (set! here planet)
   (set! campaign (campaign-mark (campaign-mark campaign 'rulers here) 'moves (move-id (ruler-move here))))
   (spawn-stray!)
   (check-true "each planet has its own rival" (build-equal? (rival-build-for planet) rival-build))
   (check-near "rival stats follow its build" (stats-breath-length (build-stats rival-build)) (stats-breath-length rival-stats)))
 '(1 2 3 4 0))

;; SAVE AS RIVAL writes the build's code once.
(set-player-build! plain)
(tap-key! 99)
(click-rect! (ed-tab-rect lay 3))
(click-rect! (ed-save-rival-rect lay))
(check-equal "rival saved" (list (encode-build plain)) (load-rival-pool))
(check-equal "rival saved feedback" "Saved as rival (1/32)" preset-note)
(click-rect! (ed-save-rival-rect lay))
(check-equal "rival saved once" (list (encode-build plain)) (load-rival-pool))
(check-equal "duplicate rival feedback" "Already in your rival pool" preset-note)
(km-draw)
(tap-key! 27)

(spawn-stray!)
(check-true "rival comes from pool" (build-equal? plain rival-build))
(km-draw)

;; The roll chooses which one, and any roll is safe.
(save-rival-pool! (list (encode-build plain) (encode-build fancy)))
(let ((rand km/rand))
  (for-each
   (lambda (roll+build)
     (set! km/rand (lambda () (car roll+build)))
     (check-true "roll picks from pool" (build-equal? (cdr roll+build) (pick-rival-build))))
   (list (cons 0.0 plain) (cons 0.49 plain) (cons 0.5 fancy) (cons 0.9999 fancy)))
  (set! km/rand rand))
(delete-file (rival-pool-path))
(set! rival #f)
(set! next-rival (+ now 1000.0))

;; -- Live gameplay effect checks -----------------------------------------------------------
(grow-to! 8.0)
(set! split-budget 100000)
(define low (begin (grow-to! 30.0) (go-to! town) (find (lambda (n) (and (building? n) (< 10.0 (thing-height (node-thing n)) 14.0))))))
(grow-to! 8.0)
;; A plain block of a building where that one stands, which gets shorter with each hit and doesn't break.
(set! low (let ((fr (make-frame (node-center low) (frame-ahead frame))))
            (stand-thing world (lambda (x y) (frame-up (frame-walk fr x y (/ 1.0 (planet-radius))))) 0.0 0.0 14.0 14.0 (make-thing-of 'building 12.0 #(200 190 180)))))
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
(set! look-around! (lambda () #f)) ; nothing but the building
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
