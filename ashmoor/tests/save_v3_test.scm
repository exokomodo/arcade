;; Older saves are converted: v3 made locations (place . depth), v4 added people, v5 says
;; whether dungeons are generated from the run's seed, v6 put a region around
;; Cinderfell, and v7 the rest of the moor.
(import (scheme base) (scheme cxr) (scheme file) (scheme process-context) (scheme write) (check)
        (ashmoor character) (ashmoor creature) (ashmoor people) (ashmoor save) (ashmoor world) (ashmoor moor) (ashmoor game_crypt) (ashmoor game))

(define save-file
  (string-append (or (get-environment-variable "TEST_TMPDIR") "/tmp") "/save-v3.scm"))
(define (write-sexp! sexp)
  (call-with-output-file save-file (lambda (port) (write sexp port))))

;; Written by the last version 2 build: a Mark in Cinderfell, a kill on level 2 of the barrow.
(define v2
  '
(ashmoor-save (version 2) (seed 42) (location whispering-catacombs) (x 19.5) (y 17.5) (angle 3.141592653589793) (hours 9.574999999999967) (character ((race . ashlander) (birthsign . the-wanderer) (class . "Ashguard") (level . 2) (attributes (strength . 55) (intelligence . 40) (willpower . 40) (agility . 40) (speed . 41) (endurance . 51) (personality . 40) (luck . 40)) (skills (blade . 40) (armor . 30) (athletics . 30) (destruction . 20) (restoration . 20) (short-blade . 5) (blunt . 5) (spear . 5) (marksman . 5) (block . 5) (acrobatics . 5) (alteration . 5) (illusion . 7) (mysticism . 5) (alchemy . 43) (mercantile . 5) (grafting . 5)) (skill-xp (blade . 3/2) (armor . 0) (athletics . 0) (destruction . 0) (restoration . 0) (short-blade . 0) (blunt . 0) (spear . 0) (marksman . 0) (block . 0) (acrobatics . 4) (alteration . 0) (illusion . 0) (mysticism . 8) (alchemy . 0) (mercantile . 8) (grafting . 0)) (level-progress . 0) (increases (strength . 0) (intelligence . 38) (willpower . 0) (agility . 0) (speed . 0) (endurance . 0) (personality . 2) (luck . 0)) (max-health . 55) (health . 55) (max-magicka . 40) (magicka . 22.0) (max-fatigue . 186) (fatigue . 182.0) (gold . 4906) (spells ((name . "Mire Whisper") (desc . "A bespoke incantation weaving Frenzy and Detect Horrors.") (effects (frenzy 20 6 target) (detect-horrors 15 8 self)))) (traits ash-lungs) (factions (hearth-keepers . 0) (hearth-keepers-rep . 100) (graft-guild . 0) (graft-guild-rep . 100) (deep-watchers . 0) (deep-watchers-rep . 100) (quest-cold-brazier . 0) (quest-unquiet-bell . 0) (quest-gilded-maw . 0) (quest-living-hilt . 0) (quest-salt-lantern . 0) (quest-drowned-choir . 0)) (blessed-at . #f) (topics))) (inventory (((id . moor-hide-cuirass) (name . "Moor-Hide Jerkin") (kind . armor) (count . 1) (weight . 5) (value . 45) (slot . cuirass) (equipped? . #t) (armor-class . light) (rating . 6)) ((id . moor-hide-helm) (name . "Moor-Hide Hood") (kind . armor) (count . 1) (weight . 2) (value . 20) (slot . helm) (equipped? . #f) (armor-class . light) (rating . 3)) ((id . crypt-key-d1) (name . "Sunken Ossuary Crypt Key") (kind . key) (count . 1) (weight . 0.1)) ((id . gaping-maw:ichor-sac) (name . "Gullet-Bile Draught") (kind . brewed-potion) (count . 1) (weight . 0.5) (value . 52) (potency . 16) (effects (restore-health 19 18)) (side-effects (caustic-sting 8 9) (ravenous-hunger 5 8)) (ingredients gaping-maw ichor-sac)) ((id . rib-knuckle:gaping-maw) (name . "Gullet-Knuckle Draught") (kind . brewed-potion) (count . 1) (weight . 0.5) (value . 47) (potency . 13) (effects (restore-health 13 14) (fortify-strength 10 10)) (side-effects (ravenous-hunger 5 8) (lead-sluggishness 9 10)) (ingredients rib-knuckle gaping-maw)))) (organs ((rib-knuckle . 1) (gaping-maw . 1))) (weapons (((id . ash-iron-longsword) (name . "Ash-Iron Longsword") (skill . blade) (chop 4 . 11) (slash 3 . 9) (thrust 2 . 7) (reach . 1.5) (speed . 1.0) (weight . 8.0) (value . 35) (traits) (hilt . brass-shrine) (edge . ash-iron) (catalyst . none) (equipped? . #t)))) (mark ((location . cinderfell) (x . 5.5) (y . 6.25) (angle . 1.5707963267948966) (depth . 0))) (quest-stage 0) (journal ()) (kills 0) (potions 2) (reliquary? #f) (crypts ((2 (slain (1 16.5 12.5 #f)) (opened) (traps) (secrets) (items (potion 16.5 26.5 1) (potion 25.5 10.5 1) (gold 19.5 1.5 32) (potion 8.5 10.5 1) (gold 10.5 10.5 15) (gold 19.5 29.5 9) (crypt-key 17.5 6.5 2)) (explored 408 7 21 7 21 7 21 7 21 7 21 7 21 7 397)) (1 (slain (0 9.5 8.5 #t) (1 10.5 12.5 #f)) (opened (16 16) (25 12)) (traps (4 10 #t #t #f) (32 8 #t #f #t)) (secrets (30 9)) (items (gold 30.5 9.5 25) (potion 30.5 9.5 1) (gold 23.5 12.5 8) (gold 17.5 17.5 25) (potion 9.5 5.5 1) (gold 9.5 5.5 18) (gold 26.5 16.5 8) (reliquary 17.5 3.5 1)) (explored 189 7 28 11 24 11 3 5 16 11 3 5 8 7 1 11 3 5 8 7 1 11 3 5 8 7 1 11 3 5 8 7 3 9 16 7 3 9 16 7 3 9 16 7 197)))))
  )

(define (field sexp key) (cadr (assq key (cdr sexp))))
(define (swap sexp key value)
  (cons (car sexp) (map (lambda (f) (if (eq? (car f) key) (list key value) f)) (cdr sexp))))
(define (without sexp key)
  (cons (car sexp)
        (let loop ((fs (cdr sexp)))
          (cond ((null? fs) '()) ((eq? (caar fs) key) (loop (cdr fs))) (else (cons (car fs) (loop (cdr fs))))))))
(define v1 (without (swap v2 'version 1) 'crypts))
(define (mark-at . fields) (append fields '((x . 5.5) (y . 6.25) (angle . 1.5))))

;; ---- 1. A real v2 file ----
(let ((d (sexp->save v2)))
  (check-true "v2 parses" (save-data? d))
  (check-equal "becomes v7" 7 (save-data-version d))
  (check-equal "location" '(vel-aruun . 2) (save-data-location d))
  (check-equal "mark" '((location . (cinderfell . 0)) (x . 1193.5) (y . 1322.25) (angle . 1.5707963267948966))
               (save-data-mark d))
  (check-equal "crypts are the barrow's"
               (map (lambda (e) (cons (cons 'vel-aruun (car e)) (cdr e))) (field v2 'crypts))
               (save-data-crypts d))
  (check-equal "nothing else changes" (field v2 'character) (save-data-character d)))

(write-sexp! v2)
(let ((g (make-game)) (g2 (make-game)))
  (check-true "v2 loads" (game-load! g save-file))
  (check-equal "in the barrow" '(vel-aruun . 2) (game-location g))
  (check-equal "x" (field v2 'x) (game-px g))
  (check-equal "y" (field v2 'y) (game-py g))
  (check-false "the kill stands" (creature-alive? (cadr (game-creatures g))))
  (check-true "saves" (game-save! g save-file))
  (check-true "loads as v7" (game-load! g2 save-file))
  (check-equal "v7 round trip" (save->sexp (game->save-data g)) (save->sexp (game->save-data g2)))
  (game-set-creatures! g2 '())
  (let ((c (game-character g2)))
    (let loop ((n 0))
      (when (and (< n 900) (not (equal? (game-location g2) '(cinderfell . 0))))
        (character-magicka-set! c (max-magicka c))
        (character-fatigue-set! c (max-fatigue c))
        (game-update! g2 1.0 0 0 0) ; between casts
        (game-cast-spell! g2 "Recall")
        (loop (+ n 1)))))
  (check-equal "Recall returns to town" '(cinderfell . 0) (game-location g2))
  (check-true "in the town's world" (eq? (game-world g2) (game-town g2)))
  (check-equal "at the marked spot" '(1193.5 1322.25) (list (game-px g2) (game-py g2)))
  (check-equal "town items, not the crypt's"
               (map item-kind (game-items (let ((g (make-game))) (start-run! g 42 (car classes)) g)))
               (map item-kind (game-items g2)))
  (check-equal "all the townsfolk" (length (filter (lambda (id) (equal? '(cinderfell . 0) (car (person-home id)))) (people-ids))) (length (game-people g2)))
  (check-equal "only the moor's creatures" (map creature-id (wild-creatures)) (map creature-id (game-creatures g2))))

;; ---- 2. Every old name for a location ----
(for-each
  (lambda (old new)
    (for-each
      (lambda (sexp)
        (check-equal (list "player at" old) new (save-data-location (sexp->save (swap sexp 'location old))))
        (check-equal (list "mark at" old) new
                     (cdr (assq 'location (save-data-mark
                                            (sexp->save (swap sexp 'mark (mark-at (cons 'location old)))))))))
      (list v1 v2)))
  '(cinderfell "Cinderfell" sunken-ossuary vel-aruun-barrow "Sunken Ossuary" "Vel Aruun Barrow"
    whispering-catacombs "Whispering Catacombs" abyssal-nave "Abyssal Nave" somewhere-else)
  '((cinderfell . 0) (cinderfell . 0) (vel-aruun . 1) (vel-aruun . 1) (vel-aruun . 1) (vel-aruun . 1)
    (vel-aruun . 2) (vel-aruun . 2) (vel-aruun . 3) (vel-aruun . 3) (cinderfell . 0)))
(check-equal "a mark's depth wins over its name" '(vel-aruun . 2)
             (cdr (assq 'location (save-data-mark
                                    (sexp->save (swap v2 'mark (mark-at '(location . vel-aruun-barrow)
                                                                        '(depth . 2))))))))
(check-false "no mark stays no mark" (save-data-mark (sexp->save (swap v2 'mark #f))))

;; A position in town loads where it was left.
(for-each
  (lambda (sexp)
    (write-sexp! (swap (swap (swap sexp 'location 'cinderfell) 'x 3.25) 'y 12.75))
    (let ((g (make-game)))
      (check-true "town save loads" (game-load! g save-file))
      (check-equal "in town" '(cinderfell . 0) (game-location g))
      (check-equal "same spot" '(1191.25 1328.75) (list (game-px g) (game-py g)))))
  (list v1 v2))

;; ---- 3. Runs from before v5 keep the dungeons their seed made ----
(define v7 (save->sexp (sexp->save v2)))
(define v6 (swap v7 'version 6))
(define v5 (swap v7 'version 5)) ; the barrow is where it was, so only a Mark in town would differ
(define v4 (without (swap v5 'version 4) 'shifting?))
(define v3 (without (swap v4 'version 3) 'people))
(for-each
  (lambda (sexp)
    (check-true "keeps its own barrow" (save-data-shifting? (sexp->save sexp)))
    (write-sexp! (swap sexp 'seed 7))
    (let ((g (make-game)))
      (check-true "loads" (game-load! g save-file))
      (check-equal "as seed 7 made it" (world-tiles (level-world (build-crypt-level 7 (game-location g))))
                   (world-tiles (game-world g)))))
  (list v1 v2 v3 v4))

;; ---- 4. v5 measured the outdoors from the old town's corner ----
(define (in-town . deltas) (list (cons '(cinderfell . 0) deltas)))
(let* ((bits (make-bytevector (* 24 18) 0))
       (person (lambda (id x y location) (list id location x y 0.0 0 #f #f)))
       (old (swap (swap (swap (swap (swap (swap v5 'location '(cinderfell . 0)) 'x 3.25) 'y 12.75)
                              'mark (mark-at '(location . (cinderfell . 0))))
                        'people (list (person 'ilsa 9.5 4.5 '(cinderfell . 0)) (person 'orlo 9.5 4.5 '(vel-aruun . 1))))
                  'crypts '())))
  (bytevector-u8-set! bits (+ 3 (* 24 12)) 1)
  (let* ((level (in-town '(slain) '(opened) '(traps) '(secrets) '(items (gold 4.5 12.5 7))
                         (cons 'explored (flags->runs bits))))
         (d (sexp->save (swap old 'crypts level))))
    (check-true "a v5 save in town parses" d)
    (check-equal "the player" '(1191.25 1328.75) (list (save-data-x d) (save-data-y d)))
    (check-equal "the mark" '(1193.5 1322.25)
                 (map (lambda (k) (cdr (assq k (save-data-mark d)))) '(x y)))
    (check-equal "people in town, and nobody else" (list (person 'ilsa 1197.5 1320.5 '(cinderfell . 0)) (person 'orlo 9.5 4.5 '(vel-aruun . 1)))
                 (save-data-people d))
    (let* ((moved (cdar (save-data-crypts d))) (seen (make-bytevector (* 2560 2560) 0)))
      (check-equal "things on the ground" '((gold 1192.5 1328.5 7)) (cdr (assq 'items moved)))
      (runs->flags! (cdr (assq 'explored moved)) seen)
      (check-equal "what was explored" 1 (bytevector-u8-ref seen (+ 1191 (* 2560 1328))))
      (check-equal "and nothing more" 1
                   (let count ((runs (cdr (assq 'explored moved)))) (if (or (null? runs) (null? (cdr runs))) 0 (+ (cadr runs) (count (cddr runs)))))))
    (check-equal "a mark underground stays put" '(5.5 6.25)
                 (let ((m (save-data-mark (sexp->save (swap old 'mark (mark-at '(location . (vel-aruun . 1))))))))
                   (map (lambda (k) (cdr (assq k m))) '(x y))))))

;; ---- 5. v6 measured it from the corner of the region ----
(let* ((bits (make-bytevector (* 256 256) 0))
       (delta (lambda (runs) (in-town '(slain (42 57.5 134.5 #f)) '(opened) '(traps) '(secrets) '(items (gold 200.5 90.5 7))
                                      '(taken 9) (cons 'explored runs)))))
  (bytevector-u8-set! bits (+ 214 (* 256 52)) 1)
  (write-sexp! (swap (swap (swap (swap v6 'location '(cinderfell . 0)) 'x 214.5) 'y 52.5) 'crypts (delta (flags->runs bits))))
  (let ((g (make-game)) (g2 (make-game)))
    (check-true "a v6 save loads" (game-load! g save-file))
    (check-equal "at Skarn Kiln" "Skarn Kiln" (game-place-name g))
    (check-equal "on its road" '(1302.5 1268.5 #t)
                 (list (game-px g) (game-py g) (= tile:road (tile-at (game-world g) (game-px g) (game-py g)))))
    (check-true "having explored it" (explored? (game-world g) 1302 1268))
    (check-true "gold lies where it fell"
                (member '(1288.5 1306.5)
                        (map (lambda (it) (list (item-x it) (item-y it))) (filter (lambda (it) (eq? 'gold (item-kind it))) (game-items g)))))
    (check-equal "the dead lie where they fell" '((42 1145.5 1350.5))
                 (map (lambda (c) (list (creature-id c) (creature-x c) (creature-y c)))
                      (filter (lambda (c) (not (creature-alive? c))) (game-creatures g))))
    (check-true "saves again" (game-save! g save-file))
    (check-true "and loads" (game-load! g2 save-file))
    (check-equal "without moving twice" 1302.5 (game-px g2))))

;; ---- 6. Bad files are refused ----
(define delta (cdar (field v5 'crypts)))
(for-each
  (lambda (c) (check-false (car c) (sexp->save (cdr c))))
  (list (cons "v5 marked v2" (swap v5 'version 2))
        (cons "v5 marked v3" (swap v5 'version 3))
        (cons "v5 marked v4" (swap v5 'version 4))
        (cons "v4 marked v3" (swap v4 'version 3))
        (cons "v2 marked v3" (swap v2 'version 3))
        (cons "v2 marked v5" (swap v2 'version 5))
        (cons "v2 marked v6" (swap v2 'version 6))
        (cons "v3 marked v4" (swap v3 'version 4))
        (cons "v4 marked v5" (swap v4 'version 5))
        (cons "v5 with a bad shifting?" (swap v5 'shifting? 'yes))
        (cons "v2 with a numeric location" (swap v2 'location 7))
        (cons "v2 with an empty location" (swap v2 'location ""))
        (cons "v2 crypt depth 4" (swap v2 'crypts (list (cons 4 delta))))
        (cons "v2 crypts not a list" (swap v2 'crypts 7))
        (cons "v2 mark not a list" (swap v2 'mark 7))
        (cons "v2 mark with a bad depth" (swap v2 'mark (mark-at '(location . cinderfell) '(depth . -1))))
        (cons "unknown place" (swap v5 'location '(atlantis . 1)))
        (cons "too deep" (swap v5 'location '(vel-aruun . 4)))
        (cons "a cellar under Cinderfell" (swap v5 'location '(cinderfell . 1)))
        (cons "mark in an unknown place" (swap v5 'mark (mark-at '(location . (atlantis . 1)))))
        (cons "crypt in an unknown place" (swap v5 'crypts (list (cons '(atlantis . 1) delta))))
        (cons "duplicate level" (swap v5 'crypts (list (cons '(vel-aruun . 1) delta)
                                                       (cons '(vel-aruun . 1) delta))))))

(when (file-exists? save-file) (delete-file save-file))
(check-done)
