;; The moor that ships: all of it can be walked to, roads join its settlements, and a new game plays on it.
(import (scheme base) (scheme inexact) (check)
        (only (komodo world) world-load world-width world-height world-layer world-cell world-entities entity-id entity-kind entity-x entity-y entity-prop)
        (ashmoor world) (ashmoor moor) (ashmoor moor_editor) (ashmoor attitudes) (ashmoor generate) (ashmoor character)
        (ashmoor place) (ashmoor creature) (ashmoor people) (ashmoor lines) (ashmoor dialogue) (ashmoor game))

(define (byte c) (char->integer c))
(define (cell v) (exact (floor v)))
(define (keep ok? xs)
  (cond ((null? xs) '()) ((ok? (car xs)) (cons (car xs) (keep ok? (cdr xs)))) (else (keep ok? (cdr xs)))))
(define land (read-land (string-append maps-dir "/regions.dron")))
(define (find-text s part)
  (let ((n (string-length part)))
    (let loop ((i 0)) (and (<= (+ i n) (string-length s)) (or (string=? (substring s i (+ i n)) part) (loop (+ i 1)))))))
(define regions (cdr (assq 'regions land)))
(define size (cdr (assq 'size land)))
(define tiles (world-layer moor 'tiles))
(define (total key) (apply + (map (lambda (r) (cdr (assq key r))) regions)))
(define sites (moor-entities 'site))
(define (sites-for use) (keep (lambda (e) (eq? use (entity-prop e 'use))) sites))

(check-equal "full size" '(2560 2560 2560) (list size (world-width moor) (world-height moor)))
;; Looks for a way on foot, around lava, from the start of a new game to every site, entrance, landmark, and bit of ground.
(check-equal "everything can be walked to" '() (moor-check moor))

;; ---- Regions ----
(define (distinct? xs) (or (null? xs) (and (not (member (car xs) (cdr xs))) (distinct? (cdr xs)))))
(check-true "several regions" (>= (length regions) 6))
(for-each (lambda (key) (check-true (list "no two regions share" key) (distinct? (map (lambda (r) (cdr (assq key r))) regions))))
          '(name ground landmark))
(define counts (make-vector 256 0))
(define (tally! i) (when (< i (bytevector-length tiles))
                     (let ((b (bytevector-u8-ref tiles i))) (vector-set! counts b (+ 1 (vector-ref counts b))))
                     (tally! (+ i 1))))
(tally! 0)
(for-each (lambda (c) (check-true (list "plenty of" c) (> (vector-ref counts (byte c)) 20000)))
          (append (string->list "~^=%") (map (lambda (r) (string-ref (cdr (assq 'ground r)) 0)) regions)))

;; ---- Sites ----
(define settlements (moor-entities 'settlement))
(define built (- (length settlements) 1)) ; on sites of their own; Cinderfell never had one
(check-equal "a site for each settlement, dungeon, and small place" (list (- (total 'settlements) built) (total 'dungeons) (total 'places))
             (map (lambda (use) (length (sites-for use))) '(settlement dungeon place)))

;; ---- Roads ----
;; Floods the roads from the way out of Cinderfell. Hand-made land counts as road, because section 1 walked it.
(let ((roads (bytevector-copy tiles)) (seen (make-bytevector (* size size) 0)) (area (car (cdr (assq 'hand-made land)))))
  (define (only-roads! i) (when (< i (* size size))
                            (unless (eq? 61 (bytevector-u8-ref roads i)) (bytevector-u8-set! roads i 35))
                            (only-roads! (+ i 1))))
  (only-roads! 0)
  (let ((x0 (cdr (assq 'x area))) (y0 (cdr (assq 'y area))) (w (cdr (assq 'width area))))
    (do ((y y0 (+ y 1))) ((= y (+ y0 (cdr (assq 'height area))))) (bytevector-copy! roads (+ x0 (* y size)) (make-bytevector w 61)))
    (flood! roads seen size (list (+ x0 100 (* size (+ y0 100)))) 0))
  (for-each (lambda (e) (check-equal (list "a road leads to" (entity-prop e 'name)) 1
                                     (bytevector-u8-ref seen (+ (cell (entity-x e)) (* size (cell (entity-y e)))))))
            (append settlements (sites-for 'settlement))))

(define (away e o) (sqrt (+ (square (- (entity-x e) (entity-x o))) (square (- (entity-y e) (entity-y o))))))
(define (within xs e tiles) (keep (lambda (o) (<= (away e o) tiles)) xs))
;; ---- Something to stop for along every stretch of road ----
(define landmarks (moor-entities 'landmark 'wayside))
(define loot (moor-entities 'gold 'potion 'clutter))
(define sights (map (lambda (e) (cons (entity-x e) (entity-y e))) (append landmarks settlements (moor-entities 'dungeon-entrance))))
(define (near-sight? s x y) (<= (+ (square (- x (car s))) (square (- y (cdr s)))) 4096))
;; The sight nearest the last bit of road is tried first, because it is mostly the same one.
(let loop ((i 0) (last (car sights)) (lonely '()))
  (cond ((= i (* size size)) (check-equal "no road goes on for 64 tiles without a sight" '() lonely))
        ((not (eq? 61 (bytevector-u8-ref tiles i))) (loop (+ i 1) last lonely))
        (else
         (let ((x (+ 0.5 (modulo i size))) (y (+ 0.5 (quotient i size))))
           (if (near-sight? last x y)
               (loop (+ i 1) last lonely)
               (let ((found (let find ((ss sights)) (and (pair? ss) (if (near-sight? (car ss) x y) (car ss) (find (cdr ss)))))))
                 (loop (+ i 1) (or found last) (if found lonely (cons (list x y) lonely)))))))))
;; Those that the generator put beside roads. The small places near Cinderfell are laid out by hand, some with creatures in them.
(define stops (keep (lambda (e) (not (and (< 1088 (entity-x e) 1344) (< 1216 (entity-y e) 1472)))) (moor-entities 'wayside)))
(check-true "many stops" (> (length stops) 100))
(check-true "no two of one name" (distinct? (map (lambda (e) (entity-prop e 'name)) landmarks)))
(for-each (lambda (e) (check-true (list (entity-prop e 'name) "holds something") (pair? (within loot e 1)))) stops)

;; ---- What lives in each region ----
(define wild (apply moor-entities (map car creature-kinds)))
(define (region-creatures r) (cdr (assq 'creatures r)))
(check-true "no two regions have the same creatures" (distinct? (map region-creatures regions)))
;; The health of a lair's worth of them.
(define (danger r)
  (/ (* (cdr (assq 'pack r)) (apply + (map (lambda (k) (caddr (assq k creature-kinds))) (region-creatures r)))) (length (region-creatures r))))
(check-true "or the same danger" (distinct? (map danger regions)))
(for-each (lambda (r)
            (for-each (lambda (kind)
                        (check-true (list kind "live in" (cdr (assq 'name r)))
                                    (pair? (keep (lambda (e) (and (eq? kind (entity-kind e))
                                                                  (<= (sqrt (+ (square (- (entity-x e) (cdr (assq 'x r)))) (square (- (entity-y e) (cdr (assq 'y r)))))) 500)))
                                                 wild))))
                      (region-creatures r)))
          regions)
(for-each (lambda (s) (check-equal (list "nothing hunts in" (entity-prop s 'name)) '() (map entity-id (within wild s 40)))) settlements)
(for-each (lambda (s) (check-equal (list "or at" (entity-prop s 'name)) '() (map entity-id (within wild s 8)))) (append stops (moor-entities 'landmark)))

;; ---- Settlements ----
(define (residents id) (keep (lambda (p) (eq? id (place-id (person-settlement p)))) (people-ids)))
(define (skills-taught id) (apply append (map (lambda (p) (map car (person-lessons p))) (residents id))))
(define (unique xs) (cond ((null? xs) '()) ((member (car xs) (cdr xs)) (unique (cdr xs))) (else (cons (car xs) (unique (cdr xs))))))
(check-equal "three on the map" 3 (length settlements))
(for-each
  (lambda (id)
    (let* ((name (place-name (find-place id))) (e (car (keep (lambda (s) (string=? name (entity-prop s 'name))) settlements))) (folk (residents id)))
      (check-equal "is not a map of its own" #f (location? (cons id 0)))
      (check-true (list name "has people") (>= (length folk) 6))
      (check-true (list name "of several species") (>= (length (unique (map person-species folk))) 4))
      (check-true (list name "has several services") (>= (length (unique (apply append (map person-services folk)))) 2))
      (check-true (list name "teaches what Cinderfell does not") (>= (length (keep (lambda (s) (not (memq s (skills-taught 'cinderfell)))) (skills-taught id))) 3))
      (check-true (list name "has a guard") (pair? (within (moor-entities 'guard) e 20)))
      (check-true (list name "has a signpost") (pair? (within (moor-entities 'signpost) e 24)))
      (for-each
        (lambda (p)
          (check-true (list p "knows where they live") (assq id (npc-topics p 0)))
          (for-each (lambda (t) (unless (service? (car t)) (check-true (list p "answers" t) (> (string-length (npc-topic-response p (car t) 0)) 0))))
                    (npc-topics p 0)))
        folk)))
  '(hushwick brinehook))
;; Every way a signpost names is right.
(define named (append landmarks settlements))
(for-each
  (lambda (s)
    (for-each (lambda (e)
                  (let* ((name (entity-prop e 'name)) (text (entity-prop s 'text)) (at (find-text text (string-append name " "))))
                    (when at
                      (check-true (list text "points to" name)
                                  (find-text text (string-append name " " (compass (- (entity-x e) (entity-x s)) (- (entity-y e) (entity-y s)))))))))
              named))
  (moor-entities 'signpost))

;; ---- Hand-made land is known to be hand-made ----
(let ((record (world-load (string-append maps-dir "/moor-generated.dronb"))))
  (check-equal "Cinderfell is nobody's but ours" '(32 32 32) (map (lambda (at) (world-cell record 'tiles (car at) (cadr at))) '((1088 1216) (1200 1325) (1343 1471))))
  (check-equal "and the rest is as it was made" (bytevector-u8-ref tiles (* 1000 2561)) (world-cell record 'tiles 1000 1000)))

;; ---- A new game ----
(define g (make-game))
(start-run! g 42 (car classes))
(check-equal "starts in Cinderfell" '("Cinderfell" "the Hearthside") (list (game-place-name g) (game-quarter g)))
(check-equal "in the same place" '(1199.5 1329.5) (list (game-px g) (game-py g)))
(check-equal "with both dungeons" '((1199 1331) (1302 1266))
             (map (lambda (id) (let ((e (car (place-entrances (find-place id))))) (list (entrance-door-x e) (entrance-door-y e)))) '(vel-aruun skarn-kiln)))
(let ((far (car (keep (lambda (e) (> (entity-id e) 75)) (moor-entities 'landmark)))))
  (game-teleport! g (entity-x far) (entity-y far) 0.0)
  (check-equal "and landmarks far away" (entity-prop far 'name) (game-place-name g)))

;; ---- In Hushwick ----
(define hesper (car (keep (lambda (p) (equal? "Hesper Lull" (person-name p))) (people-ids))))
(let ((home (person-home hesper)))
  (game-teleport! g (+ (cadr home) 1) (car (cddr home)) (* 4 (atan 1)))
  (check-equal "named on the screen" "Hushwick" (game-place-name g))
  (check-equal "someone to talk to" "E: Talk to Hesper Lull" (game-prompt g))
  (game-key! g 'e)
  (check-true "who sells" (assoc 'buy-potion (game-current-dialogue-topics g)))
  (check-true "and teaches" (assoc '(train sneak) (game-current-dialogue-topics g)))
  (game-key! g 'escape))

;; ---- At a stop ----
(let* ((it (car (moor-entities 'potion))) (had (game-potions g)))
  (game-teleport! g (- (entity-x it) 0.3) (entity-y it) 0.0)
  (game-key! g 'e)
  (check-equal "a potion to take" (+ had 1) (game-potions g)))

;; ---- Lava burns ----
(define (health) (character-health (game-character g)))
(define spot (let loop ((i 0)) (if (eq? 37 (bytevector-u8-ref tiles i)) i (loop (+ i 1)))))
(game-teleport! g (+ 0.5 (modulo spot size)) (+ 0.5 (quotient spot size)) 0.0)
(let ((before (health)))
  (game-key! g 'space)
  (check-true "in the air" (game-airborne? g))
  (game-update! g 1/30 0 0 0)
  (check-equal "not from the air" before (health)))
(game-teleport! g (+ 0.5 (modulo spot size)) (+ 0.5 (quotient spot size)) 0.0)
(let ((before (health)))
  (game-update! g 1/30 0 0 0)
  (check-true "at once" (< (health) before))
  (do ((i 0 (+ i 1))) ((= i 60)) (game-update! g 1/30 0 0 0))
  (check-true "and goes on" (< (health) (- before 10))))
(check-done)
