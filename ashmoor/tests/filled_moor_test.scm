;; What fills the moor that ships: enough settlements, dungeons, and people, no two settlements alike, every house
;; and dungeon one that can be entered, and something worth finding within a minute's walk of everywhere.
(import (scheme base) (scheme inexact) (check)
        (only (komodo world) world-layer world-width entity-x entity-y entity-prop)
        (ashmoor moor) (ashmoor moor_editor) (ashmoor map_editor) (ashmoor place) (ashmoor people) (ashmoor game_crypt) (ashmoor game_map)
        (ashmoor creature) (ashmoor dungeon_interact) (ashmoor weapons) (ashmoor items) (ashmoor character) (ashmoor lines) (ashmoor dialogue)
        (only (ashmoor game_state) %dialogue-npc-set!) (ashmoor game))

(define (cell v) (exact (floor v)))
(define (keep ok? xs) (cond ((null? xs) '()) ((ok? (car xs)) (cons (car xs) (keep ok? (cdr xs)))) (else (keep ok? (cdr xs)))))
(define (any? ok? xs) (and (pair? xs) (or (ok? (car xs)) (any? ok? (cdr xs)))))
(define (count ok? xs) (length (keep ok? xs)))
(define (unique xs) (cond ((null? xs) '()) ((member (car xs) (cdr xs)) (unique (cdr xs))) (else (cons (car xs) (unique (cdr xs))))))
(define (distinct? xs) (= (length xs) (length (unique xs))))
(define (name-of e) (entity-prop e 'name))
(define (field row key) (cdr (assq key row)))

;; ---- How much there is ----
(define settlements (moor-entities 'settlement))
(define rows (keep (lambda (s) (assq 'ruler s)) (map cdr settlement-rows))) ; the hand-built ones are in whole_moor_test
(define dungeons (keep (lambda (p) (eq? 'dungeon (place-kind p))) (places)))
(define crowd (people-ids))
(check-true "ten regions" (>= (length region-rows) 10))
(check-true "25 settlements" (>= (length settlements) 25))
(check-equal "three of them cities" 3 (count (lambda (s) (eq? 'city (field s 'size))) rows))
(check-true "100 dungeons" (>= (length dungeons) 100))
(check-true "400 people" (>= (length crowd) 400))
(for-each (lambda (what names) (check-true (list "no two" what "of one name") (distinct? names)))
          '(settlements dungeons people buildings)
          (list (map name-of settlements) (map place-name dungeons) (map person-name crowd) (map name-of (moor-entities 'building))))
(for-each (lambda (s) (check-true (list (field s 'name) "is on the map") (any? (lambda (e) (string=? (field s 'name) (name-of e))) settlements))) rows)

;; ---- Who lives where ----
(define settled ; (person . settlement ID)
  (map (lambda (id) (cons id (place-id (person-settlement id)))) crowd))
(define (folk id) (map car (keep (lambda (p) (eq? id (cdr p))) settled)))
;; The people of each species in a list, as a share of 100, in one order.
(define (mix people)
  (map (lambda (r) (quotient (* 100 (count (lambda (id) (eq? (race-id r) (person-species id))) people)) (max 1 (length people)))) races))
(define mixes ; of each region that has settlements
  (keep pair?
        (map (lambda (r)
               (let ((ps (apply append (map (lambda (e) (if (eq? (field r 'id) (field (region-row region-rows (entity-x e) (entity-y e)) 'id))
                                                            (folk (place-id (place-around '(cinderfell . 0) (entity-x e) (entity-y e)))) '()))
                                            settlements))))
                 (if (null? ps) '() (mix ps))))
             region-rows)))
(check-true "most regions have settlements" (>= (length mixes) 8))
(let loop ((ms mixes))
  (when (pair? ms)
    (for-each (lambda (other) (check-true "each region has its own mix of species" (>= (apply + (map (lambda (a b) (abs (- a b))) (car ms) other)) 40))) (cdr ms))
    (loop (cdr ms))))
(for-each (lambda (r) (check-true (list (race-id r) "live in several places") (>= (length (unique (map cdr (keep (lambda (p) (eq? (race-id r) (person-species (car p)))) settled)))) 3))) races)

;; ---- No two settlements are alike ----
(define (halls-in id) (keep (lambda (e) (and (eq? 'guild-hall (entity-prop e 'plan)) (eq? id (place-id (place-around '(cinderfell . 0) (entity-x e) (entity-y e)))))) (moor-entities 'building)))
(for-each (lambda (key) (check-true (list "no two settlements share" key) (distinct? (map (lambda (s) (field s key)) rows)))) '(ruler seat about rule rumor))
(check-true "they differ in who lives there, which guilds have halls, and what is sold and taught"
            (distinct? (map (lambda (s) (map (lambda (key) (field s key)) '(species halls services lessons goods))) rows)))
(for-each
  (lambda (s)
    (let* ((id (field s 'id)) (ps (folk id)) (offered (apply append (map person-services ps))))
      (check-true (list id "has people") (>= (length ps) (case (field s 'size) ((hamlet) 8) ((town) 20) (else 40))))
      (check-true (list id "of the species it should") (null? (keep (lambda (sp) (not (memq sp (cons (field s 'ruler-species) (field s 'species))))) (map person-species ps))))
      (check-true (list id "has its ruler") (member (field s 'ruler) (map person-name ps)))
      (check-true (list id "has a guard") (any? person-guard? ps))
      (check-equal (list id "has its halls") (length (field s 'halls)) (length (halls-in id)))
      (for-each (lambda (v) (check-true (list id "sells" v) (memq v offered))) (field s 'services))
      (for-each (lambda (l) (check-true (list id "teaches" l) (any? (lambda (p) (assq l (person-lessons p))) ps))) (field s 'lessons))
      (check-equal (list id "says who rules") (field s 'rule) (npc-topic-response (car (keep (lambda (p) (not (string=? (field s 'ruler) (person-name p)))) ps)) 'ruler 0))))
  rows)

;; ---- Every building can be entered, and has people, things, and things to steal ----
(define g (make-game))
(start-run! g 42 (car classes))
;; What a place's floors hold, once somebody has been there.
(define (floors p) (let loop ((n (place-depth-count p))) (if (= n 0) '() (cons (cons (place-id p) n) (loop (- n 1))))))
(define (inside p) (map (lambda (l) (run-level 42 l #f)) (floors p)))
(define shapes '()) ; what lies in each house of one plan
(for-each
  (lambda (p)
    (let* ((name (place-name p)) (front (passage-outer (car (place-passages p)))) (levels (inside p)) (items (apply append (map level-items levels))))
      (check-true (list name "has a way in") (equal? '(cinderfell . 0) (entrance-location front)))
      (check-true (list name "has people") (any? (lambda (id) (eq? (place-id p) (car (car (person-home id))))) crowd))
      (check-true (list name "has things") (>= (length items) 3))
      (check-true (list name "belongs to somebody, so that taking them is theft") (place-owner p))
      (when (place-plan p) (set! shapes (cons (cons (place-plan p) (map (lambda (it) (list (item-kind it) (item-amount it) (item-thing it))) items)) shapes)))))
  (keep (lambda (p) (eq? 'interior (place-kind p))) (places)))
(check-true "and few are the same inside" (>= (* 10 (length (unique (keep (lambda (s) (not (eq? 'guild-hall (car s)))) shapes))))
                                              (* 9 (count (lambda (s) (not (eq? 'guild-hall (car s)))) shapes))))
;; One of each plan, on foot: through the door, to everybody in it, and up the stairs.
(for-each
  (lambda (plan)
    (let* ((p (car (keep (lambda (p) (eq? plan (place-plan p))) (places)))) (front (car (place-passages p))) (out (passage-outer front)))
      (for-each (lambda (l) (check-equal (list l "is sound") '() (map-check p l (generate-map p l)))) (floors p))
      (game-teleport! g (entrance-x out) (entrance-y out) (+ (* 4 (atan 1)) (entrance-angle out)))
      (check-equal (list plan "at the door") (string-append "E: Enter " (place-name p)) (game-prompt g))
      (game-key! g 'e)
      (check-equal (list plan "is inside") (cons (place-id p) 1) (game-location g))
      (check-true (list plan "with somebody") (pair? (game-people g)))
      (game-visit! g '(cinderfell . 0) (entrance-x out) (entrance-y out) 0.0)))
  '(cottage longhouse shop tavern manor))

;; ---- What a shop sells goes by the settlement ----
(define smiths (keep (lambda (id) (memq 'graft-bench (person-services id))) crowd))
(define (stock id) (%dialogue-npc-set! g id) (map (lambda (w) (if (weapon? w) (weapon-id w) 'arrows)) (game-shop-stock g)))
(check-true "graft benches sell different weapons" (>= (length (unique (map stock smiths))) 8))
(check-true "Orlo sells them all" (= (length shop-weapons) (count (lambda (id) (not (eq? id 'arrows))) (stock 'orlo))))

;; ---- Dungeons ----
(for-each
  (lambda (p)
    (for-each (lambda (l) (check-equal (list (place-name p) l "is baked and sound") '() (let ((m (draft-map l))) (if m (map-check p l m) "no map")))) (floors p)))
  dungeons)
(check-true "of every theme" (>= (length (unique (map place-theme dungeons))) 5))

;; ---- Something worth finding within a minute's walk ----
;; Walks outward from everything worth finding, straight or slantwise, a tile at a time.
(define width (world-width moor))
(define tiles (world-layer moor 'tiles))
(define minute 180) ; tiles
(define worth (moor-entities 'settlement 'landmark 'wayside 'dungeon 'dungeon-entrance))
(define reached (make-bytevector (bytevector-length tiles) 0))
(define (index x y) (+ (cell x) (* width (cell y))))
(define (reach! i next)
  (if (and (= 0 (bytevector-u8-ref reached i)) (walkable-byte? (bytevector-u8-ref tiles i)))
      (begin (bytevector-u8-set! reached i 1) (cons i next))
      next))
(define (beside i next) (reach! (- i width) (reach! (+ i width) (reach! (- i 1) (reach! (+ i 1) next)))))
(let walk ((edge (let loop ((es worth) (acc '()))
                   (if (null? es)
                       acc
                       (let ((i (index (entity-x (car es)) (entity-y (car es))))) (loop (cdr es) (beside i (reach! i acc)))))))
           (steps 0))
  (when (and (pair? edge) (< steps minute))
    (walk (let loop ((edge edge) (next '())) (if (null? edge) next (loop (cdr edge) (beside (car edge) next)))) (+ steps 1))))
(define lonely ; on dry land, for the sea has nothing in it
  (let loop ((i 0) (acc '()))
    (cond ((or (= i (bytevector-length tiles)) (>= (length acc) 400)) acc)
          ((and (= 0 (bytevector-u8-ref reached i)) (walkable-byte? (bytevector-u8-ref tiles i)) (not (= 126 (bytevector-u8-ref tiles i)))) (loop (+ i 1) (cons (list (modulo i width) (quotient i width)) acc)))
          (else (loop (+ i 1) acc)))))
(check-equal "nowhere is more than a minute from something" '() lonely)

(check-done)
