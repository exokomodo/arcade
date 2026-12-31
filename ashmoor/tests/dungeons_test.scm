;; The hand-finished dungeons as a set: how many there are, that no two are alike, that each
;; keeps something found nowhere else, and that each can be entered, explored, and left.
;; game_map_test checks that everything on each level can be reached.
(import (scheme base) (scheme file) (scheme inexact) (scheme process-context) (check)
        (only (komodo world) entity-prop)
        (ashmoor world) (ashmoor moor) (ashmoor place) (ashmoor dialogue) (ashmoor character) (ashmoor creature)
        (ashmoor weapons) (ashmoor items) (ashmoor factions) (ashmoor alchemy) (ashmoor dungeon_interact)
        (ashmoor game_crypt) (ashmoor game_map) (ashmoor save) (ashmoor game))

(define pi (* 4 (atan 1)))
(define (cell v) (exact (floor v)))
(define (append-map f xs) (apply append (map f xs)))
(define (any? ok? xs) (and (pair? xs) (or (ok? (car xs)) (any? ok? (cdr xs)))))
(define (count ok? xs) (length (filter ok? xs)))
(define (distinct xs)
  (cond ((null? xs) '()) ((member (car xs) (cdr xs)) (distinct (cdr xs))) (else (cons (car xs) (distinct (cdr xs))))))
(define (contains? s part)
  (let ((n (string-length part)))
    (let loop ((i 0))
      (and (<= (+ i n) (string-length s))
           (or (string=? (substring s i (+ i n)) part) (loop (+ i 1)))))))

(define dungeons (filter (lambda (p) (and (eq? (place-kind p) 'dungeon) (not (place-door p)))) (places))) ; not those of the editor
(define ids (map place-id dungeons))
;; Every level, as (location . level).
(define levels (map (lambda (l) (cons l (load-level maps-dir l)))
                    (filter (lambda (l) (memq (car l) ids)) (dungeon-levels))))
(define (levels-of id) (map cdr (filter (lambda (l) (eq? (caar l) id)) levels)))

;; ---- 1. Enough of them, and no two alike ----
(check-true (list "8 to 10 dungeons" (length dungeons)) (<= 8 (length dungeons) 10))

(define (open-floor level)
  (let ((w (level-world level)))
    (let loop ((i 0) (n 0))
      (if (= i (bytevector-length (world-tiles w)))
          n
          (loop (+ i 1) (if (ground-tile? (bytevector-u8-ref (world-tiles w) i)) (+ n 1) n))))))
;; Which of the kinds of creature there are live in a dungeon, in the order of that table.
(define (denizens id)
  (let ((here (append-map (lambda (l) (map creature-kind (level-creatures l))) (levels-of id))))
    (filter (lambda (kind) (memq kind here)) (map car creature-kinds))))
(for-each
  (lambda (what of)
    (check-equal (list "each has its own" what) (length ids) (length (distinct (map of ids)))))
  '(size creatures)
  (list (lambda (id) (map open-floor (levels-of id))) denizens))
(check-true "some are one level deep and some go further"
            (>= (length (distinct (map place-depth-count dungeons))) 3))
(check-equal "every level has a name of its own" (length levels)
             (length (distinct (map (lambda (l) (level-name (car l))) levels))))

;; ---- 2. Each keeps something found nowhere else ----
(define (treasure? it)
  (or (eq? (item-kind it) 'reliquary) (and (eq? (item-kind it) 'weapon) (memq (item-thing it) relics) #t)))
;; Where each lies, as (location . item).
(define treasures
  (append-map (lambda (l) (map (lambda (it) (cons (car l) it)) (filter treasure? (level-items (cdr l))))) levels))
(define (treasure-of id) (car (filter (lambda (t) (eq? (caar t) id)) treasures)))
(for-each
  (lambda (id) (check-equal (list id "has one treasure") 1 (count (lambda (t) (eq? (caar t) id)) treasures)))
  ids)
(for-each
  (lambda (r)
    (check-equal (list (weapon-id r) "lies in one place") 1 (count (lambda (t) (eq? (item-thing (cdr t)) r)) treasures))
    (check-equal (list (weapon-id r) "is found by its ID") r (find-weapon (weapon-id r)))
    (check-false (list (weapon-id r) "is not for sale") (memq r shop-weapons))
    (check-true (list (weapon-id r) "is a thing of its own")
                (= 1 (count (lambda (w) (or (eq? (weapon-id w) (weapon-id r)) (string=? (weapon-name w) (weapon-name r))))
                            (append relics shop-weapons)))))
  relics)
(for-each
  (lambda (t)
    (unless (eq? (caar t) 'vel-aruun) ; whose Aruun waits on the first level
      (check-equal (list (caar t) "keeps it at the bottom") (place-depth-count (find-place (caar t))) (cdar t)))
    (let ((boss (cdr (assq 'boss-room (level-anchors (cdr (assoc (car t) levels)))))))
      (check-true (list (caar t) "in its great room")
                  (< (+ (abs (- (item-x (cdr t)) (car boss))) (abs (- (item-y (cdr t)) (cadr boss)))) 5))))
  treasures)

;; ---- 3. In by the door, down to the bottom, out with the treasure, and saved ----
(define save-file (string-append (or (get-environment-variable "TEST_TMPDIR") "/tmp") "/dungeons-save.scm"))
(define (new-run) (let ((g (make-game))) (start-run! g 42 (car classes)) g))
(define (enter! g id)
  (let ((e (car (place-entrances (find-place id)))))
    (game-teleport! g (entrance-x e) (entrance-y e) (+ pi (entrance-angle e)))
    (check-equal (list id "at the door") (string-append "E: Enter " (place-name (find-place id))) (game-prompt g))
    (game-key! g 'e)))
(define (repeat n f) (when (> n 0) (f) (repeat (- n 1) f)))

(for-each
  (lambda (p)
    (let* ((id (place-id p)) (depth (place-depth-count p)) (g (new-run)) (t (treasure-of id)))
      (check-equal (list id "one door") 1 (length (place-entrances p)))
      (enter! g id)
      (check-equal (list id "inside") (cons id 1) (game-location g))
      (repeat (- (cdar t) 1) (lambda () (check-true (list id "goes down") (game-descend-crypt! g))))
      (check-equal (list id "at the treasure's level") (level-name (car t)) (game-place-name g))
      (game-set-creatures! g '())
      (game-teleport! g (- (item-x (cdr t)) 0.4) (item-y (cdr t)) 0.0)
      (check-true (list id "sees it" (game-prompt g))
                  (contains? (game-prompt g) (if (item-thing (cdr t)) (weapon-name (item-thing (cdr t))) "Reliquary")))
      (game-key! g 'e)
      (check-false (list id "takes it") (any? treasure? (game-items g)))
      (check-true (list id "saves") (game-save! g save-file))
      (let ((g2 (make-game)))
        (check-true (list id "loads") (game-load! g2 save-file))
        (check-equal (list id "in the same place") (car t) (game-location g2))
        (check-false (list id "still taken") (any? treasure? (game-items g2)))
        (when (item-thing (cdr t))
          (check-true (list id "still carried")
                      (any? (lambda (w) (eq? (weapon-id w) (weapon-id (item-thing (cdr t))))) (game-weapons g2)))))
      (repeat (cdar t) (lambda () (game-ascend-crypt! g)))
      (check-equal (list id "back out") '(cinderfell . 0) (game-location g))))
  dungeons)
(delete-file save-file)

;; ---- 4. Nobody recites them all ----
(check-equal "directions name the three nearest" 3
             (count (lambda (p) (contains? (npc-topic-response 'mirella 'nearby 0) (place-name p))) dungeons))

(check-done)
