;; The place table, and the anchors that quests refer to.
(import (scheme base) (check) (ashmoor rng) (ashmoor world) (ashmoor place) (ashmoor factions)
        (ashmoor game_crypt))

(define (cell v) (exact (floor v)))
(define levels (start-levels 42 (make-rng 42)))
(define (level-at location)
  (let ((hit (assoc location levels)))
    (if hit (cdr hit) (build-crypt-level 42 location))))

;; ---- 1. The table ----
(check-equal "ids are unique" (length (places))
             (let loop ((ps (places)) (seen '()))
               (cond ((null? ps) (length seen))
                     ((memq (place-id (car ps)) seen) (loop (cdr ps) seen))
                     (else (loop (cdr ps) (cons (place-id (car ps)) seen))))))
(check-equal "Cinderfell is a town" 'town (place-kind (find-place 'cinderfell)))
(check-equal "a town has no levels below" 0 (place-depth-count (find-place 'cinderfell)))
(check-equal "Vel Aruun is a dungeon" 'dungeon (place-kind (find-place 'vel-aruun)))
(check-equal "Vel Aruun has three levels" 3 (place-depth-count (find-place 'vel-aruun)))
(check-equal "Vel Aruun's name" "Vel Aruun Barrow" (place-name (find-place 'vel-aruun)))
(check-false "unknown place" (find-place 'atlantis))

(for-each (lambda (loc) (check-true (list "location" loc) (location? loc)))
          '((cinderfell . 0) (vel-aruun . 1) (vel-aruun . 3)))
(for-each (lambda (loc) (check-false (list "not a location" loc) (location? loc)))
          '((cinderfell . 1) (vel-aruun . 0) (vel-aruun . 4) (vel-aruun . -1) (vel-aruun . 1.0)
            (atlantis . 0) ("vel-aruun" . 1) (vel-aruun 1) vel-aruun 1 #f ()))

;; Every dungeon can be entered from somewhere real, and left again.
(for-each
  (lambda (p)
    (for-each
      (lambda (e)
        (let ((w (level-world (level-at (entrance-location e)))))
          (check-equal "a door is there" tile:door (tile-at w (entrance-door-x e) (entrance-door-y e)))
          (check-false "leaving puts you on open floor" (solid? w (entrance-x e) (entrance-y e)))
          (check-true "within reach of the door"
                      (<= (+ (abs (- (entrance-x e) (entrance-door-x e) 0.5))
                             (abs (- (entrance-y e) (entrance-door-y e) 0.5)))
                          1))
          (check-equal "the door leads here" (place-id p)
                       (place-id (dungeon-at (entrance-location e) (entrance-door-x e) (entrance-door-y e))))))
      (place-entrances p))
    (check-equal "only dungeons have entrances" (eq? (place-kind p) 'dungeon)
                 (pair? (place-entrances p))))
  (places))
(check-false "no dungeon behind the shrine" (dungeon-at '(cinderfell . 0) 110 106))

;; ---- 2. Every quest names an anchor its level has, and no two share one ----
(let loop ((qs faction-quests) (seen '()))
  (when (pair? qs)
    (let* ((q (car qs)) (loc (faction-quest-location q)) (target (cons loc (faction-quest-anchor q))))
      (check-true "quest location exists" (location? loc))
      (check-true "quest anchor is a name" (symbol? (faction-quest-anchor q)))
      (check-false "quest anchor is its own" (member target seen))
      (check-true (list "anchor exists" target)
                  (assq (faction-quest-anchor q) (level-anchors (level-at loc))))
      (loop (cdr qs) (cons target seen)))))

(do ((seed 1 (+ seed 1))) ((> seed 8))
  (for-each
    (lambda (depth)
      (let* ((level (build-crypt-level seed (cons 'vel-aruun depth))) (w (level-world level))
             (anchors (level-anchors level)))
        (check-equal "anchor names" '(boss-room shrine-1 shrine-2) (map car anchors))
        (for-each
          (lambda (a)
            (check-true (list "anchor reachable" seed depth (car a))
                        (reachable? w (cell (world-spawn-x w)) (cell (world-spawn-y w))
                                    (cell (cadr a)) (cell (caddr a)))))
          anchors)))
    '(1 2 3)))

(check-done)
