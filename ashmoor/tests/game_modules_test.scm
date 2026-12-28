;; Covers the libraries behind (ashmoor game) directly: seeded crypt decoration, trade, and
;; the save bridge. (ashmoor game) must re-export their public names unchanged.
(import (scheme base) (scheme inexact) (check) (ashmoor rng) (ashmoor character) (ashmoor weapons)
        (ashmoor alchemy) (ashmoor factions) (ashmoor creature)
        (prefix (ashmoor game_crypt) crypt:)
        (prefix (ashmoor game_trade) trade:)
        (prefix (ashmoor game_save) save:)
        (ashmoor game))

;; Crypt levels depend only on seed and depth.
(define (spots level)
  (list (map (lambda (e) (list (lock-entry-x e) (lock-entry-y e) (lock-entry-loot e)))
             (crypt:level-locks level))
        (map (lambda (e) (list (trap-entry-x e) (trap-entry-y e))) (crypt:level-traps level))
        (map (lambda (s) (list (quest-site-quest s) (quest-site-x s) (quest-site-y s)))
             (crypt:level-sites level))
        (crypt:level-down-spot level)))

(for-each
  (lambda (depth)
    (let ((level (crypt:build-crypt-level 42 depth)))
      (check-equal "same seed, same level" (spots level) (spots (crypt:build-crypt-level 42 depth)))
      (check-equal "a door and two chests" 3 (length (crypt:level-locks level)))
      (check-equal "traps grow with depth" (+ 2 depth) (length (crypt:level-traps level)))
      (check-equal "stairs down above the last tier" (< depth 3)
                   (and (crypt:level-down-spot level) #t))))
  '(1 2 3))

;; Presets save by name, custom classes in full.
(define custom (make-custom-class "Mender" "Mends." '(blade) '(armor)
                                  (list (car attributes) (cadr attributes)) 'combat))
(check-true "preset class" (eq? (car classes) (save:decode-class (save:encode-class (car classes)))))
(check-equal "custom class" (save:encode-class custom)
             (save:encode-class (save:decode-class (save:encode-class custom))))

;; Weapons keep every field and which one is equipped.
(define dirk (find-weapon 'maw-hilt-dirk))
(define weapon-data (list (save:weapon->alist starting-weapon #f) (save:weapon->alist dirk #t)))
(define restored (save:restore-weapons weapon-data))
(check-equal "equipped weapon" (weapon-id dirk) (weapon-id (cdr restored)))
(check-equal "weapon fields" weapon-data
             (map (lambda (w) (save:weapon->alist w (eq? w (cdr restored)))) (car restored)))

;; Armor, brewed potions, and keepsakes.
(define c (make-character (car classes) default-race default-birthsign))
(define inv (make-inventory))
(define cuirass (find-armor 'moor-hide-cuirass))
(inv-add-item! inv cuirass)
(inv-equip! inv cuirass)
(inv-add-item! inv (find-armor 'iron-plate-helm))
(inv-add-item! inv '((name . "Tin Bell") (weight . 0.5)))
(inv-add-potion! inv
                 (let loop ((rng (make-rng 1)))
                   (or (brew-organ-potion c 'gaping-maw 'hollow-bell rng) (loop rng))))
(define inventory-data (save:encode-inventory inv))
(check-equal "inventory entries" 4 (length inventory-data))
(check-equal "inventory round trip" (map (lambda (e) (assq 'id e)) inventory-data)
             (map (lambda (e) (assq 'id e))
                  (save:encode-inventory
                    (save:restore-inventory c inventory-data '() (car restored) (cdr restored)))))

;; Factions keep rank, reputation, and undecided quests.
(define fst (make-faction-state))
(join-faction! fst (car faction-ids))
(adjust-rep! fst (car faction-ids) 7)
(accept-faction-quest! fst (faction-quest-id (car faction-quests)))
(define faction-data (save:encode-factions fst))
(check-equal "faction round trip" faction-data
             (save:encode-factions (save:restore-factions c faction-data)))

;; (ashmoor game) re-exports the same bindings.
(check-true "trade binding" (eq? trade:game-buy-weapon! game-buy-weapon!))
(check-true "save binding" (eq? save:game-load! game-load!))
(check-true "crypt binding" (eq? crypt:game-site-choices game-site-choices))


;; The Hollow Choir guards only the deepest level; Aruun is the first level's boss.
(define (count kind creatures)
  (let loop ((cs creatures) (n 0))
    (cond ((null? cs) n)
          ((eq? (creature-kind (car cs)) kind) (loop (cdr cs) (+ n 1)))
          (else (loop (cdr cs) n)))))
(define g (make-game))
(do ((seed 1 (+ seed 1))) ((> seed 40))
  (start-run! g seed (car classes))
  (game-teleport! g 11.5 14.3 (* 2 (atan 1)))
  (game-key! g 'e)
  (check-equal (list "in the barrow" seed) 1 (game-crypt-depth g))
  (check-equal (list "no Choir on level 1" seed) 0 (count 'hollow-choir (game-creatures g)))
  (check-equal (list "Aruun on level 1" seed) 1 (count 'wight (game-creatures g))))
(check-true "the Choir guards level 3"
            (> (count 'hollow-choir (crypt:level-creatures (crypt:build-crypt-level 42 3))) 0))

(check-done)
