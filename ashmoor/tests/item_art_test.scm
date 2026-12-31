;; Draws the real cartridge with every kind of thing and furniture lying about.
;; include resolves against the runfiles root, where Bazel runs tests.
(import (scheme base) (check) (ashmoor items) (ashmoor item_art)
        (only (ashmoor weapons) weapon-palette))
(include "ashmoor/main.scm")

(define drawn '())
(define base-text text)
(set! text (lambda (str . rest)
             (set! drawn (cons str drawn))
             (apply base-text str rest)))

(define (all? pred xs) (or (null? xs) (and (pred (car xs)) (all? pred (cdr xs)))))
(define (even-rows? rows pal)
  (all? (lambda (row)
          (and (= (string-length row) (string-length (car rows)))
               (all? (lambda (ch) (or (char=? ch #\.) (assv ch pal))) (string->list row))))
        rows))

(define weapons (append (map plain-weapon weapon-skills) shop-weapons guild-weapons))
(define organs
  (append alchemical-organs '(chitin-shard) alchemical-plants))
(define brew (make-potion "Red Draught" '((restore-health 19 18)) '() 16 52 0.5 '(gaping-maw ichor-sac)))

(for-each (lambda (w) (check-true (list (weapon-id w) 'art) (even-rows? (item-art w) weapon-palette)))
          weapons)
(for-each (lambda (thing) (check-true (list thing 'art) (even-rows? (item-art thing) palette)))
          (append (list brew) organs clutter-catalog arrow-catalog armor-catalog))
(for-each (lambda (t) (check-true (list (thing-name t) 'art) (even-rows? (item-art t) palette))) (append loose-catalog (list (filled-jar 5))))
(let ((arts (map item-art (append clutter-catalog organs arrow-catalog))))
  (let loop ((as arts))
    (when (pair? as)
      (check-false "each is drawn as itself" (member (car as) (cdr as)))
      (loop (cdr as)))))
(for-each
  (lambda (kind)
    (let ((rows (furnishing-art kind)))
      (check-true (list kind 'art) (even-rows? rows palette))
      (for-each
        (lambda (h)
          (check-equal "a solid board at each height"
                       #f (memv #\k (string->list
                                      (list-ref rows (- (length rows) (exact (round (/ h item-pixel)))))))))
        (furnishing-heights kind))))
  '(table shelf bed locker signpost inscription campfire))

(km-init)
(start-run! game 42 (car classes))
(define base-billboards (length (billboards)))
(game-teleport! game 118.5 113.5 0)
(define things
  (list (find-weapon 'maw-hilt-dirk) (find-armor 'iron-plate-helm) brew 'mending 'ichor-sac
        (find-clutter 'candle) (find-arrow 'iron-arrow) '((id . k) (name . "Old Key") (kind . key) (weight . 0.1))))
(for-each (lambda (thing)
            (game-carry! game thing 1)
            (check-equal (list thing 'drops) 1 (game-drop-item! game thing)))
          things)
(check-true "all are drawn" (>= (length (billboards)) (length things)))
(km-draw)
(check-true "the prompt" (member (game-prompt game) drawn))
(check-true "with its weight and value" (member (game-prompt-detail game) drawn))

;; Standing before each piece of furniture, in town and below.
(define (look-at-furniture!)
  (for-each (lambda (f)
              (game-teleport! game (+ (furnishing-x f) 0.9) (furnishing-y f) pi)
              (km-draw))
            (game-furniture game)))
(look-at-furniture!)

(game-carry! game 'ichor-sac 2)
(game-carry! game (find-clutter 'plate) 3)
(game-key! game 'i)
(for-each (lambda (k) (game-key! game k)) '(tab tab tab))
(check-equal "the Misc tab" 'misc (game-inv-tab game))
(set! drawn '())
(km-draw)
(check-true "names the stacks" (member "Pewter Plate (3)" drawn))
(check-true "and offers to drop them" (member "X: Drop" drawn))
(game-carry! game (find-clutter 'plate) 1 'ilsa)
(set! drawn '())
(km-draw)
(check-true "and says which are stolen" (member "Pewter Plate (4) (1 stolen)" drawn))

(check-done)
