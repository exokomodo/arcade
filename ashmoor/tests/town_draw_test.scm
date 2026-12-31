;; Drives the real cartridge's drawing through a day in Cinderfell.
;; include resolves against the runfiles root, where Bazel runs tests.
(import (scheme base) (scheme cxr) (check) (rename (ashmoor place) (places all-places)) (only (ashmoor items) house-keys)
        (only (ashmoor moor) settlement-at))
(include "ashmoor/main.scm")

;; Colors of the window glow drawn over house walls, as (r g b a).
(define panes '())
(define base-sprite km/sprite)
(set! km/sprite
  (lambda (tex . rest)
    (when (eq? tex window-glow-tex)
      (set! panes (cons (list-tail rest 11) panes)))
    (apply base-sprite tex rest)))

(define (draw!)
  (set! panes '())
  (km-draw))

(define (wait-hours! hours) (game-update! game (* 120.0 hours) 0 0 0))

(define (townsfolk) (filter (lambda (b) (eq? (car b) 'person)) (billboards)))
(define (places) (map (lambda (b) (list (cadr b) (caddr b))) (townsfolk)))
(define (drawn) (near-people game (view-radius))) ; in the order of townsfolk
(define (homes)
  (map (lambda (p) (list (creature-x (person-body p)) (creature-y (person-body p)))) (drawn)))
(define (view-of id) (list-ref (list-ref (townsfolk) (index-of id (map person-id (drawn)))) 11))
(define (find-asleep) (let ((ps (filter (lambda (p) (person-asleep? game p)) (drawn)))) (and (pair? ps) (person-id (car ps)))))
(define (index-of x xs) (if (eq? x (car xs)) 0 (+ 1 (index-of x (cdr xs)))))

(km-init)
(start-run! game 42 (car classes))
;; Guards never stand still, so they are elsewhere.
(for-each (lambda (p) (when (person-guard? (person-id p)) (restore-person! p (list (person-id p) '(vel-aruun . 1) 1.5 1.5 0.0 0 #f #t))))
          (game-people game))
;; Facing Orlo's house from the south.
(game-teleport! game 106.5 113.5 (* -0.5 pi))

(define start (homes))
(check-equal "everyone in town" 10 (length (filter (lambda (at) (settlement-at (car at) (cadr at))) start)))
(check-equal "all at home at 9:00" start (places))
(draw!)
(check-equal "windows dark at 9:00" '() panes)

(wait-hours! 3)
(draw!)
(check-equal "windows dark at noon" '() panes)

;; Folk shift about, but only to the eye, and never far.
(wait-hours! 0.2)
(check-false "townsfolk shifted" (equal? start (places)))
(check-equal "their true places hold" start (homes))
(for-each
  (lambda (home place)
    (check-true "a step at most" (and (< (abs (- (car home) (car place))) 0.2)
                                      (< (abs (- (cadr home) (cadr place))) 0.2))))
  start (places))

(wait-hours! 11.8)
(draw!)
(check-true "windows lit at midnight" (pair? panes))
(check-true "warm amber" (let ((p (car panes))) (> (car p) (cadr p) (caddr p))))
(check-true "bright" (> (cadddr (car panes)) 150))

;; Asleep, people lie down, and those with a bed upstairs are not in the street.
(check-true "sleepers lie down" (let ((p (find-asleep))) (and p (eq? (view-of p) (person-art (person-species p) 'down)))))
(check-false "Orlo is in his bed" (memq 'orlo (map person-id (drawn))))
(start-run! game 42 (car classes))

;; The glow starts at dusk, deepens, and flickers.
(check-equal "none by day" 0 (window-glow 0.65 0.0 0))
(check-true "deepens with the dark" (< 0 (window-glow 0.6 0.0 0) (window-glow 0.3 0.0 0)))
(check-false "flickers" (= (window-glow 0.3 0.0 0) (window-glow 0.3 0.2 0)))

;; People face a way of their own: Orlo looks south, and turns to whoever speaks up.
(game-teleport! game 109.5 111.8 (* -0.5 pi))
(check-true "face from the south" (eq? (view-of 'orlo) (person-art 'hollow-kin 'front)))
(game-teleport! game 109.5 109.3 (* 0.5 pi))
(check-true "back from the north" (eq? (view-of 'orlo) (person-art 'hollow-kin 'back)))
(draw!)
(game-key! game 'e)
(draw!)
(game-key! game 'escape)
(check-true "face once spoken to" (eq? (view-of 'orlo) (person-art 'hollow-kin 'front)))
(check-equal "each view is as wide as its rows" '(14 24 14) (map (lambda (v) (vector-ref (person-art 'hollow-kin v) 1))
                                                             '(front down back)))
(creature-hurt! (person-body (game-person game 'orlo)) 9999)
(check-true "laid out when dead" (eq? (view-of 'orlo) (person-art 'hollow-kin 'down)))
(draw!)
(for-each
  (lambda (r)
    (let ((rows (cdr (assq (race-id r) species-art))))
      (check-true (list (race-id r) 'even 'rows)
                  (not (memv #f (map (lambda (row) (= (string-length row) (string-length (car rows)))) rows))))
      (check-true (list (race-id r) 'in 'the 'palette)
                  (not (memv #f (map (lambda (c) (or (char=? c #\.) (pair? (assv c palette))))
                                     (string->list (apply string-append rows))))))))
  races)

;; Across a street each species has an outline and colors of its own: laid over one another
;; at true size, most of any two pictures differs.
(define (color-at r x y) ; x and y in 20ths of a tile, from the middle of the feet
  (let* ((rows (cdr (assq (race-id r) species-art)))
         (n (length rows)) (w (string-length (car rows)))
         (unit (/ (race-height r) n 0.05)) ; 20ths of a tile to a pixel
         (row (exact (floor (- n (/ (+ y 0.5) unit)))))
         (col (exact (floor (+ (/ w 2) (/ (+ x 0.5) unit))))))
    (if (and (< -1 row n) (< -1 col w)) (string-ref (list-ref rows row) col) #\.)))
(define (likeness a b)
  (let loop ((x -14) (y 0) (same 0) (filled 0))
    (cond ((= y 26) (/ same filled))
          ((= x 14) (loop -14 (+ y 1) same filled))
          (else (let ((p (color-at a x y)) (q (color-at b x y)))
                  (if (and (char=? p #\.) (char=? q #\.))
                      (loop (+ x 1) y same filled)
                      (loop (+ x 1) y (+ same (if (char=? p q) 1 0)) (+ filled 1))))))))
(let loop ((rs races))
  (when (pair? rs)
    (for-each (lambda (other)
                (check-true (list (race-id (car rs)) 'unlike (race-id other))
                            (< (likeness (car rs) other) 1/4)))
              (cdr rs))
    (loop (cdr rs))))

;; Someone from a bare row, with nothing to talk about, still draws and says hello.
(add-person! '(wren (name . "Wren") (species . spore-folk) (guild . #f) (rank . 0)
                    (home (cinderfell . 0) 120.5 113.5 0.0) (services) (lessons) (level . 1)
                    (disposition . 50) (response . flee) (carries)))
(start-run! game 42 (car classes))
(game-teleport! game 120.5 114.5 (* -0.5 pi))
(game-key! game 'e)
(check-equal "talking to Wren" '(dialogue wren) (list (game-state game) (game-dialogue-npc game)))
(draw!)
(game-key! game 'escape)

;; The barrow has no houses to light.
(game-teleport! game 111.5 114.5 (* 0.5 pi))
(game-key! game 'e)
(draw!)
(check-equal "no windows underground" '() panes)

;; Every floor of every building draws, whichever way one looks, and is no crypt.
(start-run! game 42 (car classes))
(for-each (lambda (k) (game-carry! game k 1)) house-keys)
(define (go-through! e)
  (game-teleport! game (entrance-x e) (entrance-y e) (+ pi (entrance-angle e)))
  (when (eq? (string-ref (game-prompt game) 3) #\U) (game-key! game 'e))
  (game-key! game 'e))
(define names '())
(define (look-around!)
  (set! names (cons (world-name (game-world game)) names))
  (check-false "a roof overhead" (outdoors?))
  (check-equal "no crypt" 0 (dungeon-depth))
  (do ((i 0 (+ i 1))) ((= i 4))
    (draw!)
    (check-equal "no glow on the inside" '() panes)
    (game-turn! game (/ pi 2)))
  (check-true "lit" (pair? sconces)))
(for-each
  (lambda (p)
    (go-through! (passage-outer (car (place-passages p))))
    (look-around!)
    (for-each
      (lambda (w)
        (when (eq? (place-id p) (car (entrance-location (passage-outer w))))
          (go-through! (passage-outer w))
          (look-around!)
          (go-through! (passage-inner w))))
      (place-passages p))
    (go-through! (passage-inner (car (place-passages p)))))
  (filter (lambda (p) (and (eq? (place-kind p) 'interior) (not (place-door p)))) (all-places)))
(for-each (lambda (n) (check-true (list "drew" n) (member n names)))
          '("Ilsa's House" "Orlo's Workshop" "Orlo's Cellar" "Mirella's House" "Barnaby's House" "Barnaby's Attic"))

(check-done)
