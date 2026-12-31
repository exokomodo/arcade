;; Drives the real cartridge's drawing through a day in Cinderfell.
;; include resolves against the runfiles root, where Bazel runs tests.
(import (scheme base) (scheme cxr) (check) (rename (ashmoor place) (places all-places)) (only (ashmoor items) house-keys))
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
(define (homes)
  (map (lambda (p) (list (creature-x (person-body p)) (creature-y (person-body p)))) (game-people game)))
(define (view-of id) (list-ref (list-ref (townsfolk) (index-of id (people-ids))) 11))
(define (index-of x xs) (if (eq? x (car xs)) 0 (+ 1 (index-of x (cdr xs)))))

(km-init)
(start-run! game 42 (car classes))
;; Facing Orlo's house from the south.
(game-teleport! game 6.5 13.5 (* -0.5 pi))

(define start (homes))
(check-equal "four townsfolk" 4 (length start))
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

;; The glow starts at dusk, deepens, and flickers.
(check-equal "none by day" 0 (window-glow 0.65 0.0 0))
(check-true "deepens with the dark" (< 0 (window-glow 0.6 0.0 0) (window-glow 0.3 0.0 0)))
(check-false "flickers" (= (window-glow 0.3 0.0 0) (window-glow 0.3 0.2 0)))

;; People face a way of their own: Orlo looks south, and turns to whoever speaks up.
(game-teleport! game 9.5 11.8 (* -0.5 pi))
(check-true "face from the south" (eq? (view-of 'orlo) (person-art 'orlo 'front)))
(game-teleport! game 9.5 9.3 (* 0.5 pi))
(check-true "back from the north" (eq? (view-of 'orlo) (person-art 'orlo 'back)))
(draw!)
(game-key! game 'e)
(draw!)
(game-key! game 'escape)
(check-true "face once spoken to" (eq? (view-of 'orlo) (person-art 'orlo 'front)))
(check-equal "each view is as wide as its rows" '(16 24 16) (map (lambda (v) (vector-ref (person-art 'orlo v) 1))
                                                             '(front down back)))
(creature-hurt! (person-body (game-person game 'orlo)) 9999)
(check-true "laid out when dead" (eq? (view-of 'orlo) (person-art 'orlo 'down)))
(draw!)
(for-each
  (lambda (id) (check-true (list id 'has 'a 'picture) (assq (person-look id) person-arts)))
  (people-ids))

;; Someone from a bare row, with nothing to talk about, still draws and says hello.
(add-person! '(wren (name . "Wren") (species . spore-folk) (guild . #f) (rank . 0)
                    (home (cinderfell . 0) 20.5 13.5 0.0) (services) (lessons) (level . 1)
                    (disposition . 50) (response . flee) (carries) (look . mirella)))
(start-run! game 42 (car classes))
(game-teleport! game 20.5 14.5 (* -0.5 pi))
(game-key! game 'e)
(check-equal "talking to Wren" '(dialogue wren) (list (game-state game) (game-dialogue-npc game)))
(draw!)
(game-key! game 'escape)

;; The barrow has no houses to light.
(game-teleport! game 11.5 14.5 (* 0.5 pi))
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
  (filter (lambda (p) (eq? (place-kind p) 'interior)) all-places))
(for-each (lambda (n) (check-true (list "drew" n) (member n names)))
          '("Ilsa's House" "Orlo's Workshop" "Orlo's Cellar" "Mirella's House" "Barnaby's House" "Barnaby's Attic"))

(check-done)
