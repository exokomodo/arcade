;; Drives the real cartridge's drawing through a day in Cinderfell.
;; include resolves against the runfiles root, where Bazel runs tests.
(import (scheme base) (scheme cxr) (check))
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

(define (townsfolk)
  (let loop ((bs (billboards)) (acc '()))
    (cond ((null? bs) (reverse acc))
          ((npc-kind? (caar bs)) (loop (cdr bs) (cons (car bs) acc)))
          (else (loop (cdr bs) acc)))))
(define (places) (map (lambda (b) (list (cadr b) (caddr b))) (townsfolk)))
(define (homes)
  (map (lambda (it) (list (item-x it) (item-y it)))
       (filter (lambda (it) (npc-kind? (item-kind it))) (game-items game))))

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

;; The barrow has no houses to light.
(game-teleport! game 11.5 14.5 (* 0.5 pi))
(game-key! game 'e)
(draw!)
(check-equal "no windows underground" '() panes)

(check-done)
