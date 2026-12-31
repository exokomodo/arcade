;; Draws the real cartridge in a flooded dungeon and in a dry one.
;; include resolves against the runfiles root, where Bazel runs tests.
(import (scheme base) (check) (only (ashmoor place) find-place place-entrances entrance-x entrance-y entrance-angle))
(include "ashmoor/main.scm")

;; Every flat rectangle of a frame, as (x y w h r g b a), but for the floor's, which are as
;; wide as the screen.
(define flats '())
(define base-rects km/draw-rects-instanced)
(set! km/draw-rects-instanced
  (lambda (rects)
    (set! flats (append (filter (lambda (r) (< (caddr r) screen-w)) rects) flats))
    (base-rects rects)))
(define (draw!) (set! flats '()) (km-draw))
(define (light r) (apply + (list-tail r 4)))
(define (bluish? r) (let ((c (list-tail r 4))) (>= (caddr c) (cadr c) (car c))))

(km-init)
(start-run! game 42 (car classes))
(define (enter! id)
  (let ((e (car (place-entrances (find-place id)))))
    (game-teleport! game (entrance-x e) (entrance-y e) (+ pi (entrance-angle e)))
    (game-key! game 'e)
    (game-set-creatures! game '())))

(enter! 'drowned-lamps)
(game-teleport! game 13.5 10.5 pi) ; at the end of the first tanks, looking along them
(draw!)
(check-true "water shows underground" (pair? flats))
(check-true "below the horizon, as a floor is" (null? (filter (lambda (r) (< (cadr r) horizon)) flats)))
(check-true "and it is blue" (null? (filter (lambda (r) (not (bluish? r))) flats)))
(check-true "darker than under the sky" (null? (filter (lambda (r) (>= (caddr (list-tail r 4)) 98)) flats)))
(let ((near (apply max (map cadr flats))) (far (apply min (map cadr flats))))
  (define (at y) (car (filter (lambda (r) (= (cadr r) y)) flats)))
  (check-true "and fades with distance" (> (light (at near)) (light (at far)))))
(game-ascend-crypt! game)

(enter! 'fourth-sister)
(draw!)
(check-equal "a dry one has none" '() flats)

(check-done)
