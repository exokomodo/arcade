;; The automap marks the small places the player has found, by name, and no others.
(import (scheme base) (check) (only (ashmoor moor) moor-entities))
(include "ashmoor/main.scm")

(define texts '())
(define base-text km/text)
(set! km/text (lambda (str . rest) (set! texts (cons str texts)) (apply base-text str rest)))
(define (drawn? name) (set! texts '()) (draw-automap) (and (member name texts) #t))

(km-init)
(start-run! game 42 (car classes))
(define spot
  (car (filter (lambda (e) (string=? (entity-prop e 'name) "Peddler's Rest")) (moor-entities 'wayside))))
(game-teleport! game (- (entity-x spot) 8) (entity-y spot) 0.0)
(game-update! game 1/30 0 0 0)
(check-false "not before it is found" (drawn? "Peddler's Rest"))
(game-teleport! game (entity-x spot) (entity-y spot) 0.0)
(game-update! game 1/30 0 0 0)
(game-teleport! game (- (entity-x spot) 8) (entity-y spot) 0.0)
(check-true "and from then on" (drawn? "Peddler's Rest"))
(check-done)
