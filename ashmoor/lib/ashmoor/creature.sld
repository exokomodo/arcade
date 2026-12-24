;; Barrow denizens: stats, and an AI that wakes on sight and closes to strike.
(define-library (ashmoor creature)
  (export creature-kinds make-creature creature? creature-kind creature-name
          creature-x creature-y creature-hp creature-max-hp creature-attack creature-defense
          creature-min-damage creature-max-damage creature-scale creature-flash
          creature-alive? creature-aggro? creature-hurt! creature-update! move-with-collision)
  (import (scheme base) (scheme inexact) (ashmoor world) (ashmoor raycast))
  (begin
    ;; kind name hp attack defense min-dmg max-dmg speed reach cooldown scale
    (define creature-kinds
      '((rat "Barrow Rat" 12 45 5 2 5 1.7 0.9 1.0 0.45)
        (skeleton "Restless Dead" 28 55 12 4 9 1.1 1.1 1.4 0.95)
        (wight "Aruun the Barrow-Wight" 70 65 18 6 13 1.25 1.2 1.6 1.1)))

    (define-record-type <creature>
      (%make-creature kind stats x y hp aggro cooldown flash)
      creature?
      (kind creature-kind)
      (stats %stats)
      (x creature-x %x-set!)
      (y creature-y %y-set!)
      (hp creature-hp %hp-set!)
      (aggro creature-aggro? %aggro-set!)
      (cooldown %cooldown %cooldown-set!)
      (flash creature-flash %flash-set!))

    (define (make-creature kind x y)
      (let ((stats (cdr (assq kind creature-kinds))))
        (%make-creature kind stats x y (list-ref stats 1) #f 0.5 0.0)))

    (define (stat c i) (list-ref (%stats c) i))
    (define (creature-name c) (stat c 0))
    (define (creature-max-hp c) (stat c 1))
    (define (creature-attack c) (stat c 2))
    (define (creature-defense c) (stat c 3))
    (define (creature-min-damage c) (stat c 4))
    (define (creature-max-damage c) (stat c 5))
    (define (speed c) (stat c 6))
    (define (reach c) (stat c 7))
    (define (attack-cooldown c) (stat c 8))
    (define (creature-scale c) (stat c 9))

    (define (creature-alive? c) (> (creature-hp c) 0))

    (define (creature-hurt! c amount)
      (%hp-set! c (max 0 (- (creature-hp c) amount)))
      (%aggro-set! c #t)
      (%flash-set! c 0.2))

    (define radius 0.25)

    (define (clear? w x y)
      (not (or (solid? w (- x radius) (- y radius)) (solid? w (+ x radius) (- y radius))
               (solid? w (- x radius) (+ y radius)) (solid? w (+ x radius) (+ y radius)))))

    ;; Moves along each axis separately so bodies slide along walls.
    ;; Returns the new position as a pair.
    (define (move-with-collision w x y dx dy)
      (let* ((nx (if (clear? w (+ x dx) y) (+ x dx) x))
             (ny (if (clear? w nx (+ y dy)) (+ y dy) y)))
        (cons nx ny)))

    ;; Steps the creature toward (px, py). Returns #t when it strikes.
    (define (creature-update! c dt w px py)
      (%flash-set! c (max 0.0 (- (creature-flash c) dt)))
      (%cooldown-set! c (max 0.0 (- (%cooldown c) dt)))
      (and (creature-alive? c)
           (let* ((dx (- px (creature-x c))) (dy (- py (creature-y c)))
                  (dist (sqrt (+ (* dx dx) (* dy dy)))))
             (when (and (not (creature-aggro? c)) (< dist 8)
                        (line-of-sight? w (creature-x c) (creature-y c) px py))
               (%aggro-set! c #t))
             (when (> dist 14) (%aggro-set! c #f))
             (and (creature-aggro? c)
                  (if (> dist (* 0.8 (reach c)))
                      (let* ((step (* (speed c) dt))
                             (p (move-with-collision w (creature-x c) (creature-y c)
                                                     (* step (/ dx dist)) (* step (/ dy dist)))))
                        (%x-set! c (car p))
                        (%y-set! c (cdr p))
                        #f)
                      (and (<= (%cooldown c) 0)
                           (begin (%cooldown-set! c (attack-cooldown c)) #t)))))))))
