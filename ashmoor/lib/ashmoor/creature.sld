;; Barrow denizens & Lovecraftian horrors: stats, organ harvest tables,
;; telegraphed windups, stagger states, and wake-on-sight AI.
(define-library (ashmoor creature)
  (export creature-kinds make-creature creature? creature-kind creature-name
          creature-x creature-y creature-hp creature-max-hp creature-attack creature-defense
          creature-min-damage creature-max-damage creature-scale creature-flash
          creature-alive? creature-aggro? creature-hurt! creature-heal! creature-update! move-with-collision
          creature-drops creature-harvested? creature-harvest! creature-restore-slain!
          creature-windup creature-windup-duration creature-winding?
          creature-stagger creature-stagger! creature-staggered?
          creature-frenzy creature-frenzy! creature-frenzied?)
  (import (scheme base) (scheme inexact) (ashmoor world) (ashmoor raycast))
  (begin
    ;; kind name hp attack defense min-dmg max-dmg speed reach cooldown scale windup drops
    (define creature-kinds
      '((rat "Barrow Rat" 12 45 5 2 5 1.7 0.9 1.0 0.45 0.25 (rib-knuckle))
        (skeleton "Restless Dead" 28 55 12 4 9 1.1 1.1 1.4 0.95 0.4 (rib-spine))
        (wight "Aruun the Barrow-Wight" 70 65 18 6 13 1.25 1.2 1.6 1.1 0.55 (rib-spine hollow-bell))
        (gulp-hound "Gulp-Hound" 24 54 10 4 9 1.65 1.05 1.2 0.72 0.35 (gaping-maw))
        (chitin-stalker "Chitin-Stalker" 34 60 15 5 11 1.35 1.2 1.35 0.95 0.4 (serrated-mandible chitin-shard))
        (lantern-maw "Lantern-Maw" 42 58 12 6 13 0.95 1.3 1.6 1.05 0.55 (gaping-maw ichor-sac))
        (mire-shoggoth "Mire-Shoggoth" 64 62 11 7 15 0.85 1.45 1.75 1.2 0.65 (ichor-sac coiled-tendril))
        (sunken-thrall "Sunken Thrall" 30 52 10 4 10 1.05 1.15 1.45 0.95 0.45 (rib-knuckle coiled-tendril))
        (pale-choirist "Pale Choirist" 38 64 16 5 12 1.1 1.35 1.5 1.0 0.5 (whispering-tendril hollow-bell))
        (ocular-sentinel "Ocular Sentinel" 48 68 18 6 14 0.9 1.55 1.65 1.1 0.55 (vitreous-eye chitin-shard))
        (hollow-choir "The Hollow Choir" 95 72 22 9 18 1.15 1.5 1.7 1.3 0.7 (gaping-maw vitreous-eye hollow-bell))))

    (define-record-type <creature>
      (%make-creature kind stats x y hp aggro cooldown flash harvested windup stagger
                      frenzy-timer)
      creature?
      (kind creature-kind)
      (stats %stats)
      (x creature-x %x-set!)
      (y creature-y %y-set!)
      (hp creature-hp %hp-set!)
      (aggro creature-aggro? %aggro-set!)
      (cooldown %cooldown %cooldown-set!)
      (flash creature-flash %flash-set!)
      (harvested creature-harvested? %harvested-set!)
      (windup creature-windup %windup-set!)
      (stagger creature-stagger %stagger-set!)
      (frenzy-timer creature-frenzy %frenzy-set!))

    (define (make-creature kind x y)
      (let ((entry (assq kind creature-kinds)))
        (unless entry (error "unknown creature kind" kind))
        (let ((stats (cdr entry)))
          (%make-creature kind stats x y (list-ref stats 1) #f 0.5 0.0 #f 0.0 0.0 0.0))))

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
    (define (creature-windup-duration c) (stat c 10))
    (define (creature-drops c) (stat c 11))

    (define (creature-alive? c) (> (creature-hp c) 0))
    (define (creature-winding? c) (> (creature-windup c) 0.0))
    (define (creature-staggered? c) (> (creature-stagger c) 0.0))
    (define (creature-frenzied? c) (> (creature-frenzy c) 0.0))

    (define (creature-hurt! c amount)
      (%hp-set! c (max 0 (- (creature-hp c) amount)))
      (%aggro-set! c #t)
      (%flash-set! c 0.2)
      (when (= (creature-hp c) 0)
        (%windup-set! c 0.0)
        (%stagger-set! c 0.0)
        (%frenzy-set! c 0.0)))

    (define (creature-heal! c amount)
      (when (creature-alive? c)
        (%hp-set! c (min (creature-max-hp c) (+ (creature-hp c) amount)))))

    ;; Harvests organ parts once from a slain creature; returns '() otherwise.
    (define (creature-harvest! c)
      (if (and (not (creature-alive? c)) (not (creature-harvested? c)))
          (begin
            (%harvested-set! c #t)
            (creature-drops c))
          '()))

    ;; Lays a creature dead where a save left its corpse.
    (define (creature-restore-slain! c x y harvested?)
      (%x-set! c x)
      (%y-set! c y)
      (%hp-set! c 0)
      (%harvested-set! c harvested?))

    ;; Staggers a living creature for duration seconds and interrupts any windup.
    (define (creature-stagger! c duration)
      (when (and (creature-alive? c) (> duration 0))
        (%stagger-set! c (max (creature-stagger c) duration))
        (%windup-set! c 0.0)))

    ;; Maddens a living creature for duration seconds. The caller picks its target.
    (define (creature-frenzy! c duration)
      (when (and (creature-alive? c) (> duration 0))
        (%frenzy-set! c (max (creature-frenzy c) duration))
        (%aggro-set! c #t)))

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

    ;; Steps the creature toward (px, py) with telegraphed windups and stagger.
    ;; Returns #t when a windup finishes with the target still in reach.
    (define (creature-update! c dt w px py)
      (%flash-set! c (max 0.0 (- (creature-flash c) dt)))
      (%cooldown-set! c (max 0.0 (- (%cooldown c) dt)))
      (%stagger-set! c (max 0.0 (- (creature-stagger c) dt)))
      (%frenzy-set! c (max 0.0 (- (creature-frenzy c) dt)))
      (cond
        ((not (creature-alive? c))
         (%windup-set! c 0.0)
         #f)
        ((creature-staggered? c)
         (%windup-set! c 0.0)
         #f)
        (else
         (let* ((dx (- px (creature-x c))) (dy (- py (creature-y c)))
                (dist (sqrt (+ (* dx dx) (* dy dy)))))
           (when (and (not (creature-aggro? c)) (< dist 8)
                      (line-of-sight? w (creature-x c) (creature-y c) px py))
             (%aggro-set! c #t))
           (when (> dist 14)
             (%aggro-set! c #f)
             (%windup-set! c 0.0))
           (and (creature-aggro? c)
                (cond
                  ((creature-winding? c)
                   (let ((remaining (- (creature-windup c) dt)))
                     (if (<= remaining 0.0)
                         (begin
                           (%windup-set! c 0.0)
                           (%cooldown-set! c (attack-cooldown c))
                           (<= dist (* 1.15 (reach c))))
                         (begin
                           (%windup-set! c remaining)
                           #f))))
                  ((> dist (* 0.8 (reach c)))
                   (let* ((step (* (speed c) dt))
                          (p (move-with-collision w (creature-x c) (creature-y c)
                                                  (* step (/ dx dist)) (* step (/ dy dist)))))
                     (%x-set! c (car p))
                     (%y-set! c (cdr p))
                     #f))
                  ((<= (%cooldown c) 0.0)
                   (let ((wd (creature-windup-duration c)))
                     (if (<= wd 0.0)
                         (begin (%cooldown-set! c (attack-cooldown c)) #t)
                         (begin (%windup-set! c wd) #f))))
                  (else #f)))))))))
