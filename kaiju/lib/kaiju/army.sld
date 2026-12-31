;; Growth limits, and the people who object to being eaten.
(define-library (kaiju army)
  (export add-meal digest
          make-unit unit-kind unit-up unit-heading unit-altitude unit-step! unit-size unit-ground?
          unit->list list->unit
          unit-hp unit-max-hp unit-hurt! unit-windup unit-attack stomp-radius
          wanted-units pick-kind spawn-kind hit-damage height-after-defeat)
  (import (scheme base) (scheme inexact) (kaiju sphere))
  (begin
    ;; A meal is growth waiting to happen, as a fraction of height.
    (define stomach 0.10)
    (define digestion 0.011) ; per second, so nonstop eating triples height in 100 seconds
    (define (add-meal meal more) (min stomach (+ meal more)))
    ;; Returns growth now and the meal left.
    (define (digest meal dt)
      (let ((now (min meal (* digestion dt)))) (values now (- meal now))))

    (define-record-type <unit>
      (%make-unit kind up heading reload roll size hp attack windup)
      unit?
      (kind unit-kind)
      (up unit-up unit-up-set!)                ; unit vector over the planet
      (heading unit-heading unit-heading-set!) ; unit tangent
      (reload unit-reload unit-reload-set!)    ; seconds until it can fire
      (roll unit-roll)                         ; 0 to 1, so units don't move in lockstep
      (size unit-size)                         ; meters: length, or height for a mech
      (hp unit-hp unit-hp-set!)
      (attack unit-attack unit-attack-set!)    ; what a mech is winding up: salvo, stomp, or #f
      (windup unit-wound unit-wound-set!))     ; seconds into the warning

    ;; For snapshots, in the order of the fields.
    (define (unit->list u)
      (list (unit-kind u) (unit-up u) (unit-heading u) (unit-reload u) (unit-roll u) (unit-size u) (unit-hp u) (unit-attack u) (unit-wound u)))
    (define (list->unit fields) (apply %make-unit fields))

    ;; #(size speed range reload damage reference-height hp). Sizes, ranges, and heights are in meters, times
    ;; (natural-size), so the forces of a bigger world match what stands on it. Against a big kaiju,
    ;; range and speed stretch so units stay in the fight.
    (define (stats kind)
      (case kind
        ((tank) #(7.0 13.0 42.0 3.2 7.0 8.0 0.0))
        ((helicopter) #(13.0 30.0 80.0 3.6 7.0 40.0 0.0))
        ((destroyer) #(40.0 14.0 220.0 4.5 7.0 60.0 8.0))
        ((mech) #(0.0 14.0 400.0 3.0 9.0 800.0 200.0)) ; sized by mech-bodies instead
        (else #(19.0 130.0 150.0 2.4 8.0 120.0 0.0))))
    (define mech-bodies 0.55)  ; a mech's height, in the kaiju's
    (define windup-seconds 1.1)
    (define (stat unit i) (vector-ref (stats (unit-kind unit)) i))
    (define (unit-max-hp unit) (stat unit 6))
    ;; Returns #t if this destroys it. Units without hit points fall to anything.
    (define (unit-hurt! unit damage)
      (unit-hp-set! unit (max 0.0 (- (unit-hp unit) damage)))
      (= (unit-hp unit) 0.0))
    ;; How far (0 to 1) a mech's warning has come, or #f.
    (define (unit-windup unit) (and (unit-attack unit) (min 1.0 (/ (unit-wound unit) windup-seconds))))
    (define (stomp-radius unit) (* 1.8 (unit-size unit)))
    (define (unit-ground? unit) (and (memq (unit-kind unit) '(tank destroyer mech)) #t))
    (define (range unit height)
      (max (* (natural-size) (stat unit 2)) (* (case (unit-kind unit) ((destroyer) 3.5) ((mech) 2.5) (else 1.7)) height)))
    (define (speed unit height)
      (max (stat unit 1) (* (case (unit-kind unit) ((tank) 0.2) ((destroyer mech) 0.15) ((helicopter) 0.6) (else 0.9)) height)))
    (define (unit-altitude unit height)
      (case (unit-kind unit)
        ((tank destroyer mech) 0.0)
        ((helicopter) (max (* 22.0 (natural-size)) (* (+ 0.7 (* 0.3 (unit-roll unit))) height)))
        (else (max (* 60.0 (natural-size)) (* (+ 1.3 (* 0.4 (unit-roll unit))) height)))))

    (define (toward from to) ; unit tangent at `from` pointing at `to`
      (let ((d (add to (scale from (- (dot to from))))))
        (if (< (dot d d) 1e-16) (frame-ahead (make-frame from #(0.31 0.42 0.85))) (normalize d))))

    (define (make-unit kind up height roll)
      (%make-unit kind up (frame-ahead (make-frame up #(0.31 0.42 0.85))) (+ 0.5 (* 2.0 roll)) roll
                  (if (eq? kind 'mech) (* mech-bodies height) (* (natural-size) (vector-ref (stats kind) 0)))
                  (vector-ref (stats kind) 6) #f 0.0))

    (define (ahead-of up heading meters) (frame-walk (make-frame up heading) 0.0 1.0 (/ meters (planet-radius))))
    ;; The heading nearest to `want` with a ship's length of water ahead, or #f.
    ;; ponytail: hugs the shore and can wait in a bay. Search for a route if ships get stuck a lot.
    (define (open-water unit want water?)
      (let* ((up (unit-up unit)) (side (cross up want)))
        (let loop ((angles '(0.0 0.5 -0.5 1.0 -1.0 1.6 -1.6 2.4 -2.4 3.1)))
          (and (pair? angles)
               (let ((way (add (scale want (cos (car angles))) (scale side (sin (car angles))))))
                 (if (water? (frame-up (ahead-of up way (unit-size unit)))) way (loop (cdr angles))))))))

    ;; Move for dt seconds against a kaiju standing at `target`. Returns #t when it fires, or for a
    ;; mech, salvo or stomp. Ships keep to where `water?` is true of a unit vector.
    (define (unit-step! unit target height dt . water)
      (let* ((up (unit-up unit)) (reach (range unit height)) (roll (unit-roll unit))
             (away (* (planet-radius) (acos (max -1.0 (min 1.0 (dot up target))))))
             (at-it (toward up target)) (across (cross up at-it))
             (want (case (unit-kind unit)
                     ;; Drive in, hold at range, and back off if the kaiju gets close.
                     ((tank) (cond ((> away (* (+ 0.6 (* 0.3 roll)) reach)) at-it)
                                   ((< away (* 0.35 reach)) (scale at-it -1.0))
                                   (else #f)))
                     ;; Sail into range, then cruise past side-on.
                     ((destroyer)
                      (let ((way (cond ((> away (* 0.7 reach)) at-it)
                                       ((< away (* 0.3 reach)) (scale at-it -1.0))
                                       (else (if (< roll 0.5) across (scale across -1.0))))))
                        (if (pair? water) (open-water unit way (car water)) way)))
                     ((mech) at-it)
                     ;; Circle.
                     ((helicopter)
                      (normalize (add (scale at-it (max -1.0 (min 1.0 (/ (- away (* 0.65 reach)) (* 0.3 reach)))))
                                      (scale across (if (< roll 0.5) 0.7 -0.7)))))
                     ;; Fly straight through, then turn around for another pass.
                     (else (if (or (> away (* 2.5 reach)) (> (dot (unit-heading unit) at-it) 0.6)) at-it (unit-heading unit)))))
             (turning (min 1.0 (* dt (case (unit-kind unit) ((jet) 1.6) ((destroyer) 1.0) (else 3.0)))))
             (heading (if want
                          (let ((h (add (scale (unit-heading unit) (- 1.0 turning)) (scale want turning))))
                            (if (< (dot h h) 1e-6) (cross up want) h))
                          (unit-heading unit)))
             (still (make-frame up heading))
             ;; Mechs plant their feet to attack, and once they're close.
             (go? (and want (not (and (eq? (unit-kind unit) 'mech)
                                      (or (unit-attack unit) (< away (* 1.4 (unit-size unit))))))))
             (ahead (if go? (ahead-of up heading (* (speed unit height) dt)) still))
             ;; A ship that is still turning away from the shore stops short of it.
             (moved (if (and go? (eq? (unit-kind unit) 'destroyer) (pair? water) (not ((car water) (frame-up ahead)))) still ahead)))
        (unit-up-set! unit (frame-up moved))
        (unit-heading-set! unit (frame-ahead moved))
        (unit-reload-set! unit (- (unit-reload unit) dt))
        (cond ((unit-attack unit) (wind-up! unit dt))
              ((and (<= (unit-reload unit) 0.0) (< away reach))
               (unit-reload-set! unit (* (stat unit 3) (+ 0.8 (* 0.4 roll))))
               (if (eq? (unit-kind unit) 'mech)
                   (begin
                     (unit-attack-set! unit (if (< away (stomp-radius unit)) 'stomp 'salvo))
                     (unit-wound-set! unit 0.0)
                     #f)
                   #t))
              (else #f))))

    ;; Returns the attack once its warning is over.
    (define (wind-up! unit dt)
      (let ((attack (unit-attack unit)))
        (unit-wound-set! unit (+ (unit-wound unit) dt))
        (and (>= (unit-wound unit) windup-seconds)
             (begin (unit-attack-set! unit #f) attack))))

    ;; Alert runs from 0 to 5.
    (define (wanted-units alert) (exact (floor (* 1.7 alert))))
    (define (pick-kind kaiju-height roll)
      (let* ((height (/ kaiju-height (natural-size)))
             (kinds (cond ((< height 25.0) '(tank)) ((< height 80.0) '(tank helicopter))
                         ((< height 200.0) '(tank helicopter jet)) (else '(helicopter jet)))))
        (list-ref kinds (exact (floor (* roll (length kinds)))))))
    ;; What to send to a spot, or #f if nothing suits it. A stage 4 kaiju in enough trouble gets a
    ;; mech if none is out. Ships take over the sea as alert rises, soonest on ocean worlds.
    (define (spawn-kind height alert roll water? ocean-world? mech-out?)
      (let ((ships (if water? (min 0.95 (+ (if ocean-world? 0.5 0.2) (* 0.1 alert))) 0.0)))
        (cond ((and (>= height 250.0) (>= alert 3.5) (not mech-out?)) 'mech)
              ((< roll ships) 'destroyer)
              (else (let ((kind (pick-kind height (/ (- roll ships) (- 1.0 ships)))))
                      (and (not (and water? (eq? kind 'tank))) kind))))))
    ;; Out of 100.
    (define (hit-damage kind height)
      (let ((s (stats kind))) (* (vector-ref s 4) (min 1.0 (sqrt (/ (* (natural-size) (vector-ref s 5)) height))))))

    (define (height-after-defeat height)
      (let loop ((floor-height min-height) (stages '(25.0 80.0 250.0 800.0 2500.0 12500.0 125000.0 1.25e6 12.5e6)))
        (if (and (pair? stages) (>= height (car stages)))
            (loop (car stages) (cdr stages))
            (max floor-height (* 0.8 height)))))))
