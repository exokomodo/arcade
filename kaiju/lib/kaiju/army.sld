;; The people who object to being eaten.
(define-library (kaiju army)
  (export make-unit unit? unit-kind unit-up unit-up-set! unit-heading unit-altitude unit-step! unit-size unit-ground?
          unit->list list->unit
          unit-hp unit-max-hp unit-hurt! unit-weak? unit-armored? unit-toss! unit-settle! unit-aloft? unit-fling unit-fling-set! unit-windup unit-attack stomp-radius
          wanted-units pick-kind spawn-kind hit-damage
          unit-roll unit-sees? unit-sees-set! unit-look unit-look-set! unit-way unit-way-set! unit-way-left unit-way-left-set! road-unit?)
  (import (scheme base) (scheme inexact) (kaiju sphere) (kaiju combat))
  (begin
    (define-record-type <unit>
      (%make-unit kind up heading reload roll size hp attack windup max-hp lift fling braced base sees look way way-left)
      unit?
      (kind unit-kind)
      (up unit-up unit-up-set!)                ; unit vector over the planet
      (heading unit-heading unit-heading-set!) ; unit tangent
      (reload unit-reload unit-reload-set!)    ; seconds until it can fire
      (roll unit-roll)                         ; 0 to 1, so units don't move in lockstep
      (size unit-size)                         ; meters: length, or height for a mech
      (hp unit-hp unit-hp-set!)
      (attack unit-attack unit-attack-set!)    ; what it is winding up: shot, or for a mech salvo or stomp, or #f
      (windup unit-wound unit-wound-set!)      ; seconds into the warning
      (max-hp unit-max-hp)
      (lift unit-lift unit-lift-set!)          ; meters it has been knocked up,
      (fling unit-fling unit-fling-set!)       ; how fast it still rises,
      (braced unit-braced unit-braced-set!)    ; and seconds until that can happen again
      (base unit-base unit-base-set!)          ; meters above the ground of what it stands on or climbs
      (sees unit-sees? unit-sees-set!)         ; did it see the kaiju when it last looked?
      (look unit-look unit-look-set!)          ; seconds until it looks again
      (way unit-way unit-way-set!)             ; the unit vector of the next corner on its way, or #f,
      (way-left unit-way-left unit-way-left-set!)) ; and seconds until it thinks again

    ;; For snapshots, in the order of the fields.
    (define (unit->list u)
      (list (unit-kind u) (unit-up u) (unit-heading u) (unit-reload u) (unit-roll u) (unit-size u) (unit-hp u) (unit-attack u) (unit-wound u)
            (unit-max-hp u) (unit-lift u) (unit-fling u) (unit-braced u)
            (unit-base u) (unit-sees? u) (unit-look u) (unit-way u) (unit-way-left u)))
    (define (list->unit fields) (apply %make-unit fields))

    ;; #(size speed range reload damage reference-height), and hit points for a kind that always has the same. Sizes, ranges, and heights are in meters, times
    ;; (natural-size), so the forces of a bigger world match what stands on it. Against a big kaiju,
    ;; range and speed stretch so units stay in the fight.
    (define (stats kind)
      (case kind
        ((police) #(4.6 20.0 35.0 1.8 2.5 3.0))
        ((armed) #(5.6 18.0 45.0 1.6 4.0 4.0))
        ((soldier) #(1.8 5.0 70.0 5.0 8.0 12.0)) ; with a rocket
        ((armored) #(6.4 17.0 55.0 2.2 5.0 9.0))
        ((hunter) #(0.0 0.0 0.0 1.8 9.0 40.0 72.0)) ; sized by hunter-bodies, and as fast as it is tall
        ((tank) #(7.0 13.0 42.0 3.2 7.0 8.0))
        ((helicopter) #(13.0 30.0 80.0 3.6 7.0 40.0))
        ((destroyer) #(40.0 14.0 220.0 4.5 7.0 60.0 8.0))
        ((mech) #(0.0 14.0 400.0 3.0 9.0 800.0 200.0)) ; sized by mech-bodies instead
        (else #(19.0 130.0 150.0 2.4 8.0 120.0))))
    (define mech-bodies 0.55)  ; a mech's height, in the kaiju's,
    (define hunter-bodies 1.1) ; and a special hunter's
    (define (warning unit) (if (eq? (unit-kind unit) 'mech) 1.1 0.7)) ; seconds before an attack
    (define (stat unit i) (vector-ref (stats (unit-kind unit)) i))
    ;; What is small next to the kaiju falls to anything. The rest takes more the bigger it is.
    (define (toughness kind size height)
      (cond ((> (vector-length (stats kind)) 6) (vector-ref (stats kind) 6))
            ((< size (* 0.5 height)) 0.0)
            (else (* 7.0 (square (/ size height))))))
    (define (unit-weak? unit) (weak? (unit-hp unit) (unit-max-hp unit)))
    (define (unit-armored? unit) (and (memq (unit-kind unit) '(armored tank destroyer mech)) #t))
    ;; Those that keep to the streets of a town.
    (define (road-unit? unit) (and (memq (unit-kind unit) '(police armed soldier armored tank)) #t))
    ;; Returns #t if this destroys it. Units without hit points fall to anything.
    (define (unit-hurt! unit damage)
      (unit-hp-set! unit (max 0.0 (- (unit-hp unit) damage)))
      (= (unit-hp unit) 0.0))
    ;; How far (0 to 1) the warning before its attack has come, or #f.
    (define (unit-windup unit) (and (unit-attack unit) (min 1.0 (/ (unit-wound unit) (warning unit)))))
    (define (stomp-radius unit) (* 1.8 (unit-size unit)))
    (define (unit-ground? unit) (not (memq (unit-kind unit) '(helicopter jet))))
    (define (range unit height)
      (max (* (natural-size) (stat unit 2)) (* (case (unit-kind unit) ((destroyer) 3.5) ((mech) 2.5) (else 1.7)) height)))
    (define (speed unit height)
      (max (stat unit 1) (* (case (unit-kind unit) ((police armed soldier armored tank) 0.2) ((destroyer mech) 0.15) ((helicopter) 0.6) (else 0.9)) height)))
    (define (unit-altitude unit height)
      (case (unit-kind unit)
        ((helicopter) (max (* 22.0 (natural-size)) (* (+ 0.7 (* 0.3 (unit-roll unit))) height)))
        ((jet) (max (* 60.0 (natural-size)) (* (+ 1.3 (* 0.4 (unit-roll unit))) height)))
        (else (+ (unit-base unit) (unit-lift unit)))))

    (define (toward from to) ; unit tangent at `from` pointing at `to`
      (let ((d (add to (scale from (- (dot to from))))))
        (if (< (dot d d) 1e-16) (frame-ahead (make-frame from #(0.31 0.42 0.85))) (normalize d))))

    (define (make-unit kind up height roll)
      (let* ((size (case kind ((mech) (* mech-bodies height)) ((hunter) (* hunter-bodies height)) (else (* (natural-size) (vector-ref (stats kind) 0))))) (hp (toughness kind size height)))
        (%make-unit kind up (frame-ahead (make-frame up #(0.31 0.42 0.85))) (+ 0.5 (* 2.0 roll)) roll size hp #f 0.0 hp 0.0 0.0 0.0 0.0 #f 0.0 #f 0.0)))

    ;; -- Knocked into the air. Only what stands on the ground can be, and not again until it has held its ground a while.
    (define (unit-aloft? unit) (> (+ (unit-lift unit) (max 0.0 (unit-fling unit))) 0.0))
    ;; Returns whether it goes up.
    (define (unit-toss! unit height)
      (and (unit-ground? unit) (<= (unit-braced unit) 0.0) (launchable? (unit-size unit) height)
           (begin (unit-fling-set! unit (launch-speed height))
                  (unit-attack-set! unit #f)
                  (unit-braced-set! unit braced-seconds)
                  #t)))
    (define (unit-settle! unit) (unit-base-set! unit 0.0) (unit-lift-set! unit 0.0) (unit-fling-set! unit 0.0)) ; put down at once

    (define (cube x) (* x x x))
    (define (ahead-of up heading meters) (frame-walk (make-frame up heading) 0.0 1.0 (/ meters (planet-radius))))
    ;; The heading nearest to `want` with a ship's length of water ahead, or #f.
    ;; ponytail: hugs the shore and can wait in a bay. Search for a route if ships get stuck a lot.
    (define (open-water unit want water?)
      (let* ((up (unit-up unit)) (side (cross up want)))
        (let loop ((angles '(0.0 0.5 -0.5 1.0 -1.0 1.6 -1.6 2.4 -2.4 3.1)))
          (and (pair? angles)
               (let ((way (add (scale want (cos (car angles))) (scale side (sin (car angles))))))
                 (if (water? (frame-up (ahead-of up way (unit-size unit)))) way (loop (cdr angles))))))))

    ;; Move for dt seconds against a kaiju at `target`, or where they think it is. Returns its attack when that comes:
    ;; shot, for a mech, salvo or stomp, and for a special hunter, swipe. The rest can be left out, from the end:
    ;; water?    ships keep to where this is true of a unit vector
    ;; may?      with #f it doesn't begin an attack
    ;; sees?     nor with this, and it goes on until it sees the kaiju
    ;; way       a unit vector to drive to instead, 'wait to stay where it is, or #f
    ;; roofs     for a special hunter: (roofs up reach base) gives how high the roof over that spot is above the ground, and the
    ;;           top of the highest wall within reach of it
    ;; high      and how high above the ground the kaiju is
    (define (unit-step! unit target height dt . opt)
      (define (option i default) (if (> (length opt) i) (list-ref opt i) default))
      (cond ((unit-aloft? unit)
             (let-values (((lift fling) (toss-step (unit-lift unit) (unit-fling unit) height dt))) (unit-lift-set! unit lift) (unit-fling-set! unit fling))
             #f)
            (else
             (unit-braced-set! unit (max 0.0 (- (unit-braced unit) dt)))
             (let ((may? (and (option 1 #t) (option 2 #t))) (water (if (option 0 #f) (list (option 0 #f)) '())))
               (if (eq? 'hunter (unit-kind unit))
                   (chase! unit target dt may? (option 4 (lambda (up reach base) (values 0.0 0.0))) (option 5 0.0))
                   (act! unit target height dt water may? (option 2 #t) (option 3 #f)))))))

    ;; -- Special hunters go wherever the kaiju does: over the ground, up walls, and across the roofs.
    (define (chase! unit target dt may? roofs high)
      (let* ((up (unit-up unit)) (size (unit-size unit)) (base (unit-base unit)) (away (* (planet-radius) (acos (max -1.0 (min 1.0 (dot up target))))))
             (at-it (toward up target)) (pace (* 0.8 (sprint-speed size))) (climbed (+ base (* 0.5 pace dt))) (close? (< away (* 0.7 size))) (level? (< (abs (- high base)) (* 0.6 size))))
        (unit-heading-set! unit at-it)
        (unit-reload-set! unit (- (unit-reload unit) dt))
        (cond ((unit-attack unit) (wind-up! unit dt))
              ((and close? level?)
               (when (and may? (<= (unit-reload unit) 0.0))
                 (unit-reload-set! unit (stat unit 3)) (unit-attack-set! unit 'swipe) (unit-wound-set! unit 0.0))
               #f)
              (else
               (let-values (((over top) (roofs up (* 0.7 size) base)))
                 (if (and close? (> high base) (> top base))
                     (unit-base-set! unit (min climbed high top))
                     (let*-values (((next) (ahead-of up at-it (min away (* pace dt)))) ((floor wall) (roofs (frame-up next) 0.0 base)))
                       (cond ((> floor (+ base (* 0.35 size))) (unit-base-set! unit (min climbed floor))) ; a wall, so up it
                             (else
                              (unit-up-set! unit (frame-up next))
                              (when (< floor (- base (* 0.35 size))) (unit-lift-set! unit (- base floor))) ; over the edge
                              (unit-base-set! unit floor))))))
               #f))))
    (define (act! unit target height dt water may-attack? sees? way)
      (let* ((up (unit-up unit)) (reach (range unit height)) (roll (unit-roll unit))
             (away (* (planet-radius) (acos (max -1.0 (min 1.0 (dot up target))))))
             (at-it (toward up target)) (across (cross up at-it))
             (far? (and (> away (* 300.0 (natural-size))) (memq (unit-kind unit) '(police armed soldier armored tank helicopter))))
             (want (case (if (and way (road-unit? unit)) 'driver (unit-kind unit))
                     ;; Follow the streets, and stop once the kaiju is in range and in sight.
                     ((driver) (cond ((eq? way 'wait) #f) ((and sees? (< away (* (+ 0.5 (* 0.4 roll)) reach))) #f) (else (toward up way))))
                     ;; Drive in, hold at range, and back off if the kaiju gets close.
                     ((police armed soldier armored tank)
                      (cond ((> away (* (+ 0.6 (* 0.3 roll)) reach)) at-it)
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
             ;; Drivers slow down for corners, and those with a long way to go hurry.
             (pace (* (speed unit height) (if far? 3.0 1.0) (if (and go? way) (max 0.1 (cube (max 0.0 (dot (normalize heading) (normalize want))))) 1.0)))
             (ahead (if go? (ahead-of up heading (* pace dt)) still))
             ;; A ship that is still turning away from the shore stops short of it.
             (moved (if (and go? (eq? (unit-kind unit) 'destroyer) (pair? water) (not ((car water) (frame-up ahead)))) still ahead)))
        (unit-up-set! unit (frame-up moved))
        (unit-heading-set! unit (frame-ahead moved))
        (unit-reload-set! unit (- (unit-reload unit) dt))
        (cond ((unit-attack unit) (wind-up! unit dt))
              ((and may-attack? (<= (unit-reload unit) 0.0) (< away reach))
               (unit-reload-set! unit (* (stat unit 3) (+ 0.8 (* 0.4 roll))))
               (unit-attack-set! unit (cond ((not (eq? (unit-kind unit) 'mech)) 'shot) ((< away (stomp-radius unit)) 'stomp) (else 'salvo)))
               (unit-wound-set! unit 0.0)
               #f)
              (else #f))))

    ;; Returns the attack once its warning is over.
    (define (wind-up! unit dt)
      (let ((attack (unit-attack unit)))
        (unit-wound-set! unit (+ (unit-wound unit) dt))
        (and (>= (unit-wound unit) (warning unit))
             (begin (unit-attack-set! unit #f) attack))))

    ;; Alert runs from 0 to 5.
    (define (wanted-units alert) (exact (floor (* 1.7 alert))))
    ;; What suits a kaiju of this size, from the first to come to the last.
    (define (roster kaiju-height)
      (let ((height (/ kaiju-height (natural-size))))
        (cond ((< kaiju-height 6.0) '(police armed)) ((< kaiju-height 15.0) '(police armed soldier armored tank)) ((< kaiju-height 40.0) '(armed soldier armored tank helicopter))
              ((< height 25.0) '(tank)) ((< height 80.0) '(tank helicopter)) ((< height 200.0) '(tank helicopter jet)) (else '(helicopter jet)))))
    ;; More trouble brings those further down the list, and leaves the first ones out. From 40 m all of them come at once.
    (define (pick-kind height alert roll)
      (let* ((kinds (roster height)) (n (length kinds)) (last (if (< height 40.0) (min n (+ 1 (exact (floor (/ (* n alert) 5.0))))) n)) (first (max 0 (- last 3))))
        (list-ref kinds (+ first (exact (floor (* roll (- last first))))))))
    ;; What to send to a spot, or #f if nothing suits it. A stage 4 kaiju in enough trouble gets a
    ;; mech if none is out, and one that can still hide a special hunter. Ships take over the sea as alert rises,
    ;; soonest on ocean worlds.
    (define (spawn-kind height alert roll water? ocean-world? mech-out? hunter-out?)
      (let ((ships (if (and water? (>= height 40.0)) (min 0.95 (+ (if ocean-world? 0.5 0.2) (* 0.1 alert))) 0.0)))
        (cond ((and (>= height 250.0) (>= alert 3.5) (not mech-out?)) 'mech)
              ((and (< height 40.0) (>= alert 2.5) (not hunter-out?)) 'hunter)
              ((< roll ships) 'destroyer)
              (else (let ((kind (pick-kind height alert (/ (- roll ships) (- 1.0 ships)))))
                      (and (not (and water? (not (memq kind '(helicopter jet))))) kind))))))
    ;; Out of 100.
    (define (hit-damage kind height)
      (let ((s (stats kind))) (* (vector-ref s 4) (min 1.0 (sqrt (/ (* (natural-size) (vector-ref s 5)) height))))))))
