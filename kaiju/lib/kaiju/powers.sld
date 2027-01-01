;; The moves the kaiju learns over the campaign, what each one costs and opens, and the points that buy them.
;; Running, wall runs, charged jumps, slams, claws, grabbing, throwing, and eating aren't here: it can do those from the
;; start. A campaign's `moves` lists what has been learned, and `points` is what is left to spend.
(define-library (kaiju powers)
  (export moves find-move move-id move-name move-stage move-cost move-ruler move-needs move-how move-opens move-opening
          ruler-move knows-move? move-state buy-move next-move with-moves-up-to unit-points points-for)
  (import (scheme base) (kaiju campaign))
  (begin
    ;; ID, name, the stage it comes at, its cost in points or #f if only a ruler has it, the planet whose ruler it can be
    ;; taken from or #f, the move it builds on or #f, how to use it, and what it opens: a route, an activity, or an enemy.
    ;; Planets are numbered as in saves. Arms have the ID of their part in the editor.
    (define moves
      '(;; Home. One about every 45 minutes: `move-times` in (kaiju pacing) works out when.
        (air-dash "Air Dash" 1 10 #f #f "X in midair, once a jump" route "Roofs across the wider streets")
        (glide "Glide" 1 15 #f #f "Hold Space while falling" route "From a tower's top to the next district")
        (crusher "Crushers" 1 16 #f #f "2 to wear them" enemy "Tanks, which shrug off claws")
        (ride "Ride" 1 18 #f #f "H with a car at a run, or with a bus, tram, or train" activity "Racing through traffic on a flattened car")
        (breath "Breath" 2 18 #f #f "Hold E" enemy "Helicopters, and whatever else keeps out of reach")
        (scythe "Scythes" 2 18 #f #f "3 to wear them" enemy "Crowds of them, cut down in one sweep")
        (wall-dash "Wall Dash" 2 18 #f #f "X on a wall, with A or D" route "Around a tower without coming down")
        (whip "Whip" 2 18 #f #f "4 to wear it" enemy "What keeps its distance")
        (long-combos "Longer Combos" 3 20 #f #f "Two more light attacks in every string" enemy "Rivals, held in place for longer")
        (four-arms "Twin Pairs" 3 25 #f #f "5 to wear them" enemy "Other kaiju, blow for blow")
        (shoulder-charge "Shoulder Charge" 3 22 #f #f "Dash into a building, or X at a sprint on the ground" route "Straight through a block, however tall")
        (shockwave "Launching Slam" 3 18 #f #f "Any slam" enemy "Whole columns, thrown off their tracks")
        (second-dash "Second Dash" 4 50 3 air-dash "X again in midair" route "Over a valley in one jump")
        (rebound "Rebound" 4 75 #f #f "Hold Space through a slam" route "Leap after leap across the wilds")
        (roar "Tyrant's Roar" 4 #f 0 #f "U, every 8 seconds" enemy "Barrages, which it blows away along with whoever fired")
        ;; Pelagia
        (wave-runner "Wave Runner" 5 100 #f #f "Run on the sea" route "The open water between islands")
        (riptide "Riptide" 5 #f 4 #f "Slam into the sea" enemy "Fleets, thrown out of the water")
        ;; Ember
        (firestorm "Firestorm" 6 110 #f breath "Hold E: it reaches further and wider" enemy "Rivals who breathe back")
        (eruption "Eruption" 6 #f 1 #f "Any smash or launch on the ground" enemy "Packs, burned on every side")
        ;; Frost
        (cliff-runner "Cliff Runner" 7 120 #f #f "Run up any wall" route "Up the frozen giants before they shake you off")
        (deep-chill "Deep Chill" 7 #f 2 breath "Hold E: any breath slows a rival" enemy "The Prime Progenitor")
        ;; The Sleeper
        (slip "Slip" 8 100 #f air-dash "Dash or dodge into what won't break" route "Through ridges that close in behind you")
        (slow-blink "Slow Blink" 8 120 #f #f "Dodge a blow as it lands" enemy "What its body sends, slowed for 3 seconds")
        ;; Open space
        (comet "Comet Dive" 9 100 #f #f "Roll into an asteroid" route "Straight through the thickest rocks")
        (gravity-jaws "Gravity Jaws" 9 130 #f #f "Swim near rocks small enough to eat" activity "Grazing on rocks at full speed")))
    (define (move-id m) (list-ref m 0))
    (define (move-name m) (list-ref m 1))
    (define (move-stage m) (list-ref m 2))
    (define (move-cost m) (list-ref m 3))
    (define (move-ruler m) (list-ref m 4))
    (define (move-needs m) (list-ref m 5))
    (define (move-how m) (list-ref m 6))
    (define (move-opens m) (list-ref m 7))   ; route, activity, or enemy
    (define (move-opening m) (list-ref m 8)) ; and which
    (define (find-move id) (assq id moves))
    (define (first ok? ms) (and (pair? ms) (if (ok? (car ms)) (car ms) (first ok? (cdr ms)))))
    ;; What eating a planet's ruler teaches, or #f.
    (define (ruler-move planet) (first (lambda (m) (eqv? planet (move-ruler m))) moves))

    ;; -- Learning -----------------------------------------------------------------------------------
    (define (knows-move? c id) (campaign-marked? c 'moves id))
    ;; Why it can't be bought at `stage`: known, ruler if only one has it, stage, needs, or points. `ready` if it can.
    (define (move-state c m stage)
      (cond ((knows-move? c (move-id m)) 'known)
            ((not (move-cost m)) 'ruler) ; at any stage: its owner decides
            ((< stage (move-stage m)) 'stage)
            ((and (move-needs m) (not (knows-move? c (move-needs m)))) 'needs)
            ((< (campaign-ref c 'points) (move-cost m)) 'points)
            (else 'ready)))
    ;; The campaign with it learned and paid for, or #f.
    (define (buy-move c id stage)
      (let ((m (find-move id)))
        (and m (eq? 'ready (move-state c m stage))
             (campaign-mark (campaign-add c 'points (- (move-cost m))) 'moves id))))
    ;; The next one to save up for, or #f: the first that is only short of points, if that.
    (define (next-move c stage) (first (lambda (m) (memq (move-state c m stage) '(ready points))) moves))
    ;; Everything that comes by `stage`, for runs that begin later, and for saves from before there was anything to learn.
    (define (with-moves-up-to c stage)
      (let loop ((ms moves) (c c))
        (cond ((null? ms) c)
              ((<= (move-stage (car ms)) stage) (loop (cdr ms) (campaign-mark c 'moves (move-id (car ms)))))
              (else (loop (cdr ms) c)))))

    ;; -- Points -------------------------------------------------------------------------------------
    ;; For beating one of the army. Nothing gives none, or whoever outgrew the army would have nothing left to learn from.
    (define (unit-points size height) (max 0.05 (* 0.5 (min 1.0 (/ size height)))))
    ;; `mission` goes for world quests. Those in (kaiju mission) say what they give themselves.
    ;; Rulers, mechs, and the rest can be told apart by how they pay in growth too, so these are the names that (kaiju stages) uses.
    (define (points-for kind)
      (case kind ((mission horror) 30) ((ruler) 40) ((rival space-kaiju) 20) ((mech) 15) (else 0)))))
