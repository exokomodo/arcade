;; The dev menu, which `(editor)` opens from the ~ console, and the commands behind it. Included by main.scm.

(define show-shapes? #f)
(define show-hits? #f)
(define show-frame-time? #f)
(define show-drawn? #f)
(define spawn-distance 50.0)
(define last-town 1)

;; -- What the entries do -----------------------------------------------------------------------

(define (see-afresh!)
  (set! split-budget 100000)
  (set! view-budget 100000)
  (unless flight (look-around!))
  (rest-camera!))

(define (resize! h)
  (set! height (inexact h))
  (when yard (open-yard!)) ; made again to fit
  (set! body-h height)
  (set! camera-h height)
  (unless (or flight airborne?)
    (set! perched? #f)
    (set! feet (ground-here))
    (set! footing feet))
  (see-afresh!))

(define planet-ids '(home ember frost moon pelagia sleeper)) ; as in `planets`
(define (world-id i) (string->symbol (string-map (lambda (c) (if (char=? c #\space) #\- c)) (string-downcase (planet i 0)))))
(define world-ids (let loop ((i (- (vector-length planets) 1)) (out '())) (if (< i 0) out (loop (- i 1) (cons (world-id i) out)))))
(define (world-numbered id) (- (length world-ids) (length (memq id world-ids))))
(define (landmark-planet id)
  (let loop ((p 0)) (and (< p (length planet-ids)) (if (memq id (landmark-ids p)) p (loop (+ p 1))))))
(define (place-ids)
  (cons 'start (append planet-ids district-ids (apply append (map landmark-ids '(0 1 2 3 4 5))))))

;; The parts of the capital, which is on Home.
(define district-ids (map district-id (plan-districts (make-capital 1))))
;; Puts the kaiju down on a planet, at `(place)`, or wherever it last was there if that is #f.
(define (put-down! planet place)
  (when (gone? planet) (error "That world has been eaten. (start! 'street) begins a run that still has it"))
  (unless (or flight yard) (vector-set! (vector-ref planets here) 5 frame))
  (set-foot-on! planet)
  (when place (set! frame (place)))
  (center-free-view!)
  (come-to-rest!)
  (set! down-until #f)
  (set! units '())
  (set! shells '())
  (lose-rival! 30.0)
  (set! feet (ground-here))
  (set! footing feet)
  (see-afresh!))
(define (go-to! id)
  (cond ((eq? id 'start) (put-down! 0 (lambda () (world-start world))))
        ((memq id district-ids) (put-down! 0 (lambda () (district-frame world id))))
        ((memq id planet-ids) (put-down! (- (length planet-ids) (length (memq id planet-ids))) #f))
        (else (put-down! (landmark-planet id) (lambda () (landmark-frame id))))))
;; A little short of a landmark, facing it.
(define (landmark-frame id) (short-of (landmark-place id)))
(define (landmark-place id) (let loop ((lms (current-landmarks))) (if (eq? id (landmark-id (car lms))) (landmark-up (car lms)) (loop (cdr lms)))))
(define (short-of up) (frame-walk (frame-at up) 0.0 -1.0 (/ (+ (* 60.0 (natural-size)) height) (planet-radius))))
(define (go-to-town! n)
  (set! last-town (exact n))
  (put-down! here (lambda () (town-frame world (- last-town 1)))))

;; Puts a vast horror where one would come from, in any of its phases.
(define (spawn-horror! kind phase)
  (unless flight (error "The vast horrors live in space. Go there first, with (start! 'space)"))
  (send-horror! kind (exact phase)))
(define (spawn-kinds)
  (if flight encounter-species-list '(police armed soldier armored hunter tank helicopter jet destroyer mech rival ruler progenitor)))
(define (spawn-reach) (floor (* 0.95 (army-reach))))
(define (spawn-enemy! kind meters)
  (cond (flight
         (set! space-enc-event #f)
         (set! space-enc (make-encounter kind (add (flight-at flight) (scale (frame-ahead frame) meters)) height)))
        ((memq kind '(rival ruler progenitor))
         (spawn-rival! (case kind ((ruler) (apex-for here)) ((progenitor) prime-progenitor) (else #f)) meters))
        (else (set! units (cons (make-unit kind (spawn-spot kind meters) height (km/rand-range 0.0 0.999)) units)))))
;; Straight ahead, or the nearest direction to it with water for a ship or land for a tank.
(define (spawn-spot kind meters)
  (define (spot turn) (frame-up (frame-walk frame (sin (+ facing turn)) (cos (+ facing turn)) (/ meters (planet-radius)))))
  (define (suits? up) (case kind ((destroyer) (sea-at? up)) ((police armed soldier armored hunter tank) (not (sea-at? up))) (else #t)))
  (let loop ((i 0))
    (cond ((= i 16) (spot 0.0))
          ((suits? (spot (* i (/ pi 16.0)))) (spot (* i (/ pi 16.0))))
          ((suits? (spot (* i (/ pi -16.0)))) (spot (* i (/ pi -16.0))))
          (else (loop (+ i 1))))))

;; Knocks out most of the ground floor, on the kaiju's side.
(define (topple-nearest!)
  (let loop ((ns (town-things world (frame-up frame) (frame-up frame) (+ 200.0 (* 3.0 height)) #f #f)) (best #f))
    (cond ((pair? ns)
           (loop (cdr ns) (if (and (node-breakable? (car ns)) (> (thing-height (node-thing (car ns))) 10.0) (or (not best) (< (distance-to (car ns)) (distance-to best)))) (car ns) best)))
          ((not best) (error "There is no building near enough. Go to a town first, with (town! 1)"))
          (else
           (let*-values (((x y) (town-spot (town-of best) (frame-up frame))) ((w) (values (node-wreck! best))) ((cells) (values (wreck-cells w (lambda (i j k) (= k 0))))))
             (let ((near (take-n (list-sort-by (lambda (n) (+ (square (- (cell-x w n) x)) (square (- (cell-y w n) y)))) cells) (exact (ceiling (* 0.7 (length cells)))))))
               (wreck-break! w near)
               (cells-gone! best near x y)))))))
;; Real things to pick up: (kind wide long tall color).
(define drops
  '((person 0.5 1.7 0.35 #(255 255 255)) (car 1.85 4.4 1.5 #(196 54 46)) (bus 2.5 11.0 3.1 #(214 72 52)) (tram 2.5 14.0 3.4 #(44 122 110)) (lamp 0.4 8.0 0.4 #(90 96 104))
    (door 1.1 2.2 0.1 #(126 84 56)) (tank 4.2 7.0 3.1 #(255 255 255)) (train 3.0 25.0 4.0 #(92 118 160)) (ship 12.0 60.0 10.0 #(120 74 66)) (tower 40.0 250.0 40.0 #(170 196 214))
    (rock 800.0 900.0 600.0 #(150 142 134)) (moon 3474e3 3474e3 3474e3 #(206 204 198))))
;; Rocks grow with the world, like the ones that stand on it.
(define (drop-share entry) (if (eq? 'rock (car entry)) (max 1.0 (/ (natural-size) 90.0)) 1.0))
(define (drop-kinds) (map car (filter-list (lambda (d) (< (* (drop-share d) (list-ref d 2)) (planet-radius))) drops)))
;; Lies down in front of the kaiju, within its reach.
(define (drop-piece! kind)
  (when (or flight yard) (error "There is nowhere to put it here. Go to a planet first, with (go! 'start)"))
  (let* ((entry (assq kind drops)) (k (drop-share entry)) (size (lambda (i) (* k (list-ref entry i)))) (up (ahead (+ (* 0.7 height) (* 0.5 (size 2)))))
         (p (make-piece kind (and (eq? kind 'tank) (make-unit 'tank up height 0.5)) (scale up (+ (max feet (terrain-radius world up)) 0.1)) nowhere (size 1) (size 2) (size 3) (list-ref entry 4) 0.0 '() 1.0 now)))
    (turn-along! p (rightward))
    (do () ((rubble-resting? p)) (rubble-step! p 0.1 (rubble-floor p)))
    (settle-piece! p)
    (set! rubble (add-pieces rubble (list p)))))
(define (list-sort-by key xs) ; smallest first
  (define (put x sorted) (if (or (null? sorted) (<= (key x) (key (car sorted)))) (cons x sorted) (cons (car sorted) (put x (cdr sorted)))))
  (let loop ((xs xs) (out '())) (if (null? xs) out (loop (cdr xs) (put (car xs) out)))))
(define (rebuild-all!)
  (rebuild-some! world (+ now rebuild-seconds 1.0) 1000000 (lambda (node) #t) thing-changed!)
  (clear-rubble!)
  (see-afresh!))

(define (crowd-here?)
  (and (not flight) (not yard) (< height crowd-until) (town-around world (frame-up frame)) #t))
(define (drop-crowd!)
  (unless (crowd-here?)
    (error "There is no street crowd here. Go to a town below 800 m first, with (go! 'start)"))
  (unless crowd (update-crowd! 0.0))
  (let ((spot (ahead (max 3.5 (* 1.6 height)))))
    (call-with-values (lambda () (town-spot crowd-town spot))
      (lambda (x y)
        (crowd-drop! crowd x y (max 3.0 (* 0.9 height)) 24)))))
(define (wipe-gore!)
  (clear-gore! gore))

(define (step-game! n)
  (km/step! (exact n))
  (set! dev-steps (+ dev-steps (exact n))))

(define (mark-run!)
  (unless dev-marked?
    (set! dev-marked? #t)
    (set! save-slot 'dev)))
;; A run loaded from a slot is the player's own again, so nothing stays switched on.
(define (unmark-run!)
  (for-each (lambda (e) (when (entry-rest e) (apply (entry-do e) (entry-rest e)))) dev-entries)
  (reset-tuning!)
  (set! dev-marked? #f))
;; -- Starts and snapshots ----------------------------------------------------------------------

(define (starts) start-ids)
(define (start-at! id)
  (begin-start! id)
  (center-free-view!)
  (see-afresh!))

(define snapshot-names '()) ; as of the last look at the file, for the menu's buttons
(define (snapshots)
  (set! snapshot-names (map car (or (read-snapshots) '())))
  snapshot-names)
(define (snapshot-buttons) (map (lambda (name) (list name name)) snapshot-names))
(define (take-snapshot! name)
  (when yard (error "Snapshots can't hold the test yard. Leave it first, with (go! 'start)"))
  (unless (write-snapshot! name (snapshot-data))
    (error (string-append "The snapshot wasn't saved. Check that " (or (snapshot-path) "HOME") " can be written, and move it away if it is damaged")))
  (snapshots))
(define (restore-snapshot! name)
  (let ((data (sexp->save (cadr (assoc name (read-snapshots))))))
    (unless data (error (string-append "The snapshot \"" name "\" is damaged or from an older version. Take it again under the same name to replace it")))
    (begin-run! data)
    (center-free-view!)))

(define (load-dev-save!)
  (unless (load-state! (dev-save-path)) (error "There is no dev save yet. O makes one, once the menu has changed a run"))
  (set! save-slot 'dev))

;; -- Missions ----------------------------------------------------------------------------------

(define (mission-ids) (map mission-id (missions)))
(define (mission-buttons) (map (lambda (m) (list (string-upcase (mission-title m)) (mission-id m))) (missions)))
;; At the place where it starts, and tall enough for it.
(define (go-to-mission! m)
  (let ((least (stage-start (mission-stage m))))
    (when mission (leave-mission!))
    (when (< (stage-of height) (stage-of least)) (resize! least))
    (put-down! (mission-planet m) (lambda () (place-frame (mission-place m))))))
(define (start-mission-at! id)
  (let ((m (find-mission id)))
    (go-to-mission! m)
    (start-mission! m)))
(define (skip-mission-step!)
  (unless mission (error "No mission is under way. Start one first, with (mission! 'first-night)"))
  (next-step!))
(define (finish-mission-named! id)
  (when (and mission (not (eq? id (mission-id (task-mission mission))))) (leave-mission!))
  (finish-mission-now! (find-mission id)))

;; -- The list ----------------------------------------------------------------------------------
;; Each entry makes a command, its line in `(help)`, and its place in the menu:
;;   (dev-entry command example section label help arguments get do)
;; `arguments` lists 'flag, 'text, (number-arg low high scale [resting value]), or (choice-arg ids). `get` returns
;; the value now. A flag becomes a checkbox, a number a slider, and text a box. Anything else ends with a procedure
;; that lists its buttons, each (label argument ...).

(define dev-entries '())
(define (run-entry! e args)
  (let ((wrong (problem e args))) (when wrong (error wrong)))
  (apply (entry-do e) args)
  (unless (eq? (entry-name e) 'snapshot!) (mark-run!))) ; which changes nothing
(define (add-dev-entry! . parts)
  (let ((e (apply make-entry (if (= (length parts) 8) (append parts '(#f)) parts))))
    (set! dev-entries (append dev-entries (list e)))
    (km/console-help! (entry-example e) (entry-about e))
    (lambda args
      (run-entry! e args)
      (if (entry-get e) ((entry-get e))))))
(define-syntax dev-entry
  (syntax-rules () ((_ name part ...) (define name (add-dev-entry! 'name part ...)))))

(define (id-label id) (string-map (lambda (c) (if (char=? c #\-) #\space c)) (string-upcase (symbol->string id))))

;; Not entries, since they only list things.
(km/console-help! "(starts)" "list the stages that (start!) can begin at")
(km/console-help! "(snapshots)" "list the snapshots that (restore!) can go back to")

(dev-entry start! "(start! 'skyline)" "START" "Begin at a stage" "begin at a stage, as if it had just been reached"
           (list (choice-arg starts)) #f start-at!
           (lambda () (map (lambda (id) (list (id-label id) id)) (starts))))
(dev-entry snapshot! "(snapshot! \"name\")" "START" "Save this moment as" "save this exact moment under a name"
           '(text) #f take-snapshot!)
(dev-entry restore! "(restore! \"name\")" "START" "Go back to" "go back to a snapshot"
           (list (choice-arg snapshots)) #f restore-snapshot! snapshot-buttons)

(dev-entry height! "(height! 900)" "SIZE" "Height" "be this many meters tall"
           (list (number-arg min-height max-height 'log)) (lambda () height) resize!)

(dev-entry go! "(go! 'ember)" "PLACE" "Go to" "go to start, a planet, a part of the capital, or a landmark"
           (list (choice-arg place-ids)) #f go-to!
           (lambda () (map (lambda (id) (list (id-label id) id)) (cons 'start (append planet-ids (if (= here 0) district-ids '()) (landmark-ids here))))))
(dev-entry yard! "(yard!)" "PLACE" "Movement test yard" "go to the movement test yard, built to the kaiju's size"
           '() #f (lambda () (come-to-rest!) (open-yard!)) (lambda () '(("OPEN TEST YARD"))))
(dev-entry town! "(town! 3)" "PLACE" "Town" "go to a town on this planet, by number"
           (list (number-arg 1 (lambda () (town-count (planet here 4))) 'whole)) (lambda () (min last-town (town-count (planet here 4)))) go-to-town!)

(dev-entry mission! "(mission! 'first-night)" "START" "Start a mission" "start a mission at its place, whether or not it is open yet"
           (list (choice-arg mission-ids)) #f start-mission-at! mission-buttons)
(dev-entry skip-step! "(skip-step!)" "START" "Step under way" "finish the step of the mission that is under way"
           '() #f skip-mission-step! (lambda () (if mission '(("SKIP STEP")) '())))
(dev-entry finish-mission! "(finish-mission! 'first-night)" "START" "Finish a mission" "finish a mission, whether or not it is under way"
           (list (choice-arg mission-ids)) #f finish-mission-named! mission-buttons)

(dev-entry god! "(god! #t)" "KAIJU" "Take no damage" "take no damage"
           '(flag) (lambda () god?) (lambda (on?) (set! god? on?)))
(dev-entry breath! "(breath! #t)" "KAIJU" "Endless breath" "never run out of breath"
           '(flag) (lambda () endless-breath?) (lambda (on?) (set! endless-breath? on?) (when on? (set! fire full-gauge))))
(dev-entry unlock! "(unlock! #t)" "KAIJU" "Everything unlocked" "know every move, and have every part and perk to choose from"
           '(flag) (lambda () all-unlocked?) (lambda (on?) (set! all-unlocked? on?)))
(dev-entry learn! "(learn! 'glide #t)" "KAIJU" "Moves (+ learns, - forgets)" "learn a move, or forget it with #f"
           (list (choice-arg (lambda () (map move-id moves))) 'flag) #f
           (lambda (id on?) (if on? (set! campaign (campaign-mark campaign 'moves id)) (forget! id)))
           (lambda () (map (lambda (id) (let ((on? (knows-move? campaign id))) (list (string-append (if on? "- " "+ ") (move-title id)) id (not on?)))) (map move-id moves))))
(dev-entry points! "(points! 50)" "KAIJU" "Points" "have this many points to buy moves with"
           (list (number-arg 0 999 'whole)) points-now
           (lambda (n) (set! campaign (campaign-add campaign 'points (- n (campaign-ref campaign 'points))))))
(dev-entry growth! "(growth! 10)" "KAIJU" "Growth" "grow this many times as fast, from 1 to 100"
           (list (number-arg 1 100 'linear 1.0)) (lambda () growth-rate) (lambda (x) (set! growth-rate (inexact x))))
(dev-entry load-dev! "(load-dev!)" "KAIJU" "Dev save" "load the save that marked runs write"
           '() #f load-dev-save! (lambda () '(("LOAD DEV SAVE"))))

(dev-entry freeze-enemies! "(freeze-enemies! #t)" "WORLD" "Freeze enemies" "stop enemies, and send no more"
           '(flag) (lambda () enemies-frozen?) (lambda (on?) (set! enemies-frozen? on?)))
(dev-entry alert! "(alert! 5)" "WORLD" "Alert" "set the alert level, from 0 to 5, and tell the hunters where the kaiju is"
           (list (number-arg 0 5 'linear)) (lambda () alert) (lambda (x) (set! alert (inexact x)) (set! trouble-at now) (when (> x 0) (hunt-report! hunt (frame-up frame)))))
(dev-entry people! "(people! 150)" "WORLD" "People around" "keep at least this many people around the kaiju in the capital, and a third of that in towns"
           (list (number-arg 0 400 'whole 150)) (lambda () people-wanted) (lambda (n) (set! people-wanted n)))
(dev-entry vehicles! "(vehicles! 60)" "WORLD" "Vehicles around" "keep at least this many vehicles around the kaiju in the capital, and a third of that in towns"
           (list (number-arg 0 200 'whole 60)) (lambda () cars-wanted) (lambda (n) (set! cars-wanted n)))
(dev-entry spawn-distance! "(spawn-distance! 50)" "WORLD" "Spawn distance" "how far away the menu puts enemies, in meters"
           (list (number-arg 1 spawn-reach 'log)) (lambda () (min spawn-distance (spawn-reach)))
           (lambda (x) (set! spawn-distance (inexact x))))
(dev-entry spawn! "(spawn! 'tank 50)" "WORLD" "Spawn" "put an enemy this many meters ahead"
           (list (choice-arg spawn-kinds) (number-arg 1 spawn-reach 'log)) #f spawn-enemy!
           (lambda () (map (lambda (id) (list (id-label id) id (min spawn-distance (spawn-reach)))) (spawn-kinds))))

(dev-entry edible! "(edible! 'home)" "WORLD" "Small enough to eat" "make a world small enough to eat from space, whatever the kaiju's size"
           (list (choice-arg (lambda () world-ids))) #f
           (lambda (id)
             (when (gone? (world-numbered id)) (error "That world has already been eaten"))
             (set! made-edible (cons (world-numbered id) made-edible)))
           (lambda () (map (lambda (id) (list (id-label id) id)) (filter-list (lambda (id) (not (gone? (world-numbered id)))) world-ids))))
(dev-entry horror! "(horror! 'attention 2)" "WORLD" "Vast horrors, by phase" "in space, meet a vast horror in this phase, from 1 to 3"
           (list (choice-arg (lambda () horror-kinds)) (number-arg 1 horror-phases 'whole)) #f spawn-horror!
           (lambda () ; none on the ground
             (if flight
                 (apply append (map (lambda (kind) (map (lambda (n) (list (string-append (id-label kind) " " (whole n)) kind n)) '(1 2 3))) horror-kinds))
                 '())))

(dev-entry drop! "(drop! 'car)" "WORLD" "Drop" "put something to pick up in front of the kaiju"
           (list (choice-arg drop-kinds)) #f drop-piece!
           (lambda () (map (lambda (id) (list (id-label id) id)) (drop-kinds))))
(dev-entry crowd! "(crowd!)" "WORLD" "Crowd" "put a crowd of people in front of the kaiju"
           '() #f drop-crowd!
           (lambda () (if (crowd-here?) '(("DROP A CROWD")) '())))
(dev-entry clear-blood! "(clear-blood!)" "WORLD" "Blood" "clear all blood and bodies"
           '() #f wipe-gore! (lambda () '(("CLEAR BLOOD"))))
(dev-entry topple! "(topple!)" "WORLD" "Buildings" "bring down the nearest building over 10 m tall"
           '() #f topple-nearest! (lambda () '(("TOPPLE THE NEAREST"))))
(dev-entry rebuild! "(rebuild!)" "WORLD" "City" "put back everything that was broken on this planet"
           '() #f rebuild-all! (lambda () '(("REBUILD"))))

(dev-entry pause! "(pause! #t)" "TIME" "Pause" "keep the game paused with the menu closed"
           '(flag) (lambda () dev-paused?) (lambda (on?) (set! dev-paused? on?)))
(dev-entry step! "(step! 1)" "TIME" "Step" "play this many frames"
           (list (number-arg 1 1000 'whole)) #f step-game!
           (lambda () '(("STEP 1 FRAME" 1) ("STEP 10" 10) ("STEP 60" 60))))
(dev-entry speed! "(speed! 0.5)" "TIME" "Speed" "run at this speed, from 0.1 to 8"
           (list (number-arg 0.1 8 'linear 1.0)) (lambda () (km/speed)) (lambda (x) (km/speed! x)))

(dev-entry free-camera! "(free-camera! #t)" "VIEW" "Free camera" "leave the camera where the menu drags it"
           '(flag) (lambda () (and free-view #t))
           (lambda (on?) (set! free-view (and on? (or free-view (vector frame (camera-distance) (if flight 0.0 cam-look) (* 0.35 camera-h)))))))
(dev-entry shapes! "(shapes! #t)" "VIEW" "Collision shapes" "outline what things collide with"
           '(flag) (lambda () show-shapes?) (lambda (on?) (set! show-shapes? on?)))
(dev-entry hit-areas! "(hit-areas! #t)" "VIEW" "Hit areas" "outline where attacks land"
           '(flag) (lambda () show-hits?) (lambda (on?) (set! show-hits? on?)))
(dev-entry frame-time! "(frame-time! #t)" "VIEW" "Frame time" "show how long frames take"
           '(flag) (lambda () show-frame-time?) (lambda (on?) (set! show-frame-time? on?)))
(dev-entry draw-count! "(draw-count! #t)" "VIEW" "Things drawn" "show how many things are drawn"
           '(flag) (lambda () show-drawn?) (lambda (on?) (set! show-drawn? on?)))

;; -- Tuning ------------------------------------------------------------------------------------
;; The numbers in (kaiju tuning), by name from the console and by slider in the TUNE tab. Changes are
;; kept in a file for LOAD to bring back, and nothing else reads it.

(define (change-number! name x)
  (tune! name x)
  (when (and (not flight) (string=? (knob-group (find-knob name)) "CAMERA")) (rest-camera!)))
(define (tune name . opt-value)
  (let ((e (tune-entry name)))
    (when (pair? opt-value)
      (run-entry! e opt-value)
      (keep-changes!))
    (tuned name)))
(define (load-tuning!)
  (let ((numbers (or (read-tuning-file) (error "There are no kept numbers yet. Changing one keeps it"))))
    (for-each (lambda (entry) (change-number! (car entry) (cdr entry))) numbers)
    (mark-run!)
    (changed-numbers)))
(define (print-tuning) (display (tuning->scheme)) (newline))
(for-each (lambda (line) (km/console-help! (car line) (cdr line)))
          '(("(tune 'jump-full 10)" . "set a number from the menu's TUNE tab, or read it without the 10")
            ("(load-tuning!)" . "bring back the numbers changed in earlier sessions")
            ("(reset-tuning!)" . "put every number back as the source has it")
            ("(print-tuning)" . "print the numbers as Scheme, to paste into lib/kaiju/tuning.sld")))

(define tune-entries
  (map (lambda (k)
         (let ((name (knob-name k)))
           (make-entry name (string-append "(tune '" (symbol->string name) " " (value-text (knob-default k)) ")") (knob-group k) (knob-label k) ""
                       (list (number-arg (knob-low k) (knob-high k) 'linear (knob-default k)))
                       (lambda () (tuned name)) (lambda (x) (change-number! name x) (set! unkept (cons name unkept))) #f)))
       knobs))
(define (tune-entry name)
  (let loop ((es tune-entries))
    (cond ((null? es) (error (string-append "tune takes one of these: " (apply string-append (map (lambda (k) (string-append (symbol->string (knob-name k)) " ")) knobs)))))
          ((eq? name (entry-name (car es))) (car es))
          (else (loop (cdr es))))))
;; Changed since the file was last written. A drag is written once, when it ends.
(define unkept '())
(define (keep-changes!)
  (for-each (lambda (name) (keep-number! name (tuned name))) unkept)
  (set! unkept '()))

(define tune-tab 0)
(define (draw-tuning!)
  (km/ui-row 24 3)
  (when (km/ui-button "tune-load" "LOAD KEPT") (menu-try! load-tuning!))
  (when (km/ui-button "tune-reset" "RESET ALL") (menu-try! reset-tuning!) (unless flight (rest-camera!)))
  (when (km/ui-button "tune-print" "PRINT") (print-tuning) (set! dev-note "Printed to the terminal. (print-tuning) prints here at the ~ console."))
  (km/ui-row 24 1)
  (set! tune-tab (km/ui-tabs "tune-tabs" knob-groups tune-tab))
  (for-each (lambda (e)
              (when (string=? (entry-section e) (list-ref knob-groups tune-tab))
                (km/ui-row 22 3)
                (km/ui-label (entry-label e))
                (draw-slider-and-box! e (string-append "tune-" (symbol->string (entry-name e))))))
            tune-entries)
  (unless (km/mouse-down? 0) (keep-changes!)))

;; -- The menu ----------------------------------------------------------------------------------

(define dev-sections
  (let loop ((es dev-entries) (out '()))
    (cond ((null? es) (reverse (cons "TUNE" out)))
          ((member (entry-section (car es)) out) (loop (cdr es) out))
          (else (loop (cdr es) (cons (entry-section (car es)) out))))))
(define dev-tab 0)
(define dev-pinned? #f)
(define dev-note "")
(define dev-typed '())  ; ((entry . text) ...), for numbers being typed
(define dev-drag #f)    ; the mouse button moving the free camera

(define (open-dev-menu!)
  (when editor-open? (close-editor!))
  (set! starmap-open? #f)
  (set! molt-open? #f)
  (set! comfort-open? #f)
  (set! victory-open? #f)
  (set! pause-open? #f)
  (set! dev-note "")
  (set! dev-typed '())
  (set! dev-drag #f)
  (snapshots)
  (set! dev-open? #t))
(define (close-dev-menu!)
  (keep-changes!)
  (set! dev-open? #f)
  (set! dev-closed? #t))

;; What the menu's widgets call. Complaints show up in the menu.
(define (menu-run! e . args) (menu-try! (lambda () (run-entry! e args))))
(define (menu-try! do!)
  (set! dev-note "")
  (guard (c ((error-object? c) (set! dev-note (error-object-message c)))) (do!)))

(define (dev-panel-width) (min 520.0 (* 0.5 (km/width))))

(define (draw-dev-menu!)
  (let* ((pw (dev-panel-width)) (x (- (km/width) pw)))
    (when free-view (drag-free-view! x))
    (km/ui-begin-panel "DEV MENU" x 0 pw (- (km/height) 30))
    (km/ui-row 24 3)
    (when (km/ui-button "dev-body" "KAIJU EDITOR") (close-dev-menu!) (open-editor!))
    (set! dev-pinned? (km/ui-checkbox "dev-pin" "Pin" dev-pinned?))
    (when (km/ui-button "dev-close" "CLOSE") (close-dev-menu!))
    (km/ui-row 24 1)
    (set! dev-tab (km/ui-tabs "dev-tabs" dev-sections dev-tab))
    (for-each (lambda (e) (when (equal? (entry-section e) (list-ref dev-sections dev-tab)) (draw-dev-entry! e))) dev-entries)
    (when (string=? "TUNE" (list-ref dev-sections dev-tab)) (draw-tuning!))
    (km/ui-row 16 1)
    (for-each km/ui-label
              (wrap-text (cond ((not (string=? dev-note "")) dev-note)
                               (free-view "Drag the view to move the camera, right-drag to turn it, and scroll to zoom.")
                               (dev-marked? "This run was changed here, so it saves to its own file and not to your slots.")
                               (else "The first change marks this run. From then on it saves to its own file and not to your slots."))
                         (exact (floor (/ (- pw 30.0) (* 0.05 (car (km/ui-measure-text (make-string 20 #\M)))))))))
    (km/ui-end-panel)))

(define (draw-dev-entry! e)
  (define id (string-append "dev-" (symbol->string (entry-name e))))
  (case (entry-kind e)
    ((flag)
     (km/ui-row 24 1)
     (let* ((on? ((entry-get e))) (next (km/ui-checkbox id (entry-label e) on?)))
       (unless (eq? on? next) (menu-run! e next))))
    ((number) (draw-dev-number! e id))
    ((text) (draw-dev-text! e id))
    (else
     (km/ui-row 18 1)
     (km/ui-label (entry-label e))
     (km/ui-row 24 3)
     (for-each (lambda (b) (when (km/ui-button (string-append id (car b)) (car b)) (apply menu-run! e (cdr b))))
               ((entry-buttons e))))))

;; A box for a name, and a button that uses it.
(define (draw-dev-text! e id)
  (km/ui-row 18 1)
  (km/ui-label (entry-label e))
  (km/ui-row 24 2)
  (let* ((typed (assq e dev-typed)) (shown (if typed (cdr typed) ""))
         (next (km/ui-text-input (string-append id "-text") shown)))
    (unless (string=? next shown)
      (forget-typed! e)
      (set! dev-typed (cons (cons e next) dev-typed)))
    (when (km/ui-button (string-append id "-do") "SAVE")
      (forget-typed! e)
      (menu-run! e next))))

;; A slider, and a box to type in. Enter takes what was typed.
(define (draw-dev-number! e id)
  (km/ui-row 18 1)
  (km/ui-label (entry-label e))
  (km/ui-row 24 2)
  (draw-slider-and-box! e id))
(define (draw-slider-and-box! e id)
  (define spec (car (entry-specs e)))
  (define value ((entry-get e)))
  (let* ((range (slider-range spec)) (at (value->slider spec value))
         (next (km/ui-slider id (if (log-scale? spec) "Power of ten" "") at (car range) (cadr range))))
    ;; The engine keeps sliders in single precision, so an untouched one comes back a little off.
    (when (> (abs (- next at)) (* 1e-4 (- (cadr range) (car range))))
      (forget-typed! e)
      (let ((new (slider->value spec next)))
        (unless (= new value) (menu-run! e new)))))
  (let* ((typed (assq e dev-typed)) (shown (if typed (cdr typed) (value-text value)))
         (next (km/ui-text-input (string-append id "-text") shown)))
    (unless (string=? next shown)
      (forget-typed! e)
      (set! dev-typed (cons (cons e next) dev-typed)))
    (when (and (assq e dev-typed) (km/key-pressed? 13)) ; Enter
      (forget-typed! e)
      (menu-run! e (string->number next)))))
(define (forget-typed! e)
  (set! dev-typed (let loop ((ts dev-typed) (out '()))
                    (cond ((null? ts) out) ((eq? e (caar ts)) (loop (cdr ts) out)) (else (loop (cdr ts) (cons (car ts) out)))))))

;; -- The free camera ---------------------------------------------------------------------------

;; Left of the panel, which starts at `panel-x`: dragging moves the camera, right-dragging turns and tilts
;; it, and the wheel zooms.
(define (drag-free-view! panel-x)
  (for-each (lambda (button)
              (when (and (km/mouse-pressed? button) (< (km/mouse-x) panel-x)) (set! dev-drag button)))
            '(0 2))
  (when (and dev-drag (not (km/mouse-down? dev-drag))) (set! dev-drag #f))
  (let* ((fr (vector-ref free-view 0)) (distance (vector-ref free-view 1)) (look (vector-ref free-view 2))
         (dx (km/mouse-dx)) (dy (km/mouse-dy))
         (pixel (/ distance (vector-ref (free-camera) 12))) ; meters across, at the middle of the view
         (far (sqrt (+ (* dx dx) (* dy dy)))))
    (when (and (eqv? dev-drag 0) (> far 0.0))
      (set! fr (frame-walk fr (/ (- dx) far) (/ dy far) (/ (* pixel far) (if flight feet (planet-radius))))))
    (when (eqv? dev-drag 2)
      (set! fr (frame-turn fr (* -0.005 dx)))
      (set! look (clamp (+ look (* 0.2 dy)) lowest-look highest-look)))
    (when (< (km/mouse-x) panel-x)
      (set! distance (clamp (* distance (exp (* -0.12 (km/scroll-y)))) 2.0 (max (* 12.0 (planet-radius)) (* 40.0 height)))))
    (set! free-view (vector fr distance look (vector-ref free-view 3)))))

;; -- Over the game -----------------------------------------------------------------------------

(define (draw-outline! points r g b)
  (let loop ((ps points))
    (when (pair? (cdr ps))
      (let ((p (car ps)) (q (cadr ps)))
        (when (and (seen? p) (seen? q)) (km/line (sx p) (sy p) (sx q) (sy q) 1.5 r g b 230)))
      (loop (cdr ps)))))
(define (frame-at up) (make-frame up (if (< (abs (vector-ref up 1)) 0.9) #(0.0 1.0 0.0) #(1.0 0.0 0.0))))
(define (draw-ground-ring! up r radius red green blue)
  (draw-outline! (ring-outline (ground-at (frame-at up) r 1.0) 0.0 radius 14) red green blue))
(define (draw-ball-ring! point radius r g b)
  (let ((p (project cam point)))
    (when (seen? p) (km/circle-lines (sx p) (sy p) (max 2.0 (* radius (px p))) 1.5 r g b 230))))

;; White around the kaiju, green around food, red around what blocks the way, and purple around enemies.
(define (draw-shapes!)
  (when show-shapes?
    (for-each (lambda (n)
                (let ((p (project cam (thing-point n 0.0))) (food (food? (node-thing n))))
                  (when (and (seen? p) (< -50 (sx p) (+ (km/width) 50)) (< -50 (sy p) (+ (km/height) 50)))
                    (draw-ground-ring! (node-center n) (node-radius n) (collision-radius n) (if food 90 255) (if food 230 80) (if food 120 70)))))
              things)
    (for-each (lambda (u) (unless (unit-hidden? u) (draw-ball-ring! (unit-point u) (* 0.5 (unit-size u)) 206 110 255))) units)
    (when rival (draw-ground-ring! (rival-up rival) rival-feet (* body-radius (rival-height rival)) 206 110 255))
    (when flight
      (for-each (lambda (r) (draw-ball-ring! (rock-point r) (rock-radius r) 255 80 70)) rocks)
      (when space-enc
        (draw-ball-ring! (encounter-point) (encounter-radius space-enc) 206 110 255))
      (when horror
        (for-each (lambda (p) (unless (eq? 'gone (part-state p)) (draw-ball-ring! (from-home (part-at p)) (* (horror-unit-of horror) (part-radius p)) 206 110 255)))
                  (vector->list (horror-parts horror)))))
    ;; What walls run into, and what shells do.
    (unless flight (draw-ground-ring! (frame-up frame) feet (* 0.25 height) 255 255 255))
    (draw-ball-ring! (body-point) (* 0.32 height) 255 255 255)))

;; The kaiju's claws, tail, slam, and breath in yellow, its feet and jaws in green, and enemies' reach in red.
(define (draw-hit-areas!)
  (when (and show-hits? flight)
    (draw-ball-ring! (add (body-point) (scale (forward) (* (claw-ahead) height))) (* (claw-reach) (stats-claw-reach player-stats) height) 255 220 90)
    (draw-ball-ring! (body-point) (* (tail-reach) (stats-tail-reach player-stats) height) 255 220 90))
  (when (and show-hits? (not flight))
    (let* ((fr (frame-turn frame facing)) (at (ground-at fr feet height))
           (ring! (lambda (at y radius r g b) (draw-outline! (ring-outline at y radius 24) r g b))))
      (let-values (((ahead-of reach) (strike-spot (style) 'right (foe-gap)))) (ring! at ahead-of (* reach (stats-claw-reach player-stats)) 255 220 90))
      (ring! at 0.0 (* (spin-reach (style)) (stats-tail-reach player-stats)) 255 220 90)
      (draw-outline! (flame-outline at (breath-long) (breath-wide)) 255 160 60)
      (ring! at 0.0 (* (tuned 'slam-range) (stats-slam-reach player-stats)) 255 220 90)
      (ring! at 0.0 (/ (swallow-reach) height) 90 230 120)
      (ring! at 0.65 (/ (swallow-reach) height) 90 230 120))
    (when (and rival (rival-standing?))
      (let ((at (ground-at (rival-frame rival) rival-feet (rival-height rival))))
        (let-values (((ahead-of reach) (rival-spot 'claw)))
          (for-each (lambda (y radius) (draw-outline! (ring-outline at y radius 24) 255 80 70)) (list ahead-of 0.0) (list reach (tail-reach))))
        (when (rival-boss? rival) (draw-outline! (ring-outline at 0.0 stomp-reach 24) 255 80 70))
        (draw-outline! (flame-outline at (stats-breath-length rival-stats) (stats-breath-width rival-stats)) 255 80 70)))
    (for-each (lambda (u) (when (mech? u) (draw-ground-ring! (unit-up u) (terrain-radius world (unit-up u)) (stomp-radius u) 255 80 70))) units)))

;; Time played in each stage, next to what the pacing tool expects of a typical player.
(define typical-times #f) ; worked out when it shows, and again when one of
(define typical-growth #f) ; the numbers for growth has changed
(define (pacing-lines)
  (define (row name played expected) (string-append (pad name 10) (pad played -9) (pad expected -11)))
  (define (time-text seconds) (if seconds (format-time seconds) "NEVER"))
  (let ((growth (map (lambda (k) (if (string=? (knob-group k) "GROWTH") (tuned (knob-name k)) 0)) knobs)))
    (unless (equal? growth typical-growth)
      (set! typical-growth growth)
      (set! typical-times (game-estimate 'typical))))
  (append (list (row "STAGE" "PLAYED" "ESTIMATED"))
          (map (lambda (e) (row (id-label (car e)) (time-text (stage-seconds campaign (car e))) (time-text (cdr e)))) typical-times)
          (list (row "TOTAL" (time-text (campaign-ref campaign 'time)) (time-text (total-seconds typical-times))))))

(define (dev-readouts)
  (append
   (if yard (yard-readouts) '())
   (if (or dev-open? dev-pinned?)
       (list (string-append (meters-text height) "  STAGE " (whole (stage-of height)) "  HEALTH " (whole health) "  BREATH " (whole (* 100.0 (gauge-level fire))) "%")
             (if flight
                 (string-append "SPACE, " (planet-name trip-from) " TO " (planet-name (destination)))
                 (string-append (if yard "TEST YARD" (planet-name here)) ", " (meters-text (altitude)) " UP"))
             (string-append "ALERT " (value-text alert) "  UNITS " (whole (length units)) "  " (string-upcase (symbol->string (hunt-mood hunt)))
                            (if rival (string-append "  RIVAL " (whole (rival-health rival)) "%") ""))
             (string-append "SPEED " (value-text (km/speed)) "x  GROWTH " (value-text growth-rate) "x"))
       '())
   (if (or dev-open? dev-pinned?) (pacing-lines) '())
   (let ((stat (lambda (key) (cdr (assq key (km/stats))))))
     (append
      (if show-frame-time?
          (list (string-append "FRAME " (value-text (stat 'frame-ms)) " MS  SCRIPT " (value-text (stat 'script-ms)) " MS"))
          '())
      (if show-drawn?
          (list (string-append "DRAWN: " (whole (stat 'draw-commands)) " COMMANDS, "
                               (whole (length things)) " THINGS NEAR"))
          '())))))

;; The readouts, and the sign that marks a changed run.
(define (draw-dev-hud!)
  (let ((lines (dev-readouts)))
    (when (pair? lines)
      (km/rect 12 196 372 (+ 10 (* 16 (length lines))) 8 12 22 170)
      (let loop ((ls lines) (y 204))
        (when (pair? ls)
          (km/text (car ls) 24 y 1.2 200 226 208)
          (loop (cdr ls) (+ y 16))))))
  (when dev-marked?
    (let ((y (- (km/height) 56)) (text (if dev-paused? "DEV RUN - PAUSED" "DEV RUN")))
      (km/rect 12 y (+ 16.0 (* 7.8 (string-length text))) 20 60 40 14 220)
      (km/text text 20 (+ y 6) 1.3 255 206 112))))
