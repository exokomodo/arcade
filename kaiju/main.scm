;; Kaiju prototype: walk around a small round planet, seen from behind, and grow.
;; Rules and numbers come from the design tickets (exokomodo/arcade#4). Lengths are in meters.
(import (scheme base) (scheme char) (scheme inexact) (scheme sort) (kaiju sphere) (kaiju world) (kaiju attack) (kaiju growth) (kaiju stages) (kaiju army) (kaiju hunt) (kaiju rival)
        (kaiju space) (kaiju devour) (kaiju build) (kaiju campaign) (kaiju powers) (kaiju save) (kaiju moment) (kaiju starts)
        (rename (kaiju solar) (body-radius solar-body-radius))
        (kaiju encounter) (kaiju horror) (kaiju horror_body)
        (kaiju progression) (kaiju map) (kaiju comfort) (kaiju monument) (kaiju sizes)
        (kaiju mission) (kaiju dev) (kaiju tuning) (kaiju yard) (kaiju moves) (kaiju walls) (only (kaiju pacing) game-estimate total-seconds pad)
        (kaiju juice) (kaiju gore) (kaiju wreck) (kaiju combat) (kaiju grab) (kaiju rubble) (kaiju math_util) (kaiju city) (kaiju crowd) (kaiju pose) (kaiju camera) (kaiju view)
        ;; These take the window's size or a layout; the overlays wrap them under their own names.
        (rename (kaiju ui_layout)
                (ed-layout ed-layout-in) (starmap-layout starmap-layout-in) (starmap-body-rect starmap-body-rect-in)
                (molt-layout molt-layout-in) (molt-stage-rect molt-stage-rect-in)
                (molt-respec-rect molt-respec-rect-in) (molt-card-rect molt-card-rect-in)
                (molt-tab-rect molt-tab-rect-in) (move-rect move-rect-in)
                (comfort-row-rect comfort-row-rect-in)))

;; -- Tuning ----------------------------------------------------------------------------------
;; What is tuned by feel is in (kaiju tuning), and read with (tuned 'name).
(define sight-bodies 6.0)      ; how far around it things can be eaten or hit, in body heights
(define eater-crush 0.92)      ; with the World Eater perk, how tall food can be, and it also
(define eater-reach 1.25)      ; stretches how far the feet and jaws swallow
(define calm-seconds 6.0)      ; time without trouble before alert falls and health returns
(define regrow-seconds 60.0)
(define rival-stage 25.0)      ; height at which rivals start to appear
(define space-bodies 6.0)      ; camera distance in space, in body heights,
(define space-lift 1.0)        ; and how far above the kaiju it aims there
(define (leave-radius) (* 2.5 (planet-radius))) ; an escaping jump becomes swimming here
(define (flight-radius) (* 4.0 (planet-radius))) ; no other jump goes past here, and it can dive from here
(define rival-gap 120.0)       ; seconds from the end of one rival to the next
(define descent-seconds 5.0)   ; the fall from space onto a planet plays faster than real time, to last this long

;; -- State -----------------------------------------------------------------------------------
;; #(name colors atmosphere radius world frame landing). The last three are filled in on the first
;; visit, and kept, so a planet is as it was left. Indices 0..2 stay HOME/EMBER/FROST for
;; save/test/map compatibility; the rest come after them in the order they were added.
(define (planet-entry solar-idx)
  (let ((b (solar-body-ref solar-idx)))
    (vector (body-name b) (body-look b) (body-atmosphere b) (solar-body-radius b) #f #f #f)))
(define planets
  (vector (planet-entry 1)  ; 0: HOME    (10 km, leave 1,250 m)
          (planet-entry 3)  ; 1: EMBER   (1,000 km, leave 125 km)
          (planet-entry 4)  ; 2: FROST   (10,000 km, leave 1,250 km)
          (planet-entry 0)  ; 3: MOON    (4 km, leave 500 m)
          (planet-entry 2)  ; 4: PELAGIA (100 km, leave 12.5 km)
          (planet-entry 5)   ; 5: SLEEPER (100,000 km, leave 12,500 km)
          ;; From here on, those that can only be eaten.
          (planet-entry 6) (planet-entry 7) (planet-entry 8) (planet-entry 9) (planet-entry 10)
          (planet-entry 11) (planet-entry 12) (planet-entry 13) (planet-entry 14) (planet-entry 15)))
(define (landable? i) (< i landable-count))
(define (planet i part) (vector-ref (vector-ref planets i) part))
;; What the Sleeper is comes out when the Prime Progenitor falls.
(define (planet-name i) (if (and (= i 5) (not (campaign-ref campaign 'won))) "UNNAMED WORLD" (planet i 0)))
(define here 0)                ; which planet is underneath
(define world-seed-base (km/seed))
(define eaten-log '())
(define eaten-log-len 0)
(define pending-eaten '())
(define prog (make-progression))
(define molt-open? #f)
(define campaign (new-campaign)) ; what this run has done so far
(define mission #f)            ; the step under way, from (kaiju mission), or #f
(define mission-foes '())      ; the units, and the rival, that came for it
(define next-wave 0.0)         ; when more of them come, if none are left
(define retry-at #f)           ; it failed, and goes back to the checkpoint then
(define ruined '())            ; buildings that already count as destroyed in this step
(define story '())             ; lines still to be said, each (radio text), (news text), or (shout text). Snapshots leave them out,
(define story-line #f)         ; and the last one said,
(define story-until -100.0)    ; which stays up until then
(define victory-open? #f)
(define victory-age 0.0)       ; seconds the overlay has been up
(define molt-stage 2)
(define breath-use-acc 0.0)
(define planet-lms (make-vector landable-count #f))
(define feast #f)              ; the world being eaten: #(world seconds-done guarded? next-throw), see `update-feast!`
(define grip #f)               ; where it holds on to that world, from the world's middle
(define work-until -100.0)     ; its last blow against the crust counts until then,
(define stall-until -100.0)    ; and a hit it took stops the work until then
(define made-edible '())       ; worlds that the dev menu made small enough
(define woken '())             ; (landmark . when it woke), for the last few seconds
(define minimap-open? #t)
(define minimap-cache-up #f)
(define minimap-cache-ahead #f)
(define minimap-cache-planet -1)
(define minimap-cache-samples '())
(define comfort (make-comfort))
(define comfort-open? #f)
(define save-slot 1)           ; which file O, L, and autosave use. `dev` is a marked run's own
(define pause-open? #f)
(define pause-reset-armed? #f) ; RESET RUN was pressed once, and waits for a second press
(define hatched-at -100.0)     ; when the run began, for the banner
(define (reduced-motion-on?)
  (and (= (comfort-shake-scale comfort) 0.0)
       (= (comfort-flash-scale comfort) 0.0)))
(define hitstop 0.0)           ; seconds left of the freeze after a heavy impact
(define shards '())            ; flying debris
(define decals '())            ; marks on the ground of this planet
(define gore (make-gore))      ; blood spray, stains, footprints, and body pieces
(define last-sfx-tag #f)
(define subtitle-text "")
(define subtitle-until -100.0)

;; Set from the dev menu, overlays/dev.scm.
(define dev-open? #f)
(define dev-marked? #f)        ; whether the menu or its commands have changed this run
(define dev-paused? #f)        ; stays paused with the menu closed
(define dev-steps 0)           ; frames to play even though the game is paused
(define dev-closed? #f)        ; it closed since the last update, whose click or key was meant for it
(define god? #f)
(define endless-breath? #f)
(define all-unlocked? #f)
(define growth-rate 1.0)
(define enemies-frozen? #f)
(define yard #f)               ; the kaiju's height when the test yard opened, while it is there. See overlays/yard.scm
(define free-view #f)          ; #(frame distance look lift) of the free camera. It aims `lift` meters above the ground, from `look` degrees up
(define (center-free-view!)
  (when free-view (set! free-view (vector frame (vector-ref free-view 1) (vector-ref free-view 2) (* 0.35 height)))))
;; The stage that parts and perks unlock by.
(define (open-stage) (if all-unlocked? stage-count (stage-of height)))

;; -- Moves it has learned, by their IDs in (kaiju powers) --
(define (knows? id) (or all-unlocked? (knows-move? campaign id)))
(define (move-title id) (string-upcase (move-name (find-move id))))
;; What is in the way of learning it, for a key that does nothing yet.
(define (lesson-text m)
  (let ((state (move-state campaign m (open-stage))))
    (cond ((eq? state 'known) "Learned.")
          ((eq? state 'stage) (string-append "It comes at stage " (whole (move-stage m)) ", " (stage-title (move-stage m)) "."))
          ((eq? state 'ruler) (string-append "Only " (apex-name (apex-for (move-ruler m))) " has it. Eat that ruler to take it."))
          ((eq? state 'needs) (string-append "Learn " (move-name (find-move (move-needs m))) " first."))
          (else (string-append "It costs " (whole (move-cost m)) " points, and you have " (whole (points-now)) ".")))))
(define (say-lesson! id) (say! (string-append (move-title id) ": " (lesson-text (find-move id)) " P lists every move.") 3.0))
(define (points-now) (exact (floor (campaign-ref campaign 'points))))
(define (earn-points! points)
  (define (ready) (let ((m (next-move campaign (stage-of height)))) (and m (eq? 'ready (move-state campaign m (stage-of height))) m)))
  (unless (or yard (= points 0))
    (let ((was (ready)))
      (set! campaign (campaign-add campaign 'points points))
      (let ((m (ready))) (when (and m (not was)) (say! (string-append "You have the points for " (move-title (move-id m)) ". Press P to learn it.") 4.0))))))
(define (learned! id)
  (let ((m (find-move id)))
    (play-sfx! 'chime chime-sound 0.4 1.2 "[LEARNED]")
    (say! (string-append "LEARNED " (move-title id) ". " (move-how m) ".") 6.0)))
(define (buy! id)
  (let ((bought (buy-move campaign id (open-stage))))
    (when bought (set! campaign bought) (learned! id))
    (and bought #t)))
(define (forget! id)
  (set! campaign (campaign-unmark campaign 'moves id))
  (when (eq? id (build-claws player-build)) (set-player-build! (build-with-part player-build 'claws 'standard))))
;; A body from a preset, a code, or another run has claws until it has learned to use its arms.
(define (known-arms? id) (or (eq? id 'standard) (knows? id)))
(define (fit-arms b) (if (known-arms? (build-claws b)) b (build-with-part b 'claws 'standard)))
(define next-roar -100.0)        ; it can't roar again before this
(define foes-slow-until -100.0)  ; after a Slow Blink
(define (foe-time dt) (* dt (if (< now foes-slow-until) 0.3 1.0)))

(define rubble '())            ; loose pieces, newest first, with whatever is being carried
(define reaching-until -100.0) ; T was pressed, and until then it takes the first thing that comes within reach
(define foe-throw #f)          ; #(piece who since): an enemy is about to throw this
(define next-foe-throw 0.0)
(define falls '())             ; towers on their way down: #(fall node targets), with a target (when . node)
(define waves '())             ; shockwaves: #(up born most targets from), rolling `from` meters out to `most`, with a target (meters . node)
(define shaken? #f)            ; something broke, so pieces may have lost what they lay on
(define (clear-rubble!) (set! rubble '()) (set! falls '()) (set! foe-throw #f) (set! waves '()))
;; What is broken in towns, as saved: ((planet town block lot age run ...) ...). Planets not visited since
;; the last load keep what was read then.
(define saved-damage '())
(define saved-damage-at 0.0)   ; when that was true
(define (filter-list ok? xs)
  (let loop ((xs xs) (out '())) (cond ((null? xs) (reverse out)) ((ok? (car xs)) (loop (cdr xs) (cons (car xs) out))) (else (loop (cdr xs) out)))))

(define (set-foot-on! i)
  (let ((p (vector-ref planets i)))
    (set! yard #f)
    (use-planet-radius! (vector-ref p 3))
    (unless (vector-ref p 4)
      (let* ((w (make-world (+ world-seed-base (* 7919 i)) (vector-ref p 1)
                            (body-theme (solar-body-ref (planet->solar-idx i)))))
             ;; Everywhere but home, come down in the biggest town.
             (fr (if (= i 0) (world-start w) (town-middle w 0))))
        ;; Lay out all of its biggest town now, which would take too long in the middle of play.
        (let ((up (frame-up (town-middle w 0)))) (town-things w up up 1500.0 #f #t))
        (vector-set! p 4 w) (vector-set! p 5 fr) (vector-set! p 6 (frame-up fr))
        (damage-world! w (map cdr (filter-list (lambda (e) (= i (car e))) saved-damage)) saved-damage-at)))
    (set! here i)
    (set! world (vector-ref p 4))
    (set! frame (vector-ref p 5))
    (set! egg (vector-ref p 6))
    (center-free-view!)
    (set! hitstop 0.0)
    (set! shards '())
    (set! decals '())
    (clear-gore! gore)
    (clear-rubble!)
    (set! minimap-cache-planet -1)))
;; All of it, for a save.
(define (damage-now)
  (define waited (max 0 (exact (round (- now saved-damage-at)))))
  (fit-damage
   (let loop ((i (- (vector-length planets) 1)) (out '()))
     (if (< i 0) out
         (loop (- i 1)
               (append (if (planet i 4) (map (lambda (e) (cons i e)) (world-damage (planet i 4) now))
                           (map (lambda (e) (append (take-n e 4) (cons (+ (list-ref e 4) waited) (list-tail e 5)))) (filter-list (lambda (e) (= i (car e))) saved-damage)))
                       out))))))
(define (landmarks-on i)
  (or (vector-ref planet-lms i)
      (let ((lms (planet-landmarks (+ world-seed-base (* 7919 i)) i (planet i 3))))
        (vector-set! planet-lms i lms)
        lms)))
(define (current-landmarks) (if yard '() (landmarks-on here)))
;; As saved: ((planet id ...) ...), without planets where nothing is discovered.
(define (discovered-ids)
  (let loop ((i (- (vector-length planet-lms) 1)) (out '()))
    (if (< i 0)
        out
        (let ((ids (map landmark-id (discovered-landmarks (or (vector-ref planet-lms i) '())))))
          (loop (- i 1) (if (null? ids) out (cons (cons i ids) out)))))))
(define (restore-discovered! saved)
  (for-each
   (lambda (entry)
     (for-each (lambda (lm) (when (memq (landmark-id lm) (cdr entry)) (landmark-discovered-set! lm #t)))
               (landmarks-on (car entry))))
   saved))
(define world #f)
(define frame #f)
(define egg #f)                ; the point distances are measured from
(set-foot-on! 0)
(define height min-height)     ; true size
(define body-h min-height)     ; drawn size, easing toward height
(define camera-h min-height)   ; camera's idea of size, easing more slowly
(define feet (terrain-radius world egg)) ; distance of the feet from the planet's center
(define rise 0.0)              ; vertical speed while airborne
(define airborne? #f)
(define perched? #f)           ; standing on a roof
(define footing feet)          ; radius the camera treats as the floor, easing between roofs and ground
(define eye-line feet)         ; and as the feet, so that steps don't jolt it
(define escaping? #f)
(define air-rate 1.0)          ; big jumps play faster than real time
(define charge 0.0)
(define asked #f)              ; see `jump-step`
(define jump-was-down? #f)
(define left-edge-at #f)       ; when it walked off an edge, while in midair because of that
(define drift #(0.0 0.0 0.0))  ; velocity over the ground, in meters a second
(define dash-left 0.0)         ; seconds left of the dash under way
(define dashed? #f)            ; whether this jump's dash is used up
(define hard-left 0.0)         ; seconds left to roll out of a hard landing,
(define roll-left 0.0)         ; and of that roll
(define squash 0.0)            ; how flat a landing pressed it, 0 to 1, springing back
(define bend no-bend)
(define lag 0.0)               ; meters the drawn feet still have to catch up after a vault
(define wall #f)               ; the unit direction the wall it holds onto faces, or #f. It counts as airborne there
(define no-grip-until -100.0)  ; it doesn't take hold of another before this, having just let go
(define corner-turn 0.0)       ; radians clockwise the camera still has to turn after a corner
(define wall-tilt 0.0)         ; how far the drawn body has turned to stand on the wall, 0 to 1,
(define wall-out #(0.0 0.0 0.0)) ; the way that wall faces,
(define wall-way #(0.0 0.0 0.0)) ; and the way it goes on it
(define facing 0.0)            ; radians clockwise from where the camera points
(define stride 0.0)
(define look 0.0)              ; drawn facing, turning toward `facing`
(define move #f)               ; attack under way: right, left, tail, smash, launch, slam, or #f
(define move-time 0.0)
(define landed-hit? #f)        ; whether that attack has hit yet
(define queued #f)             ; light or heavy, pressed during an attack to start the next one
(define chain 0)               ; attacks in the combo so far, as `next-attack` counts them,
(define combo-until 0.0)       ; which goes on until then
(define air-hits 0)            ; how many times hitting something has held it up in this jump
(define streak 0)              ; enemies hit one after the other, by anything,
(define streak-until -100.0)   ; with less than this between them
(define safe-until -100.0)     ; nothing hurts it before this, in the middle of a dodge,
(define next-dodge -100.0)     ; and it can't dodge again before this
(define target #f)             ; the enemy it is locked on to: a unit, the rival, or #f. Snapshots leave it out
(define fire full-gauge)
(define flames '())
(define next-fire-sound 0.0)
(define meal 0.0)              ; growth still being digested
(define gained 0.0)            ; what the last few bites and rewards gave, as a share of the stage
(define gained-at -100.0)      ; when the last of them came
(define molted-at -100.0)      ; when the last stage began
(define health 100.0)
(define hurt-at -100.0)        ; when the kaiju was last hit
(define alert 0.0)             ; 0 to 5
(define trouble-at -100.0)     ; when it last caused trouble
(define units '())
(define hunt (make-hunt))      ; what the hunters know, from (kaiju hunt)
(define caller #f)             ; the witness who is reporting the kaiju, or #f
(define called-at 0.0)         ; and since when
(define next-call 0.0)
(define sewer? #f)             ; is it down in the sewers?
(define crowd #f)              ; the people and traffic around the kaiju, or #f out of town
(define crowd-town #f)         ; and the town they are in
(define crowd-span 0.0)        ; how far around it they were last spread
(define crowd-x 0.0)           ; the kaiju's place on that town's plan
(define crowd-y 0.0)
(define people-wanted 150)     ; at least this many in the capital, where there is room
(define cars-wanted 60)
(define shells '())            ; #(position velocity born kind fall), in meters
(define next-unit 0.0)
(define down-until #f)         ; set while knocked out
(define flight #f)             ; how it is swimming, while it is in space. Its points are meters from the middle of Home
(define trip-from 0)           ; the planet it left
(define rocks '())             ; asteroids, moons, and what has been thrown
(define held-rock #f)          ; the one in its hands
(define next-row 0)            ; the next row of asteroids
(define next-enc 1)            ; and the next stretch where a space kaiju could be
(define level-up #(0.0 1.0 0.0)) ; what counts as up with a level horizon: the way it took off
(define dive #f)               ; while it falls to a world, the direction from its middle to the chosen spot
(define view-from #f)          ; and the view that fall began with, #(ahead up when), which the camera eases out of
(define swim-lean 0.0)         ; how far the drawn body has tipped over to swim, in radians
(define swing-told? #f)        ; whether this swing has been announced
(define selected-dest #f)
(define starmap-open? #f)
(define space-enc #f)
(define space-enc-hurt-at -100.0)
(define space-enc-event #f)
(define horror #f)             ; the vast horror that is about, from (kaiju horror)
(define horror-hurt-at -100.0)
(define horror-told-at -100.0) ; when it last said why a blow did nothing
;; The camera's compass direction is `frame-ahead`, so turning it turns `frame`. In space `frame` is the view itself.
(define cam-look start-look)   ; degrees it sits above the kaiju
(define boom 100.0)            ; how far back there is room for it, in body heights
(define hurry 0.0)             ; how close to sprinting the kaiju is, 0 to 1, eased
(define pace-share 0.0)        ; and right now
(define camera-solids '())     ; what is near enough to get in its way
(define recapture? #t)         ; take the mouse as soon as play goes on
(define grabbing? #f)          ; this frame's click only took the mouse back
(define spaciness 0.0)         ; 0 for the camera used on the ground, 1 for the one in space
(define space-pull 0.0)        ; spaciness follows this, so the camera starts and stops gently
(define rival #f)
(define rival-feet 0.0)        ; distance of its feet from the planet's center
(define rival-fell 0.0)        ; when it was beaten
(define next-rival 0.0)
(define bite-until 0.0)        ; the head dips after eating
(define shake 0.0)
(define now 0.0)
(define message "")
(define message-until 0.0)
(define puffs '())             ; #(world-point born radius color)
(define ghosts '())            ; #(point frame born), afterimages of a roll, newest first
(define things '())            ; nearby nodes with a thing standing on them
(define split-budget 100000)   ; world cells made per frame; unlimited for the first frame only
(define player-build default-build)
(define player-stats (build-stats default-build))
(define (set-player-build! b)
  (set! player-build b)
  (set! player-stats (build-stats b)))
(define (apply-build! next)
  (let ((next (fit-arms next)))
    (unless (build-equal? next player-build)
      (set! editor-undo (cons player-build editor-undo))
      (set-player-build! next))))
(define (undo-build!)
  (when (pair? editor-undo)
    (set-player-build! (car editor-undo))
    (set! editor-undo (cdr editor-undo))))
(define gliding? #f)
(define rival-slow-until -100.0)
(define player-slow-until -100.0) ; chilled by a rival's frost breath
(define rival-build (rival-build-for 0))
(define rival-stats (build-stats rival-build))
(define (set-rival-build! b)
  (set! rival-build b)
  (set! rival-stats (build-stats b)))
(define last-stage 1)
(define editor-open? #f)
(define editor-tab 0)          ; 0=SHAPE 1=PARTS 2=PAINT 3=PRESETS
(define editor-undo '())
(define editor-yaw 0.7)
(define editor-spin? #t)
(define editor-view-game? #f)
(define editor-drag? #f)
(define editor-drag-x 0.0)
(define editor-active-slider #f)
(define editor-preview-move #f)
(define editor-preview-time 0.0)
(define editor-preview-fire 0.0)
(define editor-flames '())
(define editor-hover-info "")
(define editor-time 0.0)
(define editor-next-fire 0.0)
(define import-text "")        ; build code being typed in the PRESETS tab
(define import-focus? #f)      ; while set, keys type into it instead of driving the editor
(define preset-note "")        ; feedback on the last import or saved rival
(define preset-note-ok? #t)

(define (say! text seconds) (set! message text) (set! message-until (+ now seconds)))
(define (by-size name) (by-height name height)) ; a number from the table in (kaiju tuning)
;; What a kaiju of height `h` stands on at `up`: the ground, or if that is under water, as deep as it wades.
(define (footing-at up h) (- (terrain-radius world up) (wade-depth (water-depth world up) h)))
(define (ground-here) (footing-at (frame-up frame) height))
;; How deep in water it is, as a share of the deepest it goes.
(define (wading) (if airborne? 0.0 (/ (wade-depth (water-depth world (frame-up frame)) height) (wade-depth 1e30 height))))
(define (altitude) (max 0.0 (- feet (ground-here))))
;; What the kaiju would stand on here. Roofs up to a small step above `from` count. Food doesn't
;; hold it up; it gets crushed.
(define (floor-below from)
  (let ((floor (floor-radius world (close-things) (frame-up frame) (+ from (step)) (* 0.15 height) (lambda (t) (not (food? t))))))
    (if (> floor (terrain-radius world (frame-up frame))) floor (ground-here))))
(define (going) (length-of drift)) ; meters a second
;; Meters it steps up without a jump: more at a run, which vaults.
(define (vaulting?) (and (not airborne?) (not (charging?)) (fast? (going) height)))
(define (step) (* height (step-height (vaulting?) height)))
(define (knee) (* height (by-size 'step-up)))
(define (can-charge?) (and (knows? 'shoulder-charge) (charge-force height) #t))
(define (charging?) (and (> dash-left 0.0) dashed? (can-charge?))) ; a dash, not a dodge, with enough weight behind it to go through walls
(define (hang) (max 0.0 (- feet footing)))
(define (mix a b) (+ a (* spaciness (- b a))))
;; How far back the camera wants to be, in meters.
(define (camera-distance)
  (mix (+ (follow-length camera-h hurry) (* (tuned 'camera-air-back) (min (hang) (* 8.0 camera-h)))) (* space-bodies camera-h)))
;; The point it looks at, the way it looks, as a frame, and where it would like to be if nothing were in the way.
(define (camera-focus)
  (if flight
      (let ((out (normalize (my-spot))))
        (add (body-point) (scale (add (scale out (* (- 1.0 spaciness) (- (tuned 'camera-lift) 0.45))) (scale (frame-up frame) (* spaciness space-lift))) camera-h)))
      (scale (frame-up frame) (+ eye-line (* (mix (tuned 'camera-lift) (+ 0.45 space-lift)) camera-h)))))
(define (ground-view)
  (let* ((a (* cam-look (/ pi 180.0))) (up (frame-up frame)) (ahead (frame-ahead frame)))
    (frame-toward (add (scale ahead (cos a)) (scale up (- (sin a)))) (add (scale up (cos a)) (scale ahead (sin a))))))
(define view-seconds 1.5)
(define (view-between a b) ; from one to the other over the first moments of a dive
  (let* ((t (clamp (/ (- now (vector-ref view-from 2)) view-seconds) 0.0 1.0)) (t (* t t (- 3.0 (* 2.0 t))))) (add (scale a (- 1.0 t)) (scale b t))))
(define (camera-view)
  (cond (flight frame)
        ((not view-from) (ground-view))
        (else (let ((to (ground-view))) (frame-toward (view-between (vector-ref view-from 0) (frame-ahead to)) (view-between (vector-ref view-from 1) (frame-up to)))))))
;; The side the light comes from.
(define (sunny-side) (cond (flight level-up) (view-from (view-between level-up (frame-up frame))) (else (frame-up frame))))
(define (camera-spot focus meters) (add focus (scale (frame-ahead (camera-view)) (- meters))))
;; The camera never touches anything closer than this many meters.
(define (camera-clearance) (* 0.12 camera-h))
(define (the-camera) (if free-view (free-camera) (follow-camera)))
;; The dev menu's camera looks at a spot of its own, and keeps out of the ground but not out of walls.
(define (free-camera)
  (if flight
      (let* ((fr (vector-ref free-view 0)) (d (vector-ref free-view 1)) (a (* (vector-ref free-view 2) (/ pi 180.0))) (focus (body-point))
             (spot (add focus (add (scale (frame-up fr) (* d (sin a))) (scale (frame-ahead fr) (- (* d (cos a))))))))
        (look-at focus spot spot fr))
      (let* ((fr (vector-ref free-view 0))
             (r (+ (terrain-radius world (frame-up fr)) (vector-ref free-view 3)))
             (focus (scale (frame-up fr) r)) (spot (orbit-eye fr r (vector-ref free-view 1) (vector-ref free-view 2))))
        (look-at focus spot (rest-eye focus spot (lambda (up) (terrain-radius world up)) '() (* 0.5 (natural-size))) fr))))
(define (follow-camera)
  (let* ((focus (camera-focus)) (focus (if flight focus (lift-out focus camera-solids (camera-clearance))))
         (spot (camera-spot focus (min (camera-distance) (* boom camera-h)))) (eye (if flight spot (resting-eye focus spot))))
    (look-at focus spot eye (camera-view))))
;; The last bit is for a camera squeezed right up to what it looks at.
(define (look-at focus spot eye fr)
  (aim-camera eye (frame-right fr) (add (add focus (scale eye -1.0)) (scale (add focus (scale spot -1.0)) 1e-3)) (inexact (km/width)) (inexact (km/height))
              (comfort-field-of-view comfort)))
(define (resting-eye focus spot)
  (rest-eye focus spot (lambda (up) (terrain-radius world up)) camera-solids (camera-clearance)))
;; Pulls the camera in at once when something gets in its way, and lets it back out gently.
(define (update-camera! dt)
  (set! eye-line (let ((feet (- feet lag))) (clamp (ease eye-line feet (tuned 'camera-rise-ease) dt) (- feet (* 0.25 height)) (+ feet (* 0.25 height)))))
  (set! hurry (ease hurry pace-share (tuned 'camera-run-ease) dt))
  (if flight
    (set! boom 100.0)
    (let* ((want (camera-distance)) (focus (camera-focus)))
      (set! camera-solids (solids-near focus want))
      (let* ((focus (lift-out focus camera-solids (camera-clearance)))
             (way (add (resting-eye focus (camera-spot focus want)) (scale focus -1.0)))
             (room (max 0.02 (/ (sqrt (dot way way)) camera-h))) (most (/ want camera-h)))
        (set! boom (if (< room (* 0.99 most)) (min room (ease boom room (tuned 'camera-out-ease) dt)) (ease (min boom most) (* 1.01 most) (tuned 'camera-out-ease) dt)))))))
;; Everything big enough to matter around the line from `focus` to a camera `meters` back.
(define (solids-near focus meters)
  (define up (frame-up frame))
  (define back (scale (frame-ahead frame) -1.0))
  (define margin (camera-clearance))
  (define out (* meters (cos (* cam-look (/ pi 180.0)))))
  (define (near? spot radius)
    (let* ((d (scale (add spot (scale up -1.0)) (planet-radius))) (along (dot d back)) (reach (+ radius margin)))
      (and (< (- reach) along (+ out reach)) (< (- (dot d d) (square along)) (square reach)))))
  (define others
    (let ((big (apply append (map monument-solids (filter-list (lambda (lm) (near? (landmark-up lm) (* 2.0 (monument-height)))) (current-landmarks))))))
      (if (and rival (near? (rival-up rival) (rival-height rival)))
          (cons (ball (scale (rival-up rival) (+ rival-feet (* 0.45 (rival-height rival)))) (* 0.35 (rival-height rival))) big)
          big)))
  ;; It can be further back than the kaiju reaches, so towns are asked again.
  (define standing
    (append (apply append (map node-parts (filter-list node-standing? (if (> height 260.0) '() ; over the tallest tower
                                          (town-things world up (frame-up (frame-walk frame 0.0 -1.0 (/ out (planet-radius)))) margin (< height 12.0) (whole-blocks?))))))
            (filter-list (lambda (n) (not (node-plot n))) things)))
  (let loop ((ns standing) (out others))
    (if (null? ns) out
        (let* ((n (car ns)) (t (node-thing n)))
          (loop (cdr ns)
                (cond ((or (< (thing-height t) margin) (memq (thing-kind t) '(cow beast lamp antenna))
                           (not (near? (node-center n) (if (eq? (thing-kind t) 'tree) (thing-width t) (* 1.5 (collision-radius n)))))) out)
                      ((eq? (thing-kind t) 'tree)
                       (append (map (lambda (leaves) (ball (car leaves) (cdr leaves))) (thing-canopy n)) out))
                      (else (cons (hull (thing-hull n)) out))))))))

;; Turns the camera clockwise. The kaiju keeps facing the way it was.
(define (turn-view! turn)
  (set! frame (frame-turn frame turn))
  (set! facing (- facing turn))
  (set! look (- look turn)))
(define (mouse-look!)
  (when (km/mouse-captured?)
    (let* ((speed (comfort-look-speed comfort)) (radians (* speed (degrees-a-pixel) (/ pi 180.0))))
      (if flight
          (unless down-until (look-around-space! (* radians (km/mouse-dx)) (* radians (if (comfort-invert-look? comfort) 1.0 -1.0) (km/mouse-dy)) 0.0))
          (begin
            (unless (and target (not wall)) (turn-view! (* radians (km/mouse-dx))))
            (set! cam-look (look-step cam-look (km/mouse-dy) speed (comfort-invert-look? comfort))))))))
(define (look-around-space! yaw pitch bank)
  (set! frame (turn-in-space frame yaw pitch bank (and (comfort-level-horizon? comfort) level-up))))
;; Play holds the mouse. Menus need its pointer. If the window lost it
;; some other way, the next click takes it back.
(define (hold-mouse! playing?)
  (set! grabbing? #f)
  (cond ((not playing?)
         (when (km/mouse-captured?) (km/mouse-capture! #f))
         (set! recapture? #t))
        (recapture? (set! recapture? #f) (km/mouse-capture! #t))
        ((and (not (km/mouse-captured?)) (km/mouse-pressed? 0)) (set! grabbing? #t) (km/mouse-capture! #t))))

(define (sideways x y) (add (scale (frame-right frame) x) (scale (frame-ahead frame) y)))
(define dust '#(206 192 170))
(define (puff! point radius . color)
  (set! puffs (cons (vector point now radius (if (pair? color) (car color) dust)) puffs)))

;; -- Combat juice ----------------------------------------------------------------------------
(define spark-color #(255 206 112))
(define dirt-color #(150 128 100))
(define (freeze!) (set! hitstop (max hitstop (apply-shake comfort (hitstop-seconds)))))
;; `floor` is the radius debris lands at, or #f in space.
(define (debris! n point size color floor)
  (set! shards (spawn-shards shards (exact (ceiling (* n (gentle (comfort-flash-scale comfort)))))
                             point (frame-up frame) size (jump-speed height 0.6)
                             (* 9.0 (comfort-shake-scale comfort)) color floor
                             (max 1.0 (/ (sqrt height) 3.0)) now km/rand-range)))
(define (mark-ground! kind up radius)
  (set! decals (add-decal decals (make-decal kind up radius (lambda (dir) (terrain-radius world dir)) now km/rand-range))))
;; Marks where the breath of a kaiju of height `h`, facing (mx my) in `fr`, meets the ground: about
;; five times a second. `length` multiplies the breath's reach.
(define (scorch! kind fr mx my h length dt)
  (when (< (km/rand) (* 5.0 dt))
    (mark-ground! kind (frame-up (frame-walk fr mx my (/ (* h length (km/rand-range 1.1 2.1)) (planet-radius)))) (* 0.4 h))))
;; Rubble and dust from the whole height a thing used to have.
(define (collapse! node tall)
  (do ((i 0 (+ i 1))) ((= i 4))
    (let ((point (thing-point node (* tall (/ i 3.0)))))
      (puff! point (* (- 1.5 (* 0.25 i)) (collision-radius node)))
      (debris! 5 point (* 0.1 height) (thing-color (node-thing node)) (node-radius node)))))
;; Changes a thing's height. Returns #t if that brought it down to edible size.
(define (lower! node to)
  (let* ((t (node-thing node)) (tall (thing-height t)) (stood? (not (food? t))))
    (and (not (thing-fixed? t))
         (begin
           (thing-height-set! t to)
           (thing-changed! node)
           (and stood? (food? t) (begin (collapse! node tall) #t))))))

;; Sounds. A missing file loads as 0, which plays nothing.
(define (load-sound name) (km/load-sound (string-append "kaiju/sounds/" name ".wav")))
(define step-sound (load-sound "step"))
(define eat-sound (load-sound "eat"))
(define smash-sound (load-sound "smash"))
(define land-sound (load-sound "land"))
(define jump-sound (load-sound "jump"))
(define swing-sound (load-sound "swing"))
(define fire-sound (load-sound "fire"))
(define shot-sound (load-sound "shot"))
(define boom-sound (load-sound "boom"))
(define roar-sound (load-sound "roar"))
(define frost-sound (load-sound "frost"))
(define plasma-sound (load-sound "plasma"))
(define acid-sound (load-sound "acid"))
(define asteroid-sound (load-sound "asteroid"))
(define whoosh-sound (load-sound "whoosh"))
(define wind-sound (load-sound "wind"))
(define space-sound (load-sound "space_amb"))
(define chime-sound (load-sound "chime"))
(define crunch-sound (load-sound "crunch"))
(define tear-sound (load-sound "tear"))
(define splat-sound (load-sound "splat"))
(define muted? #f)
(define next-eat-sound 0.0)
(define next-gore-sound 0.0)
(define (play-gore-sfx! kind)
  (when (>= now next-gore-sound)
    (set! next-gore-sound (+ now 0.065))
    (case kind
      ((tear) (play-sfx! 'tear tear-sound 0.55 1.0 "[TEAR]"))
      ((splat) (play-sfx! 'splat splat-sound 0.5 1.0 "[SPLAT]"))
      (else (play-sfx! 'crunch crunch-sound 0.55 1.0 "[CRUNCH]")))))

(define (gore-seen? pt) (and cam (on-screen? pt (max 3.0 (* 0.15 camera-h)))))
;; Nearest standing wall within `reach` meters of `pt`, as #(wall-point outward-normal anchor), or #f.
(define (gore-wall-at pt reach)
  (and (not flight) (not yard)
       (let* ((r (length-of pt))
              (up (scale pt (/ 1.0 (max 1e-9 r))))
              (w (wall-near world up reach r)))
         (and w
              (let ((dist (vector-ref w 0))
                    (normal (vector-ref w 1))
                    (top-r (vector-ref w 2))
                    (node (vector-ref w 3)))
                (and (<= (abs dist) reach)
                     (<= r top-r)
                     (>= r (node-radius node))
                     (vector (minus pt (scale normal dist)) normal (cons node pt))))))))
(define (gore-anchor-ok? anchor)
  (if (not (pair? anchor))
      #t
      (let ((node (car anchor)) (pt (cdr anchor)))
        (and (node-standing? node)
             (or (not (node-wreck node))
                 (not (= 0 (modulo (km/frame) 15)))
                 (let ((w (wall-near world (normalize pt) 0.6 (length-of pt))))
                   (and w (<= (length-of pt) (vector-ref w 2)))))))))
;; Bigger kaiju sound deeper. A little variation keeps repeats from sounding mechanical.
(define (play! sound volume . pitch)
  (km/play-sound sound volume 0.0
                 (* (if (pair? pitch) (car pitch) 1.0)
                    (clamp (expt (/ min-height height) 0.16) 0.45 1.0) (+ 1.0 (* 0.09 (sin (* 977.0 now)))))))

(define (show-subtitle! label . opt-dur)
  (when (and (comfort-subtitles? comfort) (string? label) (> (string-length label) 0))
    (set! subtitle-text label)
    (set! subtitle-until (+ now (if (pair? opt-dur) (car opt-dur) 1.5)))))

(define (play-sfx! tag sound volume pitch label)
  (set! last-sfx-tag tag)
  (play! sound volume pitch)
  (show-subtitle! label))

(define (breath-sound-for kind)
  (case kind ((frost) frost-sound) ((plasma) plasma-sound) ((acid) acid-sound) (else fire-sound)))
(define (breath-subtitle-for kind)
  (case kind ((frost) "[FROST BREATH]") ((plasma) "[PLASMA BREATH]") ((acid) "[ACID BREATH]") (else "[FIRE BREATH]")))
(define (sync-mute!)
  (set! muted? (comfort-muted? comfort))
  (km/audio-volume! (if muted? 0.0 1.0)))
(define (toggle-mute!)
  (comfort-toggle-mute! comfort)
  (sync-mute!)
  muted?)

;; Komodo can't change a playing sound's volume, so each ambient bed is a stack of quiet loops, and
;; blending adds or drops one at a time. Each runs at its own pitch, so they don't line up.
(define ambient-layers 4)
(define wind-voices '())
(define space-voices '())
(define (blend-loops voices sound share)
  (let ((target (if muted? 0 (exact (round (* ambient-layers share))))) (n (length voices)))
    (cond ((> n target)
           (km/stop-sound (car voices))
           (blend-loops (cdr voices) sound share))
          ((< n target)
           (let ((voice (km/play-sound sound 0.06 0.0 (- 1.0 (* 0.07 n)) #t)))
             (if (> voice 0) (blend-loops (cons voice voices) sound share) voices))) ; 0 is a failure
          (else voices))))
(define (update-ambience!)
  (set! wind-voices (blend-loops wind-voices wind-sound (- 1.0 spaciness)))
  (set! space-voices (blend-loops space-voices space-sound spaciness)))

;; -- Progression helpers ---------------------------------------------------------------------
(define (prog-bonuses) (effective-bonuses prog here))
(define (prog-mult key) (or (bonus-ref (prog-bonuses) key) 1.0))
(define (prog-flag? key) (and (bonus-ref (prog-bonuses) key) #t))
(define (effective-jump-mult)
  (* (stats-jump player-stats) (mastery-bonus prog 'leap) (prog-mult 'jump)))

(define (skill-display-name sk)
  (case sk ((claws) "CLAWS") ((tail) "TAIL") ((breath) "BREATH") ((leap) "LEAP") ((feast) "FEAST") (else "SKILL")))

(define (record-skill-use! sk)
  ;; In the test yard, practice would make each jump differ from the last.
  (when (and (not yard) (record-use! prog sk))
    (let ((lvl (mastery-level prog sk))
          (pct (exact (round (* 100.0 (- (mastery-bonus prog sk) 1.0))))))
      (say! (string-append (skill-display-name sk) " MASTERY LV "
                           (number->string lvl) " (+" (number->string pct) "%)!")
            4.0))))

(define (stance-display-name st)
  (case st ((worshiped) "WORSHIPED") ((feared) "FEARED") ((fought) "FOUGHT") (else "NEUTRAL")))

(define (advance-world-quest! qid . rest)
  (let* ((delta (if (pair? rest) (car rest) 1))
         (p (if (and (pair? rest) (pair? (cdr rest))) (cadr rest) here))
         (q (find-quest qid))
         (completed? (advance-quest! prog qid delta p)))
    (when completed?
      (set! campaign (campaign-add campaign 'quests 1))
      (claim-reward! 'mission 1.0)) ; world quests are worth as much as a mission until #230 and later write the rest
    (when (and completed? q)
      (let ((stance (bonus-ref (planet-affinity prog p) 'stance)))
        (say! (string-append "QUEST COMPLETE: " (quest-title q)
                             " (" (planet-name p) " " (stance-display-name stance) ")!")
              5.0)))
    completed?))

;; -- Update ----------------------------------------------------------------------------------

(define (key-axis neg pos) (- (if (km/key-down? pos) 1.0 0.0) (if (km/key-down? neg) 1.0 0.0)))
(define (shift-down?) (odd? (km/mods))) ; bit 0 is Shift
(define (breath-key?) (km/key-down? 101)) ; E
(define (breath-down?) (or (breath-key?) (and flight (km/mouse-down? 2)))) ; on the ground that is a heavy attack
;; With their Comfort toggles on, a press starts sprint or breath and the next one stops it.
(define sprint-latched? #f)
(define breath-latched? #f)
(define breath-by-key? #f)
(define shift-was-down? #f)
(define breath-was-down? #f)
(define (sprinting?) (if (comfort-sprint-toggle? comfort) sprint-latched? (shift-down?)))
(define (breathing?) (and (knows? 'breath) (if (comfort-breath-toggle? comfort) breath-latched? (breath-down?))))
;; Runs even while a menu is open, so a key held as it closes isn't a new press.
(define (update-latches! playing?)
  (let ((shift? (shift-down?)) (breath? (breath-down?)))
    (when playing?
      (set! sprint-latched? (latch-step sprint-latched? (comfort-sprint-toggle? comfort) shift? shift-was-down?))
      (set! breath-latched? (latch-step breath-latched? (comfort-breath-toggle? comfort) breath? breath-was-down?)))
    (when (or (not (comfort-breath-toggle? comfort)) (and breath? (not breath-was-down?)))
      (set! breath-by-key? (breath-key?)))
    (set! shift-was-down? shift?)
    (set! breath-was-down? breath?)))
(define (release-latches!)
  (set! sprint-latched? #f)
  (set! breath-latched? #f))

(define (distance-to node) (distance-from (frame-up frame) node))
(define (distance-from spot node) (meters-from spot (node-center node)))
(define (meters-from a b)
  (let ((d (add a (scale b -1.0)))) (* (planet-radius) (sqrt (dot d d)))))
(define (touching? node spot reach) (< (distance-from spot node) (+ reach (collision-radius node))))
;; The things around its feet: any that it could touch, stand on, walk into, or slam. There can be hundreds in view, so
;; this goes through them once, and again only when `things` has changed.
(define close '())
(define close-of #f) ; the `things` that `close` comes from
(define (close-things)
  (unless (eq? close-of things)
    (let ((up (frame-up frame))
          ;; By level: the squared distance, in radians, at which even something as wide as its cell is out of reach.
          (limits (make-vector (+ (max-level) 1) 0.0))
          (limit (lambda (size) (square (/ (+ (* 4.0 height) size) (planet-radius))))))
      (do ((l 0 (+ l 1))) ((> l (max-level))) (vector-set! limits l (limit (cell-size l))))
      (set! close (filter-list (lambda (n) (< (* 2.0 (- 1.0 (dot (node-center n) up)))
                                              ;; What stands in town or in the yard can be bigger than its cell, or have none.
                                              (if (or (node-plot n) (not (exact-integer? (node-level n)))) (limit (node-size n)) (vector-ref limits (node-level n)))))
                               things))
      (set! close-of things)))
  close)
;; The spot `meters` in front of the kaiju.
(define (ahead meters) (frame-up (frame-walk frame (sin facing) (cos facing) (/ meters feet))))

;; Asked often, so this looks for the one perk instead of adding up all bonuses.
(define (world-eater?) (perk-picked-slot prog 'world-eater))
;; The tallest thing it can eat.
(define (tallest-food) (* (if (world-eater?) eater-crush (tuned 'crush-ratio)) height))
(define (small-enough? tall) (<= tall (tallest-food)))
;; Rubble has to be small enough to step on. The rest is for climbing on and throwing.
(define (food? t) (and (if (eq? 'rubble (thing-kind t)) (<= (thing-height t) (knee)) (small-enough? (thing-height t))) (not (thing-fixed? t))))
(define (swallow-reach) (* 0.28 (stats-eat-reach player-stats) (if (world-eater?) eater-reach 1.0) height))

;; Something too tall to eat is in the way, unless the kaiju is above it. Returns the unit direction
;; back out of it, or #f. Moving away from it is always allowed, so growing or landing up against a
;; building never traps the kaiju.
(define (blocked? from)
  (define up (frame-up frame))
  (define margin (* 0.25 height))
  (let loop ((ns (if sewer? '() (close-things))))
    (if (null? ns)
        (if sewer? (sewer-blocks? from) (or (rival-blocks? from) (car-blocks? from)))
        (or (and (not (food? (node-thing (car ns)))) (part-blocks? (node-parts (car ns)) up from margin))
            (loop (cdr ns))))))
(define (part-blocks? parts up from margin)
  (and (pair? parts)
       (let ((n (car parts)))
         (or (and (> (roof-at n from) (+ feet (step)))
                  (not (overhead? n))
                  (< (distance-to n) (+ (* 1.5 (collision-radius n)) margin))
                  (let ((depth (call-with-values (lambda () (barrier-up n up feet margin)) (lambda (depth out) depth))))
                    (and (> depth 0.0)
                         ;; The side it came from. Near a corner another one can be closer by now, and sliding along that leads nowhere.
                         (call-with-values (lambda () (barrier-up n from feet margin))
                           (lambda (was out) (and (> depth was) out))))))
             (part-blocks? (cdr parts) up from margin)))))
(define (overhead? part) (>= (node-radius part) (+ feet (* 0.95 height))))
(define (rival-blocks? from)
  (and (rival-standing?) (> (rival-height rival) (knee)) (< (altitude) (* 0.8 (rival-height rival))) (< (rival-lift rival) (+ (altitude) height))
       (< (meters-from (frame-up frame) (rival-up rival)) (* 0.28 (+ height (rival-height rival))))
       (> (dot (rival-up rival) (frame-up frame)) (dot (rival-up rival) from))
       (normalize (add (frame-up frame) (scale (rival-up rival) -1.0)))))

(define (volume node)
  (let* ((t (node-thing node)) (h (thing-full-height t)) (w (thing-width t)))
    (case (thing-kind t)
      ((tree beast) (* 2.5 w w h))
      ((cow) (* 20.0 w w h))
      (else (* (if (memq (thing-kind t) '(building car)) 1.0 0.35) h (node-area node) (if (node-wreck node) (wreck-share (node-wreck node)) 1.0))))))

(define (take-n xs n)
  (if (or (<= n 0) (null? xs)) '() (cons (car xs) (take-n (cdr xs) (- n 1)))))

;; A whole block in a town counts as one level finer than it is, to tell it from a house in its middle.
(define (log-level node) (+ (node-level node) (if (and (node-plot node) (not (plot-lot node))) 1 0)))
(define (record-eaten! node)
  (let ((c (node-center node)))
    (set! eaten-log (cons (list here (log-level node) (vector-ref c 0) (vector-ref c 1) (vector-ref c 2))
                          eaten-log))
    (set! eaten-log-len (+ eaten-log-len 1))
    (when (> eaten-log-len max-eaten)
      (set! eaten-log (take-n eaten-log max-eaten))
      (set! eaten-log-len max-eaten))))

(define (eaten-matches? entry node)
  (and (= (list-ref entry 0) here)
       (= (list-ref entry 1) (log-level node))
       ;; Within a quarter of a cell, so never the next one over. What is in towns stands closer together.
       (< (meters-from (node-center node) (apply vector (cddr entry))) (if (node-plot node) 0.2 (* 0.25 (cell-size (node-level node)))))))

(define (apply-pending-eaten! seen-things)
  (for-each
   (lambda (node)
     (let ((t (node-thing node)))
       (unless (thing-eaten? t)
         (let loop ((es pending-eaten) (keep '()) (matched? #f))
           (cond ((null? es)
                  (when matched?
                    (node-eat! node now)
                    (thing-changed! node)
                    (set! pending-eaten (reverse keep))))
                 ((and (not matched?) (eaten-matches? (car es) node))
                  (loop (cdr es) keep #t))
                 (else
                  (loop (cdr es) (cons (car es) keep) matched?)))))))
   seen-things))

(define (take-away! node)
  (node-eat! node now)
  (thing-changed! node)
  (raid! node (if (and (plot-lot node) (not (eq? 'building (lot-kind (plot-lot node))))) 0.0 12.0))
  (unless (or yard (loose? node) (node-large? node)) (record-eaten! node))) ; (kaiju world) keeps track of buildings itself
(define (swallow! node share . opt-cause)
  (let* ((t (node-thing node))
         (kind (thing-kind t))
         (cause (if (pair? opt-cause) (car opt-cause) 'crush)))
    (take-away! node)
    (tell-mission! 'eat kind)
    (ruin! node)
    (record-skill-use! 'feast)
    (if (living-thing? kind)
        (let ((pt (thing-point node 0.0))
              (up (node-center node))
              (sz (max (thing-full-height t) (thing-width t)))
              (fl (node-radius node)))
          (cond ((and (pair? cause) (eq? 'breath (car cause)))
                 (gore-breath! gore (cdr cause) pt up (forward) sz 8 kind height fl gore-wall-at now km/rand-range gore-seen?)
                 (play-gore-sfx! (if (eq? 'frost (cdr cause)) 'crunch 'splat)))
                ((eq? cause 'claw)
                 (gore-claw! gore pt up (forward) sz 8 kind height fl gore-wall-at now km/rand-range gore-seen?)
                 (play-gore-sfx! 'tear))
                (else
                 (gore-coat! gore 'feet 0.85)
                 (gore-crush! gore pt up (forward) sz 8 kind height gore-wall-at now km/rand-range gore-seen?)
                 (play-gore-sfx! 'crunch))))
        (begin
          (puff! (thing-point node 0.0) (max (* 0.12 height) (collision-radius node)))
          (when (>= now next-eat-sound)
            (set! next-eat-sound (+ now 0.11))
            (play! eat-sound (clamp (* 0.7 (/ (thing-full-height t) height)) 0.12 0.5)))))
    (when (or (node-plot node) (memq kind '(dome antenna car))) (cause-trouble! 0.07))
    (feed! (* share (volume node)))))

(define (feed! amount)
  (swallow-meal! (meal-growth height amount (appetite)))
  (unless down-until (set! health (min 100.0 (+ health (min 3.0 (* 0.5 (portions height amount))))))))
(define (appetite) (* (mastery-bonus prog 'feast) (prog-mult 'growth)))
(define (swallow-meal! gain)
  (let ((before meal))
    (set! meal (add-meal meal (* growth-rate gain) height))
    (note-gain! (growth->share (- meal before) height))))
;; Bites in quick succession add up on the HUD.
(define gain-seconds 2.5)
(define (note-gain! share)
  (set! gained (+ share (if (gain-shown?) gained 0.0)))
  (set! gained-at now))
(define (gain-shown?) (< (- now gained-at) gain-seconds))
;; A big reward: growth at once, and points for moves. `scale` is how much of the usual growth. Missions have their own points.
(define (claim-reward! kind scale . points)
  (let ((mult (reward-growth kind height scale)))
    (note-gain! (growth->share (log mult) height))
    (set! height (grow height mult)))
  (earn-points! (if (pair? points) (car points) (points-for kind))))
(define (cause-trouble! amount)
  (set! trouble-at now)
  (unless (can-hide? height) (report! #f)) ; everyone sees that
  (set! alert (min 5.0 (+ alert (* amount (stats-alert-rate player-stats) (prog-mult 'alert-rate)))))
  (scare! (frame-up frame) (+ 10.0 (* 6.0 height))))

;; Inanimate food and small cars are swallowed on contact; living things underfoot are crushed where they stand.
(define (eat-inanimate! spot reach . opt-cause)
  (define tallest (tallest-food))
  (define ate? #f)
  (define cause (if (pair? opt-cause) (car opt-cause) 'crush))
  (when (and crowd (< (altitude) (+ person-size (* 0.5 height))))
    (on-plan spot
      (lambda (x y)
        (for-each (lambda (c) (when (small-enough? (car-tall c)) (swallow-car! c 1.0))) (cars-near crowd x y reach)))))
  (for-each
   (lambda (node)
     (let ((t (node-thing node)))
       (when (and (not (living-thing? (thing-kind t)))
                  (<= (thing-height t) tallest) (touching? node spot reach) (food? t)
                  (> (roof-radius node) (- feet (* 0.5 height))) (node-standing? node))
         (set! bite-until (+ now 0.2))
         (set! ate? #t)
         (swallow! node 1.0 cause))))
   (close-things))
  (when ate? (set! things (remove-eaten things))))

;; Crushes people and animals underfoot where they stand. They never rise to the mouth.
(define (trample-at! spot reach force-crush?)
  (define tallest (tallest-food))
  (define ate? #f)
  (eat-inanimate! spot reach 'crush)
  (when (and crowd (< (altitude) (+ person-size (* 0.5 height)))
             (or force-crush? (small-enough? person-size)))
    (on-plan spot
      (lambda (x y)
        (for-each (lambda (p) (crush-person-underfoot! p force-crush?))
                  (people-near crowd x y reach)))))
  (for-each
   (lambda (node)
     (let ((t (node-thing node)))
       (when (and (living-thing? (thing-kind t))
                  (or force-crush? (<= (thing-height t) tallest))
                  (touching? node spot reach)
                  (or force-crush? (food? t))
                  (> (roof-radius node) (- feet (* 0.5 height))) (node-standing? node))
         (set! ate? #t)
         (swallow! node (if (small-enough? (thing-height t)) 1.0 0.0) 'crush))))
   (close-things))
  (when ate? (set! things (remove-eaten things))))

;; Claws kill people and small animals at any size, tearing them into pieces that fly, fall, and stay.
(define (claw-living! spot reach)
  (define tallest (tallest-food))
  (define hit? #f)
  (define ate? #f)
  (eat-inanimate! spot reach 'claw)
  (when (and crowd (< (altitude) (+ person-size (* 0.5 height))))
    (on-plan spot
      (lambda (x y)
        (let ((victims (people-near crowd x y reach)))
          (when (pair? victims)
            (set! hit? #t)
            (for-each claw-person! victims))))))
  (for-each
   (lambda (node)
     (let ((t (node-thing node)))
       (when (and (living-thing? (thing-kind t))
                  (<= (thing-height t) (max tallest (* 1.15 height)))
                  (touching? node spot reach)
                  (> (roof-radius node) (- feet (* 0.5 height))) (node-standing? node))
         (set! hit? #t)
         (set! ate? #t)
         (swallow! node (if (small-enough? (thing-height t)) 1.0 0.0) 'claw))))
   (close-things))
  (when ate? (set! things (remove-eaten things)))
  hit?)
(define (remove-eaten ns)
  (let loop ((ns ns) (out '()))
    (cond ((null? ns) out)
          ((not (node-standing? (car ns))) (loop (cdr ns) out))
          (else (loop (cdr ns) (cons (car ns) out))))))

;; -- People and traffic ------------------------------------------------------------------------
;; (kaiju crowd) says what they do, on the plan of the town underneath. They aren't part of a save or a
;; snapshot: going back to one finds other people in the streets.

(define person-size 1.7)       ; meters, for whether people are small enough to eat
(define person-volume 0.35)
(define crowd-until 800.0)     ; from this tall, a city is a stain on the ground

(define (update-crowd! dt)
  (let ((town (and (not flight) (not yard) (< height crowd-until) (town-around world (frame-up frame)))))
    (if (not town)
        (begin (set! crowd #f) (set! crowd-town #f))
        (call-with-values (lambda () (town-spot town (frame-up frame)))
          (lambda (x y)
            (let* ((plan (town-plan! town)) (reach (crowd-reach camera-h)) (share (if (eq? 'capital (plan-kind plan)) 1 3)) ; smaller towns get a third
                   (people (quotient (exact people-wanted) share)) (cars (quotient (exact cars-wanted) share))
                   (new? (not (eq? town crowd-town))))
              (when new?
                (set! crowd (make-crowd plan (+ 17 world-seed-base) lot-standing?))
                (set! crowd-town town))
              ;; Put down somewhere else, or at another size, it finds the streets full there.
              (when (or new? (> (+ (abs (- x crowd-x)) (abs (- y crowd-y))) (* 0.5 reach)) (not (< (* 0.6 reach) crowd-span (* 1.7 reach))))
                (crowd-fill! crowd x y reach people cars))
              (set! crowd-span reach)
              (set! crowd-x x)
              (set! crowd-y y)
              (when (rival-standing?)
                (scare! (rival-up rival) (* 3.0 (rival-height rival))))
              (crowd-step! crowd dt x y reach
                           ;; At first it could pass for a person. Once it has made trouble, nobody wants to be near.
                           (if (or sewer? (> (altitude) (* 3.0 height))) 0.0 (* (if (> alert 0.5) 6.0 2.5) height))
                           (if (or sewer? (> (altitude) 2.0)) 0.0 (* 0.3 height)) people cars
                           (lambda (x y) (and cam (on-screen? (street-point x y 1.0) 3.0))))))))))
;; Calls `see` with where `up` is on the plan of the town with the crowd in it, if there is one.
(define (on-plan up see) (if crowd (call-with-values (lambda () (town-spot crowd-town up)) see) #f))
(define (scare! up reach) (on-plan up (lambda (x y) (crowd-scare! crowd x y reach))))

(define (person-lift p) (if (person-on-road? p) 0.0 kerb))
(define (person-world-point p) (street-point (person-x p) (person-y p) (person-lift p)))
(define (person-way p)
  (add (scale (town-east crowd-town) (person-hx p)) (scale (town-north crowd-town) (person-hy p))))

(define (reward-person-kill! share)
  (cause-trouble! 0.04)
  (when (and (> share 0.0) (small-enough? person-size))
    (tell-mission! 'eat 'person)
    (record-skill-use! 'feast)
    (feed! (* share person-volume))))

(define (crush-person-underfoot! p force-crush?)
  (let ((pt (person-world-point p))
        (up (town-direction crowd-town (person-x p) (person-y p))))
    (crowd-remove! crowd p)
    (gore-coat! gore 'feet 0.85)
    (gore-crush! gore pt up (forward) (person-tall p) (person-outfit p) 'person height gore-wall-at now km/rand-range gore-seen?)
    (play-gore-sfx! 'crunch)
    (reward-person-kill! (if (small-enough? person-size) 1.0 0.0))))

(define (crush-person-by-object! p way)
  (let ((pt (person-world-point p))
        (up (town-direction crowd-town (person-x p) (person-y p))))
    (crowd-remove! crowd p)
    (gore-crush! gore pt up way (person-tall p) (person-outfit p) 'person height gore-wall-at now km/rand-range gore-seen?)
    (play-gore-sfx! 'splat)))

(define (claw-person! p)
  (let* ((lift (person-lift p))
         (pt (street-point (person-x p) (person-y p) lift))
         (up (town-direction crowd-town (person-x p) (person-y p)))
         (out (minus up (frame-up frame)))
         (way (if (> (dot out out) 1e-10) (level-out out up) (forward))))
    (crowd-remove! crowd p)
    (gore-claw! gore pt up way (person-tall p) (person-outfit p) 'person height (+ lift (street-radius)) gore-wall-at now km/rand-range gore-seen?)
    (play-gore-sfx! 'tear)
    (reward-person-kill! 1.0)))

(define (swallow-crowd! volume size trouble)
  (set! bite-until (+ now 0.2))
  (record-skill-use! 'feast)
  (when (>= now next-eat-sound)
    (set! next-eat-sound (+ now 0.11))
    (play! eat-sound (clamp (* 0.7 size) 0.12 0.5)))
  (cause-trouble! trouble)
  (feed! volume))
(define (swallow-car! c share)
  (tell-mission! 'eat (car-kind c))
  (tell-mission! 'destroy (car-kind c))
  (crowd-remove! crowd c)
  (puff! (street-point (car-x c) (car-y c) 0.0) (max (* 0.12 height) (* 0.4 (car-long c))))
  (swallow-crowd! (* share (car-full c) (car-long c) (car-wide c)) (/ (car-full c) height) 0.07))
;; Hits vehicles too tall to eat, and returns whether there were any.
(define (dent-cars! spot reach meters)
  (and crowd (< (altitude) height)
       (on-plan spot
         (lambda (x y)
           (let ((hit (filter-list (lambda (c) (not (small-enough? (car-tall c)))) (cars-near crowd x y reach))))
             (for-each (lambda (c)
                         (let ((top (street-point (car-x c) (car-y c) (car-tall c))))
                           (car-dent! c (min meters (max 0.0 (- (car-tall c) (* 0.6 height)))))
                           (puff! top (* 0.3 (car-long c)))
                           (debris! 6 top (* 0.07 height) (car-paint c) (street-radius))))
                       hit)
             (pair? hit))))))
;; Breath kills the people it touches (burned, frozen and shattered, melted, or burst) and melts vehicles.
(define (burn-crowd! up h f r element power share len wid player?)
  (when (and crowd (< (altitude) (* 2.0 h)))
    (scare! (ahead h) (+ 10.0 (* 4.0 h)))
    (let ((k (/ (planet-radius) h))
          (person-r (/ 0.4 h)))
      (for-each
       (lambda (p)
         (unless (or (eq? 'inside (person-mood p)) (person-held p))
           (let ((d (add (town-direction crowd-town (person-x p) (person-y p)) (scale up -1.0))))
             (when (in-flames-scaled? (* k (dot d r)) (* k (dot d f)) person-r len wid)
               (let ((lift (person-lift p))
                     (pup (town-direction crowd-town (person-x p) (person-y p))))
                 (crowd-remove! crowd p)
                 (gore-breath! gore element (street-point (person-x p) (person-y p) lift)
                               pup f (person-tall p) (person-outfit p) 'person h
                               (+ lift (street-radius)) gore-wall-at now km/rand-range gore-seen?)
                 (play-gore-sfx! (if (eq? element 'frost) 'crunch 'splat))
                 (when player? (reward-person-kill! share)))))))
       (crowd-people crowd))
      (when player?
        (for-each
         (lambda (c)
           (let ((d (add (town-direction crowd-town (car-x c) (car-y c)) (scale up -1.0))))
             (when (in-flames-scaled? (* k (dot d r)) (* k (dot d f)) (/ (* 0.5 (car-wide c)) h) len wid)
               (car-dent! c (* power (max (* 0.9 h) (* 2.5 (car-full c)))))
               (when (< (km/rand) 0.15) (puff! (street-point (car-x c) (car-y c) (car-tall c)) (* 0.4 (car-long c))))
               (when (< (car-tall c) (* 0.15 (min h (car-full c)))) (swallow-car! c share)))))
         (crowd-cars crowd))))))
;; Like `blocked?`, for vehicles.
(define (car-blocks? from)
  (define margin (* 0.25 height))
  (on-plan (frame-up frame)
    (lambda (x y)
      (call-with-values (lambda () (town-spot crowd-town from))
        (lambda (was-x was-y)
          (let loop ((cs (cars-near crowd x y margin)))
            (cond ((null? cs) #f)
                  ((and (not (small-enough? (car-tall (car cs)))) (< (+ (altitude) (knee)) (car-tall (car cs)))
                        (> (car-depth (car cs) x y margin) (car-depth (car cs) was-x was-y margin)))
                   (let ((way (car-way-out (car cs) x y)))
                     (add (scale (town-east crowd-town) (car way)) (scale (town-north crowd-town) (cdr way)))))
                  (else (loop (cdr cs))))))))))
;; A point `lift` meters above the streets, and how far those are from the planet's center.
(define (street-radius) (+ (planet-radius) (town-level crowd-town)))
(define (street-point x y lift) (scale (town-direction crowd-town x y) (+ lift (street-radius))))

;; -- Attacks ----------------------------------------------------------------------------------

;; Hit everything near `spot`: food gets eaten, buildings break, and other things too tall to eat lose `power`
;; body heights. The roof underfoot is only hit when nothing else is. With `sweep`, food is knocked away instead: sweep
;; sends it off to the sides, and launch up. Returns whether it hit anything.
(define (hit! spot reach power . sweep)
  (define count (length things))
  (define hit? #f)
  ;; `down` is how deep below the feet a building breaks.
  (define (knock! node spot reach down)
    (if (breakable? node)
        (when (smash! node spot reach (- feet down) (+ feet (* 1.25 height)) (* power height))
          (debris! 6 (scale spot (+ feet (* 0.5 height))) (* 0.07 height) (thing-color (node-thing node)) feet)
          (puff! (scale spot (+ feet (* 0.5 height))) (* 0.25 height))
          (set! hit? #t))
        (chip! node)))
  (define (chip! node)
    (let ((t (node-thing node)))
      (strike-dummy! node power)
      (when (living-thing? (thing-kind t))
        (gore-coat! gore 'claws 0.55)
        (gore-bleed! gore (thing-point node (* 0.5 (thing-height t))) (node-center node) (forward)
                     power (thing-height t) height (node-radius node) gore-wall-at now km/rand-range gore-seen?))
      (unless (lower! node (max (* (if (rubble-node? node) 0.1 0.6) height) (- (thing-height t) (* power height))))
        (unless (living-thing? (thing-kind t))
          (puff! (thing-point node (thing-height t)) (* 0.8 (collision-radius node)))
          (debris! 6 (thing-point node (thing-height t)) (* 0.07 height) (thing-color t) (node-radius node))))
      (set! hit? #t)))
  (define (under? node) (<= (roof-radius node) (+ feet (knee))))
  (define targets
    (let loop ((ns things) (out '()))
      (cond ((null? ns) out)
            ((and (not (food? (node-thing (car ns)))) (not (memq (thing-kind (node-thing (car ns))) '(block ramp))) (touching? (car ns) spot reach)) (loop (cdr ns) (cons (car ns) out)))
            (else (loop (cdr ns) out)))))
  (scare! spot (+ 15.0 (* 5.0 height)))
  (if (pair? sweep)
      (when (sweep! spot reach (eq? (car sweep) 'launch)) (set! hit? #t))
      (when (claw-living! spot reach) (set! hit? #t)))
  (when (dent-cars! spot reach (* power height)) (set! hit? #t)) ; the next blow can eat what this one flattens
  (when (crush-units! spot reach 1.25 (lambda (u) (* unit-blow power (armor-mult (unit-armored? u)))) 'claw) (set! hit? #t))
  (when (and (rival-standing?) (rival-level?)
             (< (meters-from spot (rival-up rival)) (+ reach (* body-radius (rival-height rival)))))
    (wound-rival! (* power (armor-mult (rival-apex rival))))
    (let ((point (scale (rival-up rival) (+ rival-feet (* 0.5 (rival-height rival))))))
      (gore-coat! gore 'claws 0.65)
      (gore-bleed! gore point (rival-up rival) (forward) (* 1.4 power) (rival-height rival)
                   height rival-feet gore-wall-at now km/rand-range gore-seen?)
      (play-gore-sfx! 'tear))
    (set! hit? #t))
  (for-each (lambda (n) (unless (under? n) (knock! n spot reach 0.0))) targets)
  (unless (or hit? (< (length things) count))
    (for-each (lambda (n) (when (touching? n (frame-up frame) (* 0.15 height)) (knock! n (frame-up frame) (* 0.5 reach) (* 0.6 power height)))) targets))
  (when hit?
    (set! shake 0.15)
    (play-sfx! 'smash smash-sound 0.55 1.0 "[SMASH]"))
  hit?)

;; Hurt units within reach of `spot` and up to `top` body heights above the feet.
(define unit-blow 40.0) ; damage to a unit from a hit of power 1
(define (crush-units! spot reach top damage . opt-cause)
  (crush-units-if! damage
                   (lambda (u d)
                     (and (< (unit-top u) (* top height)) (or (not airborne?) (> (unit-top u) (- (+ (* 0.5 height) (unit-size u)))))
                          (< (* (planet-radius) (sqrt (dot d d))) (+ reach (* 0.5 (unit-size u))))))
                   spot
                   (if (pair? opt-cause) (car opt-cause) 'crush)))
(define (unit-top u) (- (+ (terrain-radius world (unit-up u)) (unit-altitude u height)) feet))
;; Damages every unit that `hit?`, and returns whether there were any. `damage` can depend on the unit.
(define (crush-units-if! damage hit? spot . opt-cause)
  (define bonus (combo-bonus (current-streak)))
  (define cause (if (pair? opt-cause) (car opt-cause) 'crush))
  (define (damage-to u) (* bonus (if (procedure? damage) (damage u) damage)))
  (let loop ((us units) (keep '()) (any? #f))
    (cond ((null? us) (set! units keep) (when any? (count-hit!)) any?)
          ((not (hit? (car us) (add (unit-up (car us)) (scale spot -1.0)))) (loop (cdr us) (cons (car us) keep) any?))
          ((not (unit-hurt! (car us) (damage-to (car us))))
           (let ((u (car us)))
             (if (living-unit? (unit-kind u))
                 (begin
                   (when (eq? cause 'claw) (gore-coat! gore 'claws 0.45))
                   (gore-bleed! gore (unit-point u 0.5) (unit-up u) (forward)
                                (min 1.5 (/ (damage-to u) 20.0)) (unit-size u) height
                                (terrain-radius world (unit-up u)) gore-wall-at now km/rand-range gore-seen?))
                 (when (< (km/rand) (* 0.3 (damage-to u))) (puff! (unit-point u 0.6) (* 0.15 height)))))
           (loop (cdr us) (cons (car us) keep) #t))
          (else (unit-falls! (car us) (unit-point (car us)) cause) (loop (cdr us) keep #t)))))
(define (unit-falls! u point . opt-cause)
  (define cause (if (pair? opt-cause) (car opt-cause) 'crush))
  (tell-mission! 'destroy (unit-kind u))
  (foe-falls! u)
  (if (living-unit? (unit-kind u))
      (let ((up (unit-up u))
            (sz (unit-size u))
            (fl (terrain-radius world (unit-up u)))
            (o (if (eq? 'soldier (unit-kind u)) 6 7)))
        (cond ((eq? cause 'bite)
               (play-gore-sfx! 'crunch))
              ((and (pair? cause) (eq? 'breath (car cause)))
               (gore-breath! gore (cdr cause) point up (forward) sz o (unit-kind u) height fl gore-wall-at now km/rand-range gore-seen?)
               (play-gore-sfx! (if (eq? 'frost (cdr cause)) 'crunch 'splat)))
              ((eq? cause 'claw)
               (gore-claw! gore point up (forward) sz o (unit-kind u) height fl gore-wall-at now km/rand-range gore-seen?)
               (play-gore-sfx! 'tear))
              ((eq? cause 'impact)
               (gore-impact! gore point nowhere up 'ground #f sz o (unit-kind u) height fl now km/rand-range gore-seen?)
               (play-gore-sfx! 'splat))
              (else
               (when (eq? cause 'trample) (gore-coat! gore 'feet 0.85))
               (gore-crush! gore point up (forward) sz o (unit-kind u) height gore-wall-at now km/rand-range gore-seen?)
               (play-gore-sfx! 'crunch))))
      (begin
        (puff! point (max (unit-size u) (* 0.12 height)))
        (play-sfx! 'boom boom-sound 0.4 1.0 "[BOOM]")))
  (cause-trouble! 0.12)
  (feed! (* 0.4 (expt (unit-size u) 3.0)))
  (earn-points! (unit-points (unit-size u) height))
  (when (mech? u)
    (claim-reward! 'mech 1.0)
    (set! shake 0.6)
    (say! "The giant mech falls! You feast on the wreck and grow." 4.0)))
;; Where a unit is, or a point `up` unit lengths above it.
(define (unit-point u . up)
  (scale (unit-up u) (+ (terrain-radius world (unit-up u)) (unit-altitude u height)
                        (if (pair? up) (* (car up) (unit-size u)) 0.0))))

(define (claw-mult) (* (stats-claw-power player-stats) (mastery-bonus prog 'claws) (prog-mult 'melee)))
;; What its arms fight like. With something in its hands, whatever they are.
(define (armed?) (let ((p (held-piece))) (and p (not (eq? 'board (rubble-form p))))))
(define (style) (if (armed?) 'standard (build-claws player-build)))
(define (armor-mult armored?) (if armored? (armor-factor (style)) 1.0))

;; Lands a blow: right, left, tail, smash, or launch.
(define (strike! kind)
  (define spin? (eq? kind 'tail))
  (define power (* (strike-power (style) kind) (if spin? (* (stats-tail-power player-stats) (mastery-bonus prog 'tail) (prog-mult 'tail)) (claw-mult))))
  (record-skill-use! (if spin? 'tail 'claws))
  (let*-values (((ahead-of reach) (if spin? (values 0.0 (spin-reach (style))) (strike-spot (style) kind (foe-gap))))
                ((reach) (* reach (if spin? (stats-tail-reach player-stats) (stats-claw-reach player-stats)))))
    (define spot (if spin? (frame-up frame) (ahead (* ahead-of height))))
    (when (and (memq kind '(smash launch)) (not flight) (not airborne?) (knows? 'eruption)) (erupt!))
    (cond (flight (let ((more (if (and held-rock (not spin?)) (/ (rock-radius held-rock) height) 0.0))) ; what it holds makes a club
                    (smash-rocks! (+ ahead-of more) (+ reach more) (* (if spin? 67.0 73.0) power (+ 1.0 more)))))
          ((eq? kind 'launch)
           (when (hit! spot (* reach height) power 'launch) (freeze!))
           (when (launch-foes! spot (* reach height)) (go-up!)))
          (else
           (let ((hit? (hit! spot (* reach height) power)))
             (when (and hit? (eq? kind 'smash)) (freeze!))
             (when airborne? (hold-up! spot (* reach height) hit?)))))))
;; Its own fire breaks out of the ground on every side.
(define (erupt!)
  (do ((i 0 (+ i 1))) ((= i 8))
    (let* ((a (* i 0.25 pi)) (f (add (scale (frame-ahead frame) (cos a)) (scale (frame-right frame) (sin a)))))
      (emit-flames! (frame-up frame) (- feet (* 0.6 height)) height f (cross f (frame-up frame)) (build-breath player-build) (/ 2.4 (flame-length)) 1.6)))
  (mark-ground! (build-breath player-build) (frame-up frame) (* 1.6 height))
  (hit! (frame-up frame) (* 2.4 height) (* 0.8 (stats-breath-power player-stats) (prog-mult 'breath))))
(define (claw!) (strike! 'right))
(define (tail-spin!) (strike! 'tail))

(define (move-length kind)
  (if (eq? kind 'slam) 60.0 (/ (strike-seconds (style) kind) (stats-swing-speed player-stats))))
(define (move-progress) (min 1.0 (/ move-time (move-length move))))

(define (start-move! kind)
  (when (eq? kind 'slam) (let-go!))
  (set! move kind)
  (set! move-time 0.0)
  (set! landed-hit? #f)
  (set! queued #f)
  (case kind
    ((tail) (play! swing-sound 0.4 0.7))
    ((smash launch) (play! swing-sound 0.45 0.6))
    ((slam)
     (end-dash!)
     (set! rise (min rise (- (jump-speed height (tuned 'slam-speed)))))
     ;; What it was fighting up there comes down with it.
     (for-each (lambda (who) (when (and (foe-aloft? who) (foe-near? who (frame-up frame) (* 1.5 height))) (foe-fling! who (* rise air-rate)))) (foes))
     (play-sfx! 'whoosh whoosh-sound 0.55 0.8 "[WHOOSH]"))
    (else (play! swing-sound 0.3))))

;; Starts the attack that was asked for. (kaiju combat) says which one comes next.
(define (begin-attack!)
  (define button queued)
  (define done (if (> now combo-until) 0 chain))
  (set! queued #f)
  (unless (or (and (eq? button 'light) (if flight (eat-held-rock!) (eat-held!))) (and escaping? (not flight)))
    (let-values (((kind done)
                  (cond (flight (if (eq? button 'heavy) (values 'smash 0) (next-attack (style) button done (knows? 'long-combos))))
                        (wall (values 'slam 0))
                        (airborne? (air-attack button done))
                        ((and (armed?) (eq? button 'heavy)) (values 'tail 0))
                        (else (next-attack (style) button done (knows? 'long-combos))))))
      (set! chain (if (> done 8) 7 done)) ; gliding, one could go on forever
      (start-move! kind))))
;; Slams, throws, and dodges are part of a combo too: what comes next counts them as one more attack.
(define (carry-on!)
  (set! chain (if (> now combo-until) 1 (min 9 (+ chain 1))))
  (set! combo-until (+ now (tuned 'combo-seconds))))

;; Hits on enemies one after the other, however they were made.
(define streak-seconds 2.0)
(define (current-streak) (if (< now streak-until) streak 0))
(define (count-hit!)
  (when (> now (- streak-until streak-seconds -0.15)) ; breath hits all the time
    (set! streak (min 999 (+ 1 (current-streak))))
    (set! streak-until (+ now streak-seconds))))

(define (read-attack-keys!)
  (define light? (or (and (km/mouse-pressed? 0) (not grabbing?)) (km/key-pressed? 102))) ; F
  (define heavy? (or (and (not flight) (km/mouse-pressed? 2)) (km/key-pressed? 121))) ; Y
  ;; Attacks go where the camera points, or at the target.
  (when (or (and (km/mouse-pressed? 0) (not grabbing?)) (km/mouse-pressed? 2) (breathing?)) (set! facing (if target (target-angle) 0.0)))
  (when light? (set! queued 'light))
  (when heavy? (set! queued 'heavy)))

;; 1 to 5 change its arms, at any time.
(define (read-style-keys!)
  (let loop ((ids fighting-styles) (key 49))
    (when (pair? ids)
      (when (km/key-pressed? key) (take-arms! (car ids)))
      (loop (cdr ids) (+ key 1)))))
(define (take-arms! id)
  (cond ((eq? id (build-claws player-build)) #f)
        ((not (known-arms? id)) (say-lesson! id))
        (else (set-player-build! (build-with-part player-build 'claws id))
              (puff! (body-point) (* 0.3 height))
              (play-sfx! 'chime chime-sound 0.25 1.6 (string-append "[" (style-label id) "]")))))

(define (update-attacks! dt)
  (define burn? (breathing?))
  (read-attack-keys!)
  (unless flight (read-style-keys!) (unless sewer? (read-roar-key!)))
  (when (and (km/key-pressed? 101) (not (knows? 'breath))) (say-lesson! 'breath)) ; E
  (when move
    (set! move-time (+ move-time dt))
    (when (and (not landed-hit?) (not (eq? move 'slam)) (> (move-progress) 0.35))
      (set! landed-hit? #t)
      (if (armed?) (swing-held! (held-piece)) (strike! move)))
    (when (and move (>= (move-progress) 1.0))
      (set! combo-until (+ now (tuned 'combo-seconds)))
      (set! move #f)))
  (when (and queued (not move)) (begin-attack!))
  (set! fire (gauge-step-scaled fire burn? dt (if endless-breath? 0.0 (stats-breath-drain player-stats)) (stats-breath-refill player-stats)))
  (if (gauge-burning? fire)
      (begin
        (when (<= now combo-until) (set! combo-until (+ now (tuned 'combo-seconds)))) ; a combo waits for it
        (breathe! dt))
      (set! breath-latched? #f)) ; out of breath, so let it refill
  (set! flames (let loop ((fs flames) (out '()))
                 (cond ((null? fs) out)
                       ((> (- now (vector-ref (car fs) 2)) flame-seconds) (loop (cdr fs) out))
                       (else (loop (cdr fs) (cons (car fs) out)))))))

;; -- Enemies, whatever they are: units and the rival -------------------------------------------
(define (foes) (append (if (rival-standing?) (list rival) '()) units))
(define (foe-lift who) (if (unit? who) (unit-altitude who height) (rival-lift who)))
(define (foe-aloft? who) (if (unit? who) (unit-aloft? who) (rival-aloft? who)))
(define (foe-fling who) (if (unit? who) (unit-fling who) (rival-fling who)))
(define (foe-fling! who speed) (if (unit? who) (unit-fling-set! who speed) (rival-fling-set! who speed)))
(define (foe-near? who spot reach) (< (meters-from spot (foe-up who)) (+ reach (* (if (unit? who) 0.5 body-radius) (foe-height who)))))
(define (foe-middle who) (if (unit? who) (unit-point who 0.3) (scale (rival-up rival) (+ rival-feet (* 0.5 (rival-height rival))))))
;; Is the rival neither over its head nor under its feet?
(define (rival-level?) (< (- height) (- (altitude) (rival-lift rival)) (rival-height rival)))
;; Body heights to the nearest enemy in front, or #f.
(define (foe-gap)
  (define fwd (forward))
  (let loop ((fs (if flight '() (foes))) (best #f))
    (if (null? fs) best
        (let* ((d (minus (foe-up (car fs)) (frame-up frame))) (far (length-of d)) (gap (/ (* far (planet-radius)) height)))
          (loop (cdr fs) (if (and (> (dot d fwd) (* 0.8 far)) (or (not best) (< gap best))) gap best))))))

;; Knocks every enemy it can within `reach` of `spot` into the air, and returns whether any went up.
(define (launch-foes! spot reach)
  (let loop ((fs (foes)) (any? #f))
    (if (null? fs) any?
        (loop (cdr fs) (or (and (foe-near? (car fs) spot reach) (if (unit? (car fs)) (unit-toss! (car fs) height) (rival-toss! (car fs) height))) any?)))))
;; U: throws every enemy nearby up, and shells away. Fists and feet can still reach what lands.
(define (read-roar-key!)
  (when (km/key-pressed? 117)
    (cond ((not (knows? 'roar)) (say-lesson! 'roar))
          ((>= now next-roar)
           (set! next-roar (+ now 8.0))
           (set! shells '())
           (launch-foes! (frame-up frame) (* 9.0 height))
           (sweep! (frame-up frame) (* 4.5 height) #t)
           (set! shake 0.7)
           (freeze!)
           (puff! (body-point) (* 3.0 height))
           (play-sfx! 'roar roar-sound 1.0 0.8 "[ROAR]")))))
;; Up into the air along with what it launched, or because it was launched itself.
(define (go-up!)
  (let-go!)
  (end-dash!)
  (set! airborne? #t)
  (set! perched? #f)
  (set! left-edge-at #f)
  (set! charge 0.0)
  (set! asked #f)
  (set! air-hits 0)
  (set! hard-left 0.0)
  (set! roll-left 0.0)
  (set! rise (leap-speed feet height))
  (set! air-rate (air-rate-for feet rise feet (tuned 'launch-seconds))))
;; Hitting something in midair keeps both where they are for a moment, but not for good.
(define (hold-up! spot reach hit?)
  (when (and hit? (not escaping?) (< air-hits (tuned 'air-hits)))
    (set! air-hits (+ air-hits 1))
    (for-each (lambda (who)
                (when (and (foe-aloft? who) (foe-near? who spot reach) (< (abs (- (foe-lift who) (altitude))) (* 1.5 height)))
                  (foe-fling! who (juggle-speed (foe-lift who) (altitude) height))))
              (foes))
    (set! rise (max rise (hold-speed air-rate feet)))))

;; -- Locking on. The camera turns with the target, and so does the kaiju, whichever way it runs.
(define (lock-reach) (+ 40.0 (* 12.0 height)))
;; The nearest enemy, with those off to the side or behind counting as further away.
(define (pick-target)
  (let loop ((fs (foes)) (best #f) (best-score (* 3.0 (lock-reach))))
    (if (null? fs) best
        (let* ((d (minus (foe-up (car fs)) (frame-up frame))) (far (length-of d)) (meters (* far (planet-radius)))
               (score (* meters (- 2.0 (if (> far 0.0) (/ (dot d (frame-ahead frame)) far) 1.0)))))
          (if (and (< meters (lock-reach)) (< score best-score)) (loop (cdr fs) (car fs) score) (loop (cdr fs) best best-score))))))
(define (read-lock-key!)
  (when (or (km/mouse-pressed? 1) (and (not wall) (km/key-pressed? 122))) ; Z
    (set! target (if target #f (pick-target)))
    (if target (play! swing-sound 0.25 1.8))))
;; Which way the target is, clockwise from where the camera points.
(define (target-angle)
  (let ((d (minus (foe-up target) (frame-up frame)))) (atan (dot d (frame-right frame)) (dot d (frame-ahead frame)))))
(define (update-lock! dt)
  (cond ((not target) #f)
        (flight (set! target #f))
        ;; Once it falls or gets away, the next one takes its place.
        ((not (and (foe-alive? target) (< (meters-from (foe-up target) (frame-up frame)) (* 1.5 (lock-reach))))) (set! target (pick-target)))
        ;; Right on top of it, the way there means nothing.
        ((or wall (< (meters-from (foe-up target) (frame-up frame)) (* 0.05 height))) #f)
        (else
         (turn-view! (* (target-angle) (- 1.0 (exp (* -8.0 dt)))))
         (unless (or (> dash-left 0.0) (> roll-left 0.0)) (set! facing (turn-toward facing (target-angle) (by-size 'turning) dt))))))

;; Kaiju-relative directions: forward, and to its right.
(define (forward) (add (scale (frame-ahead frame) (cos facing)) (scale (frame-right frame) (sin facing))))
(define (rightward) (add (scale (frame-right frame) (cos facing)) (scale (frame-ahead frame) (- (sin facing)))))

(define flame-seconds 0.7)
;; Adds a moment's worth of flames from a kaiju of height `h` that faces `f`.
;; `mults` are the length and width multipliers of the cone it hits, 1.0 if left out.
(define (emit-flames! up feet h f r kind . mults)
  (apply spray-flames! (add (scale up (+ feet (* 0.76 h))) (scale f (* 0.66 h))) nowhere up h f r kind mults))
;; The same from a point, by something that moves at `drift`.
(define (spray-flames! mouth drift up h f r kind . mults)
  (define len-m (if (pair? mults) (car mults) 1.0))
  (define wid-m (if (pair? mults) (cadr mults) 1.0))
  (define (jitter) (km/rand-range -1.0 1.0))
  (when (>= now next-fire-sound)
    (set! next-fire-sound (+ now 0.16))
    (play-sfx! kind (breath-sound-for kind) 0.4 1.0 (breath-subtitle-for kind)))
  ;; Each flame is #(start velocity born kaiju-height kind), in meters.
  (let ((speed (/ (* (- (* (flame-length) len-m) 0.5) h) flame-seconds)))
    (do ((i 0 (+ i 1))) ((= i 3))
      (set! flames
            (cons (vector mouth
                          (add (add drift (scale f (* speed (+ 0.95 (* 0.12 (jitter))))))
                               (add (scale r (* 0.22 wid-m speed (jitter)))
                                    (scale up (* speed (+ (if flight 0.0 -0.3) (* (if flight 0.2 0.08) (jitter)))))))
                          (- now (* i 0.005)) h kind)
                  flames)))))

(define (breathe! dt)
  (define f (forward))
  (define r (rightward))
  (set! breath-use-acc (+ breath-use-acc dt))
  (let loop ()
    (when (>= breath-use-acc 0.8)
      (set! breath-use-acc (- breath-use-acc 0.8))
      (record-skill-use! 'breath)
      (loop)))
  (let ((spray! (lambda (mouth drift) (spray-flames! mouth drift (frame-up frame) height f r (build-breath player-build) (breath-long) (breath-wide)))))
    (if flight
        (begin (spray! (add (body-point) (scale f (* 0.6 height))) (flight-velocity flight)) (burn-rocks! dt))
        (begin (spray! (add (scale (frame-up frame) (+ feet (* 0.76 height))) (scale f (* 0.66 height))) nowhere) (burn-land! f r dt)))))
;; How far its fire goes and how wide, next to the usual.
(define (breath-long) (* (stats-breath-length player-stats) (if (knows? 'firestorm) 1.5 1.0)))
(define (breath-wide) (* (stats-breath-width player-stats) (if (knows? 'firestorm) 1.4 1.0)))
(define (burn-land! f r dt)
  (define len-m (breath-long))
  (define wid-m (breath-wide))
  (define pow-m (* (stats-breath-power player-stats) (mastery-bonus prog 'breath) (prog-mult 'breath)))
  (define nutr (if (prog-flag? 'breath-scorch)
                   (min 1.0 (* (stats-breath-nutrition player-stats) 1.35))
                   (stats-breath-nutrition player-stats)))
  (when (< (altitude) height)
    (scorch! (build-breath player-build) frame (sin facing) (cos facing) height len-m dt))
  (when (and (rival-standing?) (< (- (* 2.0 height)) (- (altitude) (rival-lift rival)) (rival-height rival)))
    (let ((d (add (rival-up rival) (scale (frame-up frame) -1.0))) (k (/ (planet-radius) height)))
      (when (in-flames-scaled? (* k (dot d r)) (* k (dot d f)) (/ (* body-radius (rival-height rival)) height) len-m wid-m)
        (wound-rival! (* 0.8 pow-m dt))
        (when (< (km/rand) (* 12.0 dt))
          (gore-bleed! gore (scale (rival-up rival) (+ rival-feet (* 0.5 (rival-height rival))))
                       (rival-up rival) f 0.45 (rival-height rival) height rival-feet
                       gore-wall-at now km/rand-range gore-seen?))
        (keep-up! rival)
        (when (or (stats-frost-slow? player-stats) (knows? 'deep-chill)) (set! rival-slow-until (+ now 2.5))))))
  (for-each
   (lambda (node)
     (let* ((t (node-thing node)) (k (/ (planet-radius) height))
            (d (add (node-center node) (scale (frame-up frame) -1.0))))
       (when (and (> (roof-radius node) (- feet (* 0.5 height)))
                  (< (- feet (node-radius node)) (* 2.0 height))
                  (in-flames-scaled? (* k (dot d r)) (* k (dot d f)) (/ (collision-radius node) height) len-m wid-m))
         (strike-dummy! node (* 0.8 pow-m dt))
         (if (breakable? node)
             (for-each (lambda (k)
                         (smash! node (ahead (* k len-m (flame-length) height)) (* (+ 0.12 (* 0.3 k)) wid-m height) feet (+ feet (* 1.1 height)) (* 0.8 pow-m height dt)))
                       '(0.3 0.55 0.8))
             (lower! node (- (thing-height t) (* dt pow-m (max (* 0.9 height) (* 2.5 (thing-full-height t)))))))
         (when (< (km/rand) 0.15) (puff! (thing-point node (max 0.0 (thing-height t))) (collision-radius node)))
         ;; Burned food still feeds, but not as well (acid preserves more).
         (when (and (not (thing-eaten? t)) (< (thing-height t) (* 0.15 (min height (thing-full-height t)))))
           (swallow! node nutr (cons 'breath (build-breath player-build)))))))
   things)
  (set! things (remove-eaten things))
  (burn-crowd! (frame-up frame) height f r (build-breath player-build) (* dt pow-m) nutr len-m wid-m #t)
  (crush-units-if!
   (* unit-blow 0.8 pow-m dt)
   (lambda (u d)
     (let ((k (/ (planet-radius) height)))
       (and (< (unit-top u) (* 2.0 height))
            (in-flames-scaled? (* k (dot d r)) (* k (dot d f)) (/ (* 0.7 (unit-size u)) height) len-m wid-m)
            (begin (keep-up! u) #t))))
   (frame-up frame)
   (cons 'breath (build-breath player-build))))
;; Its breath carries whoever is in the air already.
(define (keep-up! who) (when (foe-aloft? who) (foe-fling! who (max 0.0 (foe-fling who)))))

;; -- Breaking buildings ------------------------------------------------------------------------
;; A hit's force is in meters: a claw's power times the kaiju's height. So walls that take a man-sized kaiju
;; a whole combo are nothing to a giant.

(define (breakable? node) (and (node-breakable? node) (not (food? (node-thing node)))))
(define (town-of node) (vector-ref (node-plot node) 0))
(define (rubble-node? node) (eq? 'rubble (thing-kind (node-thing node))))
(define (loose? node) (not (exact-integer? (node-level node)))) ; made by `stand-thing`, so in no cell of the world
(define (cell-point node w n)
  (scale (town-direction (town-of node) (cell-x w n) (cell-y w n)) (+ (node-radius node) (* 0.5 (+ (cell-low w n) (cell-high w n))))))
(define (pick-some xs n) ; at even steps
  (let* ((step (max 1 (quotient (length xs) (max 1 n)))))
    (let loop ((xs xs) (i 0) (n n) (out '()))
      (cond ((or (null? xs) (= n 0)) out) ((= 0 (modulo i step)) (loop (cdr xs) (+ i 1) (- n 1) (cons (car xs) out))) (else (loop (cdr xs) (+ i 1) n out))))))

;; Hits what stands of a building within `reach` meters of `spot`, from `low` to `high` meters from the
;; planet's center. Returns whether anything was there.
(define (smash! node spot reach low high force)
  (let-values (((x y) (town-spot (town-of node) spot)))
    (let* ((w (node-wreck! node)) (foot (node-radius node)) (struck (wreck-near w x y reach (- low foot) (- high foot))))
      (when (pair? struck)
        (let ((broken (wreck-hit! w struck force (tuned 'wall-strength)))) (when (pair? broken) (cells-gone! node broken x y))))
      (pair? struck))))

;; After `cells` of a building broke, by a blow from (x y) on the plan. What they held up comes down.
(define (cells-gone! node cells x y)
  (let ((w (node-wreck node)))
    (for-each (lambda (n)
                (puff! (cell-point node w n) (max (* 0.3 height) (* 0.7 (- (cell-high w n) (cell-low w n)))))
                (debris! 5 (cell-point node w n) (* 0.08 (max height (- (cell-high w n) (cell-low w n)))) (thing-color (node-thing node)) (node-radius node)))
              (pick-some cells 4))
    (scatter! node w cells (min 3 (length cells)) 0.08)
    (break-off! node w cells)
    (raid! node (inexact (length cells)))
    (let ((lean (wreck-lean w))) (when lean (come-down! node w lean x y)))
    (let ((loose (wreck-loose w)))
      (when (pair? loose) (wreck-break! w loose) (crumble! node w loose)))
    (node-broke! node now)
    (when (< (wreck-share w) 0.5) (ruin! node))
    (set! shaken? #t)
    (cause-trouble! 0.03)
    (thing-changed! node)))

;; Everything above the break falls toward the gap, or away from the blow if there is no gap to speak of.
;; What is too squat to fall over, or one too many, crumbles where it stands.
(define (come-down! node w lean x y)
  (let* ((top (wreck-above w (lean-floor lean))) (b (lot-box (plot-lot node))) (length-of-2 (lambda (x y) (max 1e-6 (sqrt (+ (* x x) (* y y))))))
         (gap? (> (length-of-2 (lean-east lean) (lean-north lean)) 0.08))
         (dx (if gap? (* (lean-east lean) (- (box-x1 b) (box-x0 b))) (- (* 0.5 (+ (box-x0 b) (box-x1 b))) x)))
         (dy (if gap? (* (lean-north lean) (- (box-y1 b) (box-y0 b))) (- (* 0.5 (+ (box-y0 b) (box-y1 b))) y)))
         (far (length-of-2 dx dy)) (f (make-fall (wreck-only w top) (if (> far 0.01) (/ dx far) 1.0) (/ dy far) now)))
    (wreck-break! w top)
    (cause-trouble! 0.2)
    (if (and (< (length falls) max-falls) (> (fall-tall f) (* 0.6 (fall-deep f))))
        (begin
          (set! falls (cons (vector f node (fall-targets f node)) falls))
          (play-sfx! 'smash smash-sound 0.8 0.6 "[GROAN]"))
        (crumble! node w top))))
(define (crumble! node w cells)
  (for-each (lambda (n) (puff! (cell-point node w n) (* 0.5 (node-size node)))) (pick-some cells 5))
  (scatter! node w cells (min 12 (length cells)) 0.3)
  (play-sfx! 'boom boom-sound 0.6 0.7 "[CRUMBLE]"))

;; Throws out `count` pieces that make up `share` of what broke.
(define (scatter! node w cells count share)
  (let* ((town (town-of node)) (b (lot-box (plot-lot node))) (mx (* 0.5 (+ (box-x0 b) (box-x1 b)))) (my (* 0.5 (+ (box-y0 b) (box-y1 b))))
         (size (clamp (expt (/ (* share (wreck-volume w cells)) count) (/ 1.0 3.0)) 0.3 9.0)) (up (node-center node))
         (around (town-things world up up (+ (* 0.5 (node-size node)) 12.0 (* 4.0 size)) #f #f)))
    (set! rubble
      (add-pieces rubble
        (map (lambda (n)
               (let* ((x (- (cell-x w n) mx)) (y (- (cell-y w n) my)) (far (max 1.0 (sqrt (+ (* x x) (* y y)))))
                      (out (* (km/rand-range 0.8 2.2) (sqrt (* 2.0 size)))) (east (+ (/ x far) (km/rand-range -0.4 0.4))) (north (+ (/ y far) (km/rand-range -0.4 0.4))))
                 ;; It starts just outside, where there is room for it.
                 (new-piece (add (cell-point node w n) (plan-way town (* east (+ 1.0 size)) (* north (+ 1.0 size))))
                            (add (plan-way town (* out east) (* out north)) (scale up (* 0.8 out)))
                            size (thing-color (node-thing node)) around (cell-high w n))))
             (pick-some cells count))))))
;; Now and then a door comes out whole from the ground floor, or a flat slab from a bigger hole. Both make a shield.
(define (break-off! node w cells)
  (define (flat! kind n wide long tall color)
    (let* ((town (town-of node)) (b (lot-box (plot-lot node))) (up (node-center node))
           (out (normalize (plan-way town (+ 0.01 (- (cell-x w n) (* 0.5 (+ (box-x0 b) (box-x1 b))))) (- (cell-y w n) (* 0.5 (+ (box-y0 b) (box-y1 b)))))))) ; away from the middle
      (set! rubble (add-pieces rubble (list (make-piece kind #f (add (cell-point node w n) (scale out (+ 1.0 long))) (scale (add out up) 2.0) wide long tall color
                                                        (km/rand-range 0.0 pi) (town-things world up up (+ (* 0.5 (node-size node)) 12.0) #f #f) 1.0 now))))))
  (let ((street (filter-list (lambda (n) (= 0.0 (cell-low w n))) cells)))
    (when (and (pair? street) (< (km/rand) 0.4)) (flat! 'door (car street) 1.1 2.2 0.1 '#(126 84 56))))
  (when (and (>= (length cells) 4) (< (km/rand) 0.35))
    (let ((k (km/rand-range 0.8 1.6))) (flat! 'slab (car cells) (* 3.0 k) (* 4.0 k) (* 0.4 k) (thing-color (node-thing node))))))
(define (plan-way town east north) (add (scale (town-east town) east) (scale (town-north town) north)))
(define (new-piece point velocity size color around drop)
  (make-rubble point velocity (* size (km/rand-range 0.8 1.4)) (* size (km/rand-range 0.35 0.9)) color (km/rand-range 0.0 pi) around (max 1.0 (/ (sqrt (max 1.0 drop)) 4.0)) now))

;; -- Towers coming down
;; What stands in the way of one, each with the moment it is hit.
(define (fall-targets f node)
  (let* ((town (town-of node)) (reach (+ (fall-half f) 2.0))
         (far (town-direction town (+ (fall-x f) (* (fall-tall f) (fall-east f))) (+ (fall-y f) (* (fall-tall f) (fall-north f))))))
    (let loop ((ns (town-things world (node-center node) far reach #t #f)) (out '()))
      (if (null? ns) out
          (let* ((n (car ns)) (b (lot-box (plot-lot n))) (mx (* 0.5 (+ (box-x0 b) (box-x1 b)))) (my (* 0.5 (+ (box-y0 b) (box-y1 b)))))
            (loop (cdr ns)
                  (cond ((or (eq? n node) (not (node-standing? n)) (eq? town (lot-owner (plot-lot n)))) out)
                        ((node-breakable? n)
                         (cons (cons (fall-meets-at f (max (box-x0 b) (min (box-x1 b) (fall-x f))) (max (box-y0 b) (min (box-y1 b) (fall-y f))) (thing-height (node-thing n))) n) out))
                        ((fall-covers? f mx my 0.0) (cons (cons (fall-meets-at f mx my (thing-height (node-thing n))) n) out))
                        (else out))))))))
(define (fall-hits! f n)
  (when (node-standing? n)
    (if (node-breakable? n)
        (let* ((w (node-wreck! n)) (cells (fall-strikes f w)))
          (when (pair? cells)
            (wreck-break! w cells)
            (cells-gone! n cells (fall-x f) (fall-y f))))
        (flatten! n))))
(define (flatten! n)
  (let ((t (node-thing n)))
    (ruin! n)
    (if (living-thing? (thing-kind t))
        (begin
          (gore-crush! gore (thing-point n 0.0) (node-center n) (forward)
                       (max (thing-full-height t) (thing-width t)) 8 (thing-kind t)
                       height gore-wall-at now km/rand-range gore-seen?)
          (play-gore-sfx! 'crunch))
        (begin
          (puff! (thing-point n 0.0) (collision-radius n))
          (debris! 3 (thing-point n (* 0.5 (thing-height t))) (* 0.3 (collision-radius n)) (thing-color t) (node-radius n))))
    (node-eat! n now)
    (thing-changed! n)))
;; It lies flat, and breaks up. That hurts whoever is under it.
(define (fall-lands! f node)
  (let* ((town (town-of node)) (w (fall-wreck f)) (count 20) (size (min 9.0 (expt (/ (* 0.1 (wreck-volume w (wreck-cells w (lambda (i j k) #t)))) count) (/ 1.0 3.0))))
         (at (lambda (s side) (town-direction town (+ (fall-x f) (* s (fall-east f)) (* (- side) (fall-north f))) (+ (fall-y f) (* s (fall-north f)) (* side (fall-east f))))))
         (end (at (fall-tall f) 0.0)) (around (town-things world (at 0.0 0.0) end (+ (fall-half f) 6.0) #f #f)) (standing (filter-list node-standing? around))
         (under? (lambda (up margin) (let-values (((x y) (town-spot town up))) (fall-covers? f x y margin))))
         (new (let loop ((i 0) (out '()))
                (if (= i count) out
                    (let* ((up (at (* (fall-tall f) (/ (+ i 0.5) count)) (* 0.7 (fall-half f) (km/rand-range -1.0 1.0))))
                           (floor (floor-radius world standing up 1e30 0.0 (lambda (t) #t))) (out-speed (sqrt (* 4.0 size))))
                      (puff! (scale up floor) (* 0.9 (+ (fall-half f) size)))
                      (loop (+ i 1) (cons (new-piece (scale up (+ floor (* 0.5 (fall-deep f)))) (add (plan-way town (* out-speed (km/rand-range -0.6 1.0) (fall-east f)) (* out-speed (km/rand-range -0.6 1.0) (fall-north f))) (scale up (* 0.5 out-speed)))
                                                     size (thing-color (node-thing node)) around 1.0) out)))))))
    (set! rubble (add-pieces rubble new))
    (debris! 24 (scale (at (* 0.5 (fall-tall f)) 0.0) (+ (node-radius node) (* 0.5 (fall-deep f)))) (* 0.4 size) (thing-color (node-thing node)) (node-radius node))
    (set! shake (max shake (clamp (/ (* 3.0 (fall-tall f)) (max 1.0 (distance-from (at (* 0.5 (fall-tall f)) 0.0) node) (meters-from (frame-up frame) (at (* 0.5 (fall-tall f)) 0.0)))) 0.1 0.6)))
    (play-sfx! 'boom boom-sound 0.9 0.5 "[CRASH]")
    (crush-units-if! (* unit-blow (max 1.0 (/ (fall-deep f) 4.0))) (lambda (u d) (under? (unit-up u) (* 0.5 (unit-size u)))) (frame-up frame) 'crush)
    (when (and crowd (eq? town crowd-town))
      (let ((way (plan-way town (fall-east f) (fall-north f)))
            (crushed? #f))
        (for-each (lambda (p)
                    (when (fall-covers? f (person-x p) (person-y p) 0.5)
                      (set! crushed? #t)
                      (crush-person-by-object! p way)))
                  (crowd-people crowd))
        (when crushed? (play-gore-sfx! 'crunch)))
      (for-each (lambda (c) (when (fall-covers? f (car-x c) (car-y c) (* 0.5 (car-wide c))) (crowd-remove! crowd c))) (crowd-cars crowd))
      (scare! end (fall-tall f)))
    (when (and (rival-standing?) (under? (rival-up rival) 0.0))
      (wound-rival! (clamp (/ (fall-deep f) height) 0.1 2.0))
      (gore-bleed! gore (scale (rival-up rival) (+ rival-feet (* 0.5 (rival-height rival))))
                   (rival-up rival) (plan-way town (fall-east f) (fall-north f))
                   1.2 (rival-height rival) height rival-feet gore-wall-at now km/rand-range gore-seen?))
    ;; Small ones bounce off, and so does what falls past someone on a roof.
    (when (and (under? (frame-up frame) 0.0) (< (altitude) (fall-deep f)) (> (fall-deep f) (* 0.4 height))) (hurt! 18.0))))
(define (step-falls!)
  (for-each
   (lambda (entry)
     (let* ((f (vector-ref entry 0)) (over? (fall-over? f now)))
       (let loop ((ts (vector-ref entry 2)) (left '()))
         (cond ((null? ts) (vector-set! entry 2 left))
               ((or over? (>= now (caar ts))) (fall-hits! f (cdar ts)) (loop (cdr ts) left))
               (else (loop (cdr ts) (cons (car ts) left)))))
       (when over? (fall-lands! f (vector-ref entry 1)))))
   falls)
  (set! falls (filter-list (lambda (entry) (not (fall-over? (vector-ref entry 0) now))) falls)))

;; -- Loose pieces
(define (rubble-nodes) (let loop ((ps rubble) (out '())) (if (null? ps) out (loop (cdr ps) (if (rubble-node (car ps)) (cons (rubble-node (car ps)) out) out)))))
(define (rubble-up p) (normalize (rubble-point p)))
;; What a piece could land on or hit is a list, or for a long throw a strip: that list cut up by how far along the
;; throw things are, so each step of the way looks at only a few. #(start way bucket-length buckets)
(define strip-length 48)
(define (make-strip nodes up way range margin)
  (let ((buckets (make-vector strip-length '())) (wide (/ range strip-length)))
    (for-each (lambda (n)
                (let* ((d (* (planet-radius) (dot way (node-center n)))) (reach (+ margin (node-size n))) (last (- strip-length 1)))
                  (do ((i (exact (floor (clamp (/ (- d reach) wide) 0.0 last))) (+ i 1)) (end (floor (clamp (/ (+ d reach) wide) 0.0 last)))) ((> i end))
                    (vector-set! buckets i (cons n (vector-ref buckets i))))))
              nodes)
    (vector up way wide buckets)))
(define (around-near around up)
  (if (vector? around)
      (vector-ref (vector-ref around 3) (exact (floor (clamp (/ (* (planet-radius) (dot (vector-ref around 1) up)) (vector-ref around 2)) 0.0 (- strip-length 1)))))
      around))
;; How far from the planet's center it would come to rest at `up`, falling from `from`.
(define (rubble-floor p)
  (lambda (up from) (piece-floor p up from (- from (max 2.0 (* 2.0 (rubble-heft p)) (* 0.06 (rubble-rate p) (length-of (rubble-velocity p))))) (rubble-around p))))
;; Only what reaches up to `low` counts.
(define (piece-floor p up from low around)
  (let* ((r (planet-radius)) (size (rubble-long p))
         ;; Asked for every piece in the air each frame, so this first drops what is clearly too far.
         (near? (lambda (n) (and (> (roof-radius n) low) (< (* 2.0 r r (- 1.0 (dot up (node-center n)))) (square (+ (node-size n) (* 2.0 size)))) (touching? n up size) (node-standing? n)))))
    (floor-radius world (append (filter-list (lambda (n) (and (not (eq? n (rubble-node p))) (near? n))) (rubble-nodes)) (filter-list near? (around-near around up)))
                  up (+ from 0.2) (* 0.25 (rubble-wide p)) (lambda (t) #t))))
(define (level-frame up) (make-frame up (if (< (abs (vector-ref up 1)) 0.9) #(0.0 1.0 0.0) #(1.0 0.0 0.0))))
(define (rubble-frame p) (frame-turn (level-frame (rubble-up p)) (rubble-turn p)))
(define (turn-along! p way) ; its longest side
  (let ((fr (level-frame (rubble-up p)))) (rubble-turn-set! p (atan (dot way (frame-right fr)) (dot way (frame-ahead fr))))))
(define (settle-piece! p)
  (let* ((up (rubble-up p)) (fr (rubble-frame p)) (k (/ 1.0 (planet-radius))))
    (rubble-node-set! p (stand-thing world (lambda (x y) (normalize (add up (add (scale (frame-right fr) (* k x)) (scale (frame-ahead fr) (* k y))))))
                                    0.0 0.0 (rubble-wide p) (rubble-long p) (make-thing-of (if (eq? 'rubble (rubble-kind p)) 'rubble 'junk) (rubble-tall p) (rubble-color p)) (length-of (rubble-point p))))))
(define (update-rubble! dt)
  (step-falls!)
  (when (and shaken? (null? falls))
    (set! shaken? #f)
    (for-each (lambda (p) (when (and (rubble-resting? p) (> (length-of (rubble-point p)) (+ 0.1 ((rubble-floor p) (rubble-up p) (length-of (rubble-point p)))))) (rubble-drop! p))) rubble))
  (for-each
   (lambda (p)
     (when (rubble-flying? p) (fly-piece! p dt))
     (when (rubble-held? p)
       (if (or down-until flight (not (liftable? p height))) (rubble-drop! p)
           (begin
             (hold-piece! p)
             (when (and (riding?) (not airborne?) (> pace-share 0.1))
               (when (< (km/rand) (* 8.0 dt)) (debris! 2 (rubble-point p) (* 0.03 height) spark-color feet))
               (wear-piece! p (* 0.02 pace-share dt (tuned 'wear))))))))
   rubble)
  ;; What was eaten is gone, and so is what has lain around for a while and nobody is looking at.
  (set! rubble (filter-list (lambda (p) (not (and (rubble-node p) (or (thing-eaten? (node-thing (rubble-node p))) (and (> (- now (rubble-born p)) 300.0) (unseen? (rubble-node p)))))))
                            rubble))
  (rebuild-some! world now 20 unseen? thing-changed!))
;; Could it change without the player noticing?
(define (unseen? node)
  (let ((p (thing-point node 0.0)))
    (and (> (distance-to node) (+ (* 2.0 height) (collision-radius node)))
         (or (not cam) (not (on-screen? p (max (thing-full-height (node-thing node)) (node-size node))))
             (and haze-reach (> (length-of (minus p (camera-eye cam))) (+ haze-reach (node-size node))))))))

;; -- Grabbing, carrying, and throwing ----------------------------------------------------------
;; (kaiju grab) has the rules. Whatever is picked up becomes a loose piece, so it all flies, lands, and lies around the
;; same way. T picks up the nearest thing in front of the kaiju, and throws it where the camera points.

(define (held-piece) (let loop ((ps rubble)) (and (pair? ps) (if (rubble-held? (car ps)) (car ps) (loop (cdr ps))))))
(define (riding?) (let ((p (held-piece))) (and p (eq? 'board (rubble-form p)))))
(define (piece-use p) (use-of (rubble-kind p) (rubble-wide p) (rubble-long p) (rubble-tall p)))
(define (alive-in-hand? p) (memq (rubble-kind p) '(person cow beast)))
(define (discard! p) (set! rubble (filter-list (lambda (q) (not (eq? p q))) rubble)))

;; Where it is in body heights: see `held-at`.
(define (held-place p)
  (let ((k (/ 1.0 body-h))) (held-at (piece-use p) (alive-in-hand? p) (* k (rubble-wide p)) (* k (rubble-long p)) (* k (rubble-tall p)) move (if move (move-progress) 0.0))))
(define board-thin 0.25) ; how flat a bus gets underfoot
;; The middle of its underside, and the ways its width, its thin side, and its length point, in the hands of a kaiju in this pose.
(define (held-axes b p)
  (define at (pose-space b))
  (if (eq? 'board (rubble-form p))
      (let* ((up (frame-up (pose-frame b))) (o (at 0.0 0.0 0.5)) (along (minus (at 0.0 1.0 0.5) o)) (along (level-out along up)))
        (values (minus (pose-spot b) (scale up (* board-thin (rubble-tall p)))) (cross along up) up along))
      (let* ((place (held-place p)) (point (lambda (v) (at (vector-ref v 0) (vector-ref v 1) (- (vector-ref v 2) (pose-crouch b))))) (middle (point (vector-ref place 0)))
             (way (lambda (v) (normalize (minus (point (add (vector-ref place 0) (scale v 0.2))) middle)))) (along (way (vector-ref place 1))) (up (way (vector-ref place 2))))
        (values (minus middle (scale up (* 0.5 (rubble-tall p)))) (normalize (cross along up)) up along))))
(define (hold-piece! p) (let-values (((foot right up along) (held-axes (my-pose) p))) (rubble-move! p foot)))
;; Its (right . left) hands, or #f if they are free.
(define (hands-on)
  (let ((p (held-piece)) (m (gore-morsel gore)))
    (cond
      (held-rock (let ((x (min 0.3 (/ (rock-radius held-rock) height)))) (cons (vector x 0.55 0.75) (vector (- x) 0.55 0.75))))
      (m (cdr (morsel-pose-place m (morsel-progress m now))))
      (p (case (rubble-form p)
           ((board) #f)
           ((fists) (let ((punch (lambda (mine) (if (memq move (list mine 'tail)) (* 0.5 (sin (* pi (move-progress)))) 0.0)))) (cons (vector 0.27 (+ 0.45 (punch 'right)) 0.5) (vector -0.27 (+ 0.45 (punch 'left)) 0.5))))
           (else (let ((place (held-place p))) (cons (vector-ref place 3) (vector-ref place 4))))))
      (else #f))))

(define reach-seconds 0.25)
(define (read-grab-keys!)
  (when (km/key-pressed? 104) (wield!)) ; H
  (cond ((km/key-pressed? 116) (lift-or-throw!)) ; T
        ((> reaching-until now) (when (take-hold! #f) (set! reaching-until -100.0)))))
(define (lift-or-throw!)
  (let ((p (held-piece)))
    (cond (p (throw-piece! p)) ((not (take-hold! #t)) (set! reaching-until (+ now reach-seconds))))))
(define (take-hold! tell?) (if (rival-edible?) (begin (finish-rival!) #t) (grab! tell?)))
;; A rival that can hardly stand can be eaten alive.
(define (rival-edible?)
  (and (rival-standing?) (weak-rival? (rival-health rival)) (rival-level?) (< (meters-from (frame-up frame) (rival-up rival)) (* 0.6 (+ height (rival-height rival))))))
(define (finish-rival!)
  (wound-rival! 1e6)
  (devour-rival!))

;; Takes the nearest thing it can lift, or something bigger a little further off, or a giant would only ever get sheds.
;; If there is none, and `tell?`, says how big the kaiju would have to be for what is there.
(define (grab! tell?)
  (define spot (ahead (* 0.5 height)))
  (define best #f)
  (define reach (* (tuned 'grab-reach) height))
  (define best-score 1e30)
  (define missed #f)
  (define missed-gap (* 0.5 height))
  ;; Something `size` meters across at `up`, between `low` and `top` from the planet's center. `take` turns it into a piece.
  (define (offer! up low top size long take)
    (let ((gap (- (meters-from spot up) (* 0.5 size))))
      (when (and (< low (+ feet (* 1.3 height))) (> top (- feet (* 0.5 height))))
        (cond ((not (graspable? long height)) (when (< gap missed-gap) (set! missed long) (set! missed-gap gap)))
              ((and (< gap reach) (< (- gap (* 0.5 long)) best-score)) (set! best take) (set! best-score (- gap (* 0.5 long))))))))
  (define (big-enough? long) (>= long (* 0.05 height))) ; to get hold of
  (for-each (lambda (p)
              (when (or (rubble-resting? p) (and (rubble-flying? p) (eq? 'them (rubble-thrown? p)))) ; caught
                (let ((r (length-of (rubble-point p))) (take (lambda () p)))
                  (offer! (rubble-up p) r (+ r (rubble-tall p)) (rubble-long p) (max (rubble-long p) (rubble-tall p)) take)
                  (when (and (rubble-flying? p) (eq? best take)) (set! best-score -1e30))))) ; what is coming at it goes first
            rubble)
  (on-plan spot
    (lambda (x y)
      (let ((r (street-radius)) (up (lambda (x y) (town-direction crowd-town x y))))
        (when (big-enough? person-size)
          (for-each (lambda (q) (offer! (up (person-x q) (person-y q)) r (+ r (person-tall q)) 0.5 (person-tall q) (lambda () (person->piece q)))) (people-near crowd x y reach)))
        (for-each (lambda (c) (when (big-enough? (car-long c)) (offer! (up (car-x c) (car-y c)) r (+ r (car-tall c)) (car-long c) (car-long c) (lambda () (car->piece c))))) (cars-near crowd x y reach)))))
  (for-each (lambda (u)
              (when (and (big-enough? (unit-size u)) (or (not (mech? u)) (unit-weak? u))) ; a mech in one piece fights it off
                (let ((r (length-of (unit-point u)))) (offer! (unit-up u) r (+ r (* 0.4 (unit-size u))) (unit-size u) (unit-size u) (lambda () (unit->piece u))))))
            units)
  (for-each (lambda (n)
              (let ((t (node-thing n)))
                (when (and (not (thing-fixed? t)) (not (rubble-piece n)) (not (memq (thing-kind t) '(crossing dash manhole))) (node-standing? n) (or (not (node-plot n)) (plot-lot n))
                           (touching? n spot reach))
                  (let-values (((wide long tall) (lying-size n)))
                    (when (big-enough? long) (offer! (node-center n) (node-radius n) (roof-radius n) (* 2.0 (collision-radius n)) long (lambda () (node->piece n))))))))
            things)
  (cond (best (carry! (best)) #t)
        ((and missed tell?) (say! (string-append "TOO BIG. Grow to " (meters-text (lifts-at missed)) " to lift it.") 2.0) #f)
        (else #f)))
(define (rubble-piece n) (let loop ((ps rubble)) (and (pair? ps) (if (eq? n (rubble-node (car ps))) (car ps) (loop (cdr ps))))))
(define (carry! p)
  (unless (memq p rubble) (set! rubble (add-pieces rubble (list p))))
  (let ((node (rubble-node p))) (set! things (remove-eaten (filter-list (lambda (n) (not (eq? n node))) things)))) ; it is no longer in the way
  (rubble-lift! p)
  (hold-piece! p)
  (set! aim-frame #f)
  (set! shaken? #t)
  (set! reaching-until -100.0)
  (set! bite-until (+ now 0.2))
  (play! swing-sound 0.3 0.8))

;; Each of these takes something out of the world, and returns it as a piece.
(define (new-cargo kind cargo point wide long tall color) (make-piece kind cargo point nowhere wide long tall color 0.0 '() (falling-rate) now))
(define (person->piece q)
  (crowd-remove! crowd q)
  (cause-trouble! 0.04)
  (new-cargo 'person q (street-point (person-x q) (person-y q) 0.0) 0.5 (person-tall q) 0.35 white))
(define (car->piece c)
  (crowd-remove! crowd c)
  (cause-trouble! 0.05)
  (new-cargo (car-kind c) c (street-point (car-x c) (car-y c) 0.0) (car-wide c) (car-long c) (max 0.1 (car-tall c)) (car-paint c)))
(define (unit->piece u)
  (set! units (filter-list (lambda (v) (not (eq? u v))) units))
  (cause-trouble! 0.05)
  (unit-settle! u)
  (let ((k (unit-size u))) (call-with-values (lambda () (case (unit-kind u) ((mech) (values 0.45 0.35)) ((destroyer) (values 0.22 0.25)) ((tank) (values 0.6 0.45)) ((soldier hunter) (values 0.35 0.25)) (else (values 0.4 0.35))))
                             (lambda (wide tall) (new-cargo (unit-kind u) u (unit-point u) (* wide k) k (* tall k) white)))))
(define (node->piece n)
  (let-values (((wide long tall) (lying-size n)))
    (let ((p (new-cargo (thing-kind (node-thing n)) n (thing-point n 0.0) wide long tall (thing-color (node-thing n)))))
      (take-away! n)
      (when (node-plot n) (cause-trouble! 0.05))
      p)))
;; Its width, length, and height if what is taller than it is wide lay on its side.
(define (lying-size n)
  (let* ((t (node-thing n)) (h (thing-height t)) (w (thing-width t)) (box (and (node-plot n) (lot-box (plot-lot n)))))
    (let-values (((a b) (cond ((eq? 'tree (thing-kind t)) (values (* 1.6 w) (* 1.6 w))) ((thing-round? t) (values w (* 2.0 w)))
                              (box (values (* w (- (box-x1 box) (box-x0 box))) (* w (- (box-y1 box) (box-y0 box))))) (else (let ((side (* w (node-size n)))) (values side side))))))
      (if (> h (max a b)) (values (max a b) h (min a b)) (values (min a b) (max a b) h)))))
;; Did it stand on what is now its end?
(define (stood? p)
  (or (memq (rubble-kind p) '(person lamp tower mech)) (and (node? (rubble-cargo p)) (= (rubble-long p) (thing-height (node-thing (rubble-cargo p)))))))

;; How it would leave its hands now. It goes where the camera points, with the speed the kaiju already has that way.
(define (throw-velocity p)
  (if target
      (let* ((from (rubble-point p)) (to (foe-middle target)) (far (length-of (minus to from))))
        (aim-throw from to (max 0.1 (/ far (throw-speed (rubble-heft p) height 0.0)))))
      (throw-ahead p)))
(define (throw-ahead p)
  (let ((v (throw-speed (rubble-heft p) height (dot drift (frame-ahead frame)))) (a (throw-angle cam-look)))
    (add (scale (frame-ahead frame) (* v (cos a))) (scale (frame-up frame) (* v (sin a))))))
;; What it could hit or land on.
;; ponytail: towns further than 1,500 m along don't count. By then the kaiju is taller than most of them.
(define (throw-around p)
  (let ((range (min 1500.0 (* 2.0 (tuned 'throw-bodies) height))))
    (make-strip (filter-list (lambda (n) (and (not (loose? n)) (> (max (node-size n) (thing-height (node-thing n))) (* 0.05 height))))
                             (append (town-things world (frame-up frame) (frame-up (frame-walk frame 0.0 1.0 (/ range (planet-radius)))) (+ 4.0 (rubble-long p)) (< height details-until) #f)
                                     (filter-list (lambda (n) (not (node-plot n))) things)))
                (frame-up frame) (frame-ahead frame) range (* 0.5 (rubble-long p)))))
(define longest-throw 4.0) ; seconds. A giant's can go halfway around Home, so it plays faster
(define (throw-piece! p)
  (set! facing (if target (target-angle) 0.0))
  (carry-on!)
  (set! aim-frame #f)
  (let* ((v (throw-velocity p)) (rate (max (falling-rate) (/ (* path-step (falling-rate) (length (throw-path p))) longest-throw))) (around aim-around))
    (if (eq? 'fists (rubble-form p))
        (for-each (lambda (half side) (rubble-throw! half (add v (scale (rightward) (* side 0.06 (length-of v)))) around now rate)) (tear! p) '(1.0 -1.0))
        (begin
          (turn-along! p (let-values (((foot right up along) (held-axes (my-pose) p))) along))
          (rubble-throw! p v around now rate)))
    (play-sfx! 'whoosh whoosh-sound 0.4 1.0 "[WHOOSH]")))
;; A car worn as fists comes off as two halves.
(define (tear! p)
  (let ((halves (map (lambda (side) (make-piece 'half #f (add (rubble-point p) (scale (rightward) (* side 0.3 height))) nowhere (rubble-wide p) (* 0.5 (rubble-long p)) (rubble-tall p) (rubble-color p) 0.0 '() (falling-rate) now)) '(1.0 -1.0))))
    (discard! p)
    (set! rubble (add-pieces rubble halves))
    halves))

;; H: a car becomes fists and a bus a board, and back into something to carry, or just gone if it was torn. At a run a
;; car is a board too.
(define (wield!)
  (let ((p (held-piece)))
    (when p
      (case (rubble-form p)
        ((fists) (tear! p))
        ((board) (rubble-form-set! p 'carry))
        (else (case (let ((use (piece-use p))) (if (and (eq? use 'fists) (knows? 'ride) (sprinting?) (> pace-share 0.3)) 'board use))
                ((fists) (rubble-form-set! p 'fists) (debris! 10 (rubble-point p) (* 0.06 height) (rubble-color p) feet) (play-sfx! 'smash smash-sound 0.5 1.2 "[CRUNCH]"))
                ((board) (cond ((not (knows? 'ride)) (say-lesson! 'ride)) ((not wall) (rubble-form-set! p 'board) (puff! (scale (frame-up frame) feet) (* 0.5 height)) (play-sfx! 'smash smash-sound 0.6 0.8 "[CRUNCH]"))))))))))

;; Swings what it holds. The third blow in a row goes all the way around.
(define (swing-held! p)
  (define all-around? (eq? move 'tail))
  (record-skill-use! 'claws)
  (when (case (if (eq? 'fists (rubble-form p)) 'fists (piece-use p))
          ((fists) (hit! (ahead (* 1.1 (claw-ahead) height)) (* 1.3 (claw-reach) height) (* (tuned 'fist-power) (claw-mult) (if all-around? 1.5 1.0))))
          ((club) (let-values (((middle reach power) (club-swing (rubble-long p) height)))
                    (if all-around? (hit! (frame-up frame) (+ middle reach) (* power (claw-mult)) 'sweep) (hit! (ahead middle) reach (* power (claw-mult)) 'sweep))))
          (else (hit! (ahead (* (claw-ahead) height)) (* (claw-reach) height) (* 1.2 (tuned 'claw-power) (claw-mult)) 'sweep)))
    (wear-piece! p (wear-from (if (eq? 'fists (rubble-form p)) 'fists (piece-use p))))))
(define (wear-piece! p amount) (when (rubble-wear! p amount) (shatter! p)))
(define (shatter! p)
  (discard! p)
  (puff! (rubble-point p) (max (* 0.5 (rubble-long p)) (* 0.2 height)))
  (debris! 14 (rubble-point p) (* 0.2 (rubble-heft p)) (rubble-color p) feet)
  (play-sfx! 'smash smash-sound 0.6 0.7 "[BREAKS]"))

;; A click with someone in its hands eats them, if it is big enough. Returns whether it did. An enemy that is weakened
;; goes down whatever its size, and gives back health.
(define (eat-held!)
  (let ((p (held-piece)))
    (if (and p (unit? (rubble-cargo p)) (unit-weak? (rubble-cargo p))) (eat-foe! p) (eat-bystander! p))))
(define (bite-jaw-point)
  (add (scale (frame-up frame) (+ feet (* 0.72 height))) (scale (forward) (* 0.58 height))))
(define (start-eating-piece! p kind cargo outfit color)
  (gore-start-bite! gore kind cargo outfit color (rubble-wide p) (rubble-long p) (rubble-tall p) height now)
  ;; Immediate initial tear from the claw into the jaws so blood and a first piece appear at once,
  ;; followed by the full crunch as the jaws close over the morsel.
  (gore-bleed! gore (bite-jaw-point) (frame-up frame) (forward) 0.8 (rubble-long p)
               height feet gore-wall-at now km/rand-range gore-seen?)
  (play-gore-sfx! 'crunch))

(define (eat-foe! p)
  (define u (rubble-cargo p))
  (discard! p)
  (tell-mission! 'eat (unit-kind u))
  (set! health (min 100.0 (+ health (eat-health (unit-size u) height))))
  (set! bite-until (+ now 0.28))
  (record-skill-use! 'feast)
  (if (living-unit? (unit-kind u))
      (begin
        (start-eating-piece! p (unit-kind u) u (if (eq? 'soldier (unit-kind u)) 6 7) '#(86 98 66))
        (unit-falls! u (rubble-point p) 'bite))
      (begin
        (play! eat-sound 0.6 0.8)
        (unit-falls! u (rubble-point p))))
  #t)
(define (eat-bystander! p)
  (and p (alive-in-hand? p) (small-enough? (if (eq? 'person (rubble-kind p)) person-size (rubble-tall p)))
       (let* ((cargo (rubble-cargo p))
              (outfit (if (person? cargo) (person-outfit cargo) 8))
              (col (if (person? cargo) (vector-ref (outfit-palette outfit) 1) (rubble-color p))))
         (discard! p)
         (start-eating-piece! p (rubble-kind p) cargo outfit col)
         (tell-mission! 'eat (rubble-kind p))
         (swallow-crowd! (if (eq? 'person (rubble-kind p)) person-volume (* 0.5 (expt (rubble-heft p) 3.0))) (/ (rubble-long p) height) 0.04)
         #t)))

;; A swing knocks people and vehicles away: every body tumbles under gravity, breaks on a wall or the ground, and stays.
(define (sweep! spot reach up?)
  (define any? #f)
  (define cars-left 6)
  (define (fling-vel up heft-m)
    (let* ((out (minus up (frame-up frame)))
           (way (if (> (length-of out) 1e-9) (level-out out up) (forward)))
           (v (* (km/rand-range 0.42 0.65) (throw-speed heft-m height 0.0))))
      (if up?
          (add (scale up (* 0.65 v)) (scale way (* 0.35 v)))
          (add (scale way (* 0.82 v)) (scale up (* 0.45 v))))))
  (define (bat-car! p)
    (let ((up (rubble-up p)))
      (set! cars-left (- cars-left 1))
      (set! rubble (add-pieces rubble (list p)))
      (rubble-throw! p (fling-vel up (rubble-heft p))
                     (filter-list (lambda (n) (touching? n up (* 8.0 height))) things) now (falling-rate))))
  (when (and crowd (< (altitude) (+ person-size (* 0.5 height))))
    (on-plan spot
      (lambda (x y)
        (for-each (lambda (q)
                    (set! any? #t)
                    (let ((up (town-direction crowd-town (person-x q) (person-y q)))
                          (pt (person-world-point q)))
                      (crowd-remove! crowd q)
                      (cause-trouble! 0.04)
                      (gore-launch! gore pt (fling-vel up 0.65) up (person-tall q) (person-outfit q)
                                    'person height now km/rand-range gore-seen?)))
                  (people-near crowd x y reach))
        (for-each (lambda (c)
                    (when (and (> cars-left 0) (graspable? (car-long c) height))
                      (set! any? #t)
                      (bat-car! (car->piece c))))
                  (cars-near crowd x y reach)))))
  (for-each (lambda (n)
              (let ((t (node-thing n)))
                (when (and (food? t) (touching? n spot reach) (node-standing? n)
                           (< (- (node-radius n) feet) height) (> (roof-radius n) (- feet (* 0.5 height))))
                  (set! any? #t)
                  (if (living-thing? (thing-kind t))
                      (begin
                        (take-away! n)
                        (gore-launch! gore (thing-point n 0.0)
                                      (fling-vel (node-center n) (thing-width t))
                                      (node-center n) (max (thing-full-height t) (thing-width t))
                                      8 (thing-kind t) height now km/rand-range gore-seen?))
                      (flatten! n)))))
            things)
  (set! things (remove-eaten things))
  any?)

(define (break-living-piece! p surface normal anchor)
  (let* ((cargo (rubble-cargo p))
         (kind (rubble-kind p))
         (outfit (cond ((person? cargo) (person-outfit cargo))
                       ((eq? kind 'soldier) 6)
                       ((eq? kind 'hunter) 7)
                       (else 8)))
         (up (rubble-up p))
         (fl (terrain-radius world up)))
    (discard! p)
    (when (unit? cargo) (unit-falls! cargo (rubble-point p) 'impact))
    (gore-impact! gore (rubble-point p) (rubble-velocity p) normal surface anchor
                  (rubble-long p) outfit kind height fl now km/rand-range gore-seen?)
    (play-gore-sfx! 'splat)))

;; -- In the air. Fast ones move in steps short enough not to skip over anything.
(define (fly-piece! p dt)
  (let* ((steps (max 1 (min 10 (exact (ceiling (/ (* dt (rubble-rate p) (length-of (rubble-velocity p))) (max 0.1 (* 0.6 (rubble-heft p))))))))) (dt (/ dt steps)))
    (let loop ((i 0))
      (when (and (< i steps) (rubble-flying? p) (memq p rubble))
        (when (rubble-thrown? p) (thrown-hits! p))
        (let ((thrown? (rubble-thrown? p)) (force (rubble-force p)) (vel (rubble-velocity p)))
          (when (and (memq p rubble) (rubble-step! p dt (rubble-floor p))) (land-piece! p thrown? force vel)))
        (loop (+ i 1))))
    (when (> (length-of (rubble-point p)) (flight-radius)) (discard! p)))) ; thrown clean off the planet
(define (land-piece! p thrown? force . opt-vel)
  (define vel (if (pair? opt-vel) (car opt-vel) nowhere))
  (when (and crowd (not (living-kind? (rubble-kind p))) (< (length-of (rubble-point p)) (+ (street-radius) 2.5)))
    (on-plan (rubble-up p)
      (lambda (x y)
        (for-each (lambda (q) (crush-person-by-object! q (if (> (dot vel vel) 1e-6) vel (forward))))
                  (people-near crowd x y (* 0.6 (max (rubble-wide p) (rubble-long p))))))))
  (cond ((memq (rubble-kind p) '(person cow beast))
         (rubble-move! p (rubble-point p))
         (let* ((cargo (rubble-cargo p))
                (outfit (if (person? cargo) (person-outfit cargo) 8))
                (up (rubble-up p))
                (fl (length-of (rubble-point p))))
           (discard! p)
           (gore-impact! gore (rubble-point p) vel up 'ground #f (rubble-long p) outfit (rubble-kind p)
                         height fl now km/rand-range gore-seen?)
           (play-gore-sfx! 'splat)))
        ((unit? (rubble-cargo p))
         (when (hurt-cargo! p force) ; what still works drives on
           (puff! (rubble-point p) (* 0.6 (rubble-wide p)))
           (discard! p)
           (unit-up-set! (rubble-cargo p) (rubble-up p))
           (set! units (cons (rubble-cargo p) units))))
        ((and thrown? (not (eq? 'rubble (rubble-kind p))) (rubble-wear! p (wear-from 'throw)))
         (puff! (rubble-point p) (* 0.6 (rubble-wide p)))
         (shatter! p))
        (else
         (puff! (rubble-point p) (* 0.6 (rubble-wide p)))
         (settle-piece! p))))
;; An enemy that was thrown into something. Returns whether it is still in one piece.
(define (hurt-cargo! p force)
  (or (not (unit-hurt! (rubble-cargo p) (* unit-blow (/ force height))))
      (begin (discard! p) (unit-falls! (rubble-cargo p) (rubble-point p) 'impact) #f)))

;; It hits as hard as it is big and fast, and drops. The kaiju's own throws hurt everyone else, and an enemy's hurts the kaiju.
(define (thrown-hits! p)
  (let* ((up (rubble-up p)) (r (length-of (rubble-point p))) (half (* 0.5 (max (rubble-wide p) (rubble-heft p)))) (force (rubble-force p)) (power (/ force height)) (top (+ r (rubble-tall p)))
         (hit? #f) (wall-hit #f)
         (near? (lambda (up2 low high) (and (< (meters-from up up2) (+ half 0.5)) (< low top) (> high r)))))
    (for-each (lambda (n)
                (when (and (> (roof-radius n) r) (< (node-radius n) top) (touching? n up half) (node-standing? n))
                  (cond ((node-breakable? n)
                         (when (smash! n up half r top force)
                           (set! hit? #t)
                           (set! wall-hit (or (gore-wall-at (rubble-point p) (+ 1.5 half)) wall-hit))))
                        ((thing-fixed? (node-thing n)) #f)
                        ((< (- (thing-height (node-thing n)) force) (* 0.15 (thing-full-height (node-thing n)))) (flatten! n)) ; and flies on
                        (else (lower! n (- (thing-height (node-thing n)) force)) (set! hit? #t)))))
              (around-near (rubble-around p) up))
    (when (and (not wall-hit) (memq (rubble-kind p) '(person cow beast soldier hunter)))
      (let ((w (gore-wall-at (rubble-point p) (+ 0.35 (* 0.5 (rubble-wide p))))))
        (when w
          (set! wall-hit w)
          (set! hit? #t))))
    ;; Any heavy thrown object (yours or an enemy's) crushes pedestrians in its path.
    (when (and crowd (< r (+ (street-radius) 3.0)) (not (eq? 'person (rubble-kind p))))
      (on-plan up
        (lambda (x y)
          (let ((victims (people-near crowd x y (+ 0.4 half))))
            (when (pair? victims)
              (for-each (lambda (q) (crush-person-by-object! q (rubble-velocity p))) victims)
              (when (not (eq? 'them (rubble-thrown? p))) (cause-trouble! 0.04)))))))
    (if (eq? 'them (rubble-thrown? p))
        (when (< (length-of (minus (add (rubble-point p) (scale up (* 0.5 (rubble-tall p)))) (body-point))) (+ half (* 0.32 height)))
          (hurt! (throw-hurt (rubble-heft p) (length-of (rubble-velocity p)) height) #f (scale (rubble-velocity p) -1.0))
          (set! hit? #t))
        (begin
          (when (crush-units-if! (* unit-blow power) (lambda (u d) (let ((foot (length-of (unit-point u)))) (near? (unit-up u) (- foot (* 0.2 (unit-size u))) (+ foot (* (if (mech? u) 1.0 0.5) (unit-size u)))))) up 'impact) (set! hit? #t))
          (when (and crowd (< r (+ (street-radius) 3.0)))
            (on-plan up
              (lambda (x y)
                (for-each (lambda (c)
                            (set! hit? #t)
                            (car-dent! c force)
                            (debris! 8 (street-point (car-x c) (car-y c) 1.0) (* 0.2 (car-wide c)) (car-paint c) (street-radius))
                            (when (< (car-tall c) (* 0.15 (car-full c))) (tell-mission! 'destroy (car-kind c)) (crowd-remove! crowd c)))
                          (cars-near crowd x y half))
                (when hit? (cause-trouble! 0.05)))))
          (when (and (rival-standing?) (< (meters-from up (rival-up rival)) (+ half (* body-radius (rival-height rival)))) (< r (+ rival-feet (rival-height rival))))
            (wound-rival! (min 1.0 power))
            (gore-bleed! gore (rubble-point p) (rival-up rival) (rubble-velocity p)
                         (min 1.4 power) (rival-height rival) height rival-feet
                         gore-wall-at now km/rand-range gore-seen?)
            (set! hit? #t))))
    (when hit?
      (cond
        ((memq (rubble-kind p) '(person cow beast))
         (if wall-hit
             (break-living-piece! p 'wall (vector-ref wall-hit 1) (vector-ref wall-hit 2))
             (break-living-piece! p 'ground up #f)))
        ((and (unit? (rubble-cargo p)) (living-unit? (unit-kind (rubble-cargo p))))
         (if wall-hit
             (when (unit-hurt! (rubble-cargo p) (* unit-blow (/ force height)))
               (rubble-move! p (vector-ref wall-hit 0))
               (break-living-piece! p 'wall (vector-ref wall-hit 1) (vector-ref wall-hit 2)))
             (begin (rubble-drop! p) (hurt-cargo! p force))))
        (else
         (rubble-drop! p)
         (puff! (rubble-point p) (* 1.5 half))
         (play-sfx! 'smash smash-sound 0.5 1.0 "[SMASH]")
         (cond ((unit? (rubble-cargo p)) (hurt-cargo! p force))
               ((not (eq? 'rubble (rubble-kind p))) (wear-piece! p (wear-from 'throw)))))))))

;; Where it would go if it were thrown now: the points on the way, the last of them where it lands or hits a wall. What is
;; around is looked up again once the kaiju has turned or moved, and no more than four times a second.
(define path-step 0.12) ; seconds, before big throws are sped up
(define aim-around '())
(define aim-frame #f)
(define aim-until -100.0)
(define (throw-path p)
  (when (or (not aim-frame) (< now (- aim-until 1.0)) ; or a load turned back the clock
            (and (> now aim-until) (or (> (meters-from (frame-up frame) (frame-up aim-frame)) (* 0.5 height)) (< (dot (frame-ahead frame) (frame-ahead aim-frame)) 0.999))))
    (set! aim-around (throw-around p))
    (set! aim-frame frame)
    (set! aim-until (+ now 0.25)))
  (let* ((half (* 0.5 (max (rubble-wide p) (rubble-heft p)))) (v (throw-velocity p)) (was (length-of (rubble-point p)))
         (stop? (lambda (point)
                  (let* ((r (length-of point)) (up (scale point (/ 1.0 r))) (down? (< r was)) (from was))
                    (set! was r)
                    (or (and down? (<= r (piece-floor p up from r aim-around)))
                        (let loop ((ns (around-near aim-around up)))
                          (and (pair? ns)
                               (or (and (> (roof-radius (car ns)) r) (touching? (car ns) up half) (node-breakable? (car ns)) (node-standing? (car ns)) (< (node-radius (car ns)) (+ r (rubble-tall p))) (in-the-way? (car ns) up half (- r (node-radius (car ns)))))
                                   (loop (cdr ns))))))))))
    (throw-arc (rubble-point p) v (* path-step (falling-rate)) 150 stop?)))
(define (in-the-way? n up half low)
  (if (node-wreck n)
      (let-values (((x y) (town-spot (town-of n) up))) (pair? (wreck-near (node-wreck n) x y half low (+ low half))))
      (and (< low (thing-height (node-thing n))) (> (call-with-values (lambda () (barrier n up half)) (lambda (depth out) depth)) 0.0))))

;; A shield stops most of what comes from the front, and wears out by it. `way` points to where it came from.
(define (shield! damage way)
  (let ((p (held-piece)))
    (if (and p (eq? 'shield (piece-use p)) (not move) (> (length-of way) 0.0) (shielded? (dot (normalize way) (forward))))
        (begin
          (puff! (rubble-point p) (* 0.2 height) spark-color)
          (play! smash-sound 0.3 1.4)
          (wear-piece! p (* 0.015 damage (tuned 'wear)))
          (* 0.2 damage))
        damage)))

;; -- Enemies throw back. A rival or a mech lifts something that lies near it over its head, and a moment later throws it.
(define foe-windup 0.9)
(define (foe-up who) (if (unit? who) (unit-up who) (rival-up who)))
(define (foe-height who) (if (unit? who) (unit-size who) (rival-height who)))
(define (foe-able? who)
  (if (unit? who) (and (memq who units) (not (unit-attack who))) (and (eq? who rival) (eq? 'fight (rival-mood who)) (not (rival-move who)))))
(define (foe-alive? who) (if (unit? who) (memq who units) (and (eq? who rival) (rival-standing?))))
(define (foe-ammo who)
  (let ((h (foe-height who)))
    (let loop ((ps rubble))
      (and (pair? ps)
           (if (and (rubble-resting? (car ps)) (liftable? (car ps) h) (> (rubble-long (car ps)) (* 0.12 h)) (< (- (meters-from (foe-up who) (rubble-up (car ps))) (* 0.5 (rubble-long (car ps)))) (* 1.2 h))) (car ps)
               (loop (cdr ps)))))))
(define (update-foe-throw!)
  (cond
    (foe-throw
     (let ((p (vector-ref foe-throw 0)) (who (vector-ref foe-throw 1)))
       (cond ((not (and (memq p rubble) (rubble-raised? p))) (set! foe-throw #f))
             ((or enemies-frozen? down-until (not (foe-alive? who))) (rubble-drop! p) (set! foe-throw #f))
             (else
              (let* ((up (foe-up who)) (h (foe-height who)) (ready (min 1.0 (* 2.5 (/ (- now (vector-ref foe-throw 2)) foe-windup)))))
                (rubble-move! p (scale up (+ (terrain-radius world up) (* 1.08 h ready))))
                (when (> (- now (vector-ref foe-throw 2)) foe-windup)
                  (let ((seconds (clamp (/ (meters-from up (frame-up frame)) (* 5.0 height)) 0.6 1.2)))
                    (rubble-throw! p (aim-throw (rubble-point p) (body-point) (* seconds (falling-rate))) (town-things world up (frame-up frame) (+ 4.0 (rubble-long p)) #f #f) now (falling-rate) 'them)
                    (play-sfx! 'whoosh whoosh-sound 0.6 0.7 "[WHOOSH]")
                    (set! foe-throw #f))))))))
    ((or enemies-frozen? down-until escaping? (< now next-foe-throw)) #f)
    (else
     (set! next-foe-throw (+ now 0.5))
     (let loop ((foes (append (if rival (list rival) '()) (if (> (turns-left) 0) (filter-list mech? units) '()))))
       (when (pair? foes)
         (let* ((who (car foes)) (p (and (foe-able? who) (> (meters-from (foe-up who) (frame-up frame)) (* 0.5 (+ height (foe-height who)))) (foe-ammo who))))
           (if (not p) (loop (cdr foes))
               (begin
                 (rubble-raise! p)
                 (set! shaken? #t)
                 (set! foe-throw (vector p who now))
                 (set! next-foe-throw (+ now (km/rand-range 5.0 8.0)))
                 (play-sfx! 'roar roar-sound 0.5 1.2 "[HEAVE]")))))))))

;; -- The sewers -------------------------------------------------------------------------------
;; A kaiju up to 6 m tall fits into them. They run under every road and alley of a city, and nobody sees it there or
;; can hurt it, but it can only move about, more slowly. It gets in and out at manholes.
(define sewer-height 6.0)
(define (manhole-near)
  (on-plan (frame-up frame) (lambda (x y) (let ((ms (plan-manholes (crowd-plan crowd) x y (+ 1.6 (* 0.5 height))))) (and (pair? ms) (car ms))))))
(define (sewer-door?) (and crowd (not airborne?) (not perched?) (< height sewer-height) (not (held-piece)) (not (eq? move 'slam)) (manhole-near)))
(define (read-sewer-key!)
  (when (and sewer? (>= height sewer-height)) (leave-sewer! "You outgrew the sewers."))
  (when (and (not yard) (km/key-pressed? 98) (sewer-door?)) ; B
    (if sewer? (leave-sewer! #f)
        (begin
          (set! sewer? #t)
          (set! move #f) (set! queued #f) (set! charge 0.0) (set! target #f)
          (puff! (scale (frame-up frame) feet) (* 0.6 height))
          (play-sfx! 'land land-sound 0.5 1.2 "[CLANG]")))))
(define (leave-sewer! text)
  (set! sewer? #f)
  (puff! (scale (frame-up frame) feet) (* 0.8 height))
  (play-sfx! 'land land-sound 0.5 1.0 "[CLANG]")
  (when text (say! text 3.0)))
;; Like `blocked?`, for the walls of a tunnel. It slides along those.
(define (sewer-blocks? from)
  (on-plan (frame-up frame)
    (lambda (x y)
      (call-with-values (lambda () (town-spot crowd-town from))
        (lambda (was-x was-y)
          (define plan (crowd-plan crowd))
          (define (way east north) (add (scale (town-east crowd-town) east) (scale (town-north crowd-town) north)))
          (cond ((sewer-at? plan x y) #f)
                ((sewer-at? plan x was-y) (way 0.0 (if (> y was-y) -1.0 1.0)))
                ((sewer-at? plan was-x y) (way (if (> x was-x) -1.0 1.0) 0.0))
                (else (normalize (minus from (frame-up frame))))))))))

;; -- Running into buildings
;; With enough weight and speed, the kaiju goes through. Returns whether something gave way.
(define (ram!)
  ;; Sprinting counts in full from a standstill, or a wall that stopped it once would hold it for good.
  (let* ((charge (and (charging?) (charge-force height))) (force (or charge (* (tuned 'ram-force) height (if (sprinting?) 1.0 pace-share))))
         (strong? (>= force (tuned 'wall-strength))) (any? #f))
    (for-each (lambda (n)
                (let* ((t (node-thing n)) (tall (thing-height t)) (low? (<= tall (* (tuned 'ram-tallest) height)))) ; it runs up taller ones
                  (when (and (not (food? t)) (> (roof-radius n) (+ feet (knee))) (touching? n (frame-up frame) (* 0.4 height))
                             (cond ((breakable? n)
                                    (and strong? (or low? charge)
                                         (smash! n (frame-up frame) (* 0.4 height) (+ feet (knee)) (+ feet (* 1.1 height)) force)))
                                   ((or (slender? n) (and charge low?)) (knock-flat! n))
                                   (else #f)))
                    (set! any? #t))))
              things)
    (when any?
      (set! shake (max shake (if charge 0.35 0.15)))
      (when (>= now next-ram-sound)
        (set! next-ram-sound (+ now 0.25))
        (play-sfx! 'smash smash-sound 0.6 0.8 "[SMASH]")))
    any?))
;; Masts and the like, however tall, are nothing to a heavy body.
(define (slender? n) (and (> (by-size 'footfall) 0.0) (< (collision-radius n) (* 0.12 height))))
;; Down to where it can be eaten. Returns whether it did.
(define (knock-flat! n) (and (not (thing-fixed? (node-thing n))) (begin (lower! n (* 0.9 (tuned 'crush-ratio) height)) #t)))
(define next-ram-sound 0.0)
;; The lowest ceiling over the kaiju's head, in what is left of a building, as far from the planet's center
;; as its feet can go.
(define (ceiling-here head)
  (let loop ((ns things) (best 1e30))
    (if (null? ns) best
        (loop (cdr ns)
              (let ((ps (if (breakable? (car ns)) (node-parts (car ns)) '())))
                (let parts ((ps ps) (best best))
                  (cond ((null? ps) best)
                        ((and (>= (node-radius (car ps)) (- head (* 0.1 height))) (< (- (node-radius (car ps)) height) best)
                              (> (call-with-values (lambda () (barrier (car ps) (frame-up frame) 0.0)) (lambda (depth out) depth)) 0.0))
                         (parts (cdr ps) (- (node-radius (car ps)) height)))
                        (else (parts (cdr ps) best)))))))))

;; -- The army ---------------------------------------------------------------------------------

(define (sea-at? up) (<= (terrain-radius world up) (+ (sea-radius) 0.5)))
(define (ocean-world?) (eq? 'ocean (body-theme (solar-body-ref (planet->solar-idx here)))))
(define (mech? u) (eq? (unit-kind u) 'mech))
(define (mech-out?)
  (let loop ((us units)) (and (pair? us) (or (mech? (car us)) (loop (cdr us))))))
;; A spot out of view. On ocean worlds, look around for a stretch of water.
(define (landing-spot tries)
  (let* ((a (km/rand-range 0.0 (* 2.0 pi)))
         (up (frame-up (frame-walk frame (sin a) (cos a) (min 2.5 (/ (+ (* 50.0 (natural-size)) (* 5.0 height)) (planet-radius)))))))
    (if (or (= tries 1) (sea-at? up)) up (landing-spot (- tries 1)))))

;; Meters away at which units give up and go home.
;; In a city they keep coming from the other end of it.
(define (army-reach) (min (* 3.0 (planet-radius)) (+ (* 900.0 (natural-size)) (* 14.0 height))))
(define (hunt-reach) (if crowd (max 3600.0 (army-reach)) (army-reach)))
(define (hunter-out?) (pair? (filter-list (lambda (u) (eq? 'hunter (unit-kind u))) units)))
(define (city-posts) (if crowd (plan-posts (crowd-plan crowd)) '()))

;; Somebody tells them where the kaiju is. `who` is what they are called, or #f.
(define (report! who)
  (unless (or yard flight)
    (when (hunt-report! hunt (frame-up frame))
      (when who (say! (string-append who " reported you. Get out of sight.") 3.5)))
    (set! alert (max alert 1.0))))
;; A station or base takes damage. Nobody there overlooks that.
(define (raid! node harm)
  (when (and (> harm 0.0) (node-plot node) (not yard) (planned-town? (town-of node)))
    (let ((post (post-of-block (town-plan! (town-of node)) (plot-block node))))
      (when post
        (report! (post-title post))
        (when (raid-hit! hunt (post-id post) harm now)
          (tell-mission! 'destroy (post-id post))
          (say! (string-append (string-upcase (post-title post)) " IS OUT OF ACTION. Its district gets less help for " (whole (/ raid-seconds 60.0)) " minutes.") 5.0))))))
(define (planned-town? town) (not (eq? 'none (town-plan town))))

;; -- What they see
;; Whether nothing stands between a point and the kaiju. Its middle or its head is enough.
(define (in-sight? eye)
  (let ((look (lambda (z) (sight-clear? world eye (scale (frame-up frame) (+ feet (* z height)))))))
    (or (look 0.9) (look 0.45))))
(define (unit-looks? u)
  (and (not (or sewer? down-until flight)) (< (meters-from (unit-up u) (frame-up frame)) (sight-range (unit-kind u) height))
       (or (not (can-hide? height)) (in-sight? (unit-point u (if (unit-ground? u) 0.4 0.0))))))
;; Units look around about four times a second, which is plenty and a lot less work.
(define (look-out! dt)
  (for-each (lambda (u)
              (unit-look-set! u (- (unit-look u) dt))
              (when (<= (unit-look u) 0.0)
                (unit-look-set! u (+ 0.2 (* 0.1 (unit-roll u))))
                (unit-sees-set! u (unit-looks? u))))
            units))
;; Someone who sees the kaiju after it made trouble calls the police, unless something happens to them first.
(define (witness? p)
  (let ((up (town-direction crowd-town (person-x p) (person-y p))))
    (and (not (memq (person-mood p) '(inside held))) (< (meters-from up (frame-up frame)) (witness-reach height))
         (in-sight? (street-point (person-x p) (person-y p) 1.5)))))
(define (update-witness! dt)
  (cond ((not crowd) (set! caller #f))
        (caller
         (cond ((or (not (memq caller (crowd-people crowd))) (person-held caller)) (set! caller #f) (set! next-call (+ now 2.0)))
               ((> (- now called-at) call-seconds)
                (when (witness? caller) (report! "A witness") (hunt-report! hunt (frame-up frame)))
                (set! caller #f)
                (set! next-call (+ now 3.0)))))
        ((and (> now next-call) (can-hide? height) (not (eq? 'seen (hunt-mood hunt))) (not sewer?) (not down-until) (> alert 0.0) (pair? (crowd-people crowd)))
         ;; One of them a frame gets a look at it.
         (let* ((ps (crowd-people crowd)) (p (list-ref ps (min (- (length ps) 1) (exact (floor (* (km/rand) (length ps))))))))
           (when (witness? p) (set! caller p) (set! called-at now))))))

(define (update-hunt! dt)
  (define calm? (> (- now trouble-at) calm-seconds))
  (look-out! dt)
  (update-witness! dt)
  (set! alert (alert-after alert (hunt-mood hunt) height calm? dt))
  (case (hunt-step! hunt (frame-up frame) (or (pair? (filter-list unit-sees? units)) (and (not (can-hide? height)) (> alert 0.0))) alert dt)
    ((lost) (when (can-hide? height) (say! "They lost sight of you. Stay hidden." 3.0)))
    ((over) (when (can-hide? height) (say! "The search is over." 3.0)))
    (else #f)))

;; -- Where they come from
(define (road-point spot) (town-direction crowd-town (car spot) (cdr spot)))
;; By road from outside, when no station or base in town can help.
(define (edge-of-town)
  (let ((half (plan-half (crowd-plan crowd))) (a (km/rand-range 0.0 (* 2.0 pi))))
    (road-point (crowd-road crowd (* half (cos a)) (* half (sin a))))))
;; Outside a city, from the way of the nearest town.
(define (town-way spot)
  (if (or (> (natural-size) 1.0) (>= height crowd-until)) spot
      (let loop ((i (- (town-count world) 1)) (best #f) (near -1.0))
        (if (< i 0)
            (if best (frame-up (walk-toward (frame-up frame) best (min (meters-from (frame-up frame) best) (+ 50.0 (* 5.0 height))))) spot)
            (let* ((up (frame-up (town-middle world i))) (d (dot up (frame-up frame)))) (if (> d near) (loop (- i 1) up d) (loop (- i 1) best near)))))))
(define (walk-toward from to meters)
  (let ((d (minus to (scale from (dot to from)))))
    (if (< (dot d d) 1e-12) frame (let ((fr (make-frame from d))) (frame-walk fr 0.0 1.0 (/ meters (planet-radius)))))))
;; Units on the road start in front of the gate, and others above it. What is too big for the streets, or too fast,
;; only comes from that way.
(define (setting-out kind spot post)
  (cond ((eq? kind 'destroyer) spot)
        ((not crowd) (town-way spot))
        ((not post) (edge-of-town))
        ((memq kind '(mech jet))
         (let ((up (road-point (cons (post-x post) (post-y post)))))
           (frame-up (walk-toward up (frame-up frame) (max 0.0 (- (meters-from up (frame-up frame)) (+ 50.0 (* 5.0 height))))))))
        ((eq? kind 'helicopter) (road-point (cons (post-x post) (post-y post))))
        (else (road-point (crowd-road crowd (post-x post) (post-y post))))))
(define (send-help!)
  (let* ((spot (landing-spot (if (ocean-world?) 6 1)))
         (kind (spawn-kind height alert (km/rand-range 0.0 0.999) (sea-at? spot) (ocean-world?) (mech-out?) (hunter-out?)))
         (cover (and kind (post-covering (city-posts) kind crowd-x crowd-y))) (weak? (and cover (raided? hunt (post-id cover) now))))
    (when (and kind (< (length units) (hunt-force hunt alert weak?)))
      (set! next-unit (+ now (if weak? 3.0 1.2)))
      (let ((post (and cover (post-sending hunt (city-posts) kind crowd-x crowd-y now))))
        (cond ((eq? kind 'mech) (say! "A giant defense mech is coming! Jump over its stomps." 4.0))
              ((eq? kind 'hunter) (say! "A special hunter is after you. It climbs, too." 4.0))
              ((null? units) (say! (if post (string-append "They're coming for you from " (post-title post) ".") "They're coming for you.") 3.0)))
        (set! units (cons (make-unit kind (setting-out kind spot post) height (km/rand-range 0.0 0.999)) units))))))

;; -- How they get there
;; They go for the last place it was seen. While they search, everyone looks at another spot around it, and those
;; who are told it is over turn away.
(define (goal-for u)
  (let ((last (hunt-last hunt)) (up (unit-up u)))
    (cond ((and (guarded-spot) (memq u mission-foes)) (guarded-spot))
          ((not last) (normalize (add up (minus up (frame-up frame)))))
          ((or (eq? 'seen (hunt-mood hunt)) (> (meters-from up last) (* 2.0 (search-reach hunt)))) last)
          (else (let ((a (+ (* 0.25 now) (* 2.0 pi (unit-roll u))))) (frame-up (frame-walk (level-frame last) (sin a) (cos a) (/ (* 0.6 (search-reach hunt)) (planet-radius)))))))))
(define route-goal #f) ; what the streets of `route-crowd` lead to now
(define route-crowd #f)
;; The next corner on the way, 'wait behind another unit, or #f where there are no streets to follow.
(define (route! u dt)
  (let ((last (or (guarded-spot) (hunt-last hunt) (frame-up frame))) (up (unit-up u)))
    (unless (and (eq? crowd route-crowd) route-goal (< (meters-from route-goal last) 12.0))
      (set! route-goal last)
      (set! route-crowd crowd)
      (call-with-values (lambda () (town-spot crowd-town last)) (lambda (x y) (crowd-aim! crowd x y)))
      (for-each (lambda (v) (unit-way-left-set! v (min (unit-way-left v) (* 0.5 (unit-roll v))))) units))
    (unit-way-left-set! u (- (unit-way-left u) dt))
    (when (or (<= (unit-way-left u) 0.0) (and (unit-way u) (< (meters-from up (unit-way u)) 2.5)))
      (call-with-values (lambda () (town-spot crowd-town up))
        (lambda (x y)
          (let* ((half (plan-half (crowd-plan crowd))) (lost? (and (not (unit-sees? u)) (or (not (hunt-last hunt)) (< (meters-from up last) 35.0))))
                 (goal (call-with-values (lambda () (town-spot crowd-town last)) cons)) (outside? (lambda (x y) (> (max (abs x) (abs y)) half)))
                 ;; Once there, or on the way home, they turn into any street around.
                 (spot (cond ((and (outside? x y) (outside? (car goal) (cdr goal))) #f)
                             ((and lost? (crowd-wander crowd x y (if (hunt-last hunt) (car goal) x) (if (hunt-last hunt) (cdr goal) y) (max 90.0 (search-reach hunt)) (km/rand))) => (lambda (p) p))
                             (else (crowd-way crowd x y)))))
            (unit-way-left-set! u (if lost? 12.0 (+ 0.6 (* 0.6 (unit-roll u)))))
            ;; The streets end at the edge of town, and the rest of the way is over land.
            (unit-way-set! u (and spot (not (and (outside? (car goal) (cdr goal)) (< (+ (abs (- x (car spot))) (abs (- y (cdr spot)))) 3.0))) (road-point spot)))))))
    (if (behind-another? u) 'wait (unit-way u))))
;; Of two in each other's way, the one that set out first goes on.
(define (behind-another? u)
  (let loop ((us (reverse units)))
    (cond ((or (null? us) (eq? u (car us))) #f)
          ((and (road-unit? (car us))
                (let ((gap (minus (unit-up (car us)) (unit-up u))) (near (* 0.7 (+ (unit-size u) (unit-size (car us))))))
                  (and (< (* (planet-radius) (length-of gap)) near) (> (dot gap (unit-heading u)) (* 0.5 (length-of gap)))))) #t)
          (else (loop (cdr us))))))
;; For special hunters: the roof over a spot, and the top of the nearest wall, in meters above the ground.
(define (roofs-near up reach base)
  (let* ((ground (terrain-radius world up)) (w (and crowd (wall-near world up reach (+ ground base 0.5)))))
    (if (not w) (values 0.0 0.0)
        (let ((tall (max 0.0 (- (vector-ref w 2) ground)))) (values (if (< (vector-ref w 0) 0.0) tall 0.0) tall)))))

(define (update-army! dt)
  (update-hunt! dt)
  (when (> (- now hurt-at) calm-seconds) (set! health (min 100.0 (+ health (* 3.0 (stats-regen player-stats) (prog-mult 'regen) dt)))))
  ;; Reinforcements come from out of view, and units left far behind go home. So do all of them once it is over.
  (set! units
    (let ((far (cos (min pi (/ (hunt-reach) (planet-radius))))) (over? (eq? 'unseen (hunt-mood hunt))))
      (filter-list (lambda (u)
                     (or (memq u mission-foes) ; these stay until it is over
                      (not (or (< (dot (unit-up u) (frame-up frame)) far)
                               (and over? (can-hide? height) (not (unit-sees? u)) (> (meters-from (unit-up u) (frame-up frame)) 60.0) (not (and cam (on-screen? (unit-point u) (unit-size u)))))))))
                   units)))
  (when (and (not enemies-frozen?) (not flight) (not yard) (> now next-unit) (< (length units) (hunt-force hunt alert #f)))
    (set! next-unit (+ now 0.4)) ; if nothing suits, try again soon
    (send-help!))
  (unless enemies-frozen?
    (let ((high (- feet (ground-here))))
      (for-each (lambda (u)
                  (let ((attack (unit-step! u (if (unit-sees? u) (frame-up frame) (goal-for u)) height (foe-time dt) sea-at? (> (turns-left) 0) (unit-sees? u)
                                            (if (besieging? u) 'wait (and crowd (road-unit? u) (route! u dt))) roofs-near (if (eq? 'seen (hunt-mood hunt)) high 0.0))))
                    (cond ((or (not attack) escaping?) #f)
                          ((eq? attack 'stomp) (stomp! u))
                          ((eq? attack 'swipe) (swipe! u))
                          (else (shoot! u)))))
                units)))
  ;; Mechs and ships much longer than the kaiju is tall are too big to trample.
  (unless (or airborne? sewer?)
    (crush-units-if! unit-blow
                     (lambda (u d)
                       (and (not (memq (unit-kind u) '(mech hunter))) (< (unit-size u) (* 1.5 height)) (< (unit-top u) (* 0.3 height))
                            (< (* (planet-radius) (sqrt (dot d d))) (+ (* 0.25 height) (* 0.5 (unit-size u))))))
                     (frame-up frame)
                     'trample))
  (unless enemies-frozen? (update-shells! (foe-time dt))))

;; How many more of them may begin an attack.
(define (turns-left)
  (attacks-left (+ (length (filter-list unit-attack units)) (if (and foe-throw (unit? (vector-ref foe-throw 1))) 1 0))
                (and (rival-standing?) (eq? 'fight (rival-mood rival)))))

(define shell-seconds 1.6)
(define (shoot! u)
  (let* ((up (unit-up u)) (size (unit-size u)) (side (cross (unit-heading u) up)) (kind (unit-kind u))
         (from (lambda (x z) (add (unit-point u z) (scale side (* x size))))))
    (case kind
      ;; One shell on target and one to either side, for whoever sidesteps.
      ((destroyer)
       (let* ((deck (from 0.0 0.3)) (across (normalize (cross (add (body-point) (scale deck -1.0)) up))))
         (for-each (lambda (x) (launch! deck (add (body-point) (scale across (* x height))) kind 0.25)) '(-0.6 0.0 0.6))))
      ((mech) (for-each (lambda (x) (launch! (from x 0.85) (body-point) kind 0.0)) '(-0.32 0.32)))
      (else (launch! (from 0.0 0.3) (body-point) kind (if (eq? kind 'soldier) 0.06 0.0))))))
;; A special hunter lashes out at what is within its reach, on the ground or on a wall.
(define (swipe! u)
  (play! swing-sound 0.4 0.9)
  (when (and (< (meters-from (frame-up frame) (unit-up u)) (* 0.8 (+ (unit-size u) (* 0.4 height)))) (< (abs (- feet (length-of (unit-point u)))) (* 0.8 (unit-size u))))
    (hurt! (hit-damage 'hunter height) #f (minus (unit-up u) (frame-up frame)))))
;; `arc` is how high the shell rises on the way, as a fraction of the distance.
(define (launch! from to kind arc)
  (let* ((gap (add to (scale from -1.0))) (far (sqrt (dot gap gap)))
         ;; Shells take about a second to arrive, so moving targets dodge them.
         (seconds (max 0.7 (min 1.2 (/ far 70.0))))
         (fall (scale (normalize from) (/ (* -8.0 arc far) (* seconds seconds)))))
    (set! shells (cons (vector from (add (scale gap (/ 1.0 seconds)) (scale fall (* -0.5 seconds))) now kind fall) shells))
    (when (>= now next-shot-sound)
      (set! next-shot-sound (+ now 0.15))
      (play! shot-sound 0.25))))
;; A shockwave along the ground, cleared by being a little way up.
(define (stomp! u)
  (puff! (unit-point u) (/ (stomp-radius u) 1.9))
  (play-sfx! 'land land-sound 0.7 0.7 "[THUD]")
  (when (and (< (meters-from (frame-up frame) (unit-up u)) (stomp-radius u))
             (not (and airborne? (> (altitude) (* 0.15 height)))))
    (set! shake 0.4)
    (hurt! (* 1.6 (hit-damage 'mech height)) #f (minus (unit-up u) (frame-up frame)))))
(define next-shot-sound 0.0)
(define (body-point) (if flight (my-spot) (scale (frame-up frame) (+ feet (* 0.45 height)))))

(define (update-shells! dt)
  (let loop ((ss shells) (out '()))
    (if (null? ss)
        (set! shells out)
        (let* ((s (car ss)) (p (add (vector-ref s 0) (scale (vector-ref s 1) dt)))
               (d (add p (scale (body-point) -1.0))))
          (vector-set! s 0 p)
          (vector-set! s 1 (add (vector-ref s 1) (scale (vector-ref s 4) dt)))
          (cond ((< (dot d d) (square (* 0.32 height)))
                 (puff! p (* 0.12 height))
                 (hurt! (hit-damage (vector-ref s 3) height) #f (scale (vector-ref s 1) -1.0))
                 (loop (cdr ss) out))
                ((or (> (- now (vector-ref s 2)) shell-seconds)
                     (< (dot p p) (square (- (terrain-radius world (normalize p)) 1.0))))
                 (loop (cdr ss) out))
                (else (loop (cdr ss) (cons s out))))))))

;; Slipping a blow in the middle of a dodge or a dash slows every enemy for a while.
(define (slow-blink!)
  (when (and (knows? 'slow-blink) (>= now foes-slow-until) (not down-until))
    (set! foes-slow-until (+ now 3.0))
    (play-sfx! 'chime chime-sound 0.4 0.5 "[SLOW BLINK]")))
;; Optional: whether it was a rival's claws or tail, and the way it came from, for a shield to stop it.
(define (hurt! damage . opt)
  (when (and (< now safe-until) (not sewer?)) (slow-blink!))
  (unless (or down-until god? sewer? (< now safe-until))
    (let* ((melee? (and (pair? opt) (car opt)))
           (damage (if (and (pair? opt) (pair? (cdr opt))) (shield! damage (cadr opt)) damage))
           (scaled (* damage (stats-damage-taken player-stats) (prog-mult 'damage-taken)
                      (if melee? (stats-rival-melee-taken player-stats) 1.0))))
      (set! hurt-at now)
      (set! health (max 0.0 (- health scaled)))
      (set! shake (max shake 0.12))
      (when feast (interrupt-feast! damage))
      (when (= health 0.0)
        (set! down-until (+ now 3.0))
        (set! move #f)
        (set! queued #f)
        (stop-moving!)
        (set! gliding? #f)
        (play! land-sound 0.8 0.7)
        (say! (cond ((and flight (gone? trip-from)) "You drift away and lose some growth.")
                    (flight (string-append "You are pulled back to " (planet-name trip-from) " and lose some growth."))
                    (mission "You collapse and burrow away, back to the last checkpoint.")
                    (else "You collapse, burrow away, and lose some growth."))
              4.5)))))

;; -- The rival --------------------------------------------------------------------------------

(define (rival-standing?) (and rival (not (eq? (rival-mood rival) 'dead))))

;; "GORRAK, TYRANT OF HOME", or `stray` for a rival without a name.
(define (rival-title stray) (if (rival-apex rival) (apex-name (rival-apex rival)) stray))

(define (wound-rival! power)
  (define phase (rival-phase rival))
  (define felled? (rival-hurt! rival (blow (* power (combo-bonus (current-streak))) height (rival-height rival)) now))
  (count-hit!)
  (when (and (not felled?) (> (rival-phase rival) phase))
    (set! shake 0.4)
    (play-sfx! 'roar roar-sound 0.9 0.75 "[ROAR]")
    (say! (if (= (rival-phase rival) 2)
              "THE PRIME PROGENITOR IS ENRAGED! Jump over its shockwaves."
              "THE PRIME PROGENITOR IS DESPERATE! It hardly stops to breathe.")
          5.0))
  (when felled?
    (foe-falls! rival)
    (set! campaign (campaign-add campaign 'rivals 1))
    (when (and (rival-apex rival) (not (rival-boss? rival))) (set! campaign (campaign-mark campaign 'rulers here)))
    (set! rival-fell now)
    (set! shake 0.6)
    (freeze!)
    (puff! (scale (rival-up rival) rival-feet) (* 0.8 (rival-height rival)))
    (play! land-sound 0.9 0.6)
    (play-sfx! 'roar roar-sound 0.8 0.7 "[ROAR]")
    (say! (string-append (rival-title "Your rival") " falls! Walk over it to devour it.") 5.0)))

;; The Prime Progenitor waits on Frost, behind its warden, for a kaiju in that stage. Anything that can get there is.
(define frost 2)
(define (progenitor-due?)
  (and (not yard) (= here frost) (>= height (stage-start 'frost)) (campaign-marked? campaign 'rulers frost) (not (campaign-ref campaign 'won))))
;; A planet's ruler turns up until it has fallen once. After that, strays move in.
(define (next-apex)
  (cond ((progenitor-due?) prime-progenitor)
        ;; One that fell but got away uneaten comes back, since nobody else has its move.
        ((and (campaign-marked? campaign 'rulers here) (let ((m (ruler-move here))) (or (not m) (knows? (move-id m))))) #f)
        (else (apex-for here))))
;; Out of view in any direction, or `meters` straight ahead.
(define (spawn-rival! apex . opt-meters)
  (let ((a (if (pair? opt-meters) facing (km/rand-range 0.0 (* 2.0 pi))))
        (meters (if (pair? opt-meters) (car opt-meters) (+ 500.0 (* 14.0 height)))))
    (set-rival-build! (if apex (apex-build apex) (pick-rival-build)))
    (set! rival-slow-until -100.0)
    (set! rival (make-rival (frame-walk frame (sin a) (cos a) (min (if (pair? opt-meters) 3.0 2.2) (/ meters (planet-radius))))
                            (* height (if apex (apex-scale apex) (km/rand-range 0.8 1.25)))
                            apex))
    (set! rival-feet (footing-at (rival-up rival) (rival-height rival)))
    (play-sfx! 'roar roar-sound 0.65 0.9 "[ROAR]")
    (say! (cond ((rival-boss? rival) "THE PRIME PROGENITOR, source of the eggs, has woken. Follow the purple arrow.")
                (apex (string-append (apex-name apex) " rules here. Follow the purple arrow."))
                (else "Another kaiju is on your planet. Follow the purple arrow."))
          6.0)))

;; A creature from the local rival pool, or the planet's own rival if the pool is empty.
(define (pick-rival-build)
  (let* ((pool (load-rival-pool)) (n (length pool)))
    (if (= n 0)
        (rival-build-for here)
        (decode-build (list-ref pool (min (- n 1) (exact (floor (* n (km/rand))))))))))

(define (update-rival! dt)
  (when (progenitor-due?)
    ;; It doesn't wait its turn, but lets the kaiju finish a fight or a meal.
    (set! next-rival (min next-rival (+ now 30.0)))
    (when (and rival (not (rival-boss? rival)) (eq? (rival-mood rival) 'roam)) (spawn-rival! prime-progenitor)))
  (when (and (not rival) (not enemies-frozen?) (not yard) (>= height rival-stage) (> now next-rival)) (spawn-rival! (next-apex)))
  (when rival
    (let* ((before (rival-mood rival)) (h (rival-height rival))
           (eff-dt (* (foe-time dt) (if (< now rival-slow-until) (if (knows? 'deep-chill) 0.35 0.55) 1.0)))
           (strike (and (not enemies-frozen?) (rival-step! rival (and (not down-until) (not escaping?) (frame-up frame)) height (km/rand) eff-dt (build-claws rival-build))))
           (gap (meters-from (frame-up frame) (rival-up rival))))
      (set! rival-feet (+ (footing-at (rival-up rival) (rival-height rival)) (rival-lift rival)))
      (when (and (eq? before 'roam) (eq? (rival-mood rival) 'fight))
        (play-sfx! 'roar roar-sound 0.75 1.0 "[ROAR]")
        (say! (string-append (rival-title "Your rival") " attacks! Jump over its claws and tail.") 4.0))
      (when strike (rival-strike! strike eff-dt))
      ;; It walks through whatever is in the way, however tall.
      (when (and (< gap (* 16.0 height)) (not (rival-aloft? rival)))
        (topple-if! (lambda (n) (touching? n (rival-up rival) (* 0.25 h))) (* 5.0 dt) (rival-up rival) (* 0.35 h)))
      (cond ((and (eq? (rival-mood rival) 'dead) (> (- now rival-fell) 1.2) (not (rival-aloft? rival)))
             (cond ((and (not airborne?) (not down-until) (< gap (* 0.35 (+ height h)))) (devour-rival!))
                   ((and (> (- now rival-fell) 90.0) (not (rival-boss? rival))) (lose-rival! rival-gap))))
            ;; One the player has far outgrown, or shrunk away from, makes room for a better match.
            ((or (> h (* 4.0 height)) (and (< h (* 0.3 height)) (> gap (* 9.0 height)))) (lose-rival! 5.0))))))

(define (lose-rival! seconds)
  (set! rival #f)
  (set! next-rival (+ now seconds)))

(define (devour-rival!)
  ;; A planet's own ruler, and the Prime Progenitor, can only be devoured once.
  (if (rival-apex rival)
      (claim-reward! 'ruler 1.0)
      (claim-reward! 'rival (* (reward (rival-height rival) height) (prog-mult 'rival-reward))))
  (set! health 100.0)
  (set! bite-until (+ now 0.25))
  (gore-coat! gore 'jaws 1.0)
  (gore-coat! gore 'claws 0.9)
  (gore-crush! gore (scale (rival-up rival) rival-feet) (rival-up rival) (forward)
               (* 0.65 (rival-height rival)) 8 'rival height gore-wall-at now km/rand-range gore-seen?)
  (play-gore-sfx! 'crunch)
  (play! eat-sound 0.8 0.7)
  (say! (string-append "You devour " (rival-title "your rival") " and grow!") 4.0)
  (advance-world-quest! 'rival-challenge)
  (let ((boss? (rival-boss? rival)) (m (and (rival-apex rival) (not (rival-boss? rival)) (ruler-move here))))
    (when (and m (not (knows-move? campaign (move-id m))))
      (set! campaign (campaign-mark campaign 'moves (move-id m)))
      (learned! (move-id m)))
    (lose-rival! rival-gap)
    (when boss?
      (set! campaign (campaign-win campaign))
      (autosave!)
      (open-victory!))))

;; How far ahead of it the middle of its blow is, and how far that reaches, in its body heights.
(define (rival-spot kind) (strike-spot (build-claws rival-build) kind #f))
(define (rival-strike! kind dt)
  (let*-values (((h) (rival-height rival)) ((fr) (rival-frame rival)) ((ahead-of arm-reach) (rival-spot kind))
                ((len-m wid-m) (values (stats-breath-length rival-stats) (stats-breath-width rival-stats))))
    (call-with-values (lambda () (bearing fr (frame-up frame)))
      (lambda (side front)
        ;; Roofs are no refuge, only being in the air.
        (when (and (strike-hits? kind (/ side h) (/ front h) (if airborne? (/ (altitude) h) 0.0) (/ (* body-radius height) h) (if (eq? kind 'fire) len-m ahead-of) (if (eq? kind 'fire) wid-m arm-reach))
                   (or (>= now safe-until) (begin (slow-blink!) #f)))
          (when (and (eq? kind 'fire) (stats-frost-slow? rival-stats)) (set! player-slow-until (+ now 1.5)))
          (unless (or (eq? kind 'fire) down-until) (freeze!))
          (hurt! (* (strike-damage kind h height) (if (eq? kind 'fire) dt 1.0)) (not (eq? kind 'fire)) (minus (rival-up rival) (frame-up frame)))
          (when (and (eq? kind 'launch) (not down-until)) (set! move #f) (go-up!)))))
    (if (eq? kind 'fire)
        (let ((up (rival-up rival)) (f (frame-ahead fr)) (r (frame-right fr)) (k (/ (planet-radius) h)))
          (emit-flames! up rival-feet h f r (build-breath rival-build) len-m wid-m)
          (scorch! (build-breath rival-build) fr 0.0 1.0 h len-m dt)
          (burn-crowd! up h f r (build-breath rival-build) 0.0 0.0 len-m wid-m #f)
          (topple-if! (lambda (n)
                        (let ((d (add (node-center n) (scale up -1.0))))
                          (in-flames-scaled? (* k (dot d r)) (* k (dot d f)) (/ (collision-radius n) h) len-m wid-m)))
                      (* 2.5 (stats-breath-power rival-stats) dt)))
        (let ((spot (if (memq kind '(claw launch)) (frame-up (frame-walk fr 0.0 1.0 (/ (* ahead-of h) (planet-radius)))) (rival-up rival))))
          (if (eq? kind 'stomp)
              (begin
                (set! shake (max shake 0.5))
                (puff! (scale (rival-up rival) rival-feet) (/ (* stomp-reach h) 1.9)) ; dust spreads to 1.9 times its size
                (play-sfx! 'land land-sound 0.9 0.6 "[SHOCKWAVE]"))
              (play! swing-sound 0.4 0.7))
          (let ((reach (* (case kind ((claw launch) arm-reach) ((tail) (tail-reach)) (else stomp-reach)) h)))
            (topple-if! (lambda (n) (touching? n spot reach)) 0.5 spot reach))))))

;; Bring down everything `doomed?` by `share` of its size, and clear what's left. Buildings are hit with that
;; share of the rival's height, within `reach` meters of `spot`, or in the middle if those are left out.
(define (topple-if! doomed? share . opt)
  (for-each
   (lambda (n)
     (when (and (doomed? n) (breakable? n))
       (smash! n (if (pair? opt) (car opt) (node-center n)) (if (pair? opt) (cadr opt) (* 0.5 (rival-height rival))) rival-feet (+ rival-feet (* 1.1 (rival-height rival)))
               (* share (rival-height rival))))
     (when (and (doomed? n) (not (breakable? n)) (not (thing-eaten? (node-thing n))))
       (let* ((t (node-thing n)) (full (thing-full-height t)) (tall (thing-height t))
              (fell? (lower! n (- tall (* share (max full (rival-height rival)))))))
         (when (< (thing-height t) (* 0.15 full))
           (node-eat! n now)
           (thing-changed! n)
           (cond (fell? #f)
                 ((> full (* (tuned 'crush-ratio) height)) (collapse! n (max 0.0 tall)))
                 (else (puff! (thing-point n 0.0) (collision-radius n))))))))
   things)
  (set! things (remove-eaten things)))

;; Back on the ground, whatever was going on.
(define (come-to-rest!)
  (set! flight #f)
  (set! rocks '())
  (stop-feast!)
  (set! selected-dest #f)
  (set! space-enc #f)
  (set! space-enc-hurt-at -100.0)
  (set! space-enc-event #f)
  (set! horror #f)
  (set! held-rock #f)
  (set! dive #f)
  (set! view-from #f)
  (set! swim-lean 0.0)
  (set! spaciness 0.0)
  (set! space-pull 0.0)
  (set! airborne? #f)
  (set! perched? #f)
  (set! sewer? #f)
  (set! hunt (make-hunt)) ; nobody knows it here
  (set! caller #f)
  (set! escaping? #f)
  (set! gliding? #f)
  (set! rise 0.0)
  (set! air-rate 1.0)
  (set! move #f)
  (set! queued #f)
  (set! chain 0)
  (set! combo-until 0.0)
  (set! air-hits 0)
  (set! streak 0)
  (set! streak-until -100.0)
  (set! safe-until -100.0)
  (set! next-dodge -100.0)
  (set! target #f)
  (stop-moving!))
(define (stop-moving!)
  (set! charge 0.0)
  (set! asked #f)
  (set! left-edge-at #f)
  (set! wall #f)
  (set! no-grip-until -100.0)
  (set! corner-turn 0.0)
  (set! wall-tilt 0.0)
  (set! drift #(0.0 0.0 0.0))
  (set! dash-left 0.0)
  (set! dashed? #f)
  (set! hard-left 0.0)
  (set! roll-left 0.0)
  (set! squash 0.0)
  (set! bend no-bend)
  (set! lag 0.0))

(define (wake-up!)
  (release-latches!)
  (cond (yard (reset-yard!)) ((and mission (not flight)) (retry-step!)) (else (wake-at-egg!))))
(define (wake-at-egg!)
  (when flight (set-foot-on! trip-from))
  (set! height (height-after-defeat height))
  (set! meal 0.0)
  (wake-at! (world-start world))
  (when (gone? here) (go-adrift!)))
;; In space, just off `here`, or off what is left of it.
(define (go-adrift!)
  (set! feet (flight-radius))
  (set! airborne? #t)
  (set! things '())
  (leave-planet! 0.0)
  (set! space-pull 1.0)
  (set! spaciness 1.0))
(define (wake-at! spot)
  (set! down-until #f)
  (come-to-rest!)
  (set! starmap-open? #f)
  (set! molt-open? #f)
  (set! comfort-open? #f)
  (set! frame spot)
  (set! health 100.0)
  (set! fire full-gauge)
  (set! alert 0.0)
  (set! units '())
  (set! shells '())
  (lose-rival! 30.0)
  (set! rival-slow-until -100.0)
  (set! player-slow-until -100.0)
  (set! feet (ground-here))
  (set! footing feet)
  (rest-camera!))
;; Behind the kaiju, with no memory of where it was.
(define (rest-camera!)
  (set! boom 100.0)
  (set! hurry 0.0)
  (set! pace-share 0.0)
  (set! eye-line feet)
  (update-camera! 0.0))

;; Takes a step, unless something is in the way. Then it returns the direction back out of it.
(define (try-walk! mx my angle)
  (let ((old frame))
    (set! frame (frame-walk frame mx my angle))
    (let* ((out (blocked? (frame-up old))) (out (if (and out (not sewer?) (ram!)) (blocked? (frame-up old)) out)) (out (and (not (and (> dash-left 0.0) (not sewer?) (knows? 'slip))) out)))
      (when out (set! frame old))
      out)))
;; The same, but slides along whatever is in the way.
(define (slide-walk! mx my angle)
  (let ((out (try-walk! mx my angle)))
    (when out
      (let* ((way (sideways mx my)) (along (add way (scale out (- 0.02 (dot way out)))))
             (x (dot along (frame-right frame))) (y (dot along (frame-ahead frame))) (share (sqrt (+ (* x x) (* y y)))))
        (when (> share 0.03) (try-walk! (/ x share) (/ y share) (* share angle)))))
    out))

(define (turn-toward from to rate dt)
  (let ((turn (- to from)))
    (ease from (- to (* 2.0 pi (round (/ turn (* 2.0 pi))))) rate dt)))

;; Full speed, in meters a second.
(define (on-sea?) (and (not airborne?) (not perched?) (sea-at? (frame-up frame))))
(define (top-speed) (* (if sewer? 0.7 1.0) (if (riding?) (tuned 'board-speed) 1.0) (sprint-speed height) (stats-walk player-stats) (prog-mult 'walk) (if (< now player-slow-until) 0.8 1.0)
                      (if (and (on-sea?) (knows? 'wave-runner)) 1.5 (- 1.0 (* (wading) (- 1.0 (by-size 'wading)))))))
;; Where the movement keys point, right and ahead, as a unit vector. Both are 0 with none held.
(define (steering)
  (let* ((x (key-axis 97 100)) (y (key-axis 115 119)) (len (sqrt (+ (* x x) (* y y)))))
    (if (> len 0.0) (values (/ x len) (/ y len)) (values 0.0 0.0))))

(define (walk! dt)
  (define top (top-speed))
  (define was drift)
  (define fwd (forward))
  (call-with-values steering
    (lambda (mx my)
      (define steer? (not (= 0.0 mx my)))
      (when (and steer? (> hard-left 0.0) (not airborne?) (not move)) (roll! mx my top))
      (when (= dash-left 0.0)
        (let* ((mx (if (and gliding? (not steer?)) (sin facing) mx)) (my (if (and gliding? (not steer?)) (cos facing) my)) ; a glide carries on ahead
               (steer? (or steer? gliding?))
               (pace (cond (gliding? (max (going) (* top (glide 'speed))))
                           (airborne? (max (going) (* (if (sprinting?) 1.0 (tuned 'walk-share)) top)))
                           ((or (sprinting?) (> roll-left 0.0)) top)
                           (else (* (tuned 'walk-share) top)))))
          (call-with-values (lambda () (run-step (dot drift (frame-right frame)) (dot drift (frame-ahead frame)) (* pace mx) (* pace my) top height airborne? steer? dt))
            (lambda (vx vy) (set! drift (sideways vx vy))))))
      ;; Attacks and fire keep their aim while walking.
      (when (and steer? (not move) (not target) (not (gauge-burning? fire)))
        (set! facing (turn-toward facing (atan mx my) (by-size 'turning) dt)))))
  (let ((pace (going)) (hardest (/ (* top dt) (by-size 'stopping))) (change (minus drift was)))
    (set! pace-share (clamp (/ pace (sprint-speed height)) 0.0 1.0))
    (step-along! (min pace top) dt)
    (bend-body! (/ (dot drift fwd) top) (/ (dot change fwd) hardest) (/ (dot change (rightward)) hardest) dt)
    (when (and (vaulting?) (not sewer?)) (barge!))
    ;; Big jumps play faster than real time, but not all of that goes into the distance they cover.
    (coast! (* pace (if (> dash-left 0.0) (min dt dash-left) (* dt (min air-rate (tuned 'air-steer))))))
    (when (> dash-left 0.0)
      (if (> dash-left dt) (set! dash-left (- dash-left dt)) (end-dash!)))))

;; Moves the legs, with a sound for each foot that comes down. Heavy ones take longer strides.
(define (step-along! pace dt)
  (define before (floor (/ stride pi)))
  (set! stride (+ stride (if (riding?) 0.0 (/ (* dt (stride-rate (/ pace height))) (by-size 'stride)))))
  (unless (or (and airborne? (not wall)) (= before (floor (/ stride pi))))
    (play! step-sound (clamp (* 0.1 (expt (/ height min-height) 0.25)) 0.1 0.4))
    (unless (or wall (riding?))
      (let* ((even-step? (even? (exact (floor (/ stride pi)))))
             (foot-up (frame-up (frame-walk frame (* (if even-step? 0.17 -0.17) (cos facing))
                                            (* (if even-step? -0.17 0.17) (sin facing))
                                            (/ height (planet-radius))))))
        (when (and (not sewer?) (<= (water-depth world foot-up) (* 0.02 height)))
          (trample-at! foot-up (* 0.85 (swallow-reach)) #f)
          (gore-foot-step! gore (if even-step? 'right 'left)
                           (scale foot-up feet) foot-up (forward) (* 0.14 height)
                           now km/rand-range gore-seen?))
        (stamp! foot-up 1.0)))))
;; A foot, or a whole body, comes down at `spot`, `weight` times as hard as a footstep. A light one only splashes.
(define (stamp! spot weight)
  (define much (* weight (by-size 'footfall)))
  (define water? (> (water-depth world spot) (* 0.02 height)))
  (when (or water? (> much 0.0))
    (puff! (scale spot (if water? (terrain-radius world spot) feet)) (* height (if water? (+ 0.1 (* 0.12 (min 2.0 much))) (* 0.22 (min 2.0 much)))) (if water? foam dust)))
  (when (> much 0.0)
    (set! shake (max shake (min 0.6 (* 0.2 much))))
    (play! land-sound (min 0.8 (* 0.4 much)) 0.75)
    (unless perched? (tremble! spot (* height (+ 0.2 (* 0.2 (min 2.0 much)))) (footfall-force height weight)))))
(define foam '#(214 234 240))
;; Breaks what is too tall to eat within `reach` meters of a foot, near the ground, if it comes down hard enough.
(define (tremble! spot reach force)
  (when (>= force (tuned 'wall-strength))
    (scare! spot (* 4.0 height))
    (crush-units! spot reach 0.5 (/ (* unit-blow force) height))
    (for-each (lambda (n)
                (when (and (breakable? n) (touching? n spot reach) (> (roof-radius n) (+ feet (knee))))
                  (smash! n spot reach feet (+ feet (* 0.3 height)) force)))
              (close-things))))

;; Moves `meters` the way it drifts, in steps short enough not to skip over anything. What is in the
;; way takes only the speed that went into it.
(define (coast! meters)
  (define steps (max 1 (min 8 (exact (ceiling (/ meters (* 0.3 height)))))))
  (do ((i 0 (+ i 1))) ((or wall (= i steps)))
    (let* ((vx (dot drift (frame-right frame))) (vy (dot drift (frame-ahead frame))) (v (sqrt (+ (* vx vx) (* vy vy)))))
      (when (> v (* 1e-6 height))
        ;; Once outgrown, a planet stops spinning any faster underfoot.
        (let ((out (slide-walk! (/ vx v) (/ vy v) (/ meters steps (max feet height)))))
          (set! drift (sideways vx vy))
          (when out
            (unless (and (not sewer?) (catch-wall! out))
              (set! drift (minus drift (scale out (min 0.0 (dot drift out))))))))))))

;; -- On a wall ------------------------------------------------------------------------------
;; (kaiju walls) says how it moves there. Here is what it can hold onto.

;; The faces of everything it could climb around `up`. Cliffs and creatures can add theirs.
(define (faces-at up feet)
  (define gap (wall-gap height))
  ;; A sprint carries it over holes in a wall up to about a body and a half high. Without one it climbs into them.
  (define reach (+ feet (* (if (sprinting?) 2.5 0.95) height)))
  (let loop ((ns (close-things)) (out '()))
    (if (null? ns) out
        (let ((t (node-thing (car ns))))
          (loop (cdr ns)
                (if (or (thing-flimsy? t) (food? t)) out
                    (let parts ((ps (node-parts (car ns))) (out out))
                      (if (null? ps) out
                          (let ((n (car ps)))
                            (parts (cdr ps)
                                   (if (and (< (node-radius n) reach) (< (distance-from up n) (+ (* 1.5 (collision-radius n)) (* 2.0 gap))))
                                       (call-with-values (lambda () (barrier-up n up feet gap))
                                         (lambda (depth way)
                                           (if (and (> depth gap) (> (node-radius n) feet)) out ; a ceiling
                                               (cons (face (level-out way up) depth (roof-at n up)) out))))
                                       out)))))))))))
(define (level-out way up) (normalize (minus way (scale up (dot way up)))))
;; Where the keys point, as a unit direction over the ground, or #f. While the camera is still coming around a
;; corner, they already work as if it had.
(define (steering-way)
  (call-with-values steering
    (lambda (mx my)
      (and (not (= 0.0 mx my))
           (let ((c (cos corner-turn)) (s (sin corner-turn))) (sideways (+ (* mx c) (* my s)) (- (* my c) (* mx s))))))))

;; Takes hold of what it ran into, if it steers into it at a sprint, or in midair at any speed. Returns whether it did.
(define (catch-wall! blocked)
  (define up (frame-up frame))
  (define way (steering-way))
  (define f
    (and way (or airborne? (sprinting?)) (not escaping?) (not (eq? move 'slam)) (>= now no-grip-until)
         (> (- (ceiling-here (+ feet height)) feet) height) ; not in a room too low to climb in
         (pick-face (faces-at up feet) (+ feet (step)) (wall-slack height)
                    (lambda (f) (if (and (grips? way (face-out f)) (> (dot blocked (face-out f)) 0.7)) (- (dot way (face-out f))) 0.0)) 0.0)))
  (and f
       (let ((right (wall-right up (face-out f))))
         (end-dash!)
         (set! rise (catch-speed (- (dot drift (face-out f))) rise))
         (set! drift (scale right (dot drift right)))
         (set! wall (face-out f))
         (when (riding?) (rubble-form-set! (held-piece) 'carry)) ; it climbs with the board in its hands
         (set! wall-out wall)
         (set! wall-way up)
         (set! airborne? #t)
         (set! perched? #f)
         (set! gliding? #f)
         (set! dashed? #f)
         (set! left-edge-at #f)
         (set! air-rate 1.0)
         (set! hard-left 0.0)
         (set! roll-left 0.0)
         #t)))
(define (let-go!)
  (when wall
    (end-dash!)
    (set! wall #f)
    (set! corner-turn 0.0)
    (set! no-grip-until (+ now 0.3))
    (set! air-rate (falling-rate))))

;; A frame on a wall. It runs at a sprint, climbs without one, and hangs on with no keys held.
(define (cling! dt)
  (define up (frame-up frame))
  (define top (* (top-speed) (if (knows? 'cliff-runner) 1.5 1.0)))
  (define way (steering-way))
  (define pace (* top (if (sprinting?) 1.0 (tuned 'climb-share))))
  (define was-along (dot drift (wall-right up wall)))
  (define was-rise rise)
  (define most (ceiling-here (+ feet height)))
  (call-with-values (lambda () (if way (wall-share way up wall) (values 0.0 0.0)))
    (lambda (side into)
      (define along was-along)
      (when (= dash-left 0.0)
        (call-with-values (lambda () (run-step was-along rise (* pace side) (* pace into) top height #f (and way #t) dt))
          (lambda (a r) (set! along a) (set! rise r))))
      (let* ((speed (sqrt (+ (square along) (square rise)))) (time (if (> dash-left 0.0) (min dt dash-left) dt))
             (steps (max 1 (min 12 (exact (ceiling (/ (* speed time) (* 0.3 height))))))) (hardest (/ (* top dt) (by-size 'stopping))))
        (set! pace-share (clamp (/ speed (sprint-speed height)) 0.0 1.0))
        (step-along! (min speed top) dt)
        (when (> speed (* 0.05 top))
          (set! wall-way (toward wall-way (add (scale (wall-right up wall) (/ along speed)) (scale up (/ rise speed))) dt)))
        (bend-body! (/ speed top) (/ (- speed (sqrt (+ (square was-along) (square was-rise)))) hardest) 0.0 dt)
        (let loop ((i 0) (along along))
          (when (and wall (< i steps))
            (call-with-values (lambda () (wall-step frame feet wall along rise way (/ time steps) height (knee) faces-at))
              (lambda (what fr new-feet out new-along new-rise turn)
                (set! frame fr)
                (set! rise new-rise)
                (set! wall out)
                (set! drift (scale (wall-right (frame-up fr) out) new-along))
                (set! corner-turn (+ corner-turn turn))
                (case what
                  ((hold) (set! feet new-feet) (reach-floor!))
                  ((over) (go-over! new-feet))
                  (else (set! feet new-feet) (let-go!) (set! no-grip-until -100.0)))
                (loop (+ i 1) new-along))))))))
  (when wall
    (when (and (> rise 0.0) (> feet most)) (set! feet most) (set! rise 0.0))
    (set! wall-out (toward wall-out wall dt))
    (set! facing (turn-toward facing (atan (- (dot wall (frame-right frame))) (- (dot wall (frame-ahead frame)))) (by-size 'turning) dt)))
  (let ((turn (* corner-turn (- 1.0 (exp (* -6.0 dt))))))
    (turn-view! turn)
    (set! corner-turn (- corner-turn turn)))
  (when (> dash-left 0.0)
    (if (> dash-left dt) (set! dash-left (- dash-left dt)) (end-dash!))))

;; The direction `from`, turned a frame's worth closer to `to`.
(define (toward from to dt)
  (let ((v (add from (scale (minus to from) (- 1.0 (exp (* -16.0 dt))))))) (if (> (dot v v) 0.01) (normalize v) to)))

;; Back on its feet at the bottom of the wall, or on whatever stands there. Running down leads into a run away from it.
(define (reach-floor!)
  (let ((floor (floor-below feet)))
    (when (<= feet floor)
      (set! feet floor)
      (when (<= rise 0.0)
        (set! drift (add drift (scale wall (- rise))))
        (stand-from-wall!)))))
;; Onto the top, at the speed it came up.
(define (go-over! top)
  (define in (scale wall -1.0))
  (set! drift (add drift (scale in (max 0.0 rise))))
  (set! frame (frame-walk frame (dot in (frame-right frame)) (dot in (frame-ahead frame)) (/ (- (wall-gap height) (* 0.05 height)) (planet-radius))))
  (set! lag (+ lag (- top feet)))
  (set! feet top)
  (stand-from-wall!))
(define (stand-from-wall!)
  (let-go!)
  (set! no-grip-until -100.0)
  (set! airborne? #f)
  (set! perched? (> feet (+ (ground-here) 0.01)))
  (set! rise 0.0)
  (set! air-rate 1.0))

;; A jump off the wall, once `jump!` has set how fast it goes up. Steering into the wall, it leaps on up it.
(define (spring-off! was-rise)
  (let ((way (steering-way)) (out wall))
    (call-with-values (lambda () (wall-leap rise was-rise (if way (- (dot way out)) 0.0) (top-speed)))
      (lambda (away up)
        (let ((rate air-rate))
          (let-go!)
          (set! air-rate rate))
        (set! drift (add drift (scale out away)))
        (set! rise up)))))
;; Z lets go of a wall.
(define (read-let-go-key!)
  (when (and wall (km/key-pressed? 122))
    (set! drift (add drift (scale wall (* 0.1 (top-speed)))))
    (let-go!)
    (set! rise (min 0.0 rise))))

;; At a run, small trees, animals, cars, and the like that are too big to swallow are knocked flat, and then
;; swallowed. Anything else that low can be stood on, so it is vaulted.
(define (barge!)
  (define flat (* 0.9 (tuned 'crush-ratio) height))
  (on-plan (frame-up frame)
    (lambda (x y)
      (for-each (lambda (c)
                  (when (and (not (small-enough? (car-tall c))) (<= (car-tall c) (step)))
                    (car-dent! c (- (car-tall c) flat))
                    (debris! 6 (street-point (car-x c) (car-y c) flat) (* 0.07 height) (car-paint c) (street-radius))))
                (cars-near crowd x y (* 0.6 height)))))
  (for-each (lambda (n)
              (let ((t (node-thing n)))
                (when (and (thing-flimsy? t) (not (food? t)) (<= (thing-height t) (step))
                           (touching? n (frame-up frame) (* 0.6 height)))
                  (lower! n flat))))
            (close-things)))

(define (bend-body! ahead push aside dt)
  (set! squash (ease squash 0.0 (if (> hard-left 0.0) 5.0 14.0) dt))
  (set! lag (ease lag 0.0 24.0 dt))
  (set! bend (ease-bend bend
                        (body-bend (cond (wall 'run) ((and (> dash-left 0.0) (or airborne? (charging?))) 'dash) ((eq? move 'slam) 'slam) (gliding? 'glide) (airborne? 'air) ((> roll-left 0.0) 'roll) (else 'run))
                                   ahead push aside (/ rise (jump-speed height (tuned 'jump-full))) squash (- 1.0 (/ roll-left (by-size 'roll-seconds))))
                        dt))
  (set! hard-left (ease-off hard-left dt))
  (set! roll-left (ease-off roll-left dt)))

;; Out of a hard landing and into a run.
(define (roll! mx my top)
  (set! drift (sideways (* mx (max top (going))) (* my (max top (going)))))
  (set! facing (atan mx my))
  (set! hard-left 0.0)
  (set! roll-left (by-size 'roll-seconds)))

;; Once a jump, or twice, the way the keys point, or else straight ahead. It doesn't fall meanwhile. On a wall it goes
;; along it as often as it likes, or off it unless the keys point sideways. A body heavy enough to charge through
;; walls can learn to do that from a sprint on the ground too, every so often.
(define (read-dash-key!)
  (when (and (km/key-pressed? 120) (= dash-left 0.0)) ; X
    (cond ((not airborne?)
            (when (>= now next-dodge)
              (if (and (can-charge?) (sprinting?) (steering-way) (not (riding?))) (dash!) (dodge!))))
          ((or (eq? dashed? 'twice) (and dashed? (not (knows? 'second-dash))) escaping? (eq? move 'slam)) #f)
          (wall (dash-on-wall!))
          ((knows? 'air-dash) (dash!))
          (else (say-lesson! 'air-dash)))))
;; On the ground it is a dodge: a roll the way the keys point, or a hop back without them. It breaks off an attack, but
;; not the combo.
(define (dodge!)
  (call-with-values steering
    (lambda (mx my)
      (define still? (= 0.0 mx my))
      (define speed (/ (* (tuned 'dodge-length) height) (tuned 'dodge-seconds)))
      (set! drift (if still? (scale (forward) (- speed)) (sideways (* mx speed) (* my speed))))
      (unless still?
        (set! facing (atan mx my))
        (set! roll-left (by-size 'roll-seconds)))))
  (when move (carry-on!))
  (set! move #f)
  (set! queued #f)
  (set! hard-left 0.0)
  (set! dash-left (tuned 'dodge-seconds))
  (set! safe-until (+ now (tuned 'dodge-safe)))
  (set! next-dodge (+ now (tuned 'dodge-seconds) (tuned 'dodge-rest)))
  (puff! (scale (frame-up frame) feet) (* 0.4 height))
  (play-sfx! 'whoosh whoosh-sound 0.4 1.4 "[DODGE]"))
(define (dash-on-wall!)
  (let* ((way (steering-way)) (right (wall-right (frame-up frame) wall)) (side (if way (dot way right) 0.0)))
    (cond
      ((not (knows? (if (> (abs side) 0.4) 'wall-dash 'air-dash))) (say-lesson! (if (> (abs side) 0.4) 'wall-dash 'air-dash)))
      ((> (abs side) 0.4)
          (set! drift (scale right (if (> side 0.0) (dash-speed height) (- (dash-speed height)))))
          (set! dash-left (by-size 'dash-seconds))
          (set! rise 0.0)
          (play-sfx! 'whoosh whoosh-sound 0.5 1.2 "[WHOOSH]"))
      (else
        (let ((out wall))
          (let-go!)
          (set! facing (atan (dot out (frame-right frame)) (dot out (frame-ahead frame))))
          (launch-dash!))))))
(define (dash!)
  (call-with-values steering
    (lambda (mx my)
      (unless (= 0.0 mx my) (set! facing (atan mx my)))
      (launch-dash!))))
(define (launch-dash!)
  (set! drift (scale (forward) (dash-speed height)))
  (set! dash-left (by-size 'dash-seconds))
  (set! dashed? (if dashed? 'twice #t))
  (set! safe-until (+ now (tuned 'dodge-safe)))
  (unless airborne? (set! next-dodge (+ now dash-left (tuned 'charge-rest))))
  (set! left-edge-at #f)
  (set! rise (max 0.0 rise))
  (puff! (body-point) (* 0.35 height))
  (play-sfx! 'whoosh whoosh-sound 0.5 1.2 "[WHOOSH]"))
;; It comes out of a dash at a sprint.
(define (end-dash!)
  (when (> dash-left 0.0)
    (set! dash-left 0.0)
    (unless airborne? (set! dashed? #f))
    (set! drift (scale drift (min 1.0 (/ (top-speed) (max 1e-9 (going))))))))

(define (jump!)
  (record-skill-use! 'leap)
  (let ((v (jump-speed height (* (jump-bodies charge) (effective-jump-mult)))) (was-rise rise))
    (set! rise v)
    (set! airborne? #t)
    ;; Hills and seas don't count, or the height it takes would change from place to place on worlds with tall ones.
    (set! escaping? (>= v (escape-speed (planet-radius))))
    ;; Jumps turn back at the flight radius, a quarter short of the energy to escape.
    (set! air-rate (air-rate-for feet (min v (* (sqrt 0.75) (escape-speed feet))) feet
                                 (+ (tuned 'hop-seconds) (* charge (- (tuned 'leap-seconds) (tuned 'hop-seconds))))))
    (set! charge 0.0)
    (set! asked #f)
    (set! left-edge-at #f)
    (set! hard-left 0.0)
    (set! roll-left 0.0)
    (set! perched? #f)
    (set! gliding? #f)
    (when wall (spring-off! was-rise))
    (if escaping?
        (begin
          (play-sfx! 'whoosh whoosh-sound 0.6 0.8 "[WHOOSH]")
          (say! "ESCAPE VELOCITY! Nothing is pulling you back." 6.0))
        (play-sfx! 'jump jump-sound 0.3 1.0 "[LEAP]"))))

;; Seconds left in which a jump still counts after walking off an edge, or #f.
(define (late)
  (and left-edge-at airborne? (not (eq? move 'slam))
       (let ((left (- (+ left-edge-at (tuned 'jump-late)) now))) (and (> left 0.0) left))))
(define (read-jump-key! dt)
  (define down? (km/key-down? 32))
  (call-with-values (lambda () (jump-step charge asked down? jump-was-down? (or wall (not airborne?)) (late) dt))
    (lambda (new-charge new-asked go?)
      (set! charge new-charge)
      (set! asked new-asked)
      (when go? (jump!))))
  (set! jump-was-down? down?))

;; It lands on whatever it falls on, from any height, and nothing about it hurts.
(define (land! floor)
  (define impact (abs rise))
  (define fell (fall-bodies impact height))
  (define hard? (or (eq? move 'slam) (hard-fall? fell height)))
  (define riptide? (and (eq? move 'slam) (knows? 'riptide) (not perched?) (sea-at? (frame-up frame))))
  (end-dash!)
  (set! dashed? #f)
  (set! air-hits 0)
  (set! left-edge-at #f)
  (set! squash (max squash (if hard? 1.0 (clamp (/ fell (by-size 'hard-fall)) 0.1 0.6))))
  (when hard?
    (set! hard-left (by-size 'land-seconds))
    (unless perched? (mark-ground! 'crack (frame-up frame) (* (clamp (* 0.12 fell) 1.5 2.6) height))))
  (set! airborne? #f)
  (set! escaping? #f)
  (set! gliding? #f)
  (set! air-rate 1.0)
  (set! rise 0.0)
  (set! feet floor)
  (if (eq? move 'slam)
      (let ((reach (* height (stats-slam-reach player-stats)
                      (if (knows? 'shockwave) 1.6 1.0)
                      (if riptide? 2.2 1.0)
                      (if (prog-flag? 'meteor-slam) 1.35 1.0)
                      (+ (tuned 'slam-range) (min 0.5 (* 0.4 move-time)))))
            (slam-pow (* (tuned 'slam-power) (stats-slam-power player-stats) (prog-mult 'melee)
                         (if (prog-flag? 'meteor-slam) 1.25 1.0))))
        (set! move #f)
        (carry-on!)
        (set! shake 0.6)
        (freeze!)
        (puff! (scale (frame-up frame) feet) (/ reach 1.9)) ; dust spreads to 1.9 times its size
        (debris! 12 (scale (frame-up frame) feet) (* 0.07 height) dirt-color feet)
        (mark-ground! (build-breath player-build) (frame-up frame) (* 0.7 reach))
        (play-sfx! 'land land-sound 0.9 0.8 "[THUD]")
        (hit! (frame-up frame) reach slam-pow)
        (start-wave! reach)
        (when (or riptide? (knows? 'shockwave)) (launch-foes! (frame-up frame) reach))
        ;; Straight up again, at full charge.
        (when (and (knows? 'rebound) (km/key-down? 32) (not down-until))
          (set! charge 1.0)
          (jump!)))
      ;; Small hops land softly.
      (let ((force (clamp (/ impact (jump-speed height 3.0)) 0.15 1.0)))
        (set! shake (if hard? 0.5 (* 0.35 force)))
        (when hard? (debris! 12 (scale (frame-up frame) feet) (* 0.07 height) dirt-color feet))
        (puff! (scale (frame-up frame) feet) (* (+ 0.25 (* 0.4 force)) height))
        (play-sfx! 'land land-sound (* 0.6 force) 1.0 "[THUD]")
        (stamp! (frame-up frame) (if hard? 2.0 (* 1.5 force)))
        (trample-at! (frame-up frame) (* (+ 0.25 (* 0.3 force)) height) (>= fell 1.0)))))

;; From a heavy body, a slam rolls on over the district as a shockwave. It takes down what it passes by a share
;; that is less further out, and leaves it there to eat.
(define wave-seconds 0.8)
(define (start-wave! from)
  (define up (frame-up frame))
  (define most (* height (by-size 'shockwave)))
  (when (> most from)
    (let ((near (append (town-things world up up most #f (whole-blocks?)) (filter-list (lambda (n) (not (node-plot n))) things)))
          (gap (lambda (n) (max 0.0 (- (distance-from up n) (collision-radius n))))))
      (scare! up most)
      (set! waves
            (cons (vector up now most
                          (let loop ((ns near) (out '()))
                            (cond ((null? ns) (list-sort (lambda (a b) (< (car a) (car b))) out))
                                  ((and (node-standing? (car ns)) (not (rubble-node? (car ns))) (<= from (gap (car ns)) most)) (loop (cdr ns) (cons (cons (gap (car ns)) (car ns)) out)))
                                  (else (loop (cdr ns) out))))
                          from)
                  waves)))))
(define (wave-reached w at) (* (vector-ref w 2) (sqrt (clamp (/ (- at (vector-ref w 1)) wave-seconds) 0.0 1.0)))) ; it slows down
(define (step-waves! dt)
  (for-each
   (lambda (w)
     (let ((up (vector-ref w 0)) (most (vector-ref w 2)) (was (wave-reached w (- now dt))) (reached (wave-reached w now)))
       (let loop ((ts (vector-ref w 3)))
         (if (and (pair? ts) (<= (caar ts) reached))
             (begin (when (node-standing? (cdar ts)) (shear! (cdar ts) (clamp (/ (caar ts) most) 0.35 1.0))) (loop (cdr ts)))
             (vector-set! w 3 ts)))
       (crush-units-if! (* unit-blow 0.5 (- 1.0 (/ was most)))
                        (lambda (u d) (and (< (unit-top u) (* 1.25 height)) (> (meters-from up (unit-up u)) (vector-ref w 4)) (< was (meters-from up (unit-up u)) (+ reached 1e-6)))) up)
       (set! shake (max shake (* 0.4 (- 1.0 (/ was most)))))))
   waves)
  (set! waves (filter-list (lambda (w) (< (- now (vector-ref w 1)) wave-seconds)) waves)))
;; Takes the top off, leaving `share` of its height, but no more than the kaiju's own height comes off a mountain.
(define (shear! n share)
  (let* ((t (node-thing n)) (to (max (* share (thing-height t)) (- (thing-height t) height))))
    (cond ((thing-fixed? t) #f)
          ((node-breakable? n)
           (when (< to (- (thing-height t) 1.0))
             (smash! n (node-center n) (* 2.0 (node-size n)) (+ (node-radius n) to) 1e30 (* 2.0 (tuned 'wall-strength)))))
          (else
           (lower! n to)
           (puff! (thing-point n to) (* 0.8 (collision-radius n)))))))

(define (fall-off!)
  (set! airborne? #t)
  (set! left-edge-at now)
  (set! hard-left 0.0)
  (set! roll-left 0.0)
  (set! perched? #f)
  (set! rise 0.0)
  (set! air-rate (falling-rate)))
(define (falling-rate) (max 1.0 (/ (sqrt height) 3.0)))

(define (stand!)
  (let ((floor (if sewer? (ground-here) (floor-below feet))))
    ;; Slopes are followed, but the edge of a roof is a drop.
    (if (and perched? (> (- feet floor) (* 0.35 height)))
        (fall-off!)
        (begin
          (set! perched? (> floor (+ (ground-here) 0.01)))
          (when (> (- floor feet) (knee)) (set! lag (+ lag (- floor feet)))) ; a vault
          (set! feet floor)))))

;; Any body can glide, and wings carry it further. `what` is fall, in jumps of one body height, or speed, in sprints.
(define (glide what)
  (tuned (if (stats-glide? player-stats) (if (eq? what 'fall) 'wing-fall 'wing-speed) (if (eq? what 'fall) 'glide-fall 'glide-speed))))
;; Holding Space close to the ground charges the next jump instead.
(define (room-to-glide?) (or gliding? (> (- feet (floor-below feet)) (* 2.0 height))))

(define (fly! dt)
  (define before feet)
  (define step-dt (if (> dash-left 0.0) 0.0 (* dt air-rate)))
  (call-with-values (lambda () (fall-step feet rise step-dt))
    (lambda (r v)
      (if (and (not escaping?) (not (eq? move 'slam)) (< v 0.0) (km/key-down? 32) (not (late)) (knows? 'glide) (room-to-glide?))
          (let ((cap (* (- (glide 'fall)) (jump-speed height 1.0))))
            (set! gliding? #t)
            (set! rise (max v cap))
            (set! feet (max r (+ before (* rise step-dt)))))
          (begin
            (set! gliding? #f)
            (set! feet r)
            (set! rise v)))))
  (when (and (> rise 0.0) (not escaping?))
    (let ((most (ceiling-here (+ before height)))) (when (> feet most) (set! feet (max before most)) (set! rise 0.0))))
  (when (and (> rise 0.0) (not escaping?) (> feet (flight-radius)))
    (say! (string-append "So close! Grow to " (meters-text (/ (height-to-leave) (effective-jump-mult))) " to break free.") 5.0)
    (set! rise 0.0))
  (if (and escaping? (> feet (leave-radius))) (leave-planet! (/ (- feet before) dt)) (touch-down! before)))
(define (touch-down! before)
  (let ((floor (floor-below (if (> rise 0.0) (- feet height) before))))
    (when (<= feet floor)
      (set! perched? (> floor (+ (ground-here) 0.01)))
      (land! floor))))

;; -- Between planets --------------------------------------------------------------------------
;; One open space holds every world. (kaiju space) keeps the kaiju's place in it, in meters from the middle of Home, and
;; everything drawn is still in meters from the middle of `here`, which becomes another world once that is the nearer one.

(define (default-destination from)
  (case from ((0) 4) ((4) 1) ((1) 2) ((2) 5) ((5) 2) (else 0))) ; the next one out, or the last one back

(define (destination)
  (let* ((from (if flight trip-from here)) (next (default-destination from)))
    (cond ((destination? selected-dest) selected-dest)
          ((and flight (or (gone? next) (= from 5))) (or (nearest-meal) next)) ; past the last world, the way on is whatever can be eaten
          ((gone? next) (let loop ((i 0)) (cond ((= i (vector-length planets)) next) ((destination? i) i) (else (loop (+ i 1))))))
          (else next))))
(define (nearest-meal)
  (define best #f)
  (each-world (lambda (i place radius) (when (and (edible? i) (or (not best) (< (distance-to-world i) (distance-to-world best)))) (set! best i))))
  best)
;; Can it go there? A world needs a kaiju big enough to find food on it.
(define (destination? idx)
  (and (exact-integer? idx) (< -1 idx (vector-length planets)) (not (= idx (if flight trip-from here))) (welcome? idx)))
(define (welcome? idx)
  (let ((from (if flight trip-from here)))
    (cond ((gone? idx) #f)
          ((or (= idx from) (edible? idx)) #t)
          (else (and (landable? idx) (can-visit-body? (planet->solar-idx from) (planet->solar-idx idx) height (effective-jump-mult)))))))
;; How tall it has to be to go there.
(define (welcome-height i)
  (if (landable? i) (/ (arrive-height (planet i 3)) (effective-jump-mult)) (/ (* 2.0 (planet i 3)) (/ (tallest-food) height))))

(define (select-destination! idx)
  (and (destination? idx) (begin (set! selected-dest idx) #t)))

(define (cycle-destination! . opt-delta)
  (let* ((delta (if (pair? opt-delta) (car opt-delta) 1))
         (from (planet->solar-idx (if flight trip-from here)))
         (next-p (let loop ((s (planet->solar-idx (destination))))
                   (let* ((s (next-destination from s delta)) (p (solar->planet-idx s)))
                     (if (or (destination? p) (= p (destination))) p (loop s))))))
    (set! selected-dest next-p)
    next-p))

(define (open-starmap!)
  (set! starmap-open? #t)
  (set! charge 0.0)
  (set! move #f)
  (set! queued #f))

(define (close-starmap!)
  (set! starmap-open? #f))

(define (species-display-name sp)
  (case sp
    ((void-stalker) "VOID STALKER")
    ((nebula-leviathan) "NEBULA LEVIATHAN")
    ((moon-wurm) "MOON WURM")
    (else "SPACE KAIJU")))

;; Where things are.
(define (world-place i) (body-place (planet->solar-idx i)))
(define (from-home point) (minus point (world-place here))) ; from meters from the middle of Home to meters from the middle of `here`
(define (my-spot) (from-home (flight-at flight)))
(define (each-world f) (do ((i 0 (+ i 1))) ((= i (vector-length planets))) (unless (gone? i) (f i (world-place i) (planet i 3)))))
(define (gone? i) (campaign-marked? campaign 'eaten-planets i))
;; The rule for all food, by its diameter.
(define (edible? i) (and (not (gone? i)) (or (small-enough? (* 2.0 (planet i 3))) (and (memv i made-edible) #t))))
(define (distance-to-world i) (length-of (minus (flight-at flight) (world-place i)))) ; from its middle
(define (swim-skill) (swim-level (stage-of height)))
(define (swim-mult) (* (stats-space-speed player-stats) (prog-mult 'space-speed)))
(define (space-seed) (route-seed world-seed-base (planet->solar-idx trip-from) 0))

(define (leave-planet! climbing)
  (stop-moving!)
  (set! rubble (filter-list (lambda (p) (not (rubble-held? p))) rubble)) ; it needs its hands
  (vector-set! (vector-ref planets here) 5 frame)
  (set! trip-from here)
  (set! feet (max feet (leave-radius)))
  (set! level-up (frame-up frame))
  ;; Carry on climbing, as fast as makes sense for swimming. That is enough to get away.
  (set! flight (make-flight (add (world-place here) (scale level-up (+ feet (* 0.45 height))))
                            (scale level-up (clamp climbing (* 1.5 slow height) (* 3.0 slow height)))))
  (set! frame (ground-view))
  (set! facing 0.0)
  (set! ghosts '())
  (set! held-rock #f)
  (set! dive #f)
  (set! view-from #f)
  (set! next-row 0)
  (set! next-enc 1)
  (stop-feast!)
  ;; ponytail: moons and debris are made anew for each trip, so one that was thrown or eaten is back the next time. Only worlds
  ;; are saved. Save these too if anyone feeds on them.
  (set! rocks '())
  (do ((i 0 (+ i 1))) ((= i (vector-length planets)))
    (cond ((gone? i) (set! rocks (append (debris-left i) rocks)))
          ((landable? i) (let ((s (planet->solar-idx i))) (set! rocks (append (moons-of (route-seed world-seed-base s s) s (world-place i) (planet i 3)) rocks))))))
  (set! space-enc #f)
  (set! space-enc-hurt-at -100.0)
  (set! space-enc-event #f)
  (set! horror #f)
  (set! move #f)
  (set! units '())
  (set! shells '())
  (set! alert 0.0)
  (set! hunt (make-hunt))
  (set! caller #f)
  (play-sfx! 'whoosh whoosh-sound 0.7 0.75 "[WHOOSH]")
  (say! (swim-move (swim-skill)) 7.0))

(define (planet-in-view? cam) (ball-in-view? cam nowhere (planet-radius)))
(define (ball-in-view? cam center radius)
  (let ((p (project cam center)))
    (or (not flight)
        (< (length-of (minus center (camera-eye cam))) (* 1.5 radius))
        (and (seen? p)
             (let ((r (* 1.2 radius (px p))))
               (and (< (- r) (sx p) (+ (km/width) r))
                    (< (- r) (sy p) (+ (km/height) r))))))))

(define (update-flight! dt)
  (define able? (not down-until))
  (define roll? (and able? (km/key-pressed? 32) (dodge-ready? flight)))
  (define kicked? (and roll? (kick-off!)))
  (when roll? (set! grip #f) (play-sfx! 'whoosh whoosh-sound 0.55 1.0 "[WHOOSH]"))
  (flight-step! flight frame (if able? (key-axis 97 100) 0.0) (if able? (key-axis 115 119) 0.0) (and able? (sprinting?)) (and roll? (not kicked?))
                height (swim-skill) (swim-mult) (* (stats-dodge-rate player-stats) (prog-mult 'dodge)) (near-bodies) dt)
  (tell-swing!)
  (meet-worlds!)
  (when flight ; it may have begun to dive
    (update-feast! dt)
    (set! feet (max 1.0 (- (length-of (my-spot)) (* 0.45 height))))
    (set! swim-lean (ease swim-lean (cond ((or move (gauge-burning? fire) held-rock) 0.35) ((flight-dodging? flight) 1.4) (else 1.15)) 6.0 dt))
    (set! stride (+ stride (* dt (+ 0.6 (* 6.0 (if able? (max (abs (key-axis 97 100)) (key-axis 115 119)) 0.0))))))
    (update-rocks! dt)
    (update-ghosts!)
    (update-space-encounter! dt)
    (update-horror! dt)
    (when (and able? (km/key-pressed? 120)) (dive!)))) ; X

;; The worlds and moons that are near enough to pull.
(define (near-bodies)
  (define at (flight-at flight))
  (define out '())
  (define (offer! center radius) (when (< (length-of (minus center at)) (+ (* 9.0 radius) (* 3.0 height))) (set! out (cons (cons center radius) out))))
  (each-world (lambda (i place radius) (offer! place radius)))
  (for-each (lambda (r) (when (and (eq? 'moon (rock-kind r)) (not (rock-loose? r))) (offer! (rock-at r) (rock-radius r)))) rocks)
  out)
(define (tell-swing!)
  (cond ((< (flight-swung flight) 0.3) (set! swing-told? #f))
        ((and (not swing-told?) (> (flight-swung flight) 1.2) (> (flight-speed flight) (* 1.1 (swim-speed (swim-skill) height (swim-mult) #f))))
         (set! swing-told? #t)
         (play-sfx! 'whoosh whoosh-sound 0.65 1.25 "[WHOOSH]")
         (say! "SLINGSHOT! A swing around something big speeds you up." 3.0))))

;; Kicks off the nearest rock or moon within reach of its feet, or returns #f.
(define (kick-off!)
  (define best #f)
  (define gap (* 0.9 height))
  (for-each (lambda (r)
              (let ((g (- (length-of (minus (flight-at flight) (rock-at r))) (rock-radius r))))
                (when (and (< g gap) (> (rock-radius r) (* 0.45 height))) (set! best r) (set! gap g))))
            rocks)
  (and best
       (let ((out (normalize (minus (flight-at flight) (rock-at best)))))
         (kick! flight (frame-ahead frame) out height (swim-skill) (swim-mult))
         (when (rock-loose? best) (rock-velocity-set! best (add (rock-velocity best) (scale (frame-ahead frame) (* -1.5 height)))))
         (puff! (from-home (add (rock-at best) (scale out (rock-radius best)))) (* 0.5 height))
         (play! land-sound 0.5 1.2)
         #t)))

;; Worlds it is too small for hold it off, small ones are solid, others can be landed on, and the nearest one with ground is
;; `here`.
(define (meet-worlds!)
  (define nearest (and (not (gone? here)) here))
  (define (closeness i) (/ (distance-to-world i) (planet i 3)))
  (each-world
   (lambda (i place radius)
     (unless (welcome? i)
       (let* ((d (minus (flight-at flight) place)) (r (length-of d)) (out (normalize d)) (into (dot out (flight-velocity flight))))
         (when (< r (* 3.0 radius))
           (flight-place! flight (add place (scale out (* 3.0 radius))))
           (when (< into 0.0) (flight-velocity-set! flight (minus (flight-velocity flight) (scale out (* 1.5 into)))))
           (say! (string-append (planet-name i) " is too big for you yet. Come back at " (meters-text (welcome-height i)) ".") 4.0))))
     (when (and (edible? i) (bump! flight place (if (feast-on? i) (world-solid (feast-done) radius) radius) nowhere height) (feast-on? i))
       (flight-velocity-set! flight nowhere)) ; or it would bounce off its meal
     (when (and (landable? i) (or (not nearest) (< (closeness i) (* 0.8 (closeness nearest))))) (set! nearest i))))
  (unless (or (not nearest) (= nearest here)) (come-near! nearest))
  ;; It falls to whatever is too big to eat by itself. X dives to the others.
  (let ((i (and (not down-until) (world-ahead (lambda (radius) (max (* 1.6 radius) (+ radius (* 1.5 height))))))))
    (when (and i (not (edible? i)) (< (dot (minus (flight-at flight) (world-place i)) (flight-velocity flight)) 0.0)) (dive-to! i))))
;; Makes another world the one that everything is measured from.
(define (come-near! i)
  (let ((view frame) (shift (minus (world-place here) (world-place i))))
    (define (move! things) (for-each (lambda (t) (vector-set! t 0 (add (vector-ref t 0) shift))) things))
    (lose-rival! rival-gap)
    (set-foot-on! i)
    (set! frame view)
    (move! puffs) (move! ghosts) (move! flames)
    (gore-shift! gore shift)))

;; The spot on a world that it looks at, as a direction from the world's middle, or #f if it looks past it.
(define (spot-ahead i)
  (let* ((at (minus (flight-at flight) (world-place i))) (far (ball-ahead at (frame-ahead frame) nowhere (planet i 3))))
    (and far (normalize (add at (scale (frame-ahead frame) far))))))
;; The world it looks at, or nearly, out of those it can land on that are within `(reach radius)` of it, or #f. To a giant,
;; several small worlds can be this close, so the one picked on the star map goes first.
(define (world-ahead reach)
  (define best #f)
  (define best-aim 0.966) ; the cosine of 15 degrees
  (each-world
   (lambda (i place radius)
     (let* ((d (minus place (flight-at flight))) (r (length-of d)))
       (when (and (landable? i) (< r (reach radius)) (welcome? i))
         (let ((aim (if (spot-ahead i) (+ 1.0 (/ 1.0 (max 1.0 r))) (dot (normalize d) (frame-ahead frame)))))
           (when (and (> aim 0.966) (> (if (eqv? i selected-dest) 3.0 aim) best-aim))
             (set! best i)
             (set! best-aim (if (eqv? i selected-dest) 3.0 aim))))))))
  best)
;; The world it could dive to now, or #f, and where it would land.
(define (dive-target) (world-ahead (lambda (radius) (max (* 4.0 radius) (+ radius (* 8.0 height))))))
(define (dive-spot i) (or (spot-ahead i) (normalize (minus (flight-at flight) (world-place i)))))
(define (dive-to! i)
  (let ((spot (dive-spot i))) (unless (= i here) (come-near! i)) (arrive! spot)))
(define (dive!)
  (let ((i (dive-target))) (if i (dive-to! i) (say! "Too far to dive. Look at a world, and swim closer." 2.5))))

;; Falls to `spot`, or straight down.
(define (arrive! . spot)
  (define at (my-spot))
  (define up (normalize at))
  (define ahead (frame-ahead frame))
  (define steep (clamp (- (dot ahead up)) -1.0 1.0)) ; how far down it looks, as a sine
  (define back-to? (= here trip-from))
  (stop-feast!)
  (set! feet (max (+ (ground-at-spot up) 1.0) (- (length-of at) (* 0.45 height))))
  (set! view-from (vector ahead (frame-up frame) now))
  (set! frame (make-frame up (add (scale ahead (sqrt (- 1.0 (square steep)))) (scale (frame-up frame) steep))))
  (set! cam-look (clamp (/ (* 180.0 (asin steep)) pi) lowest-look highest-look))
  (set! flight #f)
  (set! rocks '())
  (set! held-rock #f)
  (set! ghosts '())
  (set! selected-dest #f)
  (set! campaign (campaign-mark campaign 'visited here))
  (set! space-enc #f)
  (set! space-enc-event #f)
  (set! horror #f)
  (set! escaping? #f)
  (set! airborne? #t)
  (set! footing (ground-here))
  (start-move! 'slam)
  (set! rise (* -0.4 (escape-speed feet)))
  (set! air-rate (air-rate-for feet rise (planet-radius) descent-seconds))
  (set! move-time 1.0)         ; far enough to land with full force
  (set! dive (if (pair? spot) (car spot) up))
  (unless back-to? (advance-world-quest! 'orbital-signal))
  (say! (string-append "Diving to " (planet-name here) ". WASD moves the landing spot.") 5.0)
  (autosave!))
(define (ground-at-spot up) (terrain-radius world up))
(define dive-steer 0.35) ; radians a second
;; Moves the chosen spot around on the ground.
(define (steer-dive! dt)
  (call-with-values steering
    (lambda (mx my)
      (unless (= 0.0 mx my)
        (set! dive (frame-up (frame-walk (make-frame dive (frame-ahead frame)) mx my (* dive-steer dt))))))))
;; Falls toward the spot, so that it is right above it by the time it lands. `before` is how high it was a moment ago.
(define (follow-dive! before)
  (if (not airborne?)
      (set! dive #f)
      (let* ((mx (dot dive (frame-right frame))) (my (dot dive (frame-ahead frame))) (off (sqrt (+ (square mx) (square my)))) (angle (atan off (dot dive (frame-up frame)))))
        (when (> off 1e-9)
          (set! frame (frame-walk frame (/ mx off) (/ my off) (* angle (- 1.0 (clamp (/ (altitude) (max 1.0 before)) 0.0 1.0)))))))))

(define ghost-seconds 0.35)
(define (update-ghosts!)
  (set! ghosts (let keep ((gs ghosts))
                 (if (or (null? gs) (> (- now (vector-ref (car gs) 2)) ghost-seconds)) '()
                     (cons (car gs) (keep (cdr gs))))))
  (when (and (flight-dodging? flight) (or (null? ghosts) (> (- now (vector-ref (car ghosts) 2)) 0.045)))
    (set! ghosts (cons (vector (my-spot) frame now) ghosts))))

;; -- Asteroids and moons
(define (rock-point r) (from-home (rock-at r)))
(define (rock-bodies r) (/ (rock-radius r) height)) ; its radius in body heights
(define rocks-behind 36.0) ; and this far away they are gone
(define (near-world?) (let ((near? #f)) (each-world (lambda (i place radius) (when (< (distance-to-world i) (* 3.0 radius)) (set! near? #t)))) near?))
(define (swim-way) (if (> (flight-speed flight) (* 0.3 height)) (normalize (flight-velocity flight)) (frame-ahead frame)))

(define (update-rocks! dt)
  (let loop ()
    (when (< (* row-gap next-row) (flight-far flight))
      (unless (near-world?) (set! rocks (append (spawn-rocks (space-seed) next-row (flight-at flight) (swim-way) height) rocks)))
      (set! next-row (+ next-row 1))
      (loop)))
  (when held-rock (rock-at-set-ahead! held-rock))
  (remove-rocks!
   (lambda (r)
     (unless (and enemies-frozen? (eq? 'them (rock-owner r))) (rock-step! r dt))
     (cond ((not (rock-loose? r)) (meet-rock! r))
           ((> (length-of (minus (rock-at r) (flight-at flight))) (+ (* rocks-behind height) (rock-radius r))) #t)
           ((lands? r) (puff! (rock-point r) (* 1.5 (rock-radius r))) #t)
           ((eq? 'me (rock-owner r)) (thrown-hits? r))
           (else (meet-rock! r))))))
(define (lands? r)
  (let ((d (from-home (rock-at r)))) (and (not (gone? here)) (< (dot d d) (square (planet-radius))))))
;; Eats a rock it touches, or runs into it. Returns #t if the rock is gone.
(define (meet-rock! r)
  (define food? (small-enough? (* 2.0 (rock-radius r))))
  (cond ((or down-until (not (touches? flight r (if (and food? (knows? 'gravity-jaws)) (* 3.0 height) height)))) #f)
        (food? (eat-rock! r) #t)
        ((and (knows? 'comet) (rock-loose? r) (flight-dodging? flight)) (break-rock! r) (feed-on-rock!) #t)
        ((and (eq? 'them (rock-owner r)) (flight-safe? flight)) #f)
        (else
         (let* ((safe? (flight-safe? flight)) (hard (or (bump! flight (rock-at r) (rock-radius r) (rock-velocity r) height) 0.0)) (thrown? (eq? 'them (rock-owner r))))
           (cond ((and (not safe?) (or thrown? (> hard 2.5)))
                  (hurt! (* (rock-hurt r) (if thrown? 1.0 (min 1.5 (/ hard slow)))))
                  (flight-safe-set! flight 1.2)
                  (set! shake (max shake 0.4))
                  (play-sfx! 'asteroid asteroid-sound 0.65 0.85 "[ASTEROID]")
                  (and (eq? (rock-kind r) 'small) (begin (break-rock! r) #t)))
                 (else #f))))))
;; What it threw breaks other rocks, and hurts space kaiju.
(define (thrown-hits? r)
  (define (hits? point radius) (let ((d (minus point (rock-at r)))) (< (dot d d) (square (+ radius (rock-radius r))))))
  (cond ((and space-enc (encounter-active? space-enc) (hits? (encounter-at space-enc) (encounter-radius space-enc)))
         (hit-space-encounter! (+ 25.0 (* 60.0 (min 1.0 (rock-bodies r)))) 0.0 #f)
         (break-rock! r)
         #t)
        ((and horror (hit-horror! 'rock hits? (+ 25.0 (* 60.0 (min 1.0 (rock-bodies r)))) (rock-at r)))
         (break-rock! r)
         #t)
        (else
         (let ((other (let loop ((rs rocks)) (cond ((null? rs) #f)
                                                   ((and (not (eq? (car rs) r)) (rock-loose? (car rs)) (not (eq? 'me (rock-owner (car rs)))) (hits? (rock-at (car rs)) (rock-radius (car rs)))) (car rs))
                                                   (else (loop (cdr rs)))))))
           (and other
                (begin
                  (break-rock! other)
                  (play-sfx! 'asteroid asteroid-sound 0.55 0.8 "[ASTEROID]")
                  (rock-velocity-set! other #f) ; it goes next, see `remove-rocks!`
                  (let ((gone? (< (rock-radius r) (rock-radius other)))) (when gone? (break-rock! r)) gone?)))))))

(define (remove-rocks! gone?)
  (set! rocks (filter-list rock-velocity
                           (filter-list (lambda (r) (or (not (rock-velocity r)) (not (gone? r)))) rocks))))
(define (feed-on-rock!)
  (swallow-meal! (rock-growth height (appetite)))
  (unless down-until (set! health (min 100.0 (+ health 1.0)))))
(define (eat-rock! r)
  (set! bite-until (+ now 0.2))
  (play! eat-sound 0.3)
  (puff! (rock-point r) (* 1.2 (rock-radius r)))
  (feed-on-rock!))
(define (break-rock! r)
  (debris! 7 (rock-point r) (* 0.3 (min height (rock-radius r))) (rock-color r) #f)
  (puff! (rock-point r) (* 1.4 (rock-radius r))))

;; T takes the nearest rock in front of it that isn't too big, moons too, and throws it where the view points.
(define (rock-at-set-ahead! r)
  (rock-velocity-set! r (flight-velocity flight))
  (rock-at-set! r (add (flight-at flight) (scale (frame-ahead frame) (+ (* 0.55 height) (rock-radius r))))))
(define (grab-or-throw-rock!)
  (cond (held-rock (throw-rock!))
        (grip (set! grip #f))
        ((and feast (eq? 'tear (eat-step (feast-done))) (< (feast-gap) 0.9))
         (set! grip (minus (flight-at flight) (world-place (feast-world))))
         (play! swing-sound 0.4 0.6)
         (say! "You have hold of it. Hold S to tear it open." 4.0))
        (else (grab-rock!))))
(define (grab-rock!)
  (define spot (add (flight-at flight) (scale (frame-ahead frame) (* 0.5 height))))
  (define best #f)
  (define gap (* 2.0 (tuned 'grab-reach) height))
  (define missed #f)
  (for-each (lambda (r)
              (let ((g (- (length-of (minus (rock-at r) spot)) (rock-radius r))) (long (* 2.0 (rock-radius r))))
                (when (< g gap)
                  (if (graspable? long height) (begin (set! best r) (set! gap g)) (set! missed long)))))
            rocks)
  (cond (best
         (set! rocks (filter-list (lambda (r) (not (eq? r best))) rocks))
         (set! held-rock (make-rock (rock-kind best) (rock-at best) (rock-radius best) (flight-velocity flight) 'me))
         (rock-at-set-ahead! held-rock)
         (set! bite-until (+ now 0.2))
         (play! swing-sound 0.3 0.8))
        (missed (say! (string-append "TOO BIG. Grow to " (meters-text (lifts-at missed)) " to lift it.") 2.0))))
(define (throw-rock!)
  (let* ((r held-rock) (way (frame-ahead frame)) (v (flight-velocity flight)) (pace (dot v way)))
    (rock-velocity-set! r (add v (scale way (- (space-throw-speed (* 2.0 (rock-radius r)) height pace) pace))))
    (set! rocks (cons r rocks))
    (set! held-rock #f)
    (play-sfx! 'whoosh whoosh-sound 0.4 1.0 "[WHOOSH]")))
(define (eat-held-rock!)
  (and held-rock (<= (* 2.0 (rock-radius held-rock)) height)
       (begin (eat-rock! held-rock) (set! held-rock #f) #t)))

;; -- Space kaiju
(define (update-space-encounter! dt)
  (define at (flight-at flight))
  (define reach (* 0.28 height))
  (define (vulnerable?) (and (not down-until) (not (flight-safe? flight))))
  (let ((n (exact (floor (/ (flight-far flight) encounter-gap)))))
    (when (and (>= n next-enc) (not space-enc) (not horror) (not feast) (not (near-world?)))
      (set! next-enc (+ n 1))
      (let* ((vast (horror-due (space-seed) n height (campaign-ref campaign 'horrors-seen) (campaign-ref campaign 'horrors-eaten)))
             (sp (and (not vast) (encounter-roll (space-seed) n height))))
        (when vast (send-horror! vast (horror-first-phase vast height)))
        (when sp (set! space-enc (make-encounter sp (add at (add (scale (swim-way) (* 32.0 height)) (scale (frame-right frame) (* 9.0 height)))) height))))))
  (when space-enc
    (when (and (near-world?) (not feast)) (encounter-retreat! space-enc)) ; unless it guards one
    (let* ((was-mood (encounter-mood space-enc))
           (ev (and (not enemies-frozen?) (encounter-step! space-enc at (flight-velocity flight) (swim-speed (swim-skill) height (swim-mult) #f) dt (km/rand)))))
      (set! space-enc-event (if (and (pair? ev) (eq? (car ev) 'breath)) ev #f))
      (when (and (eq? was-mood 'approach) (eq? (encounter-mood space-enc) 'stalk))
        (play-sfx! 'roar roar-sound 0.75 0.85 "[ROAR]")
        (say! (string-append (species-display-name (encounter-species space-enc)) " approaches! Fight it, or outswim it.") 5.0))
      (when (pair? ev)
        (case (car ev)
          ((ram) (play! swing-sound 0.5 0.6))
          ((breath) (when (and (vulnerable?) (encounter-breath-hits? space-enc ev at reach)) (hurt! (* (list-ref ev 3) dt))))
          ((hurl)
           (let* ((v (list-ref ev 1)) (radius (list-ref ev 2)))
             (set! rocks (cons (make-rock (if (< radius (* 0.6 height)) 'small 'big) (encounter-at space-enc) radius v 'them (list-ref ev 3)) rocks))
             (play! swing-sound 0.45 0.65)))))
      (cond ((not (encounter-touches? space-enc at reach)) #f)
            ((and (encounter-active? space-enc) (vulnerable?))
             (let ((ram? (and (eq? (encounter-move space-enc) 'ram) (not (encounter-winding? space-enc)))))
               (push-me! (encounter-recoil! space-enc at (if ram? 4.0 3.0)))
               (flight-safe-set! flight 1.2)
               (hurt! (if ram? (encounter-ram-damage space-enc) 6.0))
               (set! shake (max shake 0.45))
               (play! smash-sound 0.7 0.7)))))
    (when (and (encounter-dead? space-enc) (not down-until) (encounter-touches? space-enc at (* 1.05 height))) (devour-encounter!))
    (when (and space-enc (not (encounter-active? space-enc))
               (> (length-of (minus (encounter-at space-enc) at)) (* (if (encounter-dead? space-enc) 60.0 40.0) height)))
      (set! space-enc #f)
      (set! space-enc-event #f))))
(define (push-me! v) (flight-velocity-set! flight (add (flight-velocity flight) v)))
(define (devour-encounter!)
  (claim-reward! 'space-kaiju (* (encounter-reward space-enc) (prog-mult 'rival-reward)))
  (set! health 100.0)
  (set! bite-until (+ now 0.25))
  (gore-coat! gore 'jaws 1.0)
  (gore-bleed! gore (encounter-point) (frame-up frame) (frame-ahead frame)
               1.6 (encounter-radius space-enc) height #f #f now km/rand-range gore-seen?)
  (puff! (encounter-point) (* 1.6 (encounter-radius space-enc)))
  (play! eat-sound 0.85 0.65)
  (say! (string-append "Devoured " (species-display-name (encounter-species space-enc)) "! You surge with cosmic growth.") 5.0)
  (set! space-enc #f)
  (set! space-enc-event #f))
(define (encounter-point) (from-home (encounter-at space-enc)))

(define (hit-space-encounter! dmg push burn?)
  (when (and space-enc (encounter-active? space-enc))
    (let ((radius (encounter-radius space-enc)) (defeated? (encounter-hurt! space-enc dmg)))
      (set! space-enc-hurt-at now)
      (when (and (> push 0.0) (not defeated?)) (push-me! (scale (encounter-recoil! space-enc (flight-at flight) push) 0.3)))
      (when (or defeated? (not burn?))
        (gore-bleed! gore (encounter-point) (frame-up frame) (frame-ahead frame)
                     (if defeated? 1.5 0.8) radius height #f #f now km/rand-range gore-seen?)
        (puff! (encounter-point) (* (if defeated? 1.5 0.85) radius))
        (play! smash-sound (if defeated? 0.8 0.55) (if defeated? 0.65 0.9)))
      (when defeated?
        (set! space-enc-event #f)
        (set! shake (max shake 0.55))
        (freeze!)
        (set! campaign (campaign-add campaign 'space 1))
        (advance-world-quest! 'orbital-signal)
        (say! (string-append (species-display-name (encounter-species space-enc)) " defeated! Swim into it to devour it.") 5.0)))))

;; -- Vast horrors: (kaiju horror) has their rules, and this carries them out
(define horror-hide 0.16) ; how much of a blow gets through, except from a thrown rock
(define (send-horror! kind phase) ; straight ahead, where it can be seen coming
  (let* ((at (flight-at flight)) (way (frame-ahead frame)) (side (frame-right frame)) (unit (horror-unit kind phase height)) (large? (and (horror-giant? kind) (= phase 1)))
         (spot (add at (scale (add (scale way (horror-berth kind phase)) (scale side (if large? 1.6 0.0))) unit))))
    ;; What is too large to fight goes by, and the Attention is still looking elsewhere.
    (set! horror (make-horror kind spot unit (modulo (+ (space-seed) next-enc) 100000) phase
                              (if (eq? kind 'attention) (normalize (add side (scale way 0.3))) (scale way -1.0))))
    (set! horror-hurt-at -100.0)
    (set! space-enc #f)
    (set! space-enc-event #f)
    (set! campaign (campaign-mark campaign 'horrors-seen kind))
    (play-sfx! 'roar roar-sound 0.8 0.4 "[SOMETHING VAST]")
    (say! (string-append (horror-name kind) ". " (horror-hint horror)) 7.0)))
(define (update-horror! dt)
  (define at (flight-at flight))
  (when horror
    (when (near-world?) (horror-dismiss! horror))
    (let ((mood (horror-mood horror)))
      (unless enemies-frozen? (horror-step! horror at (flight-velocity flight) (swim-speed (swim-skill) height (swim-mult) #f) height dt))
      (for-each (lambda (e) (hear-horror! e dt)) (horror-news! horror))
      (case (horror-mood horror)
        ((leaving) (when (eq? mood 'here) (say! (string-append (horror-name (horror-kind horror)) " is gone. It was never in a hurry.") 5.0)))
        ((dead) (when (eq? mood 'here) (tell-horror-dead!)))
        (else #f)))
    (unless down-until
      (let ((block (horror-block horror at height)))
        (when block
          (flight-place! flight (car block))
          (let ((into (dot (cdr block) (flight-velocity flight))))
            (when (< into 0.0) (flight-velocity-set! flight (minus (flight-velocity flight) (scale (cdr block) (* 1.2 into))))))))
      (let ((n (horror-feed! horror at height)))
        (when (> n 0)
          (set! bite-until (+ now 0.25))
          (swallow-meal! (* 3.0 n (rock-growth height (appetite))))
          (set! health (min 100.0 (+ health (* 8.0 n))))
          (puff! (body-point) (* 0.6 height))
          (play! eat-sound 0.6 0.7)))
      (when (horror-edible? horror at height) (devour-horror!)))
    (when (and horror (or (horror-gone? horror)
                          (and (eq? 'dead (horror-mood horror)) (> (length-of (minus (horror-at horror) at)) (* 80.0 height)))))
      (set! horror #f))))
;; Something from `horror-news!`.
(define (hear-horror! e dt)
  (define able? (and (not down-until) (not (flight-safe? flight))))
  (case (car e)
    ((hit)
     (when able?
       (hurt! (list-ref e 1))
       (push-me! (scale (list-ref e 2) (* 5.0 height)))
       (flight-safe-set! flight 1.2)
       (set! shake (max shake 0.45))
       (play! smash-sound 0.7 0.6)))
    ((burn) (when able? (hurt! (* (list-ref e 1) dt))))
    ((pull) (unless down-until (push-me! (scale (list-ref e 1) dt))))
    ((rock)
     (let ((owner (list-ref e 3)) (radius (list-ref e 4)))
       (when (or owner (< (length rocks) 40))
         (set! rocks (cons (make-rock (cond ((< radius (* 0.2 height)) 'pebble) ((< radius (* 0.45 height)) 'small) (else 'big)) (list-ref e 1) radius (list-ref e 2) owner (list-ref e 5)) rocks)))
       (when owner (play! swing-sound 0.45 0.55))))
    ((phase)
     (set! shake (max shake 0.5))
     (play-sfx! 'roar roar-sound 0.85 (- 0.75 (* 0.1 (list-ref e 1))) "[ROAR]")
     (say! (string-append (horror-name (horror-kind horror)) ", " (horror-phase-name horror) ". " (horror-hint horror)) 6.0))
    (else (say! "What you tore off is part of it again. Eat it sooner." 3.0))))
(define (tell-horror-dead!)
  (set! shake 0.8)
  (freeze!)
  (play-sfx! 'roar roar-sound 0.9 0.35 "[SILENCE]")
  (say! (string-append (horror-name (horror-kind horror)) " has stopped. Swim into it to devour it.") 7.0))
;; Returns #f if the blow reaches none of it.
(define (hit-horror! how touches? power from)
  (let* ((kind (horror-kind horror)) (came (horror-strike! horror how touches? power from))
         (tell! (lambda (text) (when (> now (+ horror-told-at 4.0)) (set! horror-told-at now) (say! text 3.0)))))
    (case came
      ((#f) #f)
      ((nothing) (tell! "It doesn't notice."))
      ((glance) (tell! (case kind
                         ((passerby) "Too hard there. Go for its tail.") ((moonlimb) "Its moons turn the blow aside. Knock one loose.") (else "Nothing gives there. Tear the cords."))))
      ((swallowed) (tell! "It saw that coming, and swallowed it. Get behind it."))
      (else (set! horror-hurt-at now)))
    (when (and came (not (eq? how 'breath)))
      (play! smash-sound (if (memq came '(nothing glance swallowed)) 0.3 0.6) (if (memq came '(torn phase dead)) 0.6 0.9))
      (let ((hit-pt (from-home (add from (scale (frame-ahead frame) (* 0.7 height))))))
        (if (memq came '(nothing glance swallowed))
            (debris! 4 hit-pt (* 0.1 height) spark-color #f)
            (gore-bleed! gore hit-pt (frame-up frame) (frame-ahead frame)
                         (if (memq came '(torn phase dead)) 1.5 0.7) height height #f #f
                         now km/rand-range gore-seen?))))
    (case came
      ((torn)
       (freeze!)
       (tell! (if (eq? kind 'moonlimb) "A moon comes loose! T takes hold of it, and T again throws it." "Something comes off. Swim into it to eat it.")))
      ((phase) (freeze!))
      ((dead) (tell-horror-dead!)))
    came))
(define (devour-horror!)
  (let ((kind (horror-kind horror)))
    ;; The same one is worth less the next time.
    (claim-reward! 'horror (* (if (campaign-marked? campaign 'horrors-eaten kind) 0.3 1.0) (prog-mult 'rival-reward)))
    (set! campaign (campaign-add (campaign-mark campaign 'horrors-eaten kind) 'space 1))
    (set! health 100.0)
    (set! bite-until (+ now 0.4))
    (puff! (from-home (horror-at horror)) (* 1.5 (horror-unit-of horror)))
    (play! eat-sound 0.9 0.45)
    (advance-world-quest! 'orbital-signal)
    (say! (string-append "Devoured " (horror-name kind) ". There is a little less out here now.") 6.0)
    (set! horror #f)))

;; Claws, tail, and breath against rocks and space kaiju. `front` and `reach` are in body heights.
(define (smash-rocks! front reach power)
  (let ((spot (add (flight-at flight) (scale (forward) (* front height)))))
    (define (in-reach? point radius) (let ((d (minus point spot))) (< (dot d d) (square (+ (* reach height) radius)))))
    (strike-rocks! in-reach? (* 2.0 height))
    (strike-world! in-reach? 1.0)
    (when (and space-enc (encounter-active? space-enc) (in-reach? (encounter-at space-enc) (encounter-radius space-enc)))
      (hit-space-encounter! power 4.5 #f))
    (when horror
      (hit-horror! 'claw in-reach? (* horror-hide power) (flight-at flight))
      (horror-notice! horror))))
(define (burn-rocks! dt)
  (define len-m (breath-long))
  (define wid-m (breath-wide))
  (define (in-cone? point radius)
    (let* ((d (scale (minus point (flight-at flight)) (/ 1.0 height))) (front (dot d (forward))))
      (in-flames-scaled? (length-of (minus d (scale (forward) front))) front (/ radius height) len-m wid-m)))
  (strike-rocks! in-cone? 0.0)
  (strike-world! in-cone? 0.3)
  (when (and space-enc (encounter-active? space-enc) (in-cone? (encounter-at space-enc) (encounter-radius space-enc)))
    (when (< (km/rand) 0.2) (puff! (encounter-point) (* 0.65 (encounter-radius space-enc))))
    (hit-space-encounter! (* 38.0 (stats-breath-power player-stats) (mastery-bonus prog 'breath) (prog-mult 'breath) dt) 0.0 #t))
  (when horror
    (hit-horror! 'breath in-cone? (* horror-hide 38.0 (stats-breath-power player-stats) (mastery-bonus prog 'breath) (prog-mult 'breath) dt) (flight-at flight))))

;; -- Eating worlds: (kaiju devour) has the steps
;; A blow or breath against a world small enough to eat starts on it, and cracks its crust for as long as the blows keep
;; coming. T takes hold of the cracked crust, and S pulls it apart. Then W swims at the core with open jaws. Whatever lives
;; there throws things and sends a guardian, and a hit stops the work for a moment.
(define (feast-world) (vector-ref feast 0))
(define (feast-done) (vector-ref feast 1))
(define (feast-on? i) (and feast (= i (feast-world))))
(define (feast-set! k x) (set! feast (vector-map (lambda (i old) (if (= i k) x old)) '#(0 1 2 3) feast)))
(define (feast-gap) (/ (- (distance-to-world (feast-world)) (planet (feast-world) 3)) height)) ; body heights from its surface
(define (stop-feast!) (set! feast #f) (set! grip #f) (set! work-until -100.0) (set! stall-until -100.0))
(define (debris-left i) (debris-of world-seed-base i (world-place i) (planet i 3)))

;; `struck?` tells whether a ball is hit. A giant can reach several worlds at once, so the one it has begun goes first, then
;; the one picked on the star map, then the biggest.
(define (strike-world! struck? seconds)
  (define best #f)
  (unless feast
    (each-world (lambda (i place radius)
                  (when (and (edible? i) (struck? place radius) (or (not best) (eqv? i selected-dest) (and (not (eqv? best selected-dest)) (> radius (planet best 3)))))
                    (set! best i)))))
  (when best
    (set! feast (vector best 0.0 #f (+ now 4.0)))
    (say! (string-append "You crack the crust of " (planet-name best) ". Keep hitting it. Whatever lives there will fight back.") 5.0))
  (when (and feast (eq? 'crack (eat-step (feast-done))) (struck? (world-place (feast-world)) (planet (feast-world) 3)))
    (when (>= now work-until) (puff! (feast-surface) (* 0.4 height)))
    (set! work-until (max work-until (+ now seconds)))))
(define (feast-surface) ; the nearest point on it
  (let ((place (world-place (feast-world)))) (from-home (add place (scale (normalize (minus (flight-at flight) place)) (planet (feast-world) 3))))))

(define (feast-working? step)
  (and (not down-until) (>= now stall-until)
       (case step
         ((crack) (< now work-until))
         ((tear) (and grip (km/key-down? 115)))
         (else (and (km/key-down? 119) (< (feast-gap) 0.6)
                    (> (dot (normalize (minus (world-place (feast-world)) (flight-at flight))) (frame-ahead frame)) 0.5))))))

(define (update-feast! dt)
  (when feast
    (let* ((i (feast-world)) (before (feast-done)) (step (eat-step before)) (left? (> (feast-gap) 10.0)))
      (when grip ; it hangs on
        (flight-place! flight (add (world-place i) grip))
        (flight-velocity-set! flight nowhere))
      (feast-set! 1 (cond ((feast-working? step) (eat-more before dt)) (left? (eat-heal before dt)) (else before)))
      (when (feast-working? step) (set! shake (max shake 0.08)))
      (cond ((>= (feast-done) eat-seconds) (swallow-world! i))
            ((and left? (= 0.0 (feast-done))) (stop-feast!) (say! (string-append (planet-name i) " has closed its wounds.") 3.0))
            (else
             (when (and (> (feast-done) before) (not (eq? step (eat-step (feast-done))))) (open-world! i))
             (unless left? (defend-world! i)))))))

;; The next step.
(define (open-world! i)
  (set! grip #f)
  (set! shake (max shake 0.6))
  (freeze!)
  (debris! 16 (feast-surface) (* 0.1 height) (vector-ref (planet i 1) 3) #f)
  (puff! (feast-surface) height)
  (play-sfx! 'boom boom-sound 0.9 0.5 "[CRUST BREAKS]")
  (say! (if (eq? 'tear (eat-step (feast-done)))
            (string-append "The crust of " (planet-name i) " gives way. T takes hold, and S tears it open.")
            (string-append (planet-name i) " lies open. Look at the core and hold W to swallow it."))
        6.0))

;; One guardian comes once the crust is broken, and something is thrown from orbit every few seconds.
(define (defend-world! i)
  (define at (flight-at flight))
  (define out (normalize (minus at (world-place i))))
  (unless (or down-until enemies-frozen?)
    (when (and (not (vector-ref feast 2)) (not space-enc) (not (eq? 'crack (eat-step (feast-done)))))
      (feast-set! 2 #t)
      (set! space-enc-event #f)
      (set! space-enc (make-encounter (list-ref encounter-species-list (modulo i (length encounter-species-list)))
                                      (add at (scale (defense-from out (km/rand) (km/rand)) (* 14.0 height))) height)))
    (when (> now (vector-ref feast 3))
      (feast-set! 3 (+ now defense-gap))
      (let ((way (defense-from out (km/rand) (km/rand))))
        (set! rocks (cons (make-rock 'small (add at (scale way (* 2.0 defense-speed height))) (* 0.25 height) (scale way (* (- defense-speed) height)) 'them 10.0) rocks))
        (play! shot-sound 0.4 0.6)))))
;; It was hit. Breath only holds it up, and a real blow shakes it off.
(define (interrupt-feast! damage)
  (set! stall-until (max stall-until (+ now (if (> damage 4.0) 1.5 0.3))))
  (when (> damage 4.0)
    (set! grip #f)
    (feast-set! 1 (eat-less (feast-done) 4.0))))

(define (swallow-world! i)
  (define spot (from-home (world-place i)))
  (define name (planet-name i))
  (stop-feast!)
  (claim-reward! 'world 1.0)
  (set! health 100.0)
  (set! bite-until (+ now 0.3))
  (set! shake 1.0)
  (freeze!)
  (puff! spot (* 1.5 (planet i 3)))
  (debris! 24 spot (* 0.12 height) (vector-ref (planet i 1) 3) #f)
  (play! eat-sound 0.9 0.5)
  (play-sfx! 'boom boom-sound 1.0 0.4 "[A WORLD ENDS]")
  (set! campaign (campaign-mark campaign 'eaten-planets i))
  (set! rocks (append (debris-left i) rocks))
  (forget-world! i)
  (when (eqv? i selected-dest) (set! selected-dest #f))
  (say! (string-append "You swallow the core of " name (if (= i 0) ". You hatched there." ". It is gone.")) 6.0)
  ;; Its ruler goes down with it, and nobody else has that move.
  (let ((m (ruler-move i)))
    (when (and m (not (knows-move? campaign (move-id m))))
      (set! campaign (campaign-mark campaign 'moves (move-id m)))
      (learned! (move-id m))
      (say! (string-append "You swallow the core of " name ", ruler and all. " message) 6.0)))
  ;; The Prime Progenitor goes down with its world, so that eating it can't keep anyone from winning.
  (let ((progenitor? (and (= i frost) (not (campaign-ref campaign 'won)))))
    (when progenitor? (set! campaign (campaign-win campaign)))
    (autosave!)
    (when progenitor? (open-victory!))))
;; Nothing about it is worth keeping.
(define (forget-world! i)
  (define (others entries) (filter-list (lambda (e) (not (= i (car e)))) entries))
  (when (landable? i)
    (do ((part 4 (+ part 1))) ((= part 7)) (vector-set! (vector-ref planets i) part #f))
    (vector-set! planet-lms i #f)
    (set! eaten-log (others eaten-log))
    (set! eaten-log-len (length eaten-log))
    (set! pending-eaten (others pending-eaten))
    (set! saved-damage (others saved-damage))))

;; Breaks and eats small ones, and knocks big ones away, by `knock` meters a second.
(define (strike-rocks! struck? knock)
  (remove-rocks!
   (lambda (r)
     (and (not (eq? 'me (rock-owner r))) (struck? (rock-at r) (rock-radius r))
          (cond ((and (< (rock-radius r) (* 0.6 height)) (not (eq? 'big (rock-kind r)))) ; a moon torn off a horror is for throwing
                 (break-rock! r) (feed-on-rock!) (play-sfx! 'asteroid asteroid-sound 0.45 1.0 "[ASTEROID]") #t)
                (else (when (rock-loose? r) (rock-velocity-set! r (add (rock-velocity r) (scale (forward) (* knock (min 1.0 (/ height (* 2.0 (rock-radius r))))))))) #f))))))


;; How far around the kaiju the things in a town matter, and when it is too big to care for street lamps
;; or for one house at a time.
(define details-until 40.0)
(define (whole-blocks?) (>= height 90.0))
(define (town-sight) (+ 8.0 (* (cond ((or rival (breathing?)) 4.0) ((whole-blocks?) 1.5) (else 2.2)) height)))
;; They never move, so the list is good until the kaiju has walked or grown a little way.
(define town-list '())
(define town-list-for #f) ; #(world up reach small? whole?)
(define (town-around-here)
  (let* ((up (frame-up frame)) (reach (town-sight)) (small? (< height details-until)) (whole? (whole-blocks?)) (was town-list-for))
    (unless (and was (eq? world (vector-ref was 0)) (eq? small? (vector-ref was 3)) (eq? whole? (vector-ref was 4))
                 (<= (+ reach (meters-from up (vector-ref was 1))) (vector-ref was 2) (* 1.5 reach)))
      (set! town-list-for (vector world up (* 1.2 reach) small? whole?))
      (set! town-list (town-things world up up (* 1.2 reach) small? whole?)))
    town-list))
;; Finds the things near enough to eat, hit, or bump into.
(define (look-around!) (if yard (set! things (yard-things)) (look-over-land!)))
(define (look-over-land!)
  ;; From a roof or in the air, more ground is within reach.
  (define d (+ (* sight-bodies camera-h) (* 1.2 (altitude))))
  (call-with-values (lambda () (ground-level (/ d sight-bodies)))
    (lambda (level room)
      (let* ((wide (/ (km/width) (km/height)))
             (footprint (/ (* d (sqrt (+ 0.32 (square (* 0.56 wide))))) (planet-radius)))
             (horizon (+ 0.06 (acos (min 1.0 (/ (planet-radius) (+ feet (* 0.87 d)))))))
             (near? (< footprint horizon))
             ;; The smallest kind goes once the kaiju has outgrown it.
             (outgrown (and (< (cond ((= level (max-level)) 1.0)
                                     ((= level 4) (- 3.0 (/ d 1.5 (planet-radius))))
                                     (else (* 5.0 room)))
                               0.1)
                            (+ level 1)))
             (outgrew-planet? (> (* 2.0 height) (planet-radius)))
             (seen '()))
        (visit-world world
                     (if near? (frame-up (frame-walk frame 0.0 1.0 (/ (* 0.09 d) (planet-radius)))) (frame-up frame))
                     (if near? footprint horizon)
                     level split-budget
                     (lambda (n) #f)
                     (lambda (n) (unless (eqv? outgrown (node-level n)) (set! seen (cons n seen)))))
        (set! split-budget 12)
        (set! seen (append (town-around-here) seen))
        (for-each (lambda (n)
                    (let ((t (node-thing n)))
                      ;; Nothing grows back close by or in front of the camera, unless the kaiju is so
                      ;; large that this would be the whole planet, and leave it nothing to eat.
                      (when (and (thing-eaten? t) (or outgrew-planet? (not (node-large? n))) (> (- now (thing-eaten? t)) regrow-seconds)
                                 (or outgrew-planet? (> (distance-to n) (* 2.0 height)))
                                 (not (and cam (not outgrew-planet?) (on-screen? (thing-point n 0.0) (max (thing-full-height t) (node-size n))))))
                        (node-revive! n)
                        (thing-changed! n))))
                  seen)
        (when (pair? pending-eaten) (apply-pending-eaten! seen))
        (set! things (append (remove-eaten (rubble-nodes)) (remove-overgrowth (remove-eaten seen))))))))

;; Nothing stands where a monument does, or it could be buried in a boulder too big to get past.
(define (remove-overgrowth ns)
  (let loop ((lms (current-landmarks)) (ns ns))
    (cond ((null? lms) ns)
          ((above-horizon? (scale (frame-up frame) (+ feet (* sight-bodies camera-h))) (landmark-up (car lms)) (sea-radius))
           (loop (cdr lms)
                 (let ((up (landmark-up (car lms))))
                   (filter-list (lambda (n) ; nothing is as much as eight degrees across, so most need no closer look
                                  (not (and (> (dot (node-center n) up) 0.99) (touching? n up (* 0.5 (monument-height))))))
                                ns))))
          (else (loop (cdr lms) ns)))))

(define (km-init) (hatch!))

(define (hatch!)
  (set! hatched-at now)
  ;; Clear the hatching spot, so the kaiju never starts inside a rock. Bigger ones, from (start!), only
  ;; need room to stand.
  (look-around!)
  (for-each (lambda (n)
              ;; A man-sized kaiju hatches between buildings. A bigger one needs room among them.
              (when (< (distance-to n) (+ (if (node-plot n) (if (< height 4.0) -1e9 (* 0.3 height)) (max (* 2.0 min-height) (* 0.5 height))) (collision-radius n)))
                (node-eat! n now)
                (thing-changed! n)))
            things)
  (set! things (remove-eaten things))
  (rest-camera!))

;; The banner holds for a moment, then fades. Play goes on underneath.
(define (hatch-alpha) (exact (round (* 255.0 (clamp (/ (- 3.5 (- now hatched-at)) 1.5) 0.0 1.0)))))

(define (open-editor!)
  (set! editor-open? #t)
  (set! editor-drag? #f)
  (set! editor-active-slider #f)
  (set! editor-preview-move #f)
  (set! editor-preview-time 0.0)
  (set! editor-preview-fire 0.0)
  (set! editor-flames '())
  (set! editor-hover-info "")
  (set! import-text "")
  (set! import-focus? #f)
  (set! preset-note "")
  (set! charge 0.0)
  (set! move #f)
  (set! queued #f))

(define (close-editor!)
  (set! editor-open? #f)
  (set! import-focus? #f)
  (set! editor-drag? #f)
  (set! editor-active-slider #f)
  (set! editor-preview-move #f)
  (set! editor-preview-fire 0.0)
  (set! editor-flames '()))

(define (current-save-data)
  (make-save-data world-seed-base here height player-build health eaten-log
                  prog (discovered-ids) comfort (campaign-damage campaign (damage-now))))

;; -- Snapshots ----------------------------------------------------------------------------------
;; What a snapshot adds to a save: ((name get set) ...), one for each part listed in (kaiju moment).
(define-syntax moment-parts
  (syntax-rules () ((_ name ...) (list (list 'name (lambda () name) (lambda (x) (set! name x))) ...))))
(define moment-table
  (append
   (moment-parts now body-h camera-h frame feet rise footing eye-line airborne? perched? escaping? gliding? wall no-grip-until corner-turn air-rate charge
                 asked jump-was-down? left-edge-at drift dash-left dashed? hard-left roll-left squash bend lag
                 facing stride look move move-time landed-hit? queued chain combo-until air-hits streak streak-until safe-until next-dodge fire meal hurt-at alert trouble-at
                 next-unit sewer? down-until breath-use-acc hitstop shake bite-until message message-until hatched-at
                 cam-look boom hurry pace-share spaciness space-pull
                 rival-feet rival-fell next-rival rival-slow-until player-slow-until pending-eaten
                 trip-from selected-dest feast grip work-until stall-until next-row next-enc level-up dive view-from space-enc-hurt-at horror-hurt-at horror-told-at)
   ;; These are changed in place, so both ways make copies.
   (let ((copies (lambda (vectors) (map vector-copy vectors))))
     (list (list 'shells (lambda () (copies shells)) (lambda (xs) (set! shells (copies xs))))))
   (list
    (list 'hunt (lambda () (hunt->list hunt)) (lambda (x) (set! caller #f) (set! next-call 0.0) (set! hunt (list->hunt x))))
    (list 'units (lambda () (map unit->list units)) (lambda (xs) (set! units (map list->unit xs))))
    (list 'rival (lambda () (and rival (rival->list rival))) (lambda (x) (set! rival (and x (list->rival x)))))
    (list 'mission (lambda () (mission->list)) (lambda (x) (list->mission! x))) ; after its foes
    (list 'rival-build (lambda () (build->alist rival-build)) (lambda (x) (set-rival-build! (parse-build x))))
    (list 'flight (lambda () (and flight (flight->list flight))) (lambda (x) (set! flight (and x (list->flight x)))))
    (list 'rocks (lambda () (map rock->list rocks)) (lambda (xs) (set! rocks (map list->rock xs))))
    (list 'held-rock (lambda () (and held-rock (rock->list held-rock))) (lambda (x) (set! held-rock (and x (list->rock x)))))
    (list 'space-enc (lambda () (and space-enc (encounter->list space-enc))) (lambda (x) (set! space-enc (and x (list->encounter x)))))
    (list 'horror (lambda () (and horror (horror->list horror))) (lambda (x) (set! horror (and x (list->horror x)))))
    (list 'world (lambda () (thing-changes world)) (lambda (xs) (for-each (lambda (x) (change-thing! world x)) xs))))))

(define (snapshot-data)
  (make-save-data world-seed-base here height player-build health eaten-log prog (discovered-ids) comfort (campaign-damage campaign (damage-now))
                  (map (lambda (part) (list (car part) ((cadr part)))) moment-table)))
(define (restore-moment! moment)
  (define elsewhere (filter-list (lambda (e) (not (= (car e) here))) eaten-log))
  (for-each (lambda (part) ((caddr part) (moment-ref moment (car part)))) moment-table)
  ;; The damage here is exact. What was eaten on other planets is still found by the log.
  (set! pending-eaten (append (filter-list (lambda (e) (= (car e) here)) pending-eaten) elsewhere))
  ;; The clock may have gone back, so these would wait for it.
  (set! next-eat-sound 0.0)
  (set! next-gore-sound 0.0)
  (set! next-fire-sound 0.0)
  (set! next-shot-sound 0.0)
  (set! subtitle-until -100.0)
  (forget-story!)
  (set! foes-slow-until -100.0)
  (set! next-roar -100.0)
  (set! gained-at -100.0)
  (set! molted-at -100.0)
  (set! split-budget 100000)
  (if flight (set! things '()) (look-around!)))

(define (slot-file slot) (if (eq? slot 'dev) (dev-save-path) (save-path slot)))
(define (slot-name slot) (if (eq? slot 'dev) "DEV" (whole slot)))
;; Where this run saves. A marked run never touches the slots, whichever one L would load.
(define (own-path) (slot-file (if dev-marked? 'dev save-slot)))
(define (save-state! . opt-path)
  (write-save-file! (current-save-data) (if (pair? opt-path) (car opt-path) (own-path))))

;; At landings, molts, checkpoints, and victory. A save from an older version stays until the player
;; saves over it, so then this only adds a note to the message on screen.
(define (autosave!)
  (if (read-old-build (own-path))
      (begin
        (say! (string-append (if (> message-until now) message "") " Old save kept: O replaces it.")
              (max 4.0 (- message-until now)))
        #f)
      (save-state!)))

;; Each step of a mission begins with one.
(define (reach-checkpoint! mission step)
  (set! campaign (campaign-checkpoint campaign mission step))
  (autosave!))

(define (next-save-slot!)
  (set! save-slot (cond ((eq? save-slot 'dev) 1)
                        ((< save-slot save-slots) (+ save-slot 1))
                        (dev-marked? 'dev)
                        (else 1)))
  (let ((data (read-save-file (slot-file save-slot))))
    (say! (string-append "Save slot " (slot-name save-slot)
                         (cond (data (string-append ": " (planet-name (save-data-planet data)) ", " (meters-text (save-data-height data)) "."))
                               ((read-old-build (slot-file save-slot)) ": an old save. L starts over with its body.")
                               (else " (no valid save).")))
          3.0)))

(define (reset-planets!)
  (do ((i 0 (+ i 1))) ((= i landable-count))
    (let ((p (vector-ref planets i)))
      (vector-set! p 4 #f)
      (vector-set! p 5 #f)
      (vector-set! p 6 #f))
    (vector-set! planet-lms i #f))
  (set! minimap-cache-up #f)
  (set! minimap-cache-ahead #f)
  (set! minimap-cache-planet -1)
  (set! minimap-cache-samples '()))

(define (load-state! . opt-path)
  (let* ((path (if (pair? opt-path) (car opt-path) (slot-file save-slot))) (data (read-save-file path)))
    (and data
         (begin
           (begin-run! data)
           (cond ((equal? path (dev-save-path)) (mark-run!))
                 (dev-marked? (unmark-run!)))
           #t))))

;; Everything not in a save starts from rest. That includes rivals, so a boss fight starts over.
(define (begin-run! data)
  (set! world-seed-base (save-data-seed data))
  (set! made-edible '())
  (reset-planets!)
  (restore-discovered! (save-data-landmarks data))
  (set! prog (save-data-progression data))
  (set! comfort (save-data-comfort data))
  (sync-mute!)
  (come-to-rest!)
  (set! starmap-open? #f)
  (set! molt-open? #f)
  (set! comfort-open? #f)
  (set! victory-open? #f)
  (set! pause-open? #f)
  (drop-mission!)
  (forget-story!)
  (set! hatched-at -100.0)
  (set! gained-at -100.0)
  (set! molted-at -100.0)
  (set! breath-use-acc 0.0)
  (release-latches!)
  (set! units '())
  (set! crowd #f)
  (set! crowd-town #f)
  (set! shells '())
  (set! flames '())
  (set! puffs '())
  (clear-gore! gore)
  (set! rival #f)
  (set! next-rival 0.0)
  (set! rival-slow-until -100.0)
  (set! player-slow-until -100.0)
  (set! foes-slow-until -100.0)
  (set! next-roar -100.0)
  (set! down-until #f)
  (set! alert 0.0)
  (set! meal 0.0)
  (set! fire full-gauge)
  (set! hurt-at -100.0)
  (set! trouble-at -100.0)
  (set! facing 0.0)
  (set! look 0.0)
  (set! stride 0.0)
  (set! shake 0.0)
  (set! bite-until 0.0)
  (set! eaten-log (save-data-eaten data))
  (set! eaten-log-len (length eaten-log))
  (set! pending-eaten (save-data-eaten data))
  ;; Damage is dated, so a snapshot's clock has to be right before it is brought back.
  (when (save-data-moment data) (set! now (moment-ref (save-data-moment data) 'now)))
  (set! saved-damage (campaign-ref (save-data-campaign data) 'damage))
  (set! saved-damage-at now)
  ;; A save can be from before the other planets grew. Where nothing is small enough to eat, start over from Home.
  (set-foot-on! (let ((p (save-data-planet data)))
                  (if (< (save-data-height data) (* 2.0 (natural-size-on (planet p 3)))) 0 p)))
  (set! campaign (campaign-mark (save-data-campaign data) 'visited here))
  ;; Whatever arms a body hatches with, it can use.
  (let ((arms (build-claws (save-data-build data)))) (unless (eq? arms 'standard) (set! campaign (campaign-mark campaign 'moves arms))))
  (set! height (save-data-height data))
  (set! body-h height)
  (set! camera-h height)
  (set! last-stage (stage-of height))
  (set! health (save-data-health data))
  (set-player-build! (save-data-build data))
  (set! editor-undo '())
  (set! feet (ground-here))
  (set! footing feet)
  (set! split-budget 100000)
  (set! cam #f)
  (set! cam-look start-look)
  (resume-mission!)
  (look-around!)
  (rest-camera!)
  (when (gone? here) (go-adrift!)) ; it was saved in space, beside a world that has been eaten
  (when (save-data-moment data) (restore-moment! (save-data-moment data))))

;; Another egg, in another solar system. The build carries over; growth, perks, mastery, and quests
;; don't. The finished run is saved first, so loading goes back to it. With an old save in the way,
;; that is up to the player.
(define (new-game-plus!)
  (if (read-old-build (own-path))
      (begin (close-victory!)
             (say! "Press O to save this run over the old file first, then V for New Game+." 6.0))
      (hatch-next-cycle!)))
(define (hatch-next-cycle!)
  (let ((cycle (+ 1 (campaign-ref campaign 'cycle))))
    (save-state!)
    (begin-run! (make-save-data (next-seed world-seed-base) 0 min-height player-build 100.0 '()
                                (make-progression) '() comfort (new-campaign cycle)))
    (km-init)
    (say! (string-append "NEW GAME+ " (whole cycle) ": your egg hatches under another sun.") 6.0)))

;; Hatches again under the same stars. The save file and comfort settings are left alone.
(define (reset-run!) (start-over! default-build))
(define (start-over! build)
  (begin-run! (make-save-data world-seed-base 0 min-height build 100.0 '() (make-progression) '() comfort))
  (set! message-until now)
  (hatch!))

;; Hatches at a later stage, under the same stars. Space starts on the way back from the last planet.
(define (begin-start! id)
  (begin-run! (start-save id world-seed-base comfort))
  (hatch!)
  (set! hatched-at -100.0)
  (when (start-in-space? id) (go-adrift!))
  (say! (string-append (string-upcase (symbol->string id)) ": " (meters-text height) ".") 4.0))

(define (save-game!)
  (when dev-marked? (set! save-slot 'dev))
  (if (save-state!)
      (say! (string-append "Saved to slot " (slot-name save-slot) ".") 2.5)
      (say! "Save failed." 2.5)))

;; A save from an older version can't continue, but its body can start a new run. The offer stands
;; while its message is up.
(define old-save-offer "This old save can't continue. Press L again for a new run with its body.")
(define (load-game!)
  (if (load-state!)
      (say! (string-append "Loaded slot " (slot-name save-slot) ": " (if flight "SPACE" (planet-name here)) " (" (meters-text height) ").") 3.0)
      (let ((body (read-old-build (slot-file save-slot))))
        (cond ((not body) (say! (string-append "No valid save in slot " (slot-name save-slot) ".") 2.5))
              ((and (> message-until now) (string=? message old-save-offer))
               (start-over! body)
               (when dev-marked? (unmark-run!)) ; as when a slot loads
               (say! "Your old body hatches again. Press O to save over the old file." 6.0))
              (else (say! old-save-offer 8.0))))))

(define (copy-build-code)
  (encode-build player-build))

(define (apply-build-code! code)
  (let ((b (decode-build code)))
    (and b
         (begin
           (apply-build! (build-fit-stage b (open-stage)))
           #t))))

(define (preset-note! ok? text)
  (set! preset-note text)
  (set! preset-note-ok? ok?))

(define (import-build!)
  (cond ((not (apply-build-code! import-text)) (preset-note! #f "Invalid build code"))
        (else
         (set! import-focus? #f)
         (preset-note! #t (if (build-equal? player-build (decode-build import-text))
                              "Imported!"
                              (string-append "Imported! Trimmed to Stage "
                                             (number->string (open-stage)) " budget"))))))

(define (save-as-rival!)
  (let* ((pool (load-rival-pool)) (code (copy-build-code)))
    (cond ((member code pool) (preset-note! #t "Already in your rival pool"))
          ((save-rival-pool! (rival-pool-add pool code))
           (preset-note! #t (string-append "Saved as rival ("
                                           (number->string (min max-rivals (+ 1 (length pool)))) "/"
                                           (number->string max-rivals) ")")))
          (else (preset-note! #f "Could not save rival")))))

(define import-keys "-0123456789abcdefghjkmnpqrstvwxyz") ; Crockford Base32 has no I, L, O, or U
(define import-length (string-length "KJ1-XXXX-XXXX-XXXX"))

(define (update-import-keys!)
  (define (edit! text) (set! import-text text) (set! preset-note ""))
  (string-for-each
   (lambda (ch)
     (when (and (km/key-pressed? (char->integer ch)) (< (string-length import-text) import-length))
       (edit! (string-append import-text (string (char-upcase ch))))))
   import-keys)
  (when (and (km/key-pressed? 8) (> (string-length import-text) 0)) ; Backspace
    (edit! (substring import-text 0 (- (string-length import-text) 1))))
  (cond ((km/key-pressed? 13) (import-build!)) ; Enter
        ((km/key-pressed? 27) (set! import-focus? #f)))) ; Esc

(define (sync-state!)
  (km/set-state! "dev-menu" dev-open?)
  (km/set-state! "dev-run" dev-marked?)
  (km/set-state! "height" height)
  (km/set-state! "perched" perched?)
  (km/set-state! "place" (cond (flight "space") (yard "yard") (else (planet-name here))))
  (km/set-state! "fire" (gauge-level fire))
  (km/set-state! "health" health)
  (km/set-state! "hunt" (symbol->string (hunt-mood hunt)))
  (km/set-state! "stage" (stage-of height))
  (km/set-state! "editing" editor-open?)
  (km/set-state! "paused" pause-open?)
  (km/set-state! "moved" (< (dot egg (frame-up frame)) 0.99999999)))

;; `(editor)` at the ~ console, which the engine answers itself in games that don't define it.
(define (editor)
  (km/console-close!)
  (open-dev-menu!))

(define (km-update dt)
  (define step? (> dev-steps 0))
  (when (and (not import-focus?) (not dev-open?) (km/key-pressed? 109)) ; M
    (toggle-mute!))
  (update-ambience!)
  (let ((menu? (or dev-open? victory-open? pause-open? editor-open? starmap-open? molt-open? comfort-open?)))
    (hold-mouse! (not menu?))
    (update-latches! (not (or menu? down-until))))
  (cond
    (step?
     (set! dev-steps (- dev-steps 1))
     (play-frame! dt)
     (sync-state!))
    (dev-open?
     (when (km/key-pressed? 27) (close-dev-menu!)) ; Esc
     (sync-state!))
    (dev-closed?
     (set! dev-closed? #f)
     (sync-state!))
    (victory-open?
     (update-victory! dt)
     (sync-state!))
    (editor-open?
     (if (and (not import-focus?) (or (km/key-pressed? 99) (km/key-pressed? 9) (km/key-pressed? 27)))
         (close-editor!)
         (update-editor! dt))
     (sync-state!))
    (starmap-open?
     (if (or (km/key-pressed? 110) (km/key-pressed? 27) (km/key-pressed? 13))
         (close-starmap!)
         (update-starmap! dt))
     (sync-state!))
    (molt-open?
     (if (or (km/key-pressed? 112) (km/key-pressed? 27))
         (close-molt!)
         (update-molt! dt))
     (sync-state!))
    (comfort-open?
     (if (or (km/key-pressed? 107) (km/key-pressed? 27))
         (close-comfort!)
         (update-comfort! dt))
     (sync-state!))
    (pause-open?
     (update-pause!)
     (sync-state!))
    ((and (not down-until) (km/key-pressed? 27)) ; Esc
     (open-pause!)
     (sync-state!))
    ((and (not flight) (not down-until) (or (km/key-pressed? 99) (km/key-pressed? 9)))
     (open-editor!)
     (sync-state!))
    ((and (not down-until) (km/key-pressed? 110)) ; N
     (open-starmap!)
     (sync-state!))
    ((and (not flight) (not down-until) (km/key-pressed? 112)) ; P
     (open-molt!)
     (sync-state!))
    ((and (campaign-ref campaign 'won) (not flight) (not down-until) (km/key-pressed? 118)) ; V
     (open-victory!)
     (sync-state!))
    ((and (not down-until) (km/key-pressed? 107)) ; K
     (open-comfort!)
     (sync-state!))
    ((and (not flight) (not down-until) (km/key-pressed? 108)) ; L
     (load-game!)
     (sync-state!))
    ((and (not flight) (not down-until) (km/key-pressed? 111)) ; O
     (save-game!)
     (sync-state!))
    ((and (not flight) (not down-until) (km/key-pressed? 106)) ; J
     (next-save-slot!)
     (sync-state!))
    (else
     (when (km/key-pressed? 103) ; G
       (set! minimap-open? (not minimap-open?)))
     (when (and yard (km/key-pressed? 98)) (reset-yard!)) ; B
     (unless dev-paused? (play-frame! dt))
     (sync-state!))))

(define (play-frame! dt) (if (> hitstop 0.0) (hold-still! dt) (update-game! dt)))

;; Hitstop: nothing moves, not even the clock, but attacks can still be queued.
;; ponytail: a space dodge pressed in these two or three frames is lost. Queue it too if anyone notices.
(define (hold-still! dt)
  (set! hitstop (max 0.0 (- hitstop dt)))
  (mouse-look!)
  (unless down-until (read-attack-keys!)))

(define (update-game! dt)
  (set! now (+ now dt))
  (set! campaign (campaign-play campaign (campaign-stage height) dt))
  (set! shake (max 0.0 (- shake dt)))
  (set! body-h (ease body-h height 6.0 dt))
  (set! camera-h (ease camera-h height (tuned 'camera-size-ease) dt))
  (mouse-look!)
  (update-lock! dt)
  (let ((turn (* 1.6 (comfort-turn-speed comfort) dt (key-axis 113 114)))) ; Q and R
    (cond ((not flight) (turn-view! turn))
          (down-until #f)
          ((comfort-level-horizon? comfort) (look-around-space! turn 0.0 0.0))
          ((not (= turn 0.0)) (look-around-space! 0.0 0.0 turn))))
  (call-with-values (lambda () (digest meal (* growth-rate dt) height))
    (lambda (growth left)
      (set! meal left)
      (set! height (grow height (+ 1.0 growth)))))
  (when (and down-until (> now down-until)) (wake-up!))
  (unless (or down-until flight)
    (unless dive (read-sewer-key!) (unless sewer? (read-dash-key!)) (read-lock-key!) (read-let-go-key!))
    (cond (wall (cling! dt)) (dive (steer-dive! dt)) (else (walk! dt)))
    (check-landmarks!))
  (set! wall-tilt (ease wall-tilt (if wall 1.0 0.0) 16.0 dt))
  (set! space-pull (ease space-pull (if flight 1.0 0.0) 3.0 dt))
  (set! spaciness (ease spaciness space-pull 3.0 dt))
  (cond
    (flight (update-flight! dt))
    (wall #f)
    (airborne? (let ((before (altitude))) (fly! dt) (when dive (follow-dive! before))))
    (else (stand!)))
  (when (and view-from (not flight) (> (- now (vector-ref view-from 2)) view-seconds)) (set! view-from #f))
  (unless (or flight down-until sewer?) (read-jump-key! dt))
  (set! footing (if (and (not flight) (or airborne? perched? (> (abs (- footing feet)) (* 0.1 height))))
                    (ease footing (if airborne? (floor-below feet) feet) 5.0 dt)
                    feet))
  (unless (or flight yard) (update-rubble! dt))
  (unless flight (step-waves! dt))
  (if flight (set! things '()) (look-around!))
  (unless (or yard down-until sewer?) (if flight (when (km/key-pressed? 116) (grab-or-throw-rock!)) (read-grab-keys!))) ; T
  (unless (or airborne? down-until sewer?)
    ;; Feet trample people and animals underfoot; inanimate food and small cars ahead are eaten too.
    (let ((eat-r (swallow-reach)))
      (trample-at! (frame-up frame) eat-r #f)
      (trample-at! (ahead (* 0.20 height)) (* 0.85 eat-r) #f)
      (unless (> reaching-until now) (eat-inanimate! (ahead (* 0.65 height)) eat-r))))
  (unless (or down-until sewer?) (update-attacks! dt))
  (update-army! dt)
  (unless flight (update-rival! dt))
  (unless (or flight yard) (update-foe-throw!))
  (update-crowd! dt)
  (update-mission! dt)
  (set! look (turn-toward look facing 22.0 dt))
  (when (and (not flight) (> (wading) 0.2)) (gore-wash! gore (* 0.8 dt)))
  (when (eq? 'bite
             (gore-step-bite! gore (bite-jaw-point) (frame-up frame) (forward)
                              drift (if flight (length-of (my-spot)) feet)
                              now km/rand-range gore-seen?))
    (play-gore-sfx! 'tear))
  (when (gore-step! gore now dt
                    (lambda (u) (if flight 0.0 (terrain-radius world u)))
                    gore-wall-at gore-anchor-ok? km/rand-range gore-seen?)
    (play-gore-sfx! 'splat))
  (set! shards (step-shards shards now dt))
  (set! decals (live-decals decals now))
  (set! puffs (let loop ((ps puffs) (out '()))
                (cond ((null? ps) out)
                      ((> (- now (vector-ref (car ps) 1)) 0.6) (loop (cdr ps) out))
                      (else (loop (cdr ps) (cons (car ps) out))))))
  ;; Last, so that no other message in this frame hides a molt's.
  (let ((st (stage-of height)))
    (when (> st last-stage) (molt! st))
    (set! last-stage st))
  (when yard (step-yard! dt))
  (update-camera! dt))

;; A new stage. The old skin bursts off, wounds close, and everything around feels it.
(define (molt! stage)
  (set! molted-at now)
  (set! health 100.0)
  (set! shake 1.0)
  (freeze!)
  (let ((hide (vector-ref (build-skin player-build) 0)))
    (puff! (body-point) (* 1.2 height) hide)
    (debris! 24 (body-point) (* 0.12 height) hide (if flight #f feet)))
  (play-sfx! 'roar roar-sound 0.9 0.6 "[MOLT]")
  (say! (string-append "MOLT! STAGE " (whole stage) ": " (stage-title stage) ". "
                       (if (stage-perk prog stage) "C to edit." "Press P to choose a Molt Perk, C to edit.")
                       ;; Nothing else would point the way to the ending.
                       (if (and (eq? (stage-named stage) 'frost) (not (= here frost)) (not (campaign-ref campaign 'won)))
                           " Something calls from FROST." ""))
        5.0)
  (autosave!))
(define (stage-title stage) (string-upcase (symbol->string (stage-named stage))))
;; How far the flash of a molt has faded, from 1 to 0.
(define (molt-glow) (clamp (- 1.0 (/ (- now molted-at) 1.2)) 0.0 1.0))

;; -- Missions --------------------------------------------------------------------------------
;; (kaiju mission) has the rules and the missions themselves.

;; The unit vector to a place, as missions name them.
(define (place-up place)
  (cond ((pair? place) (town-direction (town-numbered world 0) (car place) (cadr place)))
        ((memq place district-ids) (frame-up (district-frame world place)))
        (else (landmark-place place))))
;; A clear spot by it: the nearest road, or out in the wild a little short of it.
(define (place-frame place)
  (let ((up (place-up place))) (or (road-near world up) (short-of up))))
(define (missions-here)
  (if (or mission yard flight) '() (open-missions here (stage-of height) (campaign-ref campaign 'missions))))
;; The one that could start right here, or #f.
(define (mission-offered)
  (and (not (or airborne? sewer? down-until))
       (let ((near (filter-list (lambda (m) (< (meters-from (frame-up frame) (place-up (mission-place m))) (+ 6.0 (* 1.5 height)))) (missions-here))))
         (and (pair? near) (car near)))))
(define (step-place) (and mission (step-ref (task-step mission) 'at #f)))
;; What the maps and the screen point to.
(define (mission-marks)
  (cond ((step-place) => (lambda (place) (list (place-up place)))) (else (map (lambda (m) (place-up (mission-place m))) (missions-here)))))

(define (start-mission! m)
  (forget-story!)
  (begin-step! m 0 #t)
  (say! (string-append "MISSION: " (string-upcase (mission-title m))) 4.0)
  (reach-checkpoint! (mission-id m) 0))
;; `told?` is whether to tell its part of the story. A second try leaves that out.
(define (begin-step! m i told?)
  (drop-mission!)
  (set! mission (begin-task m i))
  (let* ((step (task-step mission)) (foes (step-ref step 'foes '())) (trouble (step-ref step 'alert #f)))
    (when told? (set! story (append story (step-ref step 'lines '()))))
    (when (or trouble (pair? foes))
      (set! alert (max alert (or trouble 1.0)))
      (set! trouble-at now)
      (hunt-report! hunt (frame-up frame)))
    (send-foes! foes)))
(define (drop-mission!)
  (set! mission #f)
  (set! mission-foes '())
  (set! ruined '())
  (set! retry-at #f))
(define (send-foes! foes)
  (for-each (lambda (foe)
              (let* ((kind (car foe)) (a (km/rand-range 0.0 (* 2.0 pi)))
                     (up (frame-up (frame-walk (level-frame (if (step-place) (place-up (step-place)) (frame-up frame))) (sin a) (cos a) (/ (cadr foe) (planet-radius)))))
                     (road (and (memq kind '(police armed soldier armored tank hunter)) (road-near world up))))
                (if (memq kind '(rival ruler progenitor))
                    (begin (spawn-enemy! kind (cadr foe)) (set! mission-foes (cons rival mission-foes)))
                    (let ((u (make-unit kind (if road (frame-up road) up) height (km/rand-range 0.0 0.999))))
                      (set! units (cons u units))
                      (set! mission-foes (cons u mission-foes))))))
            foes)
  (set! next-wave (+ now 4.0)))
;; Still about, or in the kaiju's hands or in midair after a throw.
(define (foe-left? who)
  (or (foe-alive? who) (pair? (filter-list (lambda (p) (eq? who (rubble-cargo p))) rubble))))

;; What the step under way protects, as a unit vector, or #f.
(define (guarded-spot) (and mission (eq? 'protect (step-goal (task-step mission))) (place-up (step-place))))
(define siege-reach 45.0)
(define (besieging? u) (and (guarded-spot) (memq u mission-foes) (not (unit-aloft? u)) (< (meters-from (unit-up u) (guarded-spot)) (max siege-reach (* 2.0 height)))))

;; What happens around it: see `task-tell!`.
(define (tell-mission! event kind) (when (and mission (not retry-at)) (task-tell! mission event kind)))
(define (foe-falls! who)
  (when (memq who mission-foes)
    (set! mission-foes (filter-list (lambda (f) (not (eq? f who))) mission-foes))
    (tell-mission! 'beat (if (unit? who) (unit-kind who) 'rival))))
;; Something is brought down for good, or a building by half. It counts once.
(define (ruin! node)
  (when (and mission (not (memq node ruined)))
    (set! ruined (cons node ruined))
    (tell-mission! 'destroy (thing-kind (node-thing node)))))

(define (update-mission! dt)
  (when (and (pair? story) (> now story-until))
    (set! story-line (car story))
    (set! story (cdr story))
    (set! story-until (+ now (line-seconds story-line))))
  (cond ((not mission) (when (km/key-pressed? 13) (let ((m (mission-offered))) (when m (start-mission! m))))) ; Enter
        ((or yard flight (not (= here (mission-planet (task-mission mission))))) (leave-mission!))
        (down-until #f) ; `wake-up!` goes back to the checkpoint
        (retry-at (when (> now retry-at) (retry-step!)))
        (else
         (set! mission-foes (filter-list foe-left? mission-foes))
         (if (pair? mission-foes) (set! next-wave (+ now 4.0))
             (when (> now next-wave) (send-foes! (task-wave mission 0))))
         (let ((what (task-watch! mission dt (if (step-place) (meters-from (frame-up frame) (place-up (step-place))) 0.0) (+ height (if airborne? 0.0 (altitude)))
                                  (and (can-hide? height) (not (eq? 'unseen (hunt-mood hunt)))) (length (filter-list (lambda (f) (and (unit? f) (besieging? f))) mission-foes)))))
           (cond ((eq? what 'done) (next-step!))
                 (what (fail-step! what)))))))
(define retry-seconds 2.5)
(define (fail-step! why)
  (set! retry-at (+ now retry-seconds))
  (say! (string-append why " Back to the last checkpoint.") retry-seconds))
(define (retry-step!)
  (let ((m (task-mission mission)) (i (task-index mission)))
    (wake-at! (place-frame (mission-return m i)))
    (begin-step! m i #f)))
(define (next-step!)
  (let ((m (task-mission mission)) (i (+ 1 (task-index mission))))
    (if (= i (length (mission-steps m))) (finish-mission-now! m)
        (begin
          (begin-step! m i #t)
          (play-sfx! 'chime chime-sound 0.35 1.3 "[CHIME]")
          (say! (string-append "CHECKPOINT. " (step-text (task-step mission)) ".") 3.0)
          (reach-checkpoint! (mission-id m) i)))))
;; The reward comes once, even if the dev menu finishes it again.
(define (finish-mission-now! m)
  (define new? (not (campaign-marked? campaign 'missions (mission-id m))))
  (drop-mission!)
  (set! campaign (campaign-no-checkpoint (campaign-mark campaign 'missions (mission-id m))))
  (set! story (append story (mission-ending m)))
  (when new? (claim-reward! 'mission 1.0 (mission-points m)))
  (play-sfx! 'chime chime-sound 0.5 1.0 "[CHIME]")
  (say! (string-append "MISSION COMPLETE: " (string-upcase (mission-title m)) (if new? (string-append ". You grow, and earn " (count-text (mission-points m) "move point") ".") ".")) 5.0)
  (autosave!))
(define (count-text n what) (string-append (whole n) " " what (if (= n 1) "" "s")))
(define (leave-mission!)
  (say! (string-append "You left " (string-upcase (mission-title (task-mission mission))) ". It starts over from its place.") 4.0)
  (drop-mission!)
  (forget-story!)
  (set! campaign (campaign-no-checkpoint campaign)))
(define (forget-story!)
  (set! story '())
  (set! story-line #f)
  (set! story-until -100.0))
;; After loading: back to the checkpoint, unless the game no longer has it.
(define (resume-mission!)
  (let* ((saved (campaign-ref campaign 'checkpoint)) (m (and (pair? saved) (find-mission (car saved)))))
    (if (and m (= here (mission-planet m)) (< (cadr saved) (length (mission-steps m))))
        (begin
          (set! frame (place-frame (mission-return m (cadr saved))))
          (set! feet (ground-here))
          (set! footing feet)
          (begin-step! m (cadr saved) #t))
        (set! campaign (campaign-no-checkpoint campaign)))))
;; For snapshots, with foes as their places in `units`.
(define (mission->list)
  (define (place-of who) (if (unit? who) (let loop ((us units) (i 0)) (cond ((null? us) #f) ((eq? who (car us)) i) (else (loop (cdr us) (+ i 1))))) 'rival))
  (and mission (append (task->list mission) (list retry-at next-wave (filter-list (lambda (x) x) (map place-of mission-foes))))))
(define (list->mission! x)
  (drop-mission!)
  (set! mission (and x (list->task (take-n x 5))))
  (when mission
    (set! retry-at (list-ref x 5))
    (set! next-wave (list-ref x 6))
    (set! mission-foes (filter-list (lambda (who) who)
                                    (map (lambda (i) (cond ((eq? i 'rival) rival) ((< i (length units)) (list-ref units i)) (else #f))) (list-ref x 7))))))

;; -- Landmarks --------------------------------------------------------------------------------

;; Coming close to a monument, or attacking or breathing near it, wakes it for good.
(define (check-landmarks!)
  (let ((reach (wake-reach height (or move (gauge-burning? fire) (km/key-down? 101))))) ; E
    (for-each wake-landmark! (discover-nearby! (current-landmarks) (frame-up frame) (/ reach (planet-radius))))))

(define (wake-landmark! lm)
  (let* ((qid (landmark-quest-kind (landmark-kind lm)))
         (open? (and qid (not (quest-complete? prog qid here))))
         (found (string-append "DISCOVERED: " (landmark-name lm) "!")))
    (set! woken (cons (cons lm now) (remove-faded woken)))
    (play-sfx! 'chime chime-sound 0.5 1.0 "[CHIME]")
    (claim-reward! 'discovery 1.0)
    ;; Finishing the quest has its own message.
    (unless (and open? (advance-world-quest! qid))
      (say! (if open?
                (string-append found (if (eq? qid 'ancient-monolith) " Old runes flare. " " The land stirs. ")
                               (whole (quest-progress prog qid here)) "/" (whole (quest-goal (find-quest qid))))
                found)
            4.0))))

;; How far the ring around a monument that just woke has spread, from 0 to 1, or #f.
(define (wake-pulse lm)
  (let* ((entry (assq lm woken)) (age (and entry (/ (- now (cdr entry)) wake-seconds))))
    (and age (< age 1.0) age)))
(define (remove-faded entries)
  (let loop ((es entries) (out '()))
    (cond ((null? es) (reverse out))
          ((wake-pulse (caar es)) (loop (cdr es) (cons (car es) out)))
          (else (loop (cdr es) out)))))

;; -- Draw ------------------------------------------------------------------------------------
;; Drawing and overlays share this file's state, so they are included, not imported. Like the sounds,
;; they are found from the directory above kaiju/.
(include "kaiju/render/meshes.scm" "kaiju/render/scene.scm" "kaiju/render/crowd.scm" "kaiju/render/wrecks.scm" "kaiju/render/actors.scm" "kaiju/render/gore.scm" "kaiju/render/space.scm" "kaiju/render/hud.scm" "kaiju/render/mission.scm"
         "kaiju/overlays/editor.scm" "kaiju/overlays/starmap.scm" "kaiju/overlays/molt.scm"
         "kaiju/overlays/comfort.scm" "kaiju/overlays/victory.scm" "kaiju/overlays/pause.scm"
         "kaiju/overlays/yard.scm" "kaiju/overlays/dev.scm")

(define (km-draw)
  (cond (victory-open? (draw-victory!))
        (editor-open? (draw-editor!))
        (starmap-open? (draw-starmap!))
        (molt-open? (draw-molt!))
        (comfort-open? (draw-comfort!))
        (pause-open? (draw-pause!))
        (else
         (draw-game!)
         (when dev-open? (draw-dev-menu!)))))

(define (draw-game!)
  (define my-cam (steady-cam))
  (define pose (my-pose))
  (define body-alpha ; the kaiju fades when the camera has to squeeze up against it
    (let ((gap (/ (length-of (minus (camera-eye my-cam) (body-point))) body-h)))
      (exact (round (* 255.0 (clamp (/ (- gap 0.6) 0.6) 0.0 1.0))))))
  (set! cam my-cam)
  (set! eye-radius (length-of (camera-eye cam)))
  (begin-scene!)
  (when (and (planet-in-view? cam) (planet-near?))
    (draw-planet!)
    (draw-monuments!)
    (when yard (draw-yard!))
    (for-each draw-decal! (reverse decals))
    (draw-gore-surfaces!))
  (draw-worlds!)
  (when (and rival (not flight) (not (rival-hidden?)))
    (when (< (rival-sunk) 0.0) (draw-kaiju-shadow! (rival-pose) (- rival-feet (rival-lift rival))))
    (draw-danger!)
    (draw-kaiju! (rival-pose) 255)
    (unless (rival-winding? rival) (draw-slashes! (rival-pose))))
  (unless flight (draw-crowd!))
  (draw-units!)
  (for-each draw-shell! shells)
  (unless flight (draw-hunt!))
  (unless (or flight sewer?) (draw-kaiju-shadow! (upright-pose) (max (floor-below feet) (terrain-radius world (frame-up frame)))))
  (when flight (draw-space!))
  (when dive (draw-dive-spot! here dive))
  (unless (or flight yard) (draw-mission-places!))
  (if sewer? (draw-in-sewer!) (draw-kaiju! pose (if (< now safe-until) (quotient body-alpha 2) body-alpha)))
  (for-each draw-fall! falls)
  (for-each draw-rubble! rubble)
  (draw-gore-bodies! pose)
  (unless flight (draw-aim!) (draw-foe-throw!))
  (for-each draw-shard! shards)
  (for-each draw-puff! puffs)
  (for-each draw-wave! waves)
  (for-each draw-flame! flames)
  (draw-slashes! pose)
  ;; From here on it is all flat, over the world.
  (for-each (lambda (u) (draw-warning! (if (eq? 'police (branch (unit-kind u))) 'police 'army) (unit-point u) 10 (unit-hidden? u) 255 84 60)) units)
  (for-each draw-unit-health! units)
  (unless flight (draw-hunt-labels!))
  (when (and rival (not flight))
    (unless (rival-hidden?) (draw-rival-health!))
    (draw-warning! 'rival (rival-point 0.5) 15 (rival-hidden?) 206 110 255))
  (when target (draw-lock!))
  (unless (or flight yard) (draw-mission-labels!))
  (when yard (draw-yard-labels!))
  (draw-shapes!)
  (draw-hit-areas!)
  (when (or down-until (< (- now hurt-at) 0.12))
    (let* ((raw-al (if down-until (clamp (* 80.0 (- 3.0 (- down-until now))) 40.0 230.0) 45.0))
           (al (exact (round (apply-flash comfort raw-al)))))
      (when (> al 0)
        (km/rect 0 0 (km/width) (km/height) 150 20 20 al))))
  (let ((al (exact (round (apply-flash comfort (* 210.0 (molt-glow)))))))
    (when (> al 0) (km/rect 0 0 (km/width) (km/height) 255 246 214 al)))
  (when flight
    (draw-speed-lines!)
    (draw-world-markers!)
    (when space-enc (draw-space-encounter-hud!))
    (when horror (draw-horror-hud!)))
  (draw-hud!)
  (unless (or flight yard) (draw-mission-panel!))
  (draw-story!)
  (when (and rival (not flight)) (draw-nameplate!))
  (when (and (not flight) (not yard) minimap-open?)
    (draw-minimap!))
  (draw-dev-hud!))

;; The camera with its shake, and its sway while the kaiju walks.
(define (steady-cam)
  (let ((kick (* 0.022 (apply-shake comfort shake)))
        (sway (if (or flight free-view airborne? (reduced-motion-on?)) 0.0 (* 0.006 hurry (by-size 'sway) (comfort-sway comfort)))))
    (jolt-camera (the-camera)
                 (+ (* kick (sin (* 90.0 now))) (* sway (sin stride)))
                 (+ (* kick (cos (* 73.0 now))) (* 0.7 sway (cos (* 2.0 stride))))
                 (* 0.8 sway (sin stride)))))
