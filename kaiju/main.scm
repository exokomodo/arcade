;; Kaiju prototype: walk around a small round planet, seen from above, and grow.
;; Rules and numbers come from the design tickets (exokomodo/arcade#4). Lengths are in meters.
(import (scheme base) (scheme inexact) (scheme sort) (kaiju sphere) (kaiju world) (kaiju attack))

;; -- Tuning ----------------------------------------------------------------------------------
(define camera-bodies 6.0)     ; camera distance in body heights
(define sprint 2.5)            ; Shift multiplies walking speed
(define crush-ratio 0.75)      ; anything shorter than this much of the kaiju is food
(define nutrition 0.4)         ; mass gained per unit of volume eaten at 8 m
(define late-nutrition 0.35)   ; how fast that rises with size, so late growth doesn't crawl
(define regrow-seconds 60.0)
;; Reach of each attack, in body heights.
(define claw-ahead 0.7)        ; claws hit around a spot this far in front
(define claw-reach 0.42)
(define tail-reach 0.8)        ; the tail hits all around
(define slam-reach 0.9)        ; so does a slam, and a high one reaches further
(define step-up 0.2)           ; highest ledge the kaiju steps onto, in body heights
(define min-height 8.0)
(define max-height 2500.0)

;; -- State -----------------------------------------------------------------------------------
(define world (make-world (km/seed)))
(define frame (world-start world))
(define egg (frame-up frame))
(define height min-height)     ; true size
(define body-h min-height)     ; drawn size, easing toward height
(define camera-h min-height)   ; camera's idea of size, easing more slowly
(define feet (terrain-radius world egg)) ; distance of the feet from the planet's center
(define rise 0.0)              ; vertical speed while airborne
(define airborne? #f)
(define perched? #f)           ; standing on a roof
(define footing feet)          ; radius the camera treats as the floor, easing between roofs and ground
(define escaping? #f)
(define air-rate 1.0)          ; big jumps play faster than real time
(define charge 0.0)
(define facing 0.0)            ; radians clockwise from the top of the screen
(define stride 0.0)
(define look 0.0)              ; drawn facing, turning toward `facing`
(define move #f)               ; attack under way: right, left, tail, slam, or #f
(define move-time 0.0)
(define landed-hit? #f)        ; whether that attack has hit yet
(define queued? #f)            ; a click during an attack starts the next one
(define last-move #f)
(define combo-until 0.0)
(define fire full-gauge)
(define flames '())
(define next-fire-sound 0.0)
(define bite-until 0.0)        ; the head dips after eating
(define shake 0.0)
(define now 0.0)
(define message "")
(define message-until 0.0)
(define puffs '())             ; #(world-point born radius)
(define ground '())            ; visible ground nodes
(define things '())            ; visible nodes with a thing standing on them
(define shrink 1.0)            ; size of the smallest kind of thing, which is about to be outgrown
(define finest 0)              ; level of that kind
(define split-budget 100000)   ; terrain cells made per frame; unlimited for the first frame only

(define (clamp x lo hi) (max lo (min hi x)))
(define (ease from to rate dt) (+ from (* (- to from) (- 1.0 (exp (- (* rate dt)))))))
(define (say! text seconds) (set! message text) (set! message-until (+ now seconds)))
(define (ground-here) (terrain-radius world (frame-up frame)))
(define (altitude) (max 0.0 (- feet (ground-here))))
;; What the kaiju would stand on here. Roofs up to a small step above `from` count. Food doesn't
;; hold it up; it gets crushed.
(define (floor-below from)
  (floor-radius world things (frame-up frame) (+ from (* step-up height)) (* 0.15 height)
                (lambda (t) (not (food? t)))))
(define (hang) (max 0.0 (- feet footing)))
(define (camera-distance) (+ (* camera-bodies camera-h) (* 1.2 (hang))))
(define (the-camera)
  (make-camera frame (+ feet (* 0.35 camera-h) (* -0.35 (hang))) (camera-distance)
               (inexact (km/width)) (inexact (km/height))))
(define (puff! point radius)
  (set! puffs (cons (vector point now radius) puffs)))
;; Sounds. A missing file loads as 0, which plays nothing.
(define (load-sound name) (km/load-sound (string-append "kaiju/sounds/" name ".wav")))
(define step-sound (load-sound "step"))
(define eat-sound (load-sound "eat"))
(define smash-sound (load-sound "smash"))
(define land-sound (load-sound "land"))
(define jump-sound (load-sound "jump"))
(define swing-sound (load-sound "swing"))
(define fire-sound (load-sound "fire"))
(define muted? #f)
(define next-eat-sound 0.0)
;; Bigger kaiju sound deeper. A little variation keeps repeats from sounding mechanical.
(define (play! sound volume . pitch)
  (km/play-sound sound volume 0.0
                 (* (if (pair? pitch) (car pitch) 1.0)
                    (clamp (expt (/ min-height height) 0.16) 0.45 1.0) (+ 1.0 (* 0.09 (sin (* 977.0 now)))))))

;; -- Update ----------------------------------------------------------------------------------

(define (key-axis neg pos) (- (if (km/key-down? pos) 1.0 0.0) (if (km/key-down? neg) 1.0 0.0)))

(define (collision-radius node)
  (let ((t (node-thing node)))
    (case (thing-kind t)
      ((tree) (* 0.4 (thing-width t)))
      ((cow) (thing-width t))
      (else (* 0.5 (thing-width t) (cell-size (node-level node)))))))

(define (distance-to node) (distance-from (frame-up frame) node))
(define (distance-from spot node)
  (let ((d (add (node-center node) (scale spot -1.0))))
    (* planet-radius (sqrt (dot d d)))))
(define (touching? node spot reach) (< (distance-from spot node) (+ reach (collision-radius node))))
;; The spot `meters` in front of the kaiju.
(define (ahead meters) (frame-up (frame-walk frame (sin facing) (cos facing) (/ meters feet))))

(define (food? t) (<= (thing-height t) (* crush-ratio height)))

;; Something too tall to eat is in the way, unless the kaiju is above it. Moving away from it is always allowed, so growing or
;; landing up against a building never traps the kaiju.
(define (blocked? from)
  (let loop ((ns things))
    (and (pair? ns)
         (or (and (not (food? (node-thing (car ns))))
                  (> (roof-radius (car ns)) (+ feet (* step-up height)))
                  (< (distance-to (car ns)) (+ (collision-radius (car ns)) (* 0.25 height)))
                  (> (dot (node-center (car ns)) (frame-up frame)) (dot (node-center (car ns)) from)))
             (loop (cdr ns))))))

(define (volume node)
  (let* ((t (node-thing node)) (h (thing-full-height t)) (w (thing-width t)))
    (case (thing-kind t)
      ((tree) (* 2.5 w w h))
      ((cow) (* 20.0 w w h))
      (else (* (if (eq? (thing-kind t) 'rock) 0.35 1.0) h (square (* w (cell-size (node-level node)))))))))

(define (swallow! node share)
  (let ((t (node-thing node)))
    (thing-eat! t now)
    (puff! (thing-point node 0.0) (max (* 0.12 height) (collision-radius node)))
    (when (>= now next-eat-sound)
      (set! next-eat-sound (+ now 0.11))
      (play! eat-sound (clamp (* 0.7 (/ (thing-full-height t) height)) 0.12 0.5)))
    (set! height (min max-height
                      (expt (+ (* height height height)
                               (* share nutrition (expt (/ height min-height) late-nutrition) (volume node)))
                            (/ 1.0 3.0))))))

(define (eat-within! spot reach)
  (for-each
   (lambda (node)
     (let ((t (node-thing node)))
       (when (and (food? t) (> (roof-radius node) (- feet (* 0.5 height)))
                  (touching? node spot reach))
         (set! bite-until (+ now 0.2))
         (swallow! node 1.0))))
   things)
  (set! things (remove-eaten things)))
(define (remove-eaten ns)
  (let loop ((ns ns) (out '()))
    (cond ((null? ns) out)
          ((thing-eaten? (node-thing (car ns))) (loop (cdr ns) out))
          (else (loop (cdr ns) (cons (car ns) out))))))

(define (remove-finest ns)
  (let loop ((ns ns) (out '()))
    (cond ((null? ns) out)
          ((= (node-level (car ns)) finest) (loop (cdr ns) out))
          (else (loop (cdr ns) (cons (car ns) out))))))

;; -- Attacks ----------------------------------------------------------------------------------

;; Hit everything near `spot`: food gets eaten, and things too tall to eat lose `power` body
;; heights. The roof underfoot is only hit when nothing else is.
(define (hit! spot reach power)
  (define count (length things))
  (define hit? #f)
  (define (knock! node)
    (let ((t (node-thing node)))
      (thing-height-set! t (max (* 0.6 height) (- (thing-height t) (* power height))))
      (puff! (thing-point node (thing-height t)) (* 0.8 (collision-radius node)))
      (set! hit? #t)))
  (define (under? node) (<= (roof-radius node) (+ feet (* step-up height))))
  (define targets
    (let loop ((ns things) (out '()))
      (cond ((null? ns) out)
            ((and (not (food? (node-thing (car ns)))) (touching? (car ns) spot reach)) (loop (cdr ns) (cons (car ns) out)))
            (else (loop (cdr ns) out)))))
  (eat-within! spot reach)
  (for-each (lambda (n) (unless (under? n) (knock! n))) targets)
  (unless (or hit? (< (length things) count))
    (for-each (lambda (n) (when (touching? n (frame-up frame) (* 0.15 height)) (knock! n))) targets))
  (when hit?
    (set! shake 0.15)
    (play! smash-sound 0.55)))

(define (claw!) (hit! (ahead (* claw-ahead height)) (* claw-reach height) 0.3))
(define (tail-spin!) (hit! (frame-up frame) (* tail-reach height) 0.45))

(define (move-length kind) (case kind ((tail) 0.45) ((slam) 60.0) (else 0.26)))
(define (move-progress) (min 1.0 (/ move-time (move-length move))))

(define (start-move! kind)
  (set! move kind)
  (set! move-time 0.0)
  (set! landed-hit? #f)
  (set! queued? #f)
  (case kind
    ((tail) (play! swing-sound 0.4 0.7))
    ((slam)
     (set! rise (- (jump-speed height 5.0)))
     (play! swing-sound 0.4 0.55))
    (else (play! swing-sound 0.3))))

;; Right claw, left claw, tail spin. Pausing starts over.
(define (next-in-combo)
  (cond ((> (- now combo-until) 0.0) 'right)
        ((eq? last-move 'right) 'left)
        ((eq? last-move 'left) 'tail)
        (else 'right)))

(define (update-attacks! dt)
  (define click? (km/mouse-pressed? 0))
  (define fire-key? (km/key-down? 101)) ; E
  (define burn? (or fire-key? (km/mouse-down? 2)))
  (when (or click? (and burn? (not fire-key?)))
    (set! facing (aim-angle (the-camera) frame feet (km/mouse-x) (km/mouse-y))))
  (when (or click? (km/key-pressed? 102)) (set! queued? #t)) ; F
  (when move
    (set! move-time (+ move-time dt))
    (when (and (not landed-hit?) (not (eq? move 'slam)) (> (move-progress) 0.35))
      (set! landed-hit? #t)
      (if (eq? move 'tail) (tail-spin!) (claw!)))
    (when (>= (move-progress) 1.0)
      (set! last-move move)
      (set! combo-until (+ now 0.45))
      (set! move #f)))
  (when (and queued? (not move))
    (cond ((not airborne?) (start-move! (next-in-combo)))
          ((and (not escaping?) (< (altitude) (* 12.0 height))) (start-move! 'slam))
          (else (set! queued? #f))))
  (set! fire (gauge-step fire burn? dt))
  (when (gauge-burning? fire) (breathe! dt))
  (set! flames (let loop ((fs flames) (out '()))
                 (cond ((null? fs) out)
                       ((> (- now (vector-ref (car fs) 2)) flame-seconds) (loop (cdr fs) out))
                       (else (loop (cdr fs) (cons (car fs) out)))))))

;; Kaiju-relative directions: forward, and to its right.
(define (forward) (add (scale (frame-ahead frame) (cos facing)) (scale (frame-right frame) (sin facing))))
(define (rightward) (add (scale (frame-right frame) (cos facing)) (scale (frame-ahead frame) (- (sin facing)))))

(define flame-seconds 0.7)
(define (breathe! dt)
  (define f (forward))
  (define r (rightward))
  (define (jitter) (km/rand-range -1.0 1.0))
  (when (>= now next-fire-sound)
    (set! next-fire-sound (+ now 0.16))
    (play! fire-sound 0.4))
  ;; Each flame is #(start velocity born), in meters.
  (let ((mouth (add (scale (frame-up frame) (+ feet (* 0.76 height))) (scale f (* 0.66 height))))
        (speed (/ (* (- flame-length 0.5) height) flame-seconds)))
    (do ((i 0 (+ i 1))) ((= i 3))
      (set! flames
            (cons (vector mouth
                          (add (scale f (* speed (+ 0.95 (* 0.12 (jitter)))))
                               (add (scale r (* 0.22 speed (jitter)))
                                    (scale (frame-up frame) (* speed (+ -0.3 (* 0.08 (jitter)))))))
                          (- now (* i 0.005)))
                  flames))))
  (for-each
   (lambda (node)
     (let* ((t (node-thing node)) (k (/ planet-radius height))
            (d (add (node-center node) (scale (frame-up frame) -1.0))))
       (when (and (> (roof-radius node) (- feet (* 0.5 height)))
                  (< (- feet (node-radius node)) (* 2.0 height))
                  (in-flames? (* k (dot d r)) (* k (dot d f)) (/ (collision-radius node) height)))
         (thing-height-set! t (- (thing-height t) (* dt (max (* 0.9 height) (* 2.5 (thing-full-height t))
                                                            ))))
         (when (< (km/rand) 0.15) (puff! (thing-point node (max 0.0 (thing-height t))) (collision-radius node)))
         ;; Burned food still feeds, but not as well.
         (when (< (thing-height t) (* 0.15 (min height (thing-full-height t)))) (swallow! node 0.6)))))
   things)
  (set! things (remove-eaten things)))

(define (try-walk! mx my angle)
  (let ((old frame))
    (set! frame (frame-walk frame mx my angle))
    (or (not (blocked? (frame-up old))) (begin (set! frame old) #f))))

(define (turn-toward from to rate dt)
  (let ((turn (- to from)))
    (ease from (- to (* 2.0 pi (round (/ turn (* 2.0 pi))))) rate dt)))

(define (walk! dt)
  (let* ((x (+ (key-axis 97 100))) (y (key-axis 115 119)) (len (sqrt (+ (* x x) (* y y)))))
    (when (> len 0.0)
      (let* ((mx (/ x len)) (my (/ y len))
             (pace (* (walk-speed height) (if (odd? (km/mods)) sprint 1.0) ; bit 0 is Shift
                     ))
             (angle (/ (* pace dt air-rate) feet))
             )
        ;; Attacks and fire keep their aim while walking.
        (unless (or move (gauge-burning? fire)) (set! facing (turn-toward facing (atan mx my) 10.0 dt)))
        (let ((before (floor (/ stride pi))))
          (set! stride (+ stride (* 5.0 (/ (* pace dt) height))))
          (unless (or airborne? (= before (floor (/ stride pi))))
            (play! step-sound (clamp (* 0.1 (expt (/ height min-height) 0.25)) 0.1 0.4))))
        ;; Slide along whatever is in the way.
        (or (try-walk! mx my angle)
            (and (not (= x 0.0)) (try-walk! x 0.0 (* 0.7 angle)))
            (and (not (= y 0.0)) (try-walk! 0.0 y (* 0.7 angle))))))))

(define (jump!)
  (let ((v (jump-speed height (jump-bodies charge))))
    (set! rise v)
    (set! airborne? #t)
    (set! escaping? (>= v (escape-speed feet)))
    (set! air-rate (max 1.0 (/ (* 0.2 v) (+ 0.55 (* 1.85 charge)))))
    (set! charge 0.0)
    (set! perched? #f)
    (play! jump-sound 0.3)
    (when escaping? (say! "ESCAPE VELOCITY! Nothing is pulling you back." 6.0))))

(define (land! floor)
  (define impact (abs rise))
  (set! airborne? #f)
  (set! escaping? #f)
  (set! air-rate 1.0)
  (set! rise 0.0)
  (set! feet floor)
  (if (eq? move 'slam)
      (let ((reach (* height (min 1.4 (+ slam-reach (* 0.4 move-time))))))
        (set! move #f)
        (set! shake 0.6)
        (puff! (scale (frame-up frame) feet) (/ reach 1.9)) ; dust spreads to 1.9 times its size
        (play! land-sound 0.9 0.8)
        (hit! (frame-up frame) reach 0.8))
      ;; Small hops land softly.
      (let ((force (clamp (/ impact (jump-speed height 3.0)) 0.15 1.0)))
        (set! shake (* 0.35 force))
        (puff! (scale (frame-up frame) feet) (* (+ 0.25 (* 0.4 force)) height))
        (play! land-sound (* 0.6 force))
        (eat-within! (frame-up frame) (* (+ 0.25 (* 0.3 force)) height)))))

(define (fall-off!)
  (set! airborne? #t)
  (set! perched? #f)
  (set! rise 0.0)
  (set! air-rate (max 1.0 (/ (sqrt height) 3.0))))

(define (stand!)
  (let ((floor (floor-below feet)))
    ;; Slopes are followed, but the edge of a roof is a drop.
    (if (and perched? (> (- feet floor) (* 0.35 height)))
        (fall-off!)
        (begin
          (set! perched? (> floor (+ (ground-here) 0.01)))
          (set! feet floor)))))

(define (fly! dt)
  (define before feet)
  ;; Time also speeds up with altitude, so near-escape jumps don't take minutes.
  (call-with-values (lambda () (fall-step feet rise (* dt air-rate (+ 1.0 (/ (altitude) 1500.0)))))
    (lambda (r v) (set! feet r) (set! rise v)))
  ;; There is nowhere to go yet, so turn around three radii out.
  (when (and (> rise 0.0) (> feet (* 4.0 planet-radius)))
    (say! (if escaping?
              "You left the planet. Space isn't built yet, so back you go."
              "So close! Grow a little more to break free.")
          5.0)
    (set! escaping? #f)
    (set! rise (* -0.5 (escape-speed feet))))
  (let ((floor (floor-below (if (> rise 0.0) (- feet height) before))))
    (when (<= feet floor)
      (set! perched? (> floor (+ (ground-here) 0.01)))
      (land! floor))))

(define (look-around!)
  ;; From a roof, more ground is in view than the camera's distance alone suggests.
  (define d (+ (* camera-bodies camera-h) (* 1.2 (altitude))))
  (call-with-values (lambda () (ground-level (/ d camera-bodies)))
    (lambda (level room)
      (let* ((cam (the-camera)) (eye (camera-eye cam))
             (out (sqrt (dot eye eye)))
             (wide (/ (km/width) (km/height)))
             (footprint (/ (* d (sqrt (+ 0.32 (square (* 0.56 wide))))) planet-radius))
             (horizon (+ 0.06 (acos (min 1.0 (/ planet-radius out)))))
             (near? (< footprint horizon))
             (seen-ground '()) (seen-things '()))
        (set! finest (min max-level (+ level 1)))
        (set! shrink (cond ((= level max-level) 1.0)
                           ;; From far enough away even trees and towers are specks.
                           ((= level 4) (clamp (/ (- 9000.0 d) 3000.0) 0.0 1.0))
                           (else (clamp (* 5.0 room) 0.0 1.0))))
        (visit-world world
                     (if near? (frame-up (frame-walk frame 0.0 1.0 (/ (* 0.09 d) planet-radius)))
                         (scale eye (/ 1.0 out)))
                     (if near? footprint horizon)
                     level split-budget
                     (lambda (n) (set! seen-ground (cons n seen-ground)))
                     (lambda (n) (set! seen-things (cons n seen-things))))
        (set! split-budget 12)
        (set! ground seen-ground)
        (for-each (lambda (n)
                    (let ((t (node-thing n)))
                      (when (and (thing-eaten? t) (> (- now (thing-eaten? t)) regrow-seconds)
                                 (> (distance-to n) (* 2.0 height)))
                        (thing-revive! t))))
                  seen-things)
        (set! things (if (< shrink 0.1)
                         (remove-finest (remove-eaten seen-things))
                         (remove-eaten seen-things)))))))

(define (km-init)
  ;; Clear the hatching spot, so the kaiju never starts inside a rock.
  (look-around!)
  (for-each (lambda (n)
              (when (< (distance-to n) (+ (* 2.0 height) (collision-radius n)))
                (thing-eat! (node-thing n) now)))
            things))

(define (km-update dt)
  (set! now (+ now dt))
  (set! shake (max 0.0 (- shake dt)))
  (when (km/key-pressed? 109) ; M
    (set! muted? (not muted?))
    (km/audio-volume! (if muted? 0.0 1.0)))
  ;; - and =, or [ and ]
  (let ((resize (clamp (+ (key-axis 45 61) (key-axis 91 93)) -1.0 1.0)))
    (set! height (clamp (* height (exp (* 1.2 dt resize))) min-height max-height)))
  (set! body-h (ease body-h height 6.0 dt))
  (set! camera-h (ease camera-h height 2.5 dt))
  (let ((turn (* 1.6 dt (key-axis 113 114))))
    (set! frame (frame-turn frame turn))
    (set! facing (- facing turn))
    (set! look (- look turn)))
  (walk! dt)
  (if airborne?
      (fly! dt)
      (begin
        (stand!)
        (cond (airborne? #f)
              ((km/key-down? 32) (set! charge (min 1.0 (+ charge dt))))
              ((> charge 0.0) (jump!)))))
  (set! footing (if (or airborne? perched? (> (abs (- footing feet)) (* 0.1 height)))
                    (ease footing (if airborne? (floor-below feet) feet) 5.0 dt)
                    feet))
  (look-around!)
  (unless airborne?
    ;; Feet and jaws.
    (eat-within! (frame-up frame) (* 0.28 height))
    (eat-within! (ahead (* 0.65 height)) (* 0.28 height)))
  (update-attacks! dt)
  (set! look (turn-toward look facing 22.0 dt))
  (set! puffs (let loop ((ps puffs) (out '()))
                (cond ((null? ps) out)
                      ((> (- now (vector-ref (car ps) 1)) 0.6) (loop (cdr ps) out))
                      (else (loop (cdr ps) (cons (car ps) out))))))
  (km/set-state! "height" height)
  (km/set-state! "perched" perched?)
  (km/set-state! "fire" (gauge-level fire))
  (km/set-state! "stage" (stage-of height))
  (km/set-state! "moved" (< (dot egg (frame-up frame)) 0.99999999)))

;; -- Draw ------------------------------------------------------------------------------------

(define cam #f)
(define (sx p) (vector-ref p 0))
(define (sy p) (vector-ref p 1))
(define (px p) (vector-ref p 2))
(define (seen? p) (> (px p) 0.0))

(define (quad a b c d r g bl al)
  (km/triangle (sx a) (sy a) (sx b) (sy b) (sx c) (sy c) r g bl al)
  (km/triangle (sx a) (sy a) (sx c) (sy c) (sx d) (sy d) r g bl al))
(define (shaded-quad a b c d color light al)
  (quad a b c d (tint color 0 light) (tint color 1 light) (tint color 2 light) al))
(define (tint color i light) (min 255 (exact (round (* light (vector-ref color i))))))
(define (disc p radius color light al)
  (km/circle (sx p) (sy p) radius (tint color 0 light) (tint color 1 light) (tint color 2 light) al))

;; Every point is off the same edge of the screen.
(define (off-screen? a b c d)
  (let ((w (km/width)) (h (km/height)))
    (or (< (max (sx a) (sx b) (sx c) (sx d)) 0) (> (min (sx a) (sx b) (sx c) (sx d)) w)
        (< (max (sy a) (sy b) (sy c) (sy d)) 0) (> (min (sy a) (sy b) (sy c) (sy d)) h))))

(define (draw-space!)
  (km/clear 8 10 24)
  (do ((i 0 (+ i 1))) ((= i 90))
    (km/rect (modulo (* i 7919) (exact (round (km/width)))) (modulo (* i i 311) (exact (round (km/height))))
             2 2 200 205 230 (+ 60 (modulo (* i 53) 180))))
  ;; Atmosphere: the planet's outline sits a little off the projected center, so aim between edges.
  (let* ((eye (camera-eye cam)) (out (sqrt (dot eye eye))) (reach (acos (/ planet-radius out)))
         (fr (make-frame eye (frame-ahead frame)))
         (edge (lambda (dir) (project cam (scale (frame-up (frame-walk fr 0.0 dir reach)) planet-radius))))
         (top (edge 1.0)) (bottom (edge -1.0)))
    (when (and (seen? top) (seen? bottom))
      (let* ((radius (* 0.5 (- (sy bottom) (sy top)))) (y (* 0.5 (+ (sy bottom) (sy top)))))
        (km/circle (sx top) y (* 1.05 radius) 60 110 190 70)
        (km/circle (sx top) y (* 1.02 radius) 110 170 230 90)))))

(define (draw-ground! node)
  (let* ((c (node-corners node))
         (a (project cam (vector-ref c 0))) (b (project cam (vector-ref c 1)))
         (d (project cam (vector-ref c 2))) (e (project cam (vector-ref c 3))))
    (when (and (seen? a) (seen? b) (seen? d) (seen? e) (not (off-screen? a b d e)))
      (let ((k (node-color node)))
        (quad a b d e (vector-ref k 0) (vector-ref k 1) (vector-ref k 2) 255)))))

(define (size-of node) (if (= (node-level node) finest) shrink 1.0))

;; Shadows fall down and to the right on screen, whatever the hour.
(define (shadow-offset meters)
  (add (scale (frame-right frame) (* 0.45 meters)) (scale (frame-ahead frame) (* -0.25 meters))))

;; How much of a thing gets drawn, measured up from its foot.
;; ponytail: roofs stop below the camera instead of being clipped by it.
(define eye-radius 0.0)
(define (drawn-height node)
  (min (thing-height (node-thing node))
       (max (* 0.2 (camera-distance)) (- eye-radius (node-radius node) (* 0.45 (camera-distance))))))

;; A box standing in its ground cell. `taper` narrows the roof, which is always level.
(define (draw-box! node t base taper alpha)
  (let* ((q (size-of node))
         (tall (* q (drawn-height node)))
         (center (scale (node-center node) (- (node-radius node) (* 0.02 tall))))
         (w (* q (thing-width t)))
         (spot (lambda (i w)
                 (add center (scale (add (vector-ref (node-corners node) i) (scale center -1.0)) w))))
         (foot (lambda (i) (project cam (spot i w))))
         (roof (lambda (i w) (project cam (scale (normalize (spot i w)) (+ (node-radius node) tall)))))
         (b0 (foot 0)) (b1 (foot 1)) (b2 (foot 2)) (b3 (foot 3)))
    (when (and (seen? b0) (seen? b1) (seen? b2) (seen? b3))
      (let* ((tw (* w taper))
             (t0 (roof 0 tw)) (t1 (roof 1 tw)) (t2 (roof 2 tw)) (t3 (roof 3 tw))
             (color (thing-color t)))
        (when (and (seen? t0) (seen? t1) (seen? t2) (seen? t3))
          (let* ((area (lambda (a b c) (- (* (- (sx b) (sx a)) (- (sy c) (sy a)))
                                          (* (- (sy b) (sy a)) (- (sx c) (sx a))))))
                 (way (area t0 t1 t2))
                 (side (lambda (a b tb ta light)
                         (when (> (* way (area a b tb)) 0.0) (shaded-quad a b tb ta color light alpha)))))
            (side b0 b1 t1 t0 0.78) (side b1 b2 t2 t1 0.58)
            (side b2 b3 t3 t2 0.78) (side b3 b0 t0 t3 0.58)
            (shaded-quad t0 t1 t2 t3 color 1.08 alpha)))))))

(define (draw-tree! node t base alpha)
  (let* ((q (size-of node)) (tall (* q (drawn-height node)))
         (r (* q (thing-width t)))
         (mid (project cam (thing-point node (* 0.55 tall))))
         (top (project cam (thing-point node (* 0.95 tall)))))
    (when (and (seen? mid) (seen? top))
      (km/line (sx base) (sy base) (sx mid) (sy mid) (max 1.0 (* 0.3 r (px base))) 84 62 44 alpha)
      (disc mid (* r (px mid)) (thing-color t) 0.72 alpha)
      (disc top (* 0.68 r (px top)) (thing-color t) 1.05 alpha))))

(define (draw-cow! node t base)
  (let ((r (* (size-of node) (thing-width t) (px base))))
    (disc base r (thing-color t) 1.0 255)
    (km/circle (+ (sx base) (* 0.9 r)) (- (sy base) (* 0.5 r)) (* 0.5 r) 210 170 150 255)))

(define (draw-shadow! node base)
  (let* ((t (node-thing node)) (k (px base)) (q (size-of node)) (tall (* q (thing-height t)))
         (kind (thing-kind t)))
    (if (or (eq? kind 'tree) (eq? kind 'cow))
        (km/circle (+ (sx base) (* 0.3 tall k)) (+ (sy base) (* 0.12 tall k))
                   (* 1.05 q (thing-width t) k) 14 22 34 70)
        (let* ((w (* 0.5 q (thing-width t) (cell-size (node-level node)) k))
               (x (sx base)) (y (sy base)) (dx (* 0.4 tall k)) (dy (* 0.2 tall k)))
          (km/triangle (- x w) (+ y w) (+ x w) (- y w) (+ x w dx) (+ (- y w) dy) 14 22 34 70)
          (km/triangle (- x w) (+ y w) (+ x w dx) (+ (- y w) dy) (+ (- x w) dx) (+ y w dy) 14 22 34 70)))))

;; Tall things between the camera and the kaiju go see-through.
(define (alpha-for t base roof me)
  (let ((reach (+ (* 0.45 body-h (px me)) (* 0.5 (thing-width t) (px base)
                                             (if (eq? (thing-kind t) 'tree) 2.0 0.0)))))
    (if (and (> (thing-height t) (* 0.6 body-h)) (> (sy base) (sy me)) (seen? roof)
             (< (sy roof) (+ (sy me) (* 0.2 body-h (px me))))
             (< (abs (- (sx roof) (sx me))) (+ reach (* 0.9 body-h (px me)))))
        85
        255)))

(define (draw-thing! node base me)
  (let* ((t (node-thing node))
         (alpha (if (> (roof-radius node) (+ feet (* 0.6 body-h)))
                    (alpha-for t base (project cam (thing-point node (drawn-height node))) me)
                    255)))
    (case (thing-kind t)
      ((tree) (draw-tree! node t base alpha))
      ((cow) (draw-cow! node t base))
      ((rock) (draw-box! node t base rock-taper alpha))
      (else (draw-box! node t base 1.0 alpha)))))

;; -- The kaiju: a string of balls with legs and back plates, in units of body height ----------

(define hide #(92 122 74))
(define belly #(150 150 98))
(define dark-hide #(66 92 58))
(define plate #(226 120 52))

(define (draw-kaiju!)
  (let* ((u (frame-up frame)) (f (frame-ahead frame)) (r (frame-right frame))
         (p (if move (move-progress) 0.0)) (swing (sin (* pi p)))
         (arm (case move ((right) 1.0) ((left) -1.0) (else 0.0)))
         (burning (if (gauge-burning? fire) 1.0 0.0))
         (yaw (+ look (* -0.45 arm swing) (if (eq? move 'tail) (* 2.0 pi p p (- 3.0 (* 2.0 p))) 0.0)))
         (c (cos yaw)) (s (sin yaw))
         (fwd (add (scale f c) (scale r s))) (side (add (scale r c) (scale f (- s))))
         (step (sin stride)) (crouch (+ (* 0.1 charge) (if (eq? move 'slam) 0.08 0.0)))
         (lunge (+ (* 0.1 (abs arm) swing) (* -0.05 burning)))
         (dip (* 0.3 (if (or move (= burning 1.0)) 0.0 (max 0.0 (sin (* pi (/ (- bite-until now) 0.2)))))))
         (air (if airborne? 1.0 0.0))
         (at (lambda (x y z)
               (project cam (add (scale u (+ feet (* body-h z)))
                                 (add (scale side (* body-h x)) (scale fwd (* body-h y)))))))
         (parts '()))
    (define (ball! x y z radius color)
      (let ((p (at x y (max 0.02 (- z crouch)))))
        (set! parts (cons (vector (px p) p radius color) parts))))
    ;; Triangle standing on the spine and leaning out to one side.
    (define (plate! y z size lean)
      (let* ((z (- z crouch)) (a (at 0.0 (- y (* 0.5 size)) z)) (b (at 0.0 (+ y (* 0.5 size)) z))
             (tip (at (* lean 0.75 size) (- y (* 0.35 size)) (+ z (* 0.8 size)))))
        (set! parts (cons (vector (* 1.004 (px tip)) a b tip lean) parts))))
    (for-each
     (lambda (x way)
       (let ((swing (* 0.16 step way (- 1.0 air))))
         (ball! x (+ 0.1 swing) 0.05 0.085 dark-hide)
         (ball! x (+ 0.02 (* 0.7 swing)) (+ 0.12 (* 0.08 (max 0.0 (* way step)))) 0.085 dark-hide)
         (ball! (* 0.9 x) (* 0.4 swing) 0.27 0.125 hide)
         ;; The attacking arm swings out wide and rakes across the front.
         (let* ((mine (if (> (* way arm) 0.0) 1.0 0.0)) (out (* mine swing)) (rake (* mine (- 1.0 (* 2.0 p)))))
           (ball! (+ (* 1.05 x) (* way 0.14 out rake)) (+ 0.34 (* 0.16 out) (* -0.06 way step)) (+ 0.46 (* 0.05 out))
                  (+ 0.05 (* 0.02 out)) dark-hide)
           (ball! (+ (* 1.05 x) (* way 0.3 out rake)) (+ 0.42 (* 0.36 out)) (+ 0.44 (* 0.04 out)) (+ 0.045 (* 0.03 out)) hide)
           (ball! (+ (* 0.95 x) (* way 0.42 out rake)) (+ 0.45 (* 0.52 out)) 0.42 (+ 0.035 (* 0.035 out)) belly))))
     '(0.17 -0.17) '(1.0 -1.0))
    (do ((i 0 (+ i 1))) ((= i 9))
      (let* ((t (/ i 9.0)) (radius (* 0.15 (- 1.0 (* 0.85 t))))
             (x (* 0.16 t (sin (- (* 0.5 stride) (* 0.45 i) (* -1.5 now))))) (y (- -0.12 (* 0.085 i)))
             (z (+ 0.06 (* 0.34 (square (- 1.0 t))))))
        (ball! x y z radius hide)
        (when (< i 6)
          (plate! y (+ z (* 0.85 radius)) (* 0.17 (- 1.0 (* 0.75 t))) (if (odd? i) 1.0 -1.0)))))
    (ball! 0.0 -0.02 0.42 0.17 hide)
    (ball! 0.0 0.12 0.50 0.165 hide)
    (ball! 0.0 0.26 0.60 0.14 hide)
    (ball! 0.0 (+ 0.37 (* 0.5 lunge) (* 0.2 dip)) (- 0.71 (* 0.5 dip)) 0.1 hide)
    (ball! 0.0 (+ 0.47 lunge (* 0.4 dip)) (- 0.81 dip) 0.1 hide)
    ;; Breathing fire opens the jaw around a glow.
    (ball! 0.0 (+ 0.57 (* 1.2 lunge) (* 0.4 dip) (* 0.02 burning)) (- 0.79 dip (* 0.06 burning)) 0.075 belly)
    (when (= burning 1.0)
      (ball! 0.0 0.6 0.82 (+ 0.05 (* 0.012 (sin (* 60.0 now)))) #(255 214 90)))
    (ball! 0.055 (+ 0.52 lunge (* 0.4 dip)) (- 0.885 dip) 0.02 #(255 230 90))
    (ball! -0.055 (+ 0.52 lunge (* 0.4 dip)) (- 0.885 dip) 0.02 #(255 230 90))
    (plate! 0.02 0.57 0.2 1.0) (plate! 0.1 0.63 0.22 -1.0)
    (plate! 0.2 0.71 0.2 1.0) (plate! 0.29 0.76 0.15 -1.0)
    ;; Nearer parts have more pixels per meter, so draw in rising order.
    (for-each
     (lambda (q)
       (when (> (vector-ref q 0) 0.0)
         (if (= (vector-length q) 5)
             (let ((a (vector-ref q 1)) (b (vector-ref q 2)) (tip (vector-ref q 3)))
               (km/triangle (sx a) (sy a) (sx b) (sy b) (sx tip) (sy tip)
                            (tint plate 0 (if (> (vector-ref q 4) 0.0) 0.8 1.05))
                            (tint plate 1 (if (> (vector-ref q 4) 0.0) 0.8 1.05))
                            (tint plate 2 (if (> (vector-ref q 4) 0.0) 0.8 1.05)) 255))
             (let* ((p (vector-ref q 1)) (rad (* body-h (vector-ref q 2) (px p))) (color (vector-ref q 3)))
               (disc p (+ rad 1.5) color 0.5 255)
               (disc p rad color 0.85 255)
               (km/circle (- (sx p) (* 0.2 rad)) (- (sy p) (* 0.22 rad)) (* 0.68 rad)
                          (tint color 0 1.08) (tint color 1 1.08) (tint color 2 1.08) 255)))))
     (list-sort (lambda (a b) (< (vector-ref a 0) (vector-ref b 0))) parts))))

(define (draw-kaiju-shadow!)
  (let* ((land (floor-below feet)) (up (max 0.0 (- feet land)))
         (spread (/ 1.0 (+ 1.0 (/ up (* 6.0 body-h)))))
         (at (lambda (along)
               (project cam (add (scale (frame-up frame) land)
                                 (add (shadow-offset (* 0.45 body-h))
                                      (add (scale (frame-ahead frame) (* along body-h (cos look)))
                                           (scale (frame-right frame) (* along body-h (sin look)))))))))
         (body (at 0.12)) (tail (at -0.85)))
    (when (and (seen? body) (seen? tail))
      (let* ((radius (* 0.24 spread body-h (px body)))
             (dx (- (sx tail) (sx body))) (dy (- (sy tail) (sy body)))
             (k (/ radius (max 1.0 (sqrt (+ (* dx dx) (* dy dy)))))) (nx (* k dy)) (ny (* -1.0 k dx)))
        (km/circle (sx body) (sy body) radius 14 22 34 90)
        (km/triangle (+ (sx body) nx) (+ (sy body) ny) (- (sx body) nx) (- (sy body) ny)
                     (+ (sx body) (* spread dx)) (+ (sy body) (* spread dy)) 14 22 34 90)))))

(define (draw-puff! p)
  (let* ((age (/ (- now (vector-ref p 1)) 0.6)) (s (project cam (vector-ref p 0))))
    (when (seen? s)
      (let ((r (* (vector-ref p 2) (px s) (+ 0.5 (* 1.1 (sqrt age))))) (al (exact (round (* 150 (- 1.0 age))))))
        (km/circle (sx s) (sy s) r 206 192 170 (max 0 al))
        (km/circle-lines (sx s) (sy s) (* 1.2 r) 3.0 240 230 210 (max 0 al))))))

;; Streaks that follow the claws, or the tail's tip, across the ground they hit.
(define (draw-slashes!)
  (when (and move (not (eq? move 'slam)))
    (let* ((p (move-progress)) (tail? (eq? move 'tail)) (way (if (eq? move 'left) -1.0 1.0))
           (alpha (exact (round (* 230 (sin (* pi (min 1.0 (* 1.1 p))))))))
           (at (lambda (angle radius)
                 (let ((a (+ look angle)))
                   (project cam (add (scale (frame-up frame) (+ feet (* 0.3 body-h)))
                                     (scale (add (scale (frame-ahead frame) (cos a)) (scale (frame-right frame) (sin a)))
                                            (* radius body-h)))))))
           (from (if tail? (+ pi (* 2.0 pi (max 0.0 (- p 0.45)))) (* way (- 0.85 (* 1.7 (max 0.0 (- p 0.5)))))))
           (to (if tail? (+ pi (* 2.0 pi p)) (* way (- 0.85 (* 1.7 p))))))
      (for-each
       (lambda (radius)
         (do ((i 0 (+ i 1))) ((= i 8))
           (let ((a (at (+ from (* (/ i 8.0) (- to from))) radius))
                 (b (at (+ from (* (/ (+ i 1) 8.0) (- to from))) radius)))
             (when (and (seen? a) (seen? b))
               (km/line (sx a) (sy a) (sx b) (sy b) (* 0.018 body-h (px a) (/ (+ i 2) 5.0)) 255 244 214 (max 0 alpha))))))
       (if tail? '(0.72 0.8) '(0.84 0.95 1.06))))))

(define (draw-flame! f)
  (let* ((age (- now (vector-ref f 2))) (p (/ age flame-seconds))
         (s (project cam (add (vector-ref f 0) (scale (vector-ref f 1) age)))))
    (when (seen? s)
      (let ((r (* height (px s) (+ 0.04 (* 0.2 p)))) (fade (- 1.0 p)))
        (cond ((< p 0.3) (km/circle (sx s) (sy s) r 255 236 150 220))
              ((< p 0.65) (km/circle (sx s) (sy s) r 250 150 44 170))
              (else (km/circle (sx s) (sy s) r 196 66 36 (exact (round (* 330 (max 0.0 fade)))))))))))

(define (compare-size h)
  (let loop ((sizes '((15.0 . "a two-story house") (35.0 . "a church steeple") (75.0 . "a jumbo jet, stood on end")
                      (160.0 . "a cathedral") (340.0 . "a skyscraper") (900.0 . "the tallest tower ever built")
                      (1900.0 . "a mountain"))))
    (cond ((null? sizes) "bigger than the planet's radius")
          ((< h (caar sizes)) (string-append "about as tall as " (cdar sizes)))
          (else (loop (cdr sizes))))))

(define (whole x) (number->string (exact (round x))))
(define (draw-hud!)
  (let* ((w (km/width)) (h (km/height)) (stage (stage-of height))
         (home (* planet-radius (acos (clamp (dot egg (frame-up frame)) -1.0 1.0)))))
    (km/rect 12 12 372 86 8 12 22 170)
    (km/text (string-append (whole height) " m") 24 22 4.0 255 236 190)
    (km/text (string-append "STAGE " (whole stage)) 280 26 2.0 226 150 90)
    (km/text (if (>= height 2000.0) "taller than the planet's radius" (compare-size height)) 24 60 1.5 220 226 236)
    (km/text (string-append (whole home) " m from the egg") 24 78 1.5 160 176 196)
    (let* ((level (gauge-level fire)) (ready? (or (gauge-burning? fire) (>= level 0.2))))
      (km/rect 12 104 372 26 8 12 22 170)
      (km/text "FIRE" 24 111 1.5 (if ready? 255 130) (if ready? 176 130) (if ready? 90 140))
      (km/rect 84 111 288 12 40 44 58 255)
      (km/rect 84 111 (* 288.0 level) 12 (if ready? 244 120) (if ready? 128 104) (if ready? 48 104) 255))
    (when (> charge 0.0)
      (km/rect (- (/ w 2) 80) (- h 70) 160 10 8 12 22 180)
      (km/rect (- (/ w 2) 80) (- h 70) (* 160.0 charge) 10 240 150 70 255))
    (when (> message-until now)
      (km/rect 0 (- (* 0.22 h) 14) w 44 8 12 22 170)
      (km/text message (- (/ w 2) (* 6.0 (string-length message))) (* 0.22 h) 2.0 255 236 190))
    (km/rect 0 (- h 30) w 30 8 12 22 170)
    (km/text "WASD walk  SHIFT run  CLICK attack  RIGHT CLICK fire  SPACE jump (hold)  Q/R turn view  -/+ size  M mute"
             16 (- h 21) 1.5 200 208 222)))

(define (km-draw)
  (set! cam (the-camera))
  (set! eye-radius (sqrt (dot (camera-eye cam) (camera-eye cam))))
  (when (> shake 0.0)
    (let ((kick (* 14.0 shake)))
      (vector-set! cam 13 (+ (vector-ref cam 13) (* kick (sin (* 90.0 now)))))
      (vector-set! cam 14 (+ (vector-ref cam 14) (* kick (cos (* 73.0 now)))))))
  (draw-space!)
  (for-each draw-ground! ground)
  (let* ((me (project cam (scale (frame-up frame) feet)))
         (w (km/width)) (h (km/height))
         (placed (let loop ((ns things) (out '()))
                   (if (null? ns)
                       out
                       (let* ((p (project cam (thing-point (car ns) 0.0)))
                              (room (* (px p) (max (thing-height (node-thing (car ns)))
                                                   (cell-size (node-level (car ns)))))))
                         (loop (cdr ns)
                               (if (and (seen? p) (< (- room) (sx p) (+ w room)) (< (- room) (sy p) (+ h room)))
                                   (cons (cons p (car ns)) out)
                                   out))))))
         (sorted (list-sort (lambda (a b) (< (px (car a)) (px (car b)))) placed)))
    (define on-roof? (> (floor-below feet) (+ (ground-here) 0.01)))
    (unless on-roof? (draw-kaiju-shadow!))
    (for-each (lambda (e) (draw-shadow! (cdr e) (car e))) sorted)
    (let loop ((es sorted) (drawn? #f))
      (cond ((and (not drawn?) (or (null? es) (> (px (caar es)) (px me))))
             (when on-roof? (draw-kaiju-shadow!))
             (draw-kaiju!) (loop es #t))
            ((pair? es) (draw-thing! (cdar es) (caar es) me) (loop (cdr es) drawn?))))
    (for-each draw-puff! puffs)
    (for-each draw-flame! flames)
    (draw-slashes!))
  (draw-hud!))
