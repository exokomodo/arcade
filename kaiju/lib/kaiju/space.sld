;; Swimming through open space. Points are #(x y z) in meters from the middle of Home, and velocities are meters a
;; second. What the kaiju can do is counted in its own heights, so it feels the same at every size.
(define-library (kaiju space)
  (export swim-level swim-speed swim-move slow
          make-flight flight-at flight-velocity flight-velocity-set! flight-far flight-swung flight-speed
          flight-step! flight-place! flight-safe? flight-safe-set! flight-dodging? flight-roll dodge-ready? kick! bump!
          pull-of ball-ahead turn-in-space frame-toward
          make-rock rock? rock-kind rock-at rock-at-set! rock-velocity rock-velocity-set! rock-radius rock-owner rock-hurt rock-step! rock-loose? touches?
          spawn-rocks row-gap rocks-ahead moons-of debris-of space-throw-speed
          flight->list list->flight rock->list list->rock)
  (import (scheme base) (scheme inexact) (kaiju sphere) (only (kaiju world) hash))
  (begin
    ;; -- How well it swims --------------------------------------------------------------------------
    ;; Every stage from Pelagia on teaches one more move: 0 can stroke, roll, and kick, 1 strokes hard, 2 steers while
    ;; it glides, 3 surges out of a roll, and 4 does it all faster.
    (define (swim-level stage) (max 0 (min 4 (- stage 5))))
    (define slow 4.0) ; body heights a second, on the first trip
    ;; #(speed hard-strokes turning loss), a row for each level
    (define skills '#(#(4.0 1.25 0.9 0.1) #(4.5 1.5 1.6 0.06) #(5.0 1.75 2.4 0.03) #(5.5 2.0 3.2 0.015) #(6.0 2.5 4.0 0.01)))
    (define (skill level i) (vector-ref (vector-ref skills level) i))
    ;; Meters a second. `mult` is what the body and its perks add.
    (define (swim-speed level height mult hard?) (* height mult (skill level 0) (if hard? (skill level 1) 1.0)))
    (define (swim-move level)
      (case level
        ((0) "W swims where you look, S brakes, and SPACE rolls, or kicks off a rock.")
        ((1) "New: hold SHIFT for hard strokes.")
        ((2) "New: a glide now turns to where you look.")
        ((3) "New: roll with W held to surge ahead.")
        (else "Nothing swims faster than you now.")))
    (define (most level height mult) (* 3.0 (swim-speed level height mult #f))) ; from swings and kicks

    (define-record-type <flight>
      (%make-flight at velocity stroke dodge way rest safe swung far)
      flight?
      (at flight-at flight-at-set!)
      (velocity flight-velocity flight-velocity-set!)
      (stroke flight-stroke flight-stroke-set!) ; 0 to 1 through a stroke, which pushes first and then recovers
      (dodge flight-dodge flight-dodge-set!)    ; seconds left of a roll
      (way flight-way flight-way-set!)          ; -1 or 1
      (rest flight-rest flight-rest-set!)       ; seconds until it can roll again
      (safe flight-safe flight-safe-set!)       ; seconds left in which nothing hits
      (swung flight-swung flight-swung-set!)    ; radians it has just swung around something
      (far flight-far flight-far-set!))         ; body heights it has come
    (define (make-flight at velocity) (%make-flight at velocity 0.0 0.0 1.0 0.0 0.0 0.0 0.0))
    ;; For snapshots, in the order of the fields.
    (define (flight->list f)
      (map (lambda (field) (field f))
           (list flight-at flight-velocity flight-stroke flight-dodge flight-way flight-rest flight-safe flight-swung flight-far)))
    (define (list->flight fields) (apply %make-flight fields))
    (define (flight-place! f at) (flight-at-set! f at))
    (define (flight-speed f) (size (flight-velocity f)))
    (define (flight-safe? f) (> (flight-safe f) 0.0))
    (define (flight-dodging? f) (> (flight-dodge f) 0.0))
    (define (dodge-ready? f) (<= (flight-rest f) 0.0))
    ;; Radians the body has turned over in the roll under way.
    (define (flight-roll f) (if (flight-dodging? f) (* 2.0 pi (flight-way f) (- 1.0 (/ (flight-dodge f) dodge-seconds))) 0.0))

    (define dodge-seconds 0.25)
    (define dodge-speed 9.0) ; body heights a second
    (define stroke-seconds 0.9)
    (define push-share 0.45)
    (define kick-speed 4.0)

    (define (size v) (sqrt (dot v v)))
    (define (minus a b) (add a (scale b -1.0)))
    (define (toward from to rate dt) (add from (scale (minus to from) (- 1.0 (exp (- (* rate dt)))))))
    (define (at-most v limit) (let ((n (size v))) (if (> n limit) (scale v (/ limit n)) v)))

    ;; `fr` is the view. `x` and `y` steer, from -1 to 1: `y` strokes ahead or brakes, and `x` strokes sideways. `bodies`
    ;; are the worlds and moons, as (center . radius).
    (define (flight-step! f fr x y hard? roll? height level mult dodge-rate bodies dt)
      (when (and roll? (dodge-ready? f)) (start-roll! f fr x y height level mult))
      (let* ((steps (max 1 (exact (ceiling (* 30.0 (- dt 1e-9)))))) (dt (/ dt steps)))
        (do ((i 0 (+ i 1))) ((= i steps))
          (small-step! f fr x y hard? height level mult dodge-rate bodies dt))))
    (define (start-roll! f fr x y height level mult)
      (flight-dodge-set! f dodge-seconds)
      (flight-way-set! f (if (< x 0.0) -1.0 1.0))
      (flight-rest-set! f 1.2)
      (flight-safe-set! f (max (flight-safe f) 0.4))
      (when (and (>= level 3) (> y 0.0)) ; a surge
        (flight-velocity-set! f (scale (frame-ahead fr) (max (flight-speed f) (* 0.8 (most level height mult)))))))

    (define (small-step! f fr x y hard? height level mult dodge-rate bodies dt)
      (let* ((v (flight-velocity f)) (speed (size v)) (turning (skill level 2))
             (want (add (scale (frame-right fr) x) (scale (frame-ahead fr) (max 0.0 y)))) (stroking? (> (dot want want) 0.0))
             (phase (flight-stroke f)) (pushing? (and stroking? (< phase push-share)))
             (v (cond ((< y 0.0) (scale v (exp (* -2.2 dt))))
                      ;; A stroke never slows it down, only turns it.
                      (pushing? (toward v (scale (normalize want) (max speed (swim-speed level height mult hard?))) (/ turning push-share) dt))
                      ((and (>= level 2) (= x 0.0) (> speed (* 0.5 height))) (toward v (scale (frame-ahead fr) speed) (* 0.5 turning) dt))
                      (else v)))
             (v (scale v (exp (- (* (skill level 3) dt)))))
             (at (flight-at f)))
        (flight-stroke-set! f (if stroking? (let ((p (+ phase (/ dt stroke-seconds)))) (if (>= p 1.0) (- p 1.0) p)) 0.0))
        (let loop ((bs bodies) (v v) (turned 0.0))
          (cond ((pair? bs)
                 (let* ((d (minus at (caar bs))) (r (size d)) (radius (cdar bs)) (speed (size v)))
                   (if (or (> r (+ (* 8.0 radius) (* 2.0 height))) (< r (* 0.5 radius)))
                       (loop (cdr bs) v turned)
                       (let* ((v (add v (scale (pull-of d radius height) dt)))
                              (reach (+ (* 5.0 radius) (* 2.0 height))) (near (max 0.0 (min 1.0 (/ (- reach r) (* 0.75 reach)))))
                              (swept (if (> near 0.0) (/ (* dt (size (cross d v))) (* r r)) 0.0)))
                         (loop (cdr bs) (if (> speed 0.0) (add v (scale v (/ (* 0.5 slow height swept near) speed))) v) (+ turned swept))))))
                (else
                 (let* ((v (at-most v (most level height mult)))
                        (all (if (flight-dodging? f) (add v (scale (frame-right fr) (* dodge-speed height (flight-way f)))) v)))
                   (flight-velocity-set! f v)
                   (flight-at-set! f (add at (scale all dt)))
                   (flight-far-set! f (+ (flight-far f) (/ (* dt (size all)) height)))
                   (flight-swung-set! f (if (> turned 0.0) (+ (flight-swung f) turned) (* (flight-swung f) (exp (- (* 2.0 dt))))))))))
        (flight-dodge-set! f (max 0.0 (- (flight-dodge f) dt)))
        (flight-rest-set! f (max 0.0 (- (flight-rest f) (* dt dodge-rate))))
        (flight-safe-set! f (max 0.0 (- (flight-safe f) dt)))))

    ;; How hard a world or a moon pulls at something `d` from its middle. It is as strong as the kaiju is fast, not as
    ;; strong as it would really be, and never too strong to swim away from. It is gone eight radii out, and small things
    ;; hardly pull at a giant.
    (define strongest 2.5) ; body heights a second, each second
    (define (pull-of d radius height)
      (let* ((r (size d)) (fade (max 0.0 (min 1.0 (/ (- (* 8.0 radius) r) (* 3.0 radius))))) (mass (min 1.0 (/ radius (* 2.0 height)))))
        (scale d (/ (* -1.0 height fade mass (min strongest (/ (* 2.0 (square slow) height radius) (max 1.0 (* r r))))) (max 1.0 r)))))

    ;; Pushes off from something whose surface faces `out`, toward where it looks, or back off the surface.
    (define (kick! f ahead out height level mult)
      (let* ((k (dot ahead out)) (way (if (> k 0.1) ahead (normalize (add ahead (scale out (- 0.3 (* 2.0 k))))))))
        (flight-velocity-set! f (at-most (scale way (+ (flight-speed f) (* kick-speed height))) (most level height mult)))
        (flight-rest-set! f 0.5)
        (flight-safe-set! f (max (flight-safe f) 0.4))))

    ;; Keeps it out of a ball that moves at `velocity`. Returns how fast it ran into it, in body heights a second, or #f
    ;; if it doesn't touch.
    (define (bump! f center radius velocity height)
      (let* ((d (minus (flight-at f) center)) (r (size d)) (room (+ radius (* body-share height))))
        (and (< r room)
             (let* ((out (if (> r 0.0) (scale d (/ 1.0 r)) #(0.0 1.0 0.0))) (closing (- (dot (minus (flight-velocity f) velocity) out))))
               (flight-at-set! f (add center (scale out room)))
               (when (> closing 0.0)
                 (flight-velocity-set! f (add (flight-velocity f) (scale out (* 1.3 closing)))))
               (/ (max 0.0 closing) height)))))
    (define body-share 0.28) ; how far the body reaches from its middle, in heights

    ;; How far ahead a ball is, looking from `from` toward the unit vector `way`, or #f if it isn't there.
    (define (ball-ahead from way center radius)
      (let* ((d (minus from center)) (b (dot d way)) (root (- (* b b) (- (dot d d) (* radius radius)))))
        (and (>= root 0.0) (< b 0.0) (max 0.0 (- (- b) (sqrt root))))))

    ;; -- Looking around -----------------------------------------------------------------------------
    ;; The view is a frame that keeps `ahead` as it is, and squares `up` to it.
    (define (frame-toward ahead up)
      (let ((a (normalize ahead))) (cons (normalize (minus up (scale a (dot a up)))) a)))
    (define steepest 1.4)
    ;; Turns the view right, up, and clockwise, in radians. Nothing is up in space, unless `level` says what is. Then the
    ;; horizon stays level, and the view stops short of straight up and down.
    (define (turn-in-space fr yaw pitch bank level)
      (let ((up (frame-up fr)) (ahead (frame-ahead fr)))
        (if level
            (let* ((high (dot ahead level)) (flat (minus ahead (scale level high)))
                   (flat (normalize (if (> (dot flat flat) 1e-6) flat (minus up (scale level (dot up level)))))) ; looking straight up
                   (side (cross flat level)) (out (add (scale flat (cos yaw)) (scale side (sin yaw))))
                   (rise (max (- steepest) (min steepest (+ pitch (asin (max -1.0 (min 1.0 high))))))))
              (frame-toward (add (scale out (cos rise)) (scale level (sin rise))) level))
            (let* ((ahead (add (scale ahead (cos yaw)) (scale (frame-right fr) (sin yaw))))
                   (tipped (add (scale ahead (cos pitch)) (scale up (sin pitch)))) (up (minus (scale up (cos pitch)) (scale ahead (sin pitch))))
                   (side (cross tipped up)))
              (frame-toward tipped (add (scale up (cos bank)) (scale side (sin bank))))))))

    ;; -- Asteroids and moons ------------------------------------------------------------------------
    ;; Pebbles are for eating, small ones for smashing and throwing, and big ones are in the way, or good to kick off from.
    ;; A moon stays by its world, and pulls. Debris stays where a world was. `owner` is me or them for something thrown, and what it does when it hits is `hurt`, out of 100.
    (define-record-type <rock>
      (%make-rock kind at velocity radius owner hurt)
      rock?
      (kind rock-kind) (at rock-at rock-at-set!) (velocity rock-velocity rock-velocity-set!) (radius rock-radius) (owner rock-owner) (hurt rock-hurt))
    (define (make-rock kind at radius . opt)
      (%make-rock kind at (if (pair? opt) (car opt) #(0.0 0.0 0.0)) radius (and (pair? opt) (pair? (cdr opt)) (cadr opt))
                  (if (and (pair? opt) (pair? (cdr opt)) (pair? (cddr opt))) (list-ref opt 2) (case kind ((big moon debris) 14.0) ((small) 7.0) (else 0.0)))))
    (define (rock->list r) (list (rock-kind r) (rock-at r) (rock-velocity r) (rock-radius r) (rock-owner r) (rock-hurt r)))
    (define (list->rock fields) (apply %make-rock fields))
    (define (rock-step! r dt) (rock-at-set! r (add (rock-at r) (scale (rock-velocity r) dt))))
    (define (rock-loose? r) (or (rock-owner r) (not (memq (rock-kind r) '(moon debris))))) ; not one that stays where it is
    (define (touches? f rock height)
      (let ((d (minus (flight-at f) (rock-at rock)))) (< (dot d d) (square (+ (rock-radius rock) (* body-share height))))))

    ;; Rocks appear a row at a time, each `row-gap` body heights further along, this far ahead, and out of the seed.
    (define row-gap 2.5)
    (define rocks-ahead 30.0)
    (define (spawn-rocks seed n at way height)
      (define fr (frame-toward way (if (< (abs (vector-ref way 1)) 0.9) #(0.0 1.0 0.0) #(1.0 0.0 0.0))))
      (define (roll k i) (hash seed 77 n k i))
      (define (some k kind chance low high out)
        (if (< (roll k 0) chance)
            (let* ((turn (* 2.0 pi (roll k 1))) (side (* 11.0 (roll k 2))) ; thickest in the middle
                   (spot (add (scale (frame-ahead fr) (+ rocks-ahead (* row-gap (roll k 3))))
                              (add (scale (frame-up fr) (* side (cos turn))) (scale (frame-right fr) (* side (sin turn)))))))
              (cons (make-rock kind (add at (scale spot height)) (* height (+ low (* (- high low) (roll k 4))))
                               (scale (vector (- (roll k 5) 0.5) (- (roll k 6) 0.5) (- (roll k 7) 0.5)) (* 0.5 height)))
                    out))
            out))
      (some 0 'pebble 1.0 0.1 0.17 (some 1 'pebble 0.6 0.1 0.17 (some 2 'small 0.7 0.3 0.55 (some 3 'big 0.35 1.0 2.4 '())))))

    ;; The moons around a world of this radius: from ones a kaiju that just got here can throw to ones it can swing around.
    (define (moons-of seed world center radius)
      (map (lambda (k out share)
             (let* ((z (- (* 2.0 (hash seed 91 world k 0)) 1.0)) (turn (* 2.0 pi (hash seed 91 world k 1))) (flat (sqrt (- 1.0 (* z z)))))
               (make-rock 'moon (add center (scale (vector (* flat (cos turn)) z (* flat (sin turn))) (* out radius))) (* share radius))))
           '(0 1 2 3) '(5.0 8.0 11.0 14.0) '(0.04 0.075 0.16 0.3)))

    ;; What is left of a world of this radius once its core is gone.
    (define (debris-of seed world center radius)
      (let loop ((k 0) (out '()))
        (if (= k 14) out
            (let* ((roll (lambda (i) (hash seed 97 world k i))) (z (- (* 2.0 (roll 0)) 1.0)) (turn (* 2.0 pi (roll 1))) (flat (sqrt (- 1.0 (* z z)))))
              (loop (+ k 1)
                    (cons (make-rock 'debris (add center (scale (vector (* flat (cos turn)) z (* flat (sin turn))) (* radius (+ 0.4 (* 1.1 (roll 2)))))) (* radius (+ 0.05 (* 0.13 (roll 3)))))
                          out))))))

    ;; Meters a second, for something `across` meters wide. Lighter things go faster, and so does anything thrown at speed.
    (define (space-throw-speed across height pace)
      (+ (max 0.0 pace) (* 12.0 height (- 1.35 (* 0.7 (min 1.0 (/ across height)))))))))
