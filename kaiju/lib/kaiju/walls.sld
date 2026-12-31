;; Running up walls, climbing, and rounding corners. It holds onto faces: anything tall can be climbed by
;; listing its faces near the kaiju. Speeds are in meters a second and lengths in meters.
(define-library (kaiju walls)
  (export face face-out face-depth face-top wall-gap wall-slack wall-right wall-share grips? pick-face catch-speed wall-step wall-leap)
  (import (scheme base) (scheme inexact) (kaiju sphere) (kaiju tuning))
  (begin
    ;; `out` is the way it faces, a unit vector along the ground. `depth` is how far the kaiju is inside
    ;; where it would hold on, and negative further away. `top` is how far its upper edge is from the
    ;; planet's center.
    (define (face out depth top) (vector out depth top))
    (define (face-out f) (vector-ref f 0))
    (define (face-depth f) (vector-ref f 1))
    (define (face-top f) (vector-ref f 2))

    (define (wall-gap height) (* 0.26 height))   ; from its middle to the wall it holds
    (define (wall-slack height) (* 0.35 height)) ; how much further than that it still reaches one
    (define steepest-graze 0.35) ; steering less straight at a wall than this slides past it

    ;; Along the wall, to the right of someone who looks at it.
    (define (wall-right up out) (normalize (cross up out)))
    ;; How much of the way it steers goes into the wall, which is up, and to the right along it.
    (define (wall-share way up out) (values (dot way (wall-right up out)) (- (dot way out))))
    (define (grips? way out) (>= (- (dot way out)) steepest-graze))

    ;; The face within reach, and taller than `above`, that `score` puts highest, if that is over `least`.
    (define (pick-face faces above slack score least)
      (let loop ((fs faces) (best #f) (most least))
        (if (null? fs) best
            (let ((s (if (and (> (face-top (car fs)) above) (> (face-depth (car fs)) (- slack))) (score (car fs)) least)))
              (if (> s most) (loop (cdr fs) (car fs) s) (loop (cdr fs) best most))))))

    ;; How fast it goes up a wall it ran into at `into` while rising at `rise`. A fall ends there.
    (define (catch-speed into rise) (sqrt (+ (square (max 0.0 into)) (square (max 0.0 rise)))))

    ;; Moves for `dt` along a wall that faces `out`, `along` to the right and `rise` upward. `way` is where it
    ;; steers, or #f, `faces-at` lists the faces around a direction and a height, and `ledge` is how high a
    ;; step up it takes without holding on.
    ;; Returns what came of it, the frame, feet, out, along, rise, and how far the wall turned, in radians
    ;; clockwise. What came of it is hold, over (`feet` is then the top it goes over), or off when there is
    ;; no wall any more.
    (define (wall-step fr feet out along rise way dt height ledge faces-at)
      (let* ((up (frame-up fr)) (right (wall-right up out)) (slack (wall-slack height))
             (moved (walk fr right (* along dt))) (feet2 (+ feet (* rise dt)))
             (faces (faces-at (frame-up moved) feet2)) (above (+ feet2 ledge))
             (travel (scale right (if (< along 0.0) -1.0 1.0)))
             (same (lambda (f) (dot out (face-out f))))
             (hit (and (not (= along 0.0))
                       (pick-face faces above 0.0 (lambda (f) (- (dot travel (face-out f)))) 0.3))))
        (define (hold fr face along rise turn)
          (values 'hold (walk fr (face-out face) (face-depth face)) feet2 (face-out face) along rise turn))
        (cond
          ;; The inside of a corner. It changes walls if that is where it steers, and else only stops going sideways.
          (hit
           (let ((new (face-out hit)))
             (if (and way (> (- (dot way new)) (+ 0.1 (- (dot way out)))))
                 (let ((along2 (* along (dot right (wall-right up new)))))
                   (values 'hold fr feet2 new along2 (if (< rise 0.0) rise (catch-speed (- (* along (dot right new))) rise)) 0.0))
                 (values 'hold fr feet2 out 0.0 rise 0.0))))
          ;; In a corner it can also steer off this wall and onto the one beside it.
          ((and way (> (dot way out) 0.1)
                (pick-face faces above 0.0 (lambda (f) (if (> (same f) 0.7) -1.0 (- 0.1 (dot way (face-out f))))) 0.0))
           => (lambda (f) (hold moved f (* along (dot right (wall-right up (face-out f)))) rise 0.0)))
          ((pick-face faces above slack (lambda (f) (if (> (same f) 0.7) (+ 10.0 (/ (face-depth f) height)) 0.0)) 0.0)
           => (lambda (f) (hold moved f along rise 0.0)))
          ;; Its top, or what is left of it. Something else can go on up from there, so this comes after.
          ((pick-face faces (- feet2 (* 0.5 height)) slack (lambda (f) (if (> (same f) 0.7) (face-top f) 0.0)) 0.0)
           => (lambda (f) (values 'over moved (face-top f) out along rise 0.0)))
          ;; The outside of a corner: the next wall faces the way it was going.
          ((pick-face faces above slack (lambda (f) (+ 2.0 (dot travel (face-out f)))) 1.5)
           => (lambda (f)
                (hold moved f along rise (atan (- (dot (face-out f) right)) (dot (face-out f) out)))))
          (else (values 'off moved feet2 out along rise 0.0)))))
    ;; `meters` toward the unit direction `way`.
    (define (walk fr way meters)
      (frame-walk fr (dot way (frame-right fr)) (dot way (frame-ahead fr)) (/ meters (planet-radius))))

    ;; A jump off a wall: how fast it goes away from the wall and up. `v` is what the same jump from the
    ;; ground starts at and `rise` how fast it was going up. Steering `into` the wall, it stays close and lands
    ;; further up.
    (define (wall-leap v rise into top)
      (values (* top (if (>= into steepest-graze) 0.15 (tuned 'wall-push))) (catch-speed v rise)))))
