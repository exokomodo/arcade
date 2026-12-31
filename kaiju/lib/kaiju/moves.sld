;; Running, leaping, dashing, and landing. Speeds are in meters a second, times in seconds, and lengths
;; in body heights. The numbers are in (kaiju tuning), those that depend on height in its table.
(define-library (kaiju moves)
  (export run-step jump-step dash-speed charge-force footfall-force wade-depth fall-bodies hard-fall? fast? step-height ease-off
          no-bend body-bend ease-bend bend-lean bend-bank bend-stretch bend-roll)
  (import (scheme base) (scheme inexact) (kaiju sphere) (kaiju tuning) (kaiju math_util))
  (begin
    (define (length-2d x y) (sqrt (+ (* x x) (* y y))))

    ;; -- Running --------------------------------------------------------------------------------
    ;; One step from the velocity (vx vy) toward the wanted (wx wy). `top` is a full sprint, which takes
    ;; run-up seconds to reach and stop seconds to lose. Turning also takes grip, so it swings wide.
    ;; In the air everything takes longer, and with no keys held (`steer?` is #f) nothing changes. It all takes
    ;; longer for a heavy body too.
    (define (run-step vx vy wx wy top height airborne? steer? dt)
      (if (and airborne? (not steer?))
          (values vx vy)
          (let* ((v (length-2d vx vy)) (w (length-2d wx wy)) (slow? (< v (* 1e-6 top)))
                 ;; The way it goes, or the way it wants to go when it stands still.
                 (ax (cond ((not slow?) (/ vx v)) ((> w 0.0) (/ wx w)) (else 0.0)))
                 (ay (cond ((not slow?) (/ vy v)) ((> w 0.0) (/ wy w)) (else 1.0)))
                 (along (- (+ (* wx ax) (* wy ay)) v)) (across (- (* wy ax) (* wx ay)))
                 (most (lambda (seconds) (/ (* top dt) (if airborne? (tuned 'air-turn) seconds))))
                 (limit (lambda (x most) (clamp x (- most) most)))
                 ;; A turn slows it less the smaller it is. Only easing off or turning back brakes in full.
                 (brake (if (< w (* 0.999 v)) 1.0 (- 0.5 (/ (+ (* wx ax) (* wy ay)) (* 2.0 (max w 1e-9))))))
                 (a (if (> along 0.0) (min along (most (by-height 'run-up height))) (max along (* -1.0 brake (most (by-height 'stopping height))))))
                 (b (limit across (most (by-height 'stopping height)))))
            (values (+ vx (* a ax) (* b (- ay))) (+ vy (* a ay) (* b ax))))))

    ;; -- Jumping --------------------------------------------------------------------------------
    ;; One frame of the jump key. `charge` is 0 to 1, and `asked` is how long ago the key went down (or a
    ;; charge from the ground was let go) in midair, or #f. `late` is how much longer a jump still counts
    ;; after leaving an edge, or #f. Returns the new charge and asked, and whether to jump now.
    (define (jump-step charge asked down? was-down? grounded? late dt)
      (define more (min 1.0 (+ charge (/ dt (tuned 'charge-seconds)))))
      (define pressed? (and down? (not was-down?)))
      (cond
        (grounded? (if down? (values more #f #f) (values charge #f (> charge 0.0))))
        (late
         (let ((asked (if pressed? 0.0 (and asked (+ asked dt)))))
           (cond ((and down? (or pressed? asked (> charge 0.0)))
                  ;; A charge brought from the ground can wait for a landing. A new press can't.
                  (values more asked (and asked (<= late dt))))
                 (else (values charge asked (> charge 0.0))))))
        (pressed? (values (min 1.0 (/ dt (tuned 'charge-seconds))) 0.0 #f))
        (down? (let ((asked (and asked (+ asked dt))))
                 (values (if (and asked (<= asked (tuned 'jump-early))) more charge) asked #f)))
        ((= charge 0.0) (values 0.0 #f #f))
        (else (let ((asked (if asked (+ asked dt) 0.0)))
                (if (<= asked (tuned 'jump-early)) (values charge asked #f) (values 0.0 #f #f))))))

    (define (dash-speed height) (/ (* height (by-height 'dash height)) (by-height 'dash-seconds height)))
    ;; How hard a dash hits what is in its way, in meters like any blow. A light body's doesn't, and it runs up
    ;; the wall instead. #f if that isn't enough to break one.
    (define (charge-force height)
      (let ((force (* height (by-height 'charge height)))) (and (>= force (tuned 'wall-strength)) force)))
    ;; The same for a foot that comes down, `weight` times as hard as in a walk. It breaks walls from about 40 m.
    (define (footfall-force height weight) (* 0.08 weight height (by-height 'footfall height)))
    ;; How deep it stands in water `depth` meters deep: on the bottom, or up to its chest.
    (define (wade-depth depth height) (max 0.0 (min depth (* 0.55 height))))

    ;; -- Landing and small things ---------------------------------------------------------------
    ;; How many body heights it takes to fall this fast.
    (define (fall-bodies impact height) (square (/ impact (jump-speed height 1.0))))
    (define (hard-fall? bodies height) (>= bodies (by-height 'hard-fall height)))
    ;; Fast enough to vault or smash through what a walk would stop at.
    (define (fast? speed height) (>= speed (* (tuned 'vault-speed) (sprint-speed height))))
    ;; The tallest thing it goes over without a jump.
    (define (step-height fast? height) (if fast? (max (by-height 'step-up height) (tuned 'vault-height)) (by-height 'step-up height)))
    (define (ease-off x seconds) (max 0.0 (- x seconds)))

    ;; -- The body -------------------------------------------------------------------------------
    ;; How a body leans forward and to its right, in radians, how tall it is stretched, and how far into
    ;; a forward roll it is, in radians.
    (define no-bend #(0.0 0.0 1.0 0.0))
    (define (bend-lean b) (vector-ref b 0))
    (define (bend-bank b) (vector-ref b 1))
    (define (bend-stretch b) (vector-ref b 2))
    (define (bend-roll b) (vector-ref b 3))
    ;; `state` is run, air, dash, slam, glide, or roll. `ahead` is the speed forward and `rise` upward, as shares
    ;; of a sprint and a full jump. `push` and `aside` are how hard it speeds up and turns right, -1 to 1.
    ;; `squash` is how hard it just landed, 0 to 1, and `rolled` how far through a roll it is.
    (define (body-bend state ahead push aside rise squash rolled)
      (define lean (tuned 'lean))
      (define give (tuned 'stretch))
      (define (bend forward right tall) (vector (* lean forward) (* lean right) (max 0.3 (+ 1.0 (* give tall))) 0.0))
      (let ((ahead (clamp ahead -1.0 1.0)) (push (clamp push -1.0 1.0)) (aside (clamp aside -1.0 1.0)) (rise (clamp rise -1.0 1.0)))
        (case state
          ((dash) (bend 0.95 (* 0.2 aside) -0.08))
          ((slam) (bend 1.1 0.0 0.14))
          ((glide) (bend 1.0 (* 0.5 aside) 0.06))
          ((air) (bend (+ (* 0.2 ahead) (* -0.3 rise)) (* 0.2 aside) (* 0.16 (abs rise))))
          ((roll) (vector 0.0 0.0 1.0 (* 2.0 pi (clamp rolled 0.0 1.0))))
          (else (bend (+ (* 0.26 ahead) (* 0.16 push)) (* 0.26 aside) (* -0.38 squash))))))
    ;; Follows `to`, except for a roll, which already moves smoothly.
    (define (ease-bend b to dt)
      (vector (ease (bend-lean b) (bend-lean to) 12.0 dt) (ease (bend-bank b) (bend-bank to) 12.0 dt)
              (ease (bend-stretch b) (bend-stretch to) 24.0 dt) (bend-roll to)))))
