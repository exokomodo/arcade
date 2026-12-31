;; What the kaiju can pick up, how far it throws it, and what it is good for in its hands. The rules are the same for
;; a person and a moon. Sizes are in meters, or in body heights where it says so.
(define-library (kaiju grab)
  (export graspable? lifts-at heft throw-speed throw-angle throw-step throw-arc aim-throw throw-hurt
          use-of club-swing wear-from shielded? held-at)
  (import (scheme base) (scheme inexact) (kaiju sphere) (kaiju tuning))
  (begin
    ;; -- Size ---------------------------------------------------------------------------------------
    ;; One rule for everything: its longest side against the kaiju's height.
    (define (graspable? long height) (<= long (* (tuned 'grab-length) height)))
    (define (lifts-at long) (/ long (tuned 'grab-length)))
    ;; The side of a cube with as much in it, which is what makes it heavy.
    (define (heft wide long tall) (expt (* wide long tall) (/ 1.0 3.0)))

    ;; -- Throwing -----------------------------------------------------------------------------------
    ;; Lighter things go faster, and so does anything thrown at a run. `pace` is meters a second toward the target.
    (define (throw-speed heft height pace)
      (+ (* (- 1.35 (* 0.7 (min 1.0 (/ heft height)))) (jump-speed height (tuned 'throw-bodies))) (* 0.5 (max 0.0 pace))))
    ;; Radians above level, for a camera `look` degrees above the kaiju. Looking up at something throws higher.
    (define (throw-angle look) (* (/ pi 180.0) (max -25.0 (min 45.0 (+ 20.0 (* 1.6 (- 17.0 look)))))))

    ;; Where something at `point` is `t` seconds later, and how fast. `gravity` is at the ground, and 0 in space.
    (define (throw-step point velocity t gravity)
      (let* ((r (sqrt (dot point point))) (pull (if (= gravity 0.0) 0.0 (* gravity (square (/ (planet-radius) r)))))
             (v (if (= pull 0.0) velocity (add velocity (scale point (/ (* t pull) (- r)))))))
        (values (add point (scale (add velocity v) (* 0.5 t))) v)))
    ;; The points it passes, every `t` seconds until (stop? point), or `most` of them.
    (define (throw-arc point velocity t most stop? . opt-gravity)
      (define gravity (if (pair? opt-gravity) (car opt-gravity) (tuned 'gravity)))
      (let loop ((p point) (v velocity) (n 0) (out (list point)))
        (if (or (= n most) (and (> n 0) (stop? p))) (reverse out)
            (let-values (((p v) (throw-step p v t gravity))) (loop p v (+ n 1) (cons p out))))))
    ;; How to throw from one point to another so that it gets there in `t` seconds.
    (define (aim-throw from to t)
      (add (scale (add to (scale from -1.0)) (/ 1.0 t)) (scale (normalize from) (* 0.5 t (tuned 'gravity)))))
    ;; What being hit costs a kaiju, out of 100.
    (define (throw-hurt heft speed height)
      (min 30.0 (* (tuned 'throw-damage) (min 1.5 (/ heft height)) (/ speed (jump-speed height (tuned 'throw-bodies))))))

    ;; -- Uses ---------------------------------------------------------------------------------------
    ;; club, fists, shield, board, or plain, which is only for throwing and bashing.
    (define (use-of kind wide long tall)
      (case kind
        ((car van) 'fists)
        ((bus tram train) 'board)
        ((door slab) 'shield)
        ((person cow beast mech) 'plain)
        (else (cond ((< tall (* 0.25 wide)) 'shield)
                    ((> long (* 2.5 (max wide tall))) 'club)
                    (else 'plain)))))
    ;; How far ahead of the kaiju the middle of a swing is, how far from there it reaches, and its power.
    (define (club-swing long height)
      (values (+ (* 0.3 height) (* 0.5 long)) (+ (* 0.25 height) (* 0.5 long)) (* (tuned 'club-power) (+ 0.6 (/ (* 0.6 long) height)))))
    ;; How much of it one hit wears off. At 1 it breaks. A shield wears by what it stops.
    (define (wear-from use) (* (tuned 'wear) (case use ((club) 0.07) ((fists) 0.05) ((throw) 0.25) (else 0.12))))
    ;; `ahead` is how directly it comes from the front, from 1 to -1.
    (define (shielded? ahead) (> ahead 0.35))

    ;; -- In its hands -------------------------------------------------------------------------------
    ;; In body heights right, ahead, and up: #(middle way-it-points way-its-thin-side-faces right-hand left-hand).
    ;; `move` and `p` are the attack under way and how far through it is.
    (define (held-at use upright? wide long tall move p)
      (define push (if (memq move '(right left tail)) (sin (* pi p)) 0.0))
      (case use
        ((club)
         (let* ((way (club-way move p)) (grip #(0.12 0.5 0.48)))
           (vector (add grip (scale way (* 0.42 long))) way (square-to way) grip (add grip (scale way (min 0.15 (* 0.1 long)))))))
        ((shield)
         (let ((y (+ 0.62 (* 0.4 push))) (x (min 0.2 (* 0.4 wide))))
           (vector (vector 0.0 (+ y (* 0.5 tall)) (max 0.5 (* 0.52 long))) #(0.0 0.0 1.0) #(0.0 1.0 0.0) (vector x y 0.5) (vector (- x) y 0.5))))
        (else
         (let* ((big? (and (not upright?) (> long 0.45))) (y (if big? (+ 0.15 (* 0.6 push)) (+ 0.6 (* 0.5 push)))) (z (if big? (- 1.0 (* 0.45 push)) 0.55))
                (x (min 0.3 (* 0.5 (if upright? wide long)))))
           (vector (vector 0.0 y (if big? (+ z (* 0.5 tall)) z)) (if upright? #(0.0 0.0 1.0) #(1.0 0.0 0.0)) (if upright? #(0.0 1.0 0.0) #(0.0 0.0 1.0))
                   (vector x y z) (vector (- x) y z))))))
    ;; Over the shoulder, then flat across from one side to the other. For the last blow of three the body turns instead.
    (define (club-way move p)
      (let* ((k (if (memq move '(right left tail)) (max 0.0 (min 1.0 (* 5.0 p) (* 5.0 (- 1.0 p)))) 0.0)) (a (- 1.7 (* 3.4 p)))
             (a (case move ((right) a) ((left) (- a)) (else 0.0))))
        (normalize (add (scale #(0.35 -0.1 0.93) (- 1.0 k)) (scale (vector (sin a) (cos a) 0.08) k)))))
    (define (square-to way)
      (let ((v (if (< (abs (vector-ref way 2)) 0.8) #(0.0 0.0 1.0) #(0.0 1.0 0.0)))) (normalize (add v (scale way (- (dot v way)))))))))
