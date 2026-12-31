;; The camera behind the kaiju: how far back it sits, how it turns, and how it stays out of walls and
;; the ground. Points are #(x y z) in meters from the planet's center.
(define-library (kaiju camera)
  (export degrees-a-pixel lowest-look highest-look start-look look-step follow-length
          hull ball inside? lift-out first-hit rest-eye
          sky-darkness haze-end)
  (import (scheme base) (scheme cxr) (scheme inexact) (kaiju sphere) (kaiju tuning))
  (begin
    ;; Degrees the camera sits above the kaiju, seen from it: from near the ground to almost overhead.
    (define lowest-look 3.0)
    (define highest-look 84.0)
    (define start-look 17.0)
    ;; Mouse movement in pixels to degrees. Moving the mouse down looks down, unless inverted.
    (define (degrees-a-pixel) (tuned 'camera-mouse))
    (define (look-step look pixels speed invert?)
      (max lowest-look (min highest-look (+ look (* (if invert? -1.0 1.0) (degrees-a-pixel) speed pixels)))))

    ;; Meters from a kaiju of `height` to its camera. `hurry` is 0 standing still and 1 sprinting.
    (define (follow-length height hurry) (* height (+ (tuned 'camera-back) (* (tuned 'camera-run-back) hurry))))

    ;; -- What blocks the view ------------------------------------------------------------------
    ;; A hull is a list of (outward unit normal . distance from the planet's center), its roof first.
    (define (hull planes) (cons 'hull planes))
    (define (ball center radius) (cons 'ball (cons center radius)))

    (define (inside? solid point margin)
      (if (eq? (car solid) 'ball)
          (let ((d (add point (scale (cadr solid) -1.0)))) (< (dot d d) (square (+ margin (cddr solid)))))
          (let loop ((ps (cdr solid)))
            (or (null? ps) (and (< (- (dot (caar ps) point) (cdar ps)) margin) (loop (cdr ps)))))))

    ;; Raises a point above whatever it is inside.
    (define (lift-out point solids margin)
      (let loop ((ss solids) (p point))
        (cond ((null? ss) p)
              ((not (inside? (car ss) p 0.0)) (loop (cdr ss) p))
              ((eq? (caar ss) 'ball)
               (let ((up (normalize p)))
                 (loop (cdr ss) (add (cadar ss) (scale up (+ margin (cddar ss)))))))
              (else
               (let* ((roof (cadar ss)) (rise (- (+ (cdr roof) margin) (dot (car roof) p))))
                 (loop (cdr ss) (add p (scale (car roof) rise))))))))

    ;; How far along from `from` to `to`, 0 to 1, the way is clear of `solids` by `margin` meters.
    (define (first-hit from to solids margin)
      (let ((way (add to (scale from -1.0))))
        (let loop ((ss solids) (t 1.0))
          (if (null? ss) t (loop (cdr ss) (min t (hit (car ss) from way margin)))))))
    (define (hit solid from way margin)
      (cond ((not (inside? solid from margin))
             (if (eq? (car solid) 'ball)
                 (ball-hit (cadr solid) (+ margin (cddr solid)) from way)
                 (hull-hit (cdr solid) from way margin)))
            ;; Starting this close to a wall, keep out of the wall itself.
            ((or (<= margin 0.0) (inside? solid from 0.0)) 1.0)
            (else (let ((t (hit solid from way 0.0))) (if (< t 1.0) (* 0.95 t) 1.0)))))
    (define (ball-hit center radius from way)
      (let* ((d (add from (scale center -1.0))) (a (dot way way)) (b (dot d way))
             (root (- (* b b) (* a (- (dot d d) (* radius radius))))))
        (if (or (>= b 0.0) (< root 0.0)) 1.0 (min 1.0 (/ (- (- b) (sqrt root)) a)))))
    (define (hull-hit planes from way margin)
      (let loop ((ps planes) (in 0.0) (out 1.0))
        (if (null? ps)
            (if (< in out) in 1.0)
            (let ((room (- (+ margin (cdar ps)) (dot (caar ps) from))) (toward (dot (caar ps) way)))
              (cond ((> toward 0.0) (loop (cdr ps) in (min out (/ room toward))))
                    ((< toward 0.0) (loop (cdr ps) (max in (/ room toward)) out))
                    ((< room 0.0) 1.0)
                    (else (loop (cdr ps) in out)))))))

    ;; Where a camera that wants to be at `to`, looking at `from`, ends up. `ground` gives the ground's
    ;; radius in a direction. Low ground lifts the eye. Hills and `solids` in the way pull it in.
    (define steps 10)
    (define (rest-eye from to ground solids clearance)
      (define (above? p k) (>= (sqrt (dot p p)) (+ (ground (normalize p)) (* k clearance))))
      (let* ((up (normalize to))
             (to (if (above? to 1.0) to (scale up (+ (ground up) clearance))))
             (way (add to (scale from -1.0)))
             (clear (let loop ((i 1))
                      (cond ((> i steps) 1.0)
                            ((above? (add from (scale way (/ i (inexact steps)))) 0.5) (loop (+ i 1)))
                            (else (/ (- i 1) (inexact steps)))))))
        (add from (scale way (min clear (first-hit from to solids clearance))))))

    ;; -- Sky and haze -----------------------------------------------------------------------------
    ;; 0 for a planet's own sky, 1 for black space, by the camera's altitude.
    (define (sky-darkness altitude)
      (let ((x (max 0.0 (min 1.0 (/ (- (/ altitude (planet-radius)) 0.4) 1.4))))) (* x x (- 3.0 (* 2.0 x)))))
    ;; Haze is complete this far away, which is past the horizon and the tops of what stands there. It
    ;; recedes as the air thins, and is #f in space.
    (define tallest 170.0) ; times (natural-size)
    (define (horizon altitude) (sqrt (* altitude (+ altitude (* 2.0 (planet-radius))))))
    (define (haze-end altitude)
      (let ((clear (- 1.0 (sky-darkness altitude))))
        (and (> clear 0.02) (/ (+ (horizon (max 0.0 altitude)) (horizon (* tallest (natural-size)))) (square clear)))))))
