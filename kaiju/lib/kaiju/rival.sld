;; Another kaiju on the same planet. Distances in hit tests are in the rival's body heights.
(define-library (kaiju rival)
  (export make-rival rival-frame rival-up rival-height rival-health rival-mood rival-stride rival-move
          rival-hurt-at rival-winding? rival-progress rival-start! rival-step! rival-hurt!
          bearing body-radius choose-move strike-hits? strike-damage blow reward)
  (import (scheme base) (scheme inexact) (kaiju sphere) (kaiju attack))
  (begin
    (define-record-type <rival>
      (%make-rival frame height health mood stride move time rest fire-rest hurt-at)
      rival?
      (frame rival-frame rival-frame-set!)     ; it always faces the frame's "ahead"
      (height rival-height rival-height-set!)
      (health rival-health rival-health-set!)  ; 0 to 100
      (mood rival-mood rival-mood-set!)        ; roam, fight, or dead
      (stride rival-stride rival-stride-set!)
      (move rival-move rival-move-set!)        ; claw, tail, fire, or #f
      (time rival-time rival-time-set!)        ; seconds into the move
      (rest rival-rest rival-rest-set!)        ; seconds until the next move
      (fire-rest rival-fire-rest rival-fire-rest-set!)
      (hurt-at rival-hurt-at rival-hurt-at-set!))
    (define (make-rival frame height) (%make-rival frame height 100.0 'roam 0.0 #f 0.0 0.8 2.0 -100.0))
    (define (rival-up r) (frame-up (rival-frame r)))

    (define body-radius 0.2)
    (define clears-swipe 0.15) ; being this far off the ground dodges claws and tail
    (define clears-fire 0.6)

    ;; Seconds of warning, and seconds the whole move takes.
    (define (windup kind) (case kind ((claw) 0.65) ((tail) 0.8) (else 1.0)))
    (define (duration kind) (case kind ((claw) 1.0) ((tail) 1.35) (else 2.3)))

    (define (rival-winding? r) (and (rival-move r) (< (rival-time r) (windup (rival-move r)))))
    ;; 0 to 1 through the attack's animation. The warning is a slow first 0.3.
    (define (rival-progress r)
      (let* ((kind (rival-move r)) (t (rival-time r)) (w (windup kind)))
        (if (< t w) (* 0.3 (/ t w)) (min 1.0 (+ 0.3 (* 0.7 (/ (- t w) (- (duration kind) w))))))))
    (define (rival-start! r kind)
      (rival-move-set! r kind)
      (rival-time-set! r 0.0)
      (when (eq? kind 'fire) (rival-fire-rest-set! r 7.0)))

    ;; Meters along the ground to `up`, to the right of and ahead of a frame.
    (define (bearing fr up)
      (let* ((x (dot up (frame-right fr))) (y (dot up (frame-ahead fr))) (s (sqrt (+ (* x x) (* y y))))
             (k (if (< s 1e-9) (planet-radius)
                    (/ (* (planet-radius) (acos (max -1.0 (min 1.0 (dot up (frame-up fr)))))) s))))
        (values (* k x) (* k y))))

    ;; `gap` is the distance to the target's near side, and `angle` how far off center it is.
    (define (choose-move gap angle breath? roll)
      (let ((off (abs angle)))
        (cond ((and (< gap 0.7) (or (> off 1.2) (< 0.6 roll 0.85))) 'tail)
              ((and breath? (< off 0.35) (< gap 2.0) (or (> gap 1.1) (>= roll 0.85))) 'fire)
              ((and (< gap 0.95) (< off 0.4)) 'claw)
              (else #f))))

    ;; Fire takes optional length and width multipliers.
    (define (strike-hits? kind side front lift radius . fire-mults)
      (case kind
        ((claw) (and (< lift clears-swipe)
                     (< (sqrt (+ (square side) (square (- front claw-ahead)))) (+ claw-reach radius))))
        ((tail) (and (< lift clears-swipe) (< (sqrt (+ (square side) (square front))) (+ tail-reach radius))))
        (else (and (< lift clears-fire) (if (pair? fire-mults)
                      (in-flames-scaled? side front radius (car fire-mults) (cadr fire-mults))
                      (in-flames? side front radius))))))

    (define (relative a b lo hi) (max lo (min hi (/ a b))))
    ;; Damage out of 100 from a rival of height `h` to a player of height `player`. Fire's is per second.
    (define (strike-damage kind h player)
      (* (case kind ((claw) 8.0) ((tail) 11.0) (else 11.0)) (relative h player 0.5 1.6)))
    ;; Damage to a rival from a player's hit of `power`.
    (define (blow power player h) (* 5.5 power (relative player h 0.5 2.5)))
    ;; Eating a beaten rival multiplies height by this.
    (define (reward h player) (+ 1.0 (* 0.25 (relative h player 0.1 1.5))))

    ;; Returns #t if this finishes it.
    (define (rival-hurt! r damage now)
      (and (not (eq? (rival-mood r) 'dead))
           (let ((left (max 0.0 (- (rival-health r) damage))))
             (rival-health-set! r left)
             (rival-hurt-at-set! r now)
             (rival-mood-set! r (if (= left 0.0) 'dead 'fight))
             (when (= left 0.0) (rival-move-set! r #f))
             (= left 0.0))))

    ;; Move for dt seconds with a player of height `player` at `target`, or #f to ignore the player.
    ;; `roll` is random from 0 to 1. Returns claw or tail at the moment it strikes, fire for as
    ;; long as it burns, or #f.
    (define (rival-step! r target player roll dt)
      (if (eq? (rival-mood r) 'dead) #f
          (let ((h (rival-height r)))
            (rival-height-set! r (min 3000.0 (* h (+ 1.0 (* 0.001 dt)))))
            (rival-fire-rest-set! r (- (rival-fire-rest r) dt))
            (call-with-values (lambda () (bearing (rival-frame r) (or target (rival-up r))))
              (lambda (side front)
                (let ((far (sqrt (+ (square side) (square front)))))
                  ;; The planet is small, so giants can't get many body heights apart.
                  (cond ((or (not target) (> far (min (* 9.0 h) (* 2.75 (planet-radius))))) (rival-mood-set! r 'roam))
                        ((< far (min (* 3.5 h) (* 1.75 (planet-radius)))) (rival-mood-set! r 'fight)))
                  (cond ((rival-move r) (strike! r dt))
                        ((eq? (rival-mood r) 'roam) (roam! r dt) #f)
                        (else (close-in! r far (atan side front) player roll dt) #f))))))))

    (define (strike! r dt)
      (let* ((kind (rival-move r)) (before (rival-time r)) (t (+ before dt)) (w (windup kind)))
        (rival-time-set! r t)
        (when (>= t (duration kind))
          (rival-move-set! r #f)
          (rival-rest-set! r 0.7))
        (and (>= t w) (or (eq? kind 'fire) (< before w)) kind)))

    (define (walk! r pace dt)
      (let ((h (rival-height r)))
        (rival-stride-set! r (+ (rival-stride r) (* 5.0 (/ (* (abs pace) dt) h))))
        (rival-frame-set! r (frame-walk (rival-frame r) 0.0 1.0 (/ (* pace dt) (planet-radius))))))
    (define (turn! r angle) (rival-frame-set! r (frame-turn (rival-frame r) angle)))

    (define (roam! r dt)
      (rival-health-set! r (min 100.0 (+ (rival-health r) (* 3.0 dt))))
      (turn! r (* 0.12 dt (sin (* 0.13 (rival-stride r)))))
      (walk! r (* 0.7 (walk-speed (rival-height r))) dt))

    (define (close-in! r far angle player roll dt)
      (let* ((h (rival-height r)) (ratio (/ player h)) (want (* h (+ 0.5 (* 0.25 ratio)))) (most (* 2.2 dt)))
        (rival-rest-set! r (- (rival-rest r) (* dt (+ 0.6 (* 0.8 roll)))))
        (turn! r (max (- most) (min most angle)))
        (cond ((and (> far want) (< (abs angle) 0.8)) (walk! r (* 1.4 (walk-speed h)) dt))
              ((< far (* 0.7 want)) (walk! r (* -0.7 (walk-speed h)) dt)))
        (when (<= (rival-rest r) 0.0)
          (let ((kind (choose-move (- (/ far h) (* body-radius ratio)) angle (<= (rival-fire-rest r) 0.0) roll)))
            (when kind (rival-start! r kind))))))))
