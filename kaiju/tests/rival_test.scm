(import (scheme base) (scheme inexact) (check) (kaiju sphere) (kaiju rival))

(define here #(0.0 1.0 0.0))
(define fr (make-frame here #(0.0 0.0 1.0)))
(define dt (/ 1.0 60.0))
(define (gap r) (* (planet-radius) (acos (min 1.0 (dot here (rival-up r))))))
;; A rival `bodies` of its height up the screen from the target, facing away from it.
(define (rival-at bodies h) (make-rival (frame-walk fr 0.0 1.0 (/ (* bodies h) (planet-radius))) h))
;; Steps against a target of height `hp` standing still. Returns the strikes, newest first.
(define (run! r seconds hp roll)
  (let loop ((i 0) (hits '()))
    (if (>= i (* 60 seconds)) hits
        (let ((s (rival-step! r here hp roll dt))) (loop (+ i 1) (if s (cons s hits) hits))))))

;; Where a point is, seen from a frame.
(call-with-values (lambda () (bearing fr (frame-up (frame-walk fr 0.6 0.8 0.5))))
  (lambda (side front)
    (check-true "bearing to the side" (< (abs (- side 600.0)) 0.01))
    (check-true "bearing ahead" (< (abs (- front 800.0)) 0.01))))

;; Far away it minds its own business; close up it attacks, at every size.
(for-each
 (lambda (h)
   (let ((r (rival-at (min 6.0 (/ 5000.0 h)) h)))
     (check-equal "peaceful from afar" '() (run! r 2 h 0.3))
     (check-equal "roams" 'roam (rival-mood r))
     (check-true "walks" (> (rival-stride r) 0.0)))
   (let* ((r (rival-at 1.3 h)) (strikes (run! r 12 h 0.3)))
     (check-equal "fights up close" 'fight (rival-mood r))
     (check-true "attacks, with pauses" (< 2 (length strikes) 12))
     (check-true "keeps a body apart" (< (* 0.4 h) (gap r) (* 1.4 h)))))
 '(25.0 250.0 1000.0 2500.0))

;; Being hit starts a fight, and walking away ends it.
(let ((r (rival-at 6.0 50.0)))
  (rival-hurt! r 5.0 0.0)
  (check-equal "provoked" 'fight (rival-mood r))
  (check-near "loses health" 95.0 (rival-health r))
  (run! r 1 50.0 0.3)
  (check-equal "holds a grudge" 'fight (rival-mood r)))
(let ((r (rival-at 12.0 50.0)))
  (rival-hurt! r 5.0 0.0)
  (run! r 5 50.0 0.3)
  (check-equal "loses interest" 'roam (rival-mood r))
  (check-true "and heals" (> (rival-health r) 95.0)))

;; Choosing: claws in front, tail for whatever is behind, fire at a distance.
(check-equal "claw" 'claw (choose-move 0.5 0.0 #t 0.1))
(check-equal "tail behind" 'tail (choose-move 0.5 3.0 #t 0.1))
(check-equal "fire from range" 'fire (choose-move 1.8 0.1 #t 0.1))
(check-false "not without breath" (choose-move 1.8 0.1 #f 0.1))
(check-false "not out of range" (choose-move 4.0 0.0 #t 0.1))

;; Every attack gives time to react.
(for-each
 (lambda (kind)
   (let ((r (rival-at 1.0 50.0)))
     (rival-start! r kind)
     (check-true "winds up first" (rival-winding? r))
     (let loop ((t 0.0))
       (if (or (rival-step! r here 50.0 0.3 dt) (> t 5.0))
           (check-true "for at least half a second" (< 0.5 t 1.3))
           (loop (+ t dt))))
     (check-false "then strikes" (rival-winding? r))))
 '(claw tail fire))

;; Reach, in the rival's own body heights. The target is `x` right, `y` ahead, `lift` up.
(define (hits? kind x y lift) (strike-hits? kind x y lift 0.2))
(check-true "claw hits in front" (hits? 'claw 0.0 0.9 0.0))
(check-false "claw misses behind" (hits? 'claw 0.0 -0.6 0.0))
(check-false "claw misses a sidestep" (hits? 'claw 0.9 0.6 0.0))
(check-false "a hop clears a claw" (hits? 'claw 0.0 0.9 0.3))
(check-true "tail hits behind" (hits? 'tail 0.0 -0.9 0.0))
(check-false "a hop clears the tail" (hits? 'tail 0.0 -0.9 0.3))
(check-true "fire reaches out" (hits? 'fire 0.0 2.0 0.0))
(check-false "fire misses the side" (hits? 'fire 1.2 0.5 0.0))
(check-true "a hop doesn't clear fire" (hits? 'fire 0.0 1.0 0.3))
(check-false "a jump does" (hits? 'fire 0.0 1.0 0.8))

;; Damage follows relative size, within limits.
(check-true "bigger hurts more" (> (strike-damage 'claw 60.0 40.0) (strike-damage 'claw 40.0 40.0) (strike-damage 'claw 20.0 40.0)))
(check-true "never in one hit" (< (strike-damage 'tail 900.0 30.0) 30.0))
(check-true "the player's too" (> (blow 0.3 60.0 40.0) (blow 0.3 40.0 40.0) (blow 0.3 20.0 40.0)))

;; Defeat.
(let ((r (rival-at 1.0 50.0)))
  (check-true "falls" (rival-hurt! r 1000.0 7.0))
  (check-equal "dead" 'dead (rival-mood r))
  (check-near "no less than nothing" 0.0 (rival-health r))
  (check-false "only once" (rival-hurt! r 10.0 7.0))
  (let ((up (rival-up r)))
    (check-equal "stops attacking" '() (run! r 10 50.0 0.3))
    (check-near "stays put" 1.0 (dot up (rival-up r)))))
(check-true "a rival is a big meal" (< 1.15 (reward 50.0 50.0) 1.4))
(check-true "a small one less so" (< 1.0 (reward 10.0 50.0) 1.1))
(check-true "a huge one is capped" (< (reward 5000.0 50.0) 1.5))

;; It grows, slowly.
(let ((r (rival-at 20.0 50.0)))
  (run! r 60 50.0 0.3)
  (check-true "grows" (< 50.5 (rival-height r) 60.0)))
;; A rival's breath reaches as far and as wide as its build's.
(check-false "past a plain breath" (strike-hits? 'fire 0.0 2.8 0.0 0.2))
(check-true "within a longer one" (strike-hits? 'fire 0.0 2.8 0.0 0.2 1.25 1.0))
(check-false "beside a plain breath" (strike-hits? 'fire 0.9 2.0 0.0 0.2))
(check-true "within a wider one" (strike-hits? 'fire 0.9 2.0 0.0 0.2 1.0 1.35))

(check-done)
