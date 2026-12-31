(import (scheme base) (scheme inexact) (check) (kaiju sphere) (kaiju build) (kaiju rival))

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
(use-planet-radius! 2000.0)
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
(check-true "a larger rival is worth more" (< (reward 25.0 50.0) (reward 50.0 50.0) (reward 70.0 50.0)))
(check-near "one of its own size is the usual" 1.0 (reward 50.0 50.0))
(check-near "a huge one is capped" 1.5 (reward 5000.0 50.0))

;; It grows, slowly.
(let ((r (rival-at 20.0 50.0)))
  (run! r 60 50.0 0.3)
  (check-true "grows" (< 50.5 (rival-height r) 60.0)))
;; A rival's breath reaches as far and as wide as its build's.
(check-false "past a plain breath" (strike-hits? 'fire 0.0 2.8 0.0 0.2))
(check-true "within a longer one" (strike-hits? 'fire 0.0 2.8 0.0 0.2 1.25 1.0))
(check-false "beside a plain breath" (strike-hits? 'fire 0.9 2.0 0.0 0.2))
(check-true "within a wider one" (strike-hits? 'fire 0.9 2.0 0.0 0.2 1.0 1.35))

;; Every planet has its own ruler, and the Prime Progenitor is above them all.
(define rulers (map apex-for '(0 1 2 3 4)))
(define (all-distinct? same? xs)
  (or (null? xs)
      (and (not (let any ((ys (cdr xs))) (and (pair? ys) (or (same? (car xs) (car ys)) (any (cdr ys))))))
           (all-distinct? same? (cdr xs)))))
(define everyone (cons prime-progenitor rulers))
(check-true "distinct names" (all-distinct? string=? (map apex-name everyone)))
(check-true "distinct builds" (all-distinct? build-equal? (map apex-build everyone)))
(check-true "distinct sizes" (all-distinct? = (map apex-scale rulers)))
(for-each
 (lambda (a)
   (let ((b (apex-build a)))
     (check-true "real parts" (build-valid? b 6))
     (check-true "in proportion"
                 (build-equal? b (build-with-prop (build-with-prop (build-with-prop (build-with-prop b 'bulk (build-bulk b))
                                                                                    'legs (build-legs b)) 'tail (build-tail b)) 'jaw (build-jaw b))))))
 everyone)
(check-false "nobody rules elsewhere" (apex-for 5))
(check-false "a stray has no name" (rival-apex (rival-at 1.0 50.0)))

;; Boss phases follow its health. Nobody else has them.
(define (boss-at bodies h) (make-rival (frame-walk fr 0.0 1.0 (/ (* bodies h) (planet-radius))) h prime-progenitor))
(define (hurt-to! r health)
  (rival-hurt! r (* (apex-toughness prime-progenitor) (- (rival-health r) health)) 0.0))
(let ((r (boss-at 1.0 1000.0)))
  (check-true "is the boss" (rival-boss? r))
  (check-equal "phase 1" 1 (rival-phase r))
  (hurt-to! r 50.0)
  (check-equal "still phase 1 at half" 1 (rival-phase r))
  (hurt-to! r 49.0)
  (check-equal "phase 2 below half" 2 (rival-phase r))
  (hurt-to! r 25.0)
  (check-equal "still phase 2 at a quarter" 2 (rival-phase r))
  (hurt-to! r 24.0)
  (check-equal "phase 3 below a quarter" 3 (rival-phase r)))
(let ((stray (rival-at 1.0 1000.0)) (ruler (make-rival fr 1000.0 (apex-for 1))) (boss (boss-at 1.0 1000.0)))
  (for-each (lambda (r) (rival-hurt! r 80.0 0.0)) (list stray ruler boss))
  (check-equal "a stray has one phase" 1 (rival-phase stray))
  (check-equal "so has a ruler" 1 (rival-phase ruler))
  (check-true "titles are earned" (< (rival-health stray) (rival-health ruler) (rival-health boss))))

;; Seconds from starting a move to its strike.
(define (warning r kind)
  (rival-start! r kind)
  (let loop ((t 0.0)) (if (or (rival-step! r here 1000.0 0.99 dt) (> t 5.0)) t (loop (+ t dt)))))
(define (boss-in-phase n)
  (let ((r (boss-at 1.0 1000.0))) (hurt-to! r (case n ((1) 90.0) ((2) 40.0) (else 15.0))) r))
(for-each
 (lambda (kind)
   (let ((w1 (warning (boss-in-phase 1) kind)) (w2 (warning (boss-in-phase 2) kind)) (w3 (warning (boss-in-phase 3) kind)))
     (check-true "windups get faster" (> w1 w2 w3))
     (check-true "but can still be dodged" (> w3 0.35))))
 '(claw tail fire stomp))

;; The stomp comes in below half health, and the last phase hardly pauses.
(define (strikes-in-phase n)
  (let ((r (boss-in-phase n)))
    (let loop ((i 0) (hits '()))
      (if (= i 1200) hits
          ;; A different roll each step, spread evenly.
          (let ((s (rival-step! r here 1000.0 (/ (modulo (* i 37) 100) 100.0) dt)))
            (loop (+ i 1) (if (and s (not (eq? s 'fire))) (cons s hits) hits)))))))
(let ((one (strikes-in-phase 1)) (two (strikes-in-phase 2)) (three (strikes-in-phase 3)))
  (check-false "no stomp at first" (memq 'stomp one))
  (check-true "stomps when enraged" (memq 'stomp two))
  (check-true "stomps when desperate" (memq 'stomp three))
  (check-true "keeps speeding up" (< (length one) (length two) (length three))))
(check-true "stomp hits all around" (and (hits? 'stomp 0.0 -1.3 0.0) (hits? 'stomp 1.3 0.0 0.0)))
(check-false "a hop clears it" (hits? 'stomp 0.0 1.0 0.3))
(check-false "so does distance" (hits? 'stomp 0.0 2.5 0.0))
(check-done)
