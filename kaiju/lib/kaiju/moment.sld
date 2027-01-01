;; The part of a snapshot that ordinary saves leave out: where the kaiju is and what it is doing, who is
;; fighting it, the trip it is on, and what is broken. A moment is an alist of plain data,
;; ((name value) ...), with exactly the names below. Only people and traffic, dust, debris, and marks on the
;; ground are missing.
(define-library (kaiju moment)
  (export parse-moment moment-ref)
  (import (scheme base) (scheme inexact) (kaiju sphere) (kaiju encounter) (only (kaiju horror) horror-list?))
  (begin
    ;; -- Checks for a value, and for what is inside it ------------------------------------------
    (define (number? x) (and (real? x) (finite? x)))
    (define (from low high) (lambda (x) (and (number? x) (<= low x high))))
    (define positive? (lambda (x) (and (number? x) (> x 0.0))))
    (define (whole high) (lambda (x) (and (exact-integer? x) (<= 0 x high))))
    (define planet? (whole 5))
    (define world? (whole 15)) ; those that can only be eaten too
    (define (one-of . xs) (lambda (x) (and (memv x xs) #t)))
    (define (maybe ok?) (lambda (x) (or (not x) (ok? x))))
    (define (every? ok? xs) (or (null? xs) (and (ok? (car xs)) (every? ok? (cdr xs)))))
    (define (list-of ok?) (lambda (x) (and (list? x) (every? ok? x))))
    (define (row . oks)
      (lambda (x)
        (and (list? x) (= (length x) (length oks))
             (let loop ((oks oks) (xs x)) (or (null? oks) (and ((car oks) (car xs)) (loop (cdr oks) (cdr xs))))))))
    (define (row-vector . oks) (let ((ok? (apply row oks))) (lambda (x) (and (vector? x) (ok? (vector->list x))))))
    (define point? (row-vector number? number? number?))
    (define (near? a b) (< (abs (- a b)) 1e-3))
    (define (direction? x) (and (point? x) (near? (dot x x) 1.0)))
    (define (frame? x)
      (and (pair? x) (direction? (car x)) (direction? (cdr x)) (near? (dot (car x) (cdr x)) 0.0)))

    (define height? (from min-height max-height))
    ;; In the order of the fields in `unit->list` and the like.
    (define unit-kind? (one-of 'police 'armed 'soldier 'armored 'hunter 'tank 'helicopter 'jet 'destroyer 'mech))
    (define unit?
      (row unit-kind? direction? point? number? number? positive? number? (one-of 'shot 'salvo 'stomp 'swipe #f) number? number? number? number? number? number? boolean? number? (maybe direction?) number?))
    (define shell? (row-vector point? point? number? unit-kind? point?))
    (define rival?
      (row frame? positive? (from 0.0 100.0) (one-of 'roam 'fight 'dead) number? (one-of 'claw 'launch 'tail 'fire 'stomp #f) number? number? number? number?
           (maybe (lambda (x) (or (eq? x 'progenitor) (planet? x)))) number? number? number? (list-of (one-of 'claw 'launch 'tail))))
    (define flight?
      (row point? point? number? number? number? number? number? number? number?))
    (define rock? (row (one-of 'pebble 'small 'big 'moon 'debris) point? point? positive? (one-of 'me 'them #f) number?))
    (define encounter-row?
      (row (apply one-of encounter-species-list) point? point? positive? number? positive? (one-of 'approach 'stalk 'attack 'retreat 'dead)
           (one-of 'ram 'breath 'hurl #f) number? number? number? number? positive? point? boolean?))
    (define eaten? (row planet? (whole 20) number? number? number?))
    ;; The step a mission is at, when it tries again or #f, when more foes come, and which of the units are its foes.
    (define mission?
      (row symbol? (whole 99) (whole 99999) (from 0.0 1e9) (from 0.0 1.0) (maybe number?) number? (list-of (lambda (x) (or (eq? x 'rival) ((whole 9999) x))))))
    (define town-change? (row (one-of 'town) (whole 299) (whole 9999) (maybe (whole 9999)) number? (maybe number?)))
    (define hunt? (row (one-of 'unseen 'searched 'seen) (maybe direction?) number? (list-of (row symbol? number? number?))))
    (define (change? x)
      (or (town-change? x) (cell-change? x)))
    (define (cell-change? x)
      (and ((row (whole 20) (whole 5) exact-integer? exact-integer? number? (maybe number?)) x)
           (let ((cells (expt 2 (car x)))) (and (< -1 (list-ref x 2) cells) (< -1 (list-ref x 3) cells)))))

    (define parts
      (append
       ;; Everything that is just a number.
       (map (lambda (name) (cons name number?))
            '(now no-grip-until corner-turn dash-left hard-left roll-left squash lag rise footing eye-line charge facing stride look move-time combo-until streak streak-until safe-until next-dodge meal hurt-at trouble-at next-unit breath-use-acc
              hitstop shake bite-until message-until hatched-at
              space-enc-hurt-at work-until stall-until horror-hurt-at horror-told-at
              cam-look hurry pace-share spaciness space-pull
              rival-feet rival-fell next-rival rival-slow-until player-slow-until))
       (map (lambda (name) (cons name boolean?)) '(airborne? perched? escaping? gliding? landed-hit? jump-was-down? sewer?))
       (list
        (cons 'dashed? (one-of #f #t 'twice))
        (cons 'body-h height?)
        (cons 'camera-h height?)
        (cons 'feet positive?)
        (cons 'frame frame?)
        (cons 'air-rate positive?)
        (cons 'drift point?)
        (cons 'bend (row-vector number? number? positive? number?))
        (cons 'asked (maybe number?))
        (cons 'wall (maybe point?))
        (cons 'left-edge-at (maybe number?))
        (cons 'boom positive?)
        (cons 'alert (from 0.0 5.0))
        (cons 'fire (row-vector (from 0.0 1.0) boolean? boolean? number?))
        (cons 'move (one-of 'right 'left 'tail 'smash 'launch 'slam #f))
        (cons 'queued (one-of 'light 'heavy #f))
        (cons 'chain (whole 99))
        (cons 'air-hits (whole 999))
        (cons 'down-until (maybe number?))
        (cons 'message string?)
        (cons 'hunt (lambda (x) (and (hunt? x) (or (eq? 'unseen (car x)) (cadr x))))) ; they search around a place
        (cons 'units (list-of unit?))
        (cons 'shells (list-of shell?))
        (cons 'rival (maybe rival?))
        (cons 'mission (maybe mission?))
        (cons 'rival-build list?) ; checked by the caller
        (cons 'flight (maybe flight?))
        (cons 'trip-from planet?)
        (cons 'selected-dest (maybe world?))
        ;; The world being eaten: which, seconds of work done, whether its guardian has come, and when it throws again.
        (cons 'feast (maybe (row-vector world? (from 0.0 1e3) boolean? number?)))
        (cons 'grip (maybe point?))
        (cons 'next-row (whole 1000000))
        (cons 'next-enc (whole 1000000))
        (cons 'level-up direction?)
        (cons 'dive (maybe direction?))
        (cons 'view-from (maybe (row-vector direction? direction? number?)))
        (cons 'held-rock (maybe rock?))
        (cons 'rocks (list-of rock?))
        (cons 'space-enc (maybe encounter-row?))
        (cons 'horror (maybe horror-list?))
        (cons 'pending-eaten (list-of eaten?))
        (cons 'world (list-of change?)))))

    (define (moment-ref moment name) (cadr (assq name moment)))

    ;; `entries` if every part is there, once, and makes sense, or #f. `build-ok?` checks the rival's body.
    (define (parse-moment entries build-ok?)
      (and (list? entries)
           (= (length entries) (length parts))
           (every? (lambda (e) (and (list? e) (= (length e) 2))) entries)
           (every? (lambda (part) (let ((e (assq (car part) entries))) (and e ((cdr part) (cadr e))))) parts)
           (let ((alist? (list-of (row symbol? (lambda (x) #t)))) (build (moment-ref entries 'rival-build)))
             (and (alist? build) (build-ok? build)))
           entries))))
