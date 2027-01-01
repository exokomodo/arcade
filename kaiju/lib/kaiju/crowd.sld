;; The people and traffic around the kaiju, on a city's plan: x is east and y is north, in meters.
;; People walk around their block and cross at the corners. Vehicles drive from junction to junction on the
;; right side of the road. Fright turns both into people who only want to be somewhere else, passes from one
;; to the next, and wears off. Those left far behind are forgotten, and others turn up out of sight.
(define-library (kaiju crowd)
  (export make-crowd crowd-plan crowd-people crowd-cars crowd-out crowd-fill! crowd-drop! crowd-step! crowd-reach crowd-form
          crowd-aim! crowd-way crowd-wander crowd-road
          crowd-scare! crowd-grab! crowd-release! crowd-remove! people-near cars-near
          light-open? light-wait
          person? person-x person-y person-mood person-panic person-tall person-outfit person-stride person-hx person-hy person-on-road? person-held person-age
          car-x car-y car-hx car-hy car-kind car-long car-wide car-tall car-full car-speed car-color car-panic car-turning? car-depth car-way-out car-dent! car-age)
  (import (scheme base) (scheme inexact) (kaiju math_util) (kaiju city))
  (begin
    ;; -- How much of the city is filled, and what a crowd looks like --------------------------------
    ;; Meters around the kaiju, more as it sees more. The numbers stay the same, so each of them comes to
    ;; stand for a whole stream of people.
    (define (crowd-reach height) (min 1200.0 (+ 125.0 (* 4.0 height))))
    (define (crowd-form height) (cond ((< height 20.0) 'people) ((< height 120.0) 'dots) (else 'lights)))
    (define too-far 1.2) ; times the reach at which they are forgotten

    ;; -- Lights --------------------------------------------------------------------------------------
    ;; Roads going east and west are open for a while, and then those going north and south. Closed ones are
    ;; for people to cross.
    ;; ponytail: the whole city changes at once. Give junctions a turn of their own if that shows, but those a
    ;; few meters apart have to agree, or cars stop in the middle of one.
    (define light-cycle 26.0)
    (define light-seconds 10.0) ; the rest of its half is for clearing the junction
    (define (light-turn clock ew?) (let ((t (+ clock (if ew? 0.0 (* 0.5 light-cycle))))) (- t (* light-cycle (floor (/ t light-cycle))))))
    (define (light-open? clock ew?) (< (light-turn clock ew?) light-seconds))
    ;; Seconds until it opens, or 0.
    (define (light-wait clock ew?) (let ((t (light-turn clock ew?))) (if (< t light-seconds) 0.0 (- light-cycle t))))

    ;; -- Roads and junctions ------------------------------------------------------------------------
    (define-record-type <street>
      (%make-street ew? mid half low high junctions depth)
      street?
      (ew? street-ew?)       ; does it run east and west?
      (mid street-mid)       ; where its middle is, across
      (half street-half)     ; from there to the kerb
      (junctions street-junctions street-junctions-set!) ; a vector of joins, from west to east or south to north
      (low street-low) (high street-high)    ; where it begins and ends, along it
      (depth street-depth street-depth-set!)) ; how many turns it is from where the hunters want to go, or #f
    ;; Another street meets this one. Cars only stop where there is room to since the last join.
    (define-record-type <join>
      (%make-join at other index up? down?)
      join?
      (at join-at)           ; where along this street
      (other join-other)
      (index join-index join-index-set!) ; of this street, among the other's joins
      (up? join-up? join-up-set!)        ; do cars driving toward higher numbers stop here?
      (down? join-down? join-down-set!))
    (define stop-gap 5.0) ; from the junction to where cars stop, before the painted crossing

    (define (make-streets plan)
      (let* ((streets (map (lambda (r)
                             (let* ((b (road-box r)) (w (- (box-x1 b) (box-x0 b))) (d (- (box-y1 b) (box-y0 b))) (ew? (> w d)))
                               (cons (%make-street ew? (* 0.5 (if ew? (+ (box-y0 b) (box-y1 b)) (+ (box-x0 b) (box-x1 b)))) (* 0.5 (if ew? d w)) (if ew? (box-x0 b) (box-y0 b)) (if ew? (box-x1 b) (box-y1 b)) '() #f) b)))
                           (plan-roads plan))))
        (for-each
         (lambda (a)
           (let ((s (car a)))
             (street-junctions-set! s
               (list->vector
                (sorted (let loop ((os streets) (out '()))
                          (cond ((null? os) (if (= 1 (length out)) (append (ends s (cdr a)) out) out))
                                ((and (not (eq? (street-ew? (caar os)) (street-ew? s))) (< (box-gap (cdar os) (cdr a)) 0.01))
                                 (loop (cdr os) (cons (%make-join (street-mid (caar os)) (caar os) 0 #t #t) out)))
                                (else (loop (cdr os) out)))))))))
         streets)
        (for-each
         (lambda (a)
           (let* ((js (street-junctions (car a))) (n (vector-length js))
                  (room? (lambda (from to) (> (- (abs (- (join-at from) (join-at to))) (street-half (join-other from)) (street-half (join-other to))) (+ stop-gap 16.0)))))
             (do ((i 0 (+ i 1))) ((= i n))
               (let ((j (vector-ref js i)))
                 (unless (eq? (car a) (join-other j)) (join-index-set! j (let ((os (street-junctions (join-other j)))) (let find ((k 0)) (if (eq? (join-other (vector-ref os k)) (car a)) k (find (+ k 1))))))
                   (when (> i 0) (join-up-set! j (room? (vector-ref js (- i 1)) j)))
                   (when (< i (- n 1)) (join-down-set! j (room? (vector-ref js (+ i 1)) j))))))))
         streets)
        (map car streets)))
    ;; A street that only meets one other is driven to its ends and back. An end joins the street to itself.
    (define (ends s box)
      (map (lambda (at) (%make-join at s -9 #f #f))
           (if (street-ew? s) (list (+ (box-x0 box) 8.0) (- (box-x1 box) 8.0)) (list (+ (box-y0 box) 8.0) (- (box-y1 box) 8.0)))))
    (define (sorted joins)
      (define (insert j js) (if (or (null? js) (< (join-at j) (join-at (car js)))) (cons j js) (cons (car js) (insert j (cdr js)))))
      (let loop ((js joins) (out '())) (if (null? js) out (loop (cdr js) (insert (car js) out)))))
    ;; How far from the middle a kind of vehicle drives. Cars are parked along the kerb of wide streets.
    (define (lane street kind)
      (let ((half (street-half street)))
        (cond ((>= half 10.0) (if (eq? kind 'tram) 1.9 5.6)) ((>= half 5.5) 1.7) (else (* 0.47 half)))))
    (define (fits? street kind)
      (case kind ((tram) (>= (street-half street) 10.0)) ((bus) (>= (street-half street) 5.5)) (else #t)))

    ;; -- Who is out there ---------------------------------------------------------------------------
    (define-record-type <person>
      (%make-person x y tx ty aim block corner turn inset mood speed roll outfit tall panic fx fy hx hy road? wait stride age)
      person?
      (x person-x person-x-set!) (y person-y person-y-set!)
      (tx person-tx person-tx-set!) (ty person-ty person-ty-set!)       ; where they are walking,
      (aim person-aim person-aim-set!)                                  ; and what is there: corner, landing, door, or pavement
      (block person-block person-block-set!)
      (corner person-corner person-corner-set!)                         ; the next one: 0 to 3 from the southwest, counterclockwise
      (turn person-turn person-turn-set!)                               ; 1 counterclockwise around the block, or -1
      (inset person-inset)                                              ; how far from the kerb they walk
      (mood person-mood person-mood-set!)                               ; walk, wait, run, freeze, film, hide, inside, or held
      (speed person-speed)
      (roll person-roll)                                                ; 0 to 1, for what they are like
      (outfit person-outfit)
      (tall person-tall)
      (panic person-panic person-panic-set!)                            ; 0 to 1
      (fx person-fx person-fx-set!) (fy person-fy person-fy-set!)       ; what frightened them
      (hx person-hx person-hx-set!) (hy person-hy person-hy-set!)       ; the way they face
      (road? person-on-road? person-road-set!)
      (wait person-wait person-wait-set!)                               ; seconds they have been frozen, indoors, or held
      (stride person-stride person-stride-set!)                         ; meters walked
      (age person-age person-age-set!))
    (define (person-held p) (and (eq? 'held (person-mood p)) (person-wait p)))

    (define-record-type <car>
      (%make-car kind long wide full tall color roll street way next at speed exit bend along x y hx hy panic fx fy gap stuck age)
      car?
      (kind car-kind) (long car-long) (wide car-wide)
      (full car-full) (tall car-tall car-tall-set!)
      (color car-color) (roll car-roll)
      (street car-street car-street-set!)
      (way car-way car-way-set!)               ; 1 to the east or north, or -1
      (next car-next car-next-set!)            ; index of the join ahead
      (at car-at car-at-set!)                  ; along the street
      (speed car-speed car-speed-set!)
      (exit car-exit car-exit-set!)            ; (street . way) to take at the next join, or #f to go straight on
      (bend car-bend car-bend-set!)            ; the curve it is turning along, #(x y x y x y x y meters), or #f
      (along car-along car-along-set!)         ; and how far, from 0 to 1
      (x car-x car-x-set!) (y car-y car-y-set!)
      (hx car-hx car-hx-set!) (hy car-hy car-hy-set!)
      (panic car-panic car-panic-set!)
      (fx car-fx car-fx-set!) (fy car-fy car-fy-set!)
      (gap car-gap car-gap-set!)               ; meters of clear road ahead, when it last looked
      (stuck car-stuck car-stuck-set!)         ; seconds it has stood behind something
      (age car-age car-age-set!))
    (define (car-turning? c) (and (car-bend c) #t))
    ;; Kind, length, width, and height.
    (define models '#(#(car 4.4 1.85 1.5) #(van 5.4 2.0 2.3) #(bus 11.0 2.5 3.1) #(tram 14.0 2.5 3.4)))

    (define-record-type <crowd>
      (%make-crowd plan seed streets standing? people cars clock rolls turn near near-x near-y near-reach aim)
      crowd?
      (plan crowd-plan) (seed crowd-seed) (streets crowd-streets)
      (standing? crowd-standing?)              ; is a building still there to hide in?
      (people crowd-people crowd-people-set!) (cars crowd-cars crowd-cars-set!)
      (clock crowd-clock crowd-clock-set!)
      (rolls crowd-rolls crowd-rolls-set!)     ; dice thrown so far
      (turn crowd-turn crowd-turn-set!)        ; whose turn it is to catch fright from others
      (near crowd-near crowd-near-set!)        ; streets around the kaiju, as of when it was at
      (near-x crowd-near-x crowd-near-x-set!) (near-y crowd-near-y crowd-near-y-set!) (near-reach crowd-near-reach crowd-near-reach-set!)
      (aim crowd-aim crowd-aim-set!))          ; where the hunters want to go, as (x . y)
    (define (make-crowd plan seed standing?) (%make-crowd plan seed (make-streets plan) standing? '() '() 0.0 0 0 '#() 1e9 1e9 0.0 #f))
    (define (roll! c) (crowd-rolls-set! c (+ 1 (crowd-rolls c))) (hash (crowd-seed c) (crowd-rolls c)))
    (define (roll-from! c lo hi) (+ lo (* (roll! c) (- hi lo))))
    (define (pick! c v) (vector-ref v (exact (floor (* (roll! c) (vector-length v))))))
    (define (far ax ay bx by) (sqrt (+ (square (- ax bx)) (square (- ay by)))))
    (define (keep ok? xs) (let loop ((xs xs) (out '())) (cond ((null? xs) (reverse out)) ((ok? (car xs)) (loop (cdr xs) (cons (car xs) out))) (else (loop (cdr xs) out)))))

    ;; -- People on the pavement ---------------------------------------------------------------------
    (define (walkable? b) (and b (not (memq (block-kind b) '(base quay lighthouse)))))
    (define (corner-x b k inset) (if (memv k '(0 3)) (+ (box-x0 (block-box b)) inset) (- (box-x1 (block-box b)) inset)))
    (define (corner-y b k inset) (if (memv k '(0 1)) (+ (box-y0 (block-box b)) inset) (- (box-y1 (block-box b)) inset)))
    (define (head-for! p x y aim) (person-tx-set! p x) (person-ty-set! p y) (person-aim-set! p aim))
    (define (head-for-corner! p) (let ((b (person-block p)) (k (person-corner p)) (i (person-inset p))) (head-for! p (corner-x b k i) (corner-y b k i) 'corner)))
    (define (turn-around! p) (person-corner-set! p (modulo (- (person-corner p) (person-turn p)) 4)) (person-turn-set! p (- (person-turn p))))
    ;; The sides of a block are 0 south, 1 east, 2 north, and 3 west, so corner `k` is between sides k - 1 and k.
    (define (side-x side) (vector-ref '#(0.0 1.0 0.0 -1.0) side))
    (define (side-y side) (vector-ref '#(-1.0 0.0 1.0 0.0) side))
    ;; Where a person at a corner gets to by crossing the street on `side`, as #(x y block side meters), or #f.
    (define (crossing plan p side)
      (let* ((b (person-block p)) (i (person-inset p)) (dx (side-x side)) (dy (side-y side)) (wide (vector-ref (block-streets b) (vector-ref '#(1 2 3 0) side))) (m (+ wide i i))
             (x (+ (corner-x b (person-corner p) i) (* m dx))) (y (+ (corner-y b (person-corner p) i) (* m dy))) (over (and (> wide 0.0) (plan-block-at plan x y))))
        (and (walkable? over) (not (eq? over b))
             (let ((o (block-box over)) (e (- i 0.05)))
               (and (<= (+ (box-x0 o) e) x (- (box-x1 o) e)) (<= (+ (box-y0 o) e) y (- (box-y1 o) e))
                    (vector x y over (modulo (+ side 2) 4) m))))))
    (define (cross! p over) (head-for! p (vector-ref over 0) (vector-ref over 1) 'landing) (person-block-set! p (vector-ref over 2)) (person-corner-set! p (vector-ref over 3)))

    ;; At a corner, a person strolls on around the block or across the street. One who runs takes whichever way
    ;; leads away.
    (define (leave-corner! c p)
      (let* ((plan (crowd-plan c)) (k (person-corner p)) (run? (eq? 'run (person-mood p))) (side (if (< (roll! c) 0.5) k (modulo (- k 1) 4))))
        (define (go-round! turn) (person-turn-set! p turn) (person-corner-set! p (modulo (+ k turn) 4)) (head-for-corner! p))
        (if run?
            ;; Along side k counterclockwise, back along side k - 1, or straight out across either.
            (let* ((dx (- (person-x p) (person-fx p))) (dy (- (person-y p) (person-fy p))) (score (lambda (x y) (+ (* x dx) (* y dy))))
                   (back (modulo (- k 1) 4)))
              (let loop ((ways (list (cons (score (side-x (modulo (+ k 1) 4)) (side-y (modulo (+ k 1) 4))) (lambda () (go-round! 1)))
                                     (cons (score (side-x (modulo (- k 2) 4)) (side-y (modulo (- k 2) 4))) (lambda () (go-round! -1)))
                                     (cons (score (side-x k) (side-y k)) (crossing plan p k))
                                     (cons (score (side-x back) (side-y back)) (crossing plan p back))))
                         (best -1e30) (go #f))
                (cond ((null? ways) (if (procedure? go) (go) (cross! p go)))
                      ((and (cdar ways) (> (caar ways) best)) (loop (cdr ways) (caar ways) (cdar ways)))
                      (else (loop (cdr ways) best go)))))
            (let ((over (and (< (roll! c) 0.45) (crossing plan p side))))
              (cond ((not over) (person-mood-set! p 'walk) (go-round! (person-turn p)))
                    ;; Streets on the west and east sides run north, so crossing them waits for that light.
                    ((> (light-wait (crowd-clock c) (memv side '(0 2))) (+ 0.5 (/ (vector-ref over 4) crossing-speed))) (person-mood-set! p 'walk) (cross! p over))
                    (else (person-mood-set! p 'wait) (person-hx-set! p (side-x side)) (person-hy-set! p (side-y side))))))))
    (define crossing-speed 2.1)

    (define (arrive! c p)
      (case (person-aim p)
        ((corner) (leave-corner! c p))
        ((landing) ; on side `corner` of the next block
         (let ((turn (if (eq? 'run (person-mood p))
                         (let ((s (modulo (+ 1 (person-corner p)) 4)))
                           (if (> (+ (* (side-x s) (- (person-x p) (person-fx p))) (* (side-y s) (- (person-y p) (person-fy p)))) 0.0) 1 -1))
                         (if (< (roll! c) 0.5) 1 -1))))
           (person-turn-set! p turn)
           (when (= turn 1) (person-corner-set! p (modulo (+ 1 (person-corner p)) 4)))
           (head-for-corner! p)))
        ((door) (person-mood-set! p 'inside) (person-wait-set! p 0.0))
        (else (head-for-corner! p))))
    ;; A step toward where they are going.
    (define (walk! c p speed dt)
      (let* ((dx (- (person-tx p) (person-x p))) (dy (- (person-ty p) (person-y p))) (d (sqrt (+ (* dx dx) (* dy dy)))) (step (* speed dt)))
        (when (> d 1e-6) (person-hx-set! p (/ dx d)) (person-hy-set! p (/ dy d)))
        (person-stride-set! p (+ step (person-stride p)))
        (if (<= d step)
            (begin (person-x-set! p (person-tx p)) (person-y-set! p (person-ty p)) (arrive! c p))
            (begin (person-x-set! p (+ (person-x p) (* step (person-hx p)))) (person-y-set! p (+ (person-y p) (* step (person-hy p))))))
        (person-road-set! p (and (eq? 'landing (person-aim p)) (not (plan-block-at (crowd-plan c) (person-x p) (person-y p)))))))
    (define (face! p x y) (let ((d (max 1e-6 (far x y (person-x p) (person-y p))))) (person-hx-set! p (/ (- x (person-x p)) d)) (person-hy-set! p (/ (- y (person-y p)) d))))

    ;; What they do about it depends on who they are, and on how close it is.
    (define (react! c p)
      (let ((r (person-roll p)) (mood (person-mood p)))
        (person-wait-set! p 0.0)
        (cond ((person-on-road? p) (run! p)) ; first of all, off the road
              ((and (< r 0.2) (nearest-door c p)) => (lambda (door) (person-mood-set! p 'hide) (head-for! p (car door) (cdr door) 'door)))
              ((< 0.2 r 0.35) (person-mood-set! p 'freeze))
              ((and (> r 0.8) (< (person-panic p) 0.8)) (person-mood-set! p 'film))
              (else (run! p)))))
    (define (run! p)
      (person-mood-set! p 'run)
      (when (and (eq? 'corner (person-aim p)) (toward-it? p)) (turn-around! p) (head-for-corner! p)))
    (define (toward-it? p)
      (> (+ (* (- (person-tx p) (person-x p)) (- (person-fx p) (person-x p))) (* (- (person-ty p) (person-y p)) (- (person-fy p) (person-y p)))) 0.0))
    ;; The nearest wall of a building in the same block, a few steps away at most.
    (define (nearest-door c p)
      (let loop ((ls (block-lots (person-block p))) (best #f) (gap 14.0))
        (if (null? ls) best
            (let* ((b (lot-box (car ls))) (x (clamp (person-x p) (box-x0 b) (box-x1 b))) (y (clamp (person-y p) (box-y0 b) (box-y1 b))) (d (far x y (person-x p) (person-y p))))
              (if (and (< d gap) (eq? 'building (lot-kind (car ls))) ((crowd-standing? c) (car ls))) (loop (cdr ls) (cons x y) d) (loop (cdr ls) best gap))))))

    (define afraid 0.25) ; more panic than this, and they react
    (define calm 0.1)    ; less, and they are over it
    (define fading 0.075) ; panic lost a second
    (define (step-person! c p dt)
      (person-age-set! p (+ dt (person-age p)))
      (person-panic-set! p (max 0.0 (- (person-panic p) (* fading dt))))
      (when (memq (person-mood p) '(freeze film inside held)) (person-wait-set! p (+ dt (person-wait p))))
      (case (person-mood p)
        ((walk wait)
         (cond ((> (person-panic p) afraid) (react! c p))
               ((eq? 'wait (person-mood p)) (when (< (roll! c) (* 2.0 dt)) (leave-corner! c p)))
               (else (walk! c p (if (eq? 'landing (person-aim p)) crossing-speed (person-speed p)) dt))))
        ((run)
         (when (< (person-panic p) calm) (person-mood-set! p 'walk))
         ;; It may have moved to the other side of them.
         (when (and (eq? 'corner (person-aim p)) (< (roll! c) (* 2.0 dt)) (toward-it? p) (< (far (person-x p) (person-y p) (person-fx p) (person-fy p)) 40.0)) (run! p))
         (walk! c p (* (person-speed p) (+ 2.4 (* 1.6 (person-panic p)))) dt))
        ((freeze) (when (> (person-wait p) (+ 1.5 (* 10.0 (person-roll p)))) (run! p)))
        ((film)
         (face! p (person-fx p) (person-fy p))
         (cond ((< (person-panic p) calm) (person-mood-set! p 'walk)) ((> (person-panic p) 0.8) (run! p))))
        ((hide) (walk! c p (* 3.0 (person-speed p)) dt))
        ((inside)
         (when (and (< (person-panic p) calm) (> (person-wait p) (+ 6.0 (* 60.0 (person-roll p))))) ; back to where they came from
           (let* ((b (block-box (person-block p))) (i (person-inset p)) (x (person-x p)) (y (person-y p))
                  (w (- x (box-x0 b))) (e (- (box-x1 b) x)) (s (- y (box-y0 b))) (n (- (box-y1 b) y)) (m (min w e s n)))
             (person-mood-set! p 'walk)
             (cond ((= m w) (head-for! p (+ (box-x0 b) i) y 'pavement) (person-corner-set! p 3) (person-turn-set! p -1))
                   ((= m e) (head-for! p (- (box-x1 b) i) y 'pavement) (person-corner-set! p 2) (person-turn-set! p 1))
                   ((= m s) (head-for! p x (+ (box-y0 b) i) 'pavement) (person-corner-set! p 1) (person-turn-set! p 1))
                   (else (head-for! p x (- (box-y1 b) i) 'pavement) (person-corner-set! p 3) (person-turn-set! p 1))))))
        (else #f)))

    ;; -- Traffic ------------------------------------------------------------------------------------
    (define (top-speed c) (if (memq (car-kind c) '(bus tram)) 8.0 (+ 9.0 (* 3.0 (car-roll c)))))
    ;; Where a vehicle at `at` on its street is, if it isn't turning.
    (define (put-on-street! c)
      (let* ((s (car-street c)) (way (inexact (car-way c))) (off (* way (lane s (car-kind c)))))
        (if (street-ew? s)
            (begin (car-x-set! c (car-at c)) (car-y-set! c (- (street-mid s) off)) (car-hx-set! c way) (car-hy-set! c 0.0))
            (begin (car-x-set! c (+ (street-mid s) off)) (car-y-set! c (car-at c)) (car-hx-set! c 0.0) (car-hy-set! c way)))))
    (define (car-join c) (let ((js (street-junctions (car-street c))) (n (car-next c))) (and (< -1 n (vector-length js)) (vector-ref js n))))
    (define (join-left c) (let ((j (car-join c))) (if j (* (car-way c) (- (join-at j) (car-at c))) 1e9))) ; meters to it
    (define (goes-on? street index way) (< -1 (+ index way) (vector-length (street-junctions street))))

    ;; Picks a way out of the join ahead. Nobody turns left across oncoming traffic, except in a panic.
    (define (choose-exit! crowd c)
      (let* ((j (car-join c)) (s (car-street c)) (way (car-way c)) (o (join-other j)) (kind (car-kind c)) (ew? (street-ew? s))
             (on? (goes-on? s (car-next c) way)) (right (if ew? (- way) way)) (left (- right))
             (open? (lambda (w) (and (fits? o kind) (goes-on? o (join-index j) w)))))
        (car-exit-set! c
          (cond ((and (> (car-panic c) afraid) (not (eq? kind 'tram)))
                 (let* ((dx (- (car-x c) (car-fx c))) (dy (- (car-y c) (car-fy c))) (score (lambda (east? w) (* w (if east? dx dy)))) (a (score ew? way)) (r (score (not ew?) right)) (l (score (not ew?) left)))
                   (cond ((and on? (or (not (open? right)) (>= a r)) (or (not (open? left)) (>= a l))) #f)
                         ((and (open? right) (or (>= r l) (not (open? left)))) (cons o right))
                         ((open? left) (cons o left))
                         (else (cons s (- way))))))
                (on? (if (and (open? right) (not (eq? kind 'tram)) (< (roll! crowd) 0.3)) (cons o right) #f))
                ((and (open? right) (or (not (open? left)) (< (roll! crowd) 0.5))) (cons o right))
                ((open? left) (cons o left))
                (else (cons s (- way)))))))
    ;; How long before the point where two lanes meet a turn begins. Tight corners need a tight turn.
    (define (turn-room c exit)
      (let ((s (car-street c)) (o (car exit)) (kind (car-kind c)))
        (if (eq? s o) 0.0 (clamp (* 2.2 (min (- (street-half s) (lane s kind)) (- (street-half o) (lane o kind)))) 3.0 9.0))))
    ;; And how far away that is now.
    (define (turn-left c exit)
      (let* ((s (car-street c)) (o (car exit)) (kind (car-kind c)))
        (if (eq? s o) (join-left c)
            ;; Lanes are to the right of the middle, so a street going east is met further south than one going west.
            (let ((off (* (cdr exit) (lane o kind) (if (street-ew? o) -1.0 1.0)))) (- (+ (join-left c) (* (car-way c) off)) (turn-room c exit))))))
    (define (start-turn! c exit)
      (let* ((s (car-street c)) (o (car exit)) (w (inexact (cdr exit))) (kind (car-kind c)) (x (car-x c)) (y (car-y c)) (hx (car-hx c)) (hy (car-hy c)) (back? (eq? s o))
             (gx (cond (back? (- hx)) ((street-ew? o) w) (else 0.0))) (gy (cond (back? (- hy)) ((street-ew? o) 0.0) (else w)))
             (off (* w (lane o kind))) (room (turn-room c exit))
             (ex (if (street-ew? o) (+ x (* gx (if back? 0.0 room))) (+ (street-mid o) off)))
             (ey (if (street-ew? o) (- (street-mid o) off) (+ y (* gy (if back? 0.0 room)))))
             (k (if back? (* 1.33 (lane s kind)) (* 0.55 room))) (meters (if back? (* 3.14 (lane s kind)) (* 1.57 room))) (j (car-join c)))
        (car-bend-set! c (vector x y (+ x (* k hx)) (+ y (* k hy)) (- ex (* k gx)) (- ey (* k gy)) ex ey meters))
        (car-along-set! c 0.0)
        (if back?
            (car-next-set! c (let ((n (car-next c))) (- n (car-way c)))) ; the join it came from
            (car-next-set! c (+ (join-index j) (cdr exit))))
        (car-street-set! c o)
        (car-way-set! c (cdr exit))
        (car-at-set! c (if (street-ew? o) ex ey))
        (car-exit-set! c #f)))
    (define (follow-bend! c)
      (let* ((b (car-bend c)) (u (car-along c)) (v (- 1.0 u)) (at (lambda (i) (vector-ref b i)))
             (point (lambda (i) (+ (* v v v (at i)) (* 3.0 v v u (at (+ i 2))) (* 3.0 v u u (at (+ i 4))) (* u u u (at (+ i 6))))))
             (slope (lambda (i) (+ (* v v (- (at (+ i 2)) (at i))) (* 2.0 v u (- (at (+ i 4)) (at (+ i 2)))) (* u u (- (at (+ i 6)) (at (+ i 4)))))))
             (dx (slope 0)) (dy (slope 1)) (d (max 1e-9 (sqrt (+ (* dx dx) (* dy dy))))))
        (car-x-set! c (point 0)) (car-y-set! c (point 1)) (car-hx-set! c (/ dx d)) (car-hy-set! c (/ dy d))))

    ;; Meters of clear road ahead, up to 40. `others` are vehicles, `walkers` people on the road, and `body` how
    ;; wide the kaiju is, who stands at (x y).
    (define (clear-ahead c others walkers x y body)
      (let* ((cx (car-x c)) (cy (car-y c)) (hx (car-hx c)) (hy (car-hy c)) (front (* 0.5 (car-long c))) (side (* 0.5 (car-wide c))) (patient? (< (car-stuck c) 5.0)))
        (define (gap-to dx dy long wide so-far)
          (let ((ahead (+ (* dx hx) (* dy hy))))
            (if (and (> ahead 0.0) (< (abs (- (* dx hy) (* dy hx))) (+ side wide 0.3))) (min so-far (max 0.0 (- ahead front long))) so-far)))
        (let loop ((os others) (gap (gap-to (- x cx) (- y cy) body body 40.0)))
          (if (pair? os)
              (let* ((o (car os)) (dx (- (car-x o) cx)) (dy (- (car-y o) cy)))
                (loop (cdr os)
                      (if (or (eq? o c) (> (abs dx) 50.0) (> (abs dy) 50.0)) gap
                          (let ((same (+ (* hx (car-hx o)) (* hy (car-hy o)))) (across (abs (- (* hx (car-hy o)) (* hy (car-hx o))))))
                            ;; Two that wait for each other would wait forever.
                            (if (or patient? (> same 0.7))
                                (gap-to dx dy (* 0.5 (+ (* (abs same) (car-long o)) (* across (car-wide o)))) (* 0.5 (+ (* across (car-long o)) (* (abs same) (car-wide o)))) gap)
                                gap)))))
              (let walk ((ps walkers) (gap gap))
                (if (null? ps) gap
                    (walk (cdr ps) (if patient? (gap-to (- (person-x (car ps)) cx) (- (person-y (car ps)) cy) 0.5 0.4 gap) gap))))))))

    (define (step-car! crowd c dt)
      (car-age-set! c (+ dt (car-age c)))
      (car-panic-set! c (max 0.0 (- (car-panic c) (* fading dt))))
      (let* ((panic (car-panic c)) (afraid? (> panic afraid)) (tram? (eq? 'tram (car-kind c))) (s (car-street c)) (v (car-speed c))
             (fear-x (- (car-fx c) (car-x c))) (fear-y (- (car-fy c) (car-y c))) (ahead (+ (* fear-x (car-hx c)) (* fear-y (car-hy c)))))
        ;; It is up ahead, so turn around on the spot.
        (when (and afraid? (not tram?) (not (car-bend c)) (> ahead (* 0.5 (sqrt (+ (* fear-x fear-x) (* fear-y fear-y))))) (< v 9.0) (goes-on? s (car-next c) (- (car-way c)))
                   (> (join-left c) (+ 2.0 (lane s (car-kind c)))) (< (join-left c) (- (street-span s (car-next c) (car-way c)) 2.0)))
          (start-turn! c (cons s (- (car-way c)))))
        (let* ((exit (and (not (car-bend c)) (car-exit c))) (left (if exit (turn-left c exit) 1e9)) (gap (car-gap c))
               (j (and (not (car-bend c)) (car-join c)))
               (stop (if (and j (not (> panic 0.5)) (if (> (car-way c) 0) (join-up? j) (join-down? j)) (not (light-open? (crowd-clock crowd) (street-ew? s))))
                         (- (join-left c) (street-half (join-other j)) stop-gap (* 0.5 (car-long c)))
                         1e9))
               (stop (if (< stop (- (/ (* v v) 18.0) 0.3)) 1e9 (max 0.0 stop))) ; too late to stop
               (slow (if afraid? 7.0 4.5))
               (want (min (cond ((< (car-tall c) (car-full c)) 0.0)
                                ((and afraid? (or (> (car-roll c) 0.88) (and tram? (> ahead 0.0)))) 0.0) ; frozen at the wheel
                                (else (+ (top-speed c) (if afraid? (* 6.0 panic) 0.0))))
                          (if (car-bend c) slow 1e9)
                          (sqrt (* 10.0 (max 0.0 (- gap 1.5))))
                          (sqrt (* 10.0 stop))
                          (sqrt (+ (* slow slow) (* 8.0 (max 0.0 left))))))
               (v (max 0.0 (+ v (clamp (- want v) (* -10.0 dt) (* (if afraid? 5.0 3.0) dt))))) (v (if (and (< want 0.3) (< v 0.3)) 0.0 v)) (step (* v dt)))
          (car-speed-set! c v)
          (car-stuck-set! c (if (and (< v 0.3) (< gap 4.0)) (+ dt (car-stuck c)) (max 0.0 (- (car-stuck c) (* (if (< v 0.3) 0.0 1.0) dt)))))
          (cond ((car-bend c)
                 (car-along-set! c (+ (car-along c) (/ step (vector-ref (car-bend c) 8))))
                 (if (< (car-along c) 1.0) (follow-bend! c)
                     (begin (car-bend-set! c #f) (put-on-street! c) (choose-exit! crowd c))))
                ((and exit (<= left step)) (start-turn! c exit))
                (else
                 (car-at-set! c (+ (car-at c) (* (car-way c) step)))
                 (put-on-street! c)
                 (when (and (not exit) (< (join-left c) 0.0))
                   (car-next-set! c (+ (car-next c) (car-way c)))
                   (choose-exit! crowd c)))))))
    ;; From the join behind to the one ahead.
    (define (street-span s next way)
      (let ((js (street-junctions s)) (last (- next way))) (if (< -1 last (vector-length js)) (abs (- (join-at (vector-ref js next)) (join-at (vector-ref js last)))) 0.0)))

    ;; How deep (x y) is inside a vehicle that is `margin` bigger on every side, or less than 0 outside.
    (define (car-depth c x y margin)
      (let ((dx (- x (car-x c))) (dy (- y (car-y c))))
        (min (- (+ margin (* 0.5 (car-long c))) (abs (+ (* dx (car-hx c)) (* dy (car-hy c))))) (- (+ margin (* 0.5 (car-wide c))) (abs (- (* dx (car-hy c)) (* dy (car-hx c))))))))
    ;; The shortest way out of it from there, as a unit (east . north).
    (define (car-way-out c x y)
      (let* ((dx (- x (car-x c))) (dy (- y (car-y c))) (hx (car-hx c)) (hy (car-hy c)) (along (+ (* dx hx) (* dy hy))) (side (- (* dx hy) (* dy hx)))
             (end (if (< along 0.0) -1.0 1.0)) (flank (if (< side 0.0) -1.0 1.0)))
        (if (< (- (* 0.5 (car-long c)) (abs along)) (- (* 0.5 (car-wide c)) (abs side))) (cons (* end hx) (* end hy)) (cons (* flank hy) (* flank (- hx))))))
    (define (cars-near crowd x y reach) (keep (lambda (c) (> (car-depth c x y reach) 0.0)) (crowd-cars crowd)))
    ;; Knocks some height off. It won't drive again.
    (define (car-dent! c meters) (car-tall-set! c (max 0.0 (- (car-tall c) meters))) (car-speed-set! c 0.0))

    ;; -- Fright -------------------------------------------------------------------------------------
    (define (frighten-person! p x y amount)
      (when (> amount (person-panic p)) (person-panic-set! p (min 1.0 amount)) (person-fx-set! p x) (person-fy-set! p y)))
    (define (frighten-car! crowd c x y amount)
      (when (> amount (car-panic c))
        (let ((was (car-panic c)))
          (car-panic-set! c (min 1.0 amount)) (car-fx-set! c x) (car-fy-set! c y)
          ;; Think again about where to go, unless it is too late for that.
          (when (and (<= was afraid) (> amount afraid) (not (car-bend c)) (> (join-left c) 20.0)) (choose-exit! crowd c)))))
    ;; Something terrible happens at (x y), which everyone within `reach` meters notices.
    (define (crowd-scare! crowd x y reach)
      (let ((fear (lambda (d) (- 1.0 (* 0.6 (/ d reach))))))
        (for-each (lambda (p) (let ((d (far x y (person-x p) (person-y p)))) (when (< d reach) (frighten-person! p x y (fear d))))) (crowd-people crowd))
        (for-each (lambda (c) (let ((d (far x y (car-x c) (car-y c)))) (when (< d reach) (frighten-car! crowd c x y (fear d))))) (crowd-cars crowd))))
    ;; People catch it from those around them, a little weaker each time, so it can't go around forever. Every
    ;; frame another few have a chance to.
    (define turns 9)
    (define catch-reach 10.0)
    (define (spread! crowd dt)
      (let ((afraid-ones (keep (lambda (p) (and (> (person-panic p) 0.35) (not (memq (person-mood p) '(inside held))))) (crowd-people crowd))) (turn (modulo (+ 1 (crowd-turn crowd)) turns)))
        (define (catch! x y panic frighten!)
          (let loop ((qs afraid-ones))
            (when (pair? qs)
              (let ((q (car qs)))
                (if (and (> (* 0.8 (person-panic q)) panic) (< (abs (- x (person-x q))) catch-reach) (< (abs (- y (person-y q))) catch-reach))
                    (when (< (roll! crowd) (* 2.0 turns dt)) (frighten! (person-fx q) (person-fy q) (* 0.8 (person-panic q))))
                    (loop (cdr qs)))))))
        (crowd-turn-set! crowd turn)
        (when (pair? afraid-ones)
          (let loop ((ps (crowd-people crowd)) (i 0))
            (when (pair? ps)
              (when (= turn (modulo i turns)) (catch! (person-x (car ps)) (person-y (car ps)) (person-panic (car ps)) (lambda (x y a) (frighten-person! (car ps) x y a))))
              (loop (cdr ps) (+ i 1))))
          (let loop ((cs (crowd-cars crowd)) (i 0))
            (when (pair? cs)
              (when (= turn (modulo i turns)) (catch! (car-x (car cs)) (car-y (car cs)) (car-panic (car cs)) (lambda (x y a) (frighten-car! crowd (car cs) x y a))))
              (loop (cdr cs) (+ i 1)))))))

    ;; -- Hunters on the road ------------------------------------------------------------------------
    ;; Every street knows how many turns away from the goal it is, so finding a way for one more unit is quick.
    (define (street-along s x y) (clamp (if (street-ew? s) x y) (street-low s) (street-high s)))
    (define (street-spot s along) (if (street-ew? s) (cons along (street-mid s)) (cons (street-mid s) along)))
    (define (street-gap s x y)
      (let ((side (max 0.0 (- (abs (- (if (street-ew? s) y x) (street-mid s))) (street-half s)))) (end (- (if (street-ew? s) x y) (street-along s x y))))
        (sqrt (+ (square side) (square end)))))
    (define (nearest-street crowd x y)
      (let loop ((ss (crowd-streets crowd)) (best #f) (gap 1e30))
        (if (null? ss) best (let ((g (street-gap (car ss) x y))) (if (< g gap) (loop (cdr ss) (car ss) g) (loop (cdr ss) best gap))))))
    ;; The middle of the road nearest to (x y).
    (define (crowd-road crowd x y) (let ((s (nearest-street crowd x y))) (street-spot s (street-along s x y))))
    (define (crowd-aim! crowd x y)
      (for-each (lambda (s) (street-depth-set! s #f)) (crowd-streets crowd))
      (crowd-aim-set! crowd (cons x y))
      (let ((goal (nearest-street crowd x y)))
        (street-depth-set! goal 0)
        (let loop ((ring (list goal)) (depth 1))
          (when (pair? ring)
            (let ((next '()))
              (for-each (lambda (s)
                          (vector-for-each (lambda (j) (unless (street-depth (join-other j)) (street-depth-set! (join-other j) depth) (set! next (cons (join-other j) next)))) (street-junctions s)))
                        ring)
              (loop next (+ depth 1)))))))
    ;; Where to drive from (x y) to get to the goal: the next turn, or the end of the way.
    (define (crowd-way crowd x y)
      (define verge 6.0) ; meters beside a road that still count as on it, for those who took a corner too wide
      (define (street-within reach)
                 (let loop ((ss (crowd-streets crowd)) (best #f))
                   (cond ((null? ss) best)
                         ((and (street-depth (car ss)) (<= (street-gap (car ss) x y) reach) (or (not best) (< (street-depth (car ss)) (street-depth best)))) (loop (cdr ss) (car ss)))
                         (else (loop (cdr ss) best)))))
      (let* ((on (or (street-within 0.0) (street-within verge) (nearest-street crowd x y)))
             (from (street-along on x y)) (goal (street-along on (car (crowd-aim crowd)) (cdr (crowd-aim crowd)))) (depth (street-depth on)) (js (street-junctions on)))
        (if (or (not depth) (= depth 0) (> (street-gap on x y) verge)) (street-spot on (if (eqv? depth 0) goal from))
            (let loop ((i 0) (best #f) (meters 1e30))
              (if (= i (vector-length js))
                  ;; At the turn, on into the next street. It may only begin at this one's edge.
                  (cond ((not best) (street-spot on from))
                        ((> (abs (- (join-at best) from)) 1.0) (street-spot on (join-at best)))
                        (else (street-spot (join-other best) (street-along (join-other best) x y))))
                  (let* ((j (vector-ref js i)) (at (join-at j)) (m (+ (abs (- at from)) (abs (- goal at)))))
                    (if (and (eqv? (street-depth (join-other j)) (- depth 1)) (< m meters)) (loop (+ i 1) j m) (loop (+ i 1) best meters))))))))
    ;; Any junction within `reach` meters of (gx gy) on the streets at (x y), or the near end of a street beside them, or #f.
    ;; `roll` picks one.
    (define (crowd-wander crowd x y gx gy reach roll)
      (let ((spots (let loop ((ss (crowd-streets crowd)) (out '()))
                     (if (null? ss) out
                         (loop (cdr ss)
                               (if (> (street-gap (car ss) x y) 0.0)
                                   (let ((p (street-spot (car ss) (street-along (car ss) x y)))) (if (and (< (far (car p) (cdr p) x y) 12.0) (< (far (car p) (cdr p) gx gy) reach)) (cons p out) out))
                                   (let joins ((i 0) (out out))
                                     (if (= i (vector-length (street-junctions (car ss)))) out
                                         (let ((p (street-spot (car ss) (join-at (vector-ref (street-junctions (car ss)) i)))))
                                           (joins (+ i 1) (if (and (< (far (car p) (cdr p) gx gy) reach) (> (far (car p) (cdr p) x y) 8.0)) (cons p out) out)))))))))))
        (and (pair? spots) (list-ref spots (min (- (length spots) 1) (exact (floor (* roll (length spots)))))))))

    ;; -- Being caught -------------------------------------------------------------------------------
    (define (people-near crowd x y reach)
      (keep (lambda (p) (and (not (memq (person-mood p) '(inside held))) (< (far x y (person-x p) (person-y p)) reach))) (crowd-people crowd)))
    ;; Takes hold of everyone within reach, and returns them.
    (define (crowd-grab! crowd x y reach)
      (let ((caught (people-near crowd x y reach))) (for-each (lambda (p) (person-mood-set! p 'held) (person-wait-set! p 0.0)) caught) caught))
    (define (crowd-release! p) (person-panic-set! p 1.0) (run! p))
    (define (crowd-remove! crowd x)
      (if (person? x)
          (crowd-people-set! crowd (keep (lambda (p) (not (eq? p x))) (crowd-people crowd)))
          (crowd-cars-set! crowd (keep (lambda (c) (not (eq? c x))) (crowd-cars crowd)))))

    ;; -- Coming and going ---------------------------------------------------------------------------
    (define outfits 6)
    ;; Puts someone on the pavement nearest to (x y), if there is any.
    (define (add-person! crowd x y age)
      (let ((b (plan-block-at (crowd-plan crowd) x y)))
        (and (walkable? b)
             (let* ((o (block-box b)) (i (roll-from! crowd 1.0 (if (memq (block-kind b) '(old-town suburb park)) 1.35 2.3)))
                    (w (- x (box-x0 o))) (e (- (box-x1 o) x)) (s (- y (box-y0 o))) (n (- (box-y1 o) y)) (m (min w e s n))
                    (side (cond ((= m s) 0) ((= m e) 1) ((= m n) 2) (else 3))) (turn (if (< (roll! crowd) 0.5) 1 -1)) (corner (if (= turn 1) (modulo (+ side 1) 4) side))
                    (x (case side ((1) (- (box-x1 o) i)) ((3) (+ (box-x0 o) i)) (else (clamp x (+ (box-x0 o) i) (- (box-x1 o) i)))))
                    (y (case side ((0) (+ (box-y0 o) i)) ((2) (- (box-y1 o) i)) (else (clamp y (+ (box-y0 o) i) (- (box-y1 o) i)))))
                    (p (%make-person x y x y 'corner b corner turn i 'walk (roll-from! crowd 1.1 1.7) (roll! crowd) (exact (floor (* outfits (roll! crowd)))) (roll-from! crowd 1.55 1.9)
                                     0.0 0.0 0.0 0.0 1.0 #f 0.0 (roll-from! crowd 0.0 2.0) age)))
               (head-for-corner! p)
               (crowd-people-set! crowd (cons p (crowd-people crowd)))
               #t))))
    ;; Nearest walkable block to (x y), so someone dropped onto a road still has a pavement to head for.
    (define (nearest-walkable plan x y)
      (or (let ((b (plan-block-at plan x y))) (and (walkable? b) b))
          (let loop ((bs (plan-blocks plan)) (best #f) (gap 1e30))
            (if (null? bs) best
                (let* ((b (car bs)) (o (block-box b))
                       (cx (clamp x (box-x0 o) (box-x1 o))) (cy (clamp y (box-y0 o) (box-y1 o)))
                       (d (far x y cx cy)))
                  (if (and (walkable? b) (< d gap)) (loop (cdr bs) b d) (loop (cdr bs) best gap)))))))
    (define (in-building? crowd b x y)
      (let loop ((ls (if b (block-lots b) '())))
        (and (pair? ls)
             (let ((box (lot-box (car ls))))
               (or (and (eq? 'building (lot-kind (car ls)))
                        ((crowd-standing? crowd) (car ls))
                        (<= (- (box-x0 box) 0.3) x (+ (box-x1 box) 0.3))
                        (<= (- (box-y0 box) 0.3) y (+ (box-y1 box) 0.3)))
                   (loop (cdr ls)))))))
    ;; Drops `count` people in a cluster within `spread` meters of (x y), right on the street or pavement.
    (define (crowd-drop! crowd x y spread count)
      (define plan (crowd-plan crowd))
      (let loop ((n 0) (tries 0))
        (when (and (< n count) (< tries (* 8 count)))
          (let* ((a (roll-from! crowd 0.0 6.2832))
                 (r (* spread (sqrt (roll! crowd))))
                 (px (+ x (* r (cos a))))
                 (py (+ y (* r (sin a))))
                 (on-block (plan-block-at plan px py))
                 (b (nearest-walkable plan px py)))
            (if (or (not b) (in-building? crowd on-block px py))
                (loop n (+ tries 1))
                (let* ((o (block-box b))
                       (i (roll-from! crowd 1.0 1.8))
                       (tx (clamp px (+ (box-x0 o) i) (- (box-x1 o) i)))
                       (ty (clamp py (+ (box-y0 o) i) (- (box-y1 o) i)))
                       (w (- tx (box-x0 o))) (e (- (box-x1 o) tx)) (s (- ty (box-y0 o))) (no (- (box-y1 o) ty))
                       (m (min w e s no))
                       (side (cond ((= m s) 0) ((= m e) 1) ((= m no) 2) (else 3)))
                       (sx (case side ((1) (- (box-x1 o) i)) ((3) (+ (box-x0 o) i)) (else tx)))
                       (sy (case side ((0) (+ (box-y0 o) i)) ((2) (- (box-y1 o) i)) (else ty)))
                       (turn (if (< (roll! crowd) 0.5) 1 -1))
                       (corner (if (= turn 1) (modulo (+ side 1) 4) side))
                       (ha (roll-from! crowd 0.0 6.2832))
                       (p (%make-person px py sx sy 'pavement b corner turn i 'walk
                                        (roll-from! crowd 1.1 1.7) (roll! crowd)
                                        (exact (floor (* outfits (roll! crowd))))
                                        (roll-from! crowd 1.55 1.9)
                                        0.0 0.0 0.0 (cos ha) (sin ha) (not on-block) 0.0
                                        (roll-from! crowd 0.0 2.0) 1.0)))
                  (when (and (< (abs (- px sx)) 0.05) (< (abs (- py sy)) 0.05))
                    (head-for-corner! p))
                  (crowd-people-set! crowd (cons p (crowd-people crowd)))
                  (loop (+ n 1) (+ tries 1))))))))
    ;; Puts a vehicle on `street`, `at` meters along, if there is room.
    (define (add-car! crowd street at age)
      (let* ((js (street-junctions street)) (n (vector-length js)) (way (if (< (roll! crowd) 0.5) 1 -1)) (r (roll! crowd)) (half (street-half street))
             (m (vector-ref models (cond ((and (>= half 10.0) (< r 0.14)) 3) ((and (>= half 5.5) (< r 0.28)) 2) ((< 0.28 r 0.42) 1) (else 0)))) (long (vector-ref m 1))
             (next (let loop ((k 0)) (cond ((= k n) #f) ((< at (join-at (vector-ref js k))) (if (> way 0) k (- k 1))) (else (loop (+ k 1)))))))
        (and next (< -1 next n) (< -1 (- next way) n)
             (let clear? ((k 0)) (or (= k n) (and (> (abs (- at (join-at (vector-ref js k)))) (+ 1.0 (* 0.5 long) (street-half (join-other (vector-ref js k))))) (clear? (+ k 1)))))
             (let* ((full (vector-ref m 3)) (c (%make-car (vector-ref m 0) long (vector-ref m 2) full full (exact (floor (* 7 (roll! crowd)))) (roll! crowd) street way next at 6.0 #f #f 0.0 0.0 0.0 1.0 0.0 0.0 0.0 0.0 40.0 0.0 age)))
               (put-on-street! c)
               (and (null? (cars-near crowd (car-x c) (car-y c) (+ 2.0 (* 0.5 long))))
                    (begin (choose-exit! crowd c) (crowd-cars-set! crowd (cons c (crowd-cars crowd))) #t))))))
    (define (crowd-out crowd) (length (keep (lambda (p) (not (memq (person-mood p) '(inside held)))) (crowd-people crowd))))

    ;; The streets within reach. Wide ones count three times, being busier.
    (define (find-streets! crowd x y reach)
      (crowd-near-x-set! crowd x) (crowd-near-y-set! crowd y) (crowd-near-reach-set! crowd reach)
      (crowd-near-set! crowd
        (list->vector
         (let loop ((ss (crowd-streets crowd)) (out '()))
           (if (null? ss) out
               (let* ((s (car ss)) (js (street-junctions s)) (n (vector-length js)) (across (if (street-ew? s) y x)) (along (if (street-ew? s) x y)))
                 (loop (cdr ss)
                       (if (and (> n 1) (< (abs (- across (street-mid s))) reach) (> (+ along reach) (join-at (vector-ref js 0))) (< (- along reach) (join-at (vector-ref js (- n 1)))))
                           (if (>= (street-half s) 10.0) (cons s (cons s (cons s out))) (cons s out))
                           out))))))))
    ;; Tries once to add one of them, from `near` to `reach` meters away.
    (define (try-person! crowd x y near reach seen? age)
      (let* ((a (roll-from! crowd 0.0 6.2832)) (r (sqrt (roll-from! crowd (square near) (square reach)))) (px (+ x (* r (cos a)))) (py (+ y (* r (sin a)))))
        (when (or (> r (* 0.75 reach)) (not (seen? px py))) (add-person! crowd px py age))))
    (define (try-car! crowd x y near reach seen? age)
      (when (> (vector-length (crowd-near crowd)) 0)
        (let* ((s (pick! crowd (crowd-near crowd))) (ew? (street-ew? s)) (at (+ (if ew? x y) (roll-from! crowd (- reach) reach))) (cx (if ew? at (street-mid s))) (cy (if ew? (street-mid s) at)) (d (far x y cx cy)))
          (when (and (< near d reach) (or (> d (* 0.75 reach)) (not (seen? cx cy)))) (add-car! crowd s at age)))))

    ;; Fills the streets around (x y) at once, for the first frame there. Later ones arrive a few a frame.
    (define (crowd-fill! crowd x y reach people cars)
      (find-streets! crowd x y reach)
      (crowd-people-set! crowd '())
      (crowd-cars-set! crowd '())
      (let ((nobody (lambda (x y) #f)))
        (do ((i 0 (+ i 1))) ((or (>= (length (crowd-people crowd)) people) (= i (* 20 people)))) (try-person! crowd x y 4.0 reach nobody 1.0))
        (do ((i 0 (+ i 1))) ((or (>= (length (crowd-cars crowd)) cars) (= i (* 40 cars)))) (try-car! crowd x y 8.0 reach nobody 1.0))))
    (define tries 6)
    (define (replace! crowd x y reach people cars seen?)
      (let ((near? (lambda (ax ay) (< (far x y ax ay) (* too-far reach)))))
        (crowd-people-set! crowd (keep (lambda (p) (near? (person-x p) (person-y p))) (crowd-people crowd)))
        (crowd-cars-set! crowd (keep (lambda (c) (near? (car-x c) (car-y c))) (crowd-cars crowd))))
      (when (or (> (far x y (crowd-near-x crowd) (crowd-near-y crowd)) (* 0.1 reach)) (> (abs (- reach (crowd-near-reach crowd))) (* 0.1 reach))) (find-streets! crowd x y reach))
      (when (< (length (crowd-people crowd)) (* 2 people)) ; however many are indoors
        (let ((short (- people (crowd-out crowd)))) (do ((i 0 (+ i 1))) ((or (<= short 0) (= i tries))) (try-person! crowd x y (* 0.3 reach) reach seen? 0.0))))
      (let ((short (- cars (length (crowd-cars crowd))))) (do ((i 0 (+ i 1))) ((or (<= short 0) (= i tries))) (try-car! crowd x y (* 0.3 reach) reach seen? 0.0))))

    ;; One frame with a kaiju `body` meters across at (x y), which frightens whoever is within `menace` meters.
    ;; Keeps at least `people` and `cars` within `reach` where there is room, adding them where `seen?` is false
    ;; of a spot, or far away.
    (define (crowd-step! crowd dt x y reach menace body people cars seen?)
      (crowd-clock-set! crowd (+ dt (crowd-clock crowd)))
      (replace! crowd x y reach people cars seen?)
      (when (> menace 0.0) (crowd-scare! crowd x y menace))
      (spread! crowd dt)
      (for-each (lambda (p) (step-person! crowd p dt)) (crowd-people crowd))
      (let ((walkers (keep person-on-road? (crowd-people crowd)))) 
        ;; Looking ahead takes the longest, so drivers do it every third frame.
        (let loop ((cs (crowd-cars crowd)) (i (crowd-turn crowd)))
          (when (pair? cs)
            (when (= 0 (modulo i 3)) (car-gap-set! (car cs) (clear-ahead (car cs) (crowd-cars crowd) walkers x y body)))
            (step-car! crowd (car cs) dt)
            (loop (cdr cs) (+ i 1))))))))
