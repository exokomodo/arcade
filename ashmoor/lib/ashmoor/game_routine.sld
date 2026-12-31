;; The daily round of everyone but guards, for (ashmoor game): work, an evening's wander, and sleep.
;; Where someone should be follows from the hour alone, so nothing about it is saved. Those the
;; player can see walk there; the rest are simply there.
(define-library (ashmoor game_routine)
  (export update-routines! person-asleep? person-task)
  (import (scheme base) (scheme inexact) (ashmoor creature) (ashmoor people) (ashmoor place) (ashmoor raycast) (ashmoor world)
          (ashmoor game_body) (ashmoor game_crypt) (ashmoor game_state))
  (begin
    (define stroll-speed 1.2) ; tiles per second
    (define wander-tiles 4)   ; from home, each way
    (define elbow-room 0.6)   ; tiles kept from the player

    ;; Plans last a quarter of an hour, so all of them are made for the start of one.
    (define (slot-of hours) (exact (floor (* 4 hours))))

    ;; A number that sets people apart, so that a village does not move as one.
    (define (quirk id)
      (let ((home (person-home id)))
        (+ (* 7 (exact (floor (cadr home)))) (* 13 (exact (floor (list-ref home 2)))))))

    ;; What someone does at this hour: sleep, work, or roam. Those with something to sell or teach
    ;; are at it for as long as shops are open.
    (define (person-task id hours)
      (let* ((slot (modulo (slot-of hours) 96)) (h (/ slot 4)) (late (/ (modulo (quirk id) 3) 4)))
        (cond ((or (>= h (+ 22 late)) (< h (+ 21/4 late))) 'sleep)
              ((< h (if (and (null? (person-services id)) (null? (person-lessons id))) (+ 14 late) 20)) 'work)
              (else 'roam))))

    ;; Where someone should be, as (location x y angle).
    ;; ponytail: those without a house sleep at their post; give them beds as houses are built
    (define (person-spot g id hours)
      (case (person-task id hours)
        ((sleep) (or (person-bed id) (person-home id)))
        ((work) (person-home id))
        (else (wander-spot g id (quotient (slot-of hours) 2)))))

    ;; A tile in plain view of home, another each half hour.
    (define (wander-spot g id half-hour)
      (let* ((home (person-home id)) (level (assoc (car home) (%levels g)))
             (w (and level (level-world (cdr level))))
             (hx (cadr home)) (hy (list-ref home 2)) (across (+ 1 (* 2 wander-tiles))))
        (let loop ((try 0))
          (if (or (not w) (= try 8))
              home
              (let* ((n (modulo (+ (* 7919 (quirk id)) (* 104729 half-hour) (* 1299709 try)) (* across across)))
                     (x (+ (floor hx) 0.5 (- (modulo n across) wander-tiles)))
                     (y (+ (floor hy) 0.5 (- (quotient n across) wander-tiles))))
                (if (and (walkable? w x y) (line-of-sight? w hx hy x y))
                    (list (car home) x y (atan (- y hy) (- x hx)))
                    (loop (+ try 1))))))))

    (define (walkable? w x y)
      (and (not (solid? w x y)) (not (= (tile-at w x y) tile:lava))))

    ;; Whether nothing keeps someone from their round.
    (define (at-leisure? p)
      (let ((b (person-body p)))
        (and (person-alive? p) (not (person-hostile? p)) (not (person-guard? (person-id p))) (not (person-stays? (person-id p)))
             (not (creature-staggered? b)) (not (creature-down? b)))))

    (define (away p x y)
      (let ((b (person-body p))) (sqrt (+ (square (- (creature-x b) x)) (square (- (creature-y b) y))))))
    (define (at? p spot)
      (and (equal? (person-location p) (car spot)) (< (away p (cadr spot) (list-ref spot 2)) 0.3)))

    ;; Whether someone lies asleep. They are up at once if attacked.
    (define (person-asleep? g p)
      (and (at-leisure? p)
           (eq? (person-task (person-id p) (game-hours g)) 'sleep)
           (at? p (person-spot g (person-id p) (game-hours g)))))

    ;; Moves everyone along. Call each frame, before settle-creatures!.
    (define (update-routines! g radius dt)
      (let* ((hours (game-hours g)) (here (game-location g)) (last (%routine-at g))
             ;; The player has slept, been away, or gone through a door: nobody saw anyone walk.
             (unseen? (or (not last) (not (equal? here (vector-ref last 0))) (> (abs (- hours (vector-ref last 1))) 0.1)))
             (near? (lambda (p) (and (equal? (person-location p) here) (< (away p (game-px g) (game-py g)) radius)))))
        (when (or unseen? (not (= (slot-of hours) (slot-of (vector-ref last 1)))))
          (for-each
            (lambda (p)
              (when (and (at-leisure? p) (or unseen? (not (near? p))))
                (let ((spot (person-spot g (person-id p) hours)))
                  (unless (at? p spot)
                    (let ((door (and (not unseen?) (equal? (car spot) here) (way here (person-location p)))))
                      (if door
                          (put! g p (list here (entrance-x door) (entrance-y door) (entrance-angle door)))
                          (put! g p spot)))))))
            (game-everyone g)))
        (%routine-at-set! g (vector here hours))
        (for-each (lambda (p) (when (and (at-leisure? p) (near? p)) (stroll! g p dt)))
                  (near-people g radius))))

    (define (put! g p spot)
      (person-plan-set! p #f)
      (person-go! p (car spot) (cadr spot) (list-ref spot 2) (list-ref spot 3))
      (forget-places! g))

    ;; The end here of the door or stairs that lead there, or some of the way, or #f.
    (define (way here there)
      (let* ((house (find-place (car (if (> (cdr there) 0) there here))))
             (ends (apply append
                          (map (lambda (w)
                                 (let ((out (passage-outer w)) (in (passage-inner w)))
                                   (cond ((equal? (entrance-location out) here) (list (cons out (entrance-location in))))
                                         ((equal? (entrance-location in) here) (list (cons in (entrance-location out))))
                                         (else '()))))
                               (place-passages house))))
             (straight (filter (lambda (e) (equal? (cdr e) there)) ends)))
        (cond ((pair? straight) (car (car straight)))
              ((pair? ends) (car (car ends)))
              (else #f))))

    ;; Someone's plan is #(slot spot route), where the route is the points still to walk through,
    ;; the last of them the spot itself or a door on the way to it, or #f if there is no way.
    (define (plan! g p)
      (let* ((slot (slot-of (game-hours g))) (old (person-plan p)))
        (if (and old (= (vector-ref old 0) slot))
            old
            (let* ((spot (person-spot g (person-id p) (game-hours g))) (here (person-location p))
                   (door (and (not (equal? (car spot) here)) (way here (car spot))))
                   (plan (vector slot spot
                                 (cond (door (route g p (entrance-x door) (entrance-y door)))
                                       ((not (equal? (car spot) here)) #f)
                                       ((at? p spot) '())
                                       (else (route g p (cadr spot) (list-ref spot 2)))))))
              (person-plan-set! p plan)
              plan))))

    (define (stroll! g p dt)
      (let* ((plan (plan! g p)) (spot (vector-ref plan 1)) (b (person-body p)))
        (let walk ((left (* stroll-speed (pace-mult g b) dt)))
          (let ((points (vector-ref plan 2)))
            (cond
              ((not points))
              ((pair? points)
               (let* ((dx (- (car (car points)) (creature-x b))) (dy (- (cdr (car points)) (creature-y b)))
                      (d (sqrt (+ (* dx dx) (* dy dy)))) (step (min left d)))
                 (cond
                   ((< d 0.001) (next! p plan spot) (walk left))
                   ((<= left 0))
                   ((in-the-way? g b dx dy))
                   (else
                    (person-face! p (atan dy dx))
                    (if (creature-walk! b (game-world g) (* step (/ dx d)) (* step (/ dy d)))
                        (when (= step d) (next! p plan spot) (walk (- left d)))
                        (vector-set! plan 2 #f))))))
              ((not (equal? (person-location p) (car spot))) (put! g p spot))))))) ; out of sight, behind the door

    ;; Past one point of the route. At the end, one turns to one's work, or lies down.
    (define (next! p plan spot)
      (vector-set! plan 2 (cdr (vector-ref plan 2)))
      (when (and (null? (vector-ref plan 2)) (at? p spot)) (person-face! p (list-ref spot 3))))

    (define (in-the-way? g b dx dy)
      (let ((px (- (game-px g) (creature-x b))) (py (- (game-py g) (creature-y b))))
        (and (< (+ (* px px) (* py py)) (square elbow-room)) (> (+ (* px dx) (* py dy)) 0))))

    ;; The shortest way on foot to (x, y), from tile to tile, as points, or #f.
    ;; ponytail: looks no farther than reach tiles off, which is more than any house is from work
    (define reach 40)
    (define (route g p x y)
      (let* ((w (game-world g)) (b (person-body p))
             (cell (lambda (v) (exact (floor v))))
             (fx (cell (creature-x b))) (fy (cell (creature-y b))) (tx (cell x)) (ty (cell y))
             (size (+ 1 (* 2 reach))) (left (- fx reach)) (top (- fy reach))
             (index (lambda (cx cy) (+ (- cx left) (* size (- cy top)))))
             (from (make-vector (* size size) #f))) ; the tile each was reached from
        (define (trace cx cy points)
          (let ((back (vector-ref from (index cx cy))))
            (if (pair? back)
                (trace (car back) (cdr back) (cons (cons (+ cx 0.5) (+ cy 0.5)) points))
                points)))
        (vector-set! from (index fx fy) #t)
        (let search ((edge (list (cons fx fy))))
          (cond
            ((reached from (- tx left) (- ty top) size)
             (append (trace tx ty '()) (list (cons x y))))
            ((null? edge) #f)
            (else
             (let grow ((edge edge) (next '()))
               (if (null? edge)
                   (search next)
                   (let ((c (car edge)))
                     (let step ((ds '((1 . 0) (-1 . 0) (0 . 1) (0 . -1))) (next next))
                       (if (null? ds)
                           (grow (cdr edge) next)
                           (let ((nx (+ (car c) (car (car ds)))) (ny (+ (cdr c) (cdr (car ds)))))
                             (if (and (< (abs (- nx fx)) reach) (< (abs (- ny fy)) reach)
                                      (not (vector-ref from (index nx ny)))
                                      (walkable? w (+ nx 0.5) (+ ny 0.5)))
                                 (begin
                                   (vector-set! from (index nx ny) c)
                                   (step (cdr ds) (cons (cons nx ny) next)))
                                 (step (cdr ds) next)))))))))))))

    ;; What a tile of the search was reached from, or #f if it was not or is too far.
    (define (reached from cx cy size)
      (and (< -1 cx size) (< -1 cy size) (vector-ref from (+ cx (* size cy)))))))
