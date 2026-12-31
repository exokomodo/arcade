;; The vast horrors that live between the worlds: the rules of six fights that are nothing like one another. Points are
;; #(x y z) in meters, as in (kaiju space). A horror keeps a `unit`, the height of the kaiju it came for, and its lengths
;; are counted in that. Two of them are first met while their unit is many times the kaiju's height.
;;
;; `horror-step!` and `horror-strike!` leave what happened to the kaiju in `horror-news!`, oldest first:
;;   (hit damage way)                       a blow that lands, and the unit vector it knocks toward
;;   (burn dps)                             harm that lasts as long as this step
;;   (pull acceleration)                    in meters a second, each second
;;   (rock point velocity owner radius hurt)  something for (kaiju space) to carry on with
;;   (phase n)  (learned)  (again)          a new phase, the Likeness has your shape, something torn off is back
(define-library (kaiju horror)
  (export horror-kinds horror-phases horror-name horror-place? horror-giant? horror-first-phase horror-unit horror-berth horror-due
          make-horror horror? horror-kind horror-at horror-velocity horror-unit-of horror-seed horror-age horror-phase horror-mood horror-look horror-parts
          horror-phase-name horror-hint horror-health horror-fade horror-gone? horror-radius
          part-at part-radius part-state part-time standing?
          horror-step! horror-news! horror-strike! horror-notice! horror-feed! horror-edible? horror-dismiss!
          horror-block horror-shell horror-mouths horror-beat horror-stare horror-shut?
          sway wobble horror->list list->horror horror-list?)
  (import (scheme base) (scheme inexact) (kaiju sphere) (only (kaiju math_util) hash clamp))
  (begin
    ;; -- What there is ------------------------------------------------------------------------------
    (define horror-kinds '(passerby attention hush-reef moonlimb likeness inner-room))
    (define horror-phases 3)
    (define (horror-name kind)
      (case kind
        ((passerby) "THE PASSERBY") ((attention) "THE ATTENTION") ((hush-reef) "THE HUSH REEF")
        ((moonlimb) "THE MOONLIMBED") ((likeness) "THE LIKENESS") (else "THE INNER ROOM")))
    (define (horror-place? kind) (and (memq kind '(hush-reef inner-room)) #t)) ; somewhere to be, before it is an enemy
    (define (horror-giant? kind) (and (memq kind '(passerby attention)) #t))   ; first met far too large to fight
    (define grown 12.5e6)       ; how tall a kaiju has to be to fight those
    (define giant-heights 30.0) ; and how many times its height their unit is until then
    (define (horror-first-phase kind height) (if (and (horror-giant? kind) (>= height grown)) 2 1))
    (define (horror-unit kind phase height) (if (and (horror-giant? kind) (= phase 1)) (* giant-heights height) height))
    ;; How far away it begins, in units.
    (define (horror-berth kind phase)
      (cond ((not (horror-giant? kind)) (if (eq? kind 'likeness) 14.0 24.0)) ((> phase 1) 16.0) (else 3.0)))

    ;; Which one comes on the `n`th stretch of a trip, or #f. From Ember on, each early one comes once, as soon as the
    ;; kaiju is tall enough. In the last stage they take every other stretch, first those that haven't been eaten.
    (define early '((passerby . 12.5e3) (attention . 125e3) (hush-reef . 1.25e6)))
    (define (without xs ys) (cond ((null? xs) '()) ((memq (car xs) ys) (without (cdr xs) ys)) (else (cons (car xs) (without (cdr xs) ys)))))
    (define (horror-due seed n height seen eaten)
      (cond ((< height grown)
             (let loop ((es early))
               (cond ((or (null? es) (< height (cdar es))) #f) ((memq (caar es) seen) (loop (cdr es))) (else (caar es)))))
            ((even? n) #f)
            (else (let* ((left (without horror-kinds eaten)) (left (if (null? left) horror-kinds left)))
                    (list-ref left (modulo (+ (abs (exact (round seed))) (quotient n 2)) (length left)))))))

    ;; -- Motion that never repeats --------------------------------------------------------------------
    ;; Sines whose periods share no common multiple, so together they never come back to where they were. From -1 to 1.
    (define (wobble seed i t)
      (let ((from (* 6.283 (hash (abs seed) 401 i))) (pace (+ 0.8 (* 0.4 (hash (abs seed) 402 i)))))
        (/ (+ (sin (+ from (* pace t))) (sin (+ (* 2.0 from) (* pace 1.4142135 0.7 t))) (sin (+ (* 3.0 from) (* pace 1.7320508 1.1 t)))) 3.0)))
    (define (sway seed i t) (vector (wobble seed (* 3 i) t) (wobble seed (+ 1 (* 3 i)) t) (wobble seed (+ 2 (* 3 i)) t)))

    ;; -- One horror -----------------------------------------------------------------------------------
    (define-record-type <horror>
      (%make-horror kind at velocity unit seed age phase mood hp look wait act spare parts news)
      horror?
      (kind horror-kind)
      (at horror-at horror-at-set!)
      (velocity horror-velocity horror-velocity-set!)
      (unit horror-unit-of)
      (seed horror-seed)
      (age horror-age horror-age-set!)
      (phase horror-phase horror-phase-set!)
      (mood horror-mood horror-mood-set!) ; here, leaving, or dead
      (hp horror-hp horror-hp-set!)       ; of those that have one life, and not one for each part
      (look horror-look horror-look-set!) ; the way it faces
      (wait horror-wait horror-wait-set!) ; seconds until it does the next thing, or until it is gone
      (act horror-act horror-act-set!)    ; seconds it has kept the kaiju in its sight, or since the last heartbeat
      (spare horror-spare horror-spare-set!) ; seconds until another piece wakes, or until it gives back a blow, or -1
      (parts horror-parts)
      (news horror-news horror-news-set!))
    ;; asleep, awake, wind (about to strike), lunge, and back are standing. loose is torn off, and gone is eaten.
    (define-record-type <part>
      (%make-part at velocity radius hp state time)
      part?
      (at part-at part-at-set!) (velocity part-velocity part-velocity-set!) (radius part-radius) (hp part-hp part-hp-set!)
      (state part-state part-state-set!) (time part-time part-time-set!))
    (define nowhere #(0.0 0.0 0.0))
    (define (minus a b) (add a (scale b -1.0)))
    (define (far v) (sqrt (dot v v)))
    (define (direction v) (let ((n (far v))) (if (> n 1e-9) (scale v (/ 1.0 n)) #(0.0 1.0 0.0))))
    (define (at-most v limit) (let ((n (far v))) (if (> n limit) (scale v (/ limit n)) v)))
    (define (ease from to rate dt) (add from (scale (minus to from) (- 1.0 (exp (- (* rate dt)))))))
    (define (aside way) (direction (cross way (if (< (abs (vector-ref way 1)) 0.9) #(0.0 1.0 0.0) #(1.0 0.0 0.0)))))
    (define (turned from to angle) ; `from`, turned toward `to` by at most `angle`
      (let ((c (dot from to)))
        (if (>= c (cos angle)) to
            (let* ((over (minus to (scale from c))) (side (if (> (far over) 1e-6) (direction over) (aside from))))
              (direction (add (scale from (cos angle)) (scale side (sin angle))))))))
    (define (news! h . xs) (horror-news-set! h (cons xs (horror-news h))))
    (define (horror-news! h) (let ((news (reverse (horror-news h)))) (horror-news-set! h '()) news))
    (define (part h i) (vector-ref (horror-parts h) i))
    (define (each-part h f) (let ((ps (horror-parts h))) (do ((i 0 (+ i 1))) ((= i (vector-length ps))) (f i (vector-ref ps i)))))
    (define (standing? p) (and (memq (part-state p) '(asleep awake wind lunge back)) #t))
    (define (acting? p) (and (memq (part-state p) '(wind lunge back)) #t))
    (define (count-parts h ok?) (let ((n 0)) (each-part h (lambda (i p) (when (ok? p) (set! n (+ n 1))))) n))
    (define (set-state! p state) (part-state-set! p state) (part-time-set! p 0.0))
    (define (loose! p velocity) (set-state! p 'loose) (part-hp-set! p 0.0) (part-velocity-set! p velocity))

    (define (scattered i n) ; points spread evenly over a ball
      (let* ((z (- 1.0 (/ (+ (* 2.0 i) 1.0) n))) (a (* 2.399963 i)) (flat (sqrt (- 1.0 (* z z))))) (vector (* flat (cos a)) z (* flat (sin a)))))
    (define rings 8)          ; of the Passerby, behind its head
    (define ring-gap 1.25)
    (define pieces 7)         ; of the reef
    (define reef-radius 7.0)
    (define moons 6)
    (define clumps 6)         ; that the Likeness can scatter at once
    (define cords 4)
    (define cord-ways (map direction '(#(1.0 1.0 1.0) #(-1.0 -1.0 1.0) #(-1.0 1.0 -1.0) #(1.0 -1.0 -1.0))))
    (define shell-radius 7.5)
    (define shell-end 1.8)
    (define fall-seconds 14.0)

    (define (one-life kind) (case kind ((attention) 480.0) ((moonlimb) 380.0) ((likeness) 600.0) (else 0.0)))
    (define (part-life kind i)
      (case kind ((passerby) (if (= i 0) 200.0 70.0)) ((hush-reef) 90.0) ((moonlimb) (if (= i 0) 0.0 55.0)) ((inner-room) (if (= i 0) 0.0 110.0)) (else 0.0)))

    ;; `ahead` is a unit vector: the way the Passerby goes, and what the others face at first. A later `phase` has already lost
    ;; what it takes to get there.
    (define (make-horror kind at unit seed phase ahead)
      (define (make i spot radius state) (%make-part spot nowhere radius (part-life kind i) state 0.0))
      (define (some n f) (let ((ps (make-vector n #f))) (do ((i 0 (+ i 1))) ((= i n) ps) (vector-set! ps i (f i)))))
      (define (out way units) (add at (scale way (* units unit))))
      (define h
        (%make-horror kind at nowhere unit seed 0.0 phase 'here (one-life kind) ahead 3.0 0.0 (if (eq? kind 'likeness) -1.0 9.0)
          (case kind
            ((passerby) (some (+ rings 1) (lambda (i) (make i (out ahead (* (- ring-gap) i)) (if (= i 0) 0.95 (- 0.85 (* 0.045 i))) 'awake))))
            ((attention) (vector (make 0 at 1.6 'awake)))
            ((hush-reef) (some pieces (lambda (i) (make i (out (scattered i pieces) reef-radius) (+ 1.1 (* 0.1 (modulo i 4))) 'asleep))))
            ((moonlimb) (some (+ moons 1) (lambda (i) (make i at (if (= i 0) 1.15 0.48) 'awake))))
            ((likeness) (some (+ clumps 2) (lambda (i) (make i at (if (< i 2) 0.75 0.35) (if (= i 0) 'awake 'gone)))))
            (else (some (+ cords 1) (lambda (i) (make i (if (= i 0) at (out (list-ref cord-ways (- i 1)) 3.6)) (if (= i 0) 0.9 0.7) 'awake)))))
          '()))
      (define (lose! from n) (do ((i from (+ i 1))) ((= i (+ from n))) (part-hp-set! (part h i) 0.0) (set-state! (part h i) 'gone)))
      (when (eq? kind 'moonlimb) (each-part h (lambda (i p) (when (> i 0) (part-at-set! p (moon-spot h i))))))
      (when (> phase 1)
        (case kind
          ((passerby) (when (= phase 3) (lose! 4 (- rings 3))))
          ((attention) (when (= phase 3) (horror-hp-set! h 240.0)))
          ((hush-reef) (when (= phase 3) (lose! 0 4)) (each-part h (lambda (i p) (when (and (standing? p) (or (= phase 3) (< i 3))) (set-state! p 'awake)))))
          ((moonlimb) (lose! 1 (if (= phase 3) moons 2)))
          ((likeness) (when (= phase 3) (horror-hp-set! h 270.0) (split! h)))
          (else (when (= phase 3) (lose! 1 cords)))))
      h)
    (define (split! h) (part-at-set! (part h 1) (add (part-at (part h 0)) (scale (aside (horror-look h)) (* 2.0 (horror-unit-of h))))) (set-state! (part h 1) 'awake))

    ;; For snapshots.
    (define fields (list horror-kind horror-at horror-velocity horror-unit-of horror-seed horror-age horror-phase horror-mood horror-hp horror-look horror-wait horror-act horror-spare))
    (define (horror->list h)
      (append (map (lambda (field) (field h)) fields)
              (list (map (lambda (p) (list (part-at p) (part-velocity p) (part-radius p) (part-hp p) (part-state p) (part-time p))) (vector->list (horror-parts h))))))
    (define (list->horror xs)
      (let ((n (length fields)))
        (apply %make-horror (append (take xs n) (list (list->vector (map (lambda (p) (apply %make-part p)) (list-ref xs n))) '())))))
    (define (take xs n) (if (= n 0) '() (cons (car xs) (take (cdr xs) (- n 1)))))
    ;; Is this what `horror->list` could have made?
    (define (horror-list? x)
      (define (number? n) (and (real? n) (finite? n)))
      (define (point? v) (and (vector? v) (= 3 (vector-length v)) (number? (vector-ref v 0)) (number? (vector-ref v 1)) (number? (vector-ref v 2))))
      (define (fits? oks xs) (or (null? oks) (and ((car oks) (car xs)) (fits? (cdr oks) (cdr xs)))))
      (define (row? . oks) (lambda (xs) (and (list? xs) (= (length xs) (length oks)) (fits? oks xs))))
      (define (some-of . ids) (lambda (id) (memq id ids)))
      (define (positive? n) (and (number? n) (> n 0.0)))
      (define part-row? (row? point? point? positive? number? (some-of 'asleep 'awake 'wind 'lunge 'back 'loose 'gone) number?))
      (define (all? ok? xs) (or (null? xs) (and (ok? (car xs)) (all? ok? (cdr xs)))))
      (and ((row? (lambda (k) (memq k horror-kinds)) point? point? positive? exact-integer? number? (lambda (n) (memv n '(1 2 3))) (some-of 'here 'leaving 'dead)
                  number? (lambda (v) (and (point? v) (< (abs (- 1.0 (dot v v))) 1e-3))) number? number? number? (lambda (ps) (and (list? ps) (all? part-row? ps)))) x)
           (= (length (list-ref x 13)) (part-count (car x)))))
    (define (part-count kind)
      (case kind ((passerby) (+ rings 1)) ((attention) 1) ((hush-reef) pieces) ((moonlimb) (+ moons 1)) ((likeness) (+ clumps 2)) (else (+ cords 1))))

    ;; -- What to tell the player ------------------------------------------------------------------------
    (define (horror-phase-name h)
      (list-ref (case (horror-kind h)
                  ((passerby) '("GOING BY" "FOLLOWING" "ON ITS OWN TAIL"))
                  ((attention) '("ELSEWHERE" "TURNING" "FIXED ON YOU"))
                  ((hush-reef) '("ASLEEP" "STIRRING" "ALL TOGETHER"))
                  ((moonlimb) '("GATHERED" "REACHING" "BARE"))
                  ((likeness) '("LEARNING" "YOUR SHAPE" "MORE OF YOU"))
                  (else '("OPEN" "CLOSING" "FALLING IN")))
                (- (horror-phase h) 1)))
    (define (horror-hint h)
      (list-ref (case (horror-kind h)
                  ((passerby) '("It is far too large to notice you. Let it go by." "Tear it off from the tail, or cut it short with a thrown rock." "Its head is soft once the rest is gone."))
                  ((attention) '("It is far too large, and it is turning to look. Swim out of its sight." "Outswim its gaze, and throw rocks at its back." "It hardly blinks now. When it does, hit it."))
                  ((hush-reef) '("Gold grows on it. Nothing here moves." "Eat what falls off before it gets up again." "The last of them come at you as one."))
                  ((moonlimb) '("Knock a moon loose, then throw it at the middle." "Its moons are its limbs. Take them away." "It has nothing left to hide behind."))
                  ((likeness) '("It is watching how you move." "It gives back every blow. It is solid only when it strikes." "One of them is you."))
                  (else '("There is something in the middle, held by four cords." "Tear the cords. Roll through its heartbeats." "Get out through an open mouth!")))
                (- (horror-phase h) 1)))
    ;; What is left of it, from 0 to 1.
    (define (horror-health h)
      (let ((kind (horror-kind h)))
        (cond ((eq? 'dead (horror-mood h)) 0.0)
              ((> (one-life kind) 0.0) (/ (horror-hp h) (one-life kind)))
              (else (let ((left 0.0) (all 0.0))
                      (each-part h (lambda (i p) (set! all (+ all (part-life kind i))) (when (standing? p) (set! left (+ left (part-hp p))))))
                      (/ left all))))))
    ;; When it gives up, it fades out of sight.
    (define leave-seconds 6.0)
    (define (horror-fade h) (if (eq? 'leaving (horror-mood h)) (clamp (/ (horror-wait h) leave-seconds) 0.0 1.0) 1.0))
    (define (horror-gone? h) (and (eq? 'leaving (horror-mood h)) (<= (horror-wait h) 0.0)))
    (define (horror-dismiss! h) (when (eq? 'here (horror-mood h)) (horror-mood-set! h 'leaving) (horror-wait-set! h leave-seconds)))
    ;; How far it reaches from its middle, in meters.
    (define (horror-radius h)
      (* (horror-unit-of h) (case (horror-kind h) ((passerby) 1.0) ((attention) 2.4) ((hush-reef) 8.5) ((moonlimb) 5.0) ((likeness) 1.0) (else (shell-units h)))))

    (define (to-phase! h n) (when (< (horror-phase h) n) (horror-phase-set! h n) (news! h 'phase n)))
    (define (dead! h spot)
      (horror-mood-set! h 'dead) (horror-at-set! h spot) (horror-hp-set! h 0.0)
      (each-part h (lambda (i p) (when (standing? p) (set-state! p 'awake)))))
    (define (too-large? h) (and (horror-giant? (horror-kind h)) (= 1 (horror-phase h))))

    ;; -- A moment in its life ---------------------------------------------------------------------------
    ;; Against a kaiju `tall` meters tall at `at`, with velocity `v`, who swims at `top` meters a second without trying hard.
    (define (horror-step! h at v top tall dt)
      (horror-age-set! h (+ (horror-age h) dt))
      (each-part h (lambda (i p) (part-time-set! p (+ (part-time p) dt))
                     (when (eq? 'loose (part-state p)) (part-at-set! p (add (part-at p) (scale (part-velocity p) dt))) (part-velocity-set! p (scale (part-velocity p) (exp (* -0.8 dt)))))))
      (case (horror-mood h)
        ((dead) #f)
        ((leaving) (horror-wait-set! h (- (horror-wait h) dt)) (drift! h (scale (direction (minus (horror-at h) at)) (* 0.6 top)) dt))
        (else
         (let ((gap (/ (nearest h at) (horror-unit-of h))))
           (if (or (and (> gap (if (too-large? h) 5.0 34.0)) (not (and (eq? 'inner-room (horror-kind h)) (later? h)))) ; that one falls in whether anyone is near or not
                    (and (too-large? h) (> (horror-age h) 70.0))) (horror-dismiss! h)
               (begin
                 (horror-wait-set! h (- (horror-wait h) dt))
                 ((case (horror-kind h)
                    ((passerby) step-passerby!) ((attention) step-attention!) ((hush-reef) step-reef!)
                    ((moonlimb) step-moonlimb!) ((likeness) step-likeness!) (else step-room!))
                  h at v top tall dt)))))))
    (define (nearest h at)
      (let ((best (far (minus (horror-at h) at)))) (each-part h (lambda (i p) (when (standing? p) (set! best (min best (far (minus (part-at p) at))))))) best))
    (define (drift! h velocity dt)
      (horror-velocity-set! h (ease (horror-velocity h) velocity 1.0 dt))
      (let ((d (scale (horror-velocity h) dt)))
        (horror-at-set! h (add (horror-at h) d))
        (each-part h (lambda (i p) (part-at-set! p (add (part-at p) d))))))
    (define (go! p velocity rate dt)
      (part-velocity-set! p (ease (part-velocity p) velocity rate dt))
      (part-at-set! p (add (part-at p) (scale (part-velocity p) dt))))
    ;; Keeps up with the kaiju on the way to a place beside it.
    (define (keep! p want v chase dt) (go! p (at-most (add v (scale (minus want (part-at p)) 1.1)) chase) 2.5 dt))

    ;; A blow: a warning that lasts `wind` seconds, then a rush at where the kaiju is, for `rush` seconds at `speed` units a second, and
    ;; then `rest` seconds in which it does nothing.
    (define (strike-step! h p at v chase tall wind speed rush damage rest dt)
      (let ((way (direction (minus at (part-at p)))) (unit (horror-unit-of h)))
        (case (part-state p)
          ((wind) (go! p (at-most v chase) 3.0 dt)
                  (when (>= (part-time p) wind) (set-state! p 'lunge) (part-velocity-set! p (add (scale (at-most v chase) 0.7) (scale way (* speed unit))))))
          ((lunge) (part-at-set! p (add (part-at p) (scale (part-velocity p) dt)))
                   (cond ((< (far (minus at (part-at p))) (+ (* (part-radius p) unit) (* body-share tall)))
                          (news! h 'hit damage (direction (part-velocity p))) (set-state! p 'back))
                         ((>= (part-time p) rush) (set-state! p 'back))))
          (else (go! p (scale (at-most v chase) 0.5) 3.0 dt) (when (>= (part-time p) rest) (set-state! p 'awake))))))
    (define body-share 0.28)
    ;; Now and then one of the parts for which `able?` holds begins a blow. The next has to wait.
    (define (take-turns! h able? every)
      (when (and (<= (horror-wait h) 0.0) (= 0 (count-parts h (lambda (p) (memq (part-state p) '(wind lunge))))))
        (let ((n (count-parts h able?)))
          (when (> n 0)
            (let ((pick (min (- n 1) (exact (floor (* n (hash (abs (horror-seed h)) 31 (exact (floor (* 10.0 (horror-age h)))))))))))
              (each-part h (lambda (i p) (when (able? p) (when (= pick 0) (set-state! p 'wind)) (set! pick (- pick 1))))))
            (horror-wait-set! h every)))))
    (define (idle? p) (eq? 'awake (part-state p)))
    (define (later? h) (= 3 (horror-phase h)))

    ;; The Passerby: a long body that follows its head. While it is too large, it only goes by, and what is near is dragged along.
    (define (step-passerby! h at v top tall dt)
      (let* ((head (part h 0)) (unit (horror-unit-of h)) (t (horror-age h)) (seed (horror-seed h)))
        (if (too-large? h)
            (begin
              (go! head (scale (add (horror-look h) (scale (sway seed 0 (* 0.3 t)) 0.35)) (* 0.25 unit)) 1.0 dt)
              (when (< (nearest h at) (* 2.2 unit)) (news! h 'pull (scale (horror-look h) (* 0.8 tall)))))
            (if (acting? head)
                (strike-step! h head at v (* 0.95 top) tall (if (later? h) 0.8 1.1) 9.0 0.9 (if (later? h) 18.0 15.0) 1.4 dt)
                (let* ((out (direction (minus (part-at head) at))) (around (direction (add (add out (scale (aside out) 0.7)) (scale (sway seed 0 (* 0.6 t)) 0.6)))))
                  (keep! head (add at (scale around (* 5.5 unit))) v (* 1.0 top) dt)
                  (when (< (nearest h at) (* 9.0 unit)) (take-turns! h (lambda (p) (eq? p head)) (if (later? h) 3.0 5.0))))))
        (when (> (far (part-velocity head)) (* 0.05 unit))
          (horror-look-set! h (turned (horror-look h) (if (eq? 'wind (part-state head)) (direction (minus at (part-at head))) (direction (part-velocity head))) (* 2.0 dt))))
        (horror-at-set! h (part-at head))
        (let loop ((i 1))
          (when (and (< i (vector-length (horror-parts h))) (standing? (part h i)))
            (let* ((p (part h i)) (before (part-at (part h (- i 1))))
                   (from (add (part-at p) (scale (sway seed i t) (* 0.5 unit dt)))))
              (part-at-set! p (add before (scale (direction (minus from before)) (* ring-gap unit))))
              (loop (+ i 1)))))))

    ;; The Attention: a hole that turns to look. What it sees is pulled in and burns, once it has looked for a moment.
    (define (horror-shut? h) (and (eq? 'attention (horror-kind h)) (or (eq? 'dead (horror-mood h)) (and (> (horror-phase h) 1) (> (wobble (horror-seed h) 900 (* 0.9 (horror-age h))) (if (later? h) 0.62 0.5))))))
    (define stare-seconds 0.7)
    (define (horror-stare h) (if (eq? 'attention (horror-kind h)) (clamp (/ (horror-act h) stare-seconds) 0.0 1.0) 0.0))
    (define (sees? h spot) (> (dot (horror-look h) (direction (minus spot (horror-at h)))) 0.92)) ; 23 degrees to either side
    (define (step-attention! h at v top tall dt)
      (let* ((unit (horror-unit-of h)) (large? (too-large? h)) (d (minus at (horror-at h))) (gap (/ (far d) unit)) (way (direction d)) (shut? (horror-shut? h)) (t (horror-age h)))
        (unless shut? (horror-look-set! h (turned (horror-look h) way (* dt (if large? 0.25 (if (later? h) 0.8 0.5))))))
        (let ((seen? (and (not shut?) (sees? h at) (< gap (if large? 4.5 24.0)))))
          (horror-act-set! h (clamp (+ (horror-act h) (if seen? dt (* -2.0 dt))) 0.0 stare-seconds))
          (when (and seen? (>= (horror-act h) stare-seconds)) (news! h 'burn (if large? 4.0 (if (later? h) 11.0 8.0))))
          (when (and (not shut?) (< gap (if large? 4.5 16.0))) (news! h 'pull (scale way (* tall (if large? -0.6 -0.9) (if seen? 1.6 1.0))))))
        (when (< gap (+ 1.6 (/ (* 0.5 tall) unit))) (news! h 'hit 16.0 way))
        (drift! h (add (scale way (if (and (not large?) (> gap 9.0)) (* 0.5 top) 0.0)) (scale (sway (horror-seed h) 0 (* 0.4 t)) (* 0.2 unit (if large? 0.1 1.0)))) dt)
        ;; Rocks circle it, for the kaiju to throw.
        (when (and (not large?) (<= (horror-wait h) 0.0))
          (horror-wait-set! h 2.2)
          (let ((side (direction (add way (scale (sway (horror-seed h) 5 (* 3.0 t)) 1.4)))))
            (news! h 'rock (add (horror-at h) (scale side (* 5.0 unit))) (scale (cross side (aside way)) (* 1.2 unit)) #f (* 0.42 tall) 7.0)))))

    ;; The Hush Reef: pieces of the dead, asleep until one is touched.
    (define (step-reef! h at v top tall dt)
      (let* ((unit (horror-unit-of h)) (t (horror-age h)) (seed (horror-seed h)) (asleep? (lambda (p) (eq? 'asleep (part-state p)))))
        (when (and (= 1 (horror-phase h)) (<= t (* 1.5 dt))) ; what grows on it
          (do ((i 0 (+ i 1))) ((= i 14))
            (news! h 'rock (add (horror-at h) (scale (scattered i 14) (* unit (+ 4.0 (* 4.0 (hash (abs seed) 51 i)))))) nowhere #f (* 0.15 tall) 0.0)))
        (drift! h nowhere dt)
        (let ((close #f) (gap 1e300))
          (each-part h (lambda (i p)
                         (when (asleep? p)
                           (part-at-set! p (add (part-at p) (scale (sway seed i (* 0.3 t)) (* 0.03 unit dt))))
                           (let ((g (- (far (minus at (part-at p))) (* (part-radius p) unit)))) (when (< g gap) (set! close p) (set! gap g))))))
          (when (and close (= 1 (horror-phase h)) (< gap (* 1.2 tall))) (wake! h close))
          (when (> (horror-phase h) 1)
            (horror-spare-set! h (- (horror-spare h) dt))
            (when (and close (or (later? h) (and (<= (horror-spare h) 0.0) (< (count-parts h (lambda (p) (and (standing? p) (not (asleep? p))))) 3)))) (wake! h close))))
        (each-part h
          (lambda (i p)
            (cond ((and (eq? 'loose (part-state p)) (> (part-time p) 14.0)) (part-hp-set! p (* 0.5 (part-life 'hush-reef i))) (set-state! p 'awake) (news! h 'again))
                  ((not (standing? p)) #f)
                  ((acting? p)
                   (if (and (skull? i) (eq? 'wind (part-state p)) (>= (part-time p) 0.8))
                       (let ((way (direction (minus at (part-at p)))))
                         (news! h 'rock (add (part-at p) (scale way (* unit (part-radius p)))) (add v (scale way (* 8.0 unit))) 'them (* 0.4 tall) 11.0)
                         (set-state! p 'back))
                       (strike-step! h p at v (* 0.95 top) tall 0.8 8.0 0.8 13.0 1.0 dt)))
                  ((idle? p) ; they close in from all sides
                   (keep! p (add at (scale (direction (add (scattered i pieces) (scale (sway seed i (* 0.5 t)) 0.7))) (* unit (if (later? h) 3.2 4.2)))) v (* 0.95 top) dt)))))
        (when (> (horror-phase h) 1) (take-turns! h (lambda (p) (and (idle? p) (< (far (minus at (part-at p))) (* 9.0 unit)))) (if (later? h) 1.0 1.5)))))
    (define (skull? i) (= 0 (modulo i 3)))
    (define (wake! h p) (set-state! p 'awake) (horror-spare-set! h 9.0) (to-phase! h 2))

    ;; The Moonlimbed: moons on orbits that never line up the same way twice, and it swings them.
    (define (moon-spot h i)
      (let* ((seed (horror-seed h)) (t (horror-age h)) (pole (direction (add (scattered (- i 1) moons) (scale (sway seed i (* 0.17 t)) 0.5)))) (a (aside pole)) (b (cross pole a))
             (turn (+ (* 6.283 (hash (abs seed) 61 i)) (* t (+ 0.5 (* 0.13 (sqrt (+ i 1.0))))))))
        (add (horror-at h) (scale (add (scale a (cos turn)) (scale b (sin turn))) (* (horror-unit-of h) (+ 2.2 (* 0.4 i)))))))
    (define (step-moonlimb! h at v top tall dt)
      (let* ((core (part h 0)) (unit (horror-unit-of h)) (bare? (later? h)) (out (direction (minus (part-at core) at))))
        (if (acting? core)
            (strike-step! h core at v (* 0.95 top) tall 0.9 9.0 0.8 18.0 1.3 dt)
            (keep! core (add at (scale (direction (add out (scale (sway (horror-seed h) 0 (* 0.4 (horror-age h))) 0.5))) (* unit (if bare? 5.0 6.5)))) v (* 0.9 top) dt))
        (horror-at-set! h (part-at core))
        (horror-look-set! h (turned (horror-look h) (scale out -1.0) dt))
        (each-part h
          (lambda (i p)
            (when (and (> i 0) (standing? p))
              (case (part-state p)
                ((wind lunge) (strike-step! h p at v (* 0.95 top) tall 0.8 11.0 0.9 12.0 0.0 dt))
                (else (part-at-set! p (ease (part-at p) (moon-spot h i) (if (eq? 'back (part-state p)) 2.5 12.0) dt))
                      (when (and (eq? 'back (part-state p)) (> (part-time p) 1.5)) (set-state! p 'awake)))))))
        (when (< (far (minus at (part-at core))) (* 10.0 unit))
          (take-turns! h (lambda (p) (and (idle? p) (or bare? (not (eq? p core))))) (case (horror-phase h) ((1) 3.0) ((2) 2.0) (else 2.4))))))

    ;; The Likeness: a swarm that watches, takes the kaiju's shape, and gives back every blow a moment later.
    (define (step-likeness! h at v top tall dt)
      (let* ((unit (horror-unit-of h)) (t (horror-age h)) (seed (horror-seed h)) (one (part h 0)) (two (part h 1)))
        (define (beside p i)
          (if (acting? p)
              (strike-step! h p at v (* 1.0 top) tall 0.65 9.0 0.6 (if (later? h) 13.0 12.0) 1.2 dt)
              ;; Across from the kaiju, as in a mirror that moves.
              (let ((way (direction (add (scale (direction (minus (part-at p) at)) 1.0) (scale (sway seed (+ 7 i) (* 0.8 t)) 0.35)))))
                (keep! p (add at (scale way (* unit (if (= 1 (horror-phase h)) 4.5 3.2)))) v (* 1.05 top) dt))))
        (beside one 0)
        (when (standing? two) (beside two 1))
        (horror-at-set! h (part-at one))
        (horror-look-set! h (turned (horror-look h) (direction (minus at (part-at one))) (* 3.0 dt)))
        (each-part h (lambda (i p) (when (and (eq? 'loose (part-state p)) (> (part-time p) 10.0))
                                     (set-state! p 'gone) (horror-hp-set! h (min (one-life 'likeness) (+ (horror-hp h) 25.0))) (news! h 'again))))
        (if (= 1 (horror-phase h))
            (when (> t 9.0) (learn! h))
            (begin
              (when (>= (horror-spare h) 0.0)
                (horror-spare-set! h (- (horror-spare h) dt))
                (when (< (horror-spare h) 0.0) (horror-wait-set! h 0.0)))
              (take-turns! h idle? (if (later? h) 2.2 3.6))))))
    (define (learn! h) (to-phase! h 2) (horror-wait-set! h 2.5))
    ;; The kaiju has struck out, at anything.
    (define (horror-notice! h)
      (when (and (eq? 'likeness (horror-kind h)) (> (horror-phase h) 1) (< (horror-spare h) 0.0)) (horror-spare-set! h 0.5)))

    ;; The Inner Room: a shell with a heart in it, hung on four cords. The way in is the way out, and one is always open.
    (define mouth-seconds 0.35)
    (define (shell-units h)
      (cond ((eq? 'dead (horror-mood h)) shell-end)
            ((< (horror-phase h) 3) shell-radius)
            (else (+ shell-end (* (- shell-radius shell-end) (clamp (- 1.0 (/ (horror-act h) fall-seconds)) 0.0 1.0))))))
    (define (horror-shell h) (* (horror-unit-of h) (shell-units h)))
    (define (horror-mouths h)
      (let* ((a (horror-look h)) (b (aside a)) (c (cross a b)) (ways (list a b c (scale a -1.0) (scale b -1.0) (scale c -1.0)))
             (wide (map (lambda (i) (wobble (horror-seed h) (+ 700 i) (* mouth-seconds (horror-age h)))) '(0 1 2 3 4 5))) (most (apply max wide)))
        (map (lambda (way w) (cons way (or (= 1 (horror-phase h)) (>= w (min most 0.3))))) ways wide)))
    (define mouth-wide (cos 0.44))
    (define (in-mouth? h way)
      (let loop ((ms (horror-mouths h))) (and (pair? ms) (or (and (cdar ms) (> (dot way (caar ms)) mouth-wide)) (loop (cdr ms))))))
    (define beat-seconds 4.2)
    (define beat-warning 0.9)
    ;; How far a heartbeat has spread, in meters. Below 0 it is still gathering, from -1 to 0. #f if there is none.
    (define (horror-beat h)
      (and (eq? 'inner-room (horror-kind h)) (= 2 (horror-phase h)) (eq? 'here (horror-mood h))
           (let ((t (- (horror-act h) (- beat-seconds 1.0 beat-warning))))
             (cond ((< t 0.0) #f) ((< t beat-warning) (- (/ t beat-warning) 1.0)) (else (* 8.0 (horror-unit-of h) (- t beat-warning)))))))
    (define (step-room! h at v top tall dt)
      (let* ((unit (horror-unit-of h)) (gap (far (minus at (horror-at h)))) (before (horror-beat h)))
        (case (horror-phase h)
          ((1) #f)
          ((2) (horror-act-set! h (+ (horror-act h) dt))
               (let ((beat (horror-beat h)))
                 (when (and beat (> beat 0.0) (<= (max 0.0 (or before 0.0)) gap) (< gap beat) (< gap (horror-shell h))) (news! h 'hit 13.0 (direction (minus at (horror-at h))))))
               (when (> (horror-act h) beat-seconds) (horror-act-set! h 0.0)))
          (else (horror-act-set! h (+ (horror-act h) dt))
                (when (>= (horror-act h) fall-seconds)
                  (when (< gap (horror-shell h)) (news! h 'hit 40.0 (direction (minus at (horror-at h)))))
                  (dead! h (horror-at h)))))))

    ;; What keeps the kaiju out, or in. Returns (point . way): where it ends up, and the way out from what it ran into. Or #f.
    (define (horror-block h at tall)
      (define unit (horror-unit-of h))
      (define body (* body-share tall))
      (define (off center radius)
        (let ((d (minus at center))) (and (< (far d) (+ radius body)) (let ((out (direction d))) (cons (add center (scale out (+ radius body))) out)))))
      (and (eq? 'here (horror-mood h))
           (or (and (eq? 'inner-room (horror-kind h))
                    (let* ((d (minus at (horror-at h))) (r (far d)) (way (direction d)) (wall (horror-shell h)) (thick (+ body (* 0.2 unit))))
                      (and (< (abs (- r wall)) thick) (not (in-mouth? h way))
                           (if (< r wall) (cons (add (horror-at h) (scale way (- wall thick))) (scale way -1.0)) (cons (add (horror-at h) (scale way (+ wall thick))) way)))))
               (and (not (eq? 'likeness (horror-kind h)))
                    (let loop ((i 0))
                      (and (< i (vector-length (horror-parts h)))
                           (let ((p (part h i)))
                             (or (and (memq (part-state p) '(asleep awake wind)) (not (and (eq? 'inner-room (horror-kind h)) (> i 0)))
                                      (off (part-at p) (* unit (part-radius p) (if (eq? 'attention (horror-kind h)) 1.0 0.85))))
                                 (loop (+ i 1))))))))))

    ;; -- Hurting it ---------------------------------------------------------------------------------------
    ;; `how` is claw, tail, breath, or rock, and `(touches? point radius)` says what it reaches. `from` is where it comes from. Returns the
    ;; most that came of it: dead, phase, torn (a part came off), hit, glance (too hard there), swallowed, nothing (it is too
    ;; large), or #f if it missed.
    (define (horror-strike! h how touches? power . from)
      (define best #f)
      (define (rank x) (length (memq x '(dead phase torn hit glance swallowed nothing #f))))
      (define (came-of! x) (when (> (rank x) (rank best)) (set! best x)) x)
      (define unit (horror-unit-of h))
      (define phase (horror-phase h))
      (define kind (horror-kind h))
      (define last-ring (- (count-parts h standing?) 1))
      (define (wear! p) (part-hp-set! p (max 0.0 (- (part-hp p) power))) (= 0.0 (part-hp p)))
      (define (hurt-all! power) ; those with one life
        (horror-hp-set! h (max 0.0 (- (horror-hp h) power)))
        (cond ((= 0.0 (horror-hp h)) (dead! h (horror-at h)) 'dead) (else 'hit)))
      (define (away p) (scale (direction (minus (part-at p) (horror-at h))) (* 0.6 unit)))
      (define (strike-part! i p)
        (case kind
          ((passerby)
           (cond ((or (= i last-ring) (and (eq? how 'rock) (> i 0)))
                  (cond ((not (wear! p)) 'hit)
                        ((= i 0) (dead! h (part-at p)) 'dead)
                        (else (do ((k i (+ k 1))) ((> k last-ring)) (loose! (part h k) (scale (sway (horror-seed h) k (horror-age h)) (* 0.8 unit))))
                              (set! last-ring (- i 1))
                              (if (and (<= (+ last-ring 1) 4) (< (horror-phase h) 3)) (begin (to-phase! h 3) 'phase) 'torn))))
                 (else 'glance)))
          ((attention)
           (cond ((and (not (horror-shut? h)) (pair? from) (> (dot (horror-look h) (direction (minus (car from) (horror-at h)))) 0.55)) 'swallowed)
                 (else (let ((result (hurt-all! (* power (if (eq? how 'rock) 1.0 0.35)))))
                         (if (and (eq? result 'hit) (< (horror-phase h) 3) (<= (horror-health h) 0.5)) (begin (to-phase! h 3) 'phase) result)))))
          ((hush-reef)
           (when (eq? 'asleep (part-state p)) (wake! h p))
           (cond ((not (wear! p)) 'hit)
                 (else (loose! p (away p))
                       (let ((left (count-parts h standing?)))
                         (cond ((= left 0) (dead! h (part-at p)) 'dead) ((and (<= left 3) (< (horror-phase h) 3)) (to-phase! h 3) 'phase) (else 'torn))))))
          ((moonlimb)
           (cond ((and (= i 0) (or (eq? how 'rock) (later? h))) (hurt-all! power))
                 ((= i 0) 'glance)
                 ((not (wear! p)) 'hit)
                 (else (set-state! p 'gone)
                       (news! h 'rock (part-at p) (away p) #f (* unit (part-radius p)) 9.0)
                       (let* ((left (- (count-parts h standing?) 1)) (next (cond ((= left 0) 3) ((<= left 4) 2) (else 1))))
                         (if (> next (horror-phase h)) (begin (to-phase! h next) 'phase) 'torn)))))
          ((likeness)
           (let* ((was (horror-hp h)) (result (hurt-all! (* power (cond ((acting? p) 1.0) ((eq? how 'breath) 0.7) (else 0.25))))))
             (cond ((eq? result 'dead) result)
                   ((= 1 (horror-phase h)) (learn! h) 'phase)
                   (else
                    ;; It loses a clump for every 60.
                    (when (< (floor (/ (horror-hp h) 60.0)) (floor (/ was 60.0)))
                      (let loop ((k 2)) (when (< k (vector-length (horror-parts h)))
                                          (if (eq? 'gone (part-state (part h k)))
                                              (begin (part-at-set! (part h k) (part-at p)) (loose! (part h k) (scale (sway (horror-seed h) k (horror-age h)) (* 2.0 unit))) (came-of! 'torn))
                                              (loop (+ k 1))))))
                    (if (and (< (horror-phase h) 3) (<= (horror-health h) 0.45)) (begin (split! h) (to-phase! h 3) 'phase) result)))))
          (else
           (cond ((or (= i 0) (= 3 (horror-phase h))) 'glance)
                 (else
                  (let ((torn? (wear! p)) (first? (= 1 (horror-phase h))))
                    (when first? (to-phase! h 2) (horror-act-set! h 0.0))
                    (cond (torn? (loose! p (scale (away p) 0.3))
                                 (if (= 1 (count-parts h standing?)) (begin (to-phase! h 3) (horror-act-set! h 0.0) 'phase) 'torn))
                          (first? 'phase)
                          (else 'hit))))))))
      (when (eq? 'here (horror-mood h))
        (each-part h
          (lambda (i p)
            (when (and (standing? p) (eq? 'here (horror-mood h)) (touches? (part-at p) (* unit (part-radius p))))
              (came-of! (if (too-large? h) 'nothing (strike-part! i p)))))))
      best)

    ;; -- Eating it --------------------------------------------------------------------------------------
    (define (near? p at tall h) (< (far (minus at (part-at p))) (+ (* (part-radius p) (horror-unit-of h)) (* 0.5 tall))))
    ;; Swallows what has come off within reach, and returns how many parts that was.
    (define (horror-feed! h at tall)
      (let ((n 0))
        (each-part h (lambda (i p) (when (and (eq? 'loose (part-state p)) (near? p at tall h)) (set-state! p 'gone) (set! n (+ n 1)))))
        n))
    ;; Is it beaten, and near enough to swallow whole?
    (define (horror-edible? h at tall)
      (and (eq? 'dead (horror-mood h)) (< (far (minus at (horror-at h))) (+ (* 1.2 (horror-unit-of h)) (* 1.05 tall)))))))
