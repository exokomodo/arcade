;; Another kaiju on the same planet: a stray, the planet's ruler, or the Prime Progenitor. Distances in hit tests are in the rival's body heights.
(define-library (kaiju rival)
  (export make-rival rival-frame rival-up rival-height rival-health rival-mood rival-stride rival-move
          rival-aloft? rival-lift rival-fling rival-fling-set! rival-toss! rival-hurt-at rival-winding? rival-progress rival-start! rival-step! rival-hurt!
          rival-apex rival-boss? rival-phase rival->list list->rival
          apex-for prime-progenitor apex-name apex-scale apex-toughness apex-build
          bearing body-radius stomp-reach choose-move strike-hits? strike-damage blow reward)
  (import (scheme base) (scheme inexact) (kaiju sphere) (kaiju attack) (kaiju build) (kaiju combat))
  (begin
    ;; -- The named ones ------------------------------------------------------------------------
    (define-record-type <apex>
      (make-apex name scale toughness build)
      apex?
      (name apex-name)
      (scale apex-scale)          ; height, as a multiple of the player's when it turns up
      (toughness apex-toughness)  ; divides the damage it takes
      (build apex-build))
    ;; make-build takes bulk legs tail jaw crest claws back tail-tip breath stance hide belly plate.
    (define rulers
      (vector
       ;; Home: a storybook monster, lord of the farmland and the capital.
       (make-apex "GORRAK, TYRANT OF HOME" 1.05 1.2
                  (make-build 1.20 1.00 1.10 1.25 'horns 'standard 'spikes 'club 'fire 'biped 0 2 0))
       ;; Ember: the armored warlord of the rival packs.
       (make-apex "CINDERMAW, EMBER WARLORD" 1.15 1.4
                  (make-build 1.35 0.95 1.05 1.15 'visor 'crusher 'spikes 'club 'plasma 'quad 2 5 3))
       ;; Frost: keeper of the glaciers, until something older wakes.
       (make-apex "HOARFANG, GLACIER WARDEN" 1.20 1.4
                  (make-build 1.10 1.15 1.25 1.00 'visor 'scythe 'shell 'thresher 'frost 'biped 6 1 6))
       ;; Moon: a gaunt leaper of the crater ridges.
       (make-apex "SELENE, RIDGE STALKER" 0.90 1.1
                  (make-build 0.75 1.38 1.20 0.90 'none 'scythe 'plates 'whip 'acid 'hopper 7 1 1))
       ;; Pelagia: finned and frilled, up from the trenches.
       (make-apex "THALASSOR, TIDE SOVEREIGN" 1.10 1.3
                  (make-build 1.15 0.80 1.45 1.30 'frill 'standard 'wings 'thresher 'acid 'quad 4 3 2))))
    ;; The ruler of planet 0 to 4, or #f.
    (define (apex-for planet)
      (and (< -1 planet (vector-length rulers)) (vector-ref rulers planet)))
    ;; The source of the eggs. It fights in three phases.
    (define prime-progenitor
      (make-apex "THE PRIME PROGENITOR" 1.2 2.0
                 (make-build 1.40 1.10 1.50 1.35 'horns 'four-arms 'wings 'club 'frost 'biped 1 3 4)))

    (define-record-type <rival>
      (%make-rival frame height health mood stride move time rest fire-rest hurt-at apex lift fling braced chain)
      rival?
      (frame rival-frame rival-frame-set!)     ; it always faces the frame's "ahead"
      (height rival-height rival-height-set!)
      (health rival-health rival-health-set!)  ; 0 to 100
      (mood rival-mood rival-mood-set!)        ; roam, fight, or dead
      (stride rival-stride rival-stride-set!)
      (move rival-move rival-move-set!)        ; claw, launch, tail, fire, stomp, or #f
      (time rival-time rival-time-set!)        ; seconds into the move
      (rest rival-rest rival-rest-set!)        ; seconds until the next move
      (fire-rest rival-fire-rest rival-fire-rest-set!)
      (hurt-at rival-hurt-at rival-hurt-at-set!)
      (apex rival-apex rival-apex-set!)        ; #f for a stray
      (lift rival-lift rival-lift-set!)        ; meters it has been knocked up,
      (fling rival-fling rival-fling-set!)     ; how fast it still rises,
      (braced rival-braced rival-braced-set!)  ; and seconds until that can happen again
      (chain rival-chain rival-chain-set!))    ; the moves left in its combo
    (define (make-rival frame height . opt-apex)
      (%make-rival frame height 100.0 'roam 0.0 #f 0.0 0.8 2.0 -100.0 (and (pair? opt-apex) (car opt-apex)) 0.0 0.0 0.0 '()))
    (define (rival-up r) (frame-up (rival-frame r)))
    ;; For snapshots, in the order of the fields. The apex is saved as the planet it rules, or `progenitor`.
    (define (rival->list r)
      (list (rival-frame r) (rival-height r) (rival-health r) (rival-mood r) (rival-stride r) (rival-move r) (rival-time r)
            (rival-rest r) (rival-fire-rest r) (rival-hurt-at r)
            (cond ((not (rival-apex r)) #f)
                  ((rival-boss? r) 'progenitor)
                  (else (let loop ((i 0)) (if (eq? (rival-apex r) (vector-ref rulers i)) i (loop (+ i 1))))))
            (rival-lift r) (rival-fling r) (rival-braced r) (rival-chain r)))
    (define (list->rival fields)
      (let ((made (apply %make-rival fields)))
        (rival-apex-set! made (case (rival-apex made) ((#f) #f) ((progenitor) prime-progenitor) (else => apex-for)))
        made))

    (define (rival-boss? r) (eq? (rival-apex r) prime-progenitor))
    ;; Only the boss changes with its wounds: 2 (enraged) below half health, 3 (desperate) below a quarter.
    (define (rival-phase r)
      (cond ((or (not (rival-boss? r)) (>= (rival-health r) 50.0)) 1)
            ((>= (rival-health r) 25.0) 2)
            (else 3)))
    ;; By phase: how fast its moves play, seconds of rest after one, and how often it stomps up close.
    (define (by-phase r . values) (list-ref values (- (rival-phase r) 1)))
    (define (tempo r) (by-phase r 1.0 1.35 1.6))
    (define (rest-after r) (by-phase r 0.7 0.4 0.1))
    (define (stomp-odds r) (by-phase r 0.0 0.35 0.5))

    (define body-radius 0.2)
    (define stomp-reach 1.4)   ; the shockwave spreads this far all around
    (define clears-swipe 0.15) ; being this far off the ground dodges claws and tail
    (define clears-fire 0.6)

    ;; Seconds of warning, and seconds the whole move takes.
    (define (windup kind) (case kind ((claw) 0.65) ((tail) 0.8) ((launch) 0.85) (else 1.0)))
    (define (duration kind) (case kind ((claw) 1.0) ((tail) 1.35) ((launch) 1.3) ((stomp) 1.5) (else 2.3)))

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

    ;; Fire takes optional length and width multipliers, and claws how far ahead they strike and reach, if not as usual.
    (define (strike-hits? kind side front lift radius . fire-mults)
      (case kind
        ((claw launch) (and (< lift clears-swipe)
                            (< (sqrt (+ (square side) (square (- front (if (pair? fire-mults) (car fire-mults) (claw-ahead)))))) (+ (if (pair? fire-mults) (cadr fire-mults) (claw-reach)) radius))))
        ((tail) (and (< lift clears-swipe) (< (sqrt (+ (square side) (square front))) (+ (tail-reach) radius))))
        ((stomp) (and (< lift clears-swipe) (< (sqrt (+ (square side) (square front))) (+ stomp-reach radius))))
        (else (and (< lift clears-fire) (if (pair? fire-mults)
                      (in-flames-scaled? side front radius (car fire-mults) (cadr fire-mults))
                      (in-flames? side front radius))))))

    (define (relative a b lo hi) (max lo (min hi (/ a b))))
    ;; Damage out of 100 from a rival of height `h` to a player of height `player`. Fire's is per second.
    (define (strike-damage kind h player)
      (* (case kind ((claw) 8.0) ((tail launch) 11.0) ((stomp) 14.0) (else 11.0)) (relative h player 0.5 1.6)))
    ;; Damage to a rival from a player's hit of `power`.
    (define (blow power player h) (* 5.5 power (relative player h 0.5 2.5)))
    ;; What eating a beaten rival is worth, next to one of the player's size.
    (define (reward h player) (relative h player 0.1 1.5))

    ;; Returns #t if this finishes it.
    (define (rival-hurt! r damage now)
      (and (not (eq? (rival-mood r) 'dead))
           (let ((left (max 0.0 (- (rival-health r) (/ damage (if (rival-apex r) (apex-toughness (rival-apex r)) 1.0))))))
             (rival-health-set! r left)
             (rival-hurt-at-set! r now)
             (rival-mood-set! r (if (= left 0.0) 'dead 'fight))
             (when (= left 0.0) (rival-move-set! r #f))
             (= left 0.0))))

    ;; Move for dt seconds with a player of height `player` at `target`, or #f to ignore the player.
    ;; `roll` is random from 0 to 1. Returns claw, tail, or stomp at the moment it strikes, fire for as
    ;; long as it burns, or #f. With `style`, what arms it has, it fights in combos.
    (define (rival-step! r target player roll dt . opt-style)
      (cond
        ((rival-aloft? r)
         (let-values (((lift fling) (toss-step (rival-lift r) (rival-fling r) player dt))) (rival-lift-set! r lift) (rival-fling-set! r fling))
         #f)
        ((eq? (rival-mood r) 'dead) #f)
        (else
          (let ((h (rival-height r)))
            (rival-braced-set! r (max 0.0 (- (rival-braced r) dt)))
            (rival-height-set! r (min (* 1.5 max-height) (* h (+ 1.0 (* 0.001 dt)))))
            (rival-fire-rest-set! r (- (rival-fire-rest r) dt))
            (call-with-values (lambda () (bearing (rival-frame r) (or target (rival-up r))))
              (lambda (side front)
                (let ((far (sqrt (+ (square side) (square front)))))
                  ;; The planet is small, so giants can't get many body heights apart.
                  (cond ((or (not target) (> far (min (* 9.0 h) (* 2.75 (planet-radius))))) (rival-mood-set! r 'roam))
                        ((< far (min (* 3.5 h) (* 1.75 (planet-radius)))) (rival-mood-set! r 'fight)))
                  (cond ((rival-move r) (strike! r dt))
                        ((eq? (rival-mood r) 'roam) (roam! r dt) #f)
                        (else (close-in! r far (atan side front) player roll dt (if (pair? opt-style) (cdr (foe-chain (car opt-style))) '())) #f)))))))))

    ;; Knocked into the air by a kaiju of height `player`, which it falls along with. Returns whether it goes up.
    (define (rival-aloft? r) (> (+ (rival-lift r) (max 0.0 (rival-fling r))) 0.0))
    (define (rival-toss! r player)
      (and (not (eq? (rival-mood r) 'dead)) (<= (rival-braced r) 0.0) (launchable? (rival-height r) player)
           (begin (rival-fling-set! r (launch-speed player))
                  (rival-braced-set! r braced-seconds)
                  (rival-move-set! r #f)
                  (rival-chain-set! r '())
                  (rival-rest-set! r (rest-after r))
                  #t)))

    (define (strike! r dt)
      (let* ((kind (rival-move r)) (before (rival-time r)) (t (+ before (* dt (tempo r)))) (w (windup kind)))
        (rival-time-set! r t)
        (when (>= t (duration kind))
          (rival-move-set! r #f)
          (rival-rest-set! r (if (pair? (rival-chain r)) 0.0 (rest-after r))))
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

    (define (close-in! r far angle player roll dt chain)
      (let* ((h (rival-height r)) (ratio (/ player h)) (want (* h (+ 0.5 (* 0.25 ratio)))) (most (* 2.2 dt)))
        (rival-rest-set! r (- (rival-rest r) (* dt (+ 0.6 (* 0.8 roll)))))
        (turn! r (max (- most) (min most angle)))
        (cond ((and (> far want) (< (abs angle) 0.8)) (walk! r (* 1.4 (walk-speed h)) dt))
              ((< far (* 0.7 want)) (walk! r (* -0.7 (walk-speed h)) dt)))
        (when (<= (rival-rest r) 0.0)
          (let* ((gap (- (/ far h) (* body-radius ratio)))
                 (next (and (pair? (rival-chain r)) (< gap 1.1) (car (rival-chain r)))) ; carry on with a combo
                 (kind (cond (next next) ((and (< gap 1.1) (< roll (stomp-odds r))) 'stomp)
                             (else (choose-move gap angle (<= (rival-fire-rest r) 0.0) roll)))))
            (rival-chain-set! r (cond (next (cdr (rival-chain r))) ((eq? kind 'claw) chain) (else '())))
            (when kind (rival-start! r kind))))))))
