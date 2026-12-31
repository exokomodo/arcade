;; How fights go: what each fighting style does, how light and heavy attacks chain, knocking things into the air and
;; keeping them there, and when an enemy may attack or be eaten. The rules are the same at every size: lengths are in
;; body heights where it doesn't say meters. The numbers that are tuned by feel are in (kaiju tuning).
(define-library (kaiju combat)
  (export fighting-styles style-label next-attack air-attack strike-seconds strike-power strike-spot spin-reach armor-factor combo-bonus
          launchable? launch-speed leap-speed toss-step juggle-speed hold-speed braced-seconds
          attacks-left weak? weak-rival? eat-health foe-chain)
  (import (scheme base) (scheme inexact) (kaiju tuning) (only (kaiju sphere) planet-radius))
  (begin
    ;; -- Styles -------------------------------------------------------------------------------------
    ;; One for each arm part in the editor, in the order of their keys. `lights` is what light attacks do in a row, and
    ;; `heavies` what a heavy one does after none, one, two, and so on of them. The numbers multiply the ones for claws:
    ;; a light attack's power, time, and reach, a spin's power and reach, a heavy's power, and all of them against armor.
    (define styles
      '((standard  "CLAWS"      (right left tail)            (smash tail launch)               (1.0 1.0 1.0)   (1.0 1.0)  1.0  1.0)
        (crusher   "CRUSHERS"   (right left smash)           (smash launch smash)              (1.6 1.7 1.05)  (1.1 1.0)  1.5  1.6)
        (scythe    "SCYTHES"    (right left tail tail)       (tail smash launch tail)          (0.9 1.35 1.4)  (1.1 1.35) 0.9  0.8)
        (whip      "WHIP"       (right left right tail)      (smash launch launch smash)       (0.8 1.3 1.0)   (0.8 1.6)  0.8  0.8)
        (four-arms "TWINS" (right left right left tail) (smash tail launch launch launch) (1.0 1.0 1.0)   (1.0 1.0)  1.0  1.0)))
    (define fighting-styles (map car styles))
    (define (style-part style i) (list-ref (or (assq style styles) (car styles)) i))
    (define (style-label style) (style-part style 1))
    (define (light-numbers style) (style-part style 4))
    (define (spin-numbers style) (style-part style 5))
    ;; What its blows do to tanks, ships, mechs, and rulers, next to anything else.
    (define (armor-factor style) (style-part style 7))

    ;; -- Combos -------------------------------------------------------------------------------------
    ;; `done` is how many attacks this chain has had. Returns the next one, right, left, tail, smash, or launch, and the
    ;; new count. A heavy attack ends the chain, and so does the last light one. Longer combos start with two more light ones.
    (define (next-attack style button done . opt-long?)
      (if (eq? button 'heavy)
          (let ((heavies (style-part style 3))) (values (list-ref heavies (min done (- (length heavies) 1))) 0))
          (let* ((lights (if (and (pair? opt-long?) (car opt-long?)) (append '(right left) (style-part style 2)) (style-part style 2))) (done (if (>= done (length lights)) 0 done))) (values (list-ref lights done) (+ done 1)))))
    ;; In the air a heavy attack always dives.
    (define (air-attack button done)
      (if (eq? button 'heavy) (values 'slam 0) (values (if (odd? done) 'left 'right) (+ done 1))))

    (define (strike-seconds style kind)
      (case kind
        ((tail) (tuned 'tail-seconds))
        ((smash) (* 1.15 (tuned 'heavy-seconds) (if (eq? style 'crusher) 1.2 1.0)))
        ((launch) (tuned 'heavy-seconds))
        (else (* (tuned 'claw-seconds) (cadr (light-numbers style))))))
    (define (strike-power style kind)
      (case kind
        ((tail) (* (tuned 'tail-power) (car (spin-numbers style))))
        ((smash) (* (tuned 'heavy-power) (style-part style 6)))
        ((launch) (* 0.6 (tuned 'heavy-power) (style-part style 6)))
        (else (* (tuned 'claw-power) (car (light-numbers style))))))
    ;; How far ahead the middle of a blow is, and how far from there it reaches. A whip cracks where the nearest enemy
    ;; ahead is, `gap` away, or #f if there is none.
    (define (strike-spot style kind gap)
      (values (if (eq? style 'whip) (max (tuned 'claw-ahead) (min (tuned 'whip-length) (or gap 1.4))) (tuned 'claw-ahead))
              (* (tuned 'claw-reach) (list-ref (light-numbers style) 2) (if (memq kind '(smash launch)) 1.2 1.0))))
    (define (spin-reach style) (* (tuned 'tail-reach) (cadr (spin-numbers style))))
    ;; Every hit in a row makes the next a little harder, whatever it is with.
    (define (combo-bonus hits) (+ 1.0 (* 0.03 (min 10.0 (max 0.0 (- hits 1.0))))))

    ;; -- In the air ---------------------------------------------------------------------------------
    ;; What it could lift, it can knock into the air. That goes as high in body heights and takes as long at every size,
    ;; so what is in the air falls slower or faster than anything else. `lift` is in meters, and speeds in meters a second.
    (define (launchable? size height) (<= size (* (tuned 'grab-length) height)))
    (define (toss-pull height) (/ (* 8.0 (tuned 'launch-bodies) height) (square (tuned 'launch-seconds))))
    (define (launch-speed height) (/ (* 4.0 (tuned 'launch-bodies) height) (tuned 'launch-seconds)))
    ;; How fast the kaiju leaps from `feet` meters from the planet's center to get as high as what it launched, also when
    ;; it is so big that gravity gives out on the way.
    (define (leap-speed feet height)
      (sqrt (* 2.0 (tuned 'gravity) (square (planet-radius)) (- (/ 1.0 feet) (/ 1.0 (+ feet (* (tuned 'launch-bodies) height)))))))
    (define (toss-step lift speed height dt)
      (let* ((v (- speed (* dt (toss-pull height)))) (up (+ lift (* 0.5 dt (+ speed v)))))
        (if (<= up 0.0) (values 0.0 0.0) (values up v))))
    (define hold-seconds 0.5)
    ;; A hit in the air sends it to `want` meters up half a second later, and holds the kaiju where it is for as long,
    ;; `feet` meters from the planet's center.
    (define (juggle-speed lift want height) (+ (* 0.5 hold-seconds (toss-pull height)) (/ (- want lift) hold-seconds)))
    (define (hold-speed air-rate feet) (* 0.5 hold-seconds air-rate (tuned 'gravity) (square (/ (planet-radius) feet))))
    (define braced-seconds 3.0) ; after it lands, before it can be launched again

    ;; -- Enemies ------------------------------------------------------------------------------------
    ;; How many more may begin an attack, with `busy` of them at it. A rival that fights always has its turn.
    (define (attacks-left busy rival?) (max 0 (- (exact (round (tuned 'attackers))) busy (if rival? 1 0))))
    (define (weak? hp most) (<= hp (* 0.35 most)))
    (define (weak-rival? health) (<= health 15.0))
    ;; What eating one gives back, out of 100.
    (define (eat-health size height) (max 6.0 (min 30.0 (* 30.0 (/ size height)))))
    ;; What a rival with these arms does in a row, each blow with its own warning.
    (define (foe-chain style)
      (case style
        ((crusher) '(claw launch)) ((scythe) '(claw tail tail)) ((whip) '(claw tail)) ((four-arms) '(claw claw launch tail))
        (else '(claw claw tail))))))
