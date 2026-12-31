;; Horror specials as the player meets them: bile, gaze orbs, and hymns.
(import (scheme base) (scheme inexact) (check)
        (ashmoor world) (ashmoor raycast) (ashmoor character)
        (ashmoor creature) (ashmoor weapons) (ashmoor combat) (ashmoor dungeon_interact)
        (ashmoor game))

(define pi (* 4 (atan 1)))
(define dt 1/60)

(define (count pred xs)
  (let loop ((xs xs) (n 0))
    (if (null? xs) n (loop (cdr xs) (if (pred (car xs)) (+ n 1) n)))))

(define (said? g text)
  (positive? (count (lambda (m) (string=? (car m) text)) (game-messages g))))

(define (shots g kind)
  (count (lambda (p) (eq? (projectile-kind p) kind)) (game-projectiles g)))

;; An open lane, `gap` tiles long with a clear row on either side: (x . y) of its west end.
(define (find-lane w gap)
  (let loop ((x 1) (y 1))
    (define (clear? dx)
      (and (not (solid? w (+ x dx 0.5) (- y 0.5)))
           (not (solid? w (+ x dx 0.5) (+ y 0.5)))
           (not (solid? w (+ x dx 0.5) (+ y 1.5)))))
    (cond ((>= y (world-h w)) (error "no open lane"))
          ((>= (+ x gap) (world-w w)) (loop 1 (+ y 1)))
          ((let all ((dx 0)) (or (> dx gap) (and (clear? dx) (all (+ dx 1)))))
           (cons (+ x 0.5) (+ y 0.5)))
          (else (loop (+ x 1) y)))))

;; A game with one horror `gap` tiles east of the player, who may be given a
;; race and birthsign.
(define (face-off kind gap . origin)
  (let ((g (make-game)))
    (apply start-run! g 42 (car classes) origin)
    (game-teleport! g 111.5 114.5 (* 0.5 pi))
    (game-key! g 'e)
    (let* ((lane (find-lane (game-world g) gap))
           (cr (make-creature kind (+ (car lane) gap) (cdr lane))))
      (game-set-creatures! g (list cr))
      (game-teleport! g (car lane) (cdr lane) 0)
      (values g cr))))

(define (health g) (character-health (game-character g)))
(define (fatigue g) (character-fatigue (game-character g)))

;; Steps until done? holds; #f after n frames.
(define (run-until! g n done?)
  (let loop ((i 0))
    (cond ((done?) #t)
          ((= i n) #f)
          (else (game-update! g dt 0 0 0) (loop (+ i 1))))))

(define (await-shot! g kind)
  (check-true "horror looses its shot" (run-until! g 400 (lambda () (= 1 (shots g kind))))))

;; Keeps the horror from acting again while its shot flies.
(define (hush! cr) (creature-stagger! cr 60))

(define (always-block! g)
  (game-set-block! g #t)
  (do ((i 0 (+ i 1))) ((= i 90)) (exercise! (game-character g) 'block 1000))
  (restore-all! (game-character g)))

;; Bile splashes, then burns for a moment and stops.
(for-each
  (lambda (kind)
    (let-values (((g cr) (face-off kind 4)))
      (await-shot! g 'enemy-bile)
      (hush! cr)
      (let ((full (health g)))
        (check-true "bile reaches a player who stands still"
                    (run-until! g 120 (lambda () (= 0 (shots g 'enemy-bile)))))
        (let ((splashed (health g)))
          (check-true "bile hurts" (< splashed full))
          (run-until! g 300 (lambda () #f))
          (check-equal "bile burns three times" (- splashed 3) (health g))
          (check-equal "bile does not hurt its owner" (creature-max-hp cr) (creature-hp cr))))))
  '(lantern-maw mire-shoggoth))

(let-values (((g cr) (face-off 'lantern-maw 4)))
  (await-shot! g 'enemy-bile)
  (hush! cr)
  (let ((full (health g)))
    (game-teleport! g (game-px g) (+ (game-py g) 1) 0)
    (check-true "missed bile ends at a wall"
                (run-until! g 600 (lambda () (= 0 (shots g 'enemy-bile)))))
    (run-until! g 180 (lambda () #f))
    (check-equal "sidestepped bile does nothing" full (health g))))

;; A blocked glob deals less and leaves nothing burning. Blocks are rolls, so retry.
(let-values (((g first) (face-off 'lantern-maw 4)))
  (let ((x (creature-x first)) (y (creature-y first)))
    (always-block! g)
    (let retry ((n 0))
      (let ((cr (make-creature 'lantern-maw x y)))
        (game-set-creatures! g (list cr))
        (restore-all! (game-character g))
        (await-shot! g 'enemy-bile)
        (hush! cr)
        (run-until! g 120 (lambda () (= 0 (shots g 'enemy-bile))))
        (let ((blocked? (> (game-block-time g) 0.0)) (after (health g)))
          (run-until! g 300 (lambda () #f))
          (if (or blocked? (= n 20))
              (begin
                (check-true "bile can be blocked" blocked?)
                (check-equal "blocked bile does not burn" after (health g)))
              (retry (+ n 1))))))))

;; The gaze orb is slower than bile, hurts, and drains fatigue.
(let-values (((g cr) (face-off 'ocular-sentinel 4)))
  (await-shot! g 'gaze-orb)
  (hush! cr)
  (let ((full (health g)) (x0 (projectile-x (car (game-projectiles g)))))
    (game-update! g dt 0 0 0)
    (check-true "gaze orb is slow"
                (< 0 (* 60 (- x0 (projectile-x (car (game-projectiles g))))) 4.5))
    (let loop ((before (fatigue g)) (i 0))
      (game-update! g dt 0 0 0)
      (if (and (= 1 (shots g 'gaze-orb)) (< i 200))
          (loop (fatigue g) (+ i 1))
          (check-true "gaze orb drains fatigue" (< (fatigue g) (- before 10)))))
    (check-true "gaze orb hurts" (< (health g) full))))

;; Shots do not follow the player out of the crypt.
(let-values (((g cr) (face-off 'ocular-sentinel 4)))
  (await-shot! g 'gaze-orb)
  (game-ascend-crypt! g)
  (check-equal "leaving clears shots" '() (game-projectiles g)))

;; The hymn shoves, shakes, and hurts anyone still close.
(for-each
  (lambda (kind)
    (define (begin-hymn!)
      (let-values (((g cr) (face-off kind 3)))
        (game-teleport! g (+ (game-px g) 1) (game-py g) 0)
        (check-true "hymn begins"
                    (run-until! g 400 (lambda () (eq? (creature-special cr) 'hymn))))
        (check-true "hymn is announced"
                    (said? g "A discordant hymn swells! Stagger the singer or fall back!"))
        (values g cr)))
    (let-values (((g cr) (begin-hymn!)))
      (let ((x0 (game-px g)) (hp (health g)))
        (check-true "hymn sounds" (run-until! g 120 (lambda () (> (game-shake-time g) 0.0))))
        (check-true "hymn hurts" (< (health g) hp))
        (check-true "hymn pushes away" (< (game-px g) (- x0 0.5)))
        (check-false "push stops at walls" (solid? (game-world g) (game-px g) (game-py g)))))
    ;; Stagger stops it.
    (let-values (((g cr) (begin-hymn!)))
      (let ((x0 (game-px g)) (hp (health g)))
        (creature-stagger! cr 3.0)
        (run-until! g 150 (lambda () #f))
        (check-equal "interrupted hymn does no harm" hp (health g))
        (check-equal "interrupted hymn does not push" x0 (game-px g))))
    ;; Retreat escapes it.
    (let-values (((g cr) (begin-hymn!)))
      (let ((hp (health g)))
        (game-teleport! g (- (creature-x cr) 3.8) (game-py g) 0)
        (run-until! g 120 (lambda () (not (creature-special cr))))
        (check-equal "hymn cannot reach a player who retreats" hp (health g)))))
  '(pale-choirist hollow-choir))

;; Race and birthsign traits, each against the traitless Tide-Born Wanderer or a
;; character differing only in the trait's source.

(define (hero . origin) (apply make-character (car classes) origin))
(define plain (hero 'tide-born))

(define (resisted c kinds) (map (lambda (d) (resist-damage c d kinds)) '(1 4 8 20)))
(for-each
  (lambda (kinds)
    (check-equal "no trait, no change" '(1 4 8 20) (resisted plain kinds)))
  '(() (magic) (poison) (fire) (magic poison) (magic fire)))
(check-equal "spell-resistance takes 40%" '(1 2 5 12) (resisted (hero 'tide-born 'the-sunken-bell) '(magic)))
(check-equal "spell-resistance ignores steel" '(1 4 8 20) (resisted (hero 'tide-born 'the-sunken-bell) '()))
(check-equal "poison-resistance halves" '(1 2 4 10) (resisted (hero 'spore-folk) '(poison)))
(check-equal "fire-weakness adds 25%" '(1 5 10 25) (resisted (hero 'spore-folk) '(fire)))
(check-equal "resistances combine" '(1 1 2 6)
             (resisted (hero 'spore-folk 'the-sunken-bell) '(magic poison)))

;; Sum of every health loss while the horror's first shot lands and its burn runs out.
(define (shot-damage horror shot . origin)
  (let-values (((g cr) (apply face-off horror 4 origin)))
    (await-shot! g shot)
    (hush! cr)
    (let loop ((i 0) (last (health g)) (lost 0))
      (if (= i 420)
          lost
          (begin
            (game-update! g dt 0 0 0)
            (loop (+ i 1) (health g) (+ lost (max 0 (- last (health g))))))))))

(let ((gaze (shot-damage 'ocular-sentinel 'gaze-orb 'tide-born)))
  (check-true "Sunken Bell dulls the gaze"
              (< (shot-damage 'ocular-sentinel 'gaze-orb 'tide-born 'the-sunken-bell) gaze))
  (check-true "Spore-Folk burn under the gaze"
              (> (shot-damage 'ocular-sentinel 'gaze-orb 'spore-folk) gaze)))
(check-true "Spore-Folk shrug off bile"
            (< (shot-damage 'lantern-maw 'enemy-bile 'spore-folk)
               (shot-damage 'lantern-maw 'enemy-bile 'tide-born)))

;; Stepping on a trap of each kind: health lost.
(define (trap-damage kind . origin)
  (let-values (((g cr) (apply face-off 'rat 4 origin)))
    (game-set-creatures! g '())
    (let ((te (let find ((ts (game-traps g)))
                (if (eq? (trap-kind (trap-entry-trap (car ts))) kind) (car ts) (find (cdr ts)))))
          (full (health g)))
      (game-teleport! g (trap-entry-x te) (trap-entry-y te) 0)
      (game-update! g dt 0 0 0)
      (check-true "trap springs" (trap-triggered? (trap-entry-trap te)))
      (- full (health g)))))

(for-each
  (lambda (kind)
    (check-true "Sunken Bell resists traps"
                (< (trap-damage kind 'tide-born 'the-sunken-bell) (trap-damage kind 'tide-born))))
  trap-kinds)
(check-true "Spore-Folk resist ichor"
            (< (trap-damage 'ichor-vent 'spore-folk) (trap-damage 'ichor-vent 'tide-born)))
(check-equal "Spore-Folk do not resist teeth"
             (trap-damage 'maw-snare 'tide-born) (trap-damage 'maw-snare 'spore-folk))

;; Of n gaze orbs, how many were drunk whole. Each must hurt, or else feed the
;; caster; odd ones arrive at full magicka, which must not overflow.
(define (absorbed n race)
  (let-values (((g first) (face-off 'ocular-sentinel 4 race)))
    (let ((x (creature-x first)) (y (creature-y first)) (c (game-character g)))
      (let loop ((i 0) (drunk 0))
        (if (= i n)
            drunk
            (let ((cr (make-creature 'ocular-sentinel x y)))
              (game-set-creatures! g (list cr))
              (restore-all! c)
              (when (even? i) (character-magicka-set! c 0))
              (run-until! g 400 (lambda () (= 1 (shots g 'gaze-orb))))
              (hush! cr)
              (let fly ((magicka (character-magicka c)))
                (game-update! g dt 0 0 0)
                (if (= 1 (shots g 'gaze-orb))
                    (fly (character-magicka c))
                    (let ((fed? (= (health g) (max-health c)))
                          (gain (- (character-magicka c) magicka)))
                      (check-true "magicka rises only with an absorbed orb"
                                  (if (and fed? (even? i)) (<= 4 gain 9) (< gain 1)))
                      (check-true "magicka stays capped" (<= (character-magicka c) (max-magicka c)))
                      (when fed? (check-true "absorption is announced"
                                             (said? g "Your hollow ribs drink the spell!")))
                      (loop (+ i 1) (if fed? (+ drunk 1) drunk)))))))))))

(check-true "Hollow-Kin absorb about a quarter" (<= 10 (absorbed 80 'hollow-kin) 30))
(check-equal "others absorb nothing" 0 (absorbed 20 'tide-born))

;; fire-power: a sure-hit fire spell takes 25% more; bile does not.
(define (spell-damage effect sign)
  (let-values (((g cr) (face-off 'mire-shoggoth 1 'tide-born sign)))
    (character-gold-set! (game-character g) 100000)
    (do ((i 0 (+ i 1))) ((= i 95)) (exercise! (game-character g) 'destruction 1000))
    (game-craft-spell! g "Probe" (list (list effect 12 1 'touch)))
    (let retry ((n 0))
      (restore-all! (game-character g))
      (hush! cr)
      (or (game-cast-spell! g "Probe")
          (and (< n 20) (begin (run-until! g 60 (lambda () #f)) (retry (+ n 1))))))
    (- (creature-max-hp cr) (creature-hp cr))))
(check-equal "plain fire" 12 (spell-damage 'fire-damage 'the-wanderer))
(check-equal "Cinder-Moth fire" 15 (spell-damage 'fire-damage 'the-cinder-moth))
(check-equal "Cinder-Moth bile is unchanged" 12 (spell-damage 'poison-damage 'the-cinder-moth))

;; ash-lungs: fatigue gained in one second. Endurance differs, so compare with fatigue-regen.
(define (regen-ratio race outdoors?)
  (let-values (((g cr) (face-off 'rat 4 race)))
    (game-set-creatures! g '())
    (when outdoors? (game-ascend-crypt! g))
    (let ((c (game-character g)))
      (character-fatigue-set! c 0)
      (run-until! g 60 (lambda () #f))
      (/ (character-fatigue c) (fatigue-regen c)))))
(check-near "Ashlander breathes ash" 1.25 (regen-ratio 'ashlander #t))
(check-near "but not crypt air" 0.75 (regen-ratio 'ashlander #f))
(check-near "others gain nothing outdoors" 1.0 (regen-ratio 'hollow-kin #t))

;; dark-sight: traps are noticed from 3.0 tiles, past the usual 2.5.
(define (spots-trap? race gap)
  (let-values (((g cr) (face-off 'rat 4 race)))
    (game-set-creatures! g '())
    (let ((te (car (game-traps g))))
      (game-teleport! g (+ (trap-entry-x te) gap) (trap-entry-y te) 0)
      (run-until! g 6000 (lambda () (trap-detected? (trap-entry-trap te)))))))
(check-true "Lantern-Child spots a trap at 3 tiles" (spots-trap? 'lantern-child 3.0))
(check-false "others do not" (spots-trap? 'tide-born 3.0))
(check-false "nor does Lantern-Child at 4" (spots-trap? 'lantern-child 4.0))

(check-done)
