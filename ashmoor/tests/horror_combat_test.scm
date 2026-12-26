;; Horror specials as the player meets them: bile, gaze orbs, and hymns.
(import (scheme base) (scheme inexact) (check)
        (ashmoor world) (ashmoor raycast) (ashmoor character)
        (ashmoor creature) (ashmoor weapons) (ashmoor game))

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

;; A game with one horror `gap` tiles east of the player,.
(define (face-off kind gap)
  (let ((g (make-game)))
    (start-run! g 42 (car classes))
    (game-teleport! g 11.5 14.5 (* 0.5 pi))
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

(check-done)
