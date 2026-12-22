;; Run state machine: menu -> playing <-> shop, boss every third wave, gameover.
(define-library (rogue-type game)
  (export screen-w screen-h make-game game-state game-seed game-daily? game-seed-input
          game-player game-bullets game-scraps game-wave game-boss game-shop
          game-sector game-wave-number game-waves-cleared game-score
          game-key! game-update!)
  (import (scheme base) (scheme time)
          (rogue-type rng) (rogue-type collision) (rogue-type bullet) (rogue-type forcepod)
          (rogue-type player) (rogue-type scrap) (rogue-type enemy) (rogue-type wave)
          (rogue-type boss) (rogue-type shop) (rogue-type scores))
  (begin
    (define screen-w 960)
    (define screen-h 540)
    (define waves-per-sector 3)

    (define-record-type <game>
      (%make-game on-gameover state seed-input)
      game?
      (on-gameover %on-gameover)
      (state game-state %state-set!) ; menu, playing, shop, boss, gameover
      (seed-input game-seed-input %seed-input-set!)
      (seed game-seed %seed-set!)
      (daily game-daily? %daily-set!)
      (rng %rng %rng-set!)
      (player game-player %player-set!)
      (bullets game-bullets %bullets-set!)
      (scraps game-scraps %scraps-set!)
      (wave game-wave %wave-set!)
      (boss game-boss %boss-set!)
      (shop game-shop %shop-set!)
      (sector game-sector %sector-set!)
      (wave-number game-wave-number %wave-number-set!)
      (waves-cleared game-waves-cleared %waves-cleared-set!)
      (clear-timer %clear-timer %clear-timer-set!))

    ;; on-gameover is called with the game once per death.
    (define (make-game on-gameover)
      (%make-game on-gameover 'menu ""))

    (define (game-score g)
      (calculate-score (player-scrap (game-player g)) (game-sector g) (game-waves-cleared g)))

    ;; Transitions

    (define (start-run! g seed daily?)
      (%seed-set! g seed)
      (%daily-set! g daily?)
      (%seed-input-set! g "")
      (%rng-set! g (make-rng seed))
      (%player-set! g (make-player))
      (%bullets-set! g (make-bullet-manager))
      (%scraps-set! g (make-scrap-manager))
      (%waves-cleared-set! g 0)
      (start-wave! g 1 1))

    (define (start-wave! g sector number)
      (%sector-set! g sector)
      (%wave-number-set! g number)
      (%clear-timer-set! g 0.0)
      (%wave-set! g (make-wave (%rng g) sector number screen-w screen-h))
      (%state-set! g 'playing))

    (define (enter-shop! g)
      (%shop-set! g (make-shop (%rng g)))
      (bullets-clear! (game-bullets g))
      (%state-set! g 'shop))

    (define (enter-boss! g)
      (%boss-set! g (make-boss screen-w screen-h (%rng g) (game-sector g)))
      (bullets-clear! (game-bullets g))
      (%state-set! g 'boss))

    (define (last-wave? g)
      (>= (game-wave-number g) waves-per-sector))

    (define (leave-shop! g)
      (if (last-wave? g) ; the last wave's shop comes after its boss
          (start-wave! g (+ (game-sector g) 1) 1)
          (start-wave! g (game-sector g) (+ (game-wave-number g) 1))))

    ;; Input. Keys are symbols, or characters for digits.

    (define (game-key! g key)
      (case (game-state g)
        ((menu) (menu-key! g key))
        ((shop) (when (shop-key! (game-shop g) key (game-player g)) (leave-shop! g)))
        ((playing boss)
         (case key
           ((escape) (%state-set! g 'menu))
           ((x) (pod-toggle! (player-pod (game-player g))))))
        ((gameover)
         (when (memq key '(escape space return)) (%state-set! g 'menu)))))

    (define (menu-key! g key)
      (let ((input (game-seed-input g)))
        (cond ((char? key) (%seed-input-set! g (string-append input (string key))))
              ((memq key '(return space)) (start-run! g (or (string->number input) (clock-seed)) #f))
              ((eq? key 'd) (start-run! g (daily-seed (current-second)) #t))
              ((and (eq? key 'backspace) (> (string-length input) 0))
               (%seed-input-set! g (substring input 0 (- (string-length input) 1)))))))

    ;; Simulation. move-x and move-y are -1, 0, or 1.

    (define (game-update! g dt move-x move-y firing?)
      (case (game-state g)
        ((playing)
         (step-common! g dt move-x move-y firing?)
         (wave-update! (game-wave g) dt (game-bullets g) (game-player g) (game-scraps g))
         (step-pod! g dt (map enemy-body (wave-enemies (game-wave g))))
         (unless (check-death! g)
           (when (and (wave-cleared? (game-wave g)) (clear-timer-past! g dt 0.8))
             (%waves-cleared-set! g (+ (game-waves-cleared g) 1))
             (if (last-wave? g) (enter-boss! g) (enter-shop! g)))))
        ((boss)
         (let ((bodies (list (boss-body (game-boss g)))))
           (step-common! g dt move-x move-y firing?)
           (boss-update! (game-boss g) dt (game-bullets g) (game-player g))
           (step-pod! g dt bodies)
           (bullets-hit-bodies! (game-bullets g) bodies
             (lambda (b)
               (scrap-spawn! (game-scraps g)
                             (+ (body-x b) (* 0.5 (body-w b)))
                             (+ (body-y b) (* 0.5 (body-h b)))
                             15)))
           (unless (check-death! g)
             ;; The timer still holds the wave-clear pause, as in the original.
             (when (and (not (body-alive? (car bodies))) (clear-timer-past! g dt 1.2))
               (enter-shop! g)))))))

    (define (step-common! g dt move-x move-y firing?)
      (player-update! (game-player g) dt move-x move-y firing? (game-bullets g) screen-w screen-h)
      (bullets-update! (game-bullets g) dt screen-w screen-h)
      (scrap-update! (game-scraps g) dt (game-player g)))

    (define (step-pod! g dt bodies)
      (let* ((p (game-player g)) (pod (player-pod p)))
        (pod-update! pod dt
                     (+ (player-x p) (* 0.5 (player-w p)))
                     (+ (player-y p) (* 0.5 (player-h p)))
                     screen-w)
        (player-scrap-set! p (+ (player-scrap p) (pod-absorb! pod (game-bullets g))))
        (pod-hit-bodies! pod bodies)))

    ;; Applies bullet damage; returns #t if the run just ended.
    (define (check-death! g)
      (let ((p (game-player g)))
        (player-take-damage! p (bullets-hit-rect! (game-bullets g) (player-x p) (player-y p)
                                                  (player-w p) (player-h p)))
        (and (not (player-alive? p))
             (begin
               (%state-set! g 'gameover)
               ((%on-gameover g) g)
               #t))))

    (define (clear-timer-past! g dt limit)
      (%clear-timer-set! g (+ (%clear-timer g) dt))
      (> (%clear-timer g) limit))))
