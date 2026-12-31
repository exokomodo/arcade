;; Pure dungeon interactivity: locked doors and treasure chests, eldritch traps,
;; secret illusion walls, and multi-level descending crypt tiers.
;; Note: named (ashmoor dungeon_interact) with an underscore because Summa Scheme
;; maps library name components verbatim to .sld paths without hyphen conversion.
(define-library (ashmoor dungeon_interact)
  (export lock-kinds make-lock lock? lock-kind lock-level lock-key-id lock-opened? restore-opened! restore-closed!
          lockpick-chance try-unlock-key! try-pick-lock!
          unlatch-chance try-unlatch-spell!
          trap-kinds make-trap trap? trap-kind trap-level
          trap-detected? trap-disarmed? trap-triggered?
          trap-detect-chance detect-trap! trap-disarm-chance disarm-trap!
          trap-result? trap-result-triggered? trap-result-damage
          trap-result-status trap-result-duration trap-result-desc
          trigger-trap! restore-trap!
          make-secret-wall secret-wall? secret-wall-x secret-wall-y
          secret-wall-revealed? secret-wall-hint reveal-secret!
          crypt-tiers crypt-tier? tier-for-depth tier-depth tier-name tier-desc
          tier-room-count tier-creatures tier-loot-scale tier-hp-scale
          dungeon-themes theme-creatures theme-wall theme-ground)
  (import (scheme base) (scheme cxr) (ashmoor rng) (ashmoor character) (ashmoor combat))
  (begin
    ;; Shared helpers

    (define (clamp v lo hi) (max lo (min hi v)))

    (define (valid-level? lvl)
      (and (exact-integer? lvl) (<= 1 lvl 100)))

    (define (valid-key-id? k)
      (or (not k)
          (symbol? k)
          (and (string? k) (> (string-length k) 0))))

    (define (require-character c)
      (unless (character? c)
        (error "expected a character record" c)))

    (define (require-lock lock)
      (unless (lock? lock)
        (error "expected a lock record" lock)))

    (define (require-trap trap)
      (unless (trap? trap)
        (error "expected a trap record" trap)))

    ;; Locked doors & treasure chests

    (define lock-kinds '(door chest barrel))

    (define-record-type <lock>
      (%make-lock kind level key-id opened)
      lock?
      (kind lock-kind)
      (level lock-level)
      (key-id lock-key-id)
      (opened lock-opened? %lock-opened-set!))

    (define (make-lock kind level . opt-key-id)
      (unless (memq kind lock-kinds)
        (error "unknown lock kind" kind))
      (unless (valid-level? level)
        (error "lock level must be an integer in 1..100" level))
      (unless (<= (length opt-key-id) 1)
        (error "too many arguments to make-lock" opt-key-id))
      (let ((key-id (if (pair? opt-key-id) (car opt-key-id) #f)))
        (unless (valid-key-id? key-id)
          (error "invalid lock key id" key-id))
        (%make-lock kind level key-id #f)))

    ;; Reopens a lock from a save: no key, no roll.
    (define (restore-opened! lock)
      (require-lock lock)
      (%lock-opened-set! lock #t))

    ;; Shuts and locks it again.
    (define (restore-closed! lock)
      (require-lock lock)
      (%lock-opened-set! lock #f))

    (define (try-unlock-key! lock key-id)
      (require-lock lock)
      (cond ((lock-opened? lock) #t)
            ((and (lock-key-id lock) key-id (equal? (lock-key-id lock) key-id))
             (%lock-opened-set! lock #t)
             #t)
            (else #f)))

    (define (lockpick-chance c lock)
      (require-character c)
      (require-lock lock)
      (let ((raw (exact (round (* (- (+ (character-attribute c 'agility)
                                        (* 0.5 (character-attribute c 'luck))
                                        15)
                                     (lock-level lock))
                                  (fatigue-term c))))))
        (clamp raw 5 95)))

    (define (try-pick-lock! c lock rng)
      (require-character c)
      (require-lock lock)
      (if (lock-opened? lock)
          #t
          (if (roll! rng (lockpick-chance c lock))
              (begin
                (%lock-opened-set! lock #t)
                #t)
              #f)))

    (define (unlatch-chance c lock . opt-power)
      (require-character c)
      (require-lock lock)
      (unless (<= (length opt-power) 1)
        (error "too many arguments to unlatch-chance" opt-power))
      (let ((power (if (pair? opt-power) (car opt-power) 40)))
        (unless (and (real? power) (>= power 0))
          (error "unlatch power must be a non-negative real number" power))
        (let ((raw (exact (round (* (- (+ (* 1.5 (character-skill c 'alteration))
                                          (* 0.4 (character-attribute c 'willpower))
                                          (* 0.25 (character-attribute c 'luck))
                                          (* 0.5 power))
                                       (lock-level lock))
                                    (fatigue-term c))))))
          (clamp raw 0 100))))

    (define (try-unlatch-spell! c lock rng . opt-power)
      (let ((chance (apply unlatch-chance c lock opt-power)))
        (if (lock-opened? lock)
            #t
            (if (roll! rng chance)
                (begin
                  (%lock-opened-set! lock #t)
                  #t)
                #f))))

    ;; Eldritch traps

    (define trap-kinds '(maw-snare ichor-vent whisper-eye))

    (define-record-type <trap>
      (%make-trap kind level detected disarmed triggered)
      trap?
      (kind trap-kind)
      (level trap-level)
      (detected trap-detected? %trap-detected-set!)
      (disarmed trap-disarmed? %trap-disarmed-set!)
      (triggered trap-triggered? %trap-triggered-set!))

    (define-record-type <trap-result>
      (%make-trap-result triggered damage status duration desc)
      trap-result?
      (triggered trap-result-triggered?)
      (damage trap-result-damage)
      (status trap-result-status)
      (duration trap-result-duration)
      (desc trap-result-desc))

    (define (make-trap kind level)
      (unless (memq kind trap-kinds)
        (error "unknown trap kind" kind))
      (unless (valid-level? level)
        (error "trap level must be an integer in 1..100" level))
      (%make-trap kind level #f #f #f))

    ;; Puts a trap back in the state a save recorded.
    (define (restore-trap! trap detected? disarmed? triggered?)
      (require-trap trap)
      (%trap-detected-set! trap detected?)
      (%trap-disarmed-set! trap disarmed?)
      (%trap-triggered-set! trap triggered?))

    (define (trap-detect-chance c trap . opt-bonus)
      (require-character c)
      (require-trap trap)
      (unless (<= (length opt-bonus) 1)
        (error "too many arguments to trap-detect-chance" opt-bonus))
      (let ((bonus (if (and (pair? opt-bonus) (car opt-bonus))
                       (car opt-bonus)
                       0)))
        (unless (and (real? bonus) (>= bonus 0))
          (error "detect bonus must be a non-negative real number or #f" bonus))
        (let ((raw (exact (round (* (- (+ (character-attribute c 'intelligence)
                                          (* 0.5 (character-attribute c 'luck))
                                          15
                                          bonus)
                                       (trap-level trap))
                                    (fatigue-term c))))))
          (clamp raw 5 100))))

    (define (detect-trap! c trap rng . opt-bonus)
      (let ((chance (apply trap-detect-chance c trap opt-bonus)))
        (if (trap-detected? trap)
            #t
            (if (roll! rng chance)
                (begin
                  (%trap-detected-set! trap #t)
                  #t)
                #f))))

    (define (trap-disarm-chance c trap)
      (require-character c)
      (require-trap trap)
      (let ((raw (exact (round (* (- (+ (* 0.75 (character-attribute c 'agility))
                                        (* 0.5 (character-attribute c 'intelligence))
                                        (* 0.25 (character-attribute c 'luck))
                                        15)
                                     (trap-level trap))
                                  (fatigue-term c))))))
        (clamp raw 5 95)))

    (define (disarm-trap! c trap rng)
      (require-character c)
      (require-trap trap)
      (cond ((trap-disarmed? trap) #t)
            ((trap-triggered? trap) #f)
            ((roll! rng (trap-disarm-chance c trap))
             (%trap-disarmed-set! trap #t)
             (%trap-detected-set! trap #t)
             #t)
            (else #f)))

    (define (trigger-trap! trap . opt-character)
      (require-trap trap)
      (unless (<= (length opt-character) 1)
        (error "too many arguments to trigger-trap!" opt-character))
      (when (pair? opt-character)
        (require-character (car opt-character)))
      (cond
        ((trap-disarmed? trap)
         (%make-trap-result #f 0 'none 0 "The disarmed trap clicks harmlessly."))
        ((trap-triggered? trap)
         (%make-trap-result #f 0 'none 0 "The spent trap lies inert."))
        (else
         (%trap-triggered-set! trap #t)
         (%trap-detected-set! trap #t)
         (let* ((lvl (trap-level trap))
                (res (case (trap-kind trap)
                       ((maw-snare)
                        (%make-trap-result
                          #t
                          (+ 5 (quotient (* lvl 2) 5))
                          'snared
                          (+ 2 (quotient lvl 25))
                          "A floor-maw of barnacled teeth clamps your boot and refuses to apologize."))
                       ((ichor-vent)
                        (%make-trap-result
                          #t
                          (+ 4 (quotient (* lvl 7) 20))
                          'ichor-slick
                          (+ 3 (quotient lvl 20))
                          "A hissing stone nostril douses you in lukewarm, faintly humming peat-ichor."))
                       ((whisper-eye)
                        (%make-trap-result
                          #t
                          (+ 3 (quotient (* lvl 3) 10))
                          'maddening-hum
                          (+ 4 (quotient lvl 20))
                          "A damp wall-eye blinks twice and hums a terrible lullaby behind your molars."))
                       (else (error "unknown trap kind" (trap-kind trap))))))
           (when (pair? opt-character)
             (hurt! (car opt-character) (trap-result-damage res)))
           res))))

    ;; Secret illusion walls

    (define default-secret-hint
      "The mortar shimmers like oil on swamp water, and a cold draft whispers through.")

    (define-record-type <secret-wall>
      (%make-secret-wall x y hint revealed)
      secret-wall?
      (x secret-wall-x)
      (y secret-wall-y)
      (hint secret-wall-hint)
      (revealed secret-wall-revealed? %secret-wall-revealed-set!))

    (define (make-secret-wall x y . opt-hint)
      (unless (exact-integer? x)
        (error "secret wall x must be an exact integer" x))
      (unless (exact-integer? y)
        (error "secret wall y must be an exact integer" y))
      (unless (<= (length opt-hint) 1)
        (error "too many arguments to make-secret-wall" opt-hint))
      (let ((hint (if (pair? opt-hint) (car opt-hint) default-secret-hint)))
        (unless (and (string? hint) (> (string-length hint) 0))
          (error "secret wall hint must be a non-empty string" hint))
        (%make-secret-wall x y hint #f)))

    (define (reveal-secret! wall)
      (unless (secret-wall? wall)
        (error "expected a secret-wall record" wall))
      (%secret-wall-revealed-set! wall #t)
      #t)

    ;; Multi-level descending crypt tiers

    (define-record-type <crypt-tier>
      (make-crypt-tier depth name desc room-count creatures loot-scale hp-scale)
      crypt-tier?
      (depth tier-depth)
      (name tier-name)
      (desc tier-desc)
      (room-count tier-room-count)
      (creatures tier-creatures)
      (loot-scale tier-loot-scale)
      (hp-scale tier-hp-scale))

    (define crypt-tiers
      (list
        (make-crypt-tier 1
                         "Sunken Ossuary"
                         "Damp bone-vaults where rusted iron and restless rats guard the upper stair."
                         7
                         '(rat skeleton gulp-hound sunken-thrall)
                         1.0
                         1.0)
        (make-crypt-tier 2
                         "Whispering Catacombs"
                         "Echoing galleries lined with damp stone nostrils, chitinous stalkers, and pale humming choirs."
                         11
                         '(skeleton chitin-stalker lantern-maw pale-choirist)
                         1.5
                         1.35)
        (make-crypt-tier 3
                         "Abyssal Nave"
                         "A drowned cathedral beneath the moor where apex horrors brood over rare pulsing organs."
                         15
                         '(mire-shoggoth ocular-sentinel wight hollow-choir)
                         2.25
                         1.75)))

    (define (tier-for-depth depth)
      (unless (exact-integer? depth)
        (error "crypt depth must be an exact integer" depth))
      (let ((d (clamp depth 1 (length crypt-tiers))))
        (list-ref crypt-tiers (- d 1))))

    ;; What a generated dungeon is like: (id wall ground creature ...). wall stands in for stone,
    ;; and ground lies in patches on the floor; either is #f to leave them be. The creatures go
    ;; from the weakest to the strongest, and a tier has two of them. With none, it has its own.
    (define dungeon-themes
      '((barrow #f #f)
        (den moss marsh rat gulp-hound chitin-stalker mire-shoggoth)
        (flooded #f water sunken-thrall gulp-hound lantern-maw mire-shoggoth)
        (workings cliff #f rat skeleton chitin-stalker lantern-maw)
        (choir #f #f skeleton pale-choirist ocular-sentinel hollow-choir)))
    (define (theme-wall id) (cadr (assq id dungeon-themes)))
    (define (theme-ground id) (caddr (assq id dungeon-themes)))
    (define (theme-creatures id tier)
      (let ((pool (cdr (cddr (assq id dungeon-themes)))))
        (if (null? pool)
            (tier-creatures tier)
            (let ((from (list-tail pool (- (tier-depth tier) 1)))) (list (car from) (cadr from))))))))
