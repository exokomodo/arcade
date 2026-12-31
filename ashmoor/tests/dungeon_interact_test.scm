(import (scheme base) (check)
        (ashmoor rng) (ashmoor character) (ashmoor creature)
        (ashmoor crypt) (ashmoor dungeon_interact))

(define (raises-error? thunk)
  (guard (e (#t #t))
    (thunk)
    #f))

(define (find-class name)
  (let loop ((cs classes))
    (cond ((null? cs) (error "missing class" name))
          ((string=? (class-name (car cs)) name) (car cs))
          (else (loop (cdr cs))))))

(define (exercise-to-gain! c skill times)
  (let loop ((n 0))
    (when (< n times)
      (let ((before (character-skill c skill)))
        (let step ()
          (exercise! c skill 10)
          (when (= (character-skill c skill) before)
            (step))))
      (loop (+ n 1)))))

(define (try-until-true proc max-tries)
  (let loop ((i 0))
    (cond ((>= i max-tries) #f)
          ((proc) #t)
          (else (loop (+ i 1))))))

(define (mean-creature-hp kinds)
  (let loop ((ks kinds) (sum 0) (count 0))
    (if (null? ks)
        (/ sum count)
        (let ((entry (assq (car ks) creature-kinds)))
          (loop (cdr ks) (+ sum (list-ref (cdr entry) 1)) (+ count 1))))))

(define ashguard (make-character (find-class "Ashguard")))
(define emberwright (make-character (find-class "Emberwright")))
(define moorrunner (make-character (find-class "Moorrunner")))
(define choir-breaker (make-character (find-class "Choir-Breaker")))
(define tide-pilgrim (make-character (find-class "Tide-Pilgrim")))
(define tide-born-runner (make-character (find-class "Moorrunner") 'tide-born))
(define lantern-runner (make-character (find-class "Moorrunner") 'lantern-child))
(define hollow-emberwright (make-character (find-class "Emberwright") 'hollow-kin))
(define tide-pilgrim-tide (make-character (find-class "Tide-Pilgrim") 'tide-born))
(define tide-pilgrim-lantern (make-character (find-class "Tide-Pilgrim") 'lantern-child))

;; 1. Locked doors and treasure chests.

(check-equal "lock kinds" '(door chest barrel) lock-kinds)

(let ((door (make-lock 'door 30 'brass-ossuary-key))
      (chest (make-lock 'chest 45 "reliquary-ward-key"))
      (keyless (make-lock 'chest 20)))
  (check-true "door is lock?" (lock? door))
  (check-true "chest is lock?" (lock? chest))
  (check-false "number is not lock?" (lock? 42))
  (check-equal "door kind" 'door (lock-kind door))
  (check-equal "door level" 30 (lock-level door))
  (check-equal "door key-id" 'brass-ossuary-key (lock-key-id door))
  (check-false "door starts locked" (lock-opened? door))
  (check-equal "chest kind" 'chest (lock-kind chest))
  (check-equal "chest string key-id" "reliquary-ward-key" (lock-key-id chest))
  (check-false "keyless default key-id" (lock-key-id keyless))

  ;; Key unlocking.
  (check-false "wrong symbol key fails" (try-unlock-key! door 'rusted-key))
  (check-false "door remains locked after wrong key" (lock-opened? door))
  (check-false "#f does not unlock keyless lock" (try-unlock-key! keyless #f))
  (check-false "keyless stays locked" (lock-opened? keyless))
  (check-true "matching symbol key opens door" (try-unlock-key! door 'brass-ossuary-key))
  (check-true "door is opened" (lock-opened? door))
  (check-true "unlocking already-open door is idempotent" (try-unlock-key! door 'wrong-key))
  (check-false "wrong string key fails chest" (try-unlock-key! chest "wrong-key"))
  (check-true "matching string key opens chest" (try-unlock-key! chest "reliquary-ward-key"))
  (check-true "chest is opened" (lock-opened? chest)))

(check-true "bad lock kind errors" (raises-error? (lambda () (make-lock 'window 10))))
(check-true "lock level 0 errors" (raises-error? (lambda () (make-lock 'door 0))))
(check-true "lock level 101 errors" (raises-error? (lambda () (make-lock 'door 101))))
(check-true "non-integer lock level errors" (raises-error? (lambda () (make-lock 'door 10.5))))
(check-true "empty string key errors" (raises-error? (lambda () (make-lock 'door 10 ""))))
(check-true "too many args to make-lock errors" (raises-error? (lambda () (make-lock 'door 10 'k 'extra))))

;; Lockpicking.
(let ((med-lock (make-lock 'chest 40))
      (easy-lock (make-lock 'door 1))
      (hard-lock (make-lock 'chest 100))
      (tired (make-character (find-class "Moorrunner"))))
  (character-fatigue-set! tired 0)
  (check-true "higher agility picks better"
              (> (lockpick-chance tide-born-runner med-lock)
                 (lockpick-chance ashguard med-lock)))
  (check-true "higher luck picks better"
              (> (lockpick-chance lantern-runner med-lock)
                 (lockpick-chance moorrunner med-lock)))
  (check-true "fatigue reduces lockpick chance"
              (< (lockpick-chance tired med-lock)
                 (lockpick-chance moorrunner med-lock)))
  (check-true "harder lock lowers pick chance"
              (< (lockpick-chance moorrunner hard-lock)
                 (lockpick-chance moorrunner easy-lock)))
  (check-true "lockpick chance bounded [5, 95] on easy"
              (<= 5 (lockpick-chance tide-born-runner easy-lock) 95))
  (check-true "lockpick chance bounded [5, 95] on hard"
              (<= 5 (lockpick-chance tired hard-lock) 95))
  (check-equal "lockpick chance floors at 5" 5 (lockpick-chance tired hard-lock))
  (check-equal "lockpick chance caps at 95" 95 (lockpick-chance tide-born-runner easy-lock))

  ;; Seeded determinism and opening.
  (let ((seq1 (let ((r (make-rng 17)))
                (map (lambda (i) (try-pick-lock! ashguard (make-lock 'door 40) r)) '(1 2 3 4 5))))
        (seq2 (let ((r (make-rng 17)))
                (map (lambda (i) (try-pick-lock! ashguard (make-lock 'door 40) r)) '(1 2 3 4 5)))))
    (check-equal "lockpicking is seeded and deterministic" seq1 seq2))

  (let ((pick-target (make-lock 'chest 20))
        (rng (make-rng 23)))
    (check-true "lockpicking eventually opens chest"
                (try-until-true (lambda () (try-pick-lock! tide-born-runner pick-target rng)) 20))
    (check-true "picked chest is opened" (lock-opened? pick-target))
    (check-true "picking already-open chest is idempotent"
                (try-pick-lock! tired pick-target (make-rng 99)))))

;; Unlatch spell scaling.
(let ((med-lock (make-lock 'door 50))
      (easy-lock (make-lock 'door 1))
      (hard-lock (make-lock 'chest 100))
      (practiced (make-character (find-class "Tide-Pilgrim")))
      (tired (make-character (find-class "Tide-Pilgrim"))))
  (character-fatigue-set! tired 0)
  (check-true "tide-pilgrim out-unlatches choir-breaker"
              (> (unlatch-chance tide-pilgrim med-lock)
                 (unlatch-chance choir-breaker med-lock)))
  (check-true "choir-breaker out-unlatches ashguard"
              (> (unlatch-chance choir-breaker med-lock)
                 (unlatch-chance ashguard med-lock)))
  (exercise-to-gain! practiced 'alteration 10)
  (check-true "exercising alteration improves unlatch"
              (> (unlatch-chance practiced med-lock)
                 (unlatch-chance tide-pilgrim med-lock)))
  (check-true "higher willpower improves unlatch"
              (> (unlatch-chance tide-pilgrim-tide med-lock)
                 (unlatch-chance tide-pilgrim med-lock)))
  (check-true "higher luck improves unlatch"
              (> (unlatch-chance tide-pilgrim-lantern med-lock)
                 (unlatch-chance tide-pilgrim med-lock)))
  (check-true "fatigue lowers unlatch chance"
              (< (unlatch-chance tired med-lock)
                 (unlatch-chance tide-pilgrim med-lock)))
  (check-true "higher spell power improves unlatch chance"
              (> (unlatch-chance tide-pilgrim hard-lock 80)
                 (unlatch-chance tide-pilgrim hard-lock 20)))
  (check-equal "unlatch chance caps at 100" 100 (unlatch-chance practiced easy-lock 100))
  (check-equal "unlatch chance floors at 0" 0 (unlatch-chance ashguard hard-lock 0))
  (check-true "negative unlatch power errors"
              (raises-error? (lambda () (unlatch-chance tide-pilgrim med-lock -5))))

  (let ((seq1 (let ((r (make-rng 31)))
                (map (lambda (i) (try-unlatch-spell! choir-breaker (make-lock 'door 55) r)) '(1 2 3 4 5))))
        (seq2 (let ((r (make-rng 31)))
                (map (lambda (i) (try-unlatch-spell! choir-breaker (make-lock 'door 55) r)) '(1 2 3 4 5)))))
    (check-equal "unlatch spell rolls are seeded" seq1 seq2))

  (let ((ward (make-lock 'door 30))
        (rng (make-rng 41)))
    (check-true "unlatch opens door cleanly"
                (try-unlatch-spell! practiced ward rng))
    (check-true "unlatched door is opened" (lock-opened? ward))
    (check-true "unlatching already-open door is idempotent"
                (try-unlatch-spell! ashguard ward (make-rng 7) 0))))

;; 2. Eldritch traps.

(check-equal "trap kinds" '(maw-snare ichor-vent whisper-eye) trap-kinds)

(let ((snare (make-trap 'maw-snare 35))
      (vent (make-trap 'ichor-vent 50))
      (eye (make-trap 'whisper-eye 75)))
  (check-true "trap predicate true" (trap? snare))
  (check-false "trap predicate false" (trap? 'maw-snare))
  (check-equal "trap kind" 'maw-snare (trap-kind snare))
  (check-equal "trap level" 35 (trap-level snare))
  (check-false "starts undetected" (trap-detected? snare))
  (check-false "starts armed" (trap-disarmed? snare))
  (check-false "starts untriggered" (trap-triggered? snare))
  (check-true "vent is trap?" (trap? vent))
  (check-true "eye is trap?" (trap? eye)))

(check-true "bad trap kind errors" (raises-error? (lambda () (make-trap 'pit-spike 10))))
(check-true "trap level 0 errors" (raises-error? (lambda () (make-trap 'maw-snare 0))))
(check-true "trap level 101 errors" (raises-error? (lambda () (make-trap 'maw-snare 101))))
(check-true "non-integer trap level errors" (raises-error? (lambda () (make-trap 'maw-snare 12.5))))

;; Trap detection.
(let ((t (make-trap 'whisper-eye 45))
      (tired (make-character (find-class "Emberwright"))))
  (character-fatigue-set! tired 0)
  (check-true "higher intelligence detects traps better"
              (> (trap-detect-chance hollow-emberwright t)
                 (trap-detect-chance ashguard t)))
  (check-true "higher luck detects traps better"
              (> (trap-detect-chance lantern-runner t)
                 (trap-detect-chance moorrunner t)))
  (check-true "detect horrors bonus improves detection"
              (> (trap-detect-chance ashguard t 25)
                 (trap-detect-chance ashguard t)))
  (check-true "fatigue lowers detection chance"
              (< (trap-detect-chance tired t)
                 (trap-detect-chance emberwright t)))
  (check-true "negative detect bonus errors"
              (raises-error? (lambda () (trap-detect-chance ashguard t -1))))
  (check-equal "large detect bonus caps at 100" 100 (trap-detect-chance hollow-emberwright t 100))
  (check-true "detect-trap! succeeds with high detect horrors bonus"
              (detect-trap! hollow-emberwright t (make-rng 5) 100))
  (check-true "trap marked detected" (trap-detected? t))
  (check-true "detect-trap! is idempotent once detected"
              (detect-trap! tired t (make-rng 99))))

(let ((s1 (let ((r (make-rng 53)))
            (map (lambda (i) (detect-trap! emberwright (make-trap 'ichor-vent 55) r)) '(1 2 3 4 5))))
      (s2 (let ((r (make-rng 53)))
            (map (lambda (i) (detect-trap! emberwright (make-trap 'ichor-vent 55) r)) '(1 2 3 4 5)))))
  (check-equal "detect-trap! is seeded" s1 s2))

;; Trap disarming.
(let ((t (make-trap 'ichor-vent 40))
      (tired (make-character (find-class "Moorrunner")))
      (rng (make-rng 61)))
  (character-fatigue-set! tired 0)
  (check-true "agile smart character disarms better than ashguard"
              (> (trap-disarm-chance tide-born-runner t)
                 (trap-disarm-chance ashguard t)))
  (check-true "lucky runner disarms better than base runner"
              (> (trap-disarm-chance lantern-runner t)
                 (trap-disarm-chance moorrunner t)))
  (check-true "fatigue lowers disarm chance"
              (< (trap-disarm-chance tired t)
                 (trap-disarm-chance moorrunner t)))
  (check-true "disarm eventually succeeds"
              (try-until-true (lambda () (disarm-trap! tide-born-runner t rng)) 20))
  (check-true "disarm marks disarmed" (trap-disarmed? t))
  (check-true "disarm marks detected" (trap-detected? t))
  (check-true "disarming already-disarmed trap is idempotent"
              (disarm-trap! tired t (make-rng 7)))
  ;; Triggering a disarmed trap does nothing.
  (let ((res (trigger-trap! t ashguard)))
    (check-false "disarmed trap does not trigger" (trap-result-triggered? res))
    (check-equal "disarmed trap deals 0 damage" 0 (trap-result-damage res))
    (check-equal "disarmed trap status none" 'none (trap-result-status res))
    (check-false "disarmed trap never sets triggered?" (trap-triggered? t))))

;; Trap triggering across all 3 kinds, level scaling, character damage, idempotency.
(let* ((cases '((maw-snare . snared)
                (ichor-vent . ichor-slick)
                (whisper-eye . maddening-hum)))
       (descs '()))
  (for-each
    (lambda (entry)
      (let* ((kind (car entry))
             (expected-status (cdr entry))
             (low (make-trap kind 10))
             (mid (make-trap kind 50))
             (high (make-trap kind 90))
             (victim (make-character (find-class "Ashguard")))
             (hp0 (character-health victim))
             (r-low (trigger-trap! low))
             (r-mid (trigger-trap! mid victim))
             (r-high (trigger-trap! high))
             (r-repeat (trigger-trap! mid victim)))
        (check-true "trap-result predicate" (trap-result? r-mid))
        (check-true "first trigger fires" (trap-result-triggered? r-mid))
        (check-equal "trap status matches kind" expected-status (trap-result-status r-mid))
        (check-true "trap damage positive" (> (trap-result-damage r-mid) 0))
        (check-true "trap duration positive" (> (trap-result-duration r-mid) 0))
        (check-true "trap desc non-empty" (> (string-length (trap-result-desc r-mid)) 0))
        (check-true "trap damage scales low < mid"
                    (< (trap-result-damage r-low) (trap-result-damage r-mid)))
        (check-true "trap damage scales mid < high"
                    (< (trap-result-damage r-mid) (trap-result-damage r-high)))
        (check-true "trigger marks trap triggered?" (trap-triggered? mid))
        (check-true "trigger marks trap detected?" (trap-detected? mid))
        (check-equal "trigger hurts victim by exact damage"
                     (max 0 (- hp0 (trap-result-damage r-mid)))
                     (character-health victim))
        (check-false "re-trigger is idempotent" (trap-result-triggered? r-repeat))
        (check-equal "re-trigger deals 0 damage" 0 (trap-result-damage r-repeat))
        (check-equal "re-trigger status is none" 'none (trap-result-status r-repeat))
        (check-equal "re-trigger does not hurt victim twice"
                     (max 0 (- hp0 (trap-result-damage r-mid)))
                     (character-health victim))
        (check-false "cannot disarm already-triggered trap"
                     (disarm-trap! tide-born-runner mid (make-rng 11)))
        (check-false "desc is distinct across trap kinds"
                     (and (member (trap-result-desc r-mid) descs) #t))
        (set! descs (cons (trap-result-desc r-mid) descs))))
    cases))

;; 3. Secret illusion walls.

(let ((custom (make-secret-wall 4 9 "Cold salt-wind slips past a false fresco."))
      (defaulted (make-secret-wall 12 3)))
  (check-true "secret-wall predicate" (secret-wall? custom))
  (check-false "non-wall is not secret-wall?" (secret-wall? '(4 9)))
  (check-equal "secret wall x" 4 (secret-wall-x custom))
  (check-equal "secret wall y" 9 (secret-wall-y custom))
  (check-equal "secret wall custom hint"
               "Cold salt-wind slips past a false fresco."
               (secret-wall-hint custom))
  (check-true "default hint non-empty" (> (string-length (secret-wall-hint defaulted)) 0))
  (check-false "secret wall starts hidden" (secret-wall-revealed? custom))
  (check-true "reveal-secret! returns #t" (reveal-secret! custom))
  (check-true "secret wall is revealed" (secret-wall-revealed? custom))
  (check-true "reveal-secret! is idempotent" (reveal-secret! custom))
  (check-true "secret wall stays revealed" (secret-wall-revealed? custom)))

(check-true "non-integer secret wall x errors" (raises-error? (lambda () (make-secret-wall 1.5 2))))
(check-true "non-integer secret wall y errors" (raises-error? (lambda () (make-secret-wall 1 2.5))))
(check-true "empty secret wall hint errors" (raises-error? (lambda () (make-secret-wall 1 2 ""))))
(check-true "too many args to make-secret-wall errors"
            (raises-error? (lambda () (make-secret-wall 1 2 "hint" "extra"))))

;; 4. Multi-level descending crypt tiers.

(check-equal "3 crypt tiers" 3 (length crypt-tiers))
(check-equal "crypt tier names"
             '("Sunken Ossuary" "Whispering Catacombs" "Abyssal Nave")
             (map tier-name crypt-tiers))

(let ((t1 (tier-for-depth 1))
      (t2 (tier-for-depth 2))
      (t3 (tier-for-depth 3)))
  (for-each (lambda (tier)
              (check-true "crypt-tier predicate" (crypt-tier? tier))
              (check-true "tier desc non-empty" (> (string-length (tier-desc tier)) 0))
              (check-true "tier creatures non-empty" (pair? (tier-creatures tier)))
              (for-each (lambda (kind)
                          (check-true "tier creature exists in bestiary"
                                      (and (assq kind creature-kinds) #t)))
                        (tier-creatures tier))
              (let ((c (assemble-crypt (make-rng 7) (tier-room-count tier))))
                (check-true "assemble-crypt succeeds for tier room count" (crypt? c))))
            crypt-tiers)

  (check-true "depth clamps below 1 to tier 1" (eq? t1 (tier-for-depth 0)))
  (check-true "negative depth clamps to tier 1" (eq? t1 (tier-for-depth -2)))
  (check-true "depth 4 clamps to tier 3" (eq? t3 (tier-for-depth 4)))
  (check-true "depth 10 clamps to tier 3" (eq? t3 (tier-for-depth 10)))
  (check-true "non-integer depth errors" (raises-error? (lambda () (tier-for-depth 1.5))))

  (check-equal "tier depths" '(1 2 3) (list (tier-depth t1) (tier-depth t2) (tier-depth t3)))
  (check-true "room count increases t1 < t2" (< (tier-room-count t1) (tier-room-count t2)))
  (check-true "room count increases t2 < t3" (< (tier-room-count t2) (tier-room-count t3)))
  (check-true "hp scale increases t1 < t2" (< (tier-hp-scale t1) (tier-hp-scale t2)))
  (check-true "hp scale increases t2 < t3" (< (tier-hp-scale t2) (tier-hp-scale t3)))
  (check-true "loot scale increases t1 < t2" (< (tier-loot-scale t1) (tier-loot-scale t2)))
  (check-true "loot scale increases t2 < t3" (< (tier-loot-scale t2) (tier-loot-scale t3)))
  (check-true "mean creature hp increases t1 < t2"
              (< (mean-creature-hp (tier-creatures t1))
                 (mean-creature-hp (tier-creatures t2))))
  (check-true "mean creature hp increases t2 < t3"
              (< (mean-creature-hp (tier-creatures t2))
                 (mean-creature-hp (tier-creatures t3)))))

(check-done)
