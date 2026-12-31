;; Kaiju progression: use-based skill mastery, molt perks, diegetic world quests, and planet affinity.
;; Pure R7RS library with no engine dependencies.
(define-library (kaiju progression)
  (export make-progression progression?
          skill-list max-mastery-level
          record-use! skill-uses mastery-level mastery-bonus skill-next-threshold
          perk? perk-catalog find-perk
          perk-id perk-name perk-summary perk-min-stage perk-effects
          molt-choices pick-perk! reset-perks! perk-bonuses chosen-perks stage-perk perk-picked-slot
          bonus-ref effective-bonuses
          quest? quest-catalog find-quest
          quest-id quest-title quest-goal quest-description quest-reward-summary
          quest-state quest-progress quest-complete?
          activate-quest! advance-quest! planet-affinity
          progression->sexp sexp->progression)
  (import (scheme base) (scheme inexact) (only (kaiju stages) stage-count))
  (begin
    ;; -- Local helpers -----------------------------------------------------------------------
    (define (filter-list pred xs)
      (let loop ((xs xs) (out '()))
        (cond ((null? xs) (reverse out))
              ((pred (car xs)) (loop (cdr xs) (cons (car xs) out)))
              (else (loop (cdr xs) out)))))

    (define (alist-ref alist key default)
      (let ((pair (assq key alist)))
        (if pair (cdr pair) default)))

    (define (bonus-ref alist key)
      (let ((pair (assq key alist)))
        (and pair (cdr pair))))

    (define (alist-set alist key val)
      (let loop ((xs alist) (found? #f) (out '()))
        (cond ((null? xs)
               (reverse (if found? out (cons (cons key val) out))))
              ((eq? (caar xs) key)
               (loop (cdr xs) #t (cons (cons key val) out)))
              (else
               (loop (cdr xs) found? (cons (car xs) out))))))

    (define perk-slots (- stage-count 1)) ; one for each molt
    (define (valid-stage? stage)
      (and (integer? stage) (exact? stage) (<= 2 stage stage-count)))

    ;; Positive modulo and deterministic integer hash mixer (safe for negative seeds).
    (define hash-mod 2147483648)
    (define (pos-mod x m)
      (let ((r (modulo x m)))
        (if (< r 0) (+ r m) r)))

    (define (mix h)
      (let ((m (pos-mod (+ 12345 (* 1103515245 (pos-mod h hash-mod))) hash-mod)))
        (+ m (quotient m 32768))))

    (define (normalize-seed seed)
      (let ((n (if (integer? seed) (exact seed) (exact (floor seed)))))
        (pos-mod n hash-mod)))

    ;; -- Progression record ------------------------------------------------------------------
    (define-record-type <progression>
      (%make-progression skills stage-perks quests)
      progression?
      (skills %prog-skills)
      (stage-perks %prog-stage-perks)
      (quests %prog-quests %prog-quests-set!))

    (define (make-progression)
      (%make-progression (make-vector 5 0) (make-vector perk-slots #f) '()))

    ;; -- Use-based skill mastery -------------------------------------------------------------
    (define skill-list '(claws tail breath leap feast))

    (define (skill-index skill)
      (case skill
        ((claws)  0)
        ((tail)   1)
        ((breath) 2)
        ((leap)   3)
        ((feast)  4)
        (else (error "unknown skill" skill))))

    ;; Strictly increasing threshold gaps (5, 10, 17, 28, 40, 55, 75, 100) and strictly
    ;; diminishing marginal bonus gains (0.12, 0.10, 0.08, 0.06, 0.05, 0.04, 0.03, 0.02).
    (define mastery-thresholds '#(0 5 15 32 60 100 155 230 330))
    (define mastery-bonuses    '#(1.0 1.12 1.22 1.30 1.36 1.41 1.45 1.48 1.50))
    (define max-mastery-level  8)

    (define (level-for-uses uses)
      (let loop ((lvl max-mastery-level))
        (cond ((<= lvl 0) 0)
              ((>= uses (vector-ref mastery-thresholds lvl)) lvl)
              (else (loop (- lvl 1))))))

    (define (skill-uses prog skill)
      (vector-ref (%prog-skills prog) (skill-index skill)))

    (define (mastery-level prog skill)
      (level-for-uses (skill-uses prog skill)))

    (define (mastery-bonus prog skill)
      (vector-ref mastery-bonuses (mastery-level prog skill)))

    (define (skill-next-threshold prog skill)
      (let ((lvl (mastery-level prog skill)))
        (if (>= lvl max-mastery-level)
            #f
            (vector-ref mastery-thresholds (+ lvl 1)))))

    ;; Optional amount defaults to 1. Returns #t iff mastery-level increased.
    (define (record-use! prog skill . rest)
      (let ((idx (skill-index skill))
            (amount (if (pair? rest) (car rest) 1)))
        (if (or (not (number? amount)) (<= amount 0))
            #f
            (let* ((skills (%prog-skills prog))
                   (old-uses (vector-ref skills idx))
                   (old-lvl (level-for-uses old-uses))
                   (new-uses (+ old-uses amount))
                   (new-lvl (level-for-uses new-uses)))
              (vector-set! skills idx new-uses)
              (> new-lvl old-lvl)))))

    ;; -- Build-defining molt perks (Stages 2-9) ----------------------------------------------
    (define-record-type <perk>
      (make-perk id name summary min-stage effects)
      perk?
      (id perk-id)
      (name perk-name)
      (summary perk-summary)
      (min-stage perk-min-stage)
      (effects perk-effects))

    (define perk-catalog
      (list
       (make-perk 'rending-claws "Rending Claws"
                  "+25% melee power, +10% rival feast" 2
                  '((melee . 1.25) (rival-reward . 1.10)))
       (make-perk 'seismic-tail "Seismic Tail"
                  "+28% tail power, +10% melee power" 2
                  '((tail . 1.28) (melee . 1.10)))
       (make-perk 'thermic-glands "Thermic Glands"
                  "+28% breath power, +12% regen" 2
                  '((breath . 1.28) (regen . 1.12)))
       (make-perk 'titan-hide "Titan Hide"
                  "+25% armor, +18% regen" 2
                  '((armor . 1.25) (regen . 1.18)))
       (make-perk 'predator-stride "Predator Stride"
                  "+20% walk speed, +18% jump height" 2
                  '((walk . 1.20) (jump . 1.18)))
       (make-perk 'voracious-gut "Voracious Gut"
                  "+25% growth rate, -15% alert buildup" 2
                  '((growth . 1.25) (alert-rate . 0.85)))
       (make-perk 'apex-presence "Apex Presence"
                  "-25% alert buildup, +25% rival feast" 3
                  '((alert-rate . 0.75) (rival-reward . 1.25)))
       (make-perk 'meteor-slam "Meteor Slam"
                  "+25% jump height, +18% melee, shockwave slam" 3
                  '((jump . 1.25) (melee . 1.18) (meteor-slam . #t)))
       (make-perk 'void-fins "Void Fins"
                  "+25% space speed, +25% dodge recharge" 4
                  '((space-speed . 1.25) (dodge . 1.25)))
       (make-perk 'molten-core "Molten Core"
                  "+25% breath power, +20% growth, scorched feast" 4
                  '((breath . 1.25) (growth . 1.20) (breath-scorch . #t)))
       (make-perk 'stellar-carapace "Stellar Carapace"
                  "+25% armor, +20% space speed, +20% dodge" 5
                  '((armor . 1.25) (space-speed . 1.20) (dodge . 1.20)))
       (make-perk 'world-eater "World Eater"
                  "+30% growth & feast, +15% attacks, swallow giants" 6
                  '((growth . 1.30) (rival-reward . 1.30)
                    (melee . 1.15) (breath . 1.15) (world-eater . #t)))
       (make-perk 'glacial-heart "Glacial Heart"
                  "+30% armor, +25% regen" 7
                  '((armor . 1.30) (regen . 1.25)))
       (make-perk 'waking-dread "Waking Dread"
                  "-30% alert buildup, +25% melee, +25% tail" 8
                  '((alert-rate . 0.70) (melee . 1.25) (tail . 1.25)))
       (make-perk 'star-drinker "Star Drinker"
                  "+35% space speed, +35% dodge, +20% growth" 9
                  '((space-speed . 1.35) (dodge . 1.35) (growth . 1.20)))))

    (define (find-perk id)
      (let loop ((ps perk-catalog))
        (cond ((null? ps) #f)
              ((eq? (perk-id (car ps)) id) (car ps))
              (else (loop (cdr ps))))))

    ;; The stage it was picked at, or #f.
    (define (perk-picked-slot prog id)
      (let ((slots (%prog-stage-perks prog)))
        (let loop ((i 0))
          (cond ((= i perk-slots) #f)
                ((eq? (vector-ref slots i) id) (+ i 2))
                (else (loop (+ i 1)))))))

    ;; Deterministic Fisher-Yates draw of up to 3 distinct unpicked perks valid for `stage`.
    ;; Pure: does not mutate `prog`.
    (define (molt-choices prog stage seed)
      (if (not (valid-stage? stage))
          '()
          (let* ((pool (filter-list
                        (lambda (p)
                          (and (<= (perk-min-stage p) stage)
                               (not (perk-picked-slot prog (perk-id p)))))
                        perk-catalog))
                 (n (length pool))
                 (want (min 3 n))
                 (vec (list->vector pool))
                 (h0 (mix (+ (mix (normalize-seed seed)) (* 7919 stage)))))
            (let loop ((i 0) (h h0) (out '()))
              (if (>= i want)
                  (reverse out)
                  (let* ((h1 (mix (+ h (* 31 (+ i 1)))))
                         (j (+ i (pos-mod h1 (- n i))))
                         (picked (vector-ref vec j)))
                    (vector-set! vec j (vector-ref vec i))
                    (vector-set! vec i picked)
                    (loop (+ i 1) h1 (cons picked out))))))))

    ;; Validates stage, perk existence, min-stage, and uniqueness across different stage slots.
    ;; Replaces the perk in the same stage slot cleanly if already occupied.
    (define (pick-perk! prog stage id)
      (let ((p (and (symbol? id) (find-perk id))))
        (if (or (not (valid-stage? stage))
                (not p)
                (> (perk-min-stage p) stage)
                (let ((existing-stage (perk-picked-slot prog id)))
                  (and existing-stage (not (= existing-stage stage)))))
            #f
            (begin
              (vector-set! (%prog-stage-perks prog) (- stage 2) id)
              #t))))

    (define (reset-perks! prog)
      (let ((slots (%prog-stage-perks prog)))
        (do ((i 0 (+ i 1))) ((= i perk-slots) #t)
          (vector-set! slots i #f))))

    (define (stage-perk prog stage)
      (if (not (valid-stage? stage))
          #f
          (let ((id (vector-ref (%prog-stage-perks prog) (- stage 2))))
            (and id (find-perk id)))))

    (define (chosen-perks prog)
      (let ((slots (%prog-stage-perks prog)))
        (let loop ((i (- perk-slots 1)) (out '()))
          (if (< i 0)
              out
              (let ((id (vector-ref slots i)))
                (loop (- i 1) (if id (cons (find-perk id) out) out)))))))

    (define numeric-bonus-keys
      '(melee tail breath jump walk armor regen growth alert-rate dodge space-speed rival-reward))

    (define flag-bonus-keys
      '(meteor-slam breath-scorch world-eater))

    (define (perk-bonuses prog)
      (let* ((nums (map (lambda (k) (cons k 1.0)) numeric-bonus-keys))
             (flags (map (lambda (k) (cons k #f)) flag-bonus-keys))
             (result
              (let fold-perks ((ps (chosen-perks prog)) (ns nums) (fs flags))
                (if (null? ps)
                    (cons ns fs)
                    (let fold-eff ((effs (perk-effects (car ps))) (ns ns) (fs fs))
                      (if (null? effs)
                          (fold-perks (cdr ps) ns fs)
                          (let* ((k (caar effs))
                                 (v (cdar effs)))
                            (if (boolean? v)
                                (fold-eff (cdr effs) ns
                                          (alist-set fs k (or (alist-ref fs k #f) v)))
                                (fold-eff (cdr effs)
                                          (alist-set ns k (* (alist-ref ns k 1.0) v))
                                          fs)))))))))
        (let* ((ns (car result))
               (fs (cdr result))
               (armor (alist-ref ns 'armor 1.0)))
          (append ns (list (cons 'damage-taken (/ 1.0 armor))) fs))))

    ;; -- Diegetic world quests & planet affinity ---------------------------------------------
    (define-record-type <quest>
      (make-quest id title goal description reward-summary affinity-deltas reward-effects)
      quest?
      (id quest-id)
      (title quest-title)
      (goal quest-goal)
      (description quest-description)
      (reward-summary quest-reward-summary)
      (affinity-deltas %quest-affinity-deltas)
      (reward-effects %quest-reward-effects))

    (define quest-catalog
      (list
       (make-quest 'rival-challenge "Rival's Challenge" 2
                   "Answer and defeat 2 planetary rivals in combat"
                   "Feared by planet (-15% alert), +15% growth, +20% rival feast, +10% melee"
                   '((fear . 2))
                   '((growth . 1.15) (rival-reward . 1.20) (alert-rate . 0.85) (melee . 1.10)))
       (make-quest 'ancient-monolith "Ancient Monolith" 3
                   "Awaken 3 ancient monoliths across the world"
                   "Awakened monolith (+15% perk power), +10% growth, +12% breath/armor/regen"
                   '((reverence . 1))
                   '((growth . 1.10) (perk-power . 1.15) (breath . 1.12) (armor . 1.12) (regen . 1.12)))
       (make-quest 'dying-forest "Dying Forest" 4
                   "Restore 4 blighted groves without burning them"
                   "Worshiped by planet (-25% alert), +20% growth, +25% regen"
                   '((reverence . 2))
                   '((growth . 1.20) (regen . 1.25) (alert-rate . 0.75)))
       (make-quest 'orbital-signal "Orbital Signal" 3
                   "Trace 3 orbital transmissions to their source"
                   "Fought by orbit (+15% alert), +12% growth, +25% space speed, +20% dodge"
                   '((hostility . 2))
                   '((growth . 1.12) (space-speed . 1.25) (dodge . 1.20) (alert-rate . 1.15)))))

    (define (quest-index id)
      (case id
        ((rival-challenge)  0)
        ((ancient-monolith) 1)
        ((dying-forest)     2)
        ((orbital-signal)   3)
        (else #f)))

    (define (find-quest id)
      (let loop ((qs quest-catalog))
        (cond ((null? qs) #f)
              ((eq? (quest-id (car qs)) id) (car qs))
              (else (loop (cdr qs))))))

    (define (make-planet-quests)
      (let ((v (make-vector 4 #f)))
        (do ((i 0 (+ i 1))) ((>= i 4) v)
          (vector-set! v i (vector 'idle 0)))))

    (define (find-planet-quests prog planet)
      (let ((pair (assoc planet (%prog-quests prog))))
        (and pair (cdr pair))))

    (define (ensure-planet-quests! prog planet)
      (or (find-planet-quests prog planet)
          (let ((v (make-planet-quests)))
            (%prog-quests-set! prog (cons (cons planet v) (%prog-quests prog)))
            v)))

    (define (quest-state prog qid . rest)
      (let ((idx (quest-index qid))
            (planet (if (pair? rest) (car rest) 0)))
        (if (not idx)
            #f
            (let ((qvec (find-planet-quests prog planet)))
              (if qvec (vector-ref (vector-ref qvec idx) 0) 'idle)))))

    (define (quest-progress prog qid . rest)
      (let ((idx (quest-index qid))
            (planet (if (pair? rest) (car rest) 0)))
        (if (not idx)
            0
            (let ((qvec (find-planet-quests prog planet)))
              (if qvec (vector-ref (vector-ref qvec idx) 1) 0)))))

    (define (quest-complete? prog qid . rest)
      (let ((planet (if (pair? rest) (car rest) 0)))
        (eq? (quest-state prog qid planet) 'complete)))

    (define (activate-quest! prog qid . rest)
      (let ((idx (quest-index qid))
            (planet (if (pair? rest) (car rest) 0)))
        (if (not idx)
            #f
            (let* ((qvec (ensure-planet-quests! prog planet))
                   (entry (vector-ref qvec idx)))
              (if (eq? (vector-ref entry 0) 'idle)
                  (begin
                    (vector-set! entry 0 'active)
                    #t)
                  #f)))))

    ;; Optional delta defaults to 1; optional planet defaults to 0.
    ;; Returns #t iff this call transitioned the quest to 'complete.
    (define (advance-quest! prog qid . rest)
      (let ((idx (quest-index qid))
            (q (find-quest qid))
            (delta (if (pair? rest) (car rest) 1))
            (planet (if (and (pair? rest) (pair? (cdr rest))) (cadr rest) 0)))
        (if (or (not idx) (not q) (not (number? delta)) (<= delta 0))
            #f
            (let* ((qvec (ensure-planet-quests! prog planet))
                   (entry (vector-ref qvec idx)))
              (if (eq? (vector-ref entry 0) 'complete)
                  #f
                  (let* ((goal (quest-goal q))
                         (next (min goal (+ (vector-ref entry 1) delta)))
                         (done? (>= next goal)))
                    (vector-set! entry 1 next)
                    (vector-set! entry 0 (if done? 'complete 'active))
                    done?))))))

    ;; Derived directly from completed quests on `planet`, guaranteeing idempotency.
    (define (planet-affinity prog . rest)
      (let ((planet (if (pair? rest) (car rest) 0))
            (qvec (find-planet-quests prog (if (pair? rest) (car rest) 0))))
        (let loop ((qs quest-catalog)
                   (rev 0) (fear 0) (host 0)
                   (done '())
                   (mods '((growth . 1.0)
                           (perk-power . 1.0)
                           (alert-rate . 1.0)
                           (regen . 1.0)
                           (melee . 1.0)
                           (breath . 1.0)
                           (armor . 1.0)
                           (space-speed . 1.0)
                           (dodge . 1.0)
                           (rival-reward . 1.0))))
          (if (null? qs)
              (let ((stance (cond ((and (= rev 0) (= fear 0) (= host 0)) 'neutral)
                                  ((and (>= rev fear) (>= rev host)) 'worshiped)
                                  ((>= fear host) 'feared)
                                  (else 'fought)))
                    (armor (alist-ref mods 'armor 1.0)))
                (append (list (cons 'planet planet)
                              (cons 'stance stance)
                              (cons 'completed (reverse done))
                              (cons 'reverence rev)
                              (cons 'fear fear)
                              (cons 'hostility host))
                        mods
                        (list (cons 'damage-taken (/ 1.0 armor)))))
              (let* ((q (car qs))
                     (qid (quest-id q))
                     (idx (quest-index qid))
                     (complete? (and qvec (eq? (vector-ref (vector-ref qvec idx) 0) 'complete))))
                (if (not complete?)
                    (loop (cdr qs) rev fear host done mods)
                    (let* ((ad (%quest-affinity-deltas q))
                           (next-rev (+ rev (alist-ref ad 'reverence 0)))
                           (next-fear (+ fear (alist-ref ad 'fear 0)))
                           (next-host (+ host (alist-ref ad 'hostility 0)))
                           (next-mods
                            (let apply-effs ((effs (%quest-reward-effects q)) (m mods))
                              (if (null? effs)
                                  m
                                  (let ((k (caar effs)) (v (cdar effs)))
                                    (apply-effs (cdr effs)
                                                (alist-set m k (* (alist-ref m k 1.0) v))))))))
                      (loop (cdr qs) next-rev next-fear next-host (cons qid done) next-mods))))))))

    ;; Combines perk bonuses scaled by planet `perk-power` with planet quest modifiers.
    (define (effective-bonuses prog . rest)
      (let* ((planet (if (pair? rest) (car rest) 0))
             (pb (perk-bonuses prog))
             (pa (planet-affinity prog planet))
             (pp (alist-ref pa 'perk-power 1.0))
             (nums (map (lambda (k)
                          (let* ((base (alist-ref pb k 1.0))
                                 (scaled (if (>= base 1.0)
                                             (+ 1.0 (* (- base 1.0) pp))
                                             (max 0.25 (- 1.0 (* (- 1.0 base) pp)))))
                                 (qmod (alist-ref pa k 1.0)))
                            (cons k (* scaled qmod))))
                        numeric-bonus-keys))
             (armor (alist-ref nums 'armor 1.0))
             (flags (map (lambda (k) (cons k (alist-ref pb k #f))) flag-bonus-keys)))
        (append nums (list (cons 'damage-taken (/ 1.0 armor))) flags)))

    ;; -- Save data ---------------------------------------------------------------------------
    ;; ((skills (claws 3) ...) (perks (2 titan-hide) ...) (quests (0 dying-forest active 1) ...))
    ;; Empty perk slots and idle quests are left out.
    (define planet-count 6)

    (define (progression->sexp prog)
      (list (cons 'skills (map (lambda (sk) (list sk (skill-uses prog sk))) skill-list))
            (cons 'perks
                  (let loop ((stage stage-count) (out '()))
                    (if (< stage 2)
                        out
                        (let ((p (stage-perk prog stage)))
                          (loop (- stage 1) (if p (cons (list stage (perk-id p)) out) out))))))
            (cons 'quests
                  (let loop ((planet (- planet-count 1)) (out '()))
                    (if (< planet 0)
                        out
                        (loop (- planet 1)
                              (append
                               (filter-list
                                (lambda (e) (not (eq? (list-ref e 2) 'idle)))
                                (map (lambda (q)
                                       (let ((qid (quest-id q)))
                                         (list planet qid (quest-state prog qid planet)
                                               (quest-progress prog qid planet))))
                                     quest-catalog))
                               out)))))))

    ;; Runs `restore!` on every entry, stopping with #f at the first one it refuses.
    (define (restore-all? restore! xs)
      (and (list? xs)
           (let loop ((xs xs))
             (or (null? xs)
                 (and (restore! (car xs)) (loop (cdr xs)))))))

    (define (entry-of-length? e n) (and (list? e) (= (length e) n)))

    ;; Builds a new progression from untrusted data, or returns #f if any of it is invalid.
    (define (sexp->progression sexp)
      (let ((prog (make-progression)))
        (define (restore-skill! e)
          (and (entry-of-length? e 2)
               (memq (car e) skill-list)
               (exact-integer? (cadr e))
               (>= (cadr e) 0)
               (begin (vector-set! (%prog-skills prog) (skill-index (car e)) (cadr e)) #t)))
        (define (restore-perk! e)
          (and (entry-of-length? e 2)
               (exact-integer? (car e))
               (not (stage-perk prog (car e)))
               (pick-perk! prog (car e) (cadr e))))
        (define (restore-quest! e)
          (and (entry-of-length? e 4)
               (let ((planet (list-ref e 0)) (q (find-quest (list-ref e 1)))
                     (state (list-ref e 2)) (progress (list-ref e 3)))
                 (and (exact-integer? planet) (<= 0 planet (- planet-count 1))
                      q
                      (eq? (quest-state prog (quest-id q) planet) 'idle)
                      (exact-integer? progress)
                      (case state
                        ((active) (and (>= progress 0) (< progress (quest-goal q))))
                        ((complete) (= progress (quest-goal q)))
                        (else #f))
                      (let ((entry (vector-ref (ensure-planet-quests! prog planet) (quest-index (quest-id q)))))
                        (vector-set! entry 0 state)
                        (vector-set! entry 1 progress)
                        #t)))))
        (and (entry-of-length? sexp 3)
             (pair? (list-ref sexp 0)) (pair? (list-ref sexp 1)) (pair? (list-ref sexp 2))
             (equal? (map car sexp) '(skills perks quests))
             (let ((skills (cdr (list-ref sexp 0))))
               (and (restore-all? restore-skill! skills)
                    (= (length skills) (length skill-list))
                    (restore-all? (lambda (sk) (assq sk skills)) skill-list)))
             (restore-all? restore-perk! (cdr (list-ref sexp 1)))
             (restore-all? restore-quest! (cdr (list-ref sexp 2)))
             prog)))))
