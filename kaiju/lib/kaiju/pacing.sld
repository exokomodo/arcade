;; Estimates how long the campaign takes. It plays through a list of stages with the game's own growth
;; and reward rules, and with assumptions about how fast people play.
(define-library (kaiju pacing)
  (export players assumptions assumed
          make-stage stage-name stage-top stage-planet stage-food stage-activities
          make-activity activity-kind
          game-stages estimate total-seconds game-estimate pacing-report run-pacing pad)
  (import (scheme base) (scheme char) (scheme inexact)
          (kaiju growth) (only (kaiju map) landmark-kinds landmark-quest-kind) (kaiju progression)
          (only (kaiju tuning) tuned)
          (only (kaiju sphere) min-height max-height stage-of natural-size-on)
          (only (kaiju rival) apex-for prime-progenitor apex-scale reward)
          (only (kaiju encounter) make-encounter encounter-reward)
          (only (kaiju solar) solar-body-ref body-nutrition body-radius planet->solar-idx))
  (begin
    ;; -- Assumptions ---------------------------------------------------------------------------
    ;; Guesses, to be corrected from real play. The dev menu shows real time next to the estimate.
    (define players '(story typical everything))
    (define assumptions
      '(;;                          story  typical  everything
        (meals-a-minute              6.0   10.0     12.0)   ; while walking around or on the way to something
        (food-height                 0.3    0.35     0.35)  ; of a usual meal, in body heights
        (food-bulk                   0.3    0.3      0.3)   ; its volume, in cubes of its own height
        (growth-perks                0      1        3)     ; how many of the perks that speed up growth they pick
        (travel-minutes              2.0    2.5      3.0)   ; to get to each activity
        ;; How much of each kind of activity they do, and how long one takes with its retries. Nobody eats meanwhile.
        ((share mission)             1.0    1.0      1.0)
        ((minutes mission)          10.0   12.0     14.0)
        ((share ruler)               1.0    1.0      1.0)
        ((minutes ruler)             4.0    4.0      4.0)
        ((share trip)                1.0    1.0      1.0)
        ((minutes trip)              1.0    1.25     1.5)
        ((share rival)               0.0    0.5      1.0)
        ((minutes rival)             2.0    2.0      2.0)
        ((share mech)                0.0    0.5      1.0)
        ((minutes mech)              1.5    1.5      1.5)
        ((share space-kaiju)         0.0    0.5      1.0)
        ((minutes space-kaiju)       1.5    1.5      1.5)
        ((share landmark)            0.0    0.5      1.0)
        ((minutes landmark)          0.25   0.5      0.5)))
    (define (assumed table key player)
      (list-ref (cdr (or (assoc key table) (error "Nothing is assumed about this" key)))
                (- (length players) (length (memq player players)))))

    ;; -- What a campaign is made of --------------------------------------------------------------
    ;; `planet` is where quests count. Food is up to `food` meters tall, and (meal height volume bonus)
    ;; is the growth it is worth.
    (define-record-type <stage>
      (make-stage name top planet food meal activities)
      stage?
      (name stage-name) (top stage-top) (planet stage-planet) (food stage-food) (meal stage-meal)
      (activities stage-activities))
    ;; (growth height bonuses) is what one multiplies height by. `quest` is the one it advances, or #f.
    (define-record-type <activity>
      (make-activity kind count growth quest)
      activity?
      (kind activity-kind) (count activity-count) (growth activity-growth) (quest activity-quest))

    ;; -- The game's campaign ---------------------------------------------------------------------
    ;; There are no missions yet.
    (define home 0)
    (define ember 1)
    (define frost 2)
    (define pelagia 4)
    (define sleeper 5)
    (define (planet-meal planet)
      (let ((nutrition (body-nutrition (solar-body-ref (planet->solar-idx planet)))) (size (size-of planet)))
        (lambda (height volume bonus) (meal-growth (/ height size) (/ volume (expt size 3)) (* nutrition bonus)))))
    (define (size-of planet) (natural-size-on (body-radius (solar-body-ref (planet->solar-idx planet)))))
    (define (asteroid-meal height volume bonus) (* rock-growth bonus))

    (define (nothing height bonuses) 1.0)
    (define (devour kind count scale)
      (make-activity kind count
                     (lambda (height bonuses)
                       (devour-growth (reward (* scale height) height) (bonus-ref bonuses 'rival-reward)))
                     'rival-challenge))
    (define (ruler planet) (devour 'ruler 1 (apex-scale (apex-for planet))))
    (define (rivals count) (devour 'rival count 1.0))
    (define (mechs count) (make-activity 'mech count (lambda (height bonuses) mech-growth) #f))
    (define (space-kaiju count)
      (make-activity 'space-kaiju count
                     (lambda (height bonuses)
                       (let-values (((mult meal) (encounter-reward (make-encounter 'nebula-leviathan 0.0 0.0) height))
                                    ((bonus) (bonus-ref bonuses 'rival-reward)))
                         (* (devour-growth mult bonus) (+ 1.0 (* meal bonus)))))
                     'orbital-signal))
    (define trip (make-activity 'trip 1 nothing 'orbital-signal))
    ;; A planet's landmarks, from one place in its catalog up to another.
    (define (landmarks planet from to)
      (map (lambda (kind) (make-activity 'landmark 1 nothing (landmark-quest-kind kind)))
           (slice (landmark-kinds planet) from to)))
    (define (slice xs from to) (vector->list (list->vector xs) from to))
    (define (world-activities planet)
      (append (list trip (space-kaiju 1) (rivals 2)) (landmarks planet 0 6) (if (apex-for planet) (list (ruler planet)) '())))
    ;; About as tall as things get on worlds past Home.
    (define (world-food planet) (* 120.0 (size-of planet)))

    ;; `food` is how tall the largest rocks on that planet get.
    (define game-stages
      (list (make-stage 'street 6.0 home 180.0 (planet-meal home) (landmarks home 0 1))
            (make-stage 'rooftops 40.0 home 180.0 (planet-meal home) (landmarks home 1 3))
            (make-stage 'skyline 250.0 home 180.0 (planet-meal home) (cons (rivals 2) (landmarks home 3 5)))
            (make-stage 'giant 1250.0 home 180.0 (planet-meal home) (append (list (rivals 2) (mechs 2)) (landmarks home 5 6) (list (ruler home))))
            (make-stage 'pelagia 12500.0 pelagia (world-food pelagia) (planet-meal pelagia) (cons (mechs 2) (world-activities pelagia)))
            (make-stage 'ember 125000.0 ember (world-food ember) (planet-meal ember) (world-activities ember))
            (make-stage 'frost 1250000.0 frost (world-food frost) (planet-meal frost)
                        (append (world-activities frost) (list (devour 'ruler 1 (apex-scale prime-progenitor)))))
            (make-stage 'sleeper 12500000.0 sleeper (world-food sleeper) (planet-meal sleeper) (world-activities sleeper))
            (make-stage 'space max-height sleeper 0.0 asteroid-meal (list trip (space-kaiju 3)))))

    ;; -- The estimate ----------------------------------------------------------------------------
    ;; The perks that speed up growth, by when they can be picked.
    (define growth-perks '((2 . voracious-gut) (4 . molten-core) (6 . world-eater)))
    (define finest 0.002) ; growth in one step of the estimate
    (define hopeless (/ 1.0 3.6e6)) ; growth a second at which a stage takes thousands of hours

    ;; ((stage . seconds) ...), with #f for a stage that never ends and those after it. A player does
    ;; their share of a stage's activities, then eats until it ends. As in the game's own record, time
    ;; counts toward the stage the height is in, whatever is left to do in an earlier one.
    (define (estimate stages player table)
      (define (guess key) (assumed table key player))
      (define meals-a-second (/ (guess 'meals-a-minute) 60.0))
      (define food-height (guess 'food-height))
      (define food-bulk (guess 'food-bulk))
      (define perks-left (slice growth-perks 0 (guess 'growth-perks)))
      (define times (make-vector (length stages) 0.0))
      (define prog (make-progression))
      (define height min-height)
      (define stomach 0.0)
      (define bonuses #f)
      (define old-stage 0)
      (define (index-now)
        (let loop ((ss stages) (i 0))
          (if (or (null? (cdr ss)) (< height (stage-top (car ss)))) i (loop (cdr ss) (+ i 1)))))
      (define (refresh! planet)
        (set! old-stage (stage-of height))
        (when (and (pair? perks-left) (>= old-stage (caar perks-left)))
          (pick-perk! prog (caar perks-left) (cdar perks-left))
          (set! perks-left (cdr perks-left))
          (refresh! planet))
        (set! bonuses (effective-bonuses prog planet)))
      ;; Growth a second from eating here.
      (define (appetite stage)
        (let ((tall (min (stage-food stage) (* food-height height))))
          (* meals-a-second
             ((stage-meal stage) height (* food-bulk tall tall tall)
                                 (* (mastery-bonus prog 'feast) (bonus-ref bonuses 'growth))))))
      ;; Up to `seconds` of play. Returns how long it was.
      (define (step! stage seconds eating?)
        (unless (= old-stage (stage-of height)) (refresh! (stage-planet stage)))
        (let* ((rate (if eating? (appetite stage) 0.0))
               (dt (min seconds (cond ((> rate 0.0) (max 0.5 (/ finest (min rate (tuned 'digestion))))) ((> stomach 0.0) 1.0) (else seconds))))
               (i (index-now)))
          (vector-set! times i (+ dt (vector-ref times i)))
          (when eating? (record-use! prog 'feast (* meals-a-second dt)))
          (let-values (((growth left) (digest (add-meal stomach (* rate dt)) dt)))
            (set! stomach left)
            (set! height (grow height (+ 1.0 growth))))
          dt))
      (define (pass! stage minutes eating?)
        (let loop ((left (* 60.0 minutes)))
          (when (> left 0.0) (loop (- left (step! stage left eating?))))))
      (define (do! stage activity)
        (pass! stage (guess 'travel-minutes) #t)
        (pass! stage (guess (list 'minutes (activity-kind activity))) #f)
        (set! height (grow height ((activity-growth activity) height bonuses)))
        (when (activity-quest activity) (advance-quest! prog (activity-quest activity) 1 (stage-planet stage)))
        (refresh! (stage-planet stage)))
      ;; Shares add up over a stage, so half of six landmarks is three.
      (define (do-all! stage)
        (let loop ((as (stage-activities stage)) (owed '()))
          (when (pair? as)
            (let* ((a (car as)) (kind (activity-kind a)) (before (assq kind owed))
                   (due (+ (if before (cdr before) 0.0) (* (activity-count a) (guess (list 'share kind)))))
                   (whole (exact (floor due))))
              (do ((i 0 (+ i 1))) ((= i whole)) (do! stage a))
              (loop (cdr as) (cons (cons kind (- due whole)) owed))))))
      ;; Returns whether the stage ends.
      (define (eat-up! stage)
        (cond ((>= height (stage-top stage)) #t)
              ((and (< (appetite stage) hopeless) (= stomach 0.0)) #f)
              (else (step! stage 3600.0 #t) (eat-up! stage))))
      (define reached ; how many stages end
        (let loop ((ss stages) (n 0))
          (if (null? ss)
              n
              (begin
                (refresh! (stage-planet (car ss)))
                (do-all! (car ss))
                (if (eat-up! (car ss)) (loop (cdr ss) (+ n 1)) n)))))
      (let loop ((ss stages) (i 0) (out '()))
        (if (null? ss)
            (reverse out)
            (loop (cdr ss) (+ i 1) (cons (cons (stage-name (car ss)) (and (< i reached) (vector-ref times i))) out)))))

    ;; Seconds in all, or #f if some stage never ends.
    (define (total-seconds times)
      (let loop ((ts times) (sum 0.0))
        (cond ((null? ts) sum) ((cdar ts) (loop (cdr ts) (+ sum (cdar ts)))) (else #f))))
    (define (game-estimate player) (estimate game-stages player assumptions))

    ;; -- The report ------------------------------------------------------------------------------
    ;; Spaces come first with a negative width.
    (define (pad text width)
      (let ((spaces (make-string (max 0 (- (abs width) (string-length text))) #\space)))
        (if (< width 0) (string-append spaces text) (string-append text spaces))))
    (define (hours-text seconds)
      (if seconds
          (let* ((hundredths (exact (round (/ seconds 36.0)))) (part (modulo hundredths 100)))
            (string-append (number->string (quotient hundredths 100)) (if (< part 10) ".0" ".") (number->string part)))
          "NEVER"))
    (define (label id) (string-upcase (symbol->string id)))
    (define (line name cells)
      (string-append (pad name 10) (apply string-append (map (lambda (c) (pad c -12)) cells)) "\n"))
    ;; Hours per stage and in total, for each player.
    (define (pacing-report)
      (let ((columns (map game-estimate players)))
        (string-append
         "Hours of play, by the game's growth rules and the assumptions in kaiju/lib/kaiju/pacing.sld:\n\n"
         (line "STAGE" (map label players))
         (apply string-append
                (map (lambda (stage)
                       (line (label stage) (map (lambda (times) (hours-text (cdr (assq stage times)))) columns)))
                     (map stage-name game-stages)))
         (line "TOTAL" (map (lambda (times) (hours-text (total-seconds times))) columns)))))

    ;; -- The command -----------------------------------------------------------------------------
    (define usage
      "Usage: bazel run //kaiju:pacing\n\nPrints how many hours the campaign takes, for three kinds of player. It takes no arguments.\nTo change how fast they play, edit `assumptions` in kaiju/lib/kaiju/pacing.sld.\n")
    ;; Returns an exit code and what to print.
    (define (run-pacing args)
      (cond ((null? args) (values 0 (pacing-report)))
            ((member (car args) '("-h" "--help")) (values 0 usage))
            (else (values 2 (string-append "Unknown argument: " (car args) "\n\n" usage)))))))
