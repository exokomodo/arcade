;; Estimates how long the campaign takes. It plays through a list of stages with the game's own growth
;; and reward rules, and with assumptions about how fast people play.
(define-library (kaiju pacing)
  (export players assumptions assumed
          make-stage stage-name stage-top stage-planet stage-food stage-activities
          make-activity activity-kind
          game-stages estimate move-times total-seconds game-estimate pacing-report run-pacing pad)
  (import (scheme base) (scheme char) (scheme inexact)
          (kaiju growth) (only (kaiju map) landmark-kinds landmark-quest-kind) (kaiju progression)
          (only (kaiju campaign) new-campaign campaign-ref campaign-add campaign-mark) (kaiju powers)
          (only (kaiju mission) missions mission-id points-earned) (only (kaiju tuning) tuned)
          (only (kaiju sphere) min-height max-height) (kaiju stages)
          (only (kaiju rival) apex-for reward)
          (only (kaiju encounter) make-encounter encounter-reward))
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
        (points-a-minute             0.25   0.35     0.5)   ; toward moves, from beating the army while walking around
        ;; How much of each kind of activity they do, and how long one takes with its retries. Nobody eats meanwhile.
        ((share mission)             1.0    1.0      1.0)
        ((minutes mission)          10.0   12.0     14.0)
        ((share ruler)               1.0    1.0      1.0)
        ((minutes ruler)             4.0    4.0      4.0)
        ((share trip)                1.0    1.0      1.0)
        ((minutes trip)              1.0    1.25     1.5)
        ((share world)               0.0    1.0      1.0)   ; the ones they once lived on, and Home's moon
        ((minutes world)             3.0    3.5      4.0)   ; to eat it, with what defends it
        ((share far-world)           0.4    0.5      1.0)   ; the ones around the Sleeper, and Frost
        ((minutes far-world)         3.0    3.5      4.0)
        ((share rival)               0.0    0.5      1.0)
        ((minutes rival)             2.0    2.0      2.0)
        ((share mech)                0.0    0.5      1.0)
        ((minutes mech)              1.5    1.5      1.5)
        ((share space-kaiju)         0.0    0.5      1.0)
        ((minutes space-kaiju)       1.5    1.5      1.5)
        ((share horror)              0.35   0.7      1.0)
        ((minutes horror)            4.0    4.0      5.0)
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
    ;; There are only two missions yet, so world quests give as much as one until #230 and later write the rest.
    (define home 0)
    (define ember 1)
    (define frost 2)
    (define pelagia 4)
    (define sleeper 5)
    (define (asteroid-meal height volume bonus) (rock-growth height bonus))

    (define (nothing height bonuses) 1.0)
    ;; A reward for beating something `scale` times as good as the usual one.
    (define (beaten kind scale)
      (lambda (height bonuses) (reward-growth kind height (* scale (bonus-ref bonuses 'rival-reward)))))
    (define (once kind) (lambda (height bonuses) (reward-growth kind height 1.0)))
    (define ruler (make-activity 'ruler 1 (once 'ruler) 'rival-challenge))
    (define (rivals count) (make-activity 'rival count (beaten 'rival (reward 1.0 1.0)) 'rival-challenge))
    (define (mechs count) (make-activity 'mech count (once 'mech) #f))
    (define (space-kaiju count)
      (make-activity 'space-kaiju count (beaten 'space-kaiju (encounter-reward (make-encounter 'nebula-leviathan #(0.0 0.0 0.0) 1.0))) 'orbital-signal))
    (define usual-points (/ (points-earned (map mission-id (missions))) (length (missions)))) ; what a mission gives
    (define (missions-of count) (make-activity 'mission count (once 'mission) #f))
    (define world (make-activity 'world 1 (once 'world) #f)) ; one that is small enough to eat by then
    (define far-worlds (make-activity 'far-world 11 (once 'world) #f))
    (define horrors (make-activity 'horror 6 (beaten 'horror 1.0) #f))
    (define trip (make-activity 'trip 1 nothing 'orbital-signal))
    ;; A planet's landmarks, from one place in its catalog up to another.
    (define (landmarks planet from to)
      (map (lambda (kind) (make-activity 'landmark 1 (once 'discovery) (landmark-quest-kind kind)))
           (slice (landmark-kinds planet) from to)))
    (define (slice xs from to) (vector->list (list->vector xs) from to))
    (define (world-activities planet)
      (append (list trip (space-kaiju 1) (rivals 2)) (landmarks planet 0 6) (if (apex-for planet) (list ruler) '())))

    ;; The names, heights, and food come from (kaiju stages).
    (define (game-stage name planet meal activities)
      (let ((later (cdr (memq name stage-names))))
        (make-stage name (if (pair? later) (stage-start (car later)) max-height) planet (stage-food-at (stage-start name)) meal activities)))
    (define game-stages
      (list (game-stage 'street home meal-growth (cons (missions-of 2) (landmarks home 0 1)))
            (game-stage 'rooftops home meal-growth (landmarks home 1 3))
            (game-stage 'skyline home meal-growth (cons (rivals 2) (landmarks home 3 5)))
            (game-stage 'giant home meal-growth (append (list (rivals 2) (mechs 2)) (landmarks home 5 6) (list ruler)))
            (game-stage 'pelagia pelagia meal-growth (append (list (mechs 2) world) (world-activities pelagia)))
            (game-stage 'ember ember meal-growth (cons world (world-activities ember)))
            (game-stage 'frost frost meal-growth (append (list world) (world-activities frost) (list ruler))) ; and the Prime Progenitor
            (game-stage 'sleeper sleeper meal-growth (cons world (world-activities sleeper)))
            (game-stage 'space sleeper asteroid-meal (list trip (space-kaiju 3) far-worlds horrors))))

    ;; -- The estimate ----------------------------------------------------------------------------
    ;; The perks that speed up growth, by when they can be picked.
    (define growth-perks '((2 . voracious-gut) (4 . molten-core) (6 . world-eater)))
    (define finest 0.002) ; growth in one step of the estimate
    (define hopeless (/ 1.0 3.6e6)) ; growth a second at which a stage takes thousands of hours

    ;; ((stage . seconds) ...), with #f for a stage that never ends and those after it. A player does
    ;; their share of a stage's activities, then eats until it ends. As in the game's own record, time
    ;; counts toward the stage the height is in, whatever is left to do in an earlier one.
    (define (estimate stages player table) (let-values (((times learned) (play-through stages player table))) times))
    ;; ((move . seconds) ...) for the game's campaign, by when this player learns each one. They buy whichever is next in
    ;; the catalog, as soon as they can.
    (define (move-times player) (let-values (((times learned) (play-through game-stages player assumptions))) learned))
    (define (play-through stages player table)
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
      (define campaign (new-campaign))
      (define learned '())
      (define next #f) ; the move it saves up for
      (define (index-now)
        (let loop ((ss stages) (i 0))
          (if (or (null? (cdr ss)) (< height (stage-top (car ss)))) i (loop (cdr ss) (+ i 1)))))
      (define (refresh! planet)
        (set! old-stage (stage-of height))
        (set! next (next-move campaign old-stage))
        (when (and (pair? perks-left) (>= old-stage (caar perks-left)))
          (pick-perk! prog (caar perks-left) (cdar perks-left))
          (set! perks-left (cdr perks-left))
          (refresh! planet))
        (set! bonuses (effective-bonuses prog planet)))
      (define (learn! c id)
        (set! campaign c)
        (set! learned (cons (cons id (apply + (vector->list times))) learned))
        (set! next (next-move campaign (stage-of height))))
      (define (earn! points)
        (set! campaign (campaign-add campaign 'points points))
        (when (and next (>= (campaign-ref campaign 'points) (move-cost next)))
          (learn! (buy-move campaign (move-id next) (stage-of height)) (move-id next))
          (earn! 0)))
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
               (dt (min seconds (cond ((> rate 0.0) (max 0.5 (/ finest rate))) ((> stomach 0.0) 1.0) (else seconds))))
               (i (index-now)))
          (vector-set! times i (+ dt (vector-ref times i)))
          (when eating?
            (record-use! prog 'feast (* meals-a-second dt))
            (earn! (* dt (/ (guess 'points-a-minute) 60.0))))
          (let-values (((growth left) (digest (add-meal stomach (* rate dt) height) dt height)))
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
        (earn! (if (eq? 'mission (activity-kind activity)) usual-points (points-for (activity-kind activity))))
        (let ((m (and (eq? 'ruler (activity-kind activity)) (ruler-move (stage-planet stage)))))
          (when (and m (not (knows-move? campaign (move-id m)))) (learn! (campaign-mark campaign 'moves (move-id m)) (move-id m))))
        (when (and (activity-quest activity) (advance-quest! prog (activity-quest activity) 1 (stage-planet stage)))
          (set! height (grow height (reward-growth 'mission height 1.0)))
          (earn! (points-for 'mission)))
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
            (values (reverse out) (reverse learned))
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
    ;; Hours per stage and in total, for each player, next to the target in (kaiju stages).
    (define (pacing-report)
      (let ((columns (map game-estimate players)))
        (string-append
         "Hours of play, by the game's growth rules and the assumptions in kaiju/lib/kaiju/pacing.sld:\n\n"
         (line "STAGE" (append (map label players) '("TARGET")))
         (apply string-append
                (map (lambda (stage)
                       (line (label stage) (append (map (lambda (times) (hours-text (cdr (assq stage times)))) columns)
                                               (list (hours-text (* 3600.0 (stage-hours stage)))))))
                     (map stage-name game-stages)))
         (line "TOTAL" (append (map (lambda (times) (hours-text (total-seconds times))) columns)
                               (list (hours-text (* 3600.0 (apply + (map stage-hours stage-names))))))))))

    ;; -- The command -----------------------------------------------------------------------------
    (define usage
      "Usage: bazel run //kaiju:pacing\n\nPrints how many hours the campaign takes, for three kinds of player. It takes no arguments.\nTo change how fast they play, edit `assumptions` in kaiju/lib/kaiju/pacing.sld.\n")
    ;; Returns an exit code and what to print.
    (define (run-pacing args)
      (cond ((null? args) (values 0 (pacing-report)))
            ((member (car args) '("-h" "--help")) (values 0 usage))
            (else (values 2 (string-append "Unknown argument: " (car args) "\n\n" usage)))))))
