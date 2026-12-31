;; Missions: what they ask for, when a step is finished or failed, and the missions themselves, which are plain data.
;; The game says what happens and where the kaiju is, puts the enemies out, and goes back to a checkpoint.
(define-library (kaiju mission)
  (export make-mission mission-id mission-title mission-planet mission-stage mission-place mission-after mission-points mission-steps mission-ending mission-return
          missions find-mission add-mission! open-missions points-earned
          step-goal step-text step-ref step-reach line-seconds
          begin-task task? task-mission task-index task-step task-count task-clock task-ward task-tell! task-watch! task-wave task-status
          task->list list->task)
  (import (scheme base) (scheme inexact) (only (kaiju campaign) format-time) (kaiju stages))
  (begin
    ;; -- What a mission is ----------------------------------------------------------------------------
    ;; A place is #f, a landmark or district by ID, or (x y) in meters on the plan of the planet's first town.
    (define-record-type <mission>
      (make-mission id title planet stage place after points steps ending)
      mission?
      (id mission-id)
      (title mission-title)
      (planet mission-planet)   ; as in saves: 0 is Home
      (stage mission-stage)     ; it is open from this one on
      (place mission-place)     ; where it starts
      (after mission-after)     ; the mission that has to be finished first, or #f
      (points mission-points)   ; to spend on moves
      (steps mission-steps)
      (ending mission-ending))  ; lines, once it is over
    ;; A step is (goal text (part value) ...). Each one begins at a checkpoint. The goals:
    ;;   reach     come within `reach` meters of `at`, and stand `above` meters up, if it says so
    ;;   eat       `count` things, and destroy as many. `what` lists the kinds that count, or all do without it
    ;;   beat      all `foes`
    ;;   escape    nobody knows where you are any more, and you are `reach` meters from `at`, if it says so
    ;;   survive   `seconds`, which only pass within `reach` meters of `at`, if it says so
    ;;   protect   what is at `at`, for `seconds`. It takes one foe `tough` seconds to ruin it
    ;; For the others, `seconds` is how long there is. The other parts:
    ;;   foes      ((kind meters) ...) who come, from that far away
    ;;   alert     how much trouble it starts with
    ;;   lines     ((radio text) (news text) (shout text) ...). The kaiju never speaks
    (define step-goal car)
    (define step-text cadr)
    (define (step-ref step part default) (let ((p (assq part (cddr step)))) (if p (cadr p) default)))
    (define (step-reach step) (step-ref step 'reach 25.0))
    (define (step-goal-count step) (if (eq? 'beat (step-goal step)) (length (step-ref step 'foes '())) (step-ref step 'count 1)))
    (define (line-seconds line) (+ 1.5 (/ (string-length (cadr line)) 18.0)))
    ;; Where step `i` begins: the last place on the way there.
    (define (mission-return m i)
      (let loop ((steps (mission-steps m)) (i i) (place (mission-place m)))
        (if (or (= i 0) (null? steps)) place (loop (cdr steps) (- i 1) (step-ref (car steps) 'at place)))))

    ;; -- One under way ----------------------------------------------------------------------------------
    (define-record-type <task>
      (%make-task mission index count clock ward)
      task?
      (mission task-mission)
      (index task-index)
      (count task-count task-count-set!) ; eaten, destroyed, or beaten in this step
      (clock task-clock task-clock-set!) ; seconds that count toward its time
      (ward task-ward task-ward-set!))   ; what is left of the thing it protects, from 1 to 0
    (define (begin-task mission index) (%make-task mission index 0 0.0 1.0))
    (define (task-step t) (list-ref (mission-steps (task-mission t)) (task-index t)))

    ;; Something of this kind was eaten (eat), brought down (destroy), or was a foe of this step and fell (beat).
    (define (task-tell! t event kind)
      (let* ((step (task-step t)) (what (step-ref step 'what '())))
        (when (and (eq? event (step-goal step)) (or (null? what) (memq kind what)))
          (task-count-set! t (+ 1 (task-count t))))))

    ;; One frame, with the kaiju `away` meters from the step's place and standing with its head `high` meters up, `hunted?`
    ;; or not, and `besiegers` foes around what it protects. Returns done, why it failed in words, or #f.
    (define (task-watch! t dt away high hunted? besiegers)
      (let* ((step (task-step t)) (goal (step-goal step)) (seconds (step-ref step 'seconds #f)) (inside? (<= away (step-reach step)))
             (over? (lambda () (>= (task-clock t) seconds))))
        (unless (and (eq? goal 'survive) (step-ref step 'at #f) (not inside?)) (task-clock-set! t (+ dt (task-clock t))))
        (when (eq? goal 'protect) (task-ward-set! t (max 0.0 (- (task-ward t) (/ (* dt besiegers) (step-ref step 'tough 30.0))))))
        (cond ((case goal
                 ((reach) (and inside? (>= high (step-ref step 'above 0.0))))
                 ((escape) (and (not hunted?) (or (not (step-ref step 'at #f)) (not inside?))))
                 ((survive) (over?))
                 ((protect) (and (over?) (> (task-ward t) 0.0)))
                 (else (>= (task-count t) (step-goal-count step))))
               'done)
              ((eq? goal 'protect) (and (= 0.0 (task-ward t)) "It is gone."))
              ((and seconds (not (eq? goal 'survive)) (over?)) "Too late.")
              (else #f))))

    ;; The foes to send with `living` of them still about: more waves while it holds out, and otherwise as many as it still
    ;; needs, since some get away.
    (define (task-wave t living)
      (let* ((step (task-step t)) (foes (step-ref step 'foes '())))
        (cond ((> living 0) '())
              ((memq (step-goal step) '(survive protect destroy)) foes)
              ((eq? 'beat (step-goal step)) (list-tail foes (min (task-count t) (length foes))))
              (else '()))))

    ;; For the HUD: how many so far, the time left, or nothing.
    (define (task-status t)
      (let ((step (task-step t)))
        (if (memq (step-goal step) '(eat destroy beat))
            (string-append (number->string (min (task-count t) (step-goal-count step))) "/" (number->string (step-goal-count step)))
            (task-time t))))
    (define (task-time t)
      (let ((seconds (step-ref (task-step t) 'seconds #f))) (if seconds (format-time (ceiling (max 0.0 (- seconds (task-clock t))))) "")))

    ;; For snapshots. The way back returns #f if the game no longer has that step.
    (define (task->list t) (list (mission-id (task-mission t)) (task-index t) (task-count t) (task-clock t) (task-ward t)))
    (define (list->task x)
      (let ((m (find-mission (car x)))) (and m (< (cadr x) (length (mission-steps m))) (apply %make-task m (cdr x)))))

    ;; -- The missions ------------------------------------------------------------------------------------
    ;; Places in the capital are on its plan. It hatches at (-302 -163).
    (define listed
      (list
       (make-mission 'first-night "First Night" 0 'street '(-323.6 -163.2) #f 10
         '((eat "EAT 3 THINGS SMALLER THAN YOU" (count 3)
                (lines ((radio "Any unit near Old Town, we have a noise complaint. Something in the alleys.")
                        (radio "Caller says it came up through a cellar floor. Probably a gas leak."))))
           (reach "GET UP ON A ROOF" (at (-302.0 -111.0)) (reach 35.0) (above 9.0)
                  (lines ((shout "Hey! There is somebody in the bins!")
                          (shout "That is no dog. It went up the wall!"))))
           (escape "LOSE THE POLICE" (alert 2.0) (foes ((police 70.0) (police 100.0)))
                   (lines ((radio "All units, suspect is on the roofs. It looks like a man in a costume.")
                           (radio "Keep eyes on him. He can't hide up there all night.")))))
         '((news "Police say last night's disturbance in Old Town was an escaped animal.")
           (news "The gas company denies that there was a leak.")))
       (make-mission 'the-empty-shell "The Empty Shell" 0 'street '(-257.1 -330.0) 'first-night 15
         '((reach "GET BACK TO WHERE YOU HATCHED" (at (-302.5 -163.2)) (seconds 90.0)
                  (lines ((news "Workers have found the shell of an old boiler under a house in Old Town.")
                          (radio "Truck is on its way. They want that thing out of the cellar tonight."))))
           (protect "KEEP THEM AWAY FROM THE SHELL" (at (-302.5 -163.2)) (seconds 40.0) (tough 45.0) (foes ((police 60.0) (police 90.0)))
                    (lines ((shout "Boilers aren't warm. Why is it warm?")
                            (radio "It is back. It is standing in front of the thing."))))
           (destroy "WRECK 2 POLICE VEHICLES" (count 2) (what (police armed)) (foes ((police 60.0) (armed 80.0))) (alert 1.5)
                    (lines ((radio "Send the vans. Block both ends of the street."))))
           (survive "HOLD YOUR GROUND" (at (-302.5 -163.2)) (reach 90.0) (seconds 30.0) (foes ((armed 60.0) (police 80.0))) (alert 2.0)
                    (lines ((shout "Get inside! Get away from the windows!")
                            (radio "It won't leave. Why won't it leave?"))))
           (beat "BEAT THE HUNTER" (foes ((hunter 60.0)))
                 (lines ((radio "All cars, pull back. The specialist is here. He climbs.")))))
         '((news "Police have called off the search in Old Town. The boiler went to the dump.")
           (shout "Mister, that was never a boiler.")))))
    (define (missions) listed)
    ;; For tests, and for trying one out from the ~ console.
    (define (add-mission! m) (set! listed (append listed (list m))))
    (define (find-mission id) (let loop ((ms listed)) (and (pair? ms) (if (eq? id (mission-id (car ms))) (car ms) (loop (cdr ms))))))

    ;; Those that can be started on `planet` in the stage of that number, with the ones in `finished` done.
    (define (open-missions planet stage finished)
      (keep (lambda (m)
              (and (= planet (mission-planet m)) (>= stage (stage-of (stage-start (mission-stage m)))) (not (memq (mission-id m) finished))
                   (or (not (mission-after m)) (memq (mission-after m) finished))))
            listed))
    (define (keep ok? xs) (cond ((null? xs) '()) ((ok? (car xs)) (cons (car xs) (keep ok? (cdr xs)))) (else (keep ok? (cdr xs)))))
    ;; What finished missions gave in all. Saves only list the missions.
    (define (points-earned finished)
      (apply + (map mission-points (keep (lambda (m) (memq (mission-id m) finished)) listed))))))
