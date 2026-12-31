;; The pacing tool, against a small made-up campaign whose hours are known, and the real one.
(import (scheme base) (scheme inexact) (check)
        (kaiju campaign) (kaiju growth) (kaiju pacing) (kaiju solar) (kaiju sphere) (kaiju world))

(define (within-1%? expected actual) (< (abs (- actual expected)) (* 0.01 expected)))
(define (has? text part)
  (let loop ((i 0)) (and (<= (+ i (string-length part)) (string-length text))
                         (or (string=? part (substring text i (+ i (string-length part)))) (loop (+ i 1))))))

;; -- The made-up campaign -------------------------------------------------------------------------
;; Each meal is 1% growth and there are 6 a minute, so eating doubles height every ln 2 / 0.001 = 693
;; seconds. A mission doubles it at once, after 5 minutes on the way, eating, and 10 that aren't.
(define table
  '((meals-a-minute 6.0 6.0 12.0)
    (food-height 0.3 0.3 0.3)
    (food-bulk 0.3 0.3 0.3)
    (growth-perks 0 0 0)
    (travel-minutes 5.0 5.0 5.0)
    ((share mission) 1.0 1.0 1.0) ((minutes mission) 10.0 10.0 10.0)
    ((share race) 0.0 0.5 1.0) ((minutes race) 5.0 5.0 5.0)))
(define (snack height volume bonus) 0.01)
(define (nothing height volume bonus) 0.0)
(define (doubles height bonuses) 2.0)
(define (no-growth height bonuses) 1.0)
(define double (/ (log 2.0) 0.001))
(define (made-up . activities)
  (list (make-stage 'street 3.6 0 1e9 snack '())
        (make-stage 'rooftops 14.4 0 1e9 snack activities)))
(define (seconds stages player) (map cdr (estimate stages player table)))

(let ((times (seconds (made-up (make-activity 'mission 1 doubles #f)) 'story)))
  (check-true "one doubling by eating" (within-1%? double (car times)))
  (check-true "two, with one from a mission" (within-1%? (+ double 600.0) (cadr times)))
  (check-true "the total" (within-1%? (+ double double 600.0) (total-seconds (estimate (made-up (make-activity 'mission 1 doubles #f)) 'story table)))))
(let ((stages (made-up (make-activity 'race 2 no-growth #f))))
  (check-true "the story skips what is optional" (within-1%? (* 2.0 double) (cadr (seconds stages 'story))))
  (check-true "the typical player does half" (within-1%? (+ 300.0 (* 2.0 double)) (cadr (seconds stages 'typical))))
  (check-true "the last does everything, and eats twice as fast" (within-1%? (+ 600.0 double) (cadr (seconds stages 'everything)))))

;; Time belongs to the stage the height is in, as in the game's own record.
(let ((times (seconds (list (make-stage 'street 3.6 0 1e9 snack (list (make-activity 'mission 1 (lambda (h b) 4.0) #f)
                                                                      (make-activity 'mission 1 no-growth #f)))
                            (make-stage 'rooftops 7.2 0 1e9 snack '())) 'story)))
  (check-true "until the first mission ends" (within-1%? 900.0 (car times)))
  (check-true "then the next stage's, even if there is more to do" (within-1%? 900.0 (cadr times))))

;; A stage with nothing to eat never ends, and nothing after it is reached.
(let ((stuck (estimate (list (make-stage 'street 3.6 0 1e9 snack '()) (make-stage 'rooftops 14.4 0 1e9 nothing '())
                             (make-stage 'skyline 30.0 0 1e9 snack '())) 'story table)))
  (check-true "the first is fine" (within-1%? double (cdar stuck)))
  (check-equal "stuck" '(#f #f) (map cdr (cdr stuck)))
  (check-false "so there is no total" (total-seconds stuck)))

;; Digestion limits a feast, by the game's own rule: 1.1% a second.
(check-true "nobody grows faster than they digest"
            (within-1%? (/ (log 2.0) 0.011) (car (seconds (list (make-stage 'street 3.6 0 1e9 (lambda (h v b) 1.0) '())) 'story))))
;; Food is no taller than the tallest thing around.
(let ((seen 0.0))
  (seconds (list (make-stage 'street 3.6 0 0.5 (lambda (h v b) (set! seen (max seen v)) 0.01) '())) 'story)
  (check-near "the largest meal" (* 0.3 0.125) seen))

;; -- The real one -----------------------------------------------------------------------------------
(check-equal "the game's stages" campaign-stages (map stage-name game-stages))
(check-equal "boundaries match what saves record" (cdr campaign-stages)
             (map (lambda (s) (campaign-stage (stage-top s))) (reverse (cdr (reverse game-stages)))))
(check-equal "it ends at full size" max-height (stage-top (car (reverse game-stages))))
(for-each
 (lambda (s)
   (for-each (lambda (a)
               (for-each (lambda (player)
                           (check-true "a share" (<= 0.0 (assumed assumptions (list 'share (activity-kind a)) player) 1.0))
                           (check-true "minutes" (< 0.0 (assumed assumptions (list 'minutes (activity-kind a)) player))))
                         players))
             (stage-activities s)))
 game-stages)
(define radius (planet-radius))
(for-each (lambda (player)
            (let ((total (total-seconds (game-estimate player))))
              (check-true "every player finishes" (and total (> total 0.0)))))
          players)
(check-equal "it leaves the current world alone" radius (planet-radius))
(let ((report (pacing-report)))
  (for-each (lambda (part) (check-true part (has? report part)))
            '("STAGE" "STORY" "TYPICAL" "EVERYTHING" "STREET" "SPACE" "TOTAL")))

;; The tallest food each stage counts on stands in its world, in cells of level 5 or larger.
(for-each
 (lambda (name)
   (let* ((s (let loop ((ss game-stages)) (if (eq? name (stage-name (car ss))) (car ss) (loop (cdr ss)))))
          (body (solar-body-ref (planet->solar-idx (stage-planet s)))) (tallest 0.0))
     (use-planet-radius! (body-radius body))
     (visit-world (make-world 1 (body-look body) (body-theme body)) #(0.0 1.0 0.0) pi 4 1000000
                  (lambda (n) #f)
                  (lambda (n) (set! tallest (max tallest (thing-full-height (node-thing n))))))
     (check-true (string-append (symbol->string name) " has food that tall") (<= (stage-food s) tallest (* 1.6 (stage-food s))))))
 '(street pelagia ember frost sleeper))

;; -- The rules it shares with the game ----------------------------------------------------------------
(check-near "a meal at 8 m" (/ (* 0.4 100.0) (* 3.0 512.0)) (meal-growth 8.0 100.0 1.0))
(check-near "worth more with a bonus" (* 2.0 (meal-growth 50.0 100.0 1.0)) (meal-growth 50.0 100.0 2.0))
(check-near "bonuses only stretch the growth" 1.5 (devour-growth 1.25 2.0))
(check-equal "growth stops at the top" max-height (grow max-height 2.0))

;; -- The command --------------------------------------------------------------------------------------
(define (run args) (call-with-values (lambda () (run-pacing args)) list))
(check-equal "no arguments: the report" (list 0 (pacing-report)) (run '()))
(check-equal "help" 0 (car (run '("--help"))))
(check-true "says how to run it" (has? (cadr (run '("-h"))) "bazel run //kaiju:pacing"))
(check-equal "anything else is refused" 2 (car (run '("fast"))))
(check-done)
