;; Growth over nine stages: what the table in (kaiju stages) must keep to, and what food is worth.
(import (scheme base) (scheme inexact) (check) (kaiju sphere) (kaiju stages) (kaiju growth) (kaiju tuning))

;; -- The table ---------------------------------------------------------------------------------------
(check-equal "nine stages" '(1 1 2 2 3 4 5 6 7 8 9 9)
             (map stage-of '(1.8 5.99 6.0 39.9 40.0 250.0 1250.0 12.5e3 125e3 1.25e6 12.5e6 267e6)))
(for-each
 (lambda (name)
   (define h (stage-start name))
   (define (note text) (string-append (symbol->string name) " " text))
   (let ((minutes (/ (* 60.0 (stage-hours name)) (/ (stage-span h) (log 2.0)))))
     (check-true (note "doubles every 40 to 105 minutes") (<= 40.0 minutes 105.0)))
   (check-near (note "starts at nothing") 0.0 (stage-progress h))
   ;; Eating without a break, a minute at a time, from here to the next stage.
   (let loop ((h h) (hours 0.0))
     (if (and (= (stage-of h) (stage-of (stage-start name))) (< h max-height))
         (let-values (((now left) (digest (add-meal 0.0 1e9 h) 60.0 h)))
           (loop (grow h (+ 1.0 now)) (+ hours (/ 1.0 60.0))))
         (check-true (note "can't be rushed by eating") (> hours (* 0.85 (stage-hours name))))))
   (check-near (note "gives a ruler's fixed share") (share-of 'ruler) (stage-progress (grow h (reward-growth 'ruler h 1.0))))
   (check-true (note "has a meal in it") (> (meal-growth h (expt (stage-food-at h) 3.0) 1.0) 0.0))
   (check-equal (note "is never lost") (stage-of h) (stage-of (height-after-defeat (* 1.0001 h)))))
 stage-names)
(check-true "losing does cost something" (< 90.0 (height-after-defeat 100.0) 100.0))
(check-true "what counts once gives more than what can be beaten again"
            (> (min (share-of 'mission) (share-of 'ruler)) (max (share-of 'rival) (share-of 'mech) (share-of 'space-kaiju))))
(check-equal "growth stops at the top" max-height (grow max-height 2.0))
(check-near "and is all of the last stage" 1.0 (stage-progress max-height))

;; -- Food --------------------------------------------------------------------------------------------
(check-near "a usual meal" 1.0 (portions 10.0 (* 0.3 3.5 3.5 3.5)))
(let loop ((hs '(2.0 5.0 10.0 30.0 100.0 300.0 500.0)))
  (when (pair? (cdr hs))
    (check-true "the same food is worth less to a larger kaiju" (> (portions (car hs) 5.0) (* 1.9 (portions (cadr hs) 5.0))))
    (loop (cdr hs))))
(check-near "the largest things stay a meal to one that outgrew them all" 1.0 (portions 1200.0 (* 0.3 (expt 180.0 3.0))))
(check-near "bonuses count" (* 2.0 (meal-growth 50.0 100.0 1.0)) (meal-growth 50.0 100.0 2.0))
(let ((full (add-meal 0.0 1e9 50.0)))
  (check-near "a full stomach holds no more" full (add-meal full 1.0 50.0)))
(check-equal "and keeps what it held before the kaiju shrank" 5.0 (add-meal 5.0 1.0 50.0))
(let-values (((now left) (digest 0.001 1e6 50.0)))
  (check-equal "a snack is all used" '(0.001 0.0) (list now left)))
(check-done)
