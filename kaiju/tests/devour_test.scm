;; The rules for eating worlds, and whether there are enough of them.
(import (scheme base) (scheme inexact) (check) (kaiju sphere) (kaiju space) (kaiju solar) (kaiju campaign) (kaiju stages) (kaiju growth) (kaiju devour))

;; -- Three steps -----------------------------------------------------------------------------------
(check-true "2 to 5 minutes, with room for interruptions" (<= 120.0 eat-seconds 240.0))
(check-equal "in order" '(crack crack tear tear swallow swallow) (map eat-step '(0.0 44.9 45.0 89.9 90.0 135.0)))
(check-near "how far through one" 0.5 (step-share 67.5))
(check-near "all of the last" 1.0 (step-share eat-seconds))
(check-near "it stops when done" eat-seconds (eat-more 134.9 1.0))
(check-near "a blow sets it back" 66.0 (eat-less 70.0 4.0))
(check-near "but never undoes a step" 45.0 (eat-less 46.0 4.0))
(check-near "left alone, it heals all the way" 0.0 (eat-heal 0.5 1.0))
(check-equal "even past a step" 'crack (eat-step (eat-heal 45.0 1.0)))
(check-equal "the core is smaller than the world" '(#t #t #f) (map (lambda (done) (= 10.0 (world-solid done 10.0))) '(0.0 50.0 100.0)))
(let ((out (normalize #(1.0 2.0 -0.5))))
  (for-each (lambda (turn)
              (for-each (lambda (tilt)
                          (let ((way (defense-from out turn tilt))) (check-near "a direction" 1.0 (dot way way)) (check-true "from outside, not through the world" (> (dot way out) 0.49))))
                        '(0.0 0.5 1.0)))
            '(0.0 0.3 0.8)))

;; -- The worlds --------------------------------------------------------------------------------------
(define (all) (let loop ((i (- (solar-body-count) 1)) (out '())) (if (< i 0) out (loop (- i 1) (cons i out)))))
(define (radius s) (body-radius (solar-body-ref s)))
(check-equal "Home's moon at 10.7 km, Home at 26.7, and so on" '(10667 26667 266667 2666667 26666667 266666667)
             (map (lambda (s) (exact (round (eat-height (radius s))))) '(0 1 2 3 4 5)))
(check-true "a full-size kaiju can eat any of them" (< (eat-height (apply max (map radius (all)))) max-height))
(check-true "saves know every world"
            (entries->campaign (campaign->entries (let loop ((is (all)) (c (new-campaign))) (if (null? is) c (loop (cdr is) (campaign-mark c 'eaten-planets (car is))))))))
(check-false "and no others" (entries->campaign (campaign->entries (campaign-mark (new-campaign) 'eaten-planets (solar-body-count)))))
(check-equal "every one past the Sleeper is worth the trip once it can be eaten" #t
             (let loop ((s landable-count)) (or (= s (solar-body-count)) (and (< (abs (- (body-arrive-height (solar-body-ref s)) (eat-height (radius s)))) 1.0) (loop (+ s 1))))))

;; Worlds alone, each as soon as it can be eaten, are enough for all of the last stage, even with Ember gone already.
(define (feast spared)
  (let loop ((h (stage-start 'space)) (left (list-tail (all) 4)))
    (let ((next (let find ((ss left)) (cond ((null? ss) #f) ((and (not (memv (car ss) spared)) (<= (eat-height (radius (car ss))) h)) (car ss)) (else (find (cdr ss)))))))
      (if (or (not next) (= next 5)) h
          (loop (grow h (reward-growth 'world h 1.0)) (let drop ((ss left)) (if (= (car ss) next) (cdr ss) (cons (car ss) (drop (cdr ss))))))))))
(check-true "enough to grow to the Sleeper's size" (>= (feast '()) (eat-height (radius 5))))
(check-true "even sparing Frost" (>= (feast '(4)) (eat-height (radius 5))))
(check-true "one is a large share of a stage" (>= (share-of 'world) (share-of 'mission)))

;; Debris stays put.
(let ((rocks (debris-of 5 7 #(1e6 0.0 0.0) 1e5)))
  (check-true "plenty" (> (length rocks) 8))
  (for-each (lambda (r)
              (let ((d (add (rock-at r) #(-1e6 0.0 0.0))))
                (check-true "around where it was" (< (sqrt (dot d d)) 1.6e5))
                (check-false "not adrift" (rock-loose? r))))
            rocks)
  (check-equal "the same each time" (map rock->list rocks) (map rock->list (debris-of 5 7 #(1e6 0.0 0.0) 1e5))))
(check-done)
