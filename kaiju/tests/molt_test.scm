;; Growing in the real cartridge: molts, what the HUD says about growth, rewards, and food that never runs out.
(import (scheme base) (scheme inexact) (scheme load) (check) (kaiju sphere) (kaiju stages) (kaiju growth) (kaiju comfort))
(load "kaiju/tests/driver.scm")

(define texts '())
(define boxes '())
(set! km/text (lambda (s . rest) (set! texts (cons s texts))))
(set! km/rect (lambda box (set! boxes (cons box boxes))))
(define (redraw!) (set! texts '()) (set! boxes '()) (km-draw))
(define (any? ok? xs) (and (pair? xs) (or (ok? (car xs)) (any? ok? (cdr xs)))))
(define (drawn? part) (set! message-until 0.0) (redraw!) (any? (lambda (t) (has? t part)) texts))
;; A pale box over the whole screen.
(define (flash?)
  (redraw!)
  (any? (lambda (b) (and (= (list-ref b 2) (km/width)) (= (list-ref b 3) (km/height)) (= (list-ref b 4) 255))) boxes))
(define saves 0)
(set! autosave! (lambda () (set! saves (+ saves 1)) #t))
(define (alone! h)
  (grow-to! h) (set! last-stage (stage-of h)) (set! meal 0.0) (set! units '()) (set! alert 0.0) (set! rival #f)
  (set! next-rival (+ now 1e6)) (set! health 100.0) (set! airborne? #f) (set! gained-at -100.0))
(define usual (* 0.3 0.35 0.35 0.35)) ; the volume of a usual meal, in cubed body heights

;; -- Molts -------------------------------------------------------------------------------------------
(for-each
 (lambda (n)
   (define name (string-upcase (symbol->string (stage-named n))))
   (alone! (* 0.999 (stage-start (stage-named n))))
   (set! health 40.0) (set! shake 0.0) (set! hitstop 0.0) (set! last-sfx-tag #f) (set! saves 0)
   (claim-reward! 'discovery 1.0)
   (km-update (/ 1.0 60.0))
   (let ((said (string-append "MOLT! STAGE " (number->string n) ": " name)))
     (check-equal "announced by number and name" said (substring message 0 (min (string-length message) (string-length said)))))
   (check-equal "heals" 100.0 health)
   (check-true "shakes, freezes, and bursts" (and (> shake 0.5) (> hitstop 0.0) (pair? shards)))
   (check-equal "roars" 'roar last-sfx-tag)
   (check-equal "saves" 1 saves)
   (check-true "flashes" (flash?)))
 '(2 3 4))
(toggle-reduced-motion! comfort)
(check-false "but not with reduced motion" (flash?))
(toggle-reduced-motion! comfort)
(run! 2 '())
(check-false "and only for a moment" (flash?))

;; -- The HUD -----------------------------------------------------------------------------------------
(alone! 1.8)
(check-true "nothing done yet" (drawn? "0.00%"))
(check-false "and nothing eaten" (drawn? "+"))
(alone! (sqrt (* 6.0 40.0)))
(check-true "halfway" (drawn? "50.00%"))
(set! health 50.0)
(feed! (* 5.0 usual height height height))
(check-true "a meal heals" (> health 50.0))
(let ((one gained))
  (check-true "the last meal is shown" (and (> one 0.0) (drawn? "+0.")))
  (feed! (* 5.0 usual height height height))
  (check-near "quick bites add up" (* 2.0 one) gained))
(set! now (+ now 4.0))
(check-false "then it goes away" (drawn? "+"))
(set! height max-height)
(check-true "nothing is left to molt into at the end" (and (drawn? "GROWTH") (drawn? "100.00%")))

;; -- Rewards -----------------------------------------------------------------------------------------
(define (progress-from act!)
  (alone! 100.0)
  (let ((before (stage-progress height))) (act!) (- (stage-progress height) before)))
(check-near "at once" (share-of 'mission) (progress-from (lambda () (claim-reward! 'mission 1.0))))
(check-near "and shown" (share-of 'mission) gained)
(check-near "a first discovery" (share-of 'discovery) (progress-from (lambda () (wake-landmark! (car (current-landmarks))))))
(check-near "a world quest" (share-of 'mission) (progress-from (lambda () (advance-world-quest! 'rival-challenge 2))))
(define (devour! apex) (lambda () (set! rival (make-rival frame 100.0 apex)) (devour-rival!)))
(set! prog (make-progression))
(advance-quest! prog 'rival-challenge 2 here) ; finished already, so it gives nothing now
(check-near "a ruler" (share-of 'ruler) (progress-from (devour! (apex-for 0))))
(set! prog (make-progression))
(check-near "a rival" (share-of 'rival) (progress-from (devour! #f)))

;; -- Food --------------------------------------------------------------------------------------------
(set! enemies-frozen? #t)
(set! hurt! (lambda args #f))
;; Every world has worthwhile food in sight, from arriving there to leaving.
(reset-run!) ; the kaiju above have eaten everything around the egg
(for-each
 (lambda (i from to)
   (set-foot-on! i)
   (for-each
    (lambda (h)
      (alone! h)
      (check-true "at least a usual meal in sight"
                  (<= 1.0 (let loop ((ns things) (sum 0.0))
                            (cond ((null? ns) sum)
                                  ((food? (node-thing (car ns))) (loop (cdr ns) (+ sum (portions h (volume (car ns))))))
                                  (else (loop (cdr ns) sum)))))))
    (list from (sqrt (* from to)) (* 0.99 to))))
 '(0 4 1 2 5) '(1.8 1250.0 12.5e3 125e3 1.25e6) '(1250.0 12.5e3 125e3 1.25e6 12.5e6))
;; A kaiju larger than the planet never runs out: what it ate comes back under it.
(for-each
 (lambda (i h)
   (define (graze!) (set! meal 0.0) (let ((was height)) (run! 1 '(119)) (+ meal (- (/ height was) 1.0))))
   (set-foot-on! i)
   (alone! h)
   (check-true "eats its fill" (> (graze!) 0.0))
   (graze!)
   (set! now (+ now 61.0))
   (check-true "and again a minute later" (> (graze!) 0.0)))
 '(0) '(30e3))
(check-done)
