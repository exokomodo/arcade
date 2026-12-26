;; The record of one run, from hatching to victory: counters, marks, and its saved form.
(import (scheme base) (check) (kaiju campaign))

(define c0 (new-campaign))
(check-equal "first run" 0 (campaign-ref c0 'cycle))
(check-equal "starts at home" '(0) (campaign-ref c0 'visited))
(check-false "not won yet" (campaign-ref c0 'won))
(check-equal "New Game+ count" 2 (campaign-ref (new-campaign 2) 'cycle))

;; Updates return a new campaign, and a mark counts once.
(define c1 (campaign-mark (campaign-mark (campaign-add (campaign-add c0 'rivals 1) 'time 61.5) 'visited 2) 'visited 2))
(check-equal "counts" 1 (campaign-ref c1 'rivals))
(check-equal "planets counted once" 2 (length (campaign-ref c1 'visited)))
(check-true "marked" (campaign-marked? c1 'visited 2))
(check-false "not marked" (campaign-marked? c1 'rulers 2))
(check-equal "the original is unchanged" 0 (campaign-ref c0 'rivals))
(check-true "won" (campaign-ref (campaign-win c1) 'won))

;; Saved form.
(check-equal "round trip" (campaign-win c1) (entries->campaign (campaign->entries (campaign-win c1))))
(define (with key . value)
  (map (lambda (e) (if (eq? (car e) key) (cons key value) e)) (campaign->entries c1)))
(for-each
 (lambda (bad) (check-false "damaged entries are refused" (entries->campaign bad)))
 (list '() '((cycle 0)) 'junk
       (with 'cycle -1) (with 'cycle 1.5) (with 'time -1.0) (with 'time "long") (with 'time +nan.0)
       (with 'rivals 'many) (with 'rivals) (with 'visited '(0 9)) (with 'visited '(0 0)) (with 'rulers 5)
       (with 'won 1)))

;; Each New Game+ gets another solar system.
(let loop ((i 0) (seed 7) (seen '()))
  (when (< i 20)
    (check-true "seeds are exact" (exact-integer? seed))
    (check-false "seeds don't repeat" (memv seed seen))
    (loop (+ i 1) (next-seed seed) (cons seed seen))))
(check-true "odd seeds work" (and (exact-integer? (next-seed 0)) (exact-integer? (next-seed -5))
                                  (not (= (next-seed 0) 0))))

(check-equal "short time" "0:05" (format-time 5.4))
(check-equal "minutes" "12:07" (format-time 727.0))
(check-equal "hours" "2:03:09" (format-time 7389.9))
(check-done)
