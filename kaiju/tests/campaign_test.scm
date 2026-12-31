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

;; The nine stages run from a man's height to the end, and each keeps its own play time.
(check-equal "stages by height"
             '(street street rooftops skyline giant pelagia ember frost sleeper space space)
             (map campaign-stage '(1.8 5.99 6.0 40.0 250.0 1250.0 12.5e3 125e3 1.25e6 12.5e6 267e6)))
(check-equal "every stage is listed" '(street rooftops skyline giant pelagia ember frost sleeper space) campaign-stages)
(define played (campaign-play (campaign-play (campaign-play c0 'street 2.0) 'skyline 5.0) 'street 1.5))
(check-near "time in a stage adds up" 3.5 (stage-seconds played 'street))
(check-near "and is kept apart" 5.0 (stage-seconds played 'skyline))
(check-near "none in an unseen stage" 0.0 (stage-seconds played 'space))
(check-near "the total counts all of it" 8.5 (campaign-ref played 'time))

;; What later tickets fill in starts empty.
(for-each (lambda (key) (check-equal "starts empty" '() (campaign-ref c0 key)))
          '(missions checkpoint moves damage eaten-planets stage-times))
(define full
  (campaign-damage
   (campaign-checkpoint
    (campaign-mark (campaign-mark (campaign-mark played 'missions 'first-night) 'moves 'wall-run) 'eaten-planets 3)
    'the-dam 2)
   '((0 5 1.0 0.0 0.0 0.5) (4 3 0.0 1.0 0.0 1))))
(check-equal "checkpoint" '(the-dam 2) (campaign-ref full 'checkpoint))
(check-equal "a new checkpoint replaces it" '(the-dam 3) (campaign-ref (campaign-checkpoint full 'the-dam 3) 'checkpoint))
(check-equal "or none is left" '() (campaign-ref (campaign-no-checkpoint full) 'checkpoint))
(check-true "learned" (campaign-marked? full 'moves 'wall-run))

;; Saved form.
(check-equal "full round trip" full (entries->campaign (campaign->entries full)))
(check-equal "round trip" (campaign-win c1) (entries->campaign (campaign->entries (campaign-win c1))))
(define (with key . value)
  (map (lambda (e) (if (eq? (car e) key) (cons key value) e)) (campaign->entries c1)))
(for-each
 (lambda (bad) (check-false "damaged entries are refused" (entries->campaign bad)))
 (list '() '((cycle 0)) 'junk
       (with 'cycle -1) (with 'cycle 1.5) (with 'time -1.0) (with 'time "long") (with 'time +nan.0)
       (with 'rivals 'many) (with 'rivals) (with 'visited '(0 9)) (with 'visited '(0 0)) (with 'rulers 6)
       (with 'won 1)
       (with 'missions "x") (with 'missions 4) (with 'missions 'a 'a) (with 'moves 'jump 'jump)
       (with 'checkpoint 'the-dam) (with 'checkpoint 'the-dam -1) (with 'checkpoint 3 3) (with 'checkpoint 'the-dam 1 1)
       (with 'eaten-planets 16) (with 'eaten-planets 1 1)
       (with 'damage '(9 1.0)) (with 'damage '()) (with 'damage 3) (with 'damage '(0 +inf.0)) (with 'damage '(0 hole))
       (map (lambda (e) (if (eq? (car e) 'damage) '(damage . 7) e)) (campaign->entries c1))
       (cons (cons 'damage (vector->list (make-vector (+ max-damage 1) '(0 0 0 0 1.0)))) (campaign->entries c1))
       (with 'damage '(0 1 2 3)) (with 'damage (vector->list (make-vector (+ max-damage-numbers 1) 0)))
       (with 'stage-times '(attic 1.0)) (with 'stage-times '(street -1.0)) (with 'stage-times '(street +nan.0))
       (with 'stage-times '(street)) (with 'stage-times '(street 1.0) '(street 2.0))))

;; Damage is kept within what a save has room for, newest first.
(let* ((hits (lambda (count runs) (let loop ((i 0) (out '())) (if (= i count) out (loop (+ i 1) (cons (append (list 0 0 i 3 i) runs) out))))))
       (many (fit-damage (hits (+ max-damage 100) '(0 1)))) (long (fit-damage (hits 300 (vector->list (make-vector 400 1))))))
  (check-equal "only so many buildings" (list max-damage 0) (list (length many) (list-ref (car many) 4)))
  (check-true "or so many numbers" (< 50 (length long) 100))
  (check-equal "and either loads" (list many long)
               (map (lambda (damage) (campaign-ref (entries->campaign (campaign->entries (campaign-damage c1 damage))) 'damage)) (list many long))))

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
