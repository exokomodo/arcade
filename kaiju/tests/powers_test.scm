;; The catalog of moves on its own: when each can be had, what it costs, and how saves keep them. learning_test uses
;; every one of them in the real cartridge.
(import (scheme base) (scheme inexact) (check) (kaiju build) (kaiju campaign) (kaiju combat) (kaiju comfort) (kaiju pacing) (kaiju powers) (kaiju progression)
        (kaiju rival) (kaiju save) (kaiju stages) (kaiju starts))

(define (filter ok? xs) (let loop ((xs xs) (out '())) (cond ((null? xs) (reverse out)) ((ok? (car xs)) (loop (cdr xs) (cons (car xs) out))) (else (loop (cdr xs) out)))))
(define (named what m) (string-append (move-name m) " " what))
(define ids (map move-id moves))
(define (rich c) (campaign-add c 'points 1000))

;; -- The catalog ------------------------------------------------------------------------------------------
(let loop ((ids ids)) (when (pair? ids) (check-false "each ID is used once" (memq (car ids) (cdr ids))) (loop (cdr ids))))
(for-each (lambda (basic) (check-false "what it can do from the start isn't for sale" (memq basic ids)))
          '(sprint wall-run jump slam claws standard grab throw eat))
(for-each
 (lambda (m)
   (check-true (named "comes at some stage" m) (<= 1 (move-stage m) stage-count))
   (check-true (named "can be bought or eaten" m) (or (and (move-cost m) (> (move-cost m) 0)) (apex-for (move-ruler m))))
   (check-true (named "opens something" m) (and (memq (move-opens m) '(route activity enemy)) (< 0 (string-length (move-opening m)))))
   (check-true (named "says how" m) (< 0 (string-length (move-how m))))
   (when (move-needs m)
     (check-true (named "builds on one that can be had before it" m)
                 (let ((base (find-move (move-needs m)))) (and (move-cost base) (< (move-stage base) (move-stage m)))))))
 moves)
(define (at-stage n) (filter (lambda (m) (= n (move-stage m))) moves))
(check-equal "Home teaches these, in this order"
             '(air-dash glide crusher ride breath scythe wall-dash whip long-combos four-arms shoulder-charge shockwave second-dash rebound roar)
             (apply append (map (lambda (n) (map move-id (at-stage n))) '(1 2 3 4))))
(for-each (lambda (n) (check-true "each later stage has at least two of its own" (>= (length (at-stage n)) 2))) '(5 6 7 8 9))
(for-each (lambda (planet) (check-true "every ruler has one" (ruler-move planet))) '(0 1 2 3 4))
(check-false "the Sleeper has no ruler to eat" (ruler-move 5))
(for-each (lambda (style)
            (unless (eq? style 'standard)
              (check-equal "arms come with their part" (move-stage (find-move style)) (part-stage (find-part 'claws style)))))
          fighting-styles)

;; -- Learning ---------------------------------------------------------------------------------------------
(define c0 (new-campaign))
(check-equal "a hatchling knows none and has no points" '(() 0) (list (campaign-ref c0 'moves) (campaign-ref c0 'points)))
(check-equal "with points to earn" 'points (move-state c0 (find-move 'air-dash) 1))
(let ((c (buy-move (campaign-add c0 'points 12) 'air-dash 1)))
  (check-equal "bought and paid for" '((air-dash) 2) (list (campaign-ref c 'moves) (campaign-ref c 'points)))
  (check-equal "once" '(known #f) (list (move-state c (find-move 'air-dash) 1) (buy-move (rich c) 'air-dash 1))))
(check-equal "not before its stage" '(stage #f) (list (move-state (rich c0) (find-move 'breath) 1) (buy-move (rich c0) 'breath 1)))
(check-equal "nor before what it builds on" '(needs #f) (list (move-state (rich c0) (find-move 'second-dash) 9) (buy-move (rich c0) 'second-dash 9)))
(check-equal "nor what only a ruler has" '(ruler #f) (list (move-state (rich c0) (find-move 'roar) 9) (buy-move (rich c0) 'roar 9)))
(check-false "nor anything else" (buy-move (rich c0) 'flying 9))
(check-equal "the next to save up for" 'air-dash (move-id (next-move c0 1)))
(check-false "is nothing once all are known" (next-move (with-moves-up-to c0 9) 9))

;; Every move can be had at its own stage by someone who has only what came before.
(for-each
 (lambda (m)
   (define before (with-moves-up-to c0 (- (move-stage m) 1)))
   (check-true (named "can be had as soon as it comes" m)
               (if (move-cost m) (buy-move (rich before) (move-id m) (move-stage m)) (ruler-move (move-ruler m)))))
 moves)

;; -- When -------------------------------------------------------------------------------------------------
;; The typical player of the pacing tool gets every one, in its own stage, and something new about every 45 minutes on Home.
(check-true "fights pay less as they get easier" (> (unit-points 7.0 3.0) (unit-points 7.0 14.0) (unit-points 7.0 100.0) 0.0))
(let* ((times (move-times 'typical)) (hours (lambda (m) (/ (cdr (assq (move-id m) times)) 3600.0))))
  (define (stage-end n) (apply + (map (lambda (e) (/ (cdr e) 3600.0)) (let loop ((es (game-estimate 'typical)) (n n)) (if (= n 0) '() (cons (car es) (loop (cdr es) (- n 1))))))))
  (for-each (lambda (m) (check-true (named "comes in its stage" m) (<= (stage-end (- (move-stage m) 1)) (hours m) (+ 0.01 (stage-end (move-stage m)))))) moves)
  (let loop ((last 0.0) (ms (filter (lambda (m) (<= (move-stage m) 4)) moves)))
    (when (pair? ms)
      (check-true (named "isn't long after the one before" (car ms)) (<= (- (hours (car ms)) last) 1.35))
      (loop (hours (car ms)) (cdr ms))))
  (check-true "15 in 12 hours or so" (<= 0.6 (/ (stage-end 4) 15.0) 1.0)))

;; -- Saves ------------------------------------------------------------------------------------------------
(define (save-with c height) (make-save-data 7 0 height default-build 100.0 '() (make-progression) '() (make-comfort) c))
(define all (campaign-add (with-moves-up-to c0 9) 'points 12.5))
(check-equal "saves keep moves and points" all (save-data-campaign (sexp->save (save->sexp (save-with all 2.0)))))
(check-equal "and forgetting one" #f (campaign-marked? (campaign-unmark all 'moves 'glide) 'moves 'glide))
;; A save from before there was anything to learn has no `points`. It could do all this already, so it still can.
(define (without-points sexp)
  (map (lambda (e) (if (and (pair? e) (eq? (car e) 'campaign)) (filter (lambda (e) (not (and (pair? e) (eq? (car e) 'points)))) e) e)) sexp))
(let ((old (save-data-campaign (sexp->save (without-points (save->sexp (save-with c0 50.0)))))))
  (check-equal "an older save knows what comes by its stage" (campaign-ref (with-moves-up-to c0 3) 'moves) (campaign-ref old 'moves))
  (check-equal "and has points to earn" 0 (campaign-ref old 'points)))
(let ((sexp (save->sexp (save-with c0 50.0))))
  (check-false "debt is refused" (sexp->save (map (lambda (e) (if (and (pair? e) (eq? (car e) 'campaign)) (map (lambda (e) (if (and (pair? e) (eq? 'points (car e))) '(points -1) e)) e) e)) sexp))))
(for-each
 (lambda (id)
   (let ((stage (stage-of (stage-start id))) (c (save-data-campaign (start-save id 1 (make-comfort)))))
     (check-equal "a start knows what the stages before it teach" (campaign-ref (with-moves-up-to c0 (- stage 1)) 'moves) (campaign-ref c 'moves))
     (check-true "and how to use its arms" (or (eq? 'standard (build-claws (save-data-build (start-save id 1 (make-comfort)))))
                                               (knows-move? c (build-claws (save-data-build (start-save id 1 (make-comfort)))))))))
 start-ids)
(check-done)
