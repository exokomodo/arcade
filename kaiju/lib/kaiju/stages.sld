;; The nine stages of the campaign, and every number that sets how fast the kaiju grows through them.
;; `bazel run //kaiju:pacing` shows what a change does to the hours.
(define-library (kaiju stages)
  (export stage-names stage-count stage-of stage-named stage-start stage-hours
          stage-food-at stage-meals-at stage-seconds-at stage-span stage-progress share-of)
  (import (scheme base) (scheme inexact) (only (kaiju sphere) min-height max-height))
  (begin
    ;; Name, the height it begins at, the hours it should take a typical player, how tall the largest
    ;; food in its world is, and how many usual meals would fill it with no bonuses and no rewards.
    ;; Saves hold a stage beside its height, so moving a boundary needs a new save version.
    (define stages
      '((street         1.8 3.0 180.0 2650)
        (rooftops       6.0 3.5 180.0 4000)
        (skyline       40.0 3.0 180.0 3450)
        (giant        250.0 2.5 180.0 4150)
        (pelagia     1250.0 4.5 12e3 9500)
        (ember      12500.0 4.5 120e3 9450)
        (frost     125000.0 4.0 1.2e6 11100)
        (sleeper  1250000.0 3.0 12e6 4000)
        (space   12500000.0 3.0 12e6 14000)))
    ;; What big rewards give, and what a defeat costs, as shares of the stage the kaiju is in. Rivals,
    ;; mechs, and space kaiju can be beaten again and again, so they give less than what counts once.
    (define shares
      '((mission . 0.08) (ruler . 0.15) (world . 0.1) (discovery . 0.02)
        (rival . 0.02) (mech . 0.01) (space-kaiju . 0.02) (horror . 0.05)
        (defeat . 0.03)))
    (define (share-of kind) (cdr (assq kind shares)))

    (define stage-names (map car stages))
    (define stage-count (length stages))
    (define (row-start row) (list-ref row 1))
    ;; From 1 to 9.
    (define (stage-of height)
      (let loop ((n 1) (later (cdr stages)))
        (if (or (null? later) (< height (row-start (car later)))) n (loop (+ n 1) (cdr later)))))
    (define (row-at height) (list-ref stages (- (stage-of height) 1)))
    (define (stage-named n) (list-ref stage-names (- n 1)))
    (define (stage-start name) (row-start (assq name stages)))
    (define (stage-hours name) (list-ref (assq name stages) 2))
    (define (stage-food-at height) (list-ref (row-at height) 3))
    (define (stage-meals-at height) (list-ref (row-at height) 4))
    (define (stage-seconds-at height) (* 3600.0 (list-ref (row-at height) 2)))

    ;; Growth multiplies height, so a stage is measured in logarithms: this is all of one, from its
    ;; start to the next. Half of it is half its doublings.
    (define (stage-top n) (if (= n stage-count) max-height (row-start (list-ref stages n))))
    (define (stage-span height)
      (let ((n (stage-of height))) (log (/ (stage-top n) (row-start (list-ref stages (- n 1)))))))
    ;; How far through its stage the kaiju is, from 0 to 1.
    (define (stage-progress height)
      (max 0.0 (min 1.0 (/ (log (/ height (row-start (row-at height)))) (stage-span height)))))))
