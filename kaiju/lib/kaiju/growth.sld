;; How the kaiju grows: what food is worth, how fast it is digested, and what the big rewards give.
;; The game and the pacing tool both use these. The numbers are in (kaiju stages), and the ones in
;; (kaiju tuning) stretch them.
(define-library (kaiju growth)
  (export portions meal-growth rock-growth add-meal digest reward-growth grow height-after-defeat growth->share)
  (import (scheme base) (scheme inexact) (only (kaiju sphere) min-height max-height) (kaiju stages) (only (kaiju tuning) tuned))
  (begin
    ;; A usual meal is 0.35 body heights tall, and fills 0.3 of a cube that size.
    (define usual-height 0.35)
    (define usual-volume (* 0.3 usual-height usual-height usual-height))
    ;; How many usual meals `volume` is. The same food is worth less as the kaiju outgrows it, with the
    ;; square of its size, until a usual meal would be taller than anything in the world. From there on
    ;; the largest things still count as one, so there is always something worth eating.
    (define (portions height volume)
      (let ((h (min height (/ (stage-food-at height) usual-height))))
        (expt (/ volume (* usual-volume h h h)) (/ 2.0 3.0))))

    ;; Growth is a fraction of height. A stage takes a set number of usual meals.
    (define (portion-growth height count) (/ (* (tuned 'nutrition) count (stage-span height)) (stage-meals-at height)))
    (define (meal-growth height volume bonus) (portion-growth height (* bonus (portions height volume))))
    (define (rock-growth height bonus) (portion-growth height bonus)) ; an asteroid is one usual meal, whatever its size

    ;; A meal is growth waiting to happen. The stomach holds a share of a stage, and digesting has a top
    ;; speed, so not even a feast gets through a stage much faster than it should take.
    (define (add-meal meal more height) (max meal (min (* (tuned 'stomach) (stage-span height)) (+ meal more))))
    ;; Returns growth now and the meal left.
    (define (digest meal dt height)
      (let ((now (min meal (/ (* (tuned 'digestion) dt (stage-span height)) (stage-seconds-at height)))))
        (values now (- meal now))))

    ;; What a big reward multiplies height by, at once and on top of a full stomach. It is a fixed share
    ;; of the stage, times `scale`.
    (define (reward-growth kind height scale) (exp (* (share-of kind) scale (stage-span height))))
    (define (grow height mult) (min max-height (* height mult)))
    ;; Losing never drops a stage.
    (define (height-after-defeat height)
      (max min-height (stage-start (stage-named (stage-of height))) (/ height (reward-growth 'defeat height 1.0))))

    ;; Growth as a share of the stage, for the HUD.
    (define (growth->share growth height) (/ growth (stage-span height)))))
