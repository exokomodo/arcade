;; How the kaiju grows: what food is worth, how fast it is digested, and what the big rewards give.
;; The game and the pacing tool both use these.
(define-library (kaiju growth)
  (export add-meal digest meal-growth rock-growth mech-growth devour-growth grow)
  (import (scheme base) (scheme inexact) (only (kaiju sphere) max-height))
  (begin
    (define nutrition 0.4)         ; mass gained per unit of volume eaten at
    (define nutrition-height 8.0)  ; this height
    (define late-nutrition 0.35)   ; how fast that rises with size, and
    (define giant-nutrition 1.9)   ; how much faster past 80 m, where food gets relatively small
    ;; What eating `volume` is worth, as a fraction of height.
    (define (meal-growth height volume bonus)
      (/ (* nutrition bonus (expt (/ height nutrition-height) late-nutrition)
            (expt (max 1.0 (/ height 80.0)) giant-nutrition) volume)
         (* 3.0 height height height)))
    (define rock-growth 0.006)     ; an asteroid is worth this, whatever the size

    ;; A meal is growth waiting to happen, as a fraction of height.
    (define stomach 0.10)
    (define digestion 0.011) ; per second, so nonstop eating triples height in 100 seconds
    (define (add-meal meal more) (min stomach (+ meal more)))
    ;; Returns growth now and the meal left.
    (define (digest meal dt)
      (let ((now (min meal (* digestion dt)))) (values now (- meal now))))

    ;; Growth at once, on top of a full stomach. These multiply height.
    (define mech-growth 1.06)
    ;; A devoured kaiju's reward, with the player's `rival-reward` bonus.
    (define (devour-growth reward bonus) (+ 1.0 (* (- reward 1.0) bonus)))
    (define (grow height mult) (min max-height (* height mult)))))
