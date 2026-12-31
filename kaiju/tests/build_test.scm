(import (scheme base) (scheme inexact) (check) (kaiju build))

;; Default build invariants: zero cost, stage 1, neutral 1.0 multipliers, original green skin.
(let ((st (build-stats default-build)))
  (check-equal "default cost" 0 (build-cost default-build))
  (check-equal "default min stage" 1 (build-min-stage default-build))
  (check-true "default valid at stage 1" (build-valid? default-build 1))
  (check-equal "default skin matches original"
               '#(#(92 122 74) #(150 150 98) #(66 92 58) #(226 120 52))
               (build-skin default-build))
  (check-near "walk" 1.0 (stats-walk st))
  (check-near "jump" 1.0 (stats-jump st))
  (check-near "damage-taken" 1.0 (stats-damage-taken st))
  (check-near "rival-melee-taken" 1.0 (stats-rival-melee-taken st))
  (check-near "claw-power" 1.0 (stats-claw-power st))
  (check-near "claw-reach" 1.0 (stats-claw-reach st))
  (check-near "tail-power" 1.0 (stats-tail-power st))
  (check-near "tail-reach" 1.0 (stats-tail-reach st))
  (check-near "slam-power" 1.0 (stats-slam-power st))
  (check-near "slam-reach" 1.0 (stats-slam-reach st))
  (check-near "swing-speed" 1.0 (stats-swing-speed st))
  (check-near "eat-reach" 1.0 (stats-eat-reach st))
  (check-near "breath-power" 1.0 (stats-breath-power st))
  (check-near "breath-length" 1.0 (stats-breath-length st))
  (check-near "breath-width" 1.0 (stats-breath-width st))
  (check-near "breath-drain" 1.0 (stats-breath-drain st))
  (check-near "breath-refill" 1.0 (stats-breath-refill st))
  (check-near "breath-nutrition" 0.6 (stats-breath-nutrition st))
  (check-false "no frost slow" (stats-frost-slow? st))
  (check-false "no glide" (stats-glide? st))
  (check-near "regen" 1.0 (stats-regen st))
  (check-near "alert-rate" 1.0 (stats-alert-rate st))
  (check-near "space-speed" 1.0 (stats-space-speed st))
  (check-near "dodge-rate" 1.0 (stats-dodge-rate st)))

;; Proportion clamping and immutable updates.
(let* ((fat (build-with-prop default-build 'bulk 9.0))
       (thin (build-with-prop default-build 'bulk -2.0))
       (long-tail (build-with-prop default-build 'tail 5.0))
       (short-tail (build-with-prop default-build 'tail 0.1))
       (painted (build-with-paint default-build 'hide -1)))
  (check-near "bulk upper clamp" 1.4 (build-bulk fat))
  (check-near "bulk lower clamp" 0.7 (build-bulk thin))
  (check-near "tail upper clamp" 1.5 (build-tail long-tail))
  (check-near "tail lower clamp" 0.6 (build-tail short-tail))
  (check-near "default unchanged" 1.0 (build-bulk default-build))
  (check-false "changed build differs" (build-equal? default-build fat))
  (check-true "equal to itself" (build-equal? fat (build-with-prop default-build 'bulk 1.4)))
  (check-equal "negative paint wraps" (- (vector-length hide-palette) 1) (build-hide-idx painted)))

;; Stage complexity budgets.
(check-equal "stage 1 budget" 6 (stage-budget 1))
(check-equal "stage 2 budget" 9 (stage-budget 2))
(check-equal "stage 3 budget" 12 (stage-budget 3))
(check-equal "stage 4 budget" 15 (stage-budget 4))
(check-equal "stage 5 budget" 15 (stage-budget 5))

;; Stage gating, budget gating, and swap affordability.
(check-false "wings locked at stage 1" (can-equip? default-build 'back 'wings 1))
(check-true "wings allowed at stage 2" (can-equip? default-build 'back 'wings 2))
(check-false "four-arms locked at stage 2" (can-equip? default-build 'claws 'four-arms 2))
(check-true "four-arms allowed at stage 3" (can-equip? default-build 'claws 'four-arms 3))
(let* ((b1 (build-with-part
            (build-with-part
             (build-with-part default-build 'tail-tip 'club) ; 2
             'back 'shell)                                  ; 2
            'stance 'sprinter)))                            ; 2 -> total 6 (at stage 1 cap)
  (check-equal "at stage 1 cap" 6 (build-cost b1))
  (check-true "valid at cap" (build-valid? b1 1))
  (check-false "extra cost rejected at cap" (can-equip? b1 'crest 'horns 1))
  (check-true "same-cost swap allowed at cap" (can-equip? b1 'stance 'quad 1))
  (check-false "adding frost over cap fails" (can-equip? b1 'breath 'frost 1))
  (check-true "frost allowed after freeing budget" (can-equip? (build-with-part b1 'stance 'biped) 'breath 'frost 1)))

;; build-fit-stage trims presets to lower stages.
(for-each
 (lambda (pr)
   (let ((b (vector-ref pr 2)))
     (check-true "preset valid at stage 1 after fit" (build-valid? (build-fit-stage b 1) 1))
     (check-true "preset valid at stage 2 after fit" (build-valid? (build-fit-stage b 2) 2))
     (check-true "preset valid at stage 3 after fit" (build-valid? (build-fit-stage b 3) 3))))
 build-presets)

;; random-build produces valid builds across 50 seeds x stages 1..5.
(define rng-state 1234567)
(define (roll)
  (set! rng-state (modulo (+ (* rng-state 1103515245) 12345) 2147483648))
  (/ (inexact rng-state) 2147483648.0))
(do ((seed 0 (+ seed 1))) ((= seed 50))
  (set! rng-state (+ 1 (* seed 7919)))
  (do ((st 1 (+ st 1))) ((> st 5))
    (let ((b (random-build st roll)))
      (check-true "random build valid for stage" (build-valid? b st)))))

;; Distinct builds produce distinct playstyles at equal size.
(let* ((jugg (vector-ref (list-ref build-presets 1) 2))
       (raptor (vector-ref (list-ref build-presets 2) 2))
       (drake (vector-ref (list-ref build-presets 3) 2))
       (plasma (build-with-part default-build 'breath 'plasma))
       (sj (build-stats jugg))
       (sr (build-stats raptor))
       (sd (build-stats drake))
       (sp (build-stats plasma)))
  (check-true "juggernaut takes far less damage than raptor"
              (< (stats-damage-taken sj) (* 0.7 (stats-damage-taken sr))))
  (check-true "raptor runs faster than juggernaut"
              (> (stats-walk sr) (* 1.3 (stats-walk sj))))
  (check-true "raptor reaches further with claws"
              (> (stats-claw-reach sr) (stats-claw-reach sj)))
  (check-true "raptor acid keeps more food"
              (> (stats-breath-nutrition sr) (stats-breath-nutrition sj)))
  (check-true "sky drake glides and slows with frost"
              (and (stats-glide? sd) (stats-frost-slow? sd)))
  (check-true "sky drake flies faster in space"
              (> (stats-space-speed sd) 1.1))
  (check-true "plasma hits harder and refills faster"
              (and (> (stats-breath-power sp) 1.4) (> (stats-breath-refill sp) 1.25))))

;; Every planet has its own rival, in planet order: Home, Ember, Frost, Moon, Pelagia.
(define rivals (map rival-build-for '(0 1 2 3 4)))
(let loop ((bs rivals))
  (when (pair? bs)
    (for-each (lambda (b) (check-false "rivals differ" (build-equal? (car bs) b))) (cdr bs))
    (loop (cdr bs))))
(check-equal "rival elements" '(fire fire frost plasma acid) (map build-breath rivals))
(check-equal "moon rival has spring legs" 'hopper (build-stance (list-ref rivals 3)))
(check-true "pelagia rival glides" (stats-glide? (build-stats (list-ref rivals 4))))
(for-each (lambda (b) (check-true "rival fits a full budget" (build-valid? b 4))) rivals)

(check-done)
