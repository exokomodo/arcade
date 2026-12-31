;; Where the dev menu's `(start! 'skyline)` begins: for each stage in (kaiju campaign), a run that has
;; just reached it, with the body, perks, and practice it would have by then.
(define-library (kaiju starts)
  (export start-ids start-save start-in-space?)
  (import (scheme base) (kaiju sphere) (kaiju build) (kaiju campaign) (kaiju progression) (kaiju save))
  (begin
    ;; (stage uses-of-each-skill perks-for-stages-2-and-up body)
    ;; Pelagia, Ember, Frost, and the Sleeper are missing until #232 builds those worlds at full size.
    ;; It adds their starts here, along with which planet they are on.
    (define starts
      `((street 0 () ,default-build)
        (rooftops 10 () ,(make-build 1.05 1.05 1.00 1.05 'none 'standard 'spikes 'taper 'fire 'biped 0 0 0))
        (skyline 35 (predator-stride) ,(make-build 1.10 1.05 1.10 1.10 'horns 'scythe 'spikes 'taper 'fire 'quad 0 0 0))
        (giant 100 (predator-stride meteor-slam molten-core)
               ,(make-build 1.20 1.00 1.15 1.15 'horns 'crusher 'spikes 'club 'plasma 'quad 0 0 0))
        (space 330 (predator-stride meteor-slam void-fins stellar-carapace world-eater)
               ,(make-build 1.20 1.05 1.20 1.20 'horns 'four-arms 'wings 'thresher 'plasma 'biped 0 0 0))))
    (define start-ids (map car starts))
    (define (start-in-space? id) (eq? id 'space))

    ;; At Home, in the solar system of `seed`. The one in space is about to leave it.
    (define (start-save id seed comfort)
      (let-values (((uses perks build) (apply values (cdr (assq id starts)))) ((prog) (make-progression)))
        (for-each (lambda (skill) (record-use! prog skill uses)) skill-list)
        (let loop ((perks perks) (stage 2))
          (when (pair? perks)
            (pick-perk! prog stage (car perks))
            (loop (cdr perks) (+ stage 1))))
        (make-save-data seed 0 (max min-height (stage-start id)) build 100.0 '() prog '() comfort (new-campaign))))))
