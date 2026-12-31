;; Where the dev menu's `(start! 'skyline)` begins: for each stage in (kaiju campaign), a run that has
;; just reached it, with the body, perks, practice, and moves it would have by then.
(define-library (kaiju starts)
  (export start-ids start-save start-in-space?)
  (import (scheme base) (kaiju sphere) (kaiju build) (kaiju campaign) (kaiju powers) (kaiju progression) (kaiju save))
  (begin
    ;; (stage planet uses-of-each-skill perks-for-stages-2-and-up body). Planets are numbered as in saves: 0 is Home, 1
    ;; Ember, 2 Frost, 4 Pelagia, and 5 the Sleeper.
    (define starts
      `((street 0 0 () ,default-build)
        (rooftops 0 10 (predator-stride) ,(make-build 1.05 1.05 1.00 1.05 'none 'standard 'spikes 'taper 'fire 'biped 0 0 0))
        (skyline 0 35 (predator-stride meteor-slam) ,(make-build 1.10 1.05 1.10 1.10 'horns 'scythe 'spikes 'taper 'fire 'quad 0 0 0))
        (giant 0 100 (predator-stride meteor-slam molten-core)
               ,(make-build 1.20 1.00 1.15 1.15 'horns 'crusher 'spikes 'club 'plasma 'quad 0 0 0))
        (pelagia 4 150 (predator-stride meteor-slam void-fins stellar-carapace)
                 ,(make-build 1.20 1.05 1.20 1.15 'horns 'crusher 'wings 'club 'plasma 'quad 0 0 0))
        (ember 1 200 (predator-stride meteor-slam void-fins stellar-carapace world-eater)
               ,(make-build 1.20 1.05 1.20 1.20 'horns 'four-arms 'wings 'club 'plasma 'quad 0 0 0))
        (frost 2 250 (predator-stride meteor-slam void-fins stellar-carapace world-eater molten-core)
               ,(make-build 1.20 1.05 1.20 1.20 'horns 'four-arms 'wings 'thresher 'plasma 'quad 0 0 0))
        (sleeper 5 290 (predator-stride meteor-slam void-fins stellar-carapace world-eater molten-core apex-presence)
                 ,(make-build 1.20 1.05 1.20 1.20 'horns 'four-arms 'wings 'thresher 'plasma 'biped 0 0 0))
        (space 5 330 (predator-stride meteor-slam void-fins stellar-carapace world-eater molten-core apex-presence titan-hide)
               ,(make-build 1.20 1.05 1.20 1.20 'horns 'four-arms 'wings 'thresher 'plasma 'biped 0 0 0))))
    (define start-ids (map car starts))
    (define (start-in-space? id) (eq? id 'space))

    ;; In the solar system of `seed`. The one in space is about to leave its planet.
    (define (start-save id seed comfort)
      (let-values (((planet uses perks build) (apply values (cdr (assq id starts)))) ((prog) (make-progression)))
        (for-each (lambda (skill) (record-use! prog skill uses)) skill-list)
        (let loop ((perks perks) (stage 2))
          (when (pair? perks)
            (pick-perk! prog stage (car perks))
            (loop (cdr perks) (+ stage 1))))
        (make-save-data seed planet (max min-height (stage-start id)) build 100.0 '() prog '() comfort
                        (with-moves-up-to (new-campaign) (- (length start-ids) (length (memq id start-ids)))))))))
