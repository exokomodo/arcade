;; Spawns a wave's enemies over time and reports when all are gone.
(define-library (rogue-type wave)
  (export make-wave wave-enemies wave-cleared? wave-update!)
  (import (scheme base) (rogue-type rng) (rogue-type collision) (rogue-type bullet)
          (rogue-type patterns) (rogue-type enemy) (rogue-type scrap))
  (begin
    (define spawn-interval 0.6)

    (define-record-type <wave>
      (%make-wave enemies spawn-timer to-spawn sector rng screen-w screen-h)
      wave?
      (enemies wave-enemies %enemies-set!)
      (spawn-timer %spawn-timer %spawn-timer-set!)
      (to-spawn %to-spawn %to-spawn-set!)
      (sector %sector)
      (rng %rng)
      (screen-w %screen-w)
      (screen-h %screen-h))

    (define (make-wave rng sector number screen-w screen-h)
      (%make-wave '() 0.0 (+ 3 number (* 2 sector)) sector rng screen-w screen-h))

    (define (wave-cleared? w)
      (and (= (%to-spawn w) 0) (null? (wave-enemies w))))

    (define (spawn! w)
      (let* ((rng (%rng w))
             (y (rng-int! rng 20 (- (%screen-h w) 40)))
             (pattern (build-enemy-pattern rng (%sector w)))
             (enemy (make-enemy (+ (%screen-w w) 10) y rng pattern (%screen-h w))))
        (%enemies-set! w (append (wave-enemies w) (list enemy)))
        (%to-spawn-set! w (- (%to-spawn w) 1))))

    (define (wave-update! w dt bm player scraps)
      (when (> (%to-spawn w) 0)
        (%spawn-timer-set! w (- (%spawn-timer w) dt))
        (when (<= (%spawn-timer w) 0)
          (%spawn-timer-set! w spawn-interval)
          (spawn! w)))
      (for-each (lambda (e) (enemy-update! e dt bm player)) (wave-enemies w))
      (bullets-hit-bodies! bm (map enemy-body (wave-enemies w))
                           (lambda (b) (scrap-spawn! scraps (body-x b) (body-y b) 1)))
      (%enemies-set! w
        (let keep ((es (wave-enemies w)))
          (cond ((null? es) '())
                ((or (enemy-offscreen? (car es)) (not (body-alive? (enemy-body (car es)))))
                 (keep (cdr es)))
                (else (cons (car es) (keep (cdr es))))))))))
