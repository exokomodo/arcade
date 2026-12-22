;; Bullet pattern grammar. A pattern is (lambda (cx cy bullets player rng screen-h)).
(define-library (rogue-type patterns)
  (export times aimed burst spiral wall scatter build-enemy-pattern build-boss-phase)
  (import (scheme base) (scheme inexact) (rogue-type rng) (rogue-type bullet) (rogue-type player))
  (begin
    (define pi (acos -1.0))

    ;; Calls (f i) for i in [0, n).
    (define (times n f)
      (let loop ((i 0))
        (when (< i n) (f i) (loop (+ i 1)))))

    (define (fire-angle! bm cx cy angle speed size)
      (fire-enemy-bullet! bm cx cy (* (cos angle) speed) (* (sin angle) speed) size size))

    (define (player-dy player cy)
      (- (+ (player-y player) (* 0.5 (player-h player))) cy))

    ;; count bullets straight at the player, slightly offset from each other.
    (define (aimed speed count)
      (lambda (cx cy bm player rng screen-h)
        (let* ((dx (- (player-x player) cx))
               (dy (player-dy player cy))
               (dist (sqrt (+ (* dx dx) (* dy dy)))))
          (when (> dist 0)
            (let ((nx (/ dx dist)) (ny (/ dy dist)))
              (times count
                (lambda (i)
                  (let ((offset (* 0.08 (- i (/ (- count 1) 2)))))
                    (fire-enemy-bullet! bm cx cy
                                        (* speed (+ nx (* ny offset)))
                                        (* speed (- ny (* nx offset))))))))))))

    ;; A fan of count bullets across spread radians, centered on the player.
    (define (burst speed count spread)
      (lambda (cx cy bm player rng screen-h)
        (let* ((dx (- (player-x player) cx))
               (dy (player-dy player cy))
               (base (if (and (= dx 0) (= dy 0)) 0.0 (atan dy dx))))
          (times count
            (lambda (i)
              (let ((frac (if (> count 1) (/ i (- count 1.0)) 0.5)))
                (fire-angle! bm cx cy (+ base (* spread (- frac 0.5))) speed 7.0)))))))

    ;; count bullets all around; each call rotates by step.
    (define (spiral speed count step)
      (let ((angle 0.0))
        (lambda (cx cy bm player rng screen-h)
          (times count
            (lambda (i) (fire-angle! bm cx cy (+ angle (* 2 pi (/ i count))) speed 6.0)))
          (set! angle (+ angle step)))))

    ;; A full-height column of count slots with one random gap.
    (define (wall speed count)
      (lambda (cx cy bm player rng screen-h)
        (let ((gap (rng-int! rng 0 (- count 1)))
              (spacing (/ (inexact screen-h) (+ count 1))))
          (times count
            (lambda (i)
              (unless (= i gap)
                (fire-enemy-bullet! bm cx (* spacing (+ i 1)) (- speed) 0 10.0 4.0)))))))

    (define (scatter speed count)
      (lambda (cx cy bm player rng screen-h)
        (times count
          (lambda (i) (fire-angle! bm cx cy (* 2 pi (rng-float! rng)) speed 6.0)))))

    ;; n distinct items in random order.
    (define (pick rng items n)
      (if (or (= n 0) (null? items))
          '()
          (let ((chosen (list-ref items (rng-int! rng 0 (- (length items) 1)))))
            (cons chosen
                  (pick rng
                        (let remove ((xs items))
                          (if (eq? (car xs) chosen) (cdr xs) (cons (car xs) (remove (cdr xs)))))
                        (- n 1))))))

    (define (scaled base sector factor)
      (exact (floor (* base (+ 1.0 (* (- sector 1) factor))))))

    ;; Cycles through 1-3 verbs; deeper sectors add verbs, bullets, and speed.
    (define (build-enemy-pattern rng sector)
      (let* ((speed (scaled 180 sector 0.12))
             (extra (- sector 1))
             (verbs (cond ((<= sector 2) '(aimed burst))
                          ((<= sector 4) '(aimed burst spiral wall))
                          (else '(aimed burst spiral wall scatter))))
             (count (min 3 (length verbs) (+ 1 (quotient sector 2))))
             (sequence
               (list->vector
                 (map (lambda (verb)
                        (case verb
                          ((aimed) (aimed speed (min 3 (+ 1 (quotient sector 3)))))
                          ((burst) (burst speed (+ 3 extra) (+ (/ pi 4) (* 0.05 extra))))
                          ((spiral) (spiral (scaled 150 sector 0.12) (+ 2 extra)
                                            (/ pi (- 7 (min sector 4)))))
                          ((wall) (wall speed (+ 5 extra)))
                          (else (scatter speed (+ 3 extra)))))
                      (pick rng verbs count)))))
        (cycle sequence)))

    (define (cycle sequence)
      (let ((next 0))
        (lambda args
          (apply (vector-ref sequence next) args)
          (set! next (modulo (+ next 1) (vector-length sequence))))))

    (define (build-boss-phase phase sector)
      (let ((extra (- sector 1))
            (speed (lambda (base) (scaled base sector 0.1))))
        (case phase
          ((1) (burst (speed 220) (+ 3 extra) (/ pi 4)))
          ((2) (cycle (vector (spiral (speed 200) (+ 3 extra) (/ pi 5))
                              (aimed (speed 240) 2))))
          (else (cycle (vector (wall (speed 200) (+ 6 extra))
                               (spiral (speed 180) (+ 4 extra) (/ pi 4))
                               (aimed (speed 260) (+ 2 extra))))))))))
