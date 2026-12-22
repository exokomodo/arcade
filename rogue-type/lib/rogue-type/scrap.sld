(define-library (rogue-type scrap)
  (export make-scrap-manager
          scrap-manager-pickups
          scrap-spawn!
          scrap-update!
          scrap-clear!
          scrap-x
          scrap-y
          scrap-w
          scrap-h
          scrap-value)
  (import (scheme base)
          (scheme inexact)
          (rogue-type collision)
          (rogue-type player))
  (begin
    (define-record-type <scrap-pickup>
      (%make-scrap-pickup x y w h value time alive)
      scrap-pickup?
      (x scrap-x %x-set!)
      (y scrap-y %y-set!)
      (w scrap-w)
      (h scrap-h)
      (value scrap-value)
      (time %time %time-set!)
      (alive %alive? %alive-set!))

    (define-record-type <scrap-manager>
      (%make-scrap-manager pickups)
      scrap-manager?
      (pickups scrap-manager-pickups %pickups-set!))

    (define (make-scrap-manager)
      (%make-scrap-manager '()))

    (define (scrap-spawn! sm x y . rest)
      (let* ((val (if (pair? rest) (car rest) 1))
             (s (%make-scrap-pickup (inexact x) (inexact y) 10.0 10.0 val 0.0 #t)))
        (%pickups-set! sm (cons s (scrap-manager-pickups sm)))
        s))

    (define (scrap-clear! sm)
      (%pickups-set! sm '()))

    (define (scrap-update! sm dt p)
      (let ((fdt (inexact dt))
            (pcx (+ (player-x p) (* 0.5 (player-w p))))
            (pcy (+ (player-y p) (* 0.5 (player-h p)))))
        (let loop ((xs (scrap-manager-pickups sm)) (kept '()) (collected 0))
          (if (null? xs)
              (begin
                (%pickups-set! sm (reverse kept))
                collected)
              (let* ((s (car xs))
                     (nt (+ (%time s) fdt))
                     (sx (- (scrap-x s) (* 20.0 fdt)))
                     (sy (+ (scrap-y s) (* (sin (* nt 4.0)) 0.5)))
                     (dx (- pcx (+ sx (* 0.5 (scrap-w s)))))
                     (dy (- pcy (+ sy (* 0.5 (scrap-h s)))))
                     (dist (sqrt (+ (* dx dx) (* dy dy)))))
                (%time-set! s nt)
                (when (and (< dist 80.0) (> dist 0.001))
                  (let ((pull (* 300.0 fdt)))
                    (set! sx (+ sx (* (/ dx dist) pull)))
                    (set! sy (+ sy (* (/ dy dist) pull)))))
                (%x-set! s sx)
                (%y-set! s sy)
                (let ((got? (and (player-alive? p)
                                 (aabb-overlap? sx sy (scrap-w s) (scrap-h s)
                                                (player-x p) (player-y p)
                                                (player-w p) (player-h p)))))
                  (cond
                    (got?
                     (%alive-set! s #f)
                     (player-scrap-set! p (+ (player-scrap p) (scrap-value s)))
                     (loop (cdr xs) kept (+ collected (scrap-value s))))
                    ((< sx -20.0)
                     (loop (cdr xs) kept collected))
                    (else
                     (loop (cdr xs) (cons s kept) collected)))))))))))
