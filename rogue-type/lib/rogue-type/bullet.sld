(define-library (rogue-type bullet)
  (export make-bullet-manager player-bullets enemy-bullets
          bullet-x bullet-y bullet-w bullet-h bullet-vx bullet-vy
          bullet-live? bullet-spend!
          fire-player-bullet! fire-enemy-bullet!
          bullets-update! bullets-hit-bodies! bullets-hit-rect! bullets-clear!)
  (import (scheme base) (rogue-type collision))
  (begin
    (define-record-type <bullet>
      (make-bullet x y w h vx vy damage live)
      bullet?
      (x bullet-x %x-set!)
      (y bullet-y %y-set!)
      (w bullet-w)
      (h bullet-h)
      (vx bullet-vx)
      (vy bullet-vy)
      (damage bullet-damage)
      (live bullet-live? %live-set!))

    (define-record-type <bullet-manager>
      (%make-bullet-manager player enemy)
      bullet-manager?
      (player player-bullets %player-set!)
      (enemy enemy-bullets %enemy-set!))

    (define (make-bullet-manager)
      (%make-bullet-manager '() '()))

    (define (bullet-spend! b)
      (%live-set! b #f))

    (define (fire-player-bullet! bm x y speed damage)
      (%player-set! bm (cons (make-bullet (inexact x) (inexact y) 12.0 4.0 (inexact speed) 0.0 damage #t)
                             (player-bullets bm))))

    (define (fire-enemy-bullet! bm x y vx vy . size)
      (let ((w (if (pair? size) (car size) 6.0))
            (h (if (pair? size) (cadr size) 6.0)))
        (%enemy-set! bm (cons (make-bullet (inexact x) (inexact y) w h (inexact vx) (inexact vy) 1 #t)
                              (enemy-bullets bm)))))

    ;; Moves every bullet; returns the live ones still inside the 20px margin.
    (define (advance bullets dt screen-w screen-h)
      (let loop ((bs bullets) (kept '()))
        (if (null? bs)
            (reverse kept)
            (let* ((b (car bs))
                   (x (+ (bullet-x b) (* (bullet-vx b) dt)))
                   (y (+ (bullet-y b) (* (bullet-vy b) dt))))
              (%x-set! b x)
              (%y-set! b y)
              (loop (cdr bs)
                    (if (and (bullet-live? b)
                             (<= -20 x (+ screen-w 20))
                             (<= -20 y (+ screen-h 20)))
                        (cons b kept)
                        kept))))))

    (define (bullets-update! bm dt screen-w screen-h)
      (%player-set! bm (advance (player-bullets bm) dt screen-w screen-h))
      (%enemy-set! bm (advance (enemy-bullets bm) dt screen-w screen-h)))

    (define (bullet-hits? b x y w h)
      (and (bullet-live? b)
           (aabb-overlap? (bullet-x b) (bullet-y b) (bullet-w b) (bullet-h b) x y w h)))

    ;; Each player bullet damages at most one body; on-kill receives killed bodies.
    (define (bullets-hit-bodies! bm bodies on-kill)
      (for-each
        (lambda (b)
          (let loop ((ts bodies))
            (when (pair? ts)
              (let ((t (car ts)))
                (if (and (body-alive? t)
                         (bullet-hits? b (body-x t) (body-y t) (body-w t) (body-h t)))
                    (begin
                      (bullet-spend! b)
                      (when (body-hit! t (bullet-damage b)) (on-kill t)))
                    (loop (cdr ts)))))))
        (player-bullets bm)))

    ;; Spends enemy bullets touching the rect; returns their total damage.
    (define (bullets-hit-rect! bm x y w h)
      (let loop ((bs (enemy-bullets bm)) (damage 0))
        (cond ((null? bs) damage)
              ((bullet-hits? (car bs) x y w h)
               (bullet-spend! (car bs))
               (loop (cdr bs) (+ damage (bullet-damage (car bs)))))
              (else (loop (cdr bs) damage)))))

    (define (bullets-clear! bm)
      (%player-set! bm '())
      (%enemy-set! bm '()))))
