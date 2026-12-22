;; Detachable pod: orbits the player, absorbs bullets, launches as a projectile.
(define-library (rogue-type forcepod)
  (export make-forcepod pod-state pod-x pod-y pod-radius pod-hit-radius
          pod-damage pod-level pod-glow-time
          pod-toggle! pod-update! pod-absorb! pod-hit-bodies! pod-upgrade!)
  (import (scheme base) (scheme inexact) (rogue-type collision) (rogue-type bullet))
  (begin
    (define orbit-radius 30.0)
    (define orbit-speed 3.0) ; radians per second
    (define launch-speed 400.0)
    (define return-speed 350.0)
    (define absorb-reward 2) ; scrap per bullet
    (define pod-radius 12.0)

    (define-record-type <forcepod>
      (%make-forcepod state x y angle level glow-time)
      forcepod?
      (state pod-state %state-set!) ; orbiting, launched, returning
      (x pod-x %x-set!)
      (y pod-y %y-set!)
      (angle %angle %angle-set!)
      (level pod-level %level-set!)
      (glow-time pod-glow-time %glow-time-set!))

    (define (make-forcepod)
      (%make-forcepod 'orbiting 0.0 0.0 0.0 0 0.0))

    (define (pod-damage pod) (+ 3 (* 2 (pod-level pod))))
    (define (pod-hit-radius pod) (+ 20 (* 5 (pod-level pod))))
    (define (pod-upgrade! pod) (%level-set! pod (+ 1 (pod-level pod))))

    (define (pod-toggle! pod)
      (case (pod-state pod)
        ((orbiting) (%state-set! pod 'launched))
        ((launched) (%state-set! pod 'returning))))

    ;; (cx, cy) is the center of the player's ship.
    (define (pod-update! pod dt cx cy screen-w)
      (%glow-time-set! pod (+ (pod-glow-time pod) dt))
      (case (pod-state pod)
        ((orbiting)
         (let ((angle (+ (%angle pod) (* orbit-speed dt))))
           (%angle-set! pod angle)
           (%x-set! pod (+ cx (* orbit-radius (cos angle))))
           (%y-set! pod (+ cy (* orbit-radius (sin angle))))))
        ((launched)
         (%x-set! pod (+ (pod-x pod) (* launch-speed dt)))
         (when (> (pod-x pod) (+ screen-w pod-radius))
           (%state-set! pod 'returning)))
        ((returning)
         (let* ((dx (- cx (pod-x pod)))
                (dy (- cy (pod-y pod)))
                (dist (sqrt (+ (* dx dx) (* dy dy)))))
           (if (< dist 10)
               (%state-set! pod 'orbiting)
               (let ((step (/ (* return-speed dt) dist)))
                 (%x-set! pod (+ (pod-x pod) (* dx step)))
                 (%y-set! pod (+ (pod-y pod) (* dy step)))))))))

    (define (within? pod x y radius)
      (let ((dx (- x (pod-x pod))) (dy (- y (pod-y pod))))
        (< (+ (* dx dx) (* dy dy)) (* radius radius))))

    ;; Returns the scrap earned.
    (define (pod-absorb! pod bm)
      (let ((radius (pod-hit-radius pod)))
        (let loop ((bs (enemy-bullets bm)) (scrap 0))
          (if (null? bs)
              scrap
              (let ((b (car bs)))
                (if (and (bullet-live? b)
                         (within? pod
                                  (+ (bullet-x b) (* 0.5 (bullet-w b)))
                                  (+ (bullet-y b) (* 0.5 (bullet-h b)))
                                  radius))
                    (begin
                      (bullet-spend! b)
                      (loop (cdr bs) (+ scrap absorb-reward)))
                    (loop (cdr bs) scrap)))))))

    ;; Damages every overlapped body on every frame while detached.
    (define (pod-hit-bodies! pod bodies)
      (unless (eq? (pod-state pod) 'orbiting)
        (for-each
          (lambda (b)
            (when (and (body-alive? b)
                       (within? pod
                                (max (body-x b) (min (pod-x pod) (+ (body-x b) (body-w b))))
                                (max (body-y b) (min (pod-y pod) (+ (body-y b) (body-h b))))
                                pod-radius))
              (body-hit! b (pod-damage pod))))
          bodies)))))
