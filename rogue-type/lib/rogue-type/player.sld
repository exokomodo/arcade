(define-library (rogue-type player)
  (export make-player
          player?
          player-x
          player-y
          player-w
          player-h
          player-speed
          player-speed-set!
          player-hp
          player-hp-set!
          player-max-hp
          player-max-hp-set!
          player-fire-rate
          player-fire-rate-set!
          player-bullet-speed
          player-bullet-speed-set!
          player-bullet-damage
          player-bullet-damage-set!
          player-scrap
          player-scrap-set!
          player-invuln-time
          player-alive?
          player-pod
          player-update!
          player-take-damage!)
  (import (scheme base)
          (scheme inexact)
          (rogue-type bullet)
          (rogue-type forcepod))
  (begin
    (define-record-type <player>
      (%make-player x y w h speed hp max-hp fire-rate fire-timer
                    bullet-speed bullet-damage scrap invuln-time alive pod)
      player?
      (x player-x %x-set!)
      (y player-y %y-set!)
      (w player-w)
      (h player-h)
      (speed player-speed player-speed-set!)
      (hp player-hp player-hp-set!)
      (max-hp player-max-hp player-max-hp-set!)
      (fire-rate player-fire-rate player-fire-rate-set!)
      (fire-timer %fire-timer %fire-timer-set!)
      (bullet-speed player-bullet-speed player-bullet-speed-set!)
      (bullet-damage player-bullet-damage player-bullet-damage-set!)
      (scrap player-scrap player-scrap-set!)
      (invuln-time player-invuln-time %invuln-time-set!)
      (alive player-alive? %alive-set!)
      (pod player-pod))

    (define (make-player)
      (%make-player 80.0 135.0 28.0 20.0 280.0 5 5 0.12 0.0
                    600.0 1 0 0.0 #t (make-forcepod)))

    (define (clamp v lo hi)
      (max lo (min hi v)))

    (define (player-update! p dt dx dy firing? bm screen-w screen-h)
      (if (not (player-alive? p))
          #f
          (let* ((fdt (inexact dt))
                 (raw-dx (inexact dx))
                 (raw-dy (inexact dy))
                 (diag? (and (not (= raw-dx 0.0)) (not (= raw-dy 0.0))))
                 (inv (if diag? (/ 1.0 (sqrt 2.0)) 1.0))
                 (ndx (* raw-dx inv))
                 (ndy (* raw-dy inv))
                 (nx (clamp (+ (player-x p) (* ndx (player-speed p) fdt))
                            0.0
                            (- (inexact screen-w) (player-w p))))
                 (ny (clamp (+ (player-y p) (* ndy (player-speed p) fdt))
                            0.0
                            (- (inexact screen-h) (player-h p))))
                 (ft (- (%fire-timer p) fdt))
                 (fired? #f))
            (%x-set! p nx)
            (%y-set! p ny)
            (when (and firing? (<= ft 0.0))
              (fire-player-bullet! bm
                                   (+ nx (player-w p))
                                   (- (+ ny (* 0.5 (player-h p))) 2.0)
                                   (player-bullet-speed p)
                                   (player-bullet-damage p))
              (set! ft (player-fire-rate p))
              (set! fired? #t))
            (%fire-timer-set! p ft)
            (when (> (player-invuln-time p) 0.0)
              (%invuln-time-set! p (max 0.0 (- (player-invuln-time p) fdt))))
            fired?)))

    (define (player-take-damage! p amount)
      (if (or (not (player-alive? p)) (> (player-invuln-time p) 0.0) (<= amount 0))
          #f
          (let ((nhp (- (player-hp p) amount)))
            (%invuln-time-set! p 0.8)
            (if (<= nhp 0)
                (begin
                  (player-hp-set! p 0)
                  (%alive-set! p #f))
                (player-hp-set! p nhp))
            #t)))))
