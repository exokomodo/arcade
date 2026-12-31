;; What stands at each landmark: rudimentary-3D shapes, how big to draw them, and how near wakes them.
;; Pure R7RS library with no engine dependencies.
(define-library (kaiju monument)
  (export monument-height monument-parts monument-glow monument-size
          above-horizon? wake-reach wake-seconds)
  (import (scheme base) (scheme inexact) (kaiju sphere))
  (begin
    (define (monument-height) (* 45.0 (natural-size))) ; meters
    (define wake-seconds 2.2)     ; how long the ring takes to spread when one wakes

    (define dark #(66 62 88))
    (define stone #(158 150 140))
    (define ice-metal #(136 154 174))
    (define rock #(112 92 84))
    (define shell #(238 226 198))
    (define twig #(122 90 58))

    ;; Parts are lists, in units of the monument's height: x is right, y ahead, z up. A color is
    ;; #(r g b), or `glow` for the part that lights up.
    ;;   (box x y half-width half-depth z0 z1 taper color runes?)
    ;;   (ball x y z radius color cracked?)
    ;;   (pool radius z color)    a flat round surface
    ;;   (beam z)                 a sweeping light, only when awake
    ;; Lower parts come first. Parts that start equally high get sorted by depth.
    (define (box x y w d z0 z1 taper color . runes)
      (list 'box x y w d z0 z1 taper color (pair? runes)))

    ;; `count` boulders in a circle.
    (define (rim count radius size height color)
      (let loop ((i 0) (out '()))
        (if (= i count)
            out
            (let ((a (/ (* 2.0 pi i) count)) (tall (* height (if (odd? i) 0.8 1.0))))
              (loop (+ i 1)
                    (cons (box (* radius (cos a)) (* radius (sin a)) size size 0.0 tall 0.55 color) out))))))

    (define monolith
      (list (box 0.0 0.0 0.30 0.24 0.0 0.08 0.9 stone)
            (box 0.0 0.0 0.17 0.11 0.08 1.0 0.72 dark #t)))
    (define gate
      (list (box -0.30 0.0 0.10 0.10 0.0 0.80 0.85 dark #t)
            (box 0.30 0.0 0.10 0.10 0.0 0.80 0.85 dark #t)
            (box 0.0 0.0 0.44 0.12 0.80 0.96 0.92 stone)))
    (define spire
      (list (box 0.0 0.0 0.32 0.32 0.0 0.22 0.92 stone)
            (box 0.0 0.0 0.22 0.22 0.22 0.50 0.90 stone)
            (box 0.0 0.0 0.13 0.13 0.50 0.92 0.35 stone #t)
            (list 'ball 0.0 0.0 0.97 0.06 'glow #f)))
    (define citadel
      (list (box -0.36 -0.36 0.10 0.10 0.0 0.55 0.85 dark)
            (box 0.36 -0.36 0.10 0.10 0.0 0.55 0.85 dark)
            (box -0.36 0.36 0.10 0.10 0.0 0.55 0.85 dark)
            (box 0.36 0.36 0.10 0.10 0.0 0.55 0.85 dark)
            (box 0.0 0.0 0.32 0.32 0.0 0.36 0.95 stone)
            (box 0.0 0.0 0.19 0.19 0.36 0.90 0.80 stone #t)))
    (define overlook
      (list (box 0.0 0.0 0.26 0.26 0.0 0.30 0.80 stone)
            (box 0.0 0.0 0.14 0.14 0.30 0.74 0.90 stone #t)
            (box 0.0 0.0 0.26 0.26 0.74 0.84 1.0 stone)
            (list 'ball 0.0 0.0 0.90 0.07 'glow #f)))
    (define volcano (cons (list 'pool 0.44 0.01 'glow) (rim 9 0.50 0.19 0.40 rock)))
    (define basin (cons (list 'pool 0.56 0.01 'glow) (rim 12 0.62 0.13 0.14 stone)))
    (define beacon
      (list (box 0.0 0.0 0.36 0.36 0.0 0.10 0.95 stone)
            (list 'ball 0.0 0.0 0.16 0.28 ice-metal #f)
            (box 0.0 0.0 0.04 0.04 0.40 0.88 0.8 ice-metal)
            (list 'ball 0.0 0.0 0.92 0.07 'glow #f)
            (list 'beam 0.92)))
    (define nest
      (append (list (list 'pool 0.52 0.01 twig))
              (rim 10 0.50 0.13 0.16 twig)
              (list (list 'ball 0.0 0.0 0.34 0.32 shell #t)
                    (box 0.34 -0.22 0.07 0.05 0.17 0.30 0.2 shell)
                    (box -0.30 -0.28 0.06 0.06 0.17 0.27 0.2 shell))))
    (define town
      (list (box 0.0 0.0 0.20 0.20 0.0 0.12 0.85 stone)
            (box 0.0 0.0 0.03 0.03 0.12 1.0 1.0 twig)
            (box 0.20 0.0 0.17 0.015 0.48 0.94 1.0 'glow)))
    (define ridge
      (list (box 0.0 0.0 0.17 0.14 0.0 1.0 0.12 rock #t)
            (box -0.27 0.07 0.14 0.12 0.0 0.66 0.10 rock)
            (box 0.27 -0.05 0.14 0.13 0.0 0.74 0.10 rock)
            (box 0.48 0.06 0.10 0.10 0.0 0.40 0.10 rock)))

    (define (monument-parts kind)
      (case kind
        ((gate arch) gate)
        ((spire) spire)
        ((citadel) citadel)
        ((overlook) overlook)
        ((volcano) volcano)
        ((basin trench) basin)
        ((beacon vault array) beacon)
        ((nest) nest)
        ((town) town)
        ((ridge) ridge)
        (else monolith)))

    ;; Color of the runes, lava, lamps, and so on. Asleep they are all dull slate.
    (define (monument-glow kind awake?)
      (if awake?
          (case kind
            ((volcano) #(255 128 48))
            ((basin trench) #(72 220 214))
            ((beacon vault array) #(255 240 150))
            ((nest ridge) #(150 240 120))
            ((town) #(236 84 72))
            (else #(120 210 255)))
          #(84 92 106)))

    ;; How tall to draw one, in meters, `scale` being pixels per meter. Real size, except that it
    ;; stops short of a low camera, and is kept from vanishing under a giant's feet.
    (define (monument-size scale headroom kaiju-height)
      (min headroom
           (max (monument-height)
                (min (/ 26.0 scale) (* 0.5 kaiju-height)))))

    ;; Can the ground in direction `up` be seen from `eye`, or is it round the back?
    (define (above-horizon? eye up radius)
      (> (dot eye up) radius))

    ;; Meters from which a kaiju wakes one, by coming close or by attacking.
    (define (wake-reach kaiju-height striking?)
      (+ (* 12.0 (natural-size)) (* (if striking? 4.0 2.0) kaiju-height)))))
