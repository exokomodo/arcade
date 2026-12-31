;; Six-body solar system catalog, escape checks, and star-map routing.
;; Pure library: never mutates (kaiju sphere)'s active planet radius.
(define-library (kaiju solar)
  (export solar-bodies solar-body-count solar-body-ref
          planet->solar-idx solar->planet-idx
          body? body-name body-radius body-leave-height body-arrive-height body-nutrition
          body-look body-atmosphere body-theme body-orbit-radius body-orbit-speed body-ring-color
          can-leave-body? can-visit-body? reachable-destinations route-trip-length route-seed
          star-map-positions next-destination)
  (import (scheme base) (scheme inexact) (only (kaiju sphere) leave-height arrive-height) (only (kaiju world) home-look))
  (begin
    (define-record-type <solar-body>
      (make-body name radius nutrition look atmosphere theme orbit-radius orbit-speed orbit-phase)
      body?
      (name body-name)
      (radius body-radius)
      (nutrition body-nutrition) ; how much food there is worth, which paces growth
      (look body-look)
      (atmosphere body-atmosphere)
      (theme body-theme)
      (orbit-radius body-orbit-radius)
      (orbit-speed body-orbit-speed)
      (orbit-phase body-orbit-phase))

    ;; What the rings around a body are made of, or #f if it has none.
    (define (body-ring-color b)
      (case (body-theme b)
        ((glacial) '#(204 232 246))  ; ice
        ((volcanic) '#(168 132 116)) ; dust and ash
        (else #f)))

    (define (body-leave-height b)
      (leave-height (body-radius b)))
    (define (body-arrive-height b)
      (arrive-height (body-radius b)))

    ;; 15-color look palettes: indices 0..7 ground, 8..14 trees/rocks (see kaiju/lib/kaiju/world.sld).
    (define moon-look
      '#(#(58 62 72) #(186 184 178) #(218 222 228) #(116 118 126) #(92 94 102) #(156 152 146) #(84 88 98) #(134 136 142)
         #(164 174 190) #(154 164 180) #(138 148 166) #(122 132 150) #(104 114 134) #(168 164 156) #(108 110 118)))

    (define pelagia-look
      '#(#(24 88 142) #(184 178 162) #(218 238 246) #(82 184 182) #(92 104 114) #(218 202 154) #(32 118 98) #(54 150 114)
         #(86 176 142) #(68 166 124) #(50 148 108) #(38 128 96) #(28 108 86) #(186 160 128) #(96 118 128)))

    (define ember-look
      '#(#(96 58 140) #(176 160 150) #(240 214 190) #(226 170 120) #(92 74 84) #(214 120 74) #(150 62 60) #(186 104 72)
         #(90 190 170) #(80 196 186) #(60 170 170) #(44 146 156) #(34 116 138) #(126 60 58) #(110 92 104)))

    (define frost-look
      '#(#(24 78 96) #(150 158 176) #(250 252 255) #(176 196 204) #(112 122 142) #(150 204 214) #(120 146 176) #(208 220 230)
         #(170 120 190) #(150 104 176) #(130 90 164) #(110 76 148) #(92 62 130) #(96 150 176) #(126 136 160)))

    ;; Skin, teeth, and hair, from pale to bruised.
    (define sleeper-look
      '#(#(70 26 52) #(172 128 122) #(226 204 190) #(190 138 124) #(116 74 84) #(200 142 112) #(142 80 92) #(176 112 108)
         #(120 70 84) #(104 58 76) #(66 40 58) #(82 46 64) #(64 36 54) #(188 120 112) #(150 92 96)))

    ;; Past Home, each world is ten times as wide as the last, so an eighth of one's radius, where a kaiju
    ;; can leave it, is an eightieth of the next one's.
    (define solar-bodies
      (vector
       (make-body "MOON"     4000.0 1.15 moon-look    '#(146 154 172) 'moon      0.22 0.42 0.35)
       (make-body "HOME"    10000.0 1.0  home-look    '#(60 110 190)  'temperate 0.38 0.28 1.65)
       (make-body "PELAGIA" 100000.0 0.82 pelagia-look '#(64 178 196)  'ocean     0.56 0.19 3.10)
       (make-body "EMBER"   1e6 0.82 ember-look   '#(200 110 70)  'volcanic  0.73 0.13 4.45)
       (make-body "FROST"   1e7      0.62 frost-look   '#(110 170 210) 'glacial   0.86 0.09 5.65)
       (make-body "SLEEPER" 1e8      0.62 sleeper-look '#(150 84 110)  'living    0.98 0.05 0.90)))

    (define (solar-body-count) (vector-length solar-bodies))

    (define (valid-body-index? idx)
      (and (integer? idx) (exact? idx) (>= idx 0) (< idx (solar-body-count))))

    (define (solar-body-ref idx)
      (vector-ref solar-bodies idx))

    ;; Planets are numbered HOME, EMBER, FROST, MOON, PELAGIA, SLEEPER everywhere else, and in saves.
    (define (planet->solar-idx p)
      (case p ((0) 1) ((1) 3) ((2) 4) ((3) 0) ((4) 2) ((5) 5) (else 1)))
    (define (solar->planet-idx s)
      (case s ((0) 3) ((1) 0) ((2) 4) ((3) 1) ((4) 2) ((5) 5) (else 0)))

    (define (destinations-from from-idx)
      (let ((n (solar-body-count)))
        (let loop ((i 0) (out '()))
          (cond ((= i n) (reverse out))
                ((= i from-idx) (loop (+ i 1) out))
                (else (loop (+ i 1) (cons i out)))))))

    (define (index-of val xs)
      (let loop ((i 0) (rest xs))
        (cond ((null? rest) #f)
              ((equal? val (car rest)) i)
              (else (loop (+ i 1) (cdr rest))))))

    ;; Escape check matching main.scm: eff-leave = (/ (height-to-leave) jump-mult).
    (define (can-leave-body? body-or-idx kaiju-height . opt-jump-mult)
      (let ((b (cond ((body? body-or-idx) body-or-idx)
                     ((valid-body-index? body-or-idx) (solar-body-ref body-or-idx))
                     (else #f)))
            (jump-mult (if (pair? opt-jump-mult) (car opt-jump-mult) 1.0)))
        (and b
             (> kaiju-height 0.0)
             (> jump-mult 0.0)
             (>= (* kaiju-height jump-mult) (body-leave-height b)))))

    ;; Is a kaiju that jumps off `from` big enough for the world at `to`? It is at least as tall as leaving takes.
    (define (can-visit-body? from to kaiju-height jump-mult)
      (>= (max (* kaiju-height jump-mult) (body-leave-height (solar-body-ref from)))
          (body-arrive-height (solar-body-ref to))))

    (define (reachable-destinations from-idx kaiju-height jump-mult)
      (if (not (and (valid-body-index? from-idx)
                    (can-leave-body? from-idx kaiju-height jump-mult)))
          '()
          (let loop ((ds (destinations-from from-idx)) (out '()))
            (cond ((null? ds) (reverse out))
                  ((can-visit-body? from-idx (car ds) kaiju-height jump-mult) (loop (cdr ds) (cons (car ds) out)))
                  (else (loop (cdr ds) out))))))

    ;; Orbital-separation trip length calibrated near (kaiju space)'s 130.0 baseline.
    (define (route-trip-length from-idx to-idx)
      (let ((dr (abs (- (body-orbit-radius (solar-body-ref to-idx))
                        (body-orbit-radius (solar-body-ref from-idx))))))
        (+ 75.0 (* 160.0 dr))))

    (define route-seed-mod 2147483647)

    (define (route-seed world-seed from-idx to-idx)
      (let* ((s (modulo (exact (floor world-seed)) route-seed-mod))
             (a (modulo (+ (* s 131)
                           (* (+ from-idx 1) 7919)
                           (* (+ to-idx 1) 104729)
                           17)
                        route-seed-mod)))
        (modulo (+ (* a 48271) 12345) route-seed-mod)))

    ;; Normalized 2D orbital layout coordinates #(x y) inside [-1.0, 1.0].
    (define (star-map-positions time)
      (let* ((n (solar-body-count))
             (out (make-vector n)))
        (do ((i 0 (+ i 1)))
            ((= i n) out)
          (let* ((b (solar-body-ref i))
                 (r (body-orbit-radius b))
                 (ang (+ (body-orbit-phase b) (* (body-orbit-speed b) time))))
            (vector-set! out i (vector (* r (cos ang)) (* r (sin ang))))))))

    (define (next-destination from-idx current-idx delta)
      (let* ((dests (destinations-from from-idx))
             (k (length dests))
             (pos (index-of current-idx dests)))
        (if pos
            (list-ref dests (modulo (+ pos delta) k))
            (let ((first-after (modulo from-idx k)))
              (cond ((> delta 0) (list-ref dests (modulo (+ first-after (- delta 1)) k)))
                    ((< delta 0) (list-ref dests (modulo (+ first-after delta) k)))
                    (else (list-ref dests first-after)))))))))
