;; The worlds of the solar system, escape checks, and star-map routing. The first six can be landed on. The rest are too far
;; out and too strange to stand on, and are there to be eaten.
;; Pure library: never mutates (kaiju sphere)'s active planet radius.
(define-library (kaiju solar)
  (export solar-bodies solar-body-count landable-count solar-body-ref
          planet->solar-idx solar->planet-idx
          body? body-name body-radius body-leave-height body-arrive-height
          body-look body-atmosphere body-theme body-orbit-radius body-orbit-speed body-ring-color body-place
          can-leave-body? can-visit-body? reachable-destinations route-seed
          star-map-positions next-destination)
  (import (scheme base) (scheme inexact) (only (kaiju sphere) leave-height arrive-height eat-height) (only (kaiju world) home-look))
  (begin
    (define-record-type <solar-body>
      (make-body name radius look atmosphere theme orbit-radius orbit-speed orbit-phase)
      body?
      (name body-name)
      (radius body-radius)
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
        ((ringed) '#(214 190 150))   ; what is left of its moons
        (else #f)))

    (define (body-leave-height b)
      (leave-height (body-radius b)))
    ;; One without ground is only worth going to once it can be eaten.
    (define (body-arrive-height b)
      (if (memq (body-theme b) '(barren gas ringed)) (eat-height (body-radius b)) (arrive-height (body-radius b))))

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

    ;; Gas giants, from a warm one to a cold one. Only the colors for the lowest ground and what is above it show from space.
    (define amber-look
      '#(#(150 96 62) #(200 160 120) #(236 214 176) #(206 156 104) #(120 80 60) #(224 186 134) #(168 110 78) #(240 206 158)
         #(150 100 70) #(150 100 70) #(150 100 70) #(150 100 70) #(150 100 70) #(150 100 70) #(150 100 70)))
    (define violet-look
      '#(#(62 58 118) #(130 120 170) #(196 204 236) #(92 96 164) #(50 48 92) #(134 146 204) #(84 74 140) #(168 184 228)
         #(80 76 130) #(80 76 130) #(80 76 130) #(80 76 130) #(80 76 130) #(80 76 130) #(80 76 130)))

    ;; Past Home, each world is ten times as wide as the last, so an eighth of one's radius, where a kaiju
    ;; can leave it, is an eightieth of the next one's.
    (define solar-bodies
      (vector
       (make-body "MOON"     4000.0 moon-look    '#(146 154 172) 'moon      0.22 0.42 0.35)
       (make-body "HOME"    10000.0 home-look    '#(60 110 190)  'temperate 0.38 0.28 1.65)
       (make-body "PELAGIA" 100000.0 pelagia-look '#(64 178 196)  'ocean     0.56 0.19 3.10)
       (make-body "EMBER"   1e6 ember-look   '#(200 110 70)  'volcanic  0.73 0.13 4.45)
       (make-body "FROST"   1e7 frost-look   '#(110 170 210) 'glacial   0.86 0.09 5.65)
       (make-body "SLEEPER" 1e8 sleeper-look '#(150 84 110)  'living    0.98 0.05 0.90)
       ;; Each can be eaten by the time the ones before it have been, from the start of the last stage to its end, without Frost.
       (make-body "TALLOW"    4.6e6 moon-look    '#(178 172 156) 'barren 0.30 0.21 2.30)
       (make-body "GRIST"     6e6   ember-look   '#(190 128 96)  'barren 0.47 0.16 5.20)
       (make-body "VESPER"    8e6   frost-look   '#(150 186 214) 'barren 0.64 0.12 0.40)
       (make-body "MARROW"    1.1e7 pelagia-look '#(120 188 178) 'barren 0.79 0.10 2.90)
       (make-body "LANTERN"   1.55e7 amber-look   '#(236 190 120) 'gas    0.92 0.08 3.90)
       (make-body "HOLLOW"    2.1e7 violet-look  '#(130 136 214) 'gas    0.30 0.21 5.40)
       (make-body "AUGUR"     2.9e7 amber-look   '#(214 150 104) 'ringed 0.64 0.12 3.50)
       (make-body "THRENODY"  3.9e7 violet-look  '#(104 150 206) 'gas    0.79 0.10 6.00)
       (make-body "OLD GLUT"  5.4e7 amber-look   '#(226 172 146) 'gas    0.47 0.16 2.10)
       (make-body "PALE KING" 7.3e7 violet-look  '#(196 200 236) 'ringed 0.92 0.08 0.70)))

    (define (solar-body-count) (vector-length solar-bodies))
    (define landable-count 6)

    (define (valid-body-index? idx)
      (and (integer? idx) (exact? idx) (>= idx 0) (< idx (solar-body-count))))

    (define (solar-body-ref idx)
      (vector-ref solar-bodies idx))

    ;; Planets are numbered HOME, EMBER, FROST, MOON, PELAGIA, SLEEPER everywhere else, and in saves. The rest are the same.
    (define (planet->solar-idx p)
      (case p ((0) 1) ((1) 3) ((2) 4) ((3) 0) ((4) 2) (else p)))
    (define (solar->planet-idx s)
      (case s ((0) 3) ((1) 0) ((2) 4) ((3) 1) ((4) 2) (else s)))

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

    ;; Where each body is in open space, in meters from the middle of Home. They hold still. Distances grow with the
    ;; worlds: at the size a trip first becomes possible, it takes from 2 to 5 minutes. The ones past the Sleeper are around
    ;; it, some 1,000 times as far away as a kaiju is tall when it can eat them.
    (define places
      '#(#(7.0e5 1.6e5 3.5e5) #(0.0 0.0 0.0) #(-4.2e5 -3.0e5 1.1e6) #(-1.1e7 5.0e6 -1.15e7) #(1.2e8 -4.0e7 -1.25e8) #(4.2e8 9.4e8 1.82e9)
         #(9.6e9 3.1e9 8.8e9) #(-8.4e9 5.6e9 1.36e10) #(1.02e10 -1.18e10 1.68e10) #(-3.0e10 -8.0e9 2.3e10) #(4.2e10 1.9e10 2.9e10)
         #(-1.5e10 5.4e10 4.8e10) #(-7.4e10 -3.2e10 5.4e10) #(8.6e10 -4.6e10 8.4e10) #(-6.2e10 9.8e10 1.32e11) #(1.42e11 7.4e10 1.72e11)))
    (define (body-place idx) (vector-ref places idx))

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
