;; Ashmoor cartridge: input, the first-person view, and menus.
;; Game rules live in lib/ashmoor/.
(import (scheme base) (scheme cxr) (scheme inexact) (scheme process-context)
        (ashmoor world) (ashmoor raycast) (ashmoor character) (ashmoor combat)
        (ashmoor creature) (ashmoor dialogue) (ashmoor game))

(define game (make-game))

(define screen-w 960)
(define screen-h 540)
(define base-horizon (/ screen-h 2))
(define look-pitch 0) ; pixels the horizon is shifted by mouse look
(define horizon base-horizon)
(define pi (* 4 (atan 1)))
(define plane-len 0.75)
(define focal (/ (/ screen-w 2) plane-len))
(define col-w 4)
(define columns (quotient screen-w col-w))
(define zbuf (make-vector columns 1e30))

(define (clamp v lo hi) (max lo (min hi v)))
(define (lerp a b t) (+ a (* (- b a) t)))
(define (int v) (exact (floor v)))

(define (wrap-angle a)
  (- a (* 2 pi (floor (/ (+ a pi) (* 2 pi))))))

;; Input

(define key-codes
  (append
    '((13 . return) (27 . escape) (8 . backspace) (32 . space) (9 . tab) (130 . up) (131 . down))
    (map (lambda (c) (cons (char->integer c) (string->symbol (string c)))) (string->list "wsefhqrjcm"))
    (map (lambda (c) (cons (char->integer c) c)) (string->list "0123456789"))))

(define (any-down? . codes)
  (and (pair? codes)
       (or (km/key-down? (car codes)) (apply any-down? (cdr codes)))))

;; The later direction wins when both are held.
(define (axis negative? positive?)
  (cond (positive? 1) (negative? -1) (else 0)))

(define mouse-yaw-sensitivity 0.0025) ; radians per pixel
(define mouse-pitch-sensitivity 1.0)  ; horizon pixels per pixel

(define (km-update frame-dt)
  (when (and (eq? (game-state game) 'title) (km/key-pressed? 27))
    (exit))
  (let ((dt (min frame-dt 1/30))
        (uncaptured-by-esc? #f))
    (when (and (eq? (game-state game) 'explore) (km/mouse-captured?) (km/key-pressed? 27))
      (km/mouse-capture! #f)
      (set! uncaptured-by-esc? #t))
    (for-each (lambda (k)
                (when (and (km/key-pressed? (car k))
                           (not (and uncaptured-by-esc? (= (car k) 27))))
                  (game-key! game (cdr k))))
              key-codes)
    ;; Click captures the mouse for relative look; ESC (or any menu) releases it.
    (if (eq? (game-state game) 'explore)
        (begin
          (when (km/mouse-pressed? 0)
            (if (km/mouse-captured?)
                (game-key! game 'space)
                (km/mouse-capture! #t)))
          (when (km/mouse-captured?)
            (game-turn! game (* mouse-yaw-sensitivity (km/mouse-dx)))
            (set! look-pitch (clamp (- look-pitch (* mouse-pitch-sensitivity (km/mouse-dy)))
                                    -180 180))))
        (when (km/mouse-captured?)
          (km/mouse-capture! #f)))
    (set! horizon (+ base-horizon look-pitch))
    (game-update! game dt
                  (axis (any-down? 115 131) (any-down? 119 130))
                  (axis (km/key-down? 97) (km/key-down? 100))
                  (axis (km/key-down? 128) (km/key-down? 129)))
    (for-each (lambda (s) (ash-update! s dt)) ash)
    (publish-state!)))

(define (publish-state!)
  (km/set-state! "screen" (game-state game))
  (unless (memq (game-state game) '(title chargen))
    (let ((c (game-character game)))
      (km/set-state! "seed" (game-seed game))
      (km/set-state! "location" (world-name (game-world game)))
      (km/set-state! "quest-stage" (game-quest-stage game))
      (km/set-state! "level" (character-level c))
      (km/set-state! "health" (character-health c))
      (km/set-state! "gold" (character-gold c)))))

;; Pixel art. Each sprite is rows of palette characters; '.' is clear.

(define palette
  '((#\k 20 16 14) (#\r 110 40 30) (#\R 150 60 40) (#\s 210 170 130) (#\h 70 50 40)
    (#\w 225 220 200) (#\g 160 155 140) (#\e 255 140 40) (#\b 110 85 60) (#\B 70 55 40)
    (#\p 220 140 140) (#\y 240 200 60) (#\Y 170 130 30) (#\o 255 120 30) (#\O 255 220 120)
    (#\c 90 200 140) (#\C 190 230 220) (#\m 140 140 150) (#\M 80 80 90) (#\v 50 40 60)
    (#\V 80 65 95) (#\G 150 255 170)))

(define art-npc
  '("......hhhh......" ".....hhhhhh....." "....hhhhhhhh...." "....hhsssshh...."
    "....hhksskhh...." "....hhsssshh...." ".....hssssh....." "......hssh......"
    ".....RRRRRR....." "....RRRyyRRR...." "...RRRRyyRRRR..." "...RRRRRRRRRR..."
    "..sRRRRRRRRRRs.." "..sRRRrRRrRRRs.." "...RRRrRRrRRR..." "...RRRrRRrRRR..."
    "...RRRrRRrRRR..." "..RRRRrRRrRRRR.." "..RRRRrRRrRRRR.." "..RRRRrRRrRRRR.."
    ".RRRRRrRRrRRRRR." ".RRRRRrRRrRRRRR." ".rrrrrrrrrrrrrr." "..kkk......kkk.."))

(define art-skeleton
  '("......wwww......" ".....wwwwww....." ".....wkwwkw....." ".....wewwew....."
    ".....wwkkww....." "......wkkw......" ".......ww......." "....wwwwwwww...."
    "...w..wggw..w..." "...w.wwggww.w..." "..w...wggw...w.." "..w..wwggww..w.."
    "..m...wggw...m.." "..m...wwww...w.." "..m....ww....w.." "..m...wwww......"
    "..m..ww..ww....." ".....w....w....." ".....w....w....." ".....w....w....."
    ".....g....g....." ".....w....w....." "....ww....ww...." "....gg....gg...."))

(define art-wight
  '("....y.y..y.y...." "....yyyyyyyy...." "....vvvvvvvv...." "...vvkkkkkkvv..."
    "...vvkGkkGkvv..." "...vvkkkkkkvv..." "...vvvkwwkvvv..." "..vvvvvvvvvvvv.."
    ".vvVVvvvvvvVVvv." ".vVVvvvyyvvvVVv." "mvVVvvvvvvvvVVv." "mvVVvvvvvvvvVVv."
    "mwVVvvvvvvvvVVw." "m.VVvvvvvvvvVV.." "m.VVvvvvvvvvVV.." "m.VVvvvvvvvvVV.."
    "m.VvvvvvvvvvvV.." "..VvvvvvvvvvvV.." "..vvvvvvvvvvvv.." "..vvvvvvvvvvvv.."
    ".vvvvvvvvvvvvvv." ".vVvvVvvvVvvVvv." "vvVvvVvvvVvvVvvv" "v.v.v.v..v.v.v.v"))

(define art-rat
  '("................" "...........bb..." "....BBBBB.bbbb.." "..BBbbbbbBbbeb.."
    ".Bbbbbbbbbbbbbbp" "pBbbbbbbbbbbbbb." "p.Bbbbbbbbbbbb.." ".p.BBBBBBBBBB..."
    "..p.p..p..p....." "................"))

(define art-reliquary
  '("....oOOo...." "....oOOo...." "...yyyyyy..." "....YyyY...." "...yyyyyy..."
    "..yyYooYyy.." "..yyoOOoyy.." "..yyYooYyy.." "...yyyyyy..." "....YyyY...."
    "...yyyyyy..." "..YYYYYYYY.."))

(define art-gold
  '("............" "............" ".....yy....." "....yYyy...." "...yyyYyy..."
    "..yYyyyyYy.." ".yyyYyyyyYy." "YYYYYYYYYYYY"))

(define art-potion
  '("...hh..." "...CC..." "...CC..." "..CccC.." ".CccccC." "CccccccC"
    "CccccccC" "CccccccC" "CccccccC" ".CccccC." "..CCCC.." "........"))

(define art-dart
  '("..oooo.." ".oOOOOo." "oOOOOOOo" "oOOyyOOo" "oOOyyOOo" "oOOOOOOo" ".oOOOOo." "..oooo.."))

(define (art->texture rows)
  (let* ((h (length rows)) (w (string-length (car rows)))
         (tex (km/create-texture w h "nearest")))
    (do ((y 0 (+ y 1)) (rows rows (cdr rows))) ((= y h))
      (do ((x 0 (+ x 1))) ((= x w))
        (let ((entry (assv (string-ref (car rows) x) palette)))
          (if entry
              (km/texture-set-pixel! tex x y (cadr entry) (caddr entry) (cadddr entry) 255)
              (km/texture-set-pixel! tex x y 0 0 0 0)))))
    (vector tex w h)))

;; Wall textures, 32 wide and two 32-pixel stories tall, painted with the
;; engine's seeded RNG. Town walls show both stories; barrow walls the lower.

(define (paint-texture shade)
  (let ((tex (km/create-texture 32 64 "nearest")))
    (do ((y 0 (+ y 1))) ((= y 64))
      (do ((x 0 (+ x 1))) ((= x 32))
        (let ((c (shade x y (km/rand-range 0.85 1.15))))
          (km/texture-set-pixel! tex x y (int (clamp (car c) 0 255)) (int (clamp (cadr c) 0 255))
                                 (int (clamp (caddr c) 0 255)) 255))))
    tex))

(define (scale-rgb n r g b) (list (* n r) (* n g) (* n b)))

(define (tiled shade)
  (lambda (x y n) (shade x (modulo y 32) n)))

;; The door fills the lower story; the mound's stone rises above it.
(define (door-stories x y n)
  (if (< y 32) (stone-shade x y n) (door-shade x (- y 32) n)))

(define (brick x y n r g b)
  (let* ((row (quotient y 8)) (offset (if (even? row) 0 8)))
    (if (or (= (modulo y 8) 0) (= (modulo (+ x offset) 16) 0))
        (scale-rgb n 45 40 38)
        (scale-rgb n r g b))))

(define (stone-shade x y n) (brick x y n 105 98 90))

(define (moss-shade x y n)
  (if (< (+ (abs (- x 10)) (* 2 (abs (- y 22))) (* 20 (- n 0.85))) 14)
      (scale-rgb n 60 110 50)
      (stone-shade x y n)))

(define (house-shade x y n)
  (cond ((or (< x 3) (> x 28) (< y 3) (<= 15 y 17) (= (abs (- x (- 31 y))) 1))
         (scale-rgb n 85 58 36))
        ((and (<= 11 x 20) (<= 5 y 12))
         (if (or (= x 15) (= x 16) (= y 8)) (scale-rgb n 85 58 36) (list 60 55 40)))
        (else (scale-rgb n 205 192 168))))

(define (cliff-shade x y n)
  (let ((band (modulo (+ y (quotient x 6)) 7)))
    (scale-rgb n (+ 90 (* 4 band)) (+ 78 (* 3 band)) (+ 66 (* 2 band)))))

;; Stone with a glowing ember slit, for the hearth shrine.
(define (shrine-shade x y n)
  (cond ((and (<= 14 x 17) (<= 6 y 27))
         (if (> y 20) (list 255 (* n 150) 40) (scale-rgb n 40 26 20)))
        ((and (<= 12 x 19) (<= 4 y 29)) (scale-rgb n 150 140 125))
        (else (brick x y n 125 120 112))))

(define (door-shade x y n)
  (cond ((or (< x 4) (> x 27) (< y 3)) (stone-shade x y n))
        ((or (<= 7 y 9) (<= 23 y 25)) (scale-rgb n 70 70 78))
        ((= (modulo x 6) 3) (scale-rgb n 55 36 22))
        (else (scale-rgb n 112 76 46))))

(define (stairs-shade x y n)
  (if (< (modulo y 6) 2) (scale-rgb n 150 145 135) (scale-rgb n 85 80 75)))

(define wall-textures #f)
(define sprites #f)

(define (km-init)
  (set! wall-textures
    (vector #f
            (paint-texture (tiled stone-shade)) (paint-texture (tiled house-shade))
            (paint-texture (tiled cliff-shade)) (paint-texture door-stories)
            (paint-texture (tiled stairs-shade)) (paint-texture (tiled shrine-shade))
            (paint-texture (tiled moss-shade))))
  (set! sprites
    (list (cons 'npc (art->texture art-npc)) (cons 'skeleton (art->texture art-skeleton))
          (cons 'wight (art->texture art-wight)) (cons 'rat (art->texture art-rat))
          (cons 'reliquary (art->texture art-reliquary)) (cons 'gold (art->texture art-gold))
          (cons 'potion (art->texture art-potion)) (cons 'dart (art->texture art-dart)))))

;; Falling ash, in screen space. Uses the engine's RNG so it never disturbs the game's.
;; A fleck is a vector: x y speed drift.

(define (make-fleck)
  (vector (km/rand-range 0 screen-w) (km/rand-range 0 screen-h)
          (km/rand-range 20 60) (km/rand-range -15 15)))

(define ash
  (let loop ((n 90) (acc '()))
    (if (= n 0) acc (loop (- n 1) (cons (make-fleck) acc)))))

(define (ash-update! f dt)
  (vector-set! f 1 (+ (vector-ref f 1) (* (vector-ref f 2) dt)))
  (vector-set! f 0 (+ (vector-ref f 0) (* (vector-ref f 3) dt)))
  (when (> (vector-ref f 1) screen-h)
    (vector-set! f 1 0)
    (vector-set! f 0 (km/rand-range 0 screen-w))))

(define (draw-ash light)
  (let ((v (int (* 200 light))))
    (km/draw-rects-instanced
      (map (lambda (f) (list (vector-ref f 0) (vector-ref f 1) 2 2 v v (- v 10) 170)) ash))))

;; Light

(define (in-town?) (eq? (world-kind (game-world game)) 'town))

;; 1 at noon, 0.3 at midnight.
(define (daylight)
  (let ((hod (- (game-hours game) (* 24 (floor (/ (game-hours game) 24))))))
    (+ 0.3 (* 0.7 (clamp (+ 0.3 (* 1.5 (sin (* 2 pi (/ (- hod 6) 24))))) 0 1)))))

(define (sky-top light) (scale-rgb light 120 80 70))
(define (sky-horizon light) (scale-rgb light 205 150 110))

(define (rgb-lerp a b t)
  (map (lambda (x y) (int (lerp x y t))) a b))

(define (gradient y0 y1 top bottom bands)
  (km/draw-rects-instanced
    (let loop ((i 0) (acc '()))
      (if (= i bands)
          acc
          (let ((c (rgb-lerp top bottom (/ (+ i 0.5) bands)))
                (y (lerp y0 y1 (/ i bands))))
            (loop (+ i 1)
                  (cons (list 0 y screen-w (+ 1 (/ (- y1 y0) bands)) (car c) (cadr c) (caddr c) 255)
                        acc)))))))

;; The volcano on the horizon, north-east of Cinderfell.
(define (draw-volcano light)
  (let ((rel (wrap-angle (- -1.25 (game-angle game)))))
    (when (< (abs rel) 1.3)
      (let* ((x (+ (/ screen-w 2) (* focal (tan rel))))
             (base (+ horizon 4))
             (peak (- horizon 170))
             (c (scale-rgb light 70 50 48))
             (glow (+ 0.7 (* 0.3 (sin (* 2 (km/time)))))))
        (do ((i 0 (+ i 1))) ((= i 5))
          (let ((t (/ (+ i (- (km/time) (* 5 (floor (/ (km/time) 5))))) 5)))
            (km/circle (+ x (* 30 t) (* 10 (sin (+ i (km/time)))))
                       (- peak 10 (* 90 t)) (+ 12 (* 26 t))
                       (int (* light 90)) (int (* light 80)) (int (* light 80)) (int (* 150 (- 1 t))))))
        (km/triangle (- x 420) base (- x 40) peak (+ x 420) base
                     (int (car c)) (int (cadr c)) (int (caddr c)))
        (km/rect (- x 40) peak 80 14 (int (car c)) (int (cadr c)) (int (caddr c)))
        (km/rect (- x 30) (- peak 3) 60 5 255 (int (* 110 glow)) 30)))))

;; Walls

(define (draw-walls)
  (let* ((a (game-angle game)) (dx (cos a)) (dy (sin a))
         (plx (* (- dy) plane-len)) (ply (* dx plane-len))
         (px (game-px game)) (py (game-py game))
         (w (game-world game)) (town? (in-town?))
         (stories (if town? 2 1))
         (light (if town? (daylight) 1.0))
         (fog (sky-horizon light))
         (flicker (+ 0.93 (* 0.07 (sin (* 11 (km/time)))))))
    (let loop ((c 0) (fog-rects '()))
      (if (= c columns)
          (when town? (km/draw-rects-instanced fog-rects))
          (let* ((cam (- (/ (* 2 (+ (* c col-w) 2)) screen-w) 1))
                 (rdx (+ dx (* plx cam))) (rdy (+ dy (* ply cam))))
            (call-with-values
              (lambda () (cast-ray w px py rdx rdy))
              (lambda (dist tile side hit)
                (let* ((dist (max dist 0.05))
                       (line (/ focal dist))
                       (top (- (+ horizon (/ line 2)) (* stories line)))
                       (tx (int (* hit 32)))
                       (tx (if (or (and (= side 0) (> rdx 0)) (and (= side 1) (< rdy 0))) (- 31 tx) tx))
                       (side-shade (if (= side 1) 0.8 1.0))
                       (shade (if town?
                                  (* light side-shade)
                                  (/ (* side-shade flicker) (+ 1 (* 0.06 dist dist)))))
                       (v (int (* 255 shade)))
                       (haze (if town? (clamp (/ (- dist 5) 18) 0 0.85) 0)))
                  (vector-set! zbuf c dist)
                  (km/sprite (vector-ref wall-textures tile) tx (- 64 (* 32 stories)) 1 (* 32 stories)
                             (* c col-w) top col-w (* stories line)
                             0 #f #f v (if town? v (int (* 215 shade))) (if town? v (int (* 170 shade))) 255)
                  (loop (+ c 1)
                        (if (> haze 0)
                            (cons (list (* c col-w) top col-w (* stories line)
                                        (int (car fog)) (int (cadr fog)) (int (caddr fog)) (int (* 255 haze)))
                                  fog-rects)
                            fog-rects))))))))))

;; Billboards: (kind x y height elevation flash)

(define (billboards)
  (append
    (map (lambda (it) (list (item-kind it) (item-x it) (item-y it)
                            (case (item-kind it)
                              ((npc) 0.95) ((reliquary) 0.35) ((gold) 0.22) (else 0.3))
                            0 0))
         (game-items game))
    (map (lambda (cr) (list (creature-kind cr) (creature-x cr) (creature-y cr)
                            (creature-scale cr) 0 (creature-flash cr)))
         (filter creature-alive? (game-creatures game)))
    (map (lambda (p) (list 'dart (projectile-x p) (projectile-y p) 0.2 0.35 0))
         (game-projectiles game))))

(define (filter keep? xs)
  (cond ((null? xs) '())
        ((keep? (car xs)) (cons (car xs) (filter keep? (cdr xs))))
        (else (filter keep? (cdr xs)))))

(define (sort-by key xs)
  (define (insert x sorted)
    (if (or (null? sorted) (>= (key x) (key (car sorted))))
        (cons x sorted)
        (cons (car sorted) (insert x (cdr sorted)))))
  (let loop ((xs xs) (acc '()))
    (if (null? xs) acc (loop (cdr xs) (insert (car xs) acc)))))

(define (draw-billboards)
  (let* ((a (game-angle game)) (dx (cos a)) (dy (sin a))
         (plx (* (- dy) plane-len)) (ply (* dx plane-len))
         (inv (/ 1.0 (- (* plx dy) (* dx ply))))
         (px (game-px game)) (py (game-py game))
         (town? (in-town?))
         (light (if town? (daylight) 1.0))
         (placed
           (map (lambda (b)
                  (let ((rx (- (cadr b) px)) (ry (- (caddr b) py)))
                    (cons (* inv (+ (* (- ply) rx) (* plx ry)))
                          (cons (* inv (- (* dy rx) (* dx ry))) b))))
                (billboards))))
    (for-each
      (lambda (p)
        (let ((depth (car p)) (tx (cadr p)) (b (cddr p)))
          (when (> depth 0.2)
            (let* ((art (cdr (assq (car b) sprites)))
                   (tex (vector-ref art 0)) (aw (vector-ref art 1)) (ah (vector-ref art 2))
                   (hpx (/ (* focal (list-ref b 3)) depth))
                   (wpx (* hpx (/ aw ah)))
                   (cx (* (/ screen-w 2) (+ 1 (/ tx depth))))
                   (floor-y (+ horizon (/ (* focal 0.5) depth)))
                   (top (- floor-y hpx (/ (* focal (list-ref b 4)) depth)))
                   (left (- cx (/ wpx 2)))
                   (shade (if town? light (/ 1 (+ 1 (* 0.06 depth depth)))))
                   (hurt? (> (list-ref b 5) 0))
                   (glow? (memq (car b) '(dart reliquary)))
                   (r (int (* 255 (if glow? 1 shade))))
                   (g (int (* (if hurt? 80 255) (if glow? 1 shade))))
                   (bl (int (* (if hurt? 80 (if town? 255 210)) (if glow? 1 shade)))))
              (do ((c (max 0 (int (/ left col-w))) (+ c 1)))
                  ((or (>= c columns) (> (* c col-w) (+ left wpx))))
                (when (< depth (vector-ref zbuf c))
                  (let ((sx (clamp (int (* aw (/ (- (+ (* c col-w) 2) left) wpx))) 0 (- aw 1))))
                    (km/sprite tex sx 0 1 ah (* c col-w) top col-w hpx 0 #f #f r g bl 255))))))))
      (sort-by car placed))))

;; The sword in hand; a swing sweeps it across the view.
(define (draw-weapon)
  (let* ((t (/ (game-swing-time game) 0.3))
         (arc (sin (* pi (- 1 t))))
         (swinging? (> t 0))
         (hx (if swinging? (- 780 (* 260 arc)) 790))
         (hy (if swinging? (+ 520 (* 10 arc)) 540))
         (tip-x (if swinging? (- 860 (* 520 arc)) 850))
         (tip-y (if swinging? (+ 300 (* 140 arc)) 330))
         (nx (- (- tip-y hy))) (ny (- tip-x hx))
         (len (sqrt (+ (* nx nx) (* ny ny))))
         (ux (* 9 (/ nx len))) (uy (* 9 (/ ny len)))
         (gx (lerp hx tip-x 0.18)) (gy (lerp hy tip-y 0.18)))
    (km/triangle (+ gx ux) (+ gy uy) (- gx ux) (- gy uy) tip-x tip-y 190 190 200)
    (km/triangle (+ gx (* 0.3 ux)) (+ gy (* 0.3 uy)) gx gy tip-x tip-y 235 235 240)
    (km/line (+ gx (* 3 ux)) (+ gy (* 3 uy)) (- gx (* 3 ux)) (- gy (* 3 uy)) 7 120 90 40)
    (km/line hx hy gx gy 10 70 45 30)))

;; HUD

(define (text str x y scale r g b a)
  (km/text str x y scale r g b a))

(define (text-center str y scale r g b a)
  (text str (floor (/ (- screen-w (* 6 scale (string-length str))) 2)) y scale r g b a))

(define (bar x y value max-value r g b)
  (km/rect x y 160 10 20 18 16 200)
  (km/rect x y (* 160 (clamp (/ value (max 1 max-value)) 0 1)) 10 r g b 255)
  (km/rect-lines x y 160 10 1 200 180 140 200))

(define (draw-compass)
  (km/rect 360 8 240 18 20 16 14 170)
  (km/rect-lines 360 8 240 18 1 200 170 120 200)
  (km/push-clip 360 8 240 18)
  (for-each
    (lambda (mark)
      (let ((rel (wrap-angle (- (cdr mark) (game-angle game)))))
        (when (< (abs rel) 1.7)
          (let ((x (+ 480 (* rel (/ 120 1.6)))))
            (if (string? (car mark))
                (text (car mark) (- x 4) 12 1.5 240 210 150 255)
                (km/rect x 20 1 5 200 170 120 200))))))
    (append (list (cons "N" (* -0.5 pi)) (cons "E" 0) (cons "S" (* 0.5 pi)) (cons "W" pi))
            (map (lambda (i) (cons #f (* i 0.25 pi))) '(-3 -1 1 3))))
  (km/pop-clip))

(define (draw-messages)
  (let loop ((ms (reverse (let take ((ms (game-messages game)) (n 5))
                            (if (or (null? ms) (= n 0)) '() (cons (car ms) (take (cdr ms) (- n 1)))))))
             (y 36))
    (when (pair? ms)
      (let ((alpha (int (* 255 (clamp (cdar ms) 0 1)))))
        (text (caar ms) 13 (+ y 1) 1.5 0 0 0 alpha)
        (text (caar ms) 12 y 1.5 240 225 190 alpha))
      (loop (cdr ms) (+ y 16)))))

(define (draw-hud)
  (let ((c (game-character game)))
    (bar 16 486 (character-health c) (max-health c) 200 40 40)
    (bar 16 500 (character-magicka c) (max-magicka c) 50 80 210)
    (bar 16 514 (character-fatigue c) (max-fatigue c) 50 170 70)
    (text (string-append (number->string (character-health c)) "/" (number->string (max-health c)))
          182 485 1.2 230 200 190 220)
    (text (string-append (number->string (int (character-magicka c))) "/" (number->string (max-magicka c)))
          182 499 1.2 190 200 240 220)
    (text (string-append "Potions: " (number->string (game-potions game))
                         "   Marks: " (number->string (character-gold c)))
          16 468 1.2 230 210 160 220))
  (let ((where (string-append (world-name (game-world game)) "   " (hours->clock (game-hours game)))))
    (text where (- screen-w 12 (* 6 1.2 (string-length where))) 516 1.2 230 210 160 220))
  (draw-compass)
  (km/rect (- (/ screen-w 2) 1) (- horizon 6) 2 12 255 240 210 160)
  (km/rect (- (/ screen-w 2) 6) (- horizon 1) 12 2 255 240 210 160)
  (let ((prompt (game-prompt game)))
    (when prompt (text-center prompt (+ horizon 20) 1.5 255 235 180 255)))
  (draw-messages)
  (when (game-show-map? game) (draw-automap)))

(define (draw-automap)
  (let* ((w (game-world game)) (ww (world-w w)) (wh (world-h w))
         (cell (floor (min (/ 220 ww) (/ 220 wh))))
         (x0 (- screen-w 20 (* cell ww))) (y0 40))
    (km/rect (- x0 6) (- y0 6) (+ 12 (* cell ww)) (+ 12 (* cell wh)) 30 24 18 220)
    (km/rect-lines (- x0 6) (- y0 6) (+ 12 (* cell ww)) (+ 12 (* cell wh)) 1 200 170 120 220)
    (km/draw-rects-instanced
      (let loop ((i 0) (acc '()))
        (if (= i (* ww wh))
            acc
            (let ((x (modulo i ww)) (y (quotient i ww)))
              (loop (+ i 1)
                    (if (explored? w x y)
                        (let ((t (tile-at w x y)))
                          (cons (cond ((= t tile:floor) (list (+ x0 (* x cell)) (+ y0 (* y cell)) cell cell 170 150 115 255))
                                      ((or (= t tile:door) (= t tile:stairs))
                                       (list (+ x0 (* x cell)) (+ y0 (* y cell)) cell cell 230 140 40 255))
                                      (else (list (+ x0 (* x cell)) (+ y0 (* y cell)) cell cell 70 58 45 255)))
                                acc))
                        acc))))))
    (let ((px (+ x0 (* cell (game-px game)))) (py (+ y0 (* cell (game-py game))))
          (a (game-angle game)))
      (km/triangle (+ px (* 6 (cos a))) (+ py (* 6 (sin a)))
                   (+ px (* 4 (cos (+ a 2.4)))) (+ py (* 4 (sin (+ a 2.4))))
                   (+ px (* 4 (cos (- a 2.4)))) (+ py (* 4 (sin (- a 2.4))))
                   255 60 40))))

(define (draw-key-hints)
  (text-center "WASD move  MOUSE look  SPACE strike  F dart  H mend  E use  Q potion  R rest  M map  J journal  C self"
               (- screen-h 14) 1.0 180 160 130 200))

;; The world view

(define (draw-world)
  (if (in-town?)
      (let ((light (daylight)))
        (gradient 0 horizon (sky-top light) (sky-horizon light) 16)
        (draw-volcano light)
        (gradient horizon screen-h (scale-rgb light 95 80 65) (scale-rgb light 60 48 40) 12))
      (begin
        (gradient 0 horizon '(22 18 16) '(6 5 5) 10)
        (gradient horizon screen-h '(6 5 5) '(48 38 30) 10)))
  (draw-walls)
  (draw-billboards)
  (when (in-town?) (draw-ash (daylight))))

;; Panels

(define (panel x y w h title)
  (km/rect x y w h 28 22 18 235)
  (km/rect-lines x y w h 2 200 170 120 255)
  (km/rect x y w 24 70 50 34 255)
  (text title (+ x 10) (+ y 6) 1.5 245 225 180 255))

(define (draw-lines lines x y scale r g b)
  (let loop ((ls lines) (y y))
    (when (pair? ls)
      (text (car ls) x y scale r g b 255)
      (loop (cdr ls) (+ y (* 11 scale))))))

(define (draw-dialogue)
  (let* ((stage (game-quest-stage game)) (ts (topics stage)))
    (panel 100 70 760 400 npc-name)
    (draw-lines (word-wrap (game-dialogue-text game) 54) 116 110 1.5 230 215 185)
    (km/rect 620 100 224 300 40 32 26 255)
    (let loop ((ts ts) (i 0))
      (when (pair? ts)
        (let ((y (+ 110 (* 22 i))))
          (when (= i (game-dialogue-index game))
            (km/rect 624 (- y 4) 216 20 110 80 50 255))
          (text (cdar ts) 632 y 1.5 140 170 230 255))
        (loop (cdr ts) (+ i 1))))
    (text "W/S choose a topic   ENTER ask   ESC goodbye" 116 444 1.2 170 150 120 255)))

(define (draw-journal)
  (km/rect 140 40 680 460 214 196 156 250)
  (km/rect-lines 140 40 680 460 3 120 90 50 255)
  (km/rect 478 50 4 440 150 125 85 255)
  (text "JOURNAL" 170 56 2.0 90 60 30 255)
  (let ((entries (reverse (game-journal game))))
    (if (null? entries)
        (text "Nothing written yet." 170 96 1.5 90 70 50 255)
        (let loop ((es entries) (x 170) (y 96))
          (when (pair? es)
            (let* ((lines (word-wrap (cdar es) 32))
                   (height (+ 16 (* 16 (length lines)) 12)))
              (if (and (> (+ y height) 480) (= x 170))
                  (loop es 500 96)
                  (begin
                    (text (hours->clock (caar es)) x y 1.5 140 40 30 255)
                    (draw-lines lines x (+ y 16) 1.5 50 35 20)
                    (loop (cdr es) x (+ y height)))))))))
  (text "ESC or J to close" 170 478 1.2 110 85 55 255))

(define (title-case sym)
  (let ((s (symbol->string sym)))
    (string-append (string (char-upcase (string-ref s 0))) (substring s 1 (string-length s)))))

(define (draw-sheet)
  (let ((c (game-character game)))
    (panel 160 50 640 440 (string-append "Outlander, " (class-name (character-class c))
                                         ", level " (number->string (character-level c))))
    (text "ATTRIBUTES" 180 90 1.5 240 200 120 255)
    (let loop ((as attributes) (y 112))
      (when (pair? as)
        (text (title-case (car as)) 180 y 1.5 220 205 180 255)
        (text (number->string (character-attribute c (car as))) 330 y 1.5 255 255 255 255)
        (loop (cdr as) (+ y 18))))
    (text "SKILLS" 420 90 1.5 240 200 120 255)
    (let loop ((ss skills) (y 112))
      (when (pair? ss)
        (let* ((s (car ss))
               (cls (character-class c))
               (kind (if (memq s (class-majors cls)) "major" "minor")))
          (text (string-append (title-case s) " (" kind ")") 420 y 1.5 220 205 180 255)
          (text (number->string (character-skill c s)) 640 y 1.5 255 255 255 255)
          (km/rect 680 (+ y 2) 90 8 50 40 32 255)
          (km/rect 680 (+ y 2) (* 90 (clamp (/ (character-skill-xp c s) (skill-needed c s)) 0 1)) 8
                   200 160 80 255))
        (loop (cdr ss) (+ y 18))))
    (text (string-append "Level progress: " (number->string (character-level-progress c)) "/10")
          420 220 1.5 220 205 180 255)
    (text (string-append "Health " (number->string (character-health c)) "/" (number->string (max-health c))
                         "   Magicka " (number->string (int (character-magicka c))) "/" (number->string (max-magicka c))
                         "   Fatigue " (number->string (int (character-fatigue c))) "/" (number->string (max-fatigue c)))
          180 270 1.5 220 205 180 255)
    (text "SPELLS" 180 300 1.5 240 200 120 255)
    (let loop ((sp spells) (y 322) (keys '("F" "H")))
      (when (pair? sp)
        (text (string-append (car keys) "  " (spell-name (car sp)) "  (" (number->string (spell-cost (car sp)))
                             " magicka, " (number->string (cast-chance c (car sp))) "% chance)")
              180 y 1.5 220 205 180 255)
        (loop (cdr sp) (+ y 18) (cdr keys))))
    (text (string-append "Marks " (number->string (character-gold c))
                         "   Potions " (number->string (game-potions game))
                         "   Foes slain " (number->string (game-kills game)))
          180 380 1.5 220 205 180 255)
    (text "ESC or C to close" 180 464 1.2 170 150 120 255)))

(define (draw-levelup)
  (let ((c (game-character game)))
    (panel 260 60 440 420 (string-append "You have reached level " (number->string (+ 1 (character-level c)))))
    (draw-lines (word-wrap "Your days on the moor have changed you. Choose three attributes to raise." 44)
                280 96 1.5 230 215 185)
    (let loop ((as attributes) (i 0))
      (when (pair? as)
        (let* ((a (car as)) (y (+ 150 (* 24 i)))
               (chosen? (memq a (game-levelup-chosen game))))
          (when (= i (game-levelup-index game))
            (km/rect 276 (- y 4) 408 20 110 80 50 255))
          (text (string-append (if chosen? "* " "  ") (title-case a)) 284 y 1.5
                (if chosen? 255 220) (if chosen? 220 205) (if chosen? 120 180) 255)
          (text (number->string (character-attribute c a)) 500 y 1.5 255 255 255 255)
          (text (string-append "x" (number->string (attribute-multiplier c a))) 580 y 1.5 140 200 140 255))
        (loop (cdr as) (+ i 1))))
    (text "W/S choose   ENTER mark (the third confirms)" 280 446 1.2 170 150 120 255)))

(define (draw-title)
  (gradient 0 horizon '(40 22 20) '(150 80 50) 16)
  (gradient horizon screen-h '(50 38 30) '(18 14 12) 10)
  (let ((x 620) (peak (- horizon 140)))
    (km/triangle (- x 380) (+ horizon 4) (- x 50) peak (+ x 380) (+ horizon 4) 30 20 20)
    (km/rect (- x 50) peak 100 16 30 20 20)
    (km/rect (- x 38) (- peak 3) 76 5 255 (int (+ 80 (* 30 (sin (* 2 (km/time)))))) 30))
  (draw-ash 0.9)
  (text-center "ASHMOOR" 70 6.0 245 200 140 255)
  (text-center "a tale of the ash moors" 120 2.0 220 170 120 230)
  (text-center "Seed (optional):" 300 1.5 200 180 150 220)
  (km/rect 370 320 220 24 30 24 20 230)
  (km/rect-lines 370 320 220 24 1 200 150 100 220)
  (text (string-append (game-seed-input game) (if (even? (int (* 2 (km/time)))) "_" ""))
        378 327 1.5 255 210 150 255)
  (text-center "Press ENTER to begin your journey" 370 1.5 230 200 160
               (int (* 255 (+ 0.7 (* 0.3 (sin (* 3 (km/time))))))))
  (text-center "ESC to quit" 400 1.2 170 140 110 200))

(define (draw-chargen)
  (gradient 0 screen-h '(30 20 18) '(10 8 8) 12)
  (text-center "WHO ARE YOU, OUTLANDER?" 40 2.5 245 200 140 255)
  (let loop ((cs classes) (i 0))
    (when (pair? cs)
      (let* ((cls (car cs)) (y (+ 100 (* 120 i))) (sel? (= i (game-class-index game))))
        (km/rect 140 y 680 104 (if sel? 70 34) (if sel? 50 26) (if sel? 34 22) 240)
        (km/rect-lines 140 y 680 104 (if sel? 2 1) 200 170 120 255)
        (text (class-name cls) 160 (+ y 12) 2.0 (if sel? 255 220) (if sel? 220 190) 150 255)
        (draw-lines (word-wrap (class-desc cls) 70) 160 (+ y 38) 1.5 220 205 180)
        (text (string-append "Major: " (join (map title-case (class-majors cls)))
                             "   Minor: " (join (map title-case (class-minors cls)))
                             "   Favored: " (join (map title-case (class-favored cls))))
              160 (+ y 78) 1.2 180 200 160 255))
      (loop (cdr cs) (+ i 1))))
  (text-center "W/S choose   ENTER begin   ESC back" 480 1.5 170 150 120 255))

(define (join strs)
  (if (null? (cdr strs)) (car strs) (string-append (car strs) ", " (join (cdr strs)))))

(define (km-draw)
  (km/clear 10 8 8)
  (case (game-state game)
    ((title) (draw-title))
    ((chargen) (draw-chargen))
    (else
     (draw-world)
     (case (game-state game)
       ((explore)
        (draw-weapon)
        (when (> (game-hurt-time game) 0)
          (km/rect 0 0 screen-w screen-h 180 0 0 (int (* 300 (game-hurt-time game)))))
        (draw-hud)
        (draw-key-hints))
       ((dialogue) (draw-dialogue))
       ((journal) (draw-journal))
       ((sheet) (draw-sheet))
       ((levelup) (draw-levelup))
       ((paused)
        (km/rect 0 0 screen-w screen-h 0 0 0 160)
        (text-center "PAUSED" 220 3.0 245 200 140 255)
        (text-center "ENTER to resume   Q to quit to the title" 270 1.5 220 200 170 255))
       ((dead)
        (km/rect 0 0 screen-w screen-h 90 0 0 170)
        (text-center "YOU HAVE DIED" 200 4.0 255 200 180 255)
        (text-center (string-append "Level " (number->string (character-level (game-character game)))
                                    "   Foes slain " (number->string (game-kills game))
                                    "   " (hours->clock (game-hours game)))
                     260 1.5 230 200 180 255)
        (text-center "Press ENTER to return to the title" 300 1.5 220 180 160 255))))))
