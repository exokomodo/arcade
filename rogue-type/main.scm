;; Rogue Type cartridge: input and drawing. Game rules live in lib/rogue-type/.
(import (scheme base) (scheme inexact) (scheme process-context)
        (rogue-type collision) (rogue-type bullet) (rogue-type forcepod)
        (rogue-type player) (rogue-type scrap) (rogue-type enemy) (rogue-type wave)
        (rogue-type boss) (rogue-type shop) (rogue-type scores) (rogue-type game))

(define scores-path
  (let ((home (get-environment-variable "HOME")))
    (and home (string-append home "/.rogue-type-scores.scm"))))
(define scores (load-scores scores-path))

(define game
  (make-game
    (lambda (g)
      (save-score! scores-path (game-seed g) (game-score g) (game-sector g) (game-daily? g))
      (set! scores (load-scores scores-path)))))

;; Input

(define key-codes
  (append
    '((13 . return) (27 . escape) (8 . backspace) (32 . space) (130 . up) (131 . down))
    (map (lambda (c) (cons (char->integer c) (string->symbol (string c)))) (string->list "wsdxz"))
    (map (lambda (c) (cons (char->integer c) c)) (string->list "0123456789"))))

(define (any-down? . codes)
  (and (pair? codes)
       (or (km/key-down? (car codes)) (apply any-down? (cdr codes)))))

;; The later direction wins when both are held.
(define (axis negative? positive?)
  (cond (positive? 1) (negative? -1) (else 0)))

(define (km-update frame-dt)
  (when (and (eq? (game-state game) 'menu) (km/key-pressed? 27))
    (exit))
  (let ((dt (min frame-dt 1/30)))
    (for-each (lambda (k) (when (km/key-pressed? (car k)) (game-key! game (cdr k)))) key-codes)
    (for-each (lambda (s) (star-update! s dt)) stars)
    (game-update! game dt
                  (axis (any-down? 97 128) (any-down? 100 129))
                  (axis (any-down? 119 130) (any-down? 115 131))
                  (any-down? 32 122))
    (publish-state!)))

(define (publish-state!)
  (km/set-state! "screen" (game-state game))
  (unless (eq? (game-state game) 'menu)
    (km/set-state! "run-seed" (game-seed game))
    (km/set-state! "sector" (game-sector game))
    (km/set-state! "wave" (game-wave-number game))
    (km/set-state! "hp" (player-hp (game-player game)))
    (km/set-state! "scrap" (player-scrap (game-player game)))
    (km/set-state! "score" (game-score game))))

;; Starfield. Uses the engine's RNG so it never disturbs the run's.
;; A star is a vector: x y speed brightness.

(define (make-star)
  (vector (km/rand-range 0 screen-w) (km/rand-range 0 screen-h)
          (km/rand-range 20 80) (km/rand-range 77 255)))

(define (star-update! s dt)
  (vector-set! s 0 (- (vector-ref s 0) (* (vector-ref s 2) dt)))
  (when (< (vector-ref s 0) 0)
    (vector-set! s 0 screen-w)
    (vector-set! s 1 (km/rand-range 0 screen-h))))

(define stars
  (let loop ((n 80) (acc '()))
    (if (= n 0) acc (loop (- n 1) (cons (make-star) acc)))))

(define (draw-stars)
  (km/draw-rects-instanced
    (map (lambda (s)
           (let ((v (vector-ref s 3)))
             (list (vector-ref s 0) (vector-ref s 1) 2 2 v v v 204)))
         stars)))

;; Drawing helpers

(define text-scale 1.5)

(define (text-width str)
  (* 6 text-scale (string-length str)))

(define (text str x y r g b a)
  (km/text str x y text-scale r g b a))

(define (text-center str y r g b a)
  (text str (floor (/ (- screen-w (text-width str)) 2)) y r g b a))

(define (text-right str y r g b a)
  (text str (- screen-w 10 (text-width str)) y r g b a))

(define (diamond cx cy radius r g b a)
  (km/triangle (- cx radius) cy cx (- cy radius) (+ cx radius) cy r g b a)
  (km/triangle (- cx radius) cy (+ cx radius) cy cx (+ cy radius) r g b a))

;; Entities

(define (draw-enemies)
  (for-each
    (lambda (e)
      (let ((b (enemy-body e)))
        (when (body-alive? b)
          (km/rect (body-x b) (body-y b) (body-w b) (body-h b) 230 51 51)
          (km/circle (+ (body-x b) 6) (+ (body-y b) (* 0.5 (body-h b))) 4 255 255 77))))
    (wave-enemies (game-wave game))))

(define (draw-scrap)
  (for-each
    (lambda (s)
      (let ((cx (+ (scrap-x s) 5)) (cy (+ (scrap-y s) 5)))
        (diamond cx cy 5 255 217 26 255)
        (diamond cx cy 3 255 255 153 153)))
    (scrap-manager-pickups (game-scraps game))))

(define (draw-bullets)
  (define (rects bullets r g b)
    (km/draw-rects-instanced
      (map (lambda (bl)
             (list (bullet-x bl) (bullet-y bl) (bullet-w bl) (bullet-h bl) r g b 255))
           bullets)))
  (rects (player-bullets (game-bullets game)) 0 255 255)
  (rects (enemy-bullets (game-bullets game)) 255 77 26))

(define (draw-player)
  (let* ((p (game-player game)) (x (player-x p)) (y (player-y p)) (w (player-w p)) (h (player-h p))
         (invuln (player-invuln-time p)))
    ;; Flashes while invulnerable.
    (unless (and (> invuln 0) (even? (exact (floor (* invuln 10)))))
      (km/rect x (+ y 4) (- w 8) (- h 8) 51 204 255)
      (km/triangle (+ x w -8) (+ y 2) (+ x w 4) (+ y (* 0.5 h)) (+ x w -8) (+ y h -2) 51 204 255)
      (km/triangle (+ x 4) (+ y 4) (+ x 14) (- y 4) (+ x 14) (+ y 4) 26 153 230)
      (km/triangle (+ x 4) (+ y h -4) (+ x 14) (+ y h 4) (+ x 14) (+ y h -4) 26 153 230)
      (km/rect (- x 6) (+ y 6) 8 (- h 12) 255 153 26 204))))

(define (draw-pod)
  (let* ((pod (player-pod (game-player game))) (x (pod-x pod)) (y (pod-y pod))
         (glow (+ 0.6 (* 0.4 (sin (* 4 (pod-glow-time pod)))))))
    (km/circle x y (+ pod-radius 6) 0 255 255 (* 38 glow))
    (diamond x y pod-radius 0 230 230 (* 255 glow))
    (diamond x y (* 0.5 pod-radius) 153 255 255 204)))

(define boss-colors '#((51 204 77) (230 153 26) (204 26 153)))

(define (draw-boss)
  (let* ((boss (game-boss game)) (b (boss-body boss))
         (x (body-x b)) (y (body-y b)) (w (body-w b)) (h (body-h b)))
    (when (body-alive? b)
      (apply km/rect x y w h (vector-ref boss-colors (- (boss-phase boss) 1)))
      (km/rect (+ x 8) (+ y 8) (- w 16) (- h 16) 26 26 26 153)
      (km/circle (+ x 15) (+ y (* 0.5 h)) (+ 6 (* 2 (sin (* 5 (boss-time boss))))) 255 0 0)
      (km/rect x (- y 12) w 6 77 77 77)
      (km/rect x (- y 12) (* w (/ (body-hp b) boss-max-hp)) 6 255 26 26))))

;; Screens

(define (draw-hud wave-label)
  (let* ((p (game-player game)) (hp (/ (player-hp p) (player-max-hp p))) (pod (player-pod p)))
    (text "HP" 10 9 255 255 255 230)
    (km/rect 34 8 80 12 77 77 77)
    (km/rect 34 8 (* 80 hp) 12 (* 255 (- 1 hp)) (* 255 hp) 26)
    (text (string-append "Scrap: " (number->string (player-scrap p))) 10 26 255 217 51 255)
    (let ((label (string-append
                   "Pod: "
                   (case (pod-state pod)
                     ((orbiting) "ATTACHED") ((launched) "LAUNCHED") (else "RETURNING"))
                   (if (> (pod-level pod) 0)
                       (string-append " [+" (number->string (pod-level pod)) "]")
                       ""))))
      (case (pod-state pod)
        ((orbiting) (text label 10 42 0 230 230 255))
        ((launched) (text label 10 42 255 153 26 255))
        (else (text label 10 42 153 153 255 255))))
    (text-center (string-append "Sector " (number->string (game-sector game)) " - Wave " wave-label)
                 8 255 255 255 230)
    (if (game-daily? game)
        (text-right "DAILY CHALLENGE" 8 255 204 51 230)
        (text-right (string-append "Seed: " (number->string (game-seed game))) 8 153 153 153 204))))

(define (pulse base)
  (* 255 (+ base (* 0.3 (sin (* 3 (km/time)))))))

(define (draw-menu)
  (text-center "ROGUE TYPE" 60 51 204 255 255)
  (text-center "A Horizontal Bullet Hell Roguelite" 90 255 255 255 204)
  (text-center "Enter seed (optional):" 140 179 179 179 204)
  (km/rect 370 160 220 24 38 38 51 230)
  (km/rect-lines 370 160 220 24 1 102 153 204 204)
  (km/push-clip 374 160 212 24)
  (text (string-append (game-seed-input game)
                       (if (even? (exact (floor (* 2 (km/time))))) "_" ""))
        376 167 51 255 153 255)
  (km/pop-clip)
  (text-center "Press ENTER or SPACE to start" 200 153 153 153 (pulse 0.7))
  (text-center "Press D for DAILY CHALLENGE" 228 255 204 51 230)
  (text-center "(same seed for everyone today)" 246 153 128 38 153)
  (draw-top-scores 290)
  (text-center "WASD/Arrows to move  |  SPACE/Z to shoot  |  X to launch/recall pod  |  ~ for console"
               (- screen-h 50) 102 102 102 153))

(define (draw-top-scores y)
  (text-center "-- TOP SCORES --" y 204 179 51 230)
  (if (null? scores)
      (text-center "No scores yet" (+ y 18) 128 128 128 153)
      (let loop ((i 1) (ss scores))
        (when (and (<= i 3) (pair? ss))
          (let-values (((seed score sector daily?) (apply values (car ss))))
            (text-center
              (string-append "#" (number->string i) "  " (number->string score) " pts  Sector "
                             (number->string sector) "  ["
                             (if daily? "DAILY" (number->string seed)) "]")
              (+ y (* 18 i)) 230 217 102 204))
          (loop (+ i 1) (cdr ss))))))

(define (draw-shop)
  (let ((shop (game-shop game)))
    (km/rect 0 0 screen-w screen-h 0 0 0 217)
    (text-center "=== UPGRADE SHOP ===" 60 255 255 255 255)
    (text-center (string-append "Scrap: " (number->string (player-scrap (game-player game))))
                 85 255 255 255 255)
    (let loop ((i 0) (items (shop-items shop)))
      (when (pair? items)
        (let ((item (car items)) (y (+ 130 (* 60 i))))
          (when (= i (shop-selected shop))
            (km/rect 320 (- y 4) 320 50 77 153 255 77))
          (if (item-purchased? item)
              (text-center (string-append (item-name item) " [PURCHASED]") y 102 102 102 255)
              (begin
                (text-center (string-append (item-name item) "  [" (number->string (item-cost item)) " scrap]")
                             y 255 255 153 255)
                (text-center (item-desc item) (+ y 18) 179 179 179 255))))
        (loop (+ i 1) (cdr items))))
    (text-center "W/S to navigate  |  SPACE to buy  |  ESC/X to continue" (- screen-h 40) 128 128 128 255)))

(define (draw-gameover)
  (text-center "GAME OVER" 200 230 26 26 255)
  (text-center (string-append "Sector " (number->string (game-sector game))
                              " - Wave " (number->string (game-wave-number game)))
               230 255 255 255 204)
  (text-center (string-append "Scrap collected: " (number->string (player-scrap (game-player game))))
               250 255 255 255 204)
  (text-center (string-append "SCORE: " (number->string (game-score game))) 274 255 217 51 255)
  (if (game-daily? game)
      (text-center "DAILY CHALLENGE" 300 255 204 51 255)
      (text-center (string-append "Run Seed: " (number->string (game-seed game))) 300 51 255 153 255))
  (text-center "Press SPACE or ENTER to return to menu" 340 128 128 128 (pulse 0.6)))

(define (km-draw)
  (km/clear 10 10 20)
  (draw-stars)
  (case (game-state game)
    ((menu) (draw-menu))
    ((shop) (draw-shop))
    ((gameover) (draw-gameover))
    ((playing)
     (draw-enemies)
     (draw-scrap)
     (draw-bullets)
     (draw-player)
     (draw-pod)
     (when (wave-cleared? (game-wave game))
       (text-center "WAVE CLEARED!" 260 51 255 102 255))
     (draw-hud (number->string (game-wave-number game))))
    ((boss)
     (draw-scrap)
     (draw-bullets)
     (draw-boss)
     (draw-player)
     (draw-pod)
     (unless (body-alive? (boss-body (game-boss game)))
       (text-center "BOSS DEFEATED!" 260 255 230 51 255))
     (draw-hud "BOSS"))))
