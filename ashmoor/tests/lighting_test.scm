(import (scheme base) (scheme cxr) (check) (ashmoor rng) (ashmoor world) (ashmoor moor) (ashmoor raycast)
        (ashmoor lighting))

(define (every? ok? xs)
  (or (null? xs) (and (ok? (car xs)) (every? ok? (cdr xs)))))

;; Floor bands run far to near and tile the floor from horizon to screen bottom.
(define (check-bands name horizon height focal eye phase)
  (let* ((bands (floor-bands horizon height focal eye phase))
         (last-y (let loop ((bs bands) (y horizon))
                   (if (null? bs)
                       y
                       (let ((b (car bs)))
                         (check-near (string-append name ": no gaps") y (car b))
                         (check-true (string-append name ": positive height") (> (cadr b) 0))
                         (loop (cdr bs) (+ (car b) (cadr b))))))))
    (check-near (string-append name ": reaches the bottom") height last-y)
    (check-true (string-append name ": nearer bands are lower")
                (let loop ((bs bands))
                  (or (null? (cdr bs))
                      (and (> (caddr (car bs)) (caddr (cadr bs))) (loop (cdr bs))))))
    (check-true (string-append name ": small batch") (< (length bands) 200))
    (check-true (string-append name ": has stone joints")
                (pair? (let loop ((bs bands))
                         (cond ((null? bs) '())
                               ((eq? (cadddr (car bs)) 'joint) bs)
                               (else (loop (cdr bs)))))))))

(check-bands "960x540" 270 540 640.0 0.5 0)
(check-bands "1280x720" 360 720 853.3 0.5 0.4)
(check-bands "1920x1080" 540 1080 1280.0 0.5 1.7)
(check-bands "looking down" 86 540 640.0 0.5 0.99)
(check-bands "looking up" 453 540 640.0 0.5 0.03)
(check-bands "vaulting" 270 540 640.0 1.3 1.0)

;; Walking forward pulls the stone joints toward the viewer.
(define (nearest-joint phase)
  (let loop ((bs (reverse (floor-bands 270 540 640.0 0.5 phase))))
    (if (eq? (cadddr (car bs)) 'joint) (car (car bs)) (loop (cdr bs)))))
(check-true "joints scroll with movement" (> (nearest-joint 0.2) (nearest-joint 0.0)))

;; Sconces: deterministic, on masonry faces, standing in open floor, spread out.
(define (check-sconces seed)
  (let* ((w (generate-dungeon (make-rng seed)))
         (sconces (wall-sconces w)))
    (check-true "every crypt has sconces" (> (length sconces) 2))
    (check-equal "sconces are deterministic" sconces
                 (wall-sconces (generate-dungeon (make-rng seed))))
    (check-true "sconces stand clear of walls"
                (every? (lambda (s) (not (solid? w (car s) (cadr s)))) sconces))
    (check-true "sconces hang on masonry"
                (every? (lambda (s)
                          (let ((masonry? (lambda (dx dy)
                                            (memv (tile-at w (+ (car s) dx) (+ (cadr s) dy))
                                                  (list tile:stone tile:moss)))))
                            (or (masonry? 0.2 0) (masonry? -0.2 0) (masonry? 0 0.2) (masonry? 0 -0.2))))
                        sconces))
    (check-true "sconces leave darkness between pools"
                (every? (lambda (s)
                          (every? (lambda (o)
                                    (or (eq? s o)
                                        (let ((dx (- (car s) (car o))) (dy (- (cadr s) (cadr o))))
                                          (> (+ (* dx dx) (* dy dy)) 9))))
                                  sconces))
                        sconces))))
(for-each check-sconces '(1 7 42 99))

;; Light pools. The town square west of the shrine is open floor.
(define town (make-town))
(define grid (make-light-grid town (list (make-light 109.5 107.5 '(1.0 0.5 0.0)))))
(define (red x y) (car (light-at grid x y 0.0)))
(check-true "bright beside the light" (> (red 109.5 107.6) 0.5))
(check-true "fades with distance" (> (red 109.5 107.6) (red 108.5 107.5) (red 107.5 107.5) 0))
(check-equal "nothing past the radius" '(0 0 0) (light-at grid 105.5 107.5 0.0))
(check-equal "walls block light" '(0 0 0) (light-at grid 112.1 107.5 0.0))
(check-equal "out of bounds is dark" '(0 0 0) (light-at grid -3 999 0.0))
(check-near "tint scales each channel" (* 0.5 (red 108.5 107.5)) (cadr (light-at grid 108.5 107.5 0.0)))
(check-true "light flickers" (not (= (red 109.5 107.6) (car (light-at grid 109.5 107.6 0.1)))))

;; The Hearth Shrine glows on every open face.
(let ((shrine (shrine-lights town)))
  (check-equal "one light per open shrine face" 8 (length shrine))
  (let ((g (make-light-grid town (map (lambda (s) (make-light (car s) (cadr s) '(1 1 1))) shrine))))
    (check-true "lit from the south" (> (car (light-at g 111.0 108.5 0.0)) 0.3))
    (check-true "lit from the north" (> (car (light-at g 111.0 105.5 0.0)) 0.3))))

(check-done)
