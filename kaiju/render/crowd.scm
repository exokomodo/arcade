;; People and traffic. Included by main.scm, whose state it reads. Everyone is one copy of a mesh, whatever
;; the kaiju's size: a person at first, then a stream of dots, and in the end a string of moving lights.

;; -- Meshes ------------------------------------------------------------------------------------
;; A person faces along z and is one unit tall.
(define (limb! s x0 y0 z0 x1 y1 z1 r color)
  (let* ((at (lambda (x y z i) (vector (+ x (* r (vector-ref '#(-1.0 1.0 1.0 -1.0) i))) y (+ z (* r (vector-ref '#(-1.0 -1.0 1.0 1.0) i)))))) (inside (vector (* 0.5 (+ x0 x1)) (* 0.5 (+ y0 y1)) (* 0.5 (+ z0 z1)))))
    (do ((i 0 (+ i 1))) ((= i 4))
      (let ((k (modulo (+ i 1) 4))) (face! s inside color 0.0 0.0 (at x0 y0 z0 i) (at x0 y0 z0 k) (at x1 y1 z1 k) (at x1 y1 z1 i))))
    (face! s inside color 0.0 0.0 (at x1 y1 z1 0) (at x1 y1 z1 1) (at x1 y1 z1 2) (at x1 y1 z1 3))))
(define (person-mesh pose skin hair coat legs)
  (make-things-mesh
   (lambda (s)
     (define low (if (eq? pose 'cower) 0.2 0.0)) ; how far they duck
     (define step (case pose ((left) 0.13) ((right) -0.13) (else 0.0)))
     (define (y v) (- v low))
     (for-each (lambda (x z)
                 (limb! s x 0.0 (if (= low 0.0) z 0.05) x (y 0.5) (if (= low 0.0) 0.0 -0.05) 0.042 legs))
               '(-0.055 0.055) (list step (- step)))
     (box! s 0.0 0.0 0.115 0.07 (y 0.47) (y 0.83) 0.92 coat 0.0 0.0)
     (box! s 0.0 0.01 0.05 0.055 (y 0.83) (y 0.96) 1.0 skin 0.0 0.0)
     (box! s 0.0 -0.012 0.058 0.062 (y 0.92) (y 1.0) 0.85 hair 0.0 0.0)
     (case pose
       ((film) ; a phone held up in front
        (limb! s 0.14 (y 0.62) 0.0 0.05 (y 0.88) 0.2 0.028 coat)
        (limb! s -0.14 (y 0.48) 0.0 -0.14 (y 0.8) 0.0 0.03 coat)
        (box! s 0.05 0.22 0.045 0.008 (y 0.87) (y 0.97) 1.0 '#(24 26 32) 0.0 0.0))
       ((cower) ; hands over the head
        (for-each (lambda (x) (limb! s (* 1.3 x) (y 0.78) 0.0 (* 0.5 x) (y 1.02) 0.03 0.03 coat)) '(-0.12 0.12)))
       ((run) (for-each (lambda (x) (limb! s x (y 0.8) 0.0 (* 1.4 x) (y 1.06) 0.03 0.028 coat)) '(-0.13 0.13)))
       (else (for-each (lambda (x z) (limb! s x (y 0.46) z x (y 0.8) 0.0 0.03 coat)) '(-0.145 0.145) (list (- step) step)))))))
(define person-poses '(stand left right film cower run))
(define outfit-colors ; skin, hair, coat, and trousers
  '((#(226 184 154) #(74 52 40) #(178 62 54) #(52 58 84)) (#(142 98 70) #(34 28 26) #(232 206 92) #(70 74 82)) (#(238 202 176) #(196 156 92) #(74 122 168) #(196 184 160))
    (#(104 70 52) #(28 24 24) #(236 236 230) #(56 72 104)) (#(210 164 126) #(40 34 34) #(92 138 98) #(60 54 52)) (#(232 192 164) #(150 150 154) #(108 84 132) #(44 46 54))))
(define person-meshes ; by outfit, then pose
  (list->vector (map (lambda (o) (map (lambda (pose) (cons pose (apply person-mesh pose o))) person-poses)) outfit-colors)))

(define dark-glass '#(66 78 92))
(define (wheels! s w at) (for-each (lambda (x) (for-each (lambda (z) (box! s x z 0.1 0.09 -0.02 0.26 1.0 '#(34 34 38) 0.0 0.0)) at)) (list (- w) w)))
(define (lamps! s y) (for-each (lambda (x) (box! s x 0.985 0.14 0.02 y (+ y 0.06) 1.0 '#(255 248 214) 0.0 0.0) (box! s x -0.985 0.14 0.02 y (+ y 0.06) 1.0 '#(200 40 34) 0.0 0.0)) '(-0.7 0.7)))
(define van-mesh (make-things-mesh (lambda (s) (box! s 0.0 -0.16 1.0 0.82 0.12 1.0 0.96 white 0.0 0.0) (box! s 0.0 0.8 0.98 0.18 0.12 0.52 1.0 white 0.0 0.0)
                                           (box! s 0.0 0.6 0.93 0.14 0.5 0.88 0.8 dark-glass 0.0 0.0) (wheels! s 0.94 '(-0.6 0.62)) (lamps! s 0.3))))
(define bus-mesh (make-things-mesh (lambda (s) (box! s 0.0 0.0 1.0 0.98 0.1 1.0 0.97 white 0.0 0.0) (box! s 0.0 0.0 1.01 0.95 0.45 0.78 0.99 dark-glass 0.0 0.0) (box! s 0.0 0.0 0.88 0.99 0.42 0.8 0.99 dark-glass 0.0 0.0)
                                           (do ((i 0 (+ i 1))) ((= i 6)) (box! s 0.0 (- (* 0.32 i) 0.8) 1.015 0.02 0.44 0.8 0.99 white 0.0 0.0))
                                           (box! s 0.0 0.0 0.5 0.3 1.0 1.05 0.9 '#(200 200 204) 0.0 0.0) (wheels! s 0.93 '(-0.6 0.66)) (lamps! s 0.2))))
(define tram-mesh ; in two parts, with a cab at each end and an arm on the roof
  (make-things-mesh (lambda (s) (for-each (lambda (z)
                                            (box! s 0.0 z 1.0 0.47 0.08 0.4 1.0 white 0.0 0.0) (box! s 0.0 z 1.0 0.47 0.4 0.94 0.95 '#(240 236 222) 0.0 0.0)
                                            (box! s 0.0 z 1.01 0.42 0.46 0.78 0.97 dark-glass 0.0 0.0) (box! s 0.0 z 0.8 0.48 0.46 0.8 0.97 dark-glass 0.0 0.0))
                                          '(-0.51 0.51))
                              (box! s 0.0 0.0 0.8 0.06 0.1 0.9 1.0 '#(52 54 60) 0.0 0.0)
                              (box! s 0.0 0.5 0.06 0.02 0.94 1.3 1.0 '#(70 72 78) 0.0 0.0) (box! s 0.0 0.5 0.7 0.02 1.28 1.31 1.0 '#(70 72 78) 0.0 0.0) (lamps! s 0.24))))
(define (car-model c) (case (car-kind c) ((van) van-mesh) ((bus) bus-mesh) ((tram) tram-mesh) (else street-car-mesh)))
(define paints '#(#(196 54 46) #(52 98 158) #(232 228 220) #(66 70 78) #(224 180 60) #(98 132 100) #(154 160 168)))
(define (car-paint c) (case (car-kind c) ((bus) '#(214 72 52)) ((tram) '#(44 122 110)) (else (vector-ref paints (car-color c)))))

;; Spots strung out along z, `gap` apart and one unit across.
(define (stream-mesh n gap paint)
  (make-things-mesh (lambda (s) (do ((i 0 (+ i 1))) ((= i n)) (box! s (* 1.6 (- (hash 61 i) 0.5)) (* gap (+ (- i (* 0.5 n)) (* 0.6 (hash 62 i)))) 0.5 0.5 0.0 1.3 0.8 (paint i) 0.0 0.0)))))
(define stream-meshes (list->vector (map (lambda (o) (stream-mesh 6 3.4 (lambda (i) (list-ref (list-ref outfit-colors (modulo (+ i o) 6)) 2)))) '(0 1 2 3 4 5))))
(define lights-mesh (stream-mesh 7 4.2 (lambda (i) '#(255 236 168))))
(define traffic-lights-mesh (stream-mesh 8 5.0 (lambda (i) (if (< i 4) '#(255 90 66) '#(255 255 240)))))

;; -- Drawing -----------------------------------------------------------------------------------
;; A copy at (x y) on the town's plan, `lift` meters above its roads, facing (hx hy). The mesh's x, y, and z
;; are scaled by `wide`, `tall`, and `long`.
(define (street-copy x y lift hx hy wide tall long color)
  (let* ((east (town-east crowd-town)) (north (town-north crowd-town)) (up (town-direction crowd-town x y)) (way (add (scale east hx) (scale north hy))) (way (add way (scale up (- (dot way up))))))
    (append (transform (scale (cross up way) wide) (scale up tall) (scale way long) (scale up (+ lift (street-radius)))) color)))
(define plain '(255 255 255 255))
(define (color-list c) (list (vector-ref c 0) (vector-ref c 1) (vector-ref c 2) 255))
;; They grow from nothing as they turn up, and shrink at the edge of the crowd, so nobody pops into view.
(define (crowd-growth x y age)
  (let ((far (/ (sqrt (+ (square (- x crowd-x)) (square (- y crowd-y)))) crowd-span)))
    (clamp (min (* 2.0 age) (* 8.0 (- 1.18 far))) 0.0 1.0)))

(define (pose-of p)
  (case (person-mood p)
    ((walk hide) (if (< (- (person-stride p) (* 1.5 (floor (/ (person-stride p) 1.5)))) 0.75) 'left 'right))
    ((run) (if (> (person-panic p) 0.75) 'run (if (< (- (person-stride p) (* 2.4 (floor (/ (person-stride p) 2.4)))) 1.2) 'left 'right)))
    ((film) 'film) ((freeze) 'cower) ((held) 'run) (else 'stand)))
(define (draw-crowd!)
  (when crowd
    (let ((piles (list 'crowd)) (form (crowd-form camera-h)))
      (define (seen? x y size) (on-screen? (street-point x y 1.0) size))
      (for-each
       (lambda (p)
         (let ((x (person-x p)) (y (person-y p)) (grown (crowd-growth (person-x p) (person-y p) (person-age p))) (lift (if (person-on-road? p) 0.0 kerb)))
           (cond ((or (eq? 'inside (person-mood p)) (<= grown 0.0) (not (seen? x y (max 3.0 (* 0.2 camera-h))))) #f)
                 ((person-held p) (draw-held! piles p))
                 (else
                  (case form
                    ((people)
                     (let ((k (* grown (person-tall p))) (shiver (if (eq? 'freeze (person-mood p)) (* 0.02 (sin (* 60.0 now))) 0.0)))
                       (put-copy! piles (cdr (assq (pose-of p) (vector-ref person-meshes (person-outfit p))))
                                  (street-copy (+ x shiver) y (+ lift (if (eq? 'run (person-mood p)) (* 0.05 (abs (sin (* 2.6 (person-stride p))))) 0.0)) (person-hx p) (person-hy p) k k k plain))))
                    ((dots) (let ((k (* grown (max 1.2 (* 0.035 camera-h))))) (put-copy! piles (vector-ref stream-meshes (person-outfit p)) (street-copy x y lift (person-hx p) (person-hy p) k k k plain))))
                    (else (let ((k (* grown 0.011 camera-h))) (put-copy! piles lights-mesh (street-copy x y lift (person-hx p) (person-hy p) k k k plain)))))))))
       (crowd-people crowd))
      (for-each
       (lambda (c)
         (let* ((x (car-x c)) (y (car-y c)) (grown (crowd-growth x y (car-age c))))
           (when (and (> grown 0.0) (seen? x y (max 8.0 (* 0.2 camera-h))))
             (if (eq? form 'lights)
                 (let ((k (* grown 0.013 camera-h))) (put-copy! piles traffic-lights-mesh (street-copy x y 0.0 (car-hx c) (car-hy c) k k k plain)))
                 (put-copy! piles (car-model c)
                            (street-copy x y 0.03 (car-hx c) (car-hy c) (* 0.5 grown (car-wide c)) (* grown (car-tall c)) (* 0.5 grown (car-long c)) (color-list (car-paint c))))))))
       (crowd-cars crowd))
      (for-each (lambda (pile) (km/draw-meshes (car pile) (cdr pile))) (cdr piles)))))
;; On the way from the pavement to the jaws, and smaller at the end if that is where they go.
(define (draw-held! piles p)
  (let* ((t (clamp (/ (person-held p) grab-seconds) 0.0 1.0)) (f (forward)) (up (frame-up frame))
         (jaws (add (scale up (+ feet (* 0.7 body-h))) (scale f (* 0.6 body-h)))) (from (street-point (person-x p) (person-y p) kerb))
         (at (add from (scale (minus jaws from) t))) (k (* (person-tall p) (if (small-enough? person-size) (- 1.0 (* 0.75 t t t)) 1.0)))
         (sway (* 0.4 (sin (* 14.0 (person-held p))))) (way (normalize (add f (scale (rightward) sway)))))
    (put-copy! piles (cdr (assq 'run (vector-ref person-meshes (person-outfit p))))
               (append (transform (scale (cross up way) k) (scale up k) (scale way k) at) plain))))
