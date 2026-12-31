;; Planet themes: what makes the Moon, Home, Pelagia, Ember, Frost, and the Sleeper different places.
(import (scheme base) (scheme inexact) (check) (kaiju sphere) (kaiju world)
        (rename (kaiju solar) (body-radius solar-body-radius)))

;; Each theme has its own land and its own things standing on it.
(define (themed seed solar-idx)
  (let ((b (solar-body-ref solar-idx)))
    (use-planet-radius! (solar-body-radius b))
    (make-world seed (body-look b) (body-theme b))))

(define (ocean-fraction w)
  (let loop ((i 0) (wet 0))
    (if (= i 1000)
        (/ wet 1000.0)
        (let* ((y (- 1.0 (/ (+ (* 2.0 i) 1.0) 1000.0))) (r (sqrt (- 1.0 (* y y)))) (a (* 2.399963 i))
               (d (vector (* r (cos a)) y (* r (sin a)))))
          (loop (+ i 1) (if (<= (terrain-radius w d) (sea-radius)) (+ wet 1) wet))))))

;; The kinds of things around the first two towns: big ones far out, small ones close by. In a town, only
;; the buildings count.
(define (kinds w)
  (let* ((found '())
         (see! (lambda (n)
                 (let ((k (thing-kind (node-thing n))))
                   (unless (memq k found) (set! found (cons k found)))))))
    (let* ((start (town-frame w 1)) (town (town-middle w 0))
           (look! (lambda (fr far coarser)
                    (visit-world w (frame-up fr) (/ (* far (natural-size)) (planet-radius)) (- (max-level) coarser) 100000
                                 (lambda (n) #f) see!))))
      (look! start 120.0 0)
      (look! town 300.0 3)
      (look! start 2500.0 6)
      (look! town 2500.0 4)
      (for-each (lambda (n) (when (eq? 'building (thing-kind (node-thing n))) (see! n))) (town-things w (frame-up town) (frame-up town) 140.0 #t #f)))
    found))
(define (check-kinds name w has lacks)
  (let ((found (kinds w)))
    (for-each (lambda (k) (check-true (string-append name " has " (symbol->string k)) (and (memq k found) #t))) has)
    (for-each (lambda (k) (check-false (string-append name " has no " (symbol->string k)) (memq k found))) lacks)))

(check-kinds "moon" (themed 7 0) '(dome antenna rock) '(tree cow building))
(check-kinds "home" (themed 7 1) '(building tree cow rock) '(dome antenna spire crystal))
(check-kinds "pelagia" (themed 7 2) '(dome antenna tree rock beast crystal) '(cow building spire))
(check-kinds "ember" (themed 7 3) '(ruin spire rock beast) '(cow building dome antenna))
(check-kinds "frost" (themed 7 4) '(ruin crystal rock beast) '(cow building dome antenna spire))
(check-kinds "the sleeper" (themed 7 5) '(ruin hair rock beast) '(cow building dome antenna spire tree))

(do ((seed 1 (+ seed 1))) ((> seed 4))
  (let ((moon (ocean-fraction (themed seed 0))) (home (ocean-fraction (themed seed 1)))
        (pelagia (ocean-fraction (themed seed 2))) (frost (ocean-fraction (themed seed 4))))
    (check-near "the moon is dry" 0.0 moon)
    (check-true "pelagia is mostly ocean" (< 0.62 pelagia 0.85))
    (check-true "far more than home" (> pelagia (+ home 0.3)))
    (check-true "frost is mostly land" (< frost 0.25))))

;; The kaiju hatches or lands dry on every theme and seed, with a town of buildings to land in.
(do ((seed 1 (+ seed 1))) ((> seed 12))
  (do ((body 0 (+ body 1))) ((= body 6))
    (let* ((w (themed seed body)) (start (world-start w))
           (town (town-middle w 0)))
      (check-true "dry themed start" (> (terrain-radius w (frame-up start)) (sea-radius)))
      (check-true "themed town to land in" (town-near? w (frame-up town))))))

;; The moon has craters: bowls well below the ground just past their rims.
(let* ((w (themed 7 0)) (start (world-start w)) (low 1e9) (high 0.0))
  (do ((i 0 (+ i 1))) ((= i 600))
    (let ((r (terrain-radius w (frame-up (frame-walk start 0.6 0.8 (* 0.0105 i))))))
      (set! low (min low r)) (set! high (max high r))))
  (check-true "crater relief" (> (- high low) 20.0)))

;; You can stand on the new kinds of buildings, but only on the narrow tip of a tapered one.
(let* ((w (themed 7 0)) (dome #f))
  (visit-world w (frame-up (frame-walk (world-start w) 0.0 1.0 (/ 420.0 (planet-radius)))) (/ 300.0 (planet-radius)) (- (max-level) 3) 100000 (lambda (n) #f)
               (lambda (n) (when (eq? 'dome (thing-kind (node-thing n))) (set! dome n))))
  (check-near "a dome holds you up" (roof-radius dome)
              (floor-radius w (list dome) (node-center dome) (+ (roof-radius dome) 1.0) 0.0 (lambda (t) #t)))
  (check-true "domes narrow upward" (< 0.0 (thing-taper (node-thing dome)) 1.0)))

;; Leaving the theme out means temperate.
(use-planet-radius! 2000.0)
(let ((a (make-world 7 home-look)) (b (make-world 7 home-look 'temperate)) (d (normalize #(0.3 0.4 -0.5))))
  (check-near "temperate by default" (terrain-radius a d) (terrain-radius b d)))

(check-done)
