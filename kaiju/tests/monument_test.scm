;; Headless checks for landmark monuments: the pure shapes and culling, then drawing and waking them
;; in the real cartridge.
(import (scheme base) (scheme inexact) (scheme load) (check)
        (kaiju sphere) (kaiju world) (kaiju attack) (kaiju army)
        (kaiju space) (kaiju rival) (kaiju build) (kaiju save)
        (rename (kaiju solar) (body-radius solar-body-radius))
        (kaiju encounter) (kaiju progression) (kaiju map) (kaiju comfort) (kaiju monument))
(load "kaiju/tests/driver.scm")

(define kinds '(monolith gate arch spire citadel overlook volcano basin trench beacon vault array nest town ridge))

(do ((p 0 (+ p 1))) ((= p 5))
  (for-each (lambda (lm) (check-true "every landmark's kind is covered here" (memq (landmark-kind lm) kinds)))
            (planet-landmarks 1 p 2000.0)))

;; -- Shapes and culling --------------------------------------------------------------------
(for-each
 (lambda (kind)
   (check-true "every kind has parts" (pair? (monument-parts kind)))
   (check-true "every kind lights up differently awake"
               (not (equal? (monument-glow kind #f) (monument-glow kind #t)))))
 kinds)
(check-equal "an unknown kind looks like a monolith" (monument-parts 'monolith) (monument-parts 'mystery))
(check-true "families look different"
            (let loop ((ks '(monolith spire volcano beacon nest town ridge)))
              (or (null? ks)
                  (and (not (member (monument-parts (car ks)) (map monument-parts (cdr ks)))) (loop (cdr ks))))))

(let ((eye #(0.0 2100.0 0.0)))
  (check-true "seen from straight above" (above-horizon? eye #(0.0 1.0 0.0) 2000.0))
  (check-true "seen just this side of the horizon" (above-horizon? eye (vector (sin 0.30) (cos 0.30) 0.0) 2000.0))
  (check-false "hidden just past it" (above-horizon? eye (vector (sin 0.32) (cos 0.32) 0.0) 2000.0))
  (check-false "hidden on the far side" (above-horizon? eye #(0.0 -1.0 0.0) 2000.0)))

(check-near "real size up close" monument-height (monument-size 20.0 1000.0 100.0))
(check-true "stays below a low camera" (<= (monument-size 20.0 10.0 100.0) 10.0))
(check-true "stays findable from far away" (> (monument-size 0.1 5000.0 800.0) monument-height))
(check-true "but never dwarfs the kaiju" (<= (monument-size 0.0001 5000.0 200.0) 100.0))
(check-true "striking reaches further than walking up" (> (wake-reach 20.0 #t) (wake-reach 20.0 #f)))

;; -- Drawing -------------------------------------------------------------------------------
(define calls 0)
(define (count-calls draw) (lambda args (set! calls (+ calls 1)) (apply draw args)))
(set! km/triangle (count-calls km/triangle))
(set! km/line (count-calls km/line))
(set! km/circle (count-calls km/circle))
(define (calls-to-draw)
  (set! calls 0)
  (km-draw)
  calls)

(set! next-rival 1e9)
(set! minimap-open? #f)
(define (stand-at! up)
  (go-to! up)
  (set! feet (ground-here))
  (set! footing feet)
  (set! split-budget 100000)
  (look-around!))
(define spot (frame-up (frame-walk frame 0.0 1.0 0.3)))
(define (near-spot meters) (frame-up (frame-walk (make-frame spot (frame-ahead frame)) 0.0 1.0 (/ meters (planet-radius)))))
(define (only! kind up awake?)
  (let ((lm (make-landmark 'test "Test Site" kind up awake?)))
    (vector-set! planet-lms here (list lm))
    lm))

(for-each
 (lambda (h)
   (grow-to! h)
   (stand-at! spot)
   (vector-set! planet-lms here '())
   (let ((bare (calls-to-draw)))
     (for-each
      (lambda (kind)
        (for-each
         (lambda (awake?)
           (only! kind (near-spot (* 1.5 h)) awake?)
           (check-equal "in view" 1 (length (place-monuments '())))
           (check-true "drawn" (> (calls-to-draw) (+ bare 2))))
         '(#f #t)))
      kinds)
     (only! 'monolith (scale spot -1.0) #f)
     (check-equal "the far side is culled" 0 (length (place-monuments '())))
     (check-equal "and costs nothing to draw" bare (calls-to-draw))
     (when (< h 100.0) ; giants see most of the planet at once
       (only! 'monolith (near-spot (* 20.0 h)) #f)
       (check-equal "far off screen is culled" 0 (length (place-monuments '()))))))
 '(8.0 60.0 600.0))
(grow-to! 20.0)

;; Nothing big grows where a monument stands, so it can always be seen and reached.
(let ((n (begin (stand-at! town) (find building?))))
  (check-true "town has a building" n)
  (only! 'town (node-center n) #f)
  (look-around!)
  (check-false "building makes way" (memq n things))
  (vector-set! planet-lms here '())
  (look-around!)
  (check-true "and is there without one" (memq n things)))

;; -- Waking ----------------------------------------------------------------------------------
(define (sited! kind meters)
  (stand-at! spot)
  (set! last-sfx-tag #f)
  (set! message "")
  (only! kind (near-spot meters) #f))
(define walk-up (wake-reach 20.0 #f))
(define strike (wake-reach 20.0 #t))
(grow-to! 20.0)

(let ((lm (sited! 'monolith (+ walk-up 5.0))))
  (check-landmarks!)
  (check-false "asleep from further off" (landmark-discovered? lm))
  (check-equal "no progress yet" 0 (quest-progress prog 'ancient-monolith here))
  (set! held '(101)) ; E
  (check-landmarks!)
  (set! held '())
  (check-true "E wakes it" (landmark-discovered? lm))
  (check-equal "quest advances" 1 (quest-progress prog 'ancient-monolith here))
  (check-equal "chimes" 'chime last-sfx-tag)
  (check-true "says so" (> (string-length message) (string-length "DISCOVERED: Test Site!")))
  (check-true "the ring spreads" (< 0.0 (begin (set! now (+ now 0.5)) (wake-pulse lm)) 1.0))
  (km-draw)
  (set! last-sfx-tag #f)
  (set! held '(101))
  (do ((i 0 (+ i 1))) ((= i 5)) (check-landmarks!))
  (set! held '())
  (check-equal "only once" 1 (quest-progress prog 'ancient-monolith here))
  (check-equal "and quietly" #f last-sfx-tag)
  (set! now (+ now 10.0))
  (check-false "the ring fades" (wake-pulse lm)))

(let ((lm (sited! 'nest (- walk-up 5.0))))
  (check-landmarks!)
  (check-true "walking up wakes it" (landmark-discovered? lm))
  (check-equal "nest advances dying-forest" 1 (quest-progress prog 'dying-forest here)))

(let ((lm (sited! 'nest (- strike 5.0))))
  (start-move! 'right)
  (check-landmarks!)
  (set! move #f)
  (check-true "striking wakes it" (landmark-discovered? lm))
  (check-equal "a second site advances again" 2 (quest-progress prog 'dying-forest here)))

(let ((lm (sited! 'volcano 0.0)))
  (check-landmarks!)
  (check-true "sites without a quest wake too" (landmark-discovered? lm))
  (check-equal "and are announced" "DISCOVERED: Test Site!" message))

;; Walking straight through one is never blocked.
(let ((lm (sited! 'citadel 30.0)))
  (set! things '())
  (check-true "walks through" (try-walk! 0.0 1.0 (/ 30.0 (planet-radius)))))

(check-done)
