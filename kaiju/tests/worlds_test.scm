;; Visits every world past Home at the sizes a kaiju arrives and leaves at, in the real cartridge. Each is ten times as wide
;; as the last, and has to have as much to do and be as quick to look around in.
(import (scheme base) (scheme inexact) (scheme load) (scheme time) (check)
        (kaiju sphere) (kaiju world) (kaiju army) (kaiju rival) (kaiju solar))
(load "kaiju/tests/driver.scm")

(define worlds '(4 1 2 5)) ; Pelagia, Ember, Frost, and the Sleeper
(define (count ok? xs) (let loop ((xs xs) (n 0)) (if (null? xs) n (loop (cdr xs) (if (ok? (car xs)) (+ n 1) n)))))
(define (seconds thunk)
  (let ((start (current-jiffy))) (thunk) (/ (inexact (- (current-jiffy) start)) (jiffies-per-second))))
(define (alone!)
  (set! rival #f) (set! next-rival 1e9) (set! units '()) (set! shells '()) (set! alert 0.0) (set! health 100.0) (set! meal 0.0)
  (set! airborne? #f) (set! perched? #f) (set! down-until #f))

;; -- Sizes ---------------------------------------------------------------------------------------------
(check-equal "ten times as wide each" '(1e5 1e6 1e7 1e8) (map (lambda (i) (planet i 3)) worlds))
(for-each
 (lambda (i)
   (define (note text) (string-append (planet i 0) ": " text))
   (define radius (planet i 3))
   (define tall (arrive-height radius))
   (use-planet-radius! radius)
   (check-true (note "a sprint around takes about 8 minutes") (< 7.5 (/ (* 2.0 pi radius) (sprint-speed tall) 60.0) 9.0))
   (check-true (note "the finest ground is half as wide as it is tall") (< 0.3 (/ (cell-size (max-level)) tall) 0.6)))
 worlds)

;; -- What there is to do ---------------------------------------------------------------------------------
;; From the middle of town and from the wilds, at arrival, at leaving, and in between.
(define (visit! i h far)
  (define (note text) (string-append (planet i 0) " at " (number->string h) " m, " (number->string far) " away: " text))
  (alone!)
  (set! frame (frame-walk (town-middle world 0) 0.6 0.8 far))
  (grow-to! h)
  (let* ((near (lambda (reach) (lambda (n) (touching? n (frame-up frame) (* reach h)))))
         (tall (lambda (n) (/ (thing-height (node-thing n)) h)))
         (within (lambda (reach ok?) (count (lambda (n) (and ((near reach) n) (ok? n))) things))))
    (check-true (note "food in reach") (> (within 6.0 (lambda (n) (food? (node-thing n)))) 0))
    (check-true (note "more of it a short walk off") (> (within 15.0 (lambda (n) (food? (node-thing n)))) 5))
    (check-true (note "things small enough to throw") (> (within 12.0 (lambda (n) (<= 0.1 (tall n) 1.5))) 0))
    (check-false (note "no cars or cows") (find (lambda (n) (memq (thing-kind (node-thing n)) '(car cow building)))))
    (check-true (note "not too much to draw") (< 10 (length things) 3000)))
  (km-draw))
(for-each
 (lambda (i)
   (define tall (arrive-height (planet i 3)))
   (set-foot-on! i)
   (for-each (lambda (h) (for-each (lambda (far) (visit! i h far)) '(0.0 0.5 1.7))) (list tall (* 3.0 tall) (* 9.8 tall)))
   ;; Something to climb: taller than the kaiju, and wide enough to stand on.
   (alone!)
   (set! frame (town-middle world 0))
   (for-each
    (lambda (h)
      (let ((best 0.0))
        (visit-world world (frame-up frame) (/ (* 40.0 h) (planet-radius)) (- (max-level) 2) 100000 (lambda (n) #f)
                     (lambda (n) (unless (thing-round? (node-thing n)) (set! best (max best (/ (thing-height (node-thing n)) h))))))
        (check-true (string-append (planet i 0) " has something to climb at " (number->string h) " m") (> best 0.8))))
    (list tall (* 3.0 tall) (* 9.8 tall)))
   ;; Something to fight.
   (for-each
    (lambda (h)
      (alone!) (grow-to! h) (set! next-rival -1.0) (update-rival! 0.016)
      (check-true "a rival of its size" (and rival (< 0.4 (/ (rival-height rival) h) 2.5)))
      (run! 0.5 '(119)) (km-draw))
    (list tall (* 9.8 tall))))
 worlds)
(alone!)

;; -- Looking around ----------------------------------------------------------------------------------------
;; Counts the work of finding what stands around a spot on a fresh world, and times it.
(define (first-look i)
  (define look (planet i 1))
  (define b (solar-body-ref (planet->solar-idx i)))
  (use-planet-radius! (planet i 3))
  (let* ((w #f) (cells 0)
         (made (seconds (lambda () (set! w (make-world 7 look (body-theme b))))))
         (looked (seconds (lambda ()
                            (visit-world w (frame-up (town-middle w 0)) (/ (* 40.0 (arrive-height (planet-radius))) (planet-radius)) (max-level) 100000
                                         (lambda (n) (set! cells (+ cells 1))) (lambda (n) #f))))))
    (list cells made looked)))
(let ((looks (map first-look worlds)))
  (for-each
   (lambda (l)
     (check-true "as many cells on every world" (< 0.7 (/ (car l) (caar looks)) 1.4))
     (check-true "made in no time" (< (cadr l) 1.0))
     ;; The clock is on the wall, and CI runs other tests meanwhile, so this only catches a big slowdown.
     (check-true "and looked around in" (< (caddr l) 10.0)))
   looks))

;; -- Towns by place ------------------------------------------------------------------------------------------
;; What a cell knows about the towns around it agrees with what a spot in it does.
(use-planet-radius! 1e5)
(let* ((w (make-world 7 home-look)) (n (town-count w))
       (starts (let loop ((k 0) (out '())) (if (= k n) out (loop (+ k 1) (cons (frame-up (frame-walk (town-frame w k) 0.0 1.0 0.06)) out)))))
       (inside 0) (wrong 0))
  (check-true "several towns" (> n 20))
  (check-equal "each is just ahead of where a visit to it starts" n (count (lambda (up) (town-near? w up)) starts))
  (visit-world w #(0.0 1.0 0.0) pi 6 1000000
               (lambda (node)
                 (let ((here? (town-near? w (node-center node)))
                       (kind (ground-kind w node (node-center node) (node-radius node))))
                   (when here? (set! inside (+ inside 1)))
                   (unless (or (= kind 0) (eq? here? (= kind 1))) (set! wrong (+ wrong 1)))))
               (lambda (n) #f))
  (check-true "some cells are in town" (> inside 10))
  (check-equal "and all agree" 0 wrong))

;; -- Back where it came from -----------------------------------------------------------------------------------
;; Even the smallest world holds up under the tallest kaiju.
(for-each
 (lambda (i)
   (set-foot-on! i) (alone!) (grow-to! 12.5e6) (run! 0.3 '(119)) (km-draw)
   (check-true "still standing" (and (finite? feet) (finite? camera-h))))
 '(0 3 2))
(check-done)
