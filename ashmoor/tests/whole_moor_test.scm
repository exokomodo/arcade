;; The moor that ships: all of it can be walked to, roads join its settlements, and a new game plays on it.
(import (scheme base) (scheme inexact) (check)
        (only (komodo world) world-load world-width world-height world-layer world-cell world-entities entity-id entity-kind entity-x entity-y entity-prop)
        (ashmoor world) (ashmoor moor) (ashmoor moor_editor) (ashmoor attitudes) (ashmoor generate) (ashmoor character)
        (ashmoor place) (ashmoor creature) (ashmoor game))

(define (byte c) (char->integer c))
(define (cell v) (exact (floor v)))
(define (keep ok? xs)
  (cond ((null? xs) '()) ((ok? (car xs)) (cons (car xs) (keep ok? (cdr xs)))) (else (keep ok? (cdr xs)))))
(define land (read-land (string-append maps-dir "/regions.dron")))
(define regions (cdr (assq 'regions land)))
(define size (cdr (assq 'size land)))
(define tiles (world-layer moor 'tiles))
(define (total key) (apply + (map (lambda (r) (cdr (assq key r))) regions)))
(define sites (moor-entities 'site))
(define (sites-for use) (keep (lambda (e) (eq? use (entity-prop e 'use))) sites))

(check-equal "full size" '(2560 2560 2560) (list size (world-width moor) (world-height moor)))
;; Looks for a way on foot, around lava, from the start of a new game to every site, entrance, landmark, and bit of ground.
(check-equal "everything can be walked to" '() (moor-check moor))

;; ---- Regions ----
(define (distinct? xs) (or (null? xs) (and (not (member (car xs) (cdr xs))) (distinct? (cdr xs)))))
(check-true "several regions" (>= (length regions) 6))
(for-each (lambda (key) (check-true (list "no two regions share" key) (distinct? (map (lambda (r) (cdr (assq key r))) regions))))
          '(name ground landmark))
(define counts (make-vector 256 0))
(define (tally! i) (when (< i (bytevector-length tiles))
                     (let ((b (bytevector-u8-ref tiles i))) (vector-set! counts b (+ 1 (vector-ref counts b))))
                     (tally! (+ i 1))))
(tally! 0)
(for-each (lambda (c) (check-true (list "plenty of" c) (> (vector-ref counts (byte c)) 20000)))
          (append (string->list "~^=%") (map (lambda (r) (string-ref (cdr (assq 'ground r)) 0)) regions)))

;; ---- Sites ----
(check-equal "a site for each settlement, dungeon, and small place" (list (total 'settlements) (total 'dungeons) (total 'places))
             (map (lambda (use) (length (sites-for use))) '(settlement dungeon place)))

;; ---- Roads ----
;; Floods the roads from the way out of Cinderfell. Hand-made land counts as road, because section 1 walked it.
(let ((roads (bytevector-copy tiles)) (seen (make-bytevector (* size size) 0)) (area (car (cdr (assq 'hand-made land)))))
  (define (only-roads! i) (when (< i (* size size))
                            (unless (eq? 61 (bytevector-u8-ref roads i)) (bytevector-u8-set! roads i 35))
                            (only-roads! (+ i 1))))
  (only-roads! 0)
  (let ((x0 (cdr (assq 'x area))) (y0 (cdr (assq 'y area))) (w (cdr (assq 'width area))))
    (do ((y y0 (+ y 1))) ((= y (+ y0 (cdr (assq 'height area))))) (bytevector-copy! roads (+ x0 (* y size)) (make-bytevector w 61)))
    (flood! roads seen size (list (+ x0 100 (* size (+ y0 100)))) 0))
  (for-each (lambda (e) (check-equal (list "a road leads to" (entity-prop e 'name)) 1
                                     (bytevector-u8-ref seen (+ (cell (entity-x e)) (* size (cell (entity-y e)))))))
            (sites-for 'settlement)))

;; ---- Hand-made land is known to be hand-made ----
(let ((record (world-load (string-append maps-dir "/moor-generated.dronb"))))
  (check-equal "Cinderfell is nobody's but ours" '(32 32 32) (map (lambda (at) (world-cell record 'tiles (car at) (cadr at))) '((1088 1216) (1200 1325) (1343 1471))))
  (check-equal "and the rest is as it was made" (bytevector-u8-ref tiles (* 1000 2561)) (world-cell record 'tiles 1000 1000)))

;; ---- A new game ----
(define g (make-game))
(start-run! g 42 (car classes))
(check-equal "starts in Cinderfell" '("Cinderfell" "the Hearthside") (list (game-place-name g) (game-quarter g)))
(check-equal "in the same place" '(1199.5 1329.5) (list (game-px g) (game-py g)))
(check-equal "with both dungeons" '((1199 1331) (1302 1266))
             (map (lambda (id) (let ((e (car (place-entrances (find-place id))))) (list (entrance-door-x e) (entrance-door-y e)))) '(vel-aruun skarn-kiln)))
(let ((far (car (keep (lambda (e) (> (entity-id e) 75)) (moor-entities 'landmark)))))
  (game-teleport! g (entity-x far) (entity-y far) 0.0)
  (check-equal "and landmarks far away" (entity-prop far 'name) (game-place-name g)))

;; ---- Lava burns ----
(define (health) (character-health (game-character g)))
(define spot (let loop ((i 0)) (if (eq? 37 (bytevector-u8-ref tiles i)) i (loop (+ i 1)))))
(game-teleport! g (+ 0.5 (modulo spot size)) (+ 0.5 (quotient spot size)) 0.0)
(let ((before (health)))
  (game-key! g 'space)
  (check-true "in the air" (game-airborne? g))
  (game-update! g 1/30 0 0 0)
  (check-equal "not from the air" before (health)))
(game-teleport! g (+ 0.5 (modulo spot size)) (+ 0.5 (quotient spot size)) 0.0)
(let ((before (health)))
  (game-update! g 1/30 0 0 0)
  (check-true "at once" (< (health) before))
  (do ((i 0 (+ i 1))) ((= i 60)) (game-update! g 1/30 0 0 0))
  (check-true "and goes on" (< (health) (- before 10))))
(check-done)
