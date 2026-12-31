;; Every creature has art for each frame, and its frame follows what it is doing.
(import (scheme base) (scheme inexact) (check) (ashmoor creature_art))
(include "ashmoor/main.scm")
(km-init)

(define frames '(walk-1 walk-2 attack hurt corpse))
(define (all? pred xs) (or (null? xs) (and (pred (car xs)) (all? pred (cdr xs)))))
(define (distinct? xs) (or (null? xs) (and (not (member (car xs) (cdr xs))) (distinct? (cdr xs)))))
(define kinds (map car creature-kinds))

(for-each
  (lambda (kind)
    (let ((art (map (lambda (f) (creature-art kind f)) frames)))
      (check-true "every frame differs" (distinct? art))
      (check-true "rows are even and in the palette"
                  (all? (lambda (rows)
                          (all? (lambda (row)
                                  (and (= (string-length row) (string-length (car rows)))
                                       (all? (lambda (ch) (or (char=? ch #\.) (assv ch palette)))
                                             (string->list row))))
                                rows))
                        art))
      (check-true "living frames share a size, and corpses lie flat"
                  (let ((h (length (car art))))
                    (and (all? (lambda (rows) (= (length rows) h)) (list (cadr art) (caddr art) (cadddr art)))
                         (<= (length (list-ref art 4)) (* 1/2 h)))))))
  kinds)

(define hall
  (parse-world 'dungeon "Hall" '("############" "#..........#" "#..........#" "#..........#" "############")))
(define (step! cr dt px) (creature-update! cr dt hall px 2.5))

(for-each
  (lambda (kind)
    (let ((cr (make-creature kind 10.5 2.5)))
      (check-equal "stands at first" 'walk-1 (creature-frame cr))
      (creature-update! cr 1/60 hall 10.5 90)
      (check-equal "unmoved, unchanged" 'walk-1 (creature-frame cr))
      (creature-hurt! cr 1)
      (check-equal "a blow shows" 'hurt (creature-frame cr))
      (creature-stagger! cr 0.5)
      (step! cr 0.3 1.5)
      (check-equal "so does a stagger" 'hurt (creature-frame cr))
      (creature-tire! cr 1000)
      (check-equal "knocked down, it lies flat" 'corpse (creature-frame cr))
      (step! cr 2.0 1.5)
      (let loop ((i 0))
        (unless (or (creature-winding? cr) (= i 600))
          (step! cr 1/60 (- (creature-x cr) 0.5))
          (loop (+ i 1))))
      (check-equal "winding up" 'attack (creature-frame cr))
      (creature-hurt! cr 1000)
      (check-equal "dead" 'corpse (creature-frame cr))))
  kinds)

;; Walking alternates by distance, at the same places whatever the frame rate.
(define (strides dt)
  (let ((cr (make-creature 'skeleton 10.0 2.5)))
    (creature-heal! cr 1)
    (let loop ((t 0) (last 'walk-1) (changes '()))
      (if (> t 4)
          (reverse changes)
          (begin
            (step! cr dt 2.5)
            (let ((frame (creature-frame cr)))
              (loop (+ t dt) frame
                    (if (eq? frame last) changes (cons (- 10.0 (creature-x cr)) changes)))))))))
(let ((fine (strides 1/60)) (coarse (strides 1/30)))
  (check-true "several steps" (>= (length fine) 6))
  (check-equal "as many at 30 frames per second" (length fine) (length coarse))
  (check-true "at the same distances" (all? (lambda (p) (< (abs (- (car p) (cdr p))) 0.05)) (map cons fine coarse))))
(let ((cr (make-creature 'skeleton 10.0 2.5)))
  (creature-knock! cr -2.0 0.0)
  (do ((i 0 (+ i 1))) ((= i 60)) (creature-update! cr 1/60 hall 10.0 99))
  (check-equal "being shoved is not walking" 'walk-1 (creature-frame cr)))

;; The picture drawn is the frame's, with pixels the size of the standing art's.
(start-run! game 42 (car classes))
(game-teleport! game 111.5 114.5 (* 0.5 pi))
(game-key! game 'e)
(for-each
  (lambda (kind)
    (let ((cr (make-creature kind (+ 1 (game-px game)) (game-py game))) (tall (length (creature-art kind 'walk-1))))
      (define (shown) (car (filter (lambda (b) (eq? (car b) kind)) (billboards))))
      (game-set-creatures! game (list cr))
      (check-near "full height" (creature-scale cr) (list-ref (shown) 3))
      (creature-hurt! cr 1000)
      (check-true "corpse frame" (eq? (creature-art! kind 'corpse) (list-ref (shown) 11)))
      (check-near "corpse height" (* (creature-scale cr) (/ (length (creature-art kind 'corpse)) tall))
                  (list-ref (shown) 3))
      (km-draw)))
  kinds)

(check-done)
