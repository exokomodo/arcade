;; Floor band geometry, wall sconce placement, and localized light pools.
(define-library (ashmoor lighting)
  (export floor-bands wall-sconces shrine-lights make-light make-light-grid light-at unlit)
  (import (scheme base) (scheme cxr) (scheme inexact) (ashmoor world) (ashmoor raycast))
  (begin
    ;; Floor bands

    ;; Depths within one tile-deep course of flagstones; the first strip is
    ;; the mortar joint.
    (define course-edges (vector 0.0 0.06 0.3 0.53 0.76))
    (define min-band 2.0)   ; pixels; thinner stone strips would only shimmer
    (define plain-band 3.0) ; pixels

    (define (band-edge i)
      (+ (floor-quotient i 5) (vector-ref course-edges (floor-remainder i 5))))

    ;; Horizontal strips covering the floor from the horizon to height, ordered
    ;; far to near. Each is (y h depth kind) with kind joint, light, dark, or
    ;; plain for the far floor. eye is the viewer's height in tiles and phase
    ;; how far the viewer has walked along the view direction.
    (define (floor-bands horizon height focal eye phase)
      (let* ((scale (* focal eye))
             (near (/ scale (- height horizon))))
        (let loop ((i (let find ((i (* 5 (exact (floor (+ near phase))))))
                        (if (<= (band-edge (+ i 1)) (+ near phase)) (find (+ i 1)) i)))
                   (bottom height)
                   (acc '()))
          (let* ((far (- (band-edge (+ i 1)) phase))
                 (y (+ horizon (/ scale far)))
                 (h (- bottom y))
                 (joint? (= (floor-remainder i 5) 0)))
            (cond
              ((<= h 0) (loop (+ i 1) bottom acc))
              ((or joint? (>= h min-band) (null? acc))
               (loop (+ i 1) y
                     (cons (list y h (/ scale (- (+ y (/ h 2)) horizon))
                                 (cond (joint? 'joint)
                                       ((even? (floor-quotient i 5)) 'light)
                                       (else 'dark)))
                           acc)))
              (else (plain-bands horizon bottom scale acc)))))))

    (define (plain-bands horizon bottom scale acc)
      (let loop ((bottom bottom) (acc acc))
        (let* ((left (- bottom horizon))
               (h (if (< left (* 1.5 plain-band)) left plain-band))
               (y (- bottom h))
               (acc (cons (list y h (/ scale (- (+ y (/ h 2)) horizon)) 'plain) acc)))
          (if (= h left) acc (loop y acc)))))

    ;; Light placement. Lights hang just off a wall face, in the open cell.

    (define light-radius 3.2)
    (define face-gap 0.1)
    (define sconce-spacing 4.5)
    (define faces '((0 . -1) (1 . 0) (0 . 1) (-1 . 0)))

    (define (face-point x y face)
      (list (+ x 0.5 (* (- 0.5 face-gap) (car face)))
            (+ y 0.5 (* (- 0.5 face-gap) (cdr face)))))

    ;; Folds f over every open cell and adjoining face whose tile satisfies wall?.
    (define (fold-faces w wall? f init)
      (let cells ((i 0) (acc init))
        (if (= i (* (world-w w) (world-h w)))
            acc
            (let ((x (modulo i (world-w w))) (y (quotient i (world-w w))))
              (cells (+ i 1)
                     (if (solid? w x y)
                         acc
                         (let loop ((fs faces) (acc acc))
                           (cond ((null? fs) acc)
                                 ((wall? (tile-at w (+ x (caar fs)) (+ y (cdar fs))))
                                  (loop (cdr fs) (f x y (car fs) acc)))
                                 (else (loop (cdr fs) acc))))))))))

    (define (distance-squared x0 y0 x1 y1)
      (+ (* (- x1 x0) (- x1 x0)) (* (- y1 y0) (- y1 y0))))

    (define (near-any? p points radius)
      (and (pair? points)
           (or (< (distance-squared (car p) (cadr p) (caar points) (cadar points)) (* radius radius))
               (near-any? p (cdr points) radius))))

    ;; (x y) of each sconce. Depends only on the map, so the same crypt is
    ;; always lit the same way and the game's RNG is never touched.
    (define (wall-sconces w)
      (reverse
        (fold-faces w (lambda (t) (or (= t tile:stone) (= t tile:moss) (= t tile:house)))
          (lambda (x y face acc)
            (let ((p (face-point x y face)))
              (if (and (< (modulo (+ (* 7 x) (* 11 y) (* 3 x y) (car face) (* 2 (cdr face))) 5) 2)
                       (not (near-any? p acc sconce-spacing)))
                  (cons p acc)
                  acc)))
          '())))

    ;; (x y) of the glow on each open face of the Hearth Shrine.
    (define (shrine-lights w)
      (let* ((tiles (world-tiles w)) (n (bytevector-length tiles)))
        (define (glows i acc)
          (let ((x (modulo i (world-w w))) (y (quotient i (world-w w))))
            (let loop ((fs faces) (acc acc))
              (if (null? fs)
                  acc
                  (let ((ox (- x (caar fs))) (oy (- y (cdar fs))))
                    (loop (cdr fs)
                          (if (solid? w ox oy) acc (cons (face-point ox oy (car fs)) acc))))))))
        (let loop ((i (next-tile tiles 0 n tile:shrine)) (acc '()))
          (if (= i n)
              acc
              (loop (next-tile tiles (+ i 1) n tile:shrine) (glows i acc))))))

    ;; The first index from i on that holds tile, or n.
    (define (next-tile tiles i n tile)
      (if (and (< i n) (not (= tile (bytevector-u8-ref tiles i))))
          (next-tile tiles (+ i 1) n tile)
          i))

    ;; Light pools

    ;; tint is (r g b), each in [0, 1].
    (define (make-light x y tint) (vector x y tint))

    ;; Each row is a vector of the lights reaching each cell, or #f if none reaches any.
    (define-record-type <light-grid>
      (%make-light-grid world rows)
      light-grid?
      (world grid-world)
      (rows grid-rows))

    ;; Records which lights reach each open cell, so sampling needs no sight tests.
    ;; ponytail: a door opened later does not let light through until the grid is rebuilt.
    (define (make-light-grid w lights)
      (let ((rows (make-vector (world-h w) #f))
            (reach (exact (ceiling light-radius))))
        (for-each
          (lambda (l)
            (let* ((lx (vector-ref l 0)) (ly (vector-ref l 1))
                   (cx (exact (floor lx))) (cy (exact (floor ly))))
              (do ((y (max 0 (- cy reach)) (+ y 1))) ((> y (min (- (world-h w) 1) (+ cy reach))))
                (do ((x (max 0 (- cx reach)) (+ x 1))) ((> x (min (- (world-w w) 1) (+ cx reach))))
                  (when (and (not (solid? w x y))
                             (line-of-sight? w lx ly (+ x 0.5) (+ y 0.5)))
                    (unless (vector-ref rows y)
                      (vector-set! rows y (make-vector (world-w w) '())))
                    (let ((cells (vector-ref rows y)))
                      (vector-set! cells x (cons l (vector-ref cells x)))))))))
          lights)
        (%make-light-grid w rows)))

    ;; Each light wavers on its own phase, in [0.76, 1].
    (define (flicker l time)
      (let ((phase (+ (* 5 (vector-ref l 0)) (* 3 (vector-ref l 1)))))
        (+ 0.88 (* 0.08 (sin (+ phase (* 9 time)))) (* 0.04 (sin (+ phase (* 23 time)))))))

    (define unlit '(0 0 0))

    ;; Light reaching (x, y) as (r g b), each in [0, 1], or unlit itself if none does. Overlapping pools take
    ;; the brighter one, so clustered lights never wash out.
    (define (light-at grid x y time)
      (let* ((w (grid-world grid)) (cx (exact (floor x))) (cy (exact (floor y))))
        (if (or (< cx 0) (< cy 0) (>= cx (world-w w)) (>= cy (world-h w))
                (not (vector-ref (grid-rows grid) cy)))
            unlit
            (let loop ((ls (vector-ref (vector-ref (grid-rows grid) cy) cx)) (acc unlit))
              (if (null? ls)
                  acc
                  (let* ((l (car ls))
                         (fade (- 1 (/ (distance-squared x y (vector-ref l 0) (vector-ref l 1))
                                       (* light-radius light-radius)))))
                    (loop (cdr ls)
                          (if (> fade 0)
                              (let ((n (* fade fade (flicker l time))))
                                (map (lambda (c best) (max best (* n c))) (vector-ref l 2) acc))
                              acc))))))))))
