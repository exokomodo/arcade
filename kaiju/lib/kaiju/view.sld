;; Which pieces of ground to draw, and their shapes. A chunk is one cell of the planet's quadtree, drawn
;; as a grid of squares. Near the camera chunks are small and far away they are big, so every one looks
;; about as detailed on screen.
(define-library (kaiju view)
  (export chunk-squares deepest-chunk chunk-indices chunk-uvs chunk-shape chunk-things visit-view split-ratio)
  (import (scheme base) (scheme inexact) (kaiju sphere) (kaiju world))
  (begin
    (define chunk-squares 8)
    (define row (+ chunk-squares 1))
    (define (deepest-chunk) (- (max-level) 1)) ; squares about an eighth as wide as a kaiju is tall when it arrives
    (define split-ratio 2.0) ; a chunk nearer than this many times its width gives way to four

    ;; The grid's edge, once around, as (column . row).
    (define edge
      (let ((n chunk-squares))
        (let loop ((i 0) (a '()) (b '()) (c '()) (d '()))
          (if (= i n)
              (append (reverse a) (reverse b) (reverse c) (reverse d))
              (loop (+ i 1) (cons (cons i 0) a) (cons (cons n i) b) (cons (cons (- n i) n) c) (cons (cons 0 (- n i)) d))))))
    (define (spot i j) (+ i (* row j)))
    ;; Every chunk has the same triangles: the grid, then a skirt hanging from its edge that hides the
    ;; gaps between chunks of different sizes.
    (define chunk-indices
      (let ((out '()) (first (* row row)) (around (length edge)))
        (define (square! a b c d) (set! out (append (list a b c a c d) out)))
        (do ((j 0 (+ j 1))) ((= j chunk-squares))
          (do ((i 0 (+ i 1))) ((= i chunk-squares))
            (square! (spot i j) (spot (+ i 1) j) (spot (+ i 1) (+ j 1)) (spot i (+ j 1)))))
        (do ((k 0 (+ k 1)) (es edge (cdr es))) ((= k around))
          (let ((next (if (null? (cdr es)) (car edge) (cadr es))) (k2 (modulo (+ k 1) around)))
            (square! (spot (caar es) (cdar es)) (spot (car next) (cdr next)) (+ first k2) (+ first k))))
        (list->vector out)))
    ;; The ground texture repeats this often across a chunk, whatever its size.
    (define repeats 4.0)
    (define chunk-uvs
      (let ((out '()))
        (define (uv! i j) (set! out (cons (* repeats (/ j chunk-squares)) (cons (* repeats (/ i chunk-squares)) out))))
        (do ((j 0 (+ j 1))) ((= j row)) (do ((i 0 (+ i 1))) ((= i row)) (uv! i j)))
        (for-each (lambda (e) (uv! (car e) (cdr e))) edge)
        (vector-map inexact (list->vector (reverse out)))))

    ;; A chunk's vertex positions, relative to the ground at its center, its normals, and its colors.
    ;; New ground is made while the kaiju runs, so this has to be quick.
    (define (chunk-shape world node)
      (let* ((n chunk-squares) (wide (+ n 3)) (count (+ (* row row) (length edge)))
             (cx (* (node-radius node) (vector-ref (node-center node) 0))) (cy (* (node-radius node) (vector-ref (node-center node) 1)))
             (cz (* (node-radius node) (vector-ref (node-center node) 2)))
             (direction (node-grid node n))
             ;; One more than the grid on every side, for normals.
             (xs (make-vector (* wide wide))) (ys (make-vector (* wide wide))) (zs (make-vector (* wide wide)))
             (positions (make-vector (* 3 count))) (normals (make-vector (* 3 count))) (colors (make-vector (* 3 count)))
             (put! (lambda (v k x y z)
                     (let ((k (* 3 k))) (vector-set! v k x) (vector-set! v (+ k 1) y) (vector-set! v (+ k 2) z))))
             (skirt (scale (node-center node) (* -0.5 (/ (cell-size (node-level node)) n)))))
        (do ((j -1 (+ j 1))) ((> j (+ n 1)))
          (do ((i -1 (+ i 1))) ((> i (+ n 1)))
            (let* ((d (direction i j)) (r (terrain-radius world d)) (k (+ i 1 (* wide (+ j 1)))))
              (vector-set! xs k (- (* r (vector-ref d 0)) cx))
              (vector-set! ys k (- (* r (vector-ref d 1)) cy))
              (vector-set! zs k (- (* r (vector-ref d 2)) cz))
              (when (and (<= 0 i n) (<= 0 j n))
                (let ((color (ground-color world node d r)))
                  (put! colors (spot i j) (vector-ref color 0) (vector-ref color 1) (vector-ref color 2)))))))
        (do ((j 0 (+ j 1))) ((> j n))
          (do ((i 0 (+ i 1))) ((> i n))
            (let* ((k (+ i 1 (* wide (+ j 1)))) (left (- k 1)) (right (+ k 1)) (up (- k wide)) (down (+ k wide))
                   (ax (- (vector-ref xs right) (vector-ref xs left))) (ay (- (vector-ref ys right) (vector-ref ys left))) (az (- (vector-ref zs right) (vector-ref zs left)))
                   (bx (- (vector-ref xs down) (vector-ref xs up))) (by (- (vector-ref ys down) (vector-ref ys up))) (bz (- (vector-ref zs down) (vector-ref zs up)))
                   (nx (- (* ay bz) (* az by))) (ny (- (* az bx) (* ax bz))) (nz (- (* ax by) (* ay bx)))
                   (out (+ (* nx cx) (* ny cy) (* nz cz))) (f (/ (if (< out 0.0) -1.0 1.0) (sqrt (+ (* nx nx) (* ny ny) (* nz nz))))))
              (put! positions (spot i j) (vector-ref xs k) (vector-ref ys k) (vector-ref zs k))
              (put! normals (spot i j) (* f nx) (* f ny) (* f nz)))))
        (do ((k (* row row) (+ k 1)) (es edge (cdr es))) ((null? es))
          (let* ((from (* 3 (spot (caar es) (cdar es)))) (from-in (lambda (v c) (vector-ref v (+ from c)))))
            (put! positions k (+ (from-in positions 0) (vector-ref skirt 0)) (+ (from-in positions 1) (vector-ref skirt 1)) (+ (from-in positions 2) (vector-ref skirt 2)))
            (put! normals k (from-in normals 0) (from-in normals 1) (from-in normals 2))
            (put! colors k (from-in colors 0) (from-in colors 1) (from-in colors 2))))
        (values positions normals colors)))

    ;; Calls (see node depth) for each standing thing inside a cell, up to `depth` levels down.
    (define (chunk-things world node depth see)
      (let visit ((node node) (down 0))
        (cond ((node-thing node) (unless (thing-eaten? (node-thing node)) (see node down)))
              ((and (< down depth) (< (node-level node) (max-level)) (not (node-full? node)))
               (for-each (lambda (kid) (visit kid (+ down 1))) (node-children! world node))))))

    ;; Picks the chunks that cover the ground up to `reach` meters from `eye` and this side of the
    ;; horizon. A chunk splits once the four inside it are (ready? node), so there is never a gap.
    ;; Calls (on-chunk node grown) for each, where `grown` rises from 0 to 1 as it nears after replacing
    ;; a bigger one, and (on-split node) for each cell around them.
    (define tallest 250.0) ; of hills and what stands on them, above the sea, times (natural-size)
    (define (visit-view world eye reach ready? on-chunk on-split)
      (let* ((out (sqrt (dot eye eye))) (eye-up (scale eye (/ 1.0 out))) (sea (sea-radius)) (deepest (deepest-chunk))
             (over (+ (acos (min 1.0 (/ sea out))) (acos (/ sea (+ sea (* tallest (natural-size)))))))
             (gap (lambda (node)
                    (let ((d (add eye (scale (node-center node) (- (node-radius node)))))) (sqrt (dot d d)))))
             (near? (lambda (node)
                      (let* ((size (cell-size (node-level node))) (angle (+ over (/ (* 0.8 size) (planet-radius)))))
                        (and (or (>= angle pi) (> (dot (node-center node) eye-up) (cos angle)))
                             (or (not reach) (< (- (gap node) (* 0.8 size)) reach)))))))
        (let visit ((kids (world-roots world)) (grown 1.0))
          (for-each
           (lambda (node)
             (when (near? node)
               (let* ((size (cell-size (node-level node))) (d (gap node)))
                 (if (and (< (node-level node) deepest) (< d (* split-ratio size))
                          (let loop ((ks (node-children! world node)) (all? #t)) ; ask about all four, so all get started
                            (if (null? ks) all? (loop (cdr ks) (and (or (not (near? (car ks))) (ready? (car ks))) all?)))))
                     (begin
                       (on-split node)
                       (visit (node-children node)
                              (max 0.0 (min 1.0 (/ (- split-ratio (/ d size)) (* 0.35 split-ratio))))))
                     (on-chunk node grown)))))
           kids))))))
