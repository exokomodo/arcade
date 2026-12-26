(import (scheme base) (scheme cxr) (scheme inexact) (check)
        (ashmoor rng) (ashmoor crypt) (ashmoor world))

(define (all? pred xs)
  (or (null? xs)
      (and (pred (car xs)) (all? pred (cdr xs)))))

(define (any? pred xs)
  (and (pair? xs)
       (or (pred (car xs)) (any? pred (cdr xs)))))

(define (cell v) (exact (floor v)))

(define (edge-char tmpl dir i)
  (let ((rows (template-rows tmpl))
        (last (- room-size 1)))
    (case dir
      ((north) (string-ref (car rows) i))
      ((south) (string-ref (list-ref rows last) i))
      ((west) (string-ref (list-ref rows i) 0))
      ((east) (string-ref (list-ref rows i) last)))))

(define (edge-matches-socket? tmpl dir)
  (let ((sock (template-socket tmpl dir)))
    (let loop ((i 0))
      (or (= i room-size)
          (let* ((ch (edge-char tmpl dir i))
                 (open? (char=? ch #\.))
                 (expected-open?
                   (case sock
                     ((none) #f)
                     ((narrow) (= i 3))
                     ((arch sanctum) (and (>= i 2) (<= i 4)))
                     (else #f))))
            (and (eq? open? expected-open?)
                 (loop (+ i 1))))))))

(define (valid-char? ch)
  (or (char=? ch #\.) (char=? ch #\#) (char=? ch #\m)))

(define (floor-cells-connected? rows)
  (let* ((floor? (lambda (x y)
                   (and (>= x 0) (>= y 0) (< x room-size) (< y room-size)
                        (char=? (string-ref (list-ref rows y) x) #\.))))
         (cells (let yloop ((y 0) (acc '()))
                  (if (= y room-size)
                      acc
                      (yloop (+ y 1)
                             (let xloop ((x 0) (acc acc))
                               (if (= x room-size)
                                   acc
                                   (xloop (+ x 1)
                                          (if (floor? x y) (cons (cons x y) acc) acc))))))))
         (start (and (pair? cells) (car cells))))
    (and start
         (let bfs ((queue (list start)) (seen (list start)))
           (if (null? queue)
               (= (length seen) (length cells))
               (let ((x (caar queue)) (y (cdar queue)))
                 (let dloop ((ds '((1 . 0) (-1 . 0) (0 . 1) (0 . -1)))
                             (q (cdr queue))
                             (s seen))
                   (if (null? ds)
                       (bfs q s)
                       (let ((np (cons (+ x (caar ds)) (+ y (cdar ds)))))
                         (if (and (floor? (car np) (cdr np)) (not (member np s)))
                             (dloop (cdr ds) (append q (list np)) (cons np s))
                             (dloop (cdr ds) q s)))))))))))

(define (openings-touch-interior? tmpl)
  (let* ((rows (template-rows tmpl))
         (floor? (lambda (x y) (char=? (string-ref (list-ref rows y) x) #\.))))
    (all? (lambda (dir)
            (let loop ((i 0))
              (or (= i room-size)
                  (if (char=? (edge-char tmpl dir i) #\.)
                      (let ((inward (case dir
                                      ((north) (cons i 1))
                                      ((south) (cons i (- room-size 2)))
                                      ((west) (cons 1 i))
                                      ((east) (cons (- room-size 2) i)))))
                        (and (floor? (car inward) (cdr inward))
                             (loop (+ i 1))))
                      (loop (+ i 1))))))
          directions)))

(define (corners-solid? tmpl)
  (let ((rows (template-rows tmpl))
        (last (- room-size 1)))
    (and (not (char=? (string-ref (car rows) 0) #\.))
         (not (char=? (string-ref (car rows) last) #\.))
         (not (char=? (string-ref (list-ref rows last) 0) #\.))
         (not (char=? (string-ref (list-ref rows last) last) #\.)))))

;; 1. Template catalog and structural validity.

(define required-names
  '("Entrance Vestibule"
    "Pillared Nave"
    "Ossuary Cross"
    "Whispering Gallery"
    "Sunken Ritual Circle"
    "Chasm Bridge"
    "Corner Crypt"
    "T-Junction Alcove"
    "Flooded Vault"
    "Bone Ossuary Gallery"
    "Drowned Cistern"
    "Choir Amphitheater"
    "Grafting Abattoir"
    "Sunken Bell-Well"
    "Spiral Reliquary"
    "Grand Reliquary Sanctum"))

(check-equal "16 templates" 16 (length room-templates))
(check-true "all required templates present"
            (all? (lambda (name)
                    (any? (lambda (t) (equal? (template-name t) name)) room-templates))
                  required-names))

(let ((ids (map template-id room-templates)))
  (check-true "template ids are unique"
              (let loop ((xs ids))
                (or (null? xs)
                    (and (not (memq (car xs) (cdr xs))) (loop (cdr xs)))))))

(for-each
  (lambda (t)
    (let ((rows (template-rows t))
          (label (template-name t)))
      (check-equal (string-append label " row count") room-size (length rows))
      (check-true (string-append label " row widths")
                  (all? (lambda (r) (= (string-length r) room-size)) rows))
      (check-true (string-append label " valid chars")
                  (all? (lambda (r)
                          (let loop ((i 0))
                            (or (= i room-size)
                                (and (valid-char? (string-ref r i)) (loop (+ i 1))))))
                        rows))
      (check-true (string-append label " solid corners") (corners-solid? t))
      (check-true (string-append label " edges match sockets")
                  (all? (lambda (d) (edge-matches-socket? t d)) directions))
      (check-true (string-append label " floor connected") (floor-cells-connected? rows))
      (check-true (string-append label " openings touch interior") (openings-touch-interior? t))))
  room-templates)

;; 2. Rotation symmetry and socket alignment.

(for-each
  (lambda (t)
    (let* ((r1 (rotate-template t))
           (r2 (rotate-template r1))
           (r3 (rotate-template r2))
           (r4 (rotate-template r3))
           (r4-direct (rotate-template t 4))
           (s0 (template-sockets t))
           (expected-s1 (list (cadddr s0) (car s0) (cadr s0) (caddr s0)))
           (label (template-name t)))
      (check-equal (string-append label " 1 CW rotates sockets") expected-s1 (template-sockets r1))
      (check-equal (string-append label " 4x1 rows match") (template-rows t) (template-rows r4))
      (check-equal (string-append label " 4x1 sockets match") s0 (template-sockets r4))
      (check-equal (string-append label " 4x1 rotation resets") 0 (template-rotation r4))
      (check-equal (string-append label " direct 4 rows match") (template-rows t) (template-rows r4-direct))
      (check-equal (string-append label " direct 4 sockets match") s0 (template-sockets r4-direct))
      (check-true (string-append label " rotated edges match sockets")
                  (all? (lambda (rt)
                          (all? (lambda (d) (edge-matches-socket? rt d)) directions))
                        (list r1 r2 r3)))))
  room-templates)

;; 3. Socket and neighbor-shape compatibility truth table.

(define all-sockets '(arch narrow sanctum none))

(check-true "sockets-compatible? is symmetric"
            (all? (lambda (a)
                    (all? (lambda (b)
                            (eq? (sockets-compatible? a b) (sockets-compatible? b a)))
                          all-sockets))
                  all-sockets))

(check-true "arch matches arch" (sockets-compatible? 'arch 'arch))
(check-true "narrow matches narrow" (sockets-compatible? 'narrow 'narrow))
(check-true "sanctum matches sanctum" (sockets-compatible? 'sanctum 'sanctum))
(check-true "arch matches sanctum" (sockets-compatible? 'arch 'sanctum))
(check-true "sanctum matches arch" (sockets-compatible? 'sanctum 'arch))
(check-false "arch rejects narrow" (sockets-compatible? 'arch 'narrow))
(check-false "narrow rejects sanctum" (sockets-compatible? 'narrow 'sanctum))
(check-true "none rejects every socket"
            (all? (lambda (s)
                    (and (not (sockets-compatible? 'none s))
                         (not (sockets-compatible? s 'none))))
                  all-sockets))

(check-false "corridors do not chain directly"
             (shapes-compatible? (find-template 'chasm-bridge)
                                 (find-template 'whispering-gallery)))
(check-false "entrance rejects sanctum directly"
             (shapes-compatible? (find-template 'entrance-vestibule)
                                 (find-template 'grand-reliquary-sanctum)))
(check-true "hall accepts sanctum"
            (shapes-compatible? (find-template 'pillared-nave)
                                (find-template 'grand-reliquary-sanctum)))

;; 4. Assembled crypt invariants and 100% flood-fill reachability across 30 seeds.

(define (room-at rooms gx gy)
  (let loop ((rs rooms))
    (cond ((null? rs) #f)
          ((and (= (room-gx (car rs)) gx) (= (room-gy (car rs)) gy)) (car rs))
          (else (loop (cdr rs))))))

(define (crypt-edge-solid? tiles w room dir)
  (let ((ox (room-origin-x room))
        (oy (room-origin-y room))
        (last (- room-size 1)))
    (let loop ((i 0))
      (or (= i room-size)
          (let* ((x (case dir
                      ((north south) (+ ox i))
                      ((west) ox)
                      ((east) (+ ox last))))
                 (y (case dir
                      ((east west) (+ oy i))
                      ((north) oy)
                      ((south) (+ oy last)))))
            (and (not (= (vector-ref tiles (+ x (* y w))) crypt-tile:floor))
                 (loop (+ i 1))))))))

(define (outer-border-solid? tiles w h)
  (let xloop ((x 0))
    (if (= x w)
        (let yloop ((y 0))
          (or (= y h)
              (and (not (= (vector-ref tiles (+ 0 (* y w))) crypt-tile:floor))
                   (not (= (vector-ref tiles (+ (- w 1) (* y w))) crypt-tile:floor))
                   (yloop (+ y 1)))))
        (and (not (= (vector-ref tiles x) crypt-tile:floor))
             (not (= (vector-ref tiles (+ x (* (- h 1) w))) crypt-tile:floor))
             (xloop (+ x 1))))))

(define (count-total-links rooms)
  (let loop ((rs rooms) (sum 0))
    (if (null? rs)
        (quotient sum 2)
        (loop (cdr rs) (+ sum (length (room-links (car rs))))))))

(define (max-map-depth dmap)
  (let loop ((ds dmap) (best -1))
    (if (null? ds)
        best
        (loop (cdr ds) (max best (cdar ds))))))

(define (all-floor-reachable? d)
  (let* ((ww (world-w d))
         (wh (world-h d))
         (sx (cell (world-spawn-x d)))
         (sy (cell (world-spawn-y d)))
         (dist (flood-distances d sx sy)))
    (and (let yloop ((y 0))
           (or (= y wh)
               (and (let xloop ((x 0))
                      (or (= x ww)
                          (and (or (solid? d x y)
                                   (>= (vector-ref dist (+ x (* y ww))) 0))
                               (xloop (+ x 1)))))
                    (yloop (+ y 1)))))
         (all? (lambda (p)
                 (>= (vector-ref dist (+ (cell (cadr p)) (* (cell (caddr p)) ww))) 0))
               (world-placements d)))))

(define (crypt-seed-ok? seed)
  (let* ((c (assemble-crypt (make-rng seed)))
         (w (crypt-width c))
         (h (crypt-height c))
         (tiles (crypt-tiles c))
         (rooms (crypt-rooms c))
         (ent (crypt-entrance-room c))
         (boss (crypt-boss-room c))
         (dmap (crypt-depth-map c))
         (d (generate-dungeon (make-rng seed))))
    (and (= w (* (crypt-grid-w c) room-size))
         (= h (* (crypt-grid-h c) room-size))
         (>= (length rooms) 6)
         ent boss
         (eq? 'entrance (template-shape (room-template ent)))
         (= 0 (room-depth ent))
         (eq? 'sanctum (template-shape (room-template boss)))
         (= 1 (length (let loop ((rs rooms) (acc '()))
                        (cond ((null? rs) acc)
                              ((eq? 'entrance (template-shape (room-template (car rs))))
                               (loop (cdr rs) (cons (car rs) acc)))
                              (else (loop (cdr rs) acc))))))
         (= 1 (length (let loop ((rs rooms) (acc '()))
                        (cond ((null? rs) acc)
                              ((eq? 'sanctum (template-shape (room-template (car rs))))
                               (loop (cdr rs) (cons (car rs) acc)))
                              (else (loop (cdr rs) acc))))))
         ;; Unique (gx . gy) positions.
         (let uloop ((rs rooms) (seen '()))
           (or (null? rs)
               (let ((pos (cons (room-gx (car rs)) (room-gy (car rs)))))
                 (and (not (member pos seen)) (uloop (cdr rs) (cons pos seen))))))
         ;; Bidirectional compatible links and sealed unlinked edges.
         (all? (lambda (r)
                 (all? (lambda (dir)
                         (if (memq dir (room-links r))
                             (let* ((delta (direction-delta dir))
                                    (nb (room-at rooms (+ (room-gx r) (car delta))
                                                 (+ (room-gy r) (cdr delta)))))
                               (and nb
                                    (memq (opposite-direction dir) (room-links nb))
                                    (sockets-compatible?
                                      (template-socket (room-template r) dir)
                                      (template-socket (room-template nb) (opposite-direction dir)))
                                    (shapes-compatible? (room-template r) (room-template nb))))
                             (crypt-edge-solid? tiles w r dir)))
                       directions))
               rooms)
         ;; Outer perimeter is fully solid.
         (outer-border-solid? tiles w h)
         ;; Boss sanctum sits at maximum BFS depth > 0.
         (> (room-depth boss) 0)
         (= (room-depth boss) (max-map-depth dmap))
         ;; 100% floor and placement reachability in generated world.
         (all-floor-reachable? d))))

(check-true "crypt invariants and reachability hold for seeds 1..30"
            (let loop ((seed 1))
              (or (> seed 30)
                  (and (crypt-seed-ok? seed) (loop (+ seed 1))))))

;; Usage balancing puts every template somewhere in the sweep.
(let ((used (let loop ((seed 1) (acc '()))
              (if (> seed 30)
                  acc
                  (loop (+ seed 1)
                        (append (map (lambda (r) (template-id (room-template r)))
                                     (crypt-rooms (assemble-crypt (make-rng seed))))
                                acc))))))
  (check-true "every template appears across seeds 1..30"
              (all? (lambda (t) (memq (template-id t) used)) room-templates)))

;; 5. Loop connections occur across the seed sweep.

(check-true "at least one seed in 1..25 has loop connections"
            (let loop ((seed 1))
              (and (<= seed 25)
                   (let ((c (assemble-crypt (make-rng seed))))
                     (or (> (count-total-links (crypt-rooms c))
                            (- (length (crypt-rooms c)) 1))
                         (loop (+ seed 1)))))))

;; 6. Determinism across seeds.

(for-each
  (lambda (seed)
    (let ((a (assemble-crypt (make-rng seed)))
          (b (assemble-crypt (make-rng seed))))
      (check-equal (string-append "deterministic tiles seed " (number->string seed))
                   (crypt-tiles a) (crypt-tiles b))
      (check-equal (string-append "deterministic depth map seed " (number->string seed))
                   (crypt-depth-map a) (crypt-depth-map b))))
  '(7 42 1337))

(check-false "different seeds produce different crypts"
             (equal? (crypt-tiles (assemble-crypt (make-rng 1)))
                     (crypt-tiles (assemble-crypt (make-rng 2)))))

(check-done)
