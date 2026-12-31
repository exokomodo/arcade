;; Damage to a building, which is a grid of cells: a window wide and deep and a floor high. A cell breaks
;; whole, with its walls, floor, and ceiling, and what is left is shown and walked on as a few boxes.
;; Positions are in meters: x and y on the town's plan, and z above the building's foot.
;; ponytail: an unbroken cell is solid, so breaking one opens a room and not a shell. Give cells walls and
;; floors of their own if buildings ever get furnished inside.
(define-library (kaiju wreck)
  (export make-wreck wreck-size wreck-broken wreck-top wreck-version wreck-columns wreck-rows wreck-floors wreck-floor-at wreck-roof-floor
          wreck-cells wreck-gaps wreck-near wreck-hit! wreck-break! wreck-heal! wreck-solid-at?
          wreck-runs wreck-break-runs!
          wreck-lean lean-floor lean-east lean-north wreck-loose wreck-above wreck-only
          cell-x cell-y cell-low cell-high wreck-volume wreck-share
          wreck-parts part-box part-low part-tall
          wreck-hit-at wreck-hit-at-set! wreck-healed-at wreck-healed-at-set! wreck-nodes wreck-nodes-set!)
  (import (scheme base) (scheme inexact))
  (begin
    (define-record-type <wreck>
      (%make-wreck box nx ny nz edges roof cells broken counts easts norths wounds version parts nodes hit-at healed-at)
      wreck?
      (box wreck-box)                ; #(x0 y0 x1 y1)
      (nx wreck-columns) (ny wreck-rows) (nz wreck-floors)
      (edges wreck-edges)            ; how high each floor begins, and the top
      (roof wreck-roof-floor)        ; the floor that is a house's sloping roof, or #f
      (cells wreck-bits)             ; 1 for each that is broken
      (broken wreck-broken broken-set!)
      ;; For each floor: how many cells stand, and the sums of their columns and rows.
      (counts wreck-counts) (easts wreck-easts) (norths wreck-norths)
      (wounds wreck-wounds wounds-set!) ; ((cell . force) ...) for those hit but not broken
      (version wreck-version version-set!) ; goes up with each change
      (parts parts-of parts-set!)
      (nodes wreck-nodes wreck-nodes-set!) ; whatever (kaiju world) keeps for the parts, or #f
      (hit-at wreck-hit-at wreck-hit-at-set!)
      (healed-at wreck-healed-at wreck-healed-at-set!))

    (define floor-tall 3.3)
    (define eaves 0.74) ; of a house, as a share of its height
    (define (parts-in meters each) (max 1 (exact (round (/ meters each)))))
    (define (make-wreck box height house?)
      (let* ((nx (parts-in (- (vector-ref box 2) (vector-ref box 0)) 3.0)) (ny (parts-in (- (vector-ref box 3) (vector-ref box 1)) 3.0))
             (walls (if house? (* eaves height) height)) (floors (parts-in walls floor-tall)) (nz (if house? (+ floors 1) floors))
             (edges (make-vector (+ nz 1) height)) (n (* nx ny)))
        (do ((k 0 (+ k 1))) ((= k floors)) (vector-set! edges k (* walls (/ (inexact k) floors))))
        (when house? (vector-set! edges floors walls))
        (%make-wreck box nx ny nz edges (and house? floors) (make-bytevector (* n nz) 0) 0
                     (make-vector nz n) (make-vector nz (quotient (* n (- nx 1)) 2)) (make-vector nz (quotient (* n (- ny 1)) 2))
                     '() 0 #f #f 0.0 0.0)))
    (define (wreck-size w) (bytevector-length (wreck-bits w)))
    (define (a-floor w) (* (wreck-columns w) (wreck-rows w)))
    (define (wreck-floor-at w k) (vector-ref (wreck-edges w) k))
    (define (standing? w n) (= 0 (bytevector-u8-ref (wreck-bits w) n)))
    (define (column-of w n) (modulo n (wreck-columns w)))
    (define (row-of w n) (modulo (quotient n (wreck-columns w)) (wreck-rows w)))
    (define (floor-of w n) (quotient n (a-floor w)))
    (define (edge w i axis of) ; where column or row `i` begins
      (let ((b (wreck-box w))) (+ (vector-ref b axis) (* (- (vector-ref b (+ axis 2)) (vector-ref b axis)) (/ (inexact i) of)))))
    (define (cell-x w n) (edge w (+ 0.5 (column-of w n)) 0 (wreck-columns w)))
    (define (cell-y w n) (edge w (+ 0.5 (row-of w n)) 1 (wreck-rows w)))
    (define (cell-low w n) (wreck-floor-at w (floor-of w n)))
    (define (cell-high w n) (wreck-floor-at w (+ 1 (floor-of w n))))
    (define (wreck-volume w cells) ; in cubic meters
      (let* ((b (wreck-box w)) (area (/ (* (- (vector-ref b 2) (vector-ref b 0)) (- (vector-ref b 3) (vector-ref b 1))) (a-floor w))))
        (let loop ((ns cells) (sum 0.0)) (if (null? ns) sum (loop (cdr ns) (+ sum (* area (- (cell-high w (car ns)) (cell-low w (car ns))))))))))
    (define (wreck-share w) (- 1.0 (/ (inexact (wreck-broken w)) (wreck-size w)))) ; of it that stands

    ;; -- Finding cells -----------------------------------------------------------------------------
    ;; Those that stand where (ok? column row floor).
    (define (wreck-cells w ok?)
      (keep-cells w (lambda (n) (and (standing? w n) (ok? (column-of w n) (row-of w n) (floor-of w n))))))
    (define (keep-cells w ok?)
      (let loop ((n (- (wreck-size w) 1)) (out '())) (if (< n 0) out (loop (- n 1) (if (ok? n) (cons n out) out)))))
    (define (wreck-gaps w) (keep-cells w (lambda (n) (not (standing? w n)))))
    ;; Those within `reach` of (x y), and at least a little of their height between `low` and `high`.
    (define (wreck-near w x y reach low high)
      (let* ((nx (wreck-columns w)) (ny (wreck-rows w)) (out '())
             (at (lambda (v axis of) (let ((b (wreck-box w))) (max 0 (min (- of 1) (exact (floor (* of (/ (- v (vector-ref b axis)) (- (vector-ref b (+ axis 2)) (vector-ref b axis)))))))))))
             (gap (lambda (v axis of i) (max 0.0 (- (edge w i axis of) v) (- v (edge w (+ i 1) axis of)))))
             (i0 (at (- x reach) 0 nx)) (i1 (at (+ x reach) 0 nx)) (j0 (at (- y reach) 1 ny)) (j1 (at (+ y reach) 1 ny)))
        (do ((k 0 (+ k 1))) ((= k (wreck-floors w)) out)
          (when (and (< (wreck-floor-at w k) (- high 0.05)) (> (wreck-floor-at w (+ k 1)) (+ low 0.05)))
            (do ((j j0 (+ j 1))) ((> j j1))
              (do ((i i0 (+ i 1))) ((> i i1))
                (let ((n (+ i (* nx (+ j (* ny k))))) (dx (gap x 0 nx i)) (dy (gap y 1 ny j)))
                  (when (and (standing? w n) (<= (+ (* dx dx) (* dy dy)) (* reach reach))) (set! out (cons n out))))))))))
    ;; Is the top of the building whole at (x y)?
    (define (wreck-solid-at? w x y) (pair? (wreck-near w x y 0.0 (- (wreck-floor-at w (wreck-floors w)) 0.1) 1e9)))

    ;; -- Breaking and healing --------------------------------------------------------------------------
    (define (change! w n bit)
      (unless (= bit (bytevector-u8-ref (wreck-bits w) n))
        (let ((k (floor-of w n)) (sign (if (= bit 1) -1 1)))
          (bytevector-u8-set! (wreck-bits w) n bit)
          (broken-set! w (- (wreck-broken w) sign))
          (for-each (lambda (sums x) (vector-set! sums k (+ (vector-ref sums k) (* sign x))))
                    (list (wreck-counts w) (wreck-easts w) (wreck-norths w)) (list 1 (column-of w n) (row-of w n))))))
    (define (changed! w)
      (parts-set! w #f)
      (wreck-nodes-set! w #f)
      (version-set! w (+ 1 (wreck-version w))))
    (define (wreck-break! w cells)
      (when (pair? cells)
        (for-each (lambda (n) (change! w n 1)) cells)
        (changed! w)))
    ;; Hits each of `cells` with `force`. Those that have taken `strength` in all break, and are returned.
    (define (wreck-hit! w cells force strength)
      (let loop ((ns cells) (wounds (wreck-wounds w)) (broken '()))
        (if (null? ns)
            (begin (wounds-set! w wounds) (wreck-break! w broken) broken)
            (let* ((n (car ns)) (wound (assv n wounds)) (total (+ force (if wound (cdr wound) 0.0))) (rest (if wound (without wound wounds) wounds)))
              (if (>= total strength)
                  (loop (cdr ns) rest (cons n broken))
                  (loop (cdr ns) (cons (cons n total) rest) broken))))))
    (define (without x xs) (if (eq? x (car xs)) (cdr xs) (cons (car xs) (without x (cdr xs)))))
    ;; Puts back `count` cells, from the ground up.
    (define (wreck-heal! w count)
      (let loop ((ns (wreck-gaps w)) (left count))
        (when (and (pair? ns) (> left 0)) (change! w (car ns) 0) (loop (cdr ns) (- left 1))))
      (wounds-set! w '())
      (changed! w))

    ;; -- As numbers, for saves: (first count first count ...) for each run of broken cells -----------------
    (define (wreck-runs w)
      (let loop ((ns (wreck-gaps w)) (runs '()))
        (cond ((null? ns) (let flat ((rs runs) (out '())) (if (null? rs) out (flat (cdr rs) (cons (caar rs) (cons (cdar rs) out))))))
              ((and (pair? runs) (= (car ns) (+ (caar runs) (cdar runs)))) (set-cdr! (car runs) (+ 1 (cdar runs))) (loop (cdr ns) runs))
              (else (loop (cdr ns) (cons (cons (car ns) 1) runs))))))
    ;; Returns #f, and breaks nothing, if `runs` doesn't fit this building.
    (define (wreck-break-runs! w runs)
      (define (fits? runs from)
        (or (null? runs)
            (and (pair? (cdr runs)) (exact-integer? (car runs)) (exact-integer? (cadr runs)) (>= (car runs) from) (> (cadr runs) 0)
                 (<= (+ (car runs) (cadr runs)) (wreck-size w)) (fits? (cddr runs) (+ (car runs) (cadr runs))))))
      (and (fits? runs 0)
           (let loop ((runs runs))
             (if (null? runs)
                 (begin (changed! w) #t)
                 (begin (do ((n (car runs) (+ n 1)) (left (cadr runs) (- left 1))) ((= left 0)) (change! w n 1))
                        (loop (cddr runs)))))))

    ;; -- What holds, and what falls ------------------------------------------------------------------------
    (define least-held 0.4)   ; of the fullest floor above has to stand on each floor
    (define most-off 0.18)    ; how far the weight above can be from the middle of what holds it, in widths
    ;; The lowest floor that can't carry what is above it, as (floor east . north), or #f. East and north
    ;; are how far the weight above is off the middle of that floor, in widths: the way it will fall.
    (define (wreck-lean w)
      (let ((nx (inexact (wreck-columns w))) (ny (inexact (wreck-rows w))))
        (let loop ((k (- (wreck-floors w) 1)) (most 0) (count 0) (east 0) (north 0) (worst #f))
          (if (< k 0) worst
              (let* ((c (vector-ref (wreck-counts w) k)) (e (vector-ref (wreck-easts w) k)) (n (vector-ref (wreck-norths w) k))
                     (off (lambda (sum here of) (if (or (= c 0) (= count 0)) 0.0 (/ (- (/ (inexact sum) count) (/ (inexact here) c)) of))))
                     (oe (off east e nx)) (on (off north n ny)))
                (loop (- k 1) (max most c) (+ count c) (+ east e) (+ north n)
                      (if (and (> count 0) (or (< c (* least-held most)) (> (sqrt (+ (* oe oe) (* on on))) most-off)))
                          (cons k (cons oe on))
                          worst)))))))
    (define lean-floor car)
    (define lean-east cadr)
    (define lean-north cddr)
    (define (wreck-above w k) (wreck-cells w (lambda (i j k2) (> k2 k))))
    ;; The same building with only these cells.
    (define (wreck-only w cells)
      (let* ((nx (wreck-columns w)) (ny (wreck-rows w)) (nz (wreck-floors w))
             (new (%make-wreck (wreck-box w) nx ny nz (wreck-edges w) (wreck-roof-floor w) (make-bytevector (wreck-size w) 1) (wreck-size w)
                               (make-vector nz 0) (make-vector nz 0) (make-vector nz 0) '() 0 #f #f 0.0 0.0)))
        (for-each (lambda (n) (change! new n 0)) cells)
        new))

    ;; Cells that nothing below or beside them connects to the ground.
    (define (wreck-loose w)
      (let* ((size (a-floor w)) (nx (wreck-columns w)) (held (make-bytevector (wreck-size w) 0)))
        (define (hold! n) ; and what it touches on its floor
          (let spread ((todo (list n)))
            (when (pair? todo)
              (let ((n (car todo)) (more (cdr todo)))
                (if (or (not (standing? w n)) (= 1 (bytevector-u8-ref held n)))
                    (spread more)
                    (let* ((i (column-of w n)) (j (row-of w n))
                           (more (if (> i 0) (cons (- n 1) more) more)) (more (if (< i (- nx 1)) (cons (+ n 1) more) more))
                           (more (if (> j 0) (cons (- n nx) more) more)) (more (if (< j (- (wreck-rows w) 1)) (cons (+ n nx) more) more)))
                      (bytevector-u8-set! held n 1)
                      (spread more)))))))
        (do ((k 0 (+ k 1))) ((= k (wreck-floors w)))
          (do ((n (* k size) (+ n 1))) ((= n (* (+ k 1) size)))
            (when (or (= k 0) (= 1 (bytevector-u8-ref held (- n size)))) (hold! n))))
        (keep-cells w (lambda (n) (and (standing? w n) (= 0 (bytevector-u8-ref held n)))))))
    (define (wreck-top w)
      (let loop ((k (wreck-floors w)))
        (cond ((= k 0) 0.0) ((> (vector-ref (wreck-counts w) (- k 1)) 0) (wreck-floor-at w k)) (else (loop (- k 1))))))

    ;; -- What is left, as boxes of cells: #(column row floor column2 row2 floor2) --------------------------
    (define (wreck-parts w)
      (or (parts-of w) (let ((ps (find-parts w))) (parts-set! w ps) ps)))
    (define (find-parts w)
      (let* ((size (a-floor w)) (nx (wreck-columns w)) (ny (wreck-rows w)) (nz (wreck-floors w)) (bits (wreck-bits w))
             (alike? (lambda (k k2) ; two floors with the same cells
                       (and (= (vector-ref (wreck-counts w) k) (vector-ref (wreck-counts w) k2))
                            (let loop ((n 0)) (or (= n size) (and (= (bytevector-u8-ref bits (+ n (* k size))) (bytevector-u8-ref bits (+ n (* k2 size)))) (loop (+ n 1)))))))))
        (let loop ((k 0) (out '()))
          (if (= k nz) (reverse out)
              (let ((k2 (let up ((k2 (+ k 1))) (if (and (< k2 nz) (not (eqv? k2 (wreck-roof-floor w))) (alike? k k2)) (up (+ k2 1)) k2))))
                (loop k2 (let ((free (bytevector-copy bits (* k size) (* (+ k 1) size))))
                           (define (free? i j) (= 0 (bytevector-u8-ref free (+ i (* nx j)))))
                           (define (row-free? i i2 j) (or (= i i2) (and (free? i j) (row-free? (+ i 1) i2 j))))
                           (let cells ((i 0) (j 0) (out out))
                             (cond ((= j ny) out)
                                   ((= i nx) (cells 0 (+ j 1) out))
                                   ((not (free? i j)) (cells (+ i 1) j out))
                                   (else
                                    (let* ((i2 (let wide ((i2 i)) (if (and (< i2 nx) (free? i2 j)) (wide (+ i2 1)) i2)))
                                           (j2 (let deep ((j2 j)) (if (and (< j2 ny) (row-free? i i2 j2)) (deep (+ j2 1)) j2))))
                                      (do ((b j (+ b 1))) ((= b j2)) (do ((a i (+ a 1))) ((= a i2)) (bytevector-u8-set! free (+ a (* nx b)) 1)))
                                      (cells i2 j (cons (vector i j k i2 j2 k2) out)))))))))))))
    (define (part-box w p)
      (let ((nx (wreck-columns w)) (ny (wreck-rows w)))
        (vector (edge w (vector-ref p 0) 0 nx) (edge w (vector-ref p 1) 1 ny) (edge w (vector-ref p 3) 0 nx) (edge w (vector-ref p 4) 1 ny))))
    (define (part-low w p) (wreck-floor-at w (vector-ref p 2)))
    (define (part-tall w p) (- (wreck-floor-at w (vector-ref p 5)) (part-low w p)))))
