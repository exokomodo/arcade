;; The planet: seeded terrain on a cube split into quadtrees and pushed out to a sphere.
;; Nodes are made the first time they are visited and kept, so what stands on them is remembered.
;; Planets come in any size, set by use-planet-radius! before making or visiting a world. Everything
;; on them keeps its real size, so bigger planets have more of it, not bigger versions.
(define-library (kaiju world)
  (export sea-radius node? hash home-look make-world world-start town-count town-frame terrain-radius town-near? thing-taper
          ground-level cell-size max-level visit-world world-roots
          node-level node-center node-corners node-radius node-thing node-full? node-key
          node-children node-children! node-drop-children! node-direction node-grid node-path ground-kind ground-color world-theme
          node-view node-view-set!
          thing-kind thing-height thing-height-set! thing-width thing-full-height
          thing-color thing-eaten? thing-eat! thing-point thing-revive! thing-changes change-thing!
          collision-radius thing-hull thing-canopy barrier
          roof-radius roof-at floor-radius
          make-thing-of stand-thing thing-fixed?)
  (import (scheme base) (scheme inexact) (kaiju sphere))
  (begin
    ;; How many times wider this planet is than the 2 km one that cells and things were tuned on.
    (define (breadth) (/ (planet-radius) 2000.0))
    ;; Extra levels it takes for a bigger planet's cells to get as small as that one's.
    (define (deeper) (exact (ceiling (/ (log (breadth)) (log 2.0)))))
    ;; How much wider this planet's cells are than the tuned one's of about the same size.
    (define (wider) (/ (expt 2.0 (deeper)) (breadth)))
    (define (max-level) (+ 9 (deeper))) ; cells 3 to 6 m across
    (define (face-size) (* (planet-radius) (/ pi 2.0)))
    (define (cell-size level) (/ (face-size) (expt 2.0 level)))

    ;; Ground cells are about half a body height across. Returns the level and how far (0 to 1) the
    ;; kaiju still is from outgrowing it, which main uses to sink small things out of sight.
    (define (ground-level height)
      (let* ((x (+ 0.5 (/ (log (/ (face-size) (* 0.55 height))) (log 2.0)))) (level (floor x)))
        (cond ((< level 4.0) (values 4 1.0))
              ((>= level (max-level)) (values (max-level) 1.0))
              (else (values (exact level) (- x level))))))

    ;; Integer hash to a float in [0, 1).
    (define modulus 2147483648)
    (define (hash seed . xs)
      ;; Adding the high bits back in keeps neighboring cells from getting similar values.
      (define (mix h) (let ((m (modulo (+ 12345 (* 1103515245 h)) modulus))) (+ m (quotient m 32768))))
      (let loop ((h (mix seed)) (xs xs))
        (if (null? xs)
            (/ (inexact (modulo (mix (mix h)) modulus)) modulus)
            (loop (mix (+ h (car xs))) (cdr xs)))))

    (define (random-direction seed n)
      (let* ((z (- (* 2.0 (hash seed n 1)) 1.0)) (a (* 2.0 pi (hash seed n 2)))
             (r (sqrt (- 1.0 (* z z)))))
        (vector (* r (cos a)) z (* r (sin a)))))

    ;; Smooth noise: a sum of sine waves #(kx ky kz phase amplitude). `lo` and `hi` are how many
    ;; radians of wave fit in the planet's radius.
    (define (make-waves seed base count lo hi amplitude)
      (let loop ((n 0) (out '()))
        (if (= n count)
            out
            (let ((k (scale (random-direction seed (+ base n))
                            (+ lo (* (- hi lo) (hash seed base n 3))))))
              (loop (+ n 1)
                    (cons (vector (vector-ref k 0) (vector-ref k 1) (vector-ref k 2)
                                  (* 6.283 (hash seed base n 4)) amplitude)
                          out))))))
    (define (waves-at waves d)
      (let loop ((ws waves) (sum 0.0))
        (if (null? ws)
            sum
            (let ((w (car ws)))
              (loop (cdr ws)
                    (+ sum (* (vector-ref w 4) (sin (+ (dot w d) (vector-ref w 3))))))))))

    (define-record-type <world>
      (%make-world seed look theme hills relief climate towns roots)
      world?
      (seed world-seed)
      (look world-look)
      (theme world-theme) ; moon, temperate, ocean, volcanic, glacial, or yard
      (hills world-hills)
      (relief world-relief) ; craters on the moon, calderas on volcanic planets, ridge waves on glacial ones
      (climate world-climate)
      (towns world-towns %world-towns-set!) ; list of (direction . cosine of angular radius)
      (roots world-roots %world-roots-set!))

    (define sea -20.0)
    (define (sea-radius) (+ (planet-radius) sea))
    ;; Every theme starts from the same rolling hills. Temperate planets leave them as they are.
    (define (land-height world d)
      (let ((h (waves-at (world-hills world) d)) (relief (world-relief world)))
        (case (world-theme world)
          ((moon) (max (+ sea 1.0) (+ (* 0.45 h) (craters-at relief d)))) ; never down to the sea
          ((volcanic) (+ h (craters-at relief d)))
          ((ocean) (- h 36.0)) ; only the hilltops stay dry
          ((glacial) (+ h 12.0 (* 16.0 (max 0.0 (- 1.0 (abs (waves-at relief d)))))))
          ((yard) 0.0) ; flat, for the test yard
          (else h))))

    ;; Craters are #(direction 1/radius^2 depth), from `lo` to `hi` meters in radius.
    (define (make-craters seed base count lo hi steepness)
      (let loop ((n 0) (out '()))
        (if (= n count)
            out
            (let ((r (+ lo (* (- hi lo) (square (hash seed base n 3))))))
              (loop (+ n 1)
                    (cons (vector (random-direction seed (+ base n)) (square (/ (planet-radius) r)) (* steepness r))
                          out))))))
    ;; A bowl, up to a rim a quarter as high as the bowl is deep, and down again outside it.
    (define (craters-at craters d)
      (let loop ((cs craters) (sum 0.0))
        (if (null? cs)
            sum
            (let* ((c (car cs))
                   (s (* 2.0 (- 1.0 (dot d (vector-ref c 0))) (vector-ref c 1)))) ; (distance / radius)^2
              (loop (cdr cs)
                    (cond ((>= s 1.8) sum)
                          ((< s 1.0) (+ sum (* (vector-ref c 2) (- (* 1.25 s) 1.0))))
                          (else (+ sum (* (vector-ref c 2) 0.3125 (- 1.8 s))))))))))
    (define (make-relief seed theme)
      (case theme
        ((moon) (make-craters seed 500 18 (* 0.08 (planet-radius)) (* 0.28 (planet-radius)) 0.15))
        ((volcanic) (make-craters seed 500 10 400.0 1000.0 0.08))
        ((glacial) (make-waves seed 500 3 (* 4.0 (breadth)) (* 9.0 (breadth)) 1.0))
        (else '())))

    (define (terrain-radius world d) (+ (planet-radius) (max sea (land-height world d))))

    ;; A planet's colors: the ground, then trees from cactus size up, then desert rocks and others.
    (define home-look
      '#(#(46 104 158) #(168 158 140) #(226 234 240) #(214 196 140) #(134 126 122) #(204 168 104) #(52 104 58) #(102 150 72)
         #(110 150 80) #(92 156 66) #(70 138 60) #(56 122 62) #(44 104 66) #(188 128 88) #(140 136 130)))

    ;; `theme` shapes the land and picks what stands on it. It is temperate if left out.
    (define (make-world seed look . opt-theme)
      (let* ((theme (if (pair? opt-theme) (car opt-theme) 'temperate))
             (world (%make-world seed look theme
                                (let ((k (breadth)))
                                  ;; Hills are as wide and steep everywhere. Bigger planets have
                                  ;; continents under them, or they look like noise from space.
                                  (append (make-waves seed 100 5 (* 4.0 k) (* 13.0 k) (if (> k 1.0) 9.0 15.0))
                                          (cond ((<= k 1.0) '())
                                                ;; Shorter waves leave islands instead of continents.
                                                ((eq? theme 'ocean) (make-waves seed 400 4 6.0 12.0 14.0))
                                                (else (make-waves seed 400 4 3.0 7.0 14.0)))
                                          (make-waves seed 200 2 (* 45.0 k) (* 60.0 k) 2.5)))
                                (make-relief seed theme)
                                (make-waves seed 300 4 3.0 8.0 0.5)
                                '() #f)))
        ;; Towns go on dry land. The first is the biggest, and is where the kaiju hatches.
        ;; ponytail: capped, so planets past 10 km have fewer towns for their size. #232 places them by cell.
        (let loop ((n 0) (towns '()))
          (if (= (length towns) (if (eq? theme 'yard) 0 (min 300.0 (round (* 12.0 (square (breadth)))))))
              (%world-towns-set! world (reverse towns))
              (let ((d (random-direction seed (+ 1000 n))))
                (loop (+ n 1)
                      (if (if (null? towns) (good-start? world d) (town-site? world d))
                          (cons (cons d (cos (/ (if (null? towns) 380.0 (+ 120.0 (* 160.0 (hash seed n 5))))
                                                (planet-radius))))
                                towns)
                          towns)))))
        (%world-roots-set! world (map (lambda (f) (make-node world 0 f 0 0 #f (world-towns world))) '(0 1 2 3 4 5)))
        world))

    ;; Dry land. On ocean planets that is the low ground by the water, for harbors.
    (define (town-site? world d)
      (let ((h (land-height world d)))
        (if (eq? (world-theme world) 'ocean) (< (+ sea 3.0) h 5.0) (> h 0.0))))

    ;; Away from the poles, with dry land on every side.
    (define (good-start? world d)
      (and (< (abs (vector-ref d 1)) 0.6)
           (let* ((fr (make-frame d #(0.0 1.0 0.0)))
                  (dry? (lambda (x y meters)
                          (> (land-height world (frame-up (frame-walk fr x y (/ meters (planet-radius))))) sea))))
             ;; Off temperate planets, a shore can slip between the ring and the hatching spot.
             (and (or (eq? (world-theme world) 'temperate) (dry? 0.0 -1.0 420.0))
                  (let loop ((a 0.0))
                    (or (> a 6.0)
                        (and (dry? (cos a) (sin a) 400.0) (loop (+ a 0.7)))))))))

    (define (town-near? world d) (in-town? (world-towns world) d))
    (define (in-town? towns d)
      (let loop ((ts towns))
        (and (pair? ts) (or (> (dot d (caar ts)) (cdar ts)) (loop (cdr ts))))))
    ;; The towns that reach into a cell, so the cells inside it needn't look at the rest.
    (define (towns-in towns center level)
      (let ((reach (cell-reach level)))
        (let loop ((ts towns) (out '()))
          (cond ((null? ts) (reverse out))
                ((> (dot center (caar ts)) (cos (min pi (+ reach (acos (cdar ts)))))) (loop (cdr ts) (cons (car ts) out)))
                (else (loop (cdr ts) out))))))
    ;; From a cell's center to its corners, in radians.
    (define (cell-reach level) (/ (* 0.85 (cell-size level)) (planet-radius)))

    ;; Hatch in the fields just outside the first town, facing it.
    (define (world-start world) (town-frame world 0))
    ;; The same spot outside any other town.
    (define (town-count world) (length (world-towns world)))
    (define (town-frame world i)
      (let* ((town (list-ref (world-towns world) i))
             (fr (make-frame (car town) #(0.0 1.0 0.0))))
        (frame-walk fr 0.0 -1.0 (+ (acos (cdr town)) (/ 40.0 (planet-radius))))))

    ;; -- Quadtree nodes ----------------------------------------------------------------------

    ;; `corners` and `radius` start as #f and are worked out when first asked for, because most nodes
    ;; are only looked at for what stands on them.
    (define-record-type <node>
      (%make-node world level face i j center corners radius thing full? towns children view)
      node?
      (world node-world)
      (level node-level) (face node-face) (i node-i) (j node-j)
      (center node-center)   ; unit direction
      (corners %node-corners %node-corners-set!)
      (radius %node-radius %node-radius-set!)
      (thing node-thing)     ; or #f
      (full? node-full?)     ; this cell or a larger one around it holds a thing
      (towns node-towns)     ; those that reach into this cell
      (children node-children %node-children-set!)
      (view node-view node-view-set!)) ; whatever the drawing code keeps for this cell, or #f

    ;; Four world points on the ground.
    (define (node-corners node)
      (or (%node-corners node)
          (let ((corners (vector-map (lambda (d) (scale d (terrain-radius (node-world node) d)))
                                     (vector (node-direction node 0 0) (node-direction node 1 0)
                                             (node-direction node 1 1) (node-direction node 0 1)))))
            (%node-corners-set! node corners)
            corners)))
    ;; Ground radius at the center.
    (define (node-radius node)
      (or (%node-radius node)
          (let ((radius (terrain-radius (node-world node) (node-center node))))
            (%node-radius-set! node radius)
            radius)))
    (define (node-key node) (list (node-level node) (node-face node) (node-i node) (node-j node)))
    ;; The unit direction of a spot in the cell: 0 to 1 each way, or a little past that for its neighbors'.
    (define (node-direction node di dj) (cell-direction (node-level node) (node-face node) (node-i node) (node-j node) di dj))
    (define (cell-direction level face i j di dj)
      (let ((n (expt 2 level)))
        (face-direction face (- (/ (* 2.0 (+ i di)) n) 1.0) (- (/ (* 2.0 (+ j dj)) n) 1.0))))
    ;; The same as a function of whole numbers (i j), for a grid of `n` squares each way and one more
    ;; around it. It works out most of it once per row and column.
    (define (node-grid node n)
      (let* ((face (node-face node)) (cells (expt 2 (node-level node)))
             (tangents (lambda (first)
                         (let ((v (make-vector (+ n 3))))
                           (do ((k 0 (+ k 1))) ((= k (+ n 3)) v)
                             (vector-set! v k (tan (* 0.25 pi (- (/ (* 2.0 (+ first (/ (inexact (- k 1)) n))) cells) 1.0))))))))
             (us (tangents (node-i node))) (vs (tangents (node-j node))))
        (lambda (i j) (tangent-direction face (vector-ref us (+ i 1)) (vector-ref vs (+ j 1))))))
    ;; The cells around `node` that exist, from its root down to itself.
    (define (node-path world node)
      (let ((level (node-level node)) (i (node-i node)) (j (node-j node)))
        (let loop ((n (list-ref (world-roots world) (node-face node))) (l 0) (out '()))
          (let ((kids (node-children n)))
            (if (or (= l level) (not kids))
                (cons n out)
                (let* ((bit (expt 2 (- level l 1))) (di (modulo (quotient i bit) 2)) (dj (modulo (quotient j bit) 2)))
                  (loop (list-ref kids (+ di (* 2 dj))) (+ l 1) (cons n out))))))))

    ;; Equal-angle cube faces, so cells stay close to the same size.
    (define (face-direction face a b)
      (tangent-direction face (tan (* 0.25 pi a)) (tan (* 0.25 pi b))))
    (define (tangent-direction face u v)
      (normalize (case face
                   ((0) (vector 1.0 u v)) ((1) (vector -1.0 v u))
                   ((2) (vector v 1.0 u)) ((3) (vector u -1.0 v))
                   ((4) (vector u v 1.0)) (else (vector v u -1.0)))))

    ;; No kind of thing stands on more than this share of the tuned planet's cells.
    (define most-things 0.46)
    (define (make-node world level face i j parent-full? parent-towns)
      (let* ((center (cell-direction level face i j 0.5 0.5))
             (towns (towns-in parent-towns center level))
             (roll (hash (world-seed world) level face i j))
             (height (if (and (not parent-full?) (>= level 4) (< roll (/ most-things (square (wider)))))
                         (land-height world center)
                         sea))
             (thing (and (> height (+ sea 3.0))
                         (make-thing world level roll (in-town? towns center) (waves-at (world-climate world) center)
                                     (hash (world-seed world) level face i j 9)))))
        (%make-node world level face i j center #f #f thing (or parent-full? (and thing #t)) towns #f #f)))

    ;; What the ground is in direction `d`, `radius` from the planet's center, in a cell of `node`: 0 is
    ;; sea, 1 town, 2 snow, 3 beach, 4 bare rock, 5 desert, 6 forest, and 7 grass.
    (define (ground-kind world node d radius)
      (let* ((height (- radius (planet-radius)))
             (land (lambda ()
                     (let ((climate (waves-at (world-climate world) d)))
                       (cond ((> climate 0.55) 5) ((< climate -0.45) 6) (else 7))))))
        (cond ((eq? (world-theme world) 'yard) 7)
              ((<= height sea) 0)
              ((in-town? (node-towns node) d) 1)
              ((> (abs (vector-ref d 1)) 0.9) 2)
              ((< height (+ sea 4.0)) 3)
              ((> height 42.0) 4)
              (else (land)))))
    (define (ground-color world node d radius) (vector-ref (world-look world) (ground-kind world node d radius)))

    (define (node-children! world node)
      (or (node-children node)
          (let* ((l (+ 1 (node-level node))) (f (node-face node))
                 (i (* 2 (node-i node))) (j (* 2 (node-j node)))
                 (make (lambda (i j) (make-node world l f i j (node-full? node) (node-towns node))))
                 (kids (list (make i j) (make (+ i 1) j) (make i (+ j 1)) (make (+ i 1) (+ j 1)))))
            (%node-children-set! node kids)
            kids)))
    ;; Forgets the cells inside this one, and with them whether things there were eaten.
    (define (node-drop-children! node) (%node-children-set! node #f))

    ;; Calls (on-ground node) for each ground cell and (on-thing node) for each standing thing
    ;; within `angle` radians of `center`. Things go one level finer than the ground. At most
    ;; `budget` cells are split for the first time per call, so new ground fades in over a few
    ;; frames instead of stalling one. Until then the coarser cell stands in.
    (define (visit-world world center angle level budget on-ground on-thing)
      (let* ((deepest (min (max-level) (+ level 1)))
             (limits (let ((v (make-vector (+ deepest 1) -2.0)))
                       (do ((l 0 (+ l 1))) ((> l deepest) v)
                         (let ((a (+ angle (cell-reach l))))
                           (when (< a pi) (vector-set! v l (cos a))))))))
        (let visit ((node (car (world-roots world))) (rest (cdr (world-roots world))))
          (let ((l (node-level node)))
            (when (> (dot (node-center node) center) (vector-ref limits l))
              (when (node-thing node) (on-thing node))
              (let ((split? (and (< l deepest) (or (node-children node) (> budget 0)))))
                (when (or (= l level) (and (< l level) (not split?))) (on-ground node))
                (when split?
                  (unless (node-children node) (set! budget (- budget 1)))
                  (let ((kids (node-children! world node))) (visit (car kids) (cdr kids)))))))
          (when (pair? rest) (visit (car rest) (cdr rest))))))

    ;; -- Things: buildings, trees, animals, and rocks ----------------------------------------

    (define-record-type <thing>
      (%make-thing kind width full-height height color eaten)
      thing?
      (kind thing-kind)
      (width thing-width) ; fraction of the cell for boxes, meters for round things
      (full-height thing-full-height)
      (height thing-height thing-height-set!)
      (color thing-color)
      (eaten thing-eaten? %thing-eaten-set!)) ; time it was eaten, or #f
    (define (thing-eat! t now) (%thing-eaten-set! t now))
    (define (thing-revive! t)
      (%thing-eaten-set! t #f)
      (thing-height-set! t (thing-full-height t)))

    ;; -- Damage, for snapshots: (level face i j height eaten) for each thing that isn't as it was made.
    (define (thing-changes world)
      (define (changes-in node out)
        (let* ((t (node-thing node))
               (out (if (and t (or (thing-eaten? t) (not (= (thing-height t) (thing-full-height t)))))
                        (cons (list (node-level node) (node-face node) (node-i node) (node-j node) (thing-height t) (thing-eaten? t)) out)
                        out)))
          (changes-in-all (or (node-children node) '()) out)))
      (define (changes-in-all nodes out)
        (if (null? nodes) out (changes-in-all (cdr nodes) (changes-in (car nodes) out))))
      (changes-in-all (world-roots world) '()))
    ;; Makes the cells down to a changed thing if they don't exist yet.
    (define (change-thing! world change)
      (let-values (((level face i j height eaten) (apply values change)))
        (let loop ((node (list-ref (world-roots world) face)) (l 0))
          (if (< l level)
              (let* ((bit (expt 2 (- level l 1))) (di (modulo (quotient i bit) 2)) (dj (modulo (quotient j bit) 2)))
                (loop (list-ref (node-children! world node) (+ di (* 2 dj))) (+ l 1)))
              (let ((t (node-thing node)))
                (when t
                  (thing-height-set! t height)
                  (%thing-eaten-set! t eaten)))))))

    ;; Base of the thing, `up` meters above the ground.
    (define (thing-point node up) (scale (node-center node) (+ up (node-radius node))))

    ;; Distance from the planet's center to the top of the thing.
    (define (roof-radius node) (+ (node-radius node) (thing-height (node-thing node))))

    ;; How far from the planet's center a thing would hold up feet at `up`. That is its top, except on a
    ;; ramp, which rises from corners 0 and 1 to corners 3 and 2. Past an edge, the nearest spot counts.
    (define (roof-at node up)
      (if (eq? (thing-kind (node-thing node)) 'ramp)
          (let* ((low (footprint node 0 1.0)) (run (add (footprint node 3 1.0) (scale low -1.0)))
                 (along (/ (dot (add (scale up (planet-radius)) (scale low -1.0)) run) (dot run run))))
            (+ (node-radius node) (* (max 0.0 (min 1.0 along)) (thing-height (node-thing node)))))
          (roof-radius node)))

    ;; -- Things put down by hand -------------------------------------------------------------------
    ;; These stand on no cell of the planet, so they can be any size and anywhere: a node of their own,
    ;; with whatever corners they are given.
    (define (make-thing-of kind tall color) (%make-thing kind 1.0 tall tall color #f))
    ;; `at` turns meters right and ahead into a unit vector.
    (define (stand-thing world at x y wide deep thing)
      (let ((corner (lambda (sx sy) (let ((d (at (+ x (* sx 0.5 wide)) (+ y (* sy 0.5 deep))))) (scale d (terrain-radius world d))))))
        (%make-node world (/ (log (/ (face-size) (max wide deep))) (log 2.0)) 0 0 0 (at x y)
                    (vector (corner -1.0 -1.0) (corner 1.0 -1.0) (corner 1.0 1.0) (corner -1.0 1.0))
                    #f thing #t '() #f #f)))
    ;; Neither eaten nor knocked down, whatever the kaiju's size.
    (define (thing-fixed? t) (and (memq (thing-kind t) '(block ramp dummy)) #t))

    ;; How far a thing reaches from the middle of its cell, in meters.
    (define (collision-radius node)
      (let ((t (node-thing node)))
        (case (thing-kind t)
          ((tree) (* 0.4 (thing-width t)))
          ((cow) (thing-width t))
          (else (* 0.5 (thing-width t) (cell-size (node-level node)))))))

    ;; A corner of the thing's footprint, narrowed by `w`.
    (define (footprint node i w)
      (let ((center (scale (node-center node) (node-radius node))))
        (add center (scale (add (vector-ref (node-corners node) i) (scale center -1.0)) w))))
    (define (boxy? t) (not (memq (thing-kind t) '(tree cow))))

    ;; How deep `up` is inside a thing's footprint grown by `margin` meters, and the unit direction
    ;; that is the shortest way out. The depth is negative outside.
    (define (barrier node up margin)
      (let ((t (node-thing node)))
        (if (boxy? t)
            (let loop ((i 0) (depth 1e30) (out #f))
              (if (= i 4)
                  (values depth out)
                  (let* ((n (normalize (cross (footprint node i (thing-width t))
                                              (footprint node (modulo (+ i 1) 4) (thing-width t)))))
                         (n (if (> (dot n (node-center node)) 0.0) (scale n -1.0) n))
                         (d (- margin (* (planet-radius) (dot n up)))))
                    (if (< d depth) (loop (+ i 1) d n) (loop (+ i 1) depth out)))))
            (let* ((gap (add up (scale (node-center node) -1.0))) (far (max 1e-12 (sqrt (dot gap gap)))))
              (values (- (+ margin (collision-radius node)) (* far (planet-radius))) (scale gap (/ 1.0 far)))))))

    ;; The walls and roof of a box, as (outward unit normal . distance from the planet's center).
    (define (thing-hull node)
      (let* ((t (node-thing node)) (w (thing-width t)) (top (roof-radius node))
             (tw (if (eq? (thing-kind t) 'dome) w (* w (thing-taper t))))
             (center (scale (node-center node) (node-radius node))))
        (let loop ((i 0) (out (list (if (eq? (thing-kind t) 'ramp) (ramp-top node) (cons (node-center node) top)))))
          (if (= i 4)
              out
              (let* ((a (footprint node i w)) (b (footprint node (modulo (+ i 1) 4) w))
                     (c (scale (normalize (footprint node i tw)) top))
                     (n (normalize (cross (add b (scale a -1.0)) (add c (scale a -1.0)))))
                     (n (if (< (dot n (add a (scale center -1.0))) 0.0) (scale n -1.0) n)))
                (loop (+ i 1) (cons (cons n (dot n a)) out)))))))
    (define (ramp-top node)
      (let* ((a (footprint node 0 1.0)) (b (footprint node 1 1.0)) (c (scale (normalize (footprint node 3 1.0)) (roof-radius node)))
             (n (normalize (cross (add b (scale a -1.0)) (add c (scale a -1.0))))) (n (if (< (dot n a) 0.0) (scale n -1.0) n)))
        (cons n (dot n a))))
    ;; The leaves of a tree, as (center . radius).
    (define (thing-canopy node)
      (let* ((t (node-thing node)) (tall (thing-height t)) (w (thing-width t)))
        (list (cons (thing-point node (* 0.55 tall)) w) (cons (thing-point node (* 0.95 tall)) (* 0.68 w)))))

    ;; Is `up` over the node's flat roof, or within `margin` meters of its edge?
    (define (over-roof? node up margin)
      (let* ((t (node-thing node))
             (w (+ (* (thing-width t) (thing-taper t))
                   (/ (* 2.0 margin) (cell-size (node-level node)))))
             (corner (lambda (i) (footprint node i w)))
             (a (corner 0)) (b (corner 1)) (c (corner 2)) (d (corner 3))
             ;; `up` is inside when it is on the same side of all four edges.
             (side (lambda (p q) (> (dot (cross p q) up) 0.0)))
             (first (side a b)))
        (and (> (dot (node-center node) up) 0.0)
             (eq? first (side b c)) (eq? first (side c d)) (eq? first (side d a)))))

    ;; What holds the kaiju up at `up`: the highest roof no higher than `limit`, or the ground.
    ;; Trees and animals never do, and neither does anything `solid?` rejects.
    (define (floor-radius world things up limit margin solid?)
      (let loop ((ns things) (best (terrain-radius world up)))
        (if (null? ns)
            best
            (let* ((node (car ns)) (t (node-thing node)))
              (loop (cdr ns)
                    (if (and (not (memq (thing-kind t) '(tree cow car))) (solid? t)
                             ;; Nothing gets under a ramp, so its slope counts however fast it was climbed.
                             (< best (roof-radius node)) (or (<= (roof-radius node) limit) (eq? (thing-kind t) 'ramp))
                             (over-roof? node up margin))
                        (max best (roof-at node up))
                        best))))))

    ;; How wide a thing's top is, compared with its foot.
    (define (thing-taper t)
      (case (thing-kind t) ((rock) 0.45) ((dome) 0.5) ((spire) 0.3) ((antenna crystal) 0.15) (else 1.0)))

    (define walls '#(#(196 120 92) #(206 188 150) #(150 168 184) #(186 186 180) #(172 142 168) #(120 148 158)))
    (define domes '#(#(226 230 236) #(198 206 216) #(214 206 190)))
    (define coats '#(#(240 236 226) #(120 78 52) #(48 44 44)))

    (define (make-thing world level roll town? climate vary)
      (define (between lo hi) (+ lo (* vary (- hi lo))))
      ;; The tuned planet's level with cells about this size.
      (define size (- level (deeper)))
      (define spread (wider))
      (define (thing kind chance width height color)
        (and (< roll (/ chance (square spread)))
             (%make-thing kind (if (memq kind '(tree cow)) width (* spread width)) height height color #f)))
      (define (pick colors) (vector-ref colors (exact (floor (* vary (vector-length colors))))))
      (define (look i) (vector-ref (world-look world) i))
      (define theme (world-theme world))
      (define (boulder chance) (thing 'rock chance 0.55 (* 0.4 (between 0.6 1.2) (cell-size level)) (look 14)))
      (cond
       ((eq? theme 'yard) #f) ; it brings its own
       ((and town? (eq? theme 'moon)) ; a research base
        (case size
          ((5) (thing 'antenna 0.20 0.16 (between 60.0 110.0) (pick domes)))
          ((6) (or (thing 'antenna 0.10 0.14 (between 30.0 55.0) (pick domes))
                   (thing 'dome 0.40 0.7 (between 16.0 26.0) (pick domes))))
          ((7) (thing 'dome 0.45 0.7 (between 8.0 13.0) (pick domes)))
          ((8) (thing 'dome 0.40 0.65 (between 4.0 6.5) (pick domes)))
          ((9) (thing 'car 0.14 0.32 1.7 (pick domes)))
          (else #f)))
       (town?
        (case size
          ((5) (thing 'building 0.22 0.55 (between 70.0 130.0) (pick walls)))
          ((6) (thing 'building 0.40 0.6 (between 24.0 60.0) (pick walls)))
          ((7) (thing 'building 0.45 0.62 (between 10.0 22.0) (pick walls)))
          ((8) (thing 'building 0.45 0.6 (between 5.0 9.0) (pick walls)))
          ((9) (thing 'car 0.18 0.32 1.7 (pick walls)))
          (else #f)))
       ((eq? theme 'moon)
        (case size
          ((5 6 7 8) (boulder 0.08))
          ((9) (boulder 0.15))
          (else #f)))
       ((eq? theme 'ocean) ; a few palms and rocks
        (case size
          ((2 3 4 5) (boulder 0.05))
          ((6) (thing 'tree 0.06 9.0 (between 18.0 28.0) (look 11)))
          ((7) (or (boulder 0.05) (thing 'tree 0.14 4.6 (between 10.0 15.0) (look 10))))
          ((8) (or (boulder 0.05) (thing 'tree 0.14 2.6 (between 4.0 7.0) (look 9))))
          ((9) (boulder 0.10))
          (else #f)))
       ((memq theme '(volcanic glacial))
        ;; Spires crowd together where a temperate planet has forest: ashfields and ice.
        (let* ((bare? (< climate -0.45)) (more (if bare? 2.0 1.0))
               (spike (lambda (chance lo hi)
                        (if (eq? theme 'volcanic)
                            (thing 'spire (* more chance) 0.34 (between lo hi) (look 14))
                            (thing 'crystal (* more chance) 0.3 (between lo hi) (look 13)))))
               (tree (lambda (chance width lo hi i)
                       (and (not bare?) (thing 'tree chance width (between lo hi) (look i))))))
          (case size
            ((2 3) (boulder 0.07))
            ((4) (or (spike 0.05 80.0 170.0) (boulder 0.10)))
            ((5) (or (spike 0.05 40.0 90.0) (tree 0.12 17.0 34.0 50.0 12)))
            ((6) (or (spike 0.06 20.0 45.0) (tree 0.14 9.0 18.0 28.0 11)))
            ((7) (or (spike 0.07 9.0 20.0) (tree 0.17 4.6 10.0 15.0 10)))
            ((8) (or (spike 0.07 4.0 9.0) (tree 0.18 2.6 4.0 7.0 9)))
            ((9) (boulder 0.12))
            (else #f))))
       ((> climate 0.55) ; desert
        (case size
          ((4) (thing 'rock 0.10 0.6 (between 60.0 150.0) (look 13)))
          ((2 3 5 6 7) (thing 'rock 0.10 0.55 (* 0.4 (between 0.6 1.2) (cell-size level)) (look 13)))
          ((8) (thing 'tree 0.15 1.6 (between 3.0 6.0) (look 8)))
          ((9) (thing 'cow 0.16 1.3 2.2 #(214 170 110)))
          (else #f)))
       (else
        (let ((forest (if (< climate -0.45) 2.2 1.0)))
          (case size
            ;; Only planets wider than 2 km have the first of these.
            ((2 3) (thing 'rock 0.07 0.55 (* 0.4 (between 0.6 1.2) (cell-size level)) (look 14)))
            ((4) (thing 'rock 0.07 0.6 (between 60.0 150.0) (look 14)))
            ((5) (thing 'tree (* forest 0.10) 17.0 (between 34.0 50.0) (look 12)))
            ((6) (thing 'tree (* forest 0.13) 9.0 (between 18.0 28.0) (look 11)))
            ((7) (thing 'tree (* forest 0.17) 4.6 (between 10.0 15.0) (look 10)))
            ((8) (thing 'tree (* forest 0.18) 2.6 (between 4.0 7.0) (look 9)))
            ((9) (thing 'cow 0.20 1.3 2.2 (pick coats)))
            (else #f))))))))
