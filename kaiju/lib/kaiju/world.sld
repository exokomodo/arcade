;; The planet: seeded terrain on a cube split into quadtrees and pushed out to a sphere.
;; Nodes are made the first time they are visited and kept, so what stands on them is remembered.
;; Planets come in any size, set by use-planet-radius! before making or visiting a world. Up to Home's
;; size, everything on them keeps its real size, so bigger planets have more of it. Past that, everything
;; is (natural-size) times as big. Lengths in this file are in those units unless they say meters.
(define-library (kaiju world)
  (export sea-radius node? hash home-look make-world world-start town-count town-frame terrain-radius water-depth town-near? thing-taper thing-round?
          ground-level cell-size max-level visit-world world-roots
          node-level node-center node-corners node-radius node-thing node-full? node-key
          node-children node-children! node-drop-children! node-direction node-grid node-path ground-kind ground-color world-theme
          node-view node-view-set!
          thing-kind thing-height thing-height-set! thing-width thing-full-height
          thing-color thing-eaten? thing-eat! thing-point thing-revive! thing-changes change-thing!
          collision-radius thing-hull thing-canopy barrier barrier-up
          roof-radius roof-at floor-radius
          make-thing-of stand-thing thing-fixed? thing-flimsy?
          bare-radius town-numbered town-middle town-plan town-plan! town-around town-level town-spot town-direction town-east town-north district-frame road-near
          node-world node-plot plot-lot plot-block node-axes node-size node-area node-standing? node-eat! node-revive! node-props
          node-large? node-breakable? node-wreck node-wreck! node-parts node-broke! rebuild-seconds rebuild-some! world-damage damage-world!
          block-level detail-level city-cell? city-cell-things block-node box-axes town-things wall-near sight-clear? lot-standing?)
  (import (scheme base) (scheme inexact) (kaiju sphere) (kaiju math_util) (kaiju city) (kaiju wreck))
  (begin
    ;; How many times wider this planet is than the 2 km one that cells and things were tuned on.
    (define (breadth) (/ (planet-radius) (* 2000.0 (natural-size))))
    (define (big?) (> (natural-size) 1.0))
    ;; Extra levels it takes for a bigger planet's cells to get as small as that one's.
    (define (deeper) (exact (ceiling (/ (log (breadth)) (log 2.0)))))
    ;; How much wider this planet's cells are than the tuned one's of about the same size.
    (define (wider) (/ (expt 2.0 (deeper)) (breadth)))
    (define (max-level) (+ 9 (deeper))) ; cells 3 to 6 across, half as wide as a kaiju is tall when it arrives
    ;; In meters:
    (define (face-size) (* (planet-radius) (/ pi 2.0)))
    (define (cell-size level) (/ (face-size) (expt 2.0 level)))

    ;; Ground cells are about half a body height across. Returns the level and how far (0 to 1) the
    ;; kaiju still is from outgrowing it, which main uses to sink small things out of sight.
    (define (ground-level height)
      (let* ((x (+ 0.5 (/ (log (/ (face-size) (* 0.55 height))) (log 2.0)))) (level (floor x)))
        (cond ((< level 4.0) (values 4 1.0))
              ((>= level (max-level)) (values (max-level) 1.0))
              (else (values (exact level) (- x level))))))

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
      (%make-world seed look theme hills relief climate towns roots town-map scars)
      world?
      (seed world-seed)
      (look world-look)
      (theme world-theme) ; moon, temperate, ocean, volcanic, glacial, living, or yard
      (hills world-hills)
      (relief world-relief) ; craters on the moon, calderas on volcanic planets, ridge waves on glacial ones
      (climate world-climate)
      (towns world-towns %world-towns-set!)
      (roots world-roots %world-roots-set!)
      (town-map world-town-map) ; towns with a plan, by where they are
      (scars world-scars world-scars-set!)) ; buildings and blocks that are damaged or gone, to be rebuilt in turn

    (define sea -20.0)
    (define (sea-radius) (+ (planet-radius) (* sea (natural-size)))) ; in meters
    ;; Every theme starts from the same rolling hills. Temperate planets leave them as they are.
    (define (land-height world d)
      (let ((h (waves-at (world-hills world) d)) (relief (world-relief world)))
        (case (world-theme world)
          ((moon) (max (+ sea 1.0) (+ (* 0.45 h) (craters-at relief d)))) ; never down to the sea
          ((volcanic) (+ h (craters-at relief d)))
          ((ocean) (- h 40.0)) ; only the hilltops stay dry
          ((glacial) (+ h 12.0 (* 16.0 (max 0.0 (- 1.0 (abs (waves-at relief d)))))))
          ((yard) 0.0) ; flat, for the test yard
          (else h))))

    ;; Craters are #(direction 1/radius^2 depth), from `lo` to `hi` in radius.
    (define (make-craters seed base count lo hi steepness)
      (let loop ((n 0) (out '()))
        (if (= n count)
            out
            (let ((r (+ lo (* (- hi lo) (square (hash seed base n 3))))))
              (loop (+ n 1)
                    (cons (vector (random-direction seed (+ base n)) (square (/ (across) r)) (* steepness r))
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
    (define (across) (/ (planet-radius) (natural-size))) ; the planet's radius
    (define (make-relief seed theme)
      (case theme
        ((moon) (make-craters seed 500 18 (* 0.08 (across)) (* 0.28 (across)) 0.15))
        ((volcanic) (make-craters seed 500 10 (min 400.0 (* 0.1 (across))) (min 1000.0 (* 0.25 (across))) 0.08))
        ((glacial) (make-waves seed 500 3 (* 4.0 (breadth)) (* 9.0 (breadth)) 1.0))
        (else '())))

    ;; The ground as it is drawn, in meters, with towns leveled. Pavement lies on top of it.
    (define (bare-radius world d)
      (let ((town (town-around world d)))
        (+ (planet-radius)
           (* (natural-size) (max sea (if town
                        (call-with-values (lambda () (town-spot town d))
                          (lambda (x y) (town-height world town d x y)))
                        (land-height world d)))))))
    ;; The ground as it is walked on, and the surface of the sea. And how many meters of water are there.
    (define (terrain-radius world d) (max (sea-radius) (bed-radius world d)))
    (define (water-depth world d) (max 0.0 (- (sea-radius) (bed-radius world d))))
    (define (bed-radius world d)
      (let ((town (town-around world d)))
        (if town
            (call-with-values (lambda () (town-spot town d))
              (lambda (x y)
                (if (plan-block-at (town-plan! town) x y)
                    (+ (planet-radius) (town-level town) kerb)
                    (+ (planet-radius) (town-height world town d x y)))))
            (+ (planet-radius) (* (natural-size) (land-height world d))))))

    ;; -- Towns ---------------------------------------------------------------------------------------
    ;; Each has a middle and a circle around it. Those that people live in are also laid out by a plan from
    ;; (kaiju city), on ground that is leveled for it and blends into the hills around. The bases on the moon
    ;; and the towns of planets past Home's size have none.
    (define (plans? world) (not (or (big?) (eq? (world-theme world) 'moon))))
    (define-record-type <town>
      (%make-town up cosine seed radius level east north plan)
      town?
      (up town-up)
      (cosine town-cosine)         ; of the angle from its middle to its edge, or to where the hills are as they were
      (seed town-seed)
      (radius town-radius)
      (level town-level)           ; of its roads, above the planet's radius
      (east town-east)             ; unit directions of the plan's axes
      (north town-north)
      (plan town-plan %town-plan-set!)) ; made when first needed, or 'none
    (define (planned? town) (not (eq? 'none (town-plan town))))
    (define (capital? town) (= capital-radius (town-radius town)))
    (define (town-plan! town)
      (or (town-plan town)
          (let ((plan (if (capital? town) (make-capital (town-seed town)) (make-town (town-seed town) (town-radius town)))))
            (%town-plan-set! town plan)
            plan)))
    (define capital-radius 1251.0)
    (define (half-of radius) (if (= radius capital-radius) radius (* 0.8 radius)))
    (define (blend-of radius) (if (= radius capital-radius) 450.0 160.0))
    (define (reach-of radius) (+ (* 1.42 (half-of radius)) (blend-of radius)))
    ;; Where a direction is on a town's plan, in meters, and back. Straight lines stay straight.
    (define (town-spot town d)
      (let ((k (/ (planet-radius) (max 1e-3 (dot d (town-up town))))))
        (values (* k (dot d (town-east town))) (* k (dot d (town-north town))))))
    (define (town-direction town x y)
      (let ((k (/ 1.0 (planet-radius))))
        (normalize (add (town-up town) (add (scale (town-east town) (* k x)) (scale (town-north town) (* k y)))))))
    (define (outside town x y)
      (let* ((h (half-of (town-radius town))) (dx (max 0.0 (- (abs x) h))) (dy (max 0.0 (- (abs y) h))))
        (sqrt (+ (* dx dx) (* dy dy)))))
    (define (town-height world town d x y)
      (let* ((wet (if (capital? town) (capital-water x y) 0.0)) (flat (- (town-level town) (* wet 9.0)))
             (t (min 1.0 (/ (outside town x y) (blend-of (town-radius town))))))
        (if (= t 0.0) flat
            (let ((k (* t t (- 3.0 (* 2.0 t))))) (+ (* (- 1.0 k) flat) (* k (land-height world d)))))))

    ;; Space is cut into cubes, and each lists the planned towns that reach into it.
    (define cubes 16)
    (define (cube-of v) (max 0 (min (- cubes 1) (exact (floor (* 0.5 cubes (+ 1.0 v)))))))
    (define (map-town! town-map town)
      (let* ((up (town-up town)) (r (/ (reach-of (town-radius town)) (planet-radius)))
             (low (lambda (c) (cube-of (- (vector-ref up c) r)))) (high (lambda (c) (cube-of (+ (vector-ref up c) r)))))
        (do ((x (low 0) (+ x 1))) ((> x (high 0)))
          (do ((y (low 1) (+ y 1))) ((> y (high 1)))
            (do ((z (low 2) (+ z 1))) ((> z (high 2)))
              (let ((k (+ x (* cubes (+ y (* cubes z)))))) (vector-set! town-map k (cons town (vector-ref town-map k)))))))))
    ;; The planned town whose leveled ground `d` is on, or #f. They never overlap.
    (define (town-around world d)
      (let loop ((ts (vector-ref (world-town-map world)
                                 (+ (cube-of (vector-ref d 0)) (* cubes (+ (cube-of (vector-ref d 1)) (* cubes (cube-of (vector-ref d 2)))))))))
        (cond ((null? ts) #f) ((> (dot d (town-up (car ts))) (town-cosine (car ts))) (car ts)) (else (loop (cdr ts))))))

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
                                '() #f (make-vector (* cubes cubes cubes) '()) '())))
        ;; Towns go on dry land, apart from each other. The first is the biggest, and is where the kaiju
        ;; hatches. On a temperate planet with room for it, that is the capital.
        ;; Planets past Home's size only keep the first here. The rest are found by place.
        (let ((capital (and (eq? theme 'temperate) (not (big?)) (>= (planet-radius) 8000.0) (capital-site world seed)))
              (most (cond ((eq? theme 'yard) 0) ((big?) 1) (else (min 300.0 (round (* 12.0 (square (breadth)))))))))
          (define (add-town! t)
            (%world-towns-set! world (cons t (world-towns world)))
            (when (planned? t) (map-town! (world-town-map world) t)))
          (when capital (add-town! capital))
          (let loop ((n 0) (count (if capital 1 0)))
            (if (= count most)
                (%world-towns-set! world (reverse (world-towns world)))
                (let* ((d (random-direction seed (+ 1000 n))) (first? (= count 0)) (radius (if first? (first-size) (+ 120.0 (* 160.0 (hash seed n 5))))))
                  (if (and (if first? (good-start? world d) (town-site? world d))
                           (or (eq? theme 'moon) (apart? (world-towns world) d radius)))
                      (begin (add-town! (new-town world d radius (+ (* 1000 seed) n) #(0.0 1.0 0.0))) (loop (+ n 1) (+ count 1)))
                      (loop (+ n 1) count))))))
        (%world-roots-set! world (map (lambda (f) (make-node world 0 f 0 0 #f (world-towns world))) '(0 1 2 3 4 5)))
        world))

    (define (new-town world d radius seed north)
      (let* ((fr (make-frame d north)) (plan? (plans? world)))
        (%make-town d (cos (/ (if plan? (reach-of radius) radius) (across))) seed radius
                    (if (= radius capital-radius) (+ sea 3.0) (max (+ sea 3.0) (land-height world d)))
                    (frame-right fr) (frame-ahead fr) (if plan? #f 'none))))
    (define (apart? towns d radius)
      (let loop ((ts towns))
        (or (null? ts)
            (and (< (dot d (town-up (car ts))) (cos (/ (+ (reach-of radius) (reach-of (town-radius (car ts)))) (planet-radius)))) (loop (cdr ts))))))
    ;; By the sea on one side, which the harbor then faces, and on land on most others. Settles for less
    ;; if this planet has no such place.
    (define (capital-site world seed)
      (define (wet? fr a meters) (<= (land-height world (frame-up (frame-walk fr (sin a) (cos a) (/ meters (planet-radius))))) sea))
      (let loop ((n 0) (best #f) (most 0))
        (if (or (= most 9) (and best (> n 400)))
            best
            (let* ((d (random-direction seed (+ 5000 n))) (h (land-height world d)))
              (if (or (> (abs (vector-ref d 1)) 0.6) (< h (+ sea 3.0)) (> h 45.0))
                  (loop (+ n 1) best most)
                  (let ((fr (make-frame d #(0.0 1.0 0.0))))
                    (let look ((i 0) (dry 0) (sea-way #f))
                      (if (< i 12)
                          (let ((a (* i (/ pi 6.0))))
                            (look (+ i 1) (if (wet? fr a 1500.0) dry (+ dry 1)) (or sea-way (and (wet? fr a 1500.0) (wet? fr a 2300.0) a))))
                          (let ((score (min 9 (if sea-way dry (quotient dry 3)))))
                            (if (> score most)
                                (loop (+ n 1) (new-town world d capital-radius (+ (* 1000 seed) n) (frame-ahead (frame-turn fr (+ pi (or sea-way 0.0))))) score)
                                (loop (+ n 1) best most)))))))))))

    ;; -- Towns by place ----------------------------------------------------------------------------
    ;; Planets past Home's size are split into cells about `town-gap` wide, each with a town of its own or
    ;; none, which depends only on the seed and the cell. So it takes as long to find those around a
    ;; spot on any of them, however many there are.
    (define town-gap 1800.0)
    (define (town-depth) (max 1 (exact (round (/ (log (/ (face-size) (natural-size) town-gap)) (log 2.0))))))
    (define (first-size) (min 380.0 (* 0.2 (across))))
    (define outskirts 40.0) ; how far outside a town its start is
    ;; The town in a cell of that level, or #f.
    (define (cell-town world face i j)
      (let* ((level (town-depth)) (wide (/ (cell-size level) (natural-size))) (roll (lambda (n) (hash (world-seed world) 4000 face i j n)))
             (size (min (+ 120.0 (* 160.0 (roll 1))) (* 0.25 wide))) (capital (car (world-towns world))))
        (and (< (roll 0) (max 0.5 (min 0.95 (square (/ wide 2047.0)))))
             (let loop ((n 2)) ; a few tries at finding land
               (and (< n 10)
                    (let ((d (cell-direction level face i j (roll n) (roll (+ n 1)))))
                      (if (and (town-site? world d)
                               (< (dot d (town-up capital)) (cos (+ (acos (town-cosine capital)) (/ (+ size outskirts outskirts) (across))))))
                          (new-town world d size 0 #(0.0 1.0 0.0))
                          (loop (+ n 2)))))))))
    ;; Every town that can reach into a cell at most as fine as those: the ones inside it, and one row around.
    (define (towns-over world level face i j)
      (let* ((fine (town-depth)) (n (expt 2 (- fine level))))
        ;; Just past the edge of a cell, which can be on another face of the cube.
        (define (inside k) (cond ((< k 0) 0.95) ((= k n) 0.05) (else 0.5)))
        (let loop ((a -1) (b -1) (out '()))
          (cond ((> b n) out)
                ((> a n) (loop -1 (+ b 1) out))
                (else
                 (let* ((cell (cell-at fine (cell-direction fine face (+ (* n i) a) (+ (* n j) b) (inside a) (inside b))))
                        (town (cell-town world (vector-ref cell 0) (vector-ref cell 1) (vector-ref cell 2))))
                   (loop (+ a 1) b (if town (cons town out) out))))))))
    ;; Every town that could be at `d`.
    (define (towns-at world d)
      (let ((cell (cell-at (town-depth) d)))
        (cons (car (world-towns world)) (towns-over world (town-depth) (vector-ref cell 0) (vector-ref cell 1) (vector-ref cell 2)))))
    ;; The towns that reach into a cell, so the cells inside it needn't look at the rest. A cell much bigger than the
    ;; ones towns are found by only knows the capital: from where it is seen whole, they are specks.
    (define town-specks 3) ; levels
    (define (node-towns-in world level face i j center parent-towns)
      (let ((first (max 0 (- (town-depth) town-specks))))
        (towns-in (if (and (big?) (pair? (world-towns world)) (= level first)) (cons (car (world-towns world)) (towns-over world level face i j)) parent-towns) center level)))

    ;; Dry land. On ocean planets that is the low ground by the water, for harbors.
    (define (town-site? world d)
      (let ((h (land-height world d)))
        (if (eq? (world-theme world) 'ocean) (< (+ sea 3.0) h 5.0) (> h 0.0))))

    ;; Away from the poles, with dry land on every side.
    (define (good-start? world d)
      (and (< (abs (vector-ref d 1)) 0.6)
           (let* ((fr (make-frame d #(0.0 1.0 0.0)))
                  (dry? (lambda (x y far)
                          (> (land-height world (frame-up (frame-walk fr x y (/ far (across))))) sea))))
             ;; Off temperate planets, a shore can slip between the ring and the hatching spot.
             (and (or (eq? (world-theme world) 'temperate) (dry? 0.0 -1.0 (+ (first-size) outskirts)))
                  (let loop ((a 0.0))
                    (or (> a 6.0)
                        (and (dry? (cos a) (sin a) (+ (first-size) 20.0)) (loop (+ a 0.7)))))))))

    (define (town-near? world d)
      (cond ((null? (world-towns world)) #f)
            ((big?) (in-town? (towns-at world d) d 0.0))
            ((plans? world) (let ((town (town-around world d))) (and town (in-town? (list town) d 0.0))))
            (else (in-town? (world-towns world) d 0.0))))
    ;; Within `margin` meters of one.
    (define (in-town? towns d margin)
      (let loop ((ts towns))
        (and (pair? ts)
             (or (and (> (dot d (town-up (car ts))) (town-cosine (car ts)))
                      (or (not (planned? (car ts)))
                          (call-with-values (lambda () (town-spot (car ts) d)) (lambda (x y) (<= (outside (car ts) x y) margin)))))
                 (loop (cdr ts))))))
    (define (towns-in towns center level)
      (let ((reach (cell-reach level)))
        (let loop ((ts towns) (out '()))
          (cond ((null? ts) (reverse out))
                ((> (dot center (town-up (car ts))) (cos (min pi (+ reach (acos (town-cosine (car ts))))))) (loop (cdr ts) (cons (car ts) out)))
                (else (loop (cdr ts) out))))))
    ;; From a cell's center to its corners, in radians.
    (define (cell-reach level) (/ (* 0.85 (cell-size level)) (planet-radius)))

    ;; Hatch in an alley of the capital, or in the fields just outside the first town, facing it.
    (define (world-start world) (town-frame world 0))
    ;; The same spot in any other town. Those found by place are numbered by their cells, and a cell
    ;; without one passes on to the next.
    (define (town-count world) (if (big?) (+ 1 (* 6 (expt 4 (town-depth)))) (length (world-towns world))))
    (define (town-numbered world i)
      (if (or (= i 0) (not (big?)))
          (list-ref (world-towns world) i)
          (let* ((side (expt 2 (town-depth))) (cell (- i 1)))
            (or (cell-town world (quotient cell (* side side)) (modulo cell side) (modulo (quotient cell side) side))
                (town-numbered world (modulo (+ i 1) (town-count world)))))))
    (define (town-frame world i)
      (let ((town (town-numbered world i)))
        (if (planned? town)
            (let ((s (plan-start (town-plan! town)))) (plan-frame town (vector-ref s 0) (vector-ref s 1) (vector-ref s 2) (vector-ref s 3)))
            (frame-walk (make-frame (town-up town) #(0.0 1.0 0.0)) 0.0 -1.0 (+ (acos (town-cosine town)) (/ outskirts (across)))))))
    ;; Its busiest crossing.
    (define (town-middle world i)
      (let ((town (town-numbered world i)))
        (if (planned? town)
            (let ((m (plan-middle (town-plan! town)))) (plan-frame town (vector-ref m 0) (vector-ref m 1) 0.0 1.0))
            (make-frame (town-up town) #(0.0 1.0 0.0)))))
    ;; Standing at (x y) on the town's plan, looking along (east north).
    (define (plan-frame town x y east north)
      (make-frame (town-direction town x y) (add (scale (town-east town) east) (scale (town-north town) north))))
    ;; In the middle of the nearest road that runs north, looking along it.
    (define (road-frame town x y)
      (let nearest ((rs (plan-roads (town-plan! town))) (best #f) (gap 1e30))
        (if (null? rs)
            (plan-frame town (car best) (cdr best) 0.0 1.0)
            (let* ((r (road-box (car rs))) (rx (max (box-x0 r) (min x (box-x1 r)))) (ry (max (box-y0 r) (min y (box-y1 r))))
                   (tall? (> (- (box-y1 r) (box-y0 r)) (- (box-x1 r) (box-x0 r))))
                   (g (+ (abs (- rx x)) (abs (- ry y)))))
              (if (and tall? (< g gap))
                  (nearest (cdr rs) (cons (* 0.5 (+ (box-x0 r) (box-x1 r))) ry) g)
                  (nearest (cdr rs) best gap))))))
    ;; The same for a spot in a town, or #f out of town and where there are no roads.
    (define (road-near world up)
      (let ((town (town-around world up)))
        (and town (planned? town) (call-with-values (lambda () (town-spot town up)) (lambda (x y) (road-frame town x y))))))
    ;; A street in the middle of one of the capital's districts, by its ID, or #f.
    (define (district-frame world id)
      (let* ((town (car (world-towns world))) (plan (and (planned? town) (town-plan! town))))
        (let loop ((ds (if plan (plan-districts plan) '())))
          (cond ((null? ds) #f)
                ((eq? id (district-id (car ds)))
                 (let ((b (district-box (car ds)))) (road-frame town (* 0.5 (+ (box-x0 b) (box-x1 b))) (* 0.5 (+ (box-y0 b) (box-y1 b))))))
                (else (loop (cdr ds)))))))

    ;; -- Quadtree nodes ----------------------------------------------------------------------

    ;; `corners` and `radius` start as #f and are worked out when first asked for, because most nodes
    ;; are only looked at for what stands on them.
    (define-record-type <node>
      (%make-node world level face i j center corners radius thing full? towns children view plot)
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
      (view node-view node-view-set!) ; whatever the drawing code keeps for this cell, or #f
      ;; For something in a town, which can stand anywhere and has a cell only to be found and drawn by:
      ;; #(town block lot box). #f for a cell.
      (plot node-plot))

    ;; Four world points on the ground.
    (define (node-corners node)
      (or (%node-corners node)
          (let ((corners (if (node-plot node)
                             (let* ((town (vector-ref (node-plot node) 0)) (b (vector-ref (node-plot node) 3))
                                    (at (lambda (x y) (scale (town-direction town x y) (node-radius node)))))
                               (vector (at (box-x0 b) (box-y0 b)) (at (box-x1 b) (box-y0 b)) (at (box-x1 b) (box-y1 b)) (at (box-x0 b) (box-y1 b))))
                             (vector-map (lambda (d) (scale d (terrain-radius (node-world node) d)))
                                         (vector (node-direction node 0 0) (node-direction node 1 0)
                                                 (node-direction node 1 1) (node-direction node 0 1))))))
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
    ;; And nothing fills a cell wider than this, or a kaiju that lands in one has nothing to eat for miles.
    (define (widest-things) (if (big?) 3 4))
    (define (make-node world level face i j parent-full? parent-towns)
      (let* ((center (cell-direction level face i j 0.5 0.5))
             (towns (node-towns-in world level face i j center parent-towns))
             (roll (hash (world-seed world) level face i j))
             (plans? (plans? world))
             (height (and (not parent-full?) (>= level (widest-things)) (< roll (/ most-things (square (wider))))
                          ;; A planned town's own things come from its plan. Nothing else reaches into it.
                          (or (not plans?) (null? towns) (not (in-town? towns center (* 0.45 (cell-size level)))))
                          (if (or (not plans?) (null? towns)) (land-height world center) (- (terrain-radius world center) (planet-radius)))))
             (vary (lambda () (hash (world-seed world) level face i j 9)))
             (thing (cond ((or (not height) (eq? (world-theme world) 'yard)) #f) ; the yard brings its own
                          ((> height (+ sea 3.0))
                           (make-thing world level roll (and (not plans?) (in-town? towns center 0.0)) (waves-at (world-climate world) center) (vary)))
                          ;; Kaiju wade in the seas of bigger planets, so there is food in them too.
                          ((big?) (make-sea-thing world level roll (vary)))
                          (else #f))))
        (%make-node world level face i j center #f #f thing (or parent-full? (and thing #t)) towns #f #f #f)))

    ;; What the ground is in direction `d`, `radius` from the planet's center, in a cell of `node`: 0 is
    ;; sea, 1 a town without a plan, 2 snow, 3 beach, 4 bare rock, 5 desert, 6 forest, 7 grass, and 8 a town's roads.
    (define (ground-kind world node d radius)
      (let* ((height (/ (- radius (planet-radius)) (natural-size)))
             (land (lambda ()
                     (let ((climate (waves-at (world-climate world) d)))
                       (cond ((> climate 0.55) 5) ((< climate -0.45) 6) (else 7))))))
        (cond ((eq? (world-theme world) 'yard) 7)
              ((<= height sea) 0)
              ((in-town? (node-towns node) d 0.0) (if (plans? world) 8 1))
              ((> (abs (vector-ref d 1)) 0.9) 2)
              ((< height (+ sea 4.0)) 3)
              ((> height 42.0) 4)
              (else (land)))))
    (define asphalt '#(104 106 112))
    (define (ground-color world node d radius)
      (let ((kind (ground-kind world node d radius))) (if (= kind 8) asphalt (vector-ref (world-look world) kind))))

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

    ;; -- Damage, for snapshots: (level face i j height eaten) for each thing that isn't as it was made, and
    ;; (town number block number height eaten) for those in towns. The last number is #f for a whole block.
    (define (thing-changes world)
      (define (changes-in node out)
        (let* ((t (node-thing node))
               (out (if (and t (or (thing-eaten? t) (not (= (thing-height t) (thing-full-height t)))))
                        (cons (list (node-level node) (node-face node) (node-i node) (node-j node) (thing-height t) (thing-eaten? t)) out)
                        out)))
          (changes-in-all (or (node-children node) '()) out)))
      (define (changes-in-all nodes out)
        (if (null? nodes) out (changes-in-all (cdr nodes) (changes-in (car nodes) out))))
      (define (changed node . place)
        (let ((t (and node (node-thing node))))
          (if (and t (or (thing-eaten? t) (not (= (thing-height t) (thing-full-height t)))))
              (list (append place (list (thing-height t) (thing-eaten? t))))
              '())))
      (define (each xs see) (let loop ((xs xs) (i 0) (out '())) (if (null? xs) out (loop (cdr xs) (+ i 1) (append (see (car xs) i) out)))))
      (append
       (each (world-towns world)
             (lambda (town i)
               (each (if (plan? (town-plan town)) (plan-blocks (town-plan town)) '())
                     (lambda (block j)
                       (append (changed (block-view block) 'town i j #f)
                               ;; When the whole block is gone, that says it all.
                               (if (and (block-filled? block) (not (and (block-view block) (thing-eaten? (node-thing (block-view block))))))
                                   (each (block-things block) (lambda (lot k) (changed (lot-view lot) 'town i j k)))
                                   '()))))))
       (changes-in-all (world-roots world) '())))
    (define (block-things block) (append (block-lots block) (block-details block)))
    ;; Makes the cells down to a changed thing if they don't exist yet.
    (define (change-thing! world change) (if (eq? 'town (car change)) (change-lot! world (cdr change)) (change-cell! world change)))
    (define (set-thing! t height eaten) (thing-height-set! t height) (%thing-eaten-set! t eaten))
    (define (change-lot! world change)
      (let-values (((i j k height eaten) (apply values change)))
        ;; A damaged file could name what isn't there.
        (define (pick xs i) (and (< i (length xs)) (list-ref xs i)))
        (let* ((town (pick (world-towns world) i)) (block (and town (planned? town) (pick (plan-blocks (town-plan! town)) j))) (lot (and block k (pick (block-things block) k))))
          (when (and block (or lot (not k)))
            (set-thing! (node-thing (if lot (lot-node world town block lot) (block-node world town block))) height eaten)
            (when (and eaten (not lot)) (for-each (lambda (n) (set-thing! (node-thing n) (thing-height (node-thing n)) eaten)) (made-lots block)))))))
    (define (change-cell! world change)
      (let-values (((level face i j height eaten) (apply values change)))
        (let loop ((node (list-ref (world-roots world) face)) (l 0))
          (if (< l level)
              (let* ((bit (expt 2 (- level l 1))) (di (modulo (quotient i bit) 2)) (dj (modulo (quotient j bit) 2)))
                (loop (list-ref (node-children! world node) (+ di (* 2 dj))) (+ l 1)))
              (let ((t (node-thing node)))
                (when t (set-thing! t height eaten)))))))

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
    ;; `at` turns meters right and ahead into a unit vector. It stands on the ground, or on something else
    ;; at `foot` from the planet's center.
    (define (stand-thing world at x y wide deep thing . opt-foot)
      (let* ((foot (and (pair? opt-foot) (car opt-foot)))
             (corner (lambda (sx sy) (let ((d (at (+ x (* sx 0.5 wide)) (+ y (* sy 0.5 deep))))) (scale d (or foot (terrain-radius world d)))))))
        (%make-node world (/ (log (/ (face-size) (max wide deep))) (log 2.0)) 0 0 0 (at x y)
                    (vector (corner -1.0 -1.0) (corner 1.0 -1.0) (corner 1.0 1.0) (corner -1.0 1.0))
                    foot thing #t '() #f #f #f)))
    ;; Neither eaten nor knocked down, whatever the kaiju's size.
    (define (thing-fixed? t) (and (memq (thing-kind t) '(block ramp dummy)) #t))

    ;; How far a thing reaches from the middle of its cell, in meters.
    (define (collision-radius node)
      (let ((t (node-thing node)))
        (case (thing-kind t)
          ((tree) (* 0.4 (thing-width t)))
          ((cow beast) (thing-width t))
          (else (* 0.5 (thing-width t) (node-size node))))))
    ;; How wide a thing's place is: its cell, or the longer side of its plot. And the area it covers.
    (define (node-size node)
      (let ((plot (node-plot node)))
        (if plot
            (let ((b (vector-ref plot 3))) (max (- (box-x1 b) (box-x0 b)) (- (box-y1 b) (box-y0 b))))
            (cell-size (node-level node)))))
    (define (node-area node)
      (let ((plot (node-plot node)))
        (if plot
            (let ((b (vector-ref plot 3))) (* (- (box-x1 b) (box-x0 b)) (- (box-y1 b) (box-y0 b))))
            (square (* (thing-width (node-thing node)) (cell-size (node-level node)))))))

    ;; A corner of the thing's footprint, narrowed by `w`.
    (define (footprint node i w)
      (let ((center (scale (node-center node) (node-radius node))))
        (add center (scale (add (vector-ref (node-corners node) i) (scale center -1.0)) w))))
    ;; Nothing stands on these, and a running kaiju knocks down the low ones.
    (define (thing-flimsy? t) (and (memq (thing-kind t) '(tree cow beast car lamp bin antenna hair)) #t))
    (define (thing-round? t) (and (memq (thing-kind t) '(tree cow beast)) #t))

    ;; How deep `up` is inside a thing's footprint grown by `margin` meters, and the unit direction
    ;; that is the shortest way out. The depth is negative outside.
    (define (barrier node up margin) (barrier-at node up margin (thing-width (node-thing node))))
    ;; The same at `feet` from the planet's center, where a thing that tapers is narrower.
    (define (barrier-up node up feet margin)
      (let* ((t (node-thing node)) (share (max 0.0 (min 1.0 (/ (- feet (node-radius node)) (max 1e-9 (thing-height t)))))))
        (barrier-at node up margin (* (thing-width t) (+ 1.0 (* share (- (thing-taper t) 1.0)))))))
    (define (barrier-at node up margin w)
      (let ((t (node-thing node)))
        (if (not (thing-round? t))
            (let loop ((i 0) (depth 1e30) (out #f))
              (if (= i 4)
                  (values depth out)
                  (let* ((n (normalize (cross (footprint node i w) (footprint node (modulo (+ i 1) 4) w))))
                         (n (if (> (dot n (node-center node)) 0.0) (scale n -1.0) n))
                         (d (- margin (* (planet-radius) (dot n up)))))
                    (if (< d depth) (loop (+ i 1) d n) (loop (+ i 1) depth out)))))
            (let* ((gap (add up (scale (node-center node) -1.0))) (far (max 1e-12 (sqrt (dot gap gap)))))
              (values (- (+ margin (collision-radius node)) (* far (planet-radius))) (scale gap (/ 1.0 far)))))))

    ;; The walls and roof of a box, as (outward unit normal . distance from the planet's center).
    (define (thing-hull node)
      (let* ((t (node-thing node)) (w (thing-width t)) (top (roof-radius node))
             (tw (if (eq? (thing-kind t) 'dome) w (* w (thing-taper t))))
             (center (scale (node-center node) (node-radius node)))
             ;; There can be room below what is left of a building.
             (under (if (node-wreck node) (list (cons (scale (node-center node) -1.0) (- (node-radius node)))) '())))
        (let loop ((i 0) (out (cons (if (eq? (thing-kind t) 'ramp) (ramp-top node) (cons (node-center node) top)) under)))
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
      (let ((t (node-thing node)))
        (and (> (dot (node-center node) up) 0.0)
             (< (* (planet-radius) (length-to node up)) (+ (* 1.5 (collision-radius node)) margin)) ; most are nowhere near
             (> (call-with-values (lambda () (barrier-at node up margin (* (thing-width t) (thing-taper t)))) (lambda (depth out) depth)) 0.0))))
    (define (length-to node up) (let ((d (add up (scale (node-center node) -1.0)))) (sqrt (dot d d))))

    ;; What holds the kaiju up at `up`: the highest roof no higher than `limit`, or the ground.
    ;; Trees and animals never do, and neither does anything `solid?` rejects. A building with holes in it
    ;; has a floor wherever something stands below.
    (define (floor-radius world things up limit margin solid?)
      (let loop ((ns things) (best (terrain-radius world up)))
        (if (null? ns)
            best
            (let* ((node (car ns)) (t (node-thing node)) (parts (node-parts node)))
              (loop (cdr ns)
                    (cond
                     ((not (eq? node (if (pair? parts) (car parts) #f))) (if (solid? t) (loop parts best) best))
                     ((and (not (thing-flimsy? t))
                             ;; Nothing gets under a ramp, so its slope counts however fast it was climbed.
                             (< best (roof-radius node)) (or (<= (roof-radius node) limit) (eq? (thing-kind t) 'ramp)) (solid? t)
                             (over-roof? node up margin))
                      (max best (roof-at node up)))
                     (else best)))))))

    ;; -- Things in towns -----------------------------------------------------------------------------
    ;; They are nodes like any other, except that a plan says where they stand. Each belongs to a cell for
    ;; drawing: blocks and buildings to one about as wide as a block, and small things to smaller ones.
    (define (block-level) (- (max-level) 5))
    (define (detail-level) (- (max-level) 2))
    (define (plot-block node) (let ((p (node-plot node))) (and p (vector-ref p 1))))
    (define (plot-lot node) (let ((p (node-plot node))) (and p (vector-ref p 2))))
    ;; The cell around a direction, as #(face i j).
    (define (cell-at level d)
      (let* ((x (vector-ref d 0)) (y (vector-ref d 1)) (z (vector-ref d 2)) (ax (abs x)) (ay (abs y)) (az (abs z)) (n (expt 2 level))
             (at (lambda (face u v)
                   (let ((k (lambda (t) (max 0 (min (- n 1) (exact (floor (* 0.5 n (+ 1.0 (* (/ 4.0 pi) (atan t)))))))))))
                     (vector face (k u) (k v))))))
        (cond ((and (>= ax ay) (>= ax az)) (if (> x 0.0) (at 0 (/ y ax) (/ z ax)) (at 1 (/ z ax) (/ y ax))))
              ((>= ay az) (if (> y 0.0) (at 2 (/ z ay) (/ x ay)) (at 3 (/ x ay) (/ z ay))))
              (else (if (> z 0.0) (at 4 (/ x az) (/ y az)) (at 5 (/ y az) (/ x az)))))))
    (define (inside-cell? node level face i j) ; is that cell in `node`?
      (let ((k (expt 2 (- level (node-level node)))))
        (and (= face (node-face node)) (= (quotient i k) (node-i node)) (= (quotient j k) (node-j node)))))
    (define (plot-in? cell node) (inside-cell? cell (node-level node) (node-face node) (node-i node) (node-j node)))

    (define (plot-node world town block lot box level cell radius thing)
      (let* ((d (town-direction town (* 0.5 (+ (box-x0 box) (box-x1 box))) (* 0.5 (+ (box-y0 box) (box-y1 box))))) (cell (or cell (cell-at level d))))
        (%make-node world level (vector-ref cell 0) (vector-ref cell 1) (vector-ref cell 2) d #f radius thing #t '() #f #f (vector town block lot box))))
    ;; Everything in a block, as one thing.
    (define (block-node world town block)
      (or (block-view block)
          (let* ((mass (block-mass block))
                 (node (plot-node world town block #f (block-box block) (block-level) #f (+ (planet-radius) (town-level town) kerb)
                                  (%make-thing 'houses 1.0 (if mass (car mass) 0.5) (if mass (car mass) 0.5) (if mass (cdr mass) asphalt) #f))))
            (block-view-set! block node)
            node)))
    (define (lot-node world town block lot)
      (or (lot-view lot)
          (let* ((kind (lot-kind lot)) (small? (memq lot (block-details block))) (b (lot-box lot)) (road (+ (planet-radius) (town-level town)))
                 (foot (case kind
                         ((pier ship) (- (sea-radius) 1.0))
                         ((crossing dash) (+ road 0.03))
                         ((car manhole)
                          (+ (if (plan-block-at (town-plan! town) (* 0.5 (+ (box-x0 b) (box-x1 b))) (* 0.5 (+ (box-y0 b) (box-y1 b)))) (+ road kerb) road) (if (eq? kind 'car) 0.0 0.03)))
                         (else (+ road kerb (lot-base lot)))))
                 (tall (case kind ((pier) (- (+ road kerb) foot)) (else (lot-height lot))))
                 (small? (or small? (memq kind '(crossing dash manhole)))) (mass (block-node world town block))
                 ;; A building is drawn with its block, even if its own middle is in the next cell.
                 (node (plot-node world town block lot b (if small? (detail-level) (block-level))
                                  (and (not small?) (vector (node-face mass) (node-i mass) (node-j mass))) foot
                                  (%make-thing kind (if (eq? kind 'tree) (- (box-x1 b) (box-x0 b)) 1.0) tall tall (lot-color lot)
                                               (thing-eaten? (node-thing mass))))))
            (lot-view-set! lot node)
            (when (thing-eaten? (node-thing node)) (scar! node))
            node)))
    (define (block-nodes world town block of) (map (lambda (l) (lot-node world town block l)) (of block)))

    ;; What stands on a building's roof, among the things that have been asked for.
    ;; It goes when the building does.
    (define (node-standing? node)
      (and (not (thing-eaten? (node-thing node)))
           (let ((owner (and (plot-lot node) (lot-owner (plot-lot node)))))
             (or (not owner) (not (lot-view owner))
                 (let ((t (node-thing (lot-view owner))) (w (lot-wreck owner)) (b (lot-box (plot-lot node))))
                   (and (not (thing-eaten? t))
                        (if w (wreck-solid-at? w (* 0.5 (+ (box-x0 b) (box-x1 b))) (* 0.5 (+ (box-y0 b) (box-y1 b)))) (= (thing-height t) (thing-full-height t)))))))))
    (define (node-props node) ; and in a block, everything
      (let ((lot (plot-lot node)))
        (cond
          ((and (plot-block node) (not lot)) (made-lots (plot-block node)))
          ((and lot (eq? 'building (lot-kind lot)))
            (let loop ((ls (block-details (plot-block node))) (out '()))
              (cond ((null? ls) out)
                    ((and (eq? lot (lot-owner (car ls))) (lot-view (car ls))) (loop (cdr ls) (cons (lot-view (car ls)) out)))
                    (else (loop (cdr ls) out)))))
          (else '()))))
    ;; Eating a block takes all that stands in it, and eating the last of that takes the block.
    (define (made-lots block)
      (let loop ((ls (if (block-filled? block) (append (block-lots block) (block-details block)) '())) (out '()))
        (cond ((null? ls) out) ((lot-view (car ls)) (loop (cdr ls) (cons (lot-view (car ls)) out))) (else (loop (cdr ls) out)))))
    (define (node-eat! node now)
      (let ((block (plot-block node)))
        (thing-eat! (node-thing node) now)
        (scar! node)
        (cond ((not block) #f)
              ((not (plot-lot node)) (for-each (lambda (n) (unless (thing-eaten? (node-thing n)) (thing-eat! (node-thing n) now) (scar! n))) (made-lots block)))
              ((let loop ((ls (block-lots block))) (or (null? ls) (and (lot-view (car ls)) (thing-eaten? (node-thing (lot-view (car ls)))) (loop (cdr ls)))))
               (thing-eat! (node-thing (block-node (node-world node) (vector-ref (node-plot node) 0) block)) now))
              (else #f))))
    (define (node-revive! node)
      (let ((block (plot-block node)))
        (when block
          (thing-revive! (node-thing (block-node (node-world node) (vector-ref (node-plot node) 0) block)))
          (unless (plot-lot node) (for-each make-whole! (made-lots block))))
        (make-whole! node)))
    (define (make-whole! node)
      (when (plot-lot node) (lot-wreck-set! (plot-lot node) #f))
      (thing-revive! (node-thing node)))

    ;; -- Damage in towns --------------------------------------------------------------------------------
    ;; Buildings and walls break cell by cell. Everything else in a town only gets shorter.
    (define (node-breakable? node) (let ((lot (plot-lot node))) (and lot (memq (lot-kind lot) '(building wall)) #t)))
    (define (node-wreck node) (let ((lot (plot-lot node))) (and lot (lot-wreck lot))))
    (define (node-wreck! node) ; makes it if this is the first hit
      (or (node-wreck node)
          (let* ((lot (plot-lot node)) (w (make-wreck (lot-box lot) (thing-full-height (node-thing node)) (eq? 'house (lot-style lot)))) (tall (thing-height (node-thing node))))
            (wreck-break! w (wreck-cells w (lambda (i j k) (>= (wreck-floor-at w k) tall))))
            (lot-wreck-set! lot w)
            w)))
    ;; A thing as solid boxes: itself, unless it is a building with holes in it. Then it is a node for each
    ;; part that is left.
    (define (node-parts node)
      (let ((w (node-wreck node)))
        (cond ((or (not w) (= 0 (wreck-broken w)) (not (memq (thing-kind (node-thing node)) '(building wall)))) (list node))
              ((wreck-nodes w) => (lambda (ns) ns))
              (else
               (let* ((t (node-thing node)) (plot (node-plot node))
                      (ns (map (lambda (p)
                                 (plot-node (node-world node) (vector-ref plot 0) (vector-ref plot 1) (vector-ref plot 2) (part-box w p) (node-level node)
                                            (vector (node-face node) (node-i node) (node-j node)) (+ (node-radius node) (part-low w p))
                                            (%make-thing 'part 1.0 (part-tall w p) (part-tall w p) (thing-color t) #f)))
                               (wreck-parts w))))
                 (wreck-nodes-set! w ns)
                 ns)))))
    ;; To be called when its wreck has lost cells. With none left, the building is gone.
    (define (node-broke! node now)
      (let ((w (node-wreck node)))
        (wreck-hit-at-set! w now)
        (wreck-healed-at-set! w now)
        (thing-height-set! (node-thing node) (wreck-top w))
        (if (= (wreck-broken w) (wreck-size w)) (node-eat! node now) (scar! node))))

    ;; Buildings and blocks, but not what stands in the street or on roofs, which is back after a minute.
    (define (node-large? node) (and (node-plot node) (= (node-level node) (block-level))))
    (define (scar! node)
      (let ((world (node-world node)))
        (when (and (node-large? node) (not (memq node (world-scars world)))) (world-scars-set! world (cons node (world-scars world))))))

    ;; What is broken is put back bit by bit until it is whole this long after the last hit. What is gone
    ;; comes back at the end of it.
    (define rebuild-seconds 1800.0)
    (define rebuild-steps 10) ; about how many times a building changes on the way
    ;; Looks at the `count` damaged buildings whose turn it is. (hidden? node) says whether one can change
    ;; without being seen, and (changed! node) is called when it did.
    (define (rebuild-some! world now count hidden? changed!)
      (let loop ((ns (world-scars world)) (count count) (later '()))
        (if (or (null? ns) (= count 0))
            (world-scars-set! world (append ns (reverse later)))
            (loop (cdr ns) (- count 1) (if (rebuild! (car ns) now hidden? changed!) (cons (car ns) later) later)))))
    (define (rebuild! node now hidden? changed!) ; is there more to do?
      (let* ((t (node-thing node)) (w (node-wreck node)) (since (or (thing-eaten? t) (and w (wreck-hit-at w)))))
        (cond ((not since) #f)
              ((>= (- now since) rebuild-seconds)
               (or (not (hidden? node))
                   (begin (node-revive! node) (changed! node) #f)))
              ((thing-eaten? t) #t)
              (else
               (let* ((from (wreck-healed-at w)) (share (/ (- now from) (- rebuild-seconds (- from since)))) (n (wreck-broken w)) (due (exact (floor (* n share)))))
                 (when (and (>= share (/ 1.0 rebuild-steps)) (> due 0) (hidden? node))
                   (wreck-heal! w due)
                   (wreck-healed-at-set! w now)
                   (thing-height-set! t (wreck-top w))
                   (changed! node))
                 #t)))))

    ;; All of it as (town block lot age run ...), with numbers for all but the runs of `wreck-runs`: the lot is
    ;; -1 for a whole block, the age is in whole seconds since the last hit, and there are no runs for what is gone.
    (define (world-damage world now)
      (define (age since) (exact (round (max 0.0 (- now since)))))
      (define (each xs see) (let loop ((xs xs) (i 0) (out '())) (if (null? xs) out (loop (cdr xs) (+ i 1) (append (see (car xs) i) out)))))
      (each (world-towns world)
            (lambda (town i)
              (each (if (plan? (town-plan town)) (plan-blocks (town-plan town)) '())
                    (lambda (block j)
                      (let ((mass (block-view block)))
                        (cond ((and mass (thing-eaten? (node-thing mass))) => (lambda (since) (list (list i j -1 (age since)))))
                              ((not (block-filled? block)) '())
                              (else
                               (each (block-lots block)
                                     (lambda (lot k)
                                       (let ((node (lot-view lot)) (w (lot-wreck lot)))
                                         (cond ((not node) '())
                                               ((thing-eaten? (node-thing node)) => (lambda (since) (list (list i j k (age since)))))
                                               ((and w (> (wreck-broken w) 0)) (list (append (list i j k (age (wreck-hit-at w))) (wreck-runs w))))
                                               (else '())))))))))))))
    ;; Does it to a planet made afresh. What doesn't fit, as in a file that was tampered with, is skipped.
    (define (damage-world! world damage now)
      (define (pick xs i) (and (exact-integer? i) (< -1 i (length xs)) (list-ref xs i)))
      (for-each
       (lambda (entry)
         (let*-values (((i j k age . runs) (apply values entry)))
           (let* ((town (pick (world-towns world) i)) (block (and town (planned? town) (pick (plan-blocks (town-plan! town)) j)))
                  (lot (and block (pick (block-lots block) k))) (since (- now age)))
             (cond ((and block (eqv? k -1)) (node-eat! (block-node world town block) since))
                   ((not lot) #f)
                   ((null? runs) (node-eat! (lot-node world town block lot) since))
                   (else
                    (let ((node (lot-node world town block lot)))
                      (when (and (node-breakable? node) (wreck-break-runs! (node-wreck! node) runs))
                        (node-broke! node since)
                        (wreck-healed-at-set! (node-wreck node) now))))))))
       damage))

    ;; Vectors from the middle of a box on a town's plan to its east and north sides, at `radius`.
    (define (box-axes town box radius)
      (let* ((x (* 0.5 (+ (box-x0 box) (box-x1 box)))) (y (* 0.5 (+ (box-y0 box) (box-y1 box))))
             (half (lambda (a b) (scale (add a (scale b -1.0)) (* 0.5 radius)))))
        (values (half (town-direction town (box-x1 box) y) (town-direction town (box-x0 box) y))
                (half (town-direction town x (box-y1 box)) (town-direction town x (box-y0 box))))))
    (define (node-axes node) (box-axes (vector-ref (node-plot node) 0) (vector-ref (node-plot node) 3) (node-radius node)))

    ;; Could a town have something to draw in this cell?
    (define (city-cell? world node)
      (and (pair? (node-towns node)) (plans? world) (<= (node-level node) (detail-level))))
    ;; What to draw in a cell, as a list of standing nodes for each of these: its own things, which stay when
    ;; it splits; those of the cells in it; small ones, which come and go; and blocks to draw as a whole.
    ;; Cells at least `whole` levels bigger than blocks show those as a whole.
    (define (city-cell-things world node whole-up)
      (define level (node-level node))
      (define own '()) (define near '()) (define small '()) (define whole '())
      (define (standing ns more) (let loop ((ns ns) (out more)) (cond ((null? ns) out) ((node-standing? (car ns)) (loop (cdr ns) (cons (car ns) out))) (else (loop (cdr ns) out)))))
      (define (details town block)
        (let loop ((ns (append (block-nodes world town block block-details) (block-nodes world town block block-marks))) (out '()))
          (cond ((null? ns) out) ((and (plot-in? node (car ns)) (node-standing? (car ns))) (loop (cdr ns) (cons (car ns) out))) (else (loop (cdr ns) out)))))
      (for-each
       (lambda (town)
         (call-with-values (lambda () (town-spot town (node-center node)))
           (lambda (x y)
             (for-each
              (lambda (block)
                (let ((mass (block-node world town block)))
                  (when (<= level (block-level))
                    (when (plot-in? node mass)
                      (if (and (>= (- (block-level) level) whole-up) (not (block-damaged? block)))
                          (begin (set! whole (cons mass whole))
                                 (when (block-tall? block)
                                   (set! near (standing (tall-ones (block-nodes world town block block-lots) mass) near))))
                          (let ((lots (cons mass (standing (block-nodes world town block block-lots) '()))))
                            (if (= level (block-level)) (set! own (append lots own)) (set! near (append lots near)))))))
                  (when (> level (block-level))
                    (let ((ds (details town block)))
                      (cond ((= level (+ 1 (block-level))) (set! small (append (visible-far ds) small)))
                            ((= level (detail-level)) (set! own (append ds own)))
                            (else (set! near (append ds near))))))))
              (if (> level (- (block-level) 3))
                  (plan-blocks-near (town-plan! town) x y x y (+ 40.0 (* 0.75 (cell-size level))))
                  (if (in-reach? node town) (plan-blocks (town-plan! town)) '()))))))
       (node-towns node))
      (values own near small whole))
    ;; Would its skyline look wrong as one box?
    (define (block-damaged? block)
      (and (block-filled? block)
           (not (and (block-view block) (thing-eaten? (node-thing (block-view block)))))
           (let loop ((ls (block-lots block)))
             (and (pair? ls) (or (and (lot-view (car ls)) (or (and (lot-wreck (car ls)) (> (wreck-broken (lot-wreck (car ls))) 0)) (thing-eaten? (node-thing (lot-view (car ls)))))) (loop (cdr ls)))))
           #t))
    (define (visible-far nodes)
      (let loop ((ns nodes) (out '())) (cond ((null? ns) out) ((memq (thing-kind (node-thing (car ns))) '(vent bin antenna)) (loop (cdr ns) out)) (else (loop (cdr ns) (cons (car ns) out))))))
    (define (in-reach? node town)
      (> (dot (node-center node) (town-up town)) (cos (min pi (+ (cell-reach (node-level node)) (acos (town-cosine town)))))))
    (define (tall-ones nodes mass)
      (let loop ((ns nodes) (out '()))
        (cond ((null? ns) out)
              ((> (thing-full-height (node-thing (car ns))) (* 1.3 (thing-full-height (node-thing mass)))) (loop (cdr ns) (cons (car ns) out)))
              (else (loop (cdr ns) out)))))

    ;; Everything a town has within `reach` meters of the line between two directions, standing or eaten:
    ;; buildings, and small things if `small?`. If `whole?`, blocks come as one thing each, with only what
    ;; stands tall in them on its own.
    (define (town-things world from to reach small? whole?)
      (define out '())
      (define (near? node x0 y0 x1 y1)
        (let ((b (vector-ref (node-plot node) 3)))
          (and (<= (- (box-x0 b) reach) (max x0 x1)) (>= (+ (box-x1 b) reach) (min x0 x1))
               (<= (- (box-y0 b) reach) (max y0 y1)) (>= (+ (box-y1 b) reach) (min y0 y1)))))
      (define (look-in! town)
        (call-with-values (lambda () (town-spot town from))
          (lambda (x0 y0)
            (call-with-values (lambda () (town-spot town to))
              (lambda (x1 y1)
                (define (take! nodes) (for-each (lambda (n) (when (near? n x0 y0 x1 y1) (set! out (cons n out)))) nodes))
                (for-each
                 (lambda (block)
                   (let ((mass (block-node world town block)))
                     (if whole?
                         (begin (when (block-mass block) (take! (list mass)))
                                (when (block-tall? block) (take! (tall-ones (block-nodes world town block block-lots) mass))))
                         (begin (take! (block-nodes world town block block-lots))
                                (when small? (take! (block-nodes world town block block-details)))))))
                 ;; Piers and ships reach out of their blocks.
                 (plan-blocks-near (town-plan! town) x0 y0 x1 y1 (+ reach (if (< (min y0 y1) -1060.0) 110.0 2.0)))))))))
      (cond ((not (plans? world)) #f)
            ((< reach 150.0) (let ((town (town-around world from))) (when town (look-in! town))))
            (else
             (for-each (lambda (town) (when (> (dot from (town-up town)) (cos (min pi (/ (+ reach (reach-of (town-radius town))) (planet-radius))))) (look-in! town)))
                       (world-towns world))))
      out)

    ;; The nearest wall in a town within `reach` meters of `up`: #(distance way roof node), where `way` is the
    ;; unit direction the wall faces and `roof` is how far its roof is from the planet's center. The distance
    ;; is negative inside. Returns #f if there is none. What has been eaten has no walls. Of a building with
    ;; holes only the parts `at` this far from the planet's center count, or those on the ground if left out.
    (define (wall-near world up reach . opt-at)
      (let ((town (and (plans? world) (town-around world up))))
        (and town
             (call-with-values (lambda () (town-spot town up))
               (lambda (x y)
                 (let* ((plan (town-plan! town))
                        (w (nearest-wall plan x y reach
                                         (lambda (lot)
                                           (let ((n (lot-view lot)))
                                             (cond ((not n) (lot-height lot))
                                                   ((thing-eaten? (node-thing n)) #f)
                                                   ((and (lot-wreck lot) (> (wreck-broken (lot-wreck lot)) 0)) (wall-parts n (if (pair? opt-at) (- (car opt-at) (node-radius n)) 0.0)))
                                                   (else (thing-height (node-thing n)))))))))
                   (and w
                        (let* ((lot (vector-ref w 4))
                               (node (or (lot-view lot) (lot-node world town (lot-block plan lot) lot)))
                               (way (add (scale (town-east town) (vector-ref w 1)) (scale (town-north town) (vector-ref w 2)))))
                          (vector (vector-ref w 0) (normalize (add way (scale up (- (dot way up)))))
                                  (if (lot-wreck lot) (+ (node-radius node) (- (vector-ref w 3) (lot-base lot))) (roof-radius node)) node)))))))))
    ;; Whether nothing stands between two points that aren't far apart. In a town that is its buildings, holes and all,
    ;; and elsewhere the ground.
    (define (sight-clear? world from to)
      (let* ((town (and (plans? world) (town-around world (normalize to)))) (foot (if town (+ (planet-radius) (town-level town) kerb) 0.0)) (high (lambda (p) (- (sqrt (dot p p)) foot))))
        (if town
            (let-values (((x0 y0) (town-spot town (normalize from))) ((x1 y1) (town-spot town (normalize to))))
              (plan-sight? (town-plan! town) x0 y0 (high from) x1 y1 (high to) lot-solids))
            (let loop ((i 1))
              (or (= i 6)
                  (let ((p (add (scale from (- 1.0 (/ i 6.0))) (scale to (/ i 6.0)))))
                    (and (> (sqrt (dot p p)) (terrain-radius world (normalize p))) (loop (+ i 1)))))))))
    ;; What is left of a lot, as (box low . high) in meters above the pavement.
    (define (lot-solids lot)
      (let ((n (lot-view lot)) (w (lot-wreck lot)))
        (cond ((and n (thing-eaten? (node-thing n))) '())
              ((and w (> (wreck-broken w) 0)) (map (lambda (p) (cons (part-box w p) (cons (part-low w p) (+ (part-low w p) (part-tall w p))))) (wreck-parts w)))
              (else (list (cons (lot-box lot) (cons 0.0 (if n (thing-height (node-thing n)) (lot-height lot)))))))))
    (define (wall-parts node z)
      (let ((w (node-wreck node)))
        (let loop ((ps (wreck-parts w)) (out '()))
          (cond ((null? ps) out)
                ((<= (part-low w (car ps)) z (+ (part-low w (car ps)) (part-tall w (car ps))))
                 (loop (cdr ps) (cons (cons (part-box w (car ps)) (+ (part-low w (car ps)) (part-tall w (car ps)))) out)))
                (else (loop (cdr ps) out))))))
    (define (lot-standing? lot) (or (not (lot-view lot)) (not (thing-eaten? (node-thing (lot-view lot))))))
    (define (lot-block plan lot)
      (let loop ((bs (plan-blocks plan))) (if (and (block-filled? (car bs)) (memq lot (block-lots (car bs)))) (car bs) (loop (cdr bs)))))

    ;; How wide a thing's top is, compared with its foot.
    (define (thing-taper t)
      (case (thing-kind t) ((rock) 0.45) ((dome) 0.5) ((spire) 0.3) ((antenna crystal mast hair) 0.15) ((ruin) 0.7) (else 1.0)))

    (define domes '#(#(226 230 236) #(198 206 216) #(214 206 190)))
    (define coats '#(#(240 236 226) #(120 78 52) #(48 44 44)))

    ;; What stands on a cell: (thing kind chance width height color) is #f unless `roll` is under `chance`, which is for
    ;; the tuned planet. Widths are as in the record above.
    (define (thing-maker roll)
      (let ((spread (wider)) (size (natural-size)))
        (lambda (kind chance width height color)
          (and (< roll (/ chance (square spread)))
               (%make-thing kind (* width (if (memq kind '(tree cow beast)) size spread)) (* size height) (* size height) color #f)))))
    ;; `vary`, from 0 to 1, picks sizes and colors.
    (define (between vary lo hi) (+ lo (* vary (- hi lo))))
    (define (pick vary colors) (vector-ref colors (exact (floor (* vary (vector-length colors))))))
    ;; The tuned planet's level with cells about this size.
    (define (tuned-size level) (- level (deeper)))

    ;; The animals of bigger planets, from as small as a cow is on Home to as tall as the trees. `share` multiplies
    ;; how many there are.
    (define hides '#(#(150 104 84) #(108 96 128) #(176 148 96) #(92 124 116)))
    (define (beast level roll vary share)
      (define (one chance lo hi)
        (let ((tall (between vary lo hi))) ((thing-maker roll) 'beast (* share chance) (* 0.45 tall) tall (pick vary hides))))
      (case (tuned-size level)
        ((5) (one 0.02 25.0 45.0)) ((6) (one 0.035 12.0 22.0)) ((7) (one 0.05 6.0 11.0)) ((8) (one 0.07 3.0 5.5)) ((9) (one 0.16 1.5 2.6))
        (else #f)))
    ;; In the water: more of them, and on ocean planets reefs that break the surface.
    (define corals '#(#(232 120 110) #(238 178 92) #(168 108 190) #(96 196 178)))
    (define (make-sea-thing world level roll vary)
      (define (reef chance lo hi) ((thing-maker roll) 'crystal chance 0.5 (between vary lo hi) (pick vary corals)))
      (or (beast level roll vary 1.3)
          (and (eq? (world-theme world) 'ocean)
               (case (tuned-size level)
                 ((4) (reef 0.06 60.0 140.0)) ((5) (reef 0.10 36.0 80.0))
                 ((6) (reef 0.14 16.0 36.0)) ((7) (reef 0.18 7.0 15.0)) ((8) (reef 0.22 3.0 7.0))
                 (else #f)))))

    (define (make-thing world level roll town? climate varying)
      (define size (tuned-size level))
      (define thing (thing-maker roll))
      (define (vary lo hi) (between varying lo hi))
      (define (look i) (vector-ref (world-look world) i))
      (define theme (world-theme world))
      (define big (big?))
      (define across-cell (/ (cell-size level) (natural-size)))
      (define (boulder chance) (thing 'rock chance 0.55 (* 0.4 (vary 0.6 1.2) across-cell) (look 14)))
      (or
       (and big (not town?) (beast level roll varying 1.0))
       (cond
        ((and town? big (eq? theme 'ocean)) ; a city of domes and masts, for others to find older than it looks
         (case size
           ((4) (thing 'dome 0.10 0.7 (vary 60.0 110.0) (pick varying domes)))
           ((5) (or (thing 'antenna 0.16 0.16 (vary 60.0 130.0) (pick varying domes)) (thing 'dome 0.30 0.7 (vary 30.0 50.0) (pick varying domes))))
           ((6) (thing 'dome 0.40 0.7 (vary 16.0 26.0) (pick varying domes)))
           ((7) (thing 'dome 0.45 0.7 (vary 8.0 13.0) (pick varying domes)))
           ((8) (thing 'dome 0.40 0.65 (vary 4.0 6.5) (pick varying domes)))
           (else (beast level roll varying 1.0))))
        ((and town? big) ; nobody has lived here for a long time
         (let ((ruin (lambda (chance lo hi) (thing 'ruin chance 0.5 (vary lo hi) (look 1)))))
           (case size
             ((4) (ruin 0.12 80.0 160.0))
             ((5) (ruin 0.22 50.0 120.0))
             ((6) (ruin 0.32 20.0 55.0))
             ((7) (ruin 0.36 8.0 20.0))
             ((8) (ruin 0.36 4.0 8.0))
             (else (beast level roll varying 1.0)))))
        (town? ; a research base, on the moon
         (case size
           ((5) (thing 'antenna 0.20 0.16 (vary 60.0 110.0) (pick varying domes)))
           ((6) (or (thing 'antenna 0.10 0.14 (vary 30.0 55.0) (pick varying domes))
                    (thing 'dome 0.40 0.7 (vary 16.0 26.0) (pick varying domes))))
           ((7) (thing 'dome 0.45 0.7 (vary 8.0 13.0) (pick varying domes)))
           ((8) (thing 'dome 0.40 0.65 (vary 4.0 6.5) (pick varying domes)))
           ((9) (thing 'car 0.14 0.32 1.7 (pick varying domes)))
           (else #f)))
        ((eq? theme 'moon)
         (case size
           ((5 6 7 8) (boulder 0.08))
           ((9) (boulder 0.15))
           (else #f)))
        ((eq? theme 'ocean) ; a few palms and rocks
         (case size
           ((4 5) (boulder 0.05))
           ((6) (thing 'tree 0.06 9.0 (vary 18.0 28.0) (look 11)))
           ((7) (or (boulder 0.05) (thing 'tree 0.14 4.6 (vary 10.0 15.0) (look 10))))
           ((8) (or (boulder 0.05) (thing 'tree 0.14 2.6 (vary 4.0 7.0) (look 9))))
           ((9) (boulder 0.10))
           (else #f)))
        ((eq? theme 'living) ; hair, and lumps in the skin
         (let ((hair (lambda (chance width lo hi) (thing 'hair (* (if (< climate -0.45) 2.0 1.0) chance) width (vary lo hi) (look 10)))))
           (case size
             ((4) (or (hair 0.06 0.10 90.0 180.0) (boulder 0.12)))
             ((5) (or (hair 0.12 0.12 45.0 95.0) (boulder 0.16)))
             ((6) (or (hair 0.14 0.14 20.0 45.0) (boulder 0.18)))
             ((7) (or (hair 0.16 0.16 9.0 20.0) (boulder 0.20)))
             ((8) (or (hair 0.18 0.18 4.0 9.0) (boulder 0.22)))
             ((9) (boulder 0.12))
             (else #f))))
        ((memq theme '(volcanic glacial))
         ;; Spires crowd together where a temperate planet has forest: ashfields and ice.
         (let* ((bare? (< climate -0.45)) (more (if bare? 2.0 1.0))
                (spike (lambda (chance lo hi)
                         (if (eq? theme 'volcanic)
                             (thing 'spire (* more chance) 0.34 (vary lo hi) (look 14))
                             (thing 'crystal (* more chance) 0.3 (vary lo hi) (look 13)))))
                (tree (lambda (chance width lo hi i)
                        (and (not bare?) (thing 'tree chance width (vary lo hi) (look i))))))
           (case size
             ((4) (or (spike 0.05 80.0 170.0) (boulder 0.10)))
             ((5) (or (spike 0.05 40.0 90.0) (tree 0.12 17.0 34.0 50.0 12)))
             ((6) (or (spike 0.06 20.0 45.0) (tree 0.14 9.0 18.0 28.0 11)))
             ((7) (or (spike 0.07 9.0 20.0) (tree 0.17 4.6 10.0 15.0 10)))
             ((8) (or (spike 0.07 4.0 9.0) (tree 0.18 2.6 4.0 7.0 9)))
             ((9) (boulder 0.12))
             (else #f))))
        ((> climate 0.55) ; desert
         (case size
           ((4) (thing 'rock 0.10 0.6 (vary 60.0 150.0) (look 13)))
           ((2 3 5 6 7) (thing 'rock 0.10 0.55 (* 0.4 (vary 0.6 1.2) across-cell) (look 13)))
           ((8) (thing 'tree 0.15 1.6 (vary 3.0 6.0) (look 8)))
           ((9) (and (not big) (thing 'cow 0.16 1.3 2.2 #(214 170 110))))
           (else #f)))
        (else
         (let ((forest (if (< climate -0.45) 2.2 1.0)))
           (case size
             ;; Only planets wider than 2 km have the first of these.
             ((2 3) (boulder 0.07))
             ((4) (thing 'rock 0.07 0.6 (vary 60.0 150.0) (look 14)))
             ((5) (thing 'tree (* forest 0.10) 17.0 (vary 34.0 50.0) (look 12)))
             ((6) (thing 'tree (* forest 0.13) 9.0 (vary 18.0 28.0) (look 11)))
             ((7) (thing 'tree (* forest 0.17) 4.6 (vary 10.0 15.0) (look 10)))
             ((8) (thing 'tree (* forest 0.18) 2.6 (vary 4.0 7.0) (look 9)))
             ((9) (and (not big) (thing 'cow 0.20 1.3 2.2 (pick varying coats))))
             (else #f)))))))))
