;; The scene: light, sky, planet, standing things, monuments, and asteroids. Included by main.scm, whose
;; state it reads.

(define cam #f) ; what the frame is drawn with, for putting HUD markers over the world
(define eye-radius 0.0)

(define (ed-text-cx str cx y scale r g b . opt-alpha)
  (km/text str (- cx (* 3.0 scale (string-length str))) y scale r g b (if (pair? opt-alpha) (car opt-alpha) 255)))

;; -- Light, sky, and haze --------------------------------------------------------------------------

(define (use-camera! c)
  (let ((eye (camera-eye c)) (f (camera-forward c)) (up (camera-up c)))
    (km/camera! (vector-ref eye 0) (vector-ref eye 1) (vector-ref eye 2) (vector-ref f 0) (vector-ref f 1) (vector-ref f 2)
                (* 2.0 (atan (/ (vector-ref c 14) (vector-ref c 12)))) (vector-ref up 0) (vector-ref up 1) (vector-ref up 2))))
;; It is always day where the kaiju is. The sun leans the same way as it walks, so shading holds still.
(define sun-lean '#(0.55 0.6 0.58))
(define (shine! up)
  (let ((s (add (scale up 0.75) (scale sun-lean 0.8))))
    (km/sun! (vector-ref s 0) (vector-ref s 1) (vector-ref s 2) 150 140 118)
    (km/ambient! 138 144 158)))

(define space-color '#(8 10 24))
(define (sky-color darkness)
  (let ((air (planet here 2)))
    (vector-map (lambda (a s) (exact (round (+ (* (- 1.0 darkness) (+ (* 0.55 a) 92.0)) (* darkness s))))) air space-color)))
(define haze-reach #f) ; how far away anything can be made out, in meters, or #f in space

;; Starts a frame: from here on, meshes can be drawn.
(define (begin-scene!)
  (let* ((altitude (- eye-radius (sea-radius))) (darkness (sky-darkness altitude)) (sky (sky-color darkness)))
    (set! haze-reach (haze-end altitude))
    (km/clear (vector-ref sky 0) (vector-ref sky 1) (vector-ref sky 2))
    (use-camera! cam)
    (shine! (sunny-side))
    (when haze-reach (km/haze! (* 0.12 haze-reach) haze-reach (vector-ref sky 0) (vector-ref sky 1) (vector-ref sky 2)))
    (when (> darkness 0.0) (draw-stars! darkness))
    (when (and (> darkness 0.5) (planet-in-view? cam) (planet-near?))
      (let ((r (* 1.025 (sea-radius))))
        (draw! planet-mesh (vector r 0.0 0.0) (vector 0.0 r 0.0) (vector 0.0 0.0 r) nowhere (planet here 2) 1.2
               (exact (round (* 90.0 (- darkness 0.5)))))))))

;; Behind everything, and further off than any world.
(define star-distance 1e11)
(define (draw-stars! darkness)
  (let ((eye (camera-eye cam)))
    (km/draw-mesh stars-mesh (list (vector-ref eye 0) (vector-ref eye 1) (vector-ref eye 2) 0 0 0 star-distance star-distance star-distance)
                  255 255 255 (exact (round (* 255 darkness))))))

;; -- The ground and what stands on it ---------------------------------------------------------------
;; Each chunk of ground being drawn has a view: its mesh, and copies of the things that stand there.
;; Both are made once and kept while the chunk is near.
;;   #(mesh near small small-copies step stamp fresh? born clutter own details)
;; `near`, `small-copies`, and `own` are lists of (mesh . copies). What is in `own` belongs to the chunk
;; itself and stays when it splits. `details` is how big street furniture was when they were made. The small things are the finest ones in the
;; chunk. They grow from nothing as it nears, a step at a time, so nothing pops into view. A chunk that
;; was made late starts them from nothing too.
(define near-depth 2)       ; levels of things in a chunk that are always there
(define grow-steps 10)
(define grow-frames 30)
(define (far-chunk) (* 300.0 (natural-size))) ; things in chunks wider than this many meters are drawn plainly
(define views '())          ; nodes that have one
(define viewed-world #f)    ; and the world they are in
(define view-count 0)
(define max-views 1100)
(define views-a-frame 2)    ; made per frame, so new ground doesn't stall one
(define view-budget 100000) ; unlimited for the first frame on a planet
(define view-stamp 0)

(define (forget-views!)
  (for-each (lambda (n) (km/free-mesh! (vector-ref (node-view n) 0)) (node-view-set! n #f)) views)
  (set! views '())
  (set! view-count 0)
  (set! view-budget 100000))
;; Frees the views that haven't been needed for a while.
(define (trim-views!)
  (when (and (> view-count max-views) (= 0 (modulo view-stamp 60)))
    (let loop ((ns views) (keep '()) (n 0))
      (cond ((null? ns) (set! views keep) (set! view-count n))
            ((< (vector-ref (node-view (car ns)) 5) (- view-stamp 120))
             (km/free-mesh! (vector-ref (node-view (car ns)) 0))
             (node-view-set! (car ns) #f)
             (loop (cdr ns) keep n))
            (else (loop (cdr ns) (cons (car ns) keep) (+ n 1)))))))

(define (make-view! node)
  (call-with-values (lambda () (chunk-shape world node))
    (lambda (positions normals colors)
      (let ((view (vector (km/create-mesh positions normals colors chunk-indices chunk-uvs ground-texture) '() '() '() -1 view-stamp #f
                          (if (> view-budget 1000) (- view-stamp grow-frames) view-stamp) #f '() 0)))
        (node-view-set! node view)
        (set! views (cons node views))
        (set! view-count (+ view-count 1))
        view))))

;; Something in this cell changed, so whatever shows it has to be made again.
(define (thing-changed! node)
  (unless (or yard (loose? node)) ; which are drawn afresh each frame
    (for-each (lambda (n) (when (node-view n) (vector-set! (node-view n) 6 #f))) (node-path world node))
    (for-each thing-changed! (node-props node))))

;; Copies on their way to the views, by mesh.
(define (put-copy! piles mesh copy)
  (let ((pile (assv mesh (cdr piles))))
    (if pile
        (set-cdr! pile (cons copy (cdr pile)))
        (set-cdr! piles (cons (list mesh copy) (cdr piles))))))

(define (furnish! node view)
  (let* ((size (cell-size (node-level node))) (far? (> size (far-chunk)))
         (up (node-center node)) (cleared (cleared-near up size)) (near (list 'near)) (own (list 'own)) (small '()))
    (chunk-things world node (+ near-depth 1)
                  (lambda (n down)
                    (unless (and (pair? cleared) (overgrown? n cleared))
                      (if (> down near-depth) (set! small (cons n small)) (copy-thing! (if (= down 0) own near) n 1.0 far?)))))
    (when (city-cell? world node)
      (let ((plain? (< (node-level node) (block-level))))
        (call-with-values (lambda () (city-cell-things world node (if (> detail-size 0.0) 1 2)))
          (lambda (mine others little whole)
            (for-each (lambda (n) (copy-plot! own n plain?)) mine)
            (for-each (lambda (n) (copy-plot! near n plain?)) others)
            (for-each (lambda (n) (copy-block! near n)) whole)
            (when (> detail-size 0.0) (set! small (append little small)))))))
    (vector-set! view 9 (cdr own))
    (vector-set! view 10 detail-size)
    (vector-set! view 1 (cdr near))
    (vector-set! view 2 small)
    (vector-set! view 4 -1)
    (vector-set! view 6 #t)))
(define (grow-small! node view step)
  (unless (= step (vector-ref view 4))
    (vector-set! view 4 step)
    (let ((grown (/ (inexact step) grow-steps)) (piles (list 'small)))
      (when (> step 0)
        (for-each (lambda (n) (if (node-plot n) (copy-detail! piles n (* grown (vector-ref view 10))) (copy-thing! piles n grown (> (cell-size (node-level node)) (far-chunk)))))
                  (vector-ref view 2))
        (when (= (node-level node) (deepest-chunk)) (copy-clutter! piles node view (* grown (clutter-size)))))
      (vector-set! view 3 (cdr piles)))))

;; The matrix for a mesh `wide` by `tall` by `deep` meters at the middle of a cell, turned with it and
;; then by `turn` radians, followed by its tint.
(define (standing-copy node p x y z tall color light)
  (append (transform x (scale y tall) z p) (list (tint color 0 light) (tint color 1 light) (tint color 2 light) 255)))
(define (cell-axes node)
  (let* ((up (node-center node)) (flat (lambda (v) (add v (scale up (- (dot v up))))))
         (a (node-direction node 0 0)) (b (node-direction node 1 0)) (c (node-direction node 1 1)) (d (node-direction node 0 1))
         (k (* 0.25 (planet-radius))))
    (values (flat (scale (minus (add b c) (add a d)) k)) (flat (scale (minus (add c d) (add a b)) k)))))
;; Where a thing's foot goes. What has been knocked down sinks into the ground.
(define (base-point node grown)
  (let ((t (node-thing node))) (scale (node-center node) (+ (node-radius node) (* grown (- (thing-height t) (thing-full-height t)))))))
(define (copy-thing! piles node grown far?)
  (call-with-values (lambda () (cell-axes node))
    (lambda (ex ez)
      (let* ((t (node-thing node)) (up (node-center node)) (kind (thing-kind t)) (full (thing-full-height t)) (color (thing-color t))
             (key (node-key node)) (roll (apply hash 77 key)) (light (+ 0.88 (* 0.2 roll)))
             (p (base-point node grown))
             (w (* grown (thing-width t)))
             (box! (lambda (mesh) (put-copy! piles mesh (standing-copy node p (scale ex w) up (scale ez w) (* grown full) color light))))
             (round! (lambda (mesh p radius tall color light)
                       (let* ((a (* 2.0 pi roll)) (x (normalize ex)) (z (cross x up)) (c (cos a)) (s (sin a)))
                         (put-copy! piles mesh (standing-copy node p (scale (add (scale x c) (scale z s)) radius) up
                                                              (scale (add (scale z c) (scale x (- s))) radius) tall color light))))))
        (case kind
          ((car) (box! car-mesh))
          ((dome) (box! dome-mesh))
          ((antenna) (box! mast-mesh))
          ((spire) (box! spire-mesh))
          ((crystal) (box! crystal-mesh))
          ((ruin) (box! ruin-mesh))
          ((hair) (box! hair-mesh))
          ((rock) (box! rock-mesh))
          ((tree)
           (let ((leaves (if far? far-leaves-mesh leaves-mesh)) (tall (* grown full)))
             (round! trunk-mesh p (* 0.12 w) (* 0.6 tall) '#(104 80 58) light)
             (round! leaves (add p (scale up (* 0.55 tall))) w (* 0.34 tall) color (* 0.92 light))
             (round! leaves (add p (scale up (* 0.84 tall))) (* 0.7 w) (* 0.22 tall) color (* 1.1 light))))
          ((beast) (round! beast-mesh p (* 1.1 w) (* grown full) color light))
          (else (round! cow-mesh p (* 0.9 w) (* grown full) color light)))))))

;; -- In towns
;; Lamps, cars, trees, and what is on the roofs shrink away as the kaiju grows from 30 to 50 m. Only a few
;; chunks a frame are made again for it.
(define detail-size 1.0)
(define (update-detail-size!)
  (set! detail-size (/ (round (* 10.0 (clamp (/ (- 50.0 camera-h) 20.0) 0.0 1.0))) 10.0))
  (set! resize-budget 4))
(define resize-budget 0)

;; A copy of `mesh`, two wide and deep and one tall, filling a thing's plot. Its x axis runs east and its
;; z axis south, or if `along?`, z runs along the longer side.
(define (copy-box! piles node mesh along? grown color light)
  (call-with-values (lambda () (node-axes node))
    (lambda (east north)
      (let* ((turn? (and along? (lot-east-west? (plot-lot node)))) (x (scale (if turn? north east) grown)) (z (scale (if turn? east north) (if turn? grown (- grown)))))
        (put-copy! piles mesh (standing-copy node (base-point node grown) x (node-center node) z (* grown (thing-full-height (node-thing node))) color light))))))
(define (light-of node) (+ 0.9 (* 0.16 (hash 77 (exact (floor (* 1e6 (+ 2.0 (vector-ref (node-center node) 0) (vector-ref (node-center node) 2)))))))))
(define pavement '#(172 170 164))
(define grass '#(112 150 82))
(define (copy-plot! piles node plain?)
  (let* ((lot (plot-lot node)) (t (node-thing node)))
    (cond ((not lot) (copy-pavement! piles node plain?))
          ((not (memq (lot-kind lot) '(building tank chimney crate crane pier ship wall spire mast))) (when (> detail-size 0.0) (copy-detail! piles node detail-size)))
          ((and (node-wreck node) (> (wreck-broken (node-wreck node)) 0)) (copy-wreck! piles node))
          (else (copy-box! piles node (lot-mesh lot (thing-full-height t) plain?) (memq (lot-kind lot) '(ship crate)) 1.0 (thing-color t) (light-of node))))))
(define (copy-detail! piles node grown)
  (let* ((kind (thing-kind (node-thing node))) (color (thing-color (node-thing node))))
    (when (> grown 0.0)
      (case kind
        ((tree) (copy-thing! piles node grown #f))
        ((lamp) (copy-box! piles node (vector-ref lamp-meshes (lot-style (plot-lot node))) #f grown color 1.0))
        (else (copy-box! piles node (detail-mesh kind) (memq kind '(car crossing dash)) grown color (if (memq kind '(crossing dash manhole)) 1.0 (light-of node))))))))
;; Slabs small enough to follow the curve of the planet.
(define (copy-pavement! piles node plain?)
  (define town (vector-ref (node-plot node) 0))
  (define (tiles! box lift color light)
    (let* ((wide (- (box-x1 box) (box-x0 box))) (deep (- (box-y1 box) (box-y0 box))) (most (if plain? 200.0 60.0))
           (nx (exact (ceiling (/ wide most)))) (ny (exact (ceiling (/ deep most)))) (w (/ wide nx)) (d (/ deep ny)) (r (+ (node-radius node) lift)))
      (do ((j 0 (+ j 1))) ((= j ny))
        (do ((i 0 (+ i 1))) ((= i nx))
          (let* ((x (+ (box-x0 box) (* w (+ i 0.5)))) (y (+ (box-y0 box) (* d (+ j 0.5)))) (up (town-direction town x y)))
            (call-with-values (lambda () (box-axes town (vector (- x (* 0.5 w)) (- y (* 0.5 d)) (+ x (* 0.5 w)) (+ y (* 0.5 d))) r))
              (lambda (east north) (put-copy! piles cube-mesh (standing-copy node (scale up (- r 3.0)) east up (scale north -1.0) 3.0 color light)))))))))
  (let ((lawn (block-lawn (plot-block node))))
    (tiles! (block-box (plot-block node)) 0.0 (if (and plain? lawn) grass pavement) 1.0)
    (when (and lawn (not plain?)) (tiles! lawn 0.03 grass 1.0))))
;; A block seen from so far away that its houses run together.
(define (copy-block! piles node)
  (let ((mass (block-mass (plot-block node))))
    (if (and mass (node-standing? node) (> (car mass) 3.0))
        (copy-box! piles node slab-mesh #f 0.94 (cdr mass) (light-of node))
        (copy-pavement! piles node #t))))

;; Grass and stones to stand next to. A kaiju 12 m tall has outgrown them.
(define clutter-patches 34)
(define (clutter-size) (clamp (/ (- 12.0 (/ camera-h (natural-size))) 6.0) 0.0 1.0))
(define (copy-clutter! piles node view grown)
  (when (> grown 0.0)
    (unless (vector-ref view 8) (vector-set! view 8 (clutter-in node)))
    (for-each (lambda (patch) ; #(mesh point x-axis up-axis z-axis . color)
                (put-copy! piles (vector-ref patch 0)
                           (append (transform (scale (vector-ref patch 2) grown) (scale (vector-ref patch 3) grown) (scale (vector-ref patch 4) grown) (vector-ref patch 1))
                                   (vector-ref patch 5))))
              (vector-ref view 8))))
(define (clutter-in node)
  (define key (node-key node))
  (define lush? (memq (world-theme world) '(temperate ocean)))
  (define (patch i)
    (let* ((d (node-direction node (apply hash 91 i key) (apply hash 92 i key))) (r (terrain-radius world d))
           (kind (ground-kind world node d r)) (roll (apply hash 93 i key)) (color (ground-color world node d r))
           (put (lambda (mesh wide tall light)
                  (call-with-values (lambda () (across d))
                    (lambda (x z)
                      (let ((c (* wide (cos (* 6.28 roll)))) (s (* wide (sin (* 6.28 roll)))))
                        (vector mesh (scale d r) (add (scale x c) (scale z s)) (scale d tall) (add (scale z c) (scale x (- s)))
                                (list (tint color 0 light) (tint color 1 light) (tint color 2 light) 255))))))))
      (cond ((memv kind '(0 8)) #f)
            ((and lush? (memv kind '(6 7))) (put tuft-mesh (+ 0.7 (* 0.7 roll)) (+ 0.22 (* 0.34 roll)) (+ 1.05 (* 0.3 roll))))
            ((< roll (if (= kind 1) 0.25 0.6)) (put pebbles-mesh 1.2 1.2 (+ 0.7 (* 0.5 roll))))
            (else #f))))
  (let loop ((i 0) (out '()))
    (if (= i clutter-patches) out
        (loop (+ i 1) (let ((p (patch i))) (if p (cons p out) out))))))

;; Nothing stands where a monument does, or it could be buried in a boulder too big to get past.
(define (cleared-near up size)
  (let loop ((lms (current-landmarks)) (out '()))
    (cond ((null? lms) out)
          ((< (meters-from up (landmark-up (car lms))) (+ size (monument-height))) (loop (cdr lms) (cons (landmark-up (car lms)) out)))
          (else (loop (cdr lms) out)))))
(define (overgrown? node cleared)
  (and (pair? cleared)
       (or (touching? node (car cleared) (* 0.5 (monument-height))) (overgrown? node (cdr cleared)))))

;; Could anything within `radius` of a point be on screen? The planes at the edges of the screen are
;; worked out once per camera, as (inward normal . distance), because this is asked a lot.
(define edges-cam #f)
(define edges '())
(define (screen-edges)
  (let* ((k (vector-ref cam 12)) (f (camera-forward cam)) (eye (camera-eye cam))
         (edge (lambda (axis half) (let ((n (normalize (add axis (scale f (/ half k)))))) (cons n (dot n eye))))))
    (append (map (lambda (axis half) (edge axis half))
                 (list (camera-right cam) (scale (camera-right cam) -1.0) (camera-up cam) (scale (camera-up cam) -1.0))
                 (list (vector-ref cam 13) (vector-ref cam 13) (vector-ref cam 14) (vector-ref cam 14)))
            (list (cons f (dot f eye))))))
(define (on-screen? p radius)
  (unless (eq? edges-cam cam)
    (set! edges-cam cam)
    (set! edges (screen-edges)))
  (let loop ((es edges))
    (or (null? es) (and (> (- (dot (caar es) p) (cdar es)) (- radius)) (loop (cdr es))))))
(define (chunk-point node) (scale (node-center node) (node-radius node)))
(define (chunk-seen? node)
  (let ((size (cell-size (node-level node)))) (on-screen? (chunk-point node) (+ (* 0.8 size) (min (* 180.0 (natural-size)) (* 2.5 size))))))

(define (draw-planet!)
  (define later '())
  (define (ready? node)
    (cond ((node-view node) #t)
          ((not (chunk-seen? node)) (set! later (cons node later)) #t)
          ((> view-budget 0) (set! view-budget (- view-budget 1)) (make-view! node) #t)
          (else #f)))
  (define (piles! piles) (for-each (lambda (pile) (km/draw-meshes (car pile) (cdr pile))) piles))
  (define (view-of node) ; ready to draw, or #f if it is out of sight
    (let ((view (node-view node)))
      (and view
           (begin
             (vector-set! view 5 view-stamp)
             (and (chunk-seen? node)
                  (begin
                    (when (and (city-cell? world node) (> resize-budget 0) (not (= detail-size (vector-ref view 10))))
                      (set! resize-budget (- resize-budget 1))
                      (vector-set! view 6 #f))
                    (unless (vector-ref view 6) (furnish! node view))
                    view))))))
  (unless (eq? viewed-world world)
    (forget-views!)
    (set! viewed-world world))
  (set! view-stamp (+ view-stamp 1))
  (update-detail-size!)
  ;; Everything else falls back on the biggest cells, so they always have to be there.
  (for-each (lambda (root) (unless (node-view root) (make-view! root))) (world-roots world))
  (visit-view world (camera-eye cam) haze-reach ready?
              (lambda (node grown)
                (let ((view (view-of node)))
                  (when view
                    (let ((p (chunk-point node)))
                      (km/draw-mesh (vector-ref view 0) (list (vector-ref p 0) (vector-ref p 1) (vector-ref p 2)))
                      (grow-small! node view (exact (round (* grow-steps (min grown (/ (- view-stamp (vector-ref view 7)) grow-frames))))))
                      (piles! (vector-ref view 9))
                      (piles! (vector-ref view 1))
                      (piles! (vector-ref view 3))))))
              ;; What stands on a cell too big to draw whole.
              (lambda (node)
                (when (or (node-thing node) (and (>= (node-level node) (block-level)) (city-cell? world node)))
                  (let ((view (view-of node))) (when view (piles! (vector-ref view 9)))))))
  ;; With time to spare, get the ground out of sight ready for turning around.
  (when (and (= view-budget views-a-frame) (pair? later))
    (make-view! (car (reverse later))))
  (set! view-budget views-a-frame)
  (when (= 0 (modulo view-stamp 60)) (trim-wreck-views!))
  (trim-views!))

;; -- In space ----------------------------------------------------------------------------------------

;; The world everything is measured from is drawn up close, chunk by chunk, and from further off as one ball. In between, the
;; ball fades in over it.
(define near-until 9.0) ; radii from its middle
(define (planet-near?) (or (not flight) (and (not (gone? here)) (not (and (feast-on? here) (world-open?))) (< (length-of (camera-eye cam)) (* near-until (planet-radius))))))
(define globes (make-vector (vector-length planets) #f))
(define (globe i)
  (or (vector-ref globes i) (begin (vector-set! globes i (globe-mesh (planet i 1) (+ 40 i))) (vector-ref globes i))))
(define (draw-worlds!)
  (each-world
   (lambda (i place radius)
     (let* ((p (from-home place)) (far (/ (length-of (minus p (camera-eye cam))) radius))
            (al (cond ((not (= i here)) 255) (flight (exact (round (* 254.0 (clamp (/ (- far 6.0) (- near-until 6.0)) 0.0 1.0))))) (else 0)))
            (dark (sky-darkness (- eye-radius (sea-radius)))))
       ;; From the ground, the sky hides the others.
       (when (and (> al 0) (> dark 0.5) (ball-in-view? cam p (* 2.0 radius)) (not (and (feast-on? i) (world-open?)))
                  (or (landable? i) (< (* far radius) (* 3e6 height)))) ; the far ones are lost among the stars until it has grown
         (let* ((size (* radius (if (= i here) 1.012 1.0))) (al (if (= al 254) 255 al)) (r (max size (/ (* 1.5 (length-of (minus p (camera-eye cam)))) (vector-ref cam 12)))))
           (km/draw-mesh (globe i) (list (vector-ref p 0) (vector-ref p 1) (vector-ref p 2) 0 0 0 r r r) 255 255 255 al)
           (draw-air! p r (planet i 2) (exact (round (* al 0.25))))))
       (when (> dark 0.5) (draw-planet-rings! i p radius)))))
  (when (and flight feast) (draw-feast!)))

;; The world being eaten: glowing cracks that spread over its crust, then the crust coming apart in pieces around the core,
;; and then the core on its way into the jaws.
(define (world-open?) (not (eq? 'crack (eat-step (feast-done)))))
(define crack-color '#(255 150 60))
(define core-color '#(255 206 110))
(define (draw-feast!)
  (let* ((i (feast-world)) (p (from-home (world-place i))) (radius (planet i 3)) (share (step-share (feast-done))) (step (eat-step (feast-done))) (still? (reduced-motion-on?))
         (glow (+ 1.15 (if still? 0.0 (* 0.15 (sin (* 4.0 now))))))
         (spot (lambda (k) (let* ((z (- 1.0 (/ (+ 1.0 (* 2.0 k)) 26.0))) (a (* 2.399963 k)) (flat (sqrt (- 1.0 (* z z))))) (vector (* flat (cos a)) z (* flat (sin a)))))))
    (if (eq? step 'crack)
        ;; They start where it is being hit.
        (let* ((out (normalize (minus (body-point) p))) (ways (+ 3 (exact (floor (* 9.0 share))))))
          (call-with-values (lambda () (across out))
            (lambda (a b)
              (do ((k 0 (+ k 1))) ((= k ways))
                (let* ((point (lambda (n) (let* ((far (* 0.2 n (+ 0.6 (* 0.8 (hash 83 i k))))) (turn (+ (* 2.399963 k) (* 0.9 (- (hash 87 i k n) 0.5)))))
                                            (add p (scale (add (scale out (cos far)) (scale (add (scale a (cos turn)) (scale b (sin turn))) (sin far))) (* 1.03 radius)))))))
                  (do ((n 0 (+ n 1))) ((>= n (+ 1.0 (* 9.0 share))))
                    (beam! (point n) (point (+ n 1)) (* radius (+ 0.012 (* 0.03 share))) crack-color glow 255)))))))
        (let* ((swallow? (eq? step 'swallow)) (core (* core-share radius (if swallow? (- 1.0 (* 0.8 share)) 1.0))))
          (ball! p core core-color glow 255)
          (ball! p (* (if swallow? 1.3 (- 2.4 (* 1.1 share))) core) crack-color glow 90)
          (do ((k 0 (+ k 1))) ((= k 26))
            (let* ((c (vector-ref (planet i 1) (list-ref '(3 5 7) (modulo k 3)))) (size (* radius (if swallow? 0.27 (- 0.42 (* 0.15 share)))))
                   (q (add p (scale (spot k) (* radius (if swallow? (+ 1.3 (* 0.3 share)) (+ 0.75 (* 0.55 share))))))) (spin (if still? 0.0 (* 0.1 now share))))
              (km/draw-mesh lump-mesh (list (vector-ref q 0) (vector-ref q 1) (vector-ref q 2) (* 1.3 k) (+ (* 0.7 k) spin) 0 size size size)
                            (vector-ref c 0) (vector-ref c 1) (vector-ref c 2))))
          (when (and swallow? (feast-working? step)) ; drawn into the jaws
            (beam! p (body-point) (* 0.5 core) core-color glow 170))))
    (when (and grip (feast-working? step)) (beam! (feast-surface) (body-point) (* 0.05 height) crack-color glow 160))))
(define (draw-air! p r color al) (when (> al 0) (km/draw-mesh planet-mesh (list (vector-ref p 0) (vector-ref p 1) (vector-ref p 2) 0 0 0 (* 1.05 r) (* 1.05 r) (* 1.05 r)) (vector-ref color 0) (vector-ref color 1) (vector-ref color 2) al)))

;; Some planets have rings of their own, seen from space.
(define (draw-planet-rings! i middle radius)
  (let ((color (body-ring-color (solar-body-ref (planet->solar-idx i)))) (al (exact (round (* 110 spaciness)))))
    (when (and color (> al 3) (ball-in-view? cam middle (* 2.0 radius)))
      (let ((at (lambda (i k)
                  (let ((a (* i (/ pi 24.0))) (r (* k radius))) (add middle (add (scale ring-one (* r (cos a))) (scale ring-two (* r (sin a)))))))))
        (do ((i 0 (+ i 1))) ((= i 48))
          (for-each (lambda (in out light)
                      (quad! (at i in) (at (+ i 1) in) (at (+ i 1) out) (at i out) color 1.0 (exact (round (* light al)))))
                    '(1.4 1.66 1.9) '(1.62 1.87 2.0) '(0.7 1.0 0.5)))))))
(define ring-one (normalize #(0.9 0.35 0.1)))
(define ring-two (normalize (cross ring-one #(0.2 1.0 0.3))))

(define ghost-color '#(150 210 255))
(define (draw-ghost! g)
  (let* ((al (exact (round (* 130 (max 0.0 (- 1.0 (/ (- now (vector-ref g 2)) ghost-seconds))))))) (fr (vector-ref g 1))
         (at (lambda (along side) (add (vector-ref g 0) (add (scale (frame-ahead fr) (* body-h along)) (scale (frame-right fr) (* body-h side)))))))
    (quad! (at 0.6 0.0) (at 0.05 -0.19) (at -0.75 0.0) (at 0.05 0.19) ghost-color 1.0 al)))

;; Specks that hang in space, so that swimming past them shows how fast it goes. The same ones come around again in every
;; box this many body heights wide.
(define speck-box 14.0)
(define speck-color '#(150 164 196))
(define (draw-specks!)
  (let* ((box (* speck-box height)) (at (flight-at flight)) (r (* 0.012 height))
         (around (lambda (i k) (let ((x (- (/ (vector-ref at k) box) (hash 61 i k)))) (* box (- (- (floor x) x) -0.5))))))
    (do ((i 0 (+ i 1))) ((= i 70))
      (let* ((d (vector (around i 0) (around i 1) (around i 2))) (edge (/ (length-of d) (* 0.5 box))))
        (when (< edge 1.0)
          (ball! (add (body-point) d) r speck-color 1.0 (exact (round (* 230 spaciness (- 1.0 (square edge)))))))))))

(define (draw-space!)
  (draw-specks!)
  (for-each draw-ghost! ghosts)
  (for-each draw-rock! rocks)
  (when held-rock (draw-rock! held-rock))
  (when space-enc (draw-space-encounter-body!))
  (when horror (draw-horror!))
  (let ((i (dive-target))) (when i (draw-dive-spot! i (dive-spot i)))))
;; Where a dive comes down: a ring on the ground, and a beam over it.
(define dive-color '#(255 214 90))
(define (draw-dive-spot! i up)
  (draw-spot! (add (from-home (world-place i)) (scale up (if (= i here) (terrain-radius world up) (planet i 3)))) up))
(define (draw-spot! foot up)
  (let* ((size (max (* 0.8 height) (/ 14.0 (max 1e-9 (px (project cam foot))))))
         (still? (reduced-motion-on?)))
    (call-with-values (lambda () (across up))
      (lambda (a b)
        (hoop! (add foot (scale up (* 0.3 size))) (scale a size) (scale b size) (* 0.14 size) dive-color 1.2 230)
        (beam! foot (add foot (scale up (* (if still? 2.0 (+ 2.0 (* 0.4 (sin (* 5.0 now))))) size))) (* 0.12 size) dive-color 1.2 150)))))

;; Streaks out past the edges of the screen, when it goes faster than plain strokes take it.
(define speed-line-color '#(196 224 255))
(define (draw-speed-lines!)
  (when (and (> (flight-speed flight) (* 1.4 (swim-speed (swim-skill) height (swim-mult) #f))) (not (reduced-motion-on?)))
    (let* ((w (inexact (km/width))) (h (inexact (km/height))) (x (* 0.5 w)) (y (* 0.5 h))
           (part (lambda (x) (- x (floor x)))))
      (do ((i 0 (+ i 1))) ((= i 28))
        (let* ((turn (* 2.0 pi (part (* 0.618034 i)))) (dx (cos turn)) (dy (sin turn))
               (t (part (+ (* 1.8 now) (* 0.754878 i))))
               (near (* w (+ 0.2 (* 0.4 t)))) (far (+ near (* w (+ 0.04 (* 0.1 t))))))
          (km/line (+ x (* near dx)) (+ y (* near dy)) (+ x (* far dx)) (+ y (* far dy)) (+ 1.0 (* 1.5 t))
                   (vector-ref speed-line-color 0) (vector-ref speed-line-color 1) (vector-ref speed-line-color 2)
                   (exact (round (* 130 (sin (* pi t)))))))))))

(define (rock-color r)
  (cond ((eq? 'them (rock-owner r)) '#(176 130 206))
        (else (case (rock-kind r) ((pebble) '#(236 196 96)) ((small) '#(166 140 116)) ((moon) '#(168 166 160)) ((debris) '#(150 122 106)) (else '#(112 106 128))))))
;; A lump that turns slowly, small ones faster. Moons are rounder. What a space kaiju hurled glows.
(define (draw-rock! r)
  (let* ((p (rock-point r)) (radius (rock-radius r)) (turn (/ height radius)) (seed (hash 17 (exact (floor (* 1000.0 turn))))) (c (rock-color r)))
    (when (ball-in-view? cam p (* 2.0 radius))
      (if (eq? 'moon (rock-kind r))
          (begin
            (ball! p radius c 1.0 255)
            (do ((i 0 (+ i 1))) ((= i 6)) ; craters
              (let* ((z (- (* 1.8 (hash 19 i 0)) 0.9)) (a (* 2.0 pi (hash 19 i 1))) (flat (sqrt (- 1.0 (* z z)))) (n (vector (* flat (cos a)) z (* flat (sin a)))))
                (ball! (add p (scale n (* 0.86 radius))) (* radius (+ 0.17 (* 0.14 (hash 19 i 2)))) '#(134 132 130) 1.0 255))))
          (km/draw-mesh lump-mesh (list (vector-ref p 0) (vector-ref p 1) (vector-ref p 2)
                                        (+ (* 6.0 seed) (* now 0.12 (min 3.0 turn))) (* 10.0 seed) (* now 0.05 (min 3.0 turn)) radius radius radius)
                        (vector-ref c 0) (vector-ref c 1) (vector-ref c 2)))
      (when (eq? 'them (rock-owner r))
        (beam! (minus p (scale (minus (rock-velocity r) (flight-velocity flight)) 0.2)) p (* 1.1 radius) '#(216 140 255) 1.2 150)
        (ball! p (* 1.25 radius) '#(110 70 140) 1.0 120)))))

;; -- Monuments at landmarks --------------------------------------------------------------------------

(define (landmark-point lm) (scale (landmark-up lm) (terrain-radius world (landmark-up lm))))
(define (monument-size-at p) (monument-size (max 1e-6 (px (project cam p))) 1e9 camera-h))
(define (monument-frame lm)
  (let ((up (landmark-up lm))) (make-frame up (if (< (abs (vector-ref up 1)) 0.9) #(0.0 1.0 0.0) #(1.0 0.0 0.0)))))
;; Turns monument units into points: x right, y ahead, z up.
(define (monument-space lm size)
  (let ((fr (monument-frame lm)) (foot (landmark-point lm)))
    (lambda (x y z)
      (add foot (add (scale (frame-up fr) (* z size)) (add (scale (frame-right fr) (* x size)) (scale (frame-ahead fr) (* y size))))))))

(define (monuments-in-view)
  (filter-list (lambda (lm)
                 (let ((p (landmark-point lm)))
                   (and (above-horizon? (camera-eye cam) (landmark-up lm) (- (sea-radius) (* 40.0 (natural-size))))
                        (or (not haze-reach) (< (length-of (minus p (camera-eye cam))) haze-reach))
                        (on-screen? p (* 2.5 (monument-size-at p))))))
               (current-landmarks)))
(define (draw-monuments!)
  (for-each (lambda (lm) (draw-monument! lm (monument-size-at (landmark-point lm)))) (monuments-in-view)))

(define (draw-monument! lm size)
  (let* ((up (landmark-up lm)) (at (monument-space lm size))
         (awake? (landmark-discovered? lm)) (pulse (wake-pulse lm)) (still? (reduced-motion-on?))
         (glow (monument-glow (landmark-kind lm) awake?))
         (throb (if (and awake? (not still?)) (+ 0.9 (* 0.2 (sin (* 3.0 now)))) 1.0))
         (paint (lambda (color) (if (eq? color 'glow) glow color)))
         (bright (lambda (color) (cond ((eq? color 'glow) throb) (awake? 1.05) (else 0.8)))))

    ;; Runes on all four sides: lines from (u v) to (u v), across and up each side.
    (define (draw-runes! x y w d z0 z1 taper)
      (for-each
       (lambda (sx sy)
         (let ((on (lambda (u v)
                     (let* ((k (* 1.01 (+ 1.0 (* v (- taper 1.0))))) (u (- (* 2.0 u) 1.0)))
                       (at (+ x (* w k (if (= sx 0.0) u sx))) (+ y (* d k (if (= sy 0.0) u sy))) (+ z0 (* v (- z1 z0))))))))
           (for-each (lambda (r) (beam! (on (list-ref r 0) (list-ref r 1)) (on (list-ref r 2) (list-ref r 3)) (* 0.022 size) glow throb 255))
                     '((0.3 0.80 0.7 0.80) (0.5 0.80 0.5 0.64) (0.3 0.52 0.7 0.42) (0.3 0.30 0.7 0.30) (0.3 0.30 0.3 0.18)))))
       '(0.0 0.0 1.0 -1.0) '(1.0 -1.0 0.0 0.0)))

    (define (draw-monument-box! x y w d z0 z1 taper color runes?)
      ;; The lowest parts reach into the slope they stand on.
      (when (= z0 0.0) (box-at! at (- x w) (+ x w) (- y d) (+ y d) -0.12 0.0 1.0 (paint color) (bright color) 255))
      (box-at! at (- x w) (+ x w) (- y d) (+ y d) z0 z1 taper (paint color) (bright color) 255)
      (when runes? (draw-runes! x y w d z0 z1 taper)))

    (define (draw-ball! x y z radius color cracked?)
      (let ((p (at x y z)) (r (* radius size)))
        (ball! p r (paint color) (bright color) 255)
        (when (and awake? (eq? color 'glow)) (ball! p (* 1.8 r) glow throb 60))
        (when cracked? ; all the way around
          (do ((i 0 (+ i 1))) ((= i 14))
            (let ((on (lambda (i) (let ((a (* i (/ pi 7.0))) (lift (if (odd? i) 0.16 -0.14)) (k 1.0))
                                    (at (+ x (* k radius (cos a) (cos lift))) (+ y (* k radius (sin a) (cos lift))) (+ z (* radius (sin lift))))))))
              (beam! (on i) (on (+ i 1)) (* 0.09 r) glow throb 255))))))

    (define (draw-pool! radius z color) (disc! (at 0.0 0.0 (+ z 0.02)) up (* radius size) (paint color) (bright color) 255))

    (define (draw-sweep! z)
      (when awake?
        (let* ((a (if still? 0.8 (* 0.9 now)))
               (end (lambda (off) (at (* 2.2 (cos (+ a off))) (* 2.2 (sin (+ a off))) (* 0.7 z)))))
          (tri! (at 0.0 0.0 z) (end -0.12) (end 0.12) glow 1.0 90))))

    (when pulse
      (let ((radius (if still? 0.8 (+ 0.5 (* 1.6 pulse)))) (al (exact (round (* 220.0 (- 1.0 pulse))))))
        (do ((i 0 (+ i 1))) ((= i 16))
          (let ((edge (lambda (i) (let ((a (* i (/ pi 8.0)))) (at (* radius (cos a)) (* radius (sin a)) 0.03)))))
            (beam! (edge i) (edge (+ i 1)) (* 0.03 size) glow 1.0 al)))))
    (for-each (lambda (part)
                (apply (case (car part) ((box) draw-monument-box!) ((ball) draw-ball!) ((pool) draw-pool!) (else draw-sweep!)) (cdr part)))
              (monument-parts (landmark-kind lm)))))

;; What the camera must stay out of: the big parts, as solids for (kaiju camera).
(define (monument-solids lm)
  (let ((at (monument-space lm (monument-height))))
    (let loop ((parts (monument-parts (landmark-kind lm))) (out '()))
      (if (null? parts)
          out
          (loop (cdr parts)
                (let ((p (car parts)))
                  (case (car p)
                    ((box)
                     (let* ((x (list-ref p 1)) (y (list-ref p 2)) (w (list-ref p 3)) (d (list-ref p 4)) (z0 (list-ref p 5)) (z1 (list-ref p 6))
                            (o (at 0.0 0.0 0.0))
                            (plane (lambda (n q) (cons n (dot n q)))) (way (lambda (x y z) (normalize (minus (at x y z) o)))))
                       (cons (hull (list (plane (way 0.0 0.0 1.0) (at x y z1)) (plane (way 0.0 0.0 -1.0) (at x y (- z0 0.12)))
                                         (plane (way 1.0 0.0 0.0) (at (+ x w) y z0)) (plane (way -1.0 0.0 0.0) (at (- x w) y z0))
                                         (plane (way 0.0 1.0 0.0) (at x (+ y d) z0)) (plane (way 0.0 -1.0 0.0) (at x (- y d) z0))))
                             out)))
                    ((ball) (cons (ball (at (list-ref p 1) (list-ref p 2) (list-ref p 3)) (* (monument-height) (list-ref p 4))) out))
                    (else out))))))))
