;; Orthographic globe minimap projection, seeded landmarks, biomes, and minimap markers.
;; All directions are unit vectors #(x y z) on the sphere, matching (kaiju sphere) and (kaiju world).
(define-library (kaiju map)
  (export globe-project globe-unproject
          surface-angle surface-distance
          planet-landmarks landmark-ids landmark-kinds landmark-quest-kind
          make-landmark landmark? landmark-id landmark-name landmark-kind landmark-up
          landmark-discovered? landmark-discovered-set!
          discover-nearby! discovered-landmarks nearest-landmark
          biome-at biome-color
          minimap-markers
          marker? marker-kind marker-subkind marker-label
          marker-x marker-y marker-visible? marker-clamped?
          marker-discovered? marker-angle)
  (import (scheme base) (scheme inexact) (kaiju sphere) (kaiju world))
  (begin
    ;; -- Helpers -----------------------------------------------------------------------------

    (define (clamp x lo hi) (max lo (min hi x)))

    (define (safe-normalize v)
      (and v
           (>= (dot v v) 1e-18)
           (normalize v)))

    (define (surface-angle a b)
      (let ((ua (safe-normalize a)) (ub (safe-normalize b)))
        (if (and ua ub)
            (let ((c (cross ua ub)))
              (atan (sqrt (dot c c)) (dot ua ub)))
            0.0)))

    (define (surface-distance a b radius)
      (* (inexact radius) (surface-angle a b)))

    (define (normalize-planet idx)
      (modulo (exact (round idx)) 6))

    ;; -- Orthographic globe projection -------------------------------------------------------

    ;; Projects world direction or position `point` onto the unit disc centered at `frame`.
    ;; Returns #(x y visible?) where x is right, y is ahead, both in [-1.0, 1.0], and visible?
    ;; is #t on the front hemisphere.
    (define (globe-project frame point)
      (let ((d (safe-normalize point)))
        (if (not d)
            (vector 0.0 0.0 #f)
            (let ((x (clamp (dot d (frame-right frame)) -1.0 1.0))
                  (y (clamp (dot d (frame-ahead frame)) -1.0 1.0))
                  (z (dot d (frame-up frame))))
              (vector x y (>= z 0.0))))))

    ;; Maps normalized disc coordinates (x, y) back to a unit direction on the front hemisphere,
    ;; or #f if outside the unit disc.
    (define (globe-unproject frame x y)
      (let ((r2 (+ (* x x) (* y y))))
        (if (> r2 1.0)
            #f
            (let ((z (sqrt (max 0.0 (- 1.0 r2)))))
              (normalize
               (add (scale (frame-right frame) x)
                    (add (scale (frame-ahead frame) y)
                         (scale (frame-up frame) z))))))))

    ;; -- Seeded landmarks per planet ---------------------------------------------------------

    (define-record-type <landmark>
      (%make-landmark id name kind up discovered?)
      landmark?
      (id landmark-id)
      (name landmark-name)
      (kind landmark-kind)
      (up landmark-up)
      (discovered? landmark-discovered? landmark-discovered-set!))

    (define (make-landmark id name kind up discovered?)
      (%make-landmark id name kind (or (safe-normalize up) #(0.0 1.0 0.0)) (and discovered? #t)))

    (define (landmark-catalog planet-idx)
      (case (normalize-planet planet-idx)
        ((1)
         '((obsidian-gate "Obsidian Gate" gate)
           (magma-well "Magma Well" volcano)
           (ash-citadel "Ash Citadel" citadel)
           (glass-arch "Glass Arch" arch)
           (rival-ridge "Rival Ridge" ridge)
           (basalt-basin "Basalt Basin" basin)))
        ((2)
         '((frozen-citadel "Frozen Citadel" citadel)
           (glacier-vault "Glacier Vault" vault)
           (aurora-spire "Aurora Spire" spire)
           (ice-trench "Ice Trench" trench)
           (polar-beacon "Polar Beacon" beacon)
           (rim-overlook "Rim Overlook" overlook)))
        ((3)
         '((tranquility-crater "Tranquility Crater" basin)
           (helios-array "Helios Array" array)
           (dust-monolith "Dust Monolith" monolith)
           (rim-observatory "Rim Observatory" overlook)
           (basalt-trench "Basalt Trench" trench)
           (seed-lander "Seed Lander" nest)))
        ((4)
         '((coral-citadel "Coral Citadel" citadel)
           (trench-gate "Trench Gate" gate)
           (archipelago-spire "Archipelago Spire" spire)
           (salt-basin "Salt Basin" basin)
           (beacon-atoll "Beacon Atoll" beacon)
           (pelagic-vault "Pelagic Vault" vault)))
        ((5)
         '((first-lid "First Lid" ridge)
           (second-lid "Second Lid" ridge)
           (slow-pulse "Slow Pulse" basin)
           (long-tooth "Long Tooth" monolith)
           (open-pore "Open Pore" volcano)
           (empty-shells "Empty Shells" nest)))
        (else
         '((hatching-nest "Hatching Nest" nest)
           (grand-spire "Grand Spire" spire)
           (caldera "Caldera" volcano)
           (ancient-monolith "Ancient Monolith" monolith)
           (harbor-town "Harbor Town" town)
           (sunken-trench "Sunken Trench" trench)))))

    (define (landmark-ids planet-idx) (map car (landmark-catalog planet-idx)))
    (define (landmark-kinds planet-idx) (map (lambda (e) (list-ref e 2)) (landmark-catalog planet-idx)))
    ;; The world quest that waking one advances, or #f.
    (define (landmark-quest-kind kind)
      (cond ((memq kind '(monolith spire citadel gate vault)) 'ancient-monolith)
            ((memq kind '(forest nest town basin)) 'dying-forest)
            (else #f)))

    ;; Produces 6 deterministic, well-spaced landmarks on a planet using a seeded rotated
    ;; octahedron with bounded tangent jitter (< 0.25 rad), guaranteeing > 1.07 rad separation.
    (define (planet-landmarks seed planet-idx radius)
      (let* ((s (exact (round seed)))
             (p (normalize-planet planet-idx))
             (_r (max 1.0 (inexact radius)))
             (z (- (* 2.0 (hash s p 10 1)) 1.0))
             (a (* 2.0 pi (hash s p 10 2)))
             (rr (sqrt (max 0.0 (- 1.0 (* z z)))))
             (b0 (vector (* rr (cos a)) z (* rr (sin a))))
             (ref (if (< (abs (vector-ref b0 1)) 0.9) #(0.0 1.0 0.0) #(1.0 0.0 0.0)))
             (base-fr (frame-turn (make-frame b0 ref) (* 2.0 pi (hash s p 11))))
             (axes (list (frame-up base-fr)
                         (scale (frame-up base-fr) -1.0)
                         (frame-ahead base-fr)
                         (scale (frame-ahead base-fr) -1.0)
                         (frame-right base-fr)
                         (scale (frame-right base-fr) -1.0)))
             (entries (landmark-catalog p)))
        (let loop ((k 0) (ds axes) (es entries) (out '()))
          (if (or (null? ds) (null? es))
              (reverse out)
              (let* ((d (car ds))
                     (entry (car es))
                     (ref-k (if (< (abs (vector-ref d 1)) 0.9) #(0.0 1.0 0.0) #(1.0 0.0 0.0)))
                     (fr-k (make-frame d ref-k))
                     (ang (* 2.0 pi (hash s p (+ 20 k) 1)))
                     (jit (* 0.25 (hash s p (+ 20 k) 2)))
                     (up (frame-up (frame-walk fr-k (cos ang) (sin ang) jit))))
                (loop (+ k 1)
                      (cdr ds)
                      (cdr es)
                      (cons (make-landmark (car entry) (cadr entry) (list-ref entry 2) up #f)
                            out)))))))

    ;; Marks undiscovered landmarks within `max-angle` radians of `up` as discovered.
    ;; Returns the newly discovered landmarks in original order.
    (define (discover-nearby! landmarks up max-angle)
      (let ((u (safe-normalize up)))
        (if (or (not u) (< max-angle 0.0) (null? landmarks))
            '()
            (let loop ((ls landmarks) (found '()))
              (if (null? ls)
                  (reverse found)
                  (let ((lm (car ls)))
                    (if (and (not (landmark-discovered? lm))
                             (<= (surface-angle (landmark-up lm) u) max-angle))
                        (begin
                          (landmark-discovered-set! lm #t)
                          (loop (cdr ls) (cons lm found)))
                        (loop (cdr ls) found))))))))

    ;; Returns discovered landmarks preserving order.
    (define (discovered-landmarks landmarks)
      (let loop ((ls landmarks) (out '()))
        (cond ((null? ls) (reverse out))
              ((landmark-discovered? (car ls)) (loop (cdr ls) (cons (car ls) out)))
              (else (loop (cdr ls) out)))))

    ;; Returns the landmark closest to `up`, or #f when `landmarks` is empty.
    (define (nearest-landmark landmarks up)
      (if (null? landmarks)
          #f
          (let ((u (safe-normalize up)))
            (if (not u)
                (car landmarks)
                (let loop ((ls (cdr landmarks))
                           (best (car landmarks))
                           (best-dot (dot (landmark-up (car landmarks)) u)))
                  (if (null? ls)
                      best
                      (let* ((lm (car ls))
                             (d (dot (landmark-up lm) u)))
                        (if (> d best-dot)
                            (loop (cdr ls) lm d)
                            (loop (cdr ls) best best-dot)))))))))

    ;; -- Biome classification and palette ----------------------------------------------------

    (define (moisture-at u)
      (let ((x (vector-ref u 0)) (y (vector-ref u 1)) (z (vector-ref u 2)))
        (+ (* 0.50 (sin (+ (* 3.7 x) (* 2.3 y) (* 4.1 z) 0.4)))
           (* 0.35 (sin (+ (* -2.9 x) (* 4.7 y) (* 1.9 z) 1.7)))
           (* 0.15 (sin (+ (* 6.1 x) (* -3.1 y) (* -5.3 z) 2.9))))))

    ;; Classifies the biome at direction `up` on `world` for `planet-idx` (0 Home, 1 Ember, 2 Frost,
    ;; 3 Moon, 4 Pelagia, 5 the Sleeper). The Moon has no sea, so its low ground is crater floor.
    (define (biome-at world up planet-idx)
      (let* ((u (or (safe-normalize up) #(0.0 1.0 0.0)))
             (elev (/ (- (terrain-radius world u) (sea-radius)) (natural-size)))
             (lat (abs (vector-ref u 1)))
             (moist (moisture-at u))
             (p (normalize-planet planet-idx)))
        (cond ((= p 3)
               (cond ((>= elev 52.0) 'peak)
                     ((>= elev 28.0) 'highland)
                     ((< elev 10.0) 'crater)
                     (else 'plains)))
              ((<= elev 0.05) 'ocean)
              ((< elev 5.0) 'coast)
              ((>= elev 52.0) 'peak)
              ((= p 1)
               (cond ((>= elev 34.0) 'highland)
                     ((< moist 0.45) 'ashfield)
                     (else 'plains)))
              ((= p 2)
               (cond ((>= elev 34.0) 'highland)
                     ((or (> lat 0.55) (< moist 0.35)) 'glacier)
                     (else 'plains)))
              ((= p 5)
               (cond ((>= elev 34.0) 'highland)
                     ((< moist 0.1) 'forest)
                     (else 'plains)))
              ((= p 4)
               (cond ((> lat 0.9) 'glacier)
                     ((>= elev 34.0) 'highland)
                     ((< moist 0.2) 'forest)
                     (else 'plains)))
              (else
               (cond ((> lat 0.85) 'glacier)
                     ((>= elev 34.0) 'highland)
                     ((< moist 0.0) 'forest)
                     (else 'plains))))))

    ;; Returns #(r g b) integer color in [0, 255] harmonized with each planet's look palette.
    (define (biome-color biome planet-idx)
      (case (normalize-planet planet-idx)
        ((1)
         (case biome
           ((ocean)    #(96 58 140))
           ((coast)    #(226 170 120))
           ((plains)   #(186 104 72))
           ((forest)   #(60 150 144))
           ((highland) #(92 74 84))
           ((peak)     #(240 214 190))
           ((ashfield) #(150 62 60))
           ((glacier)  #(206 188 198))
           (else       #(128 128 128))))
        ((2)
         (case biome
           ((ocean)    #(24 78 96))
           ((coast)    #(176 196 204))
           ((plains)   #(208 220 230))
           ((forest)   #(110 132 168))
           ((highland) #(112 122 142))
           ((peak)     #(250 252 255))
           ((ashfield) #(96 104 118))
           ((glacier)  #(150 204 214))
           (else       #(128 128 128))))
        ((3)
         (case biome
           ((ocean)    #(58 62 72))
           ((coast)    #(156 152 146))
           ((plains)   #(134 136 142))
           ((forest)   #(84 88 98))
           ((highland) #(92 94 102))
           ((peak)     #(218 222 228))
           ((ashfield) #(104 102 104))
           ((glacier)  #(186 184 178))
           ((crater)   #(116 118 126))
           (else       #(128 128 128))))
        ((4)
         (case biome
           ((ocean)    #(24 88 142))
           ((coast)    #(82 184 182))
           ((plains)   #(54 150 114))
           ((forest)   #(32 118 98))
           ((highland) #(92 104 114))
           ((peak)     #(218 238 246))
           ((ashfield) #(96 118 128))
           ((glacier)  #(196 226 238))
           (else       #(128 128 128))))
        ((5)
         (case biome
           ((ocean)    #(70 26 52))
           ((coast)    #(190 138 124))
           ((plains)   #(176 112 108))
           ((forest)   #(142 80 92))
           ((highland) #(116 74 84))
           ((peak)     #(226 204 190))
           ((ashfield) #(104 58 76))
           ((glacier)  #(210 190 186))
           (else       #(128 128 128))))
        (else
         (case biome
           ((ocean)    #(46 104 158))
           ((coast)    #(214 196 140))
           ((plains)   #(102 150 72))
           ((forest)   #(52 104 58))
           ((highland) #(134 126 122))
           ((peak)     #(226 234 240))
           ((ashfield) #(108 92 88))
           ((glacier)  #(210 232 246))
           (else       #(128 128 128))))))

    ;; -- Minimap marker builder --------------------------------------------------------------

    (define-record-type <marker>
      (%make-marker kind subkind label x y visible? clamped? discovered? angle)
      marker?
      (kind marker-kind)
      (subkind marker-subkind)
      (label marker-label)
      (x marker-x)
      (y marker-y)
      (visible? marker-visible?)
      (clamped? marker-clamped?)
      (discovered? marker-discovered?)
      (angle marker-angle))

    (define (project-marker frame up kind subkind label discovered? clamp-back?)
      (and (safe-normalize up)
           (let* ((p (globe-project frame up))
                  (x (vector-ref p 0))
                  (y (vector-ref p 1))
                  (vis? (vector-ref p 2))
                  (ang (surface-angle (frame-up frame) up)))
             (cond (vis?
                    (%make-marker kind subkind label x y #t #f discovered? ang))
                   (clamp-back?
                    (let ((r (sqrt (+ (* x x) (* y y)))))
                      (if (> r 1e-9)
                          (%make-marker kind subkind label (/ x r) (/ y r) #f #t discovered? ang)
                          (%make-marker kind subkind label 0.0 1.0 #f #t discovered? ang))))
                   (else #f)))))

    ;; Builds projected minimap markers in painter's draw order:
    ;; front-hemisphere units, all landmarks (back clamped to unit rim), and rival if present.
    ;; After them come the places of missions, if there are any.
    (define (minimap-markers frame landmarks rival-up unit-ups . opt-mission-ups)
      (define (add-if m out) (if m (cons m out) out))
      (let* ((out '())
             (out (let loop ((us unit-ups) (acc out))
                    (if (null? us)
                        acc
                        (loop (cdr us)
                              (add-if (project-marker frame (car us) 'unit 'unit "" #t #f) acc)))))
             (out (let loop ((ls landmarks) (acc out))
                    (if (null? ls)
                        acc
                        (let ((lm (car ls)))
                          (loop (cdr ls)
                                (add-if (project-marker frame
                                                        (landmark-up lm)
                                                        'landmark
                                                        (landmark-kind lm)
                                                        (landmark-name lm)
                                                        (landmark-discovered? lm)
                                                        #t)
                                        acc))))))
             (out (if rival-up
                      (add-if (project-marker frame rival-up 'rival 'rival "RIVAL" #t #t) out)
                      out))
             (out (let loop ((us (if (pair? opt-mission-ups) (car opt-mission-ups) '())) (acc out))
                    (if (null? us) acc (loop (cdr us) (add-if (project-marker frame (car us) 'mission 'mission "MISSION" #t #t) acc))))))
        (reverse out)))))
