(import (scheme base) (scheme inexact) (check) (kaiju sphere) (kaiju world) (kaiju map)
        (rename (kaiju solar) (body-radius solar-body-radius)))

(define (fibonacci-directions count)
  (let ((golden (* pi (- 3.0 (sqrt 5.0)))))
    (let loop ((i 0) (out '()))
      (if (= i count)
          (reverse out)
          (let* ((y (- 1.0 (* (/ (+ i 0.5) count) 2.0)))
                 (r (sqrt (max 0.0 (- 1.0 (* y y)))))
                 (theta (* golden i)))
            (loop (+ i 1)
                  (cons (vector (* r (cos theta)) y (* r (sin theta))) out)))))))

(define (check-proj name expected-x expected-y expected-vis p)
  (check-near (string-append name " x") expected-x (vector-ref p 0))
  (check-near (string-append name " y") expected-y (vector-ref p 1))
  (check-equal (string-append name " vis") expected-vis (vector-ref p 2)))

(define (all-unique? xs)
  (let loop ((rest xs) (seen '()))
    (cond ((null? rest) #t)
          ((memq (car rest) seen) #f)
          (else (loop (cdr rest) (cons (car rest) seen))))))

(define (find-marker pred ms)
  (let loop ((rest ms))
    (cond ((null? rest) #f)
          ((pred (car rest)) (car rest))
          (else (loop (cdr rest))))))

(define (unit-radius x y)
  (sqrt (+ (* x x) (* y y))))

;; -- Orthographic projection and unprojection ------------------------------------------------

(define eq-frame (make-frame #(1.0 0.0 0.0) #(0.0 1.0 0.0)))
(define eq-right (frame-right eq-frame))
(define eq-ahead (frame-ahead eq-frame))
(define eq-up (frame-up eq-frame))

(check-proj "center" 0.0 0.0 #t (globe-project eq-frame eq-up))
(check-proj "equator ahead" 0.0 1.0 #t (globe-project eq-frame eq-ahead))
(check-proj "equator right" 1.0 0.0 #t (globe-project eq-frame eq-right))
(check-proj "equator back" 0.0 -1.0 #t (globe-project eq-frame (scale eq-ahead -1.0)))
(check-proj "equator left" -1.0 0.0 #t (globe-project eq-frame (scale eq-right -1.0)))
(check-proj "world-scaled point" 1.0 0.0 #t (globe-project eq-frame (scale eq-right 2000.0)))
(check-proj "antipode" 0.0 0.0 #f (globe-project eq-frame (scale eq-up -1.0)))
(check-proj "zero vector" 0.0 0.0 #f (globe-project eq-frame #(0.0 0.0 0.0)))

(let ((oblique (globe-project eq-frame (normalize (add (scale eq-up -0.5) (add (scale eq-right 0.6) (scale eq-ahead -0.3)))))))
  (check-false "oblique back point occluded" (vector-ref oblique 2))
  (check-true "oblique x in unit bounds" (<= -1.0 (vector-ref oblique 0) 1.0))
  (check-true "oblique y in unit bounds" (<= -1.0 (vector-ref oblique 1) 1.0))
  (check-true "oblique x positive" (> (vector-ref oblique 0) 0.0))
  (check-true "oblique y negative" (< (vector-ref oblique 1) 0.0)))

;; Pole frames project cleanly without singularity.
(let ((north (make-frame #(0.0 1.0 0.0) #(0.0 0.0 1.0)))
      (south (make-frame #(0.0 -1.0 0.0) #(1.0 0.0 0.0))))
  (check-proj "north pole center" 0.0 0.0 #t (globe-project north #(0.0 1.0 0.0)))
  (check-proj "south pole from north" 0.0 0.0 #f (globe-project north #(0.0 -1.0 0.0)))
  (check-proj "north equator ahead" 0.0 1.0 #t (globe-project north #(0.0 0.0 1.0)))
  (check-proj "south pole center" 0.0 0.0 #t (globe-project south #(0.0 -1.0 0.0)))
  (check-proj "north pole from south" 0.0 0.0 #f (globe-project south #(0.0 1.0 0.0))))

;; Unit-disc bounds across 200 directions on the sphere.
(let ((dirs (fibonacci-directions 200))
      (tilted (make-frame #(0.3 -0.8 0.5) #(1.0 0.2 0.1))))
  (for-each
   (lambda (d)
     (let* ((p (globe-project tilted d))
            (x (vector-ref p 0))
            (y (vector-ref p 1))
            (vis (vector-ref p 2)))
       (check-true "x within [-1, 1]" (and (>= x -1.0) (<= x 1.0)))
       (check-true "y within [-1, 1]" (and (>= y -1.0) (<= y 1.0)))
       (check-true "inside unit disc" (<= (+ (* x x) (* y y)) (+ 1.0 1e-9)))
       (check-equal "visible matches hemisphere" (>= (dot (frame-up tilted) d) 0.0) vis)))
   dirs))

;; globe-unproject round-trips interior points and rejects exterior points.
(for-each
 (lambda (xy)
   (let* ((u (globe-unproject eq-frame (car xy) (cadr xy)))
          (p (globe-project eq-frame u)))
     (check-true "unproject returned vector" (vector? u))
     (check-near "unproject unit length" 1.0 (dot u u))
     (check-near "round-trip x" (car xy) (vector-ref p 0))
     (check-near "round-trip y" (cadr xy) (vector-ref p 1))
     (check-true "round-trip visible" (vector-ref p 2))))
 '((0.0 0.0) (0.4 -0.5) (-0.6 0.6)))
(check-false "unproject rejects outside disc" (globe-unproject eq-frame 0.8 0.8))

;; -- Seeded landmarks per planet -------------------------------------------------------------

(define expected-names
  '(("Hatching Nest" "Grand Spire" "Caldera" "Ancient Monolith" "Harbor Town" "Sunken Trench")
    ("Obsidian Gate" "Magma Well" "Ash Citadel" "Glass Arch" "Rival Ridge" "Basalt Basin")
    ("Frozen Citadel" "Glacier Vault" "Aurora Spire" "Ice Trench" "Polar Beacon" "Rim Overlook")
    ("Tranquility Crater" "Helios Array" "Dust Monolith" "Rim Observatory" "Basalt Trench" "Seed Lander")
    ("Coral Citadel" "Trench Gate" "Archipelago Spire" "Salt Basin" "Beacon Atoll" "Pelagic Vault")
    ("First Lid" "Second Lid" "Slow Pulse" "Long Tooth" "Open Pore" "Empty Shells")))

(define (landmark-positions-equal? a b)
  (and (= (length a) (length b))
       (let loop ((xs a) (ys b))
         (or (null? xs)
             (and (eq? (landmark-id (car xs)) (landmark-id (car ys)))
                  (equal? (landmark-name (car xs)) (landmark-name (car ys)))
                  (eq? (landmark-kind (car xs)) (landmark-kind (car ys)))
                  (< (surface-angle (landmark-up (car xs)) (landmark-up (car ys))) 1e-9)
                  (loop (cdr xs) (cdr ys)))))))

(for-each
 (lambda (p-idx)
   (let ((lms (planet-landmarks 7 p-idx (* 2000.0 (+ p-idx 1)))))
     (check-equal "six landmarks" 6 (length lms))
     (check-equal "expected planet landmark names"
                  (list-ref expected-names p-idx)
                  (map landmark-name lms))
     (check-true "unique landmark ids" (all-unique? (map landmark-id lms)))
     (for-each
      (lambda (lm)
        (check-true "landmark predicate" (landmark? lm))
        (check-true "id is symbol" (symbol? (landmark-id lm)))
        (check-true "kind is symbol" (symbol? (landmark-kind lm)))
        (check-true "name non-empty string" (and (string? (landmark-name lm)) (> (string-length (landmark-name lm)) 0)))
        (check-near "landmark-up is unit vector" 1.0 (dot (landmark-up lm) (landmark-up lm)))
        (check-false "starts undiscovered" (landmark-discovered? lm)))
      lms)))
 '(0 1 2 3 4 5))

;; Determinism across seeds and planets.
(for-each
 (lambda (seed)
   (for-each
    (lambda (p-idx)
      (let ((a (planet-landmarks seed p-idx 2000.0))
            (b (planet-landmarks seed p-idx 2000.0)))
        (check-true "same seed and planet gives same landmarks" (landmark-positions-equal? a b))))
    '(0 1 2 3 4 5)))
 '(1 7 42))

;; Different seeds produce different placements on every planet.
(for-each
 (lambda (p-idx)
   (let ((a (planet-landmarks 7 p-idx 2000.0))
         (b (planet-landmarks 8 p-idx 2000.0)))
     (check-false "different seeds vary placement" (landmark-positions-equal? a b))))
 '(0 1 2 3 4 5))

;; Same seed across planets 0/1/2 yields distinct names and placements.
(let ((h (planet-landmarks 7 0 2000.0))
      (e (planet-landmarks 7 1 4000.0))
      (f (planet-landmarks 7 2 6000.0)))
  (check-false "home and ember differ" (landmark-positions-equal? h e))
  (check-false "ember and frost differ" (landmark-positions-equal? e f))
  (check-false "home and frost differ" (landmark-positions-equal? h f)))

;; Minimum pairwise spacing across seeds 1..10 and planets 0..5.
(do ((seed 1 (+ seed 1))) ((> seed 10))
  (for-each
   (lambda (p-idx)
     (let* ((radius (* 2000.0 (+ p-idx 1)))
            (lms (planet-landmarks seed p-idx radius)))
       (let outer ((xs lms))
         (when (pair? xs)
           (let ((a (landmark-up (car xs))))
             (for-each
              (lambda (other)
                (let ((b (landmark-up other)))
                  (check-true "pairwise angle >= 1.0 rad" (>= (surface-angle a b) 1.0))
                  (check-true "pairwise distance >= radius" (>= (surface-distance a b radius) radius))))
              (cdr xs)))
           (outer (cdr xs))))))
   '(0 1 2 3 4 5)))

;; -- Discovery transitions and nearest-landmark ----------------------------------------------

(check-false "nearest on empty list is #f" (nearest-landmark '() eq-up))
(let* ((lms (planet-landmarks 7 0 2000.0))
       (lm0 (list-ref lms 0))
       (lm2 (list-ref lms 2))
       (far-pos (frame-up (frame-walk (make-frame (landmark-up lm0) #(0.0 1.0 0.0)) 1.0 0.0 0.5)))
       (near-pos (frame-up (frame-walk (make-frame (landmark-up lm0) #(0.0 1.0 0.0)) 1.0 0.0 0.05))))
  (check-equal "none discovered initially" '() (discovered-landmarks lms))
  (for-each
   (lambda (lm)
     (check-equal "nearest at landmark is itself" (landmark-id lm) (landmark-id (nearest-landmark lms (landmark-up lm)))))
   lms)
  (check-equal "far position discovers nothing" '() (discover-nearby! lms far-pos 0.1))
  (check-equal "negative radius discovers nothing" '() (discover-nearby! lms (landmark-up lm0) -0.1))
  (check-equal "approaching lm0 discovers lm0" (list (landmark-id lm0)) (map landmark-id (discover-nearby! lms near-pos 0.15)))
  (check-true "lm0 marked discovered" (landmark-discovered? lm0))
  (check-equal "discovered list has length 1" 1 (length (discovered-landmarks lms)))
  (check-equal "repeating at same spot yields none" '() (discover-nearby! lms near-pos 0.15))
  (check-equal "approaching lm2 discovers lm2" (list (landmark-id lm2)) (map landmark-id (discover-nearby! lms (landmark-up lm2) 0.1)))
  (check-equal "discovered list has length 2" 2 (length (discovered-landmarks lms)))
  (check-equal "full globe sweep discovers remaining 4" 4 (length (discover-nearby! lms (landmark-up lm0) (+ pi 0.1))))
  (check-equal "all 6 discovered" 6 (length (discovered-landmarks lms))))

;; -- Biome classification and colors ---------------------------------------------------------

(define valid-biomes '(ocean coast plains forest highland peak ashfield glacier))
(define biome-samples (fibonacci-directions 300))

(define (survey-biomes p-idx radius)
  (use-planet-radius! radius)
  (let ((w (make-world 7 home-look))
        (seen '())
        (saw-low-coast 0)
        (saw-highland 0)
        (saw-peak 0))
    (for-each
     (lambda (u)
       (let ((b (biome-at w u p-idx))
             (elev (- (terrain-radius w u) (sea-radius)))
             (lat (abs (vector-ref u 1))))
         (check-true "biome is valid symbol" (and (memq b valid-biomes) #t))
         (unless (memq b seen) (set! seen (cons b seen)))
         (when (<= elev 0.05)
           (check-equal "low elev is ocean" 'ocean b))
         (when (and (> elev 0.05) (< elev 5.0))
           (set! saw-low-coast (+ saw-low-coast 1))
           (check-equal "low dry elev is coast" 'coast b))
         (when (>= elev 52.0)
           (set! saw-peak (+ saw-peak 1))
           (check-equal "high elev is peak" 'peak b))
         (when (and (>= elev 34.0) (< elev 52.0) (or (not (= p-idx 0)) (<= lat 0.85)))
           (set! saw-highland (+ saw-highland 1))
           (check-equal "mid-high elev is highland" 'highland b))))
     biome-samples)
    (check-true "sampled coast elevations" (> saw-low-coast 0))
    (check-true "sampled highland elevations" (> saw-highland 0))
    (check-true "sampled peak elevations" (> saw-peak 0))
    seen))

(let ((home-biomes (survey-biomes 0 2000.0))
      (ember-biomes (survey-biomes 1 4000.0))
      (frost-biomes (survey-biomes 2 6000.0)))
  (for-each (lambda (b) (check-true "home includes biome" (and (memq b home-biomes) #t)))
            '(ocean coast plains forest highland peak glacier))
  (check-false "home has no ashfield" (memq 'ashfield home-biomes))
  (for-each (lambda (b) (check-true "ember includes biome" (and (memq b ember-biomes) #t)))
            '(ocean coast ashfield highland peak))
  (check-false "ember has no glacier" (memq 'glacier ember-biomes))
  (check-false "ember has no forest" (memq 'forest ember-biomes))
  (for-each (lambda (b) (check-true "frost includes biome" (and (memq b frost-biomes) #t)))
            '(ocean coast glacier highland peak))
  (check-false "frost has no ashfield" (memq 'ashfield frost-biomes))
  (check-false "frost has no forest" (memq 'forest frost-biomes)))

;; Biome colors are exact integer RGB triples in [0, 255] and differ across planets.
(for-each
 (lambda (p-idx)
   (for-each
    (lambda (b)
      (let ((c (biome-color b p-idx)))
        (check-equal "color is length-3 vector" 3 (vector-length c))
        (do ((i 0 (+ i 1))) ((= i 3))
          (let ((ch (vector-ref c i)))
            (check-true "channel is exact integer" (and (integer? ch) (exact? ch)))
            (check-true "channel in [0, 255]" (<= 0 ch 255))))))
    valid-biomes))
 '(0 1 2 3 4 5))

(check-false "home and ember ocean colors differ" (equal? (biome-color 'ocean 0) (biome-color 'ocean 1)))
(check-false "ember and frost ocean colors differ" (equal? (biome-color 'ocean 1) (biome-color 'ocean 2)))
(check-false "home and frost ocean colors differ" (equal? (biome-color 'ocean 0) (biome-color 'ocean 2)))
(check-false "home and ember plains colors differ" (equal? (biome-color 'plains 0) (biome-color 'plains 1)))
(check-false "ember and frost plains colors differ" (equal? (biome-color 'plains 1) (biome-color 'plains 2)))

;; Moon and Pelagia have their own biomes, on their own terrain.
(define (themed-biomes p-idx solar-idx)
  (let ((b (solar-body-ref solar-idx)))
    (use-planet-radius! (solar-body-radius b))
    (let ((w (make-world 7 (body-look b) (body-theme b))))
      (map (lambda (u) (biome-at w u p-idx)) biome-samples))))
(define (share biome biomes)
  (/ (let loop ((bs biomes) (n 0)) (if (null? bs) n (loop (cdr bs) (if (eq? biome (car bs)) (+ n 1) n))))
     (inexact (length biomes))))

(let ((moon (themed-biomes 3 0)) (pelagia (themed-biomes 4 2)))
  (for-each (lambda (b) (check-true "moon includes biome" (and (memq b moon) #t))) '(crater plains highland))
  (for-each (lambda (b) (check-false "moon lacks biome" (memq b moon))) '(ocean coast forest glacier ashfield))
  (for-each (lambda (b) (check-true "pelagia includes biome" (and (memq b pelagia) #t))) '(ocean coast plains forest))
  (check-false "pelagia has no ashfield" (memq 'ashfield pelagia))
  (check-true "pelagia is mostly ocean" (> (share 'ocean pelagia) 0.6)))

;; Every pair of planets has different landmarks and different palettes.
(do ((a 0 (+ a 1))) ((= a 5))
  (do ((b (+ a 1) (+ b 1))) ((= b 5))
    (for-each
     (lambda (lm)
       (check-false "landmark on one planet only"
                    (memq (landmark-id lm) (map landmark-id (planet-landmarks 7 b 2000.0)))))
     (planet-landmarks 7 a 2000.0))
    (for-each
     (lambda (biome)
       (check-false "palettes differ" (equal? (biome-color biome a) (biome-color biome b))))
     valid-biomes)))

;; Moon and Pelagia match their looks in (kaiju solar).
(for-each
 (lambda (p-idx solar-idx)
   (let ((look (body-look (solar-body-ref solar-idx))))
     (check-equal "ocean matches look" (vector-ref look 0) (biome-color 'ocean p-idx))
     (check-equal "plains match look" (vector-ref look 7) (biome-color 'plains p-idx))
     (check-equal "peaks match look" (vector-ref look 2) (biome-color 'peak p-idx))))
 '(3 4) '(0 2))
(check-equal "moon craters match look" (vector-ref (body-look (solar-body-ref 0)) 3) (biome-color 'crater 3))

;; -- Minimap markers and back-hemisphere clamping --------------------------------------------

(let* ((front-lm (make-landmark 'front "Front" 'spire
                                (normalize (add (scale eq-up 0.8) (add (scale eq-right 0.3) (scale eq-ahead 0.4))))
                                #t))
       (back-lm (make-landmark 'back "Back" 'volcano
                               (normalize (add (scale eq-up -0.6) (scale eq-right 0.8)))
                               #f))
       (diag-lm (make-landmark 'diag "Diag" 'trench
                               (normalize (add (scale eq-up -0.5) (add (scale eq-right -0.6) (scale eq-ahead -0.6))))
                               #f))
       (anti-lm (make-landmark 'anti "Anti" 'monolith (scale eq-up -1.0) #f))
       (front-unit (normalize (add (scale eq-up 0.9) (scale eq-ahead 0.2))))
       (back-unit (normalize (add (scale eq-up -0.9) (scale eq-ahead 0.2))))
       (front-rival (normalize (add (scale eq-up 0.7) (scale eq-right -0.5))))
       (back-rival (normalize (add (scale eq-up -0.7) (scale eq-right -0.5))))
       (ms (minimap-markers eq-frame (list front-lm back-lm diag-lm anti-lm) back-rival (list front-unit back-unit)))
       (m-front (find-marker (lambda (m) (equal? (marker-label m) "Front")) ms))
       (m-back (find-marker (lambda (m) (equal? (marker-label m) "Back")) ms))
       (m-diag (find-marker (lambda (m) (equal? (marker-label m) "Diag")) ms))
       (m-anti (find-marker (lambda (m) (equal? (marker-label m) "Anti")) ms))
       (m-rival (find-marker (lambda (m) (eq? (marker-kind m) 'rival)) ms))
       (unit-ms (let loop ((rest ms) (acc '()))
                  (cond ((null? rest) acc)
                        ((eq? (marker-kind (car rest)) 'unit) (loop (cdr rest) (cons (car rest) acc)))
                        (else (loop (cdr rest) acc))))))
  (check-equal "only front unit included" 1 (length unit-ms))
  (check-true "front unit visible" (marker-visible? (car unit-ms)))
  (check-false "front unit not clamped" (marker-clamped? (car unit-ms)))

  (let ((fp (globe-project eq-frame (landmark-up front-lm))))
    (check-true "front lm marker exists" (marker? m-front))
    (check-true "front lm visible" (marker-visible? m-front))
    (check-false "front lm not clamped" (marker-clamped? m-front))
    (check-true "front lm discovered" (marker-discovered? m-front))
    (check-near "front lm x matches projection" (vector-ref fp 0) (marker-x m-front))
    (check-near "front lm y matches projection" (vector-ref fp 1) (marker-y m-front)))

  (check-false "back lm occluded" (marker-visible? m-back))
  (check-true "back lm clamped" (marker-clamped? m-back))
  (check-false "back lm undiscovered" (marker-discovered? m-back))
  (check-near "back lm x clamped right" 1.0 (marker-x m-back))
  (check-near "back lm y clamped zero" 0.0 (marker-y m-back))
  (check-near "back lm on unit rim" 1.0 (unit-radius (marker-x m-back) (marker-y m-back)))

  (check-false "diag lm occluded" (marker-visible? m-diag))
  (check-true "diag lm clamped" (marker-clamped? m-diag))
  (check-near "diag lm on unit rim" 1.0 (unit-radius (marker-x m-diag) (marker-y m-diag)))
  (check-true "diag lm x negative" (< (marker-x m-diag) 0.0))
  (check-true "diag lm y negative" (< (marker-y m-diag) 0.0))
  (check-near "diag lm x equals y" (marker-x m-diag) (marker-y m-diag))

  (check-false "antipode lm occluded" (marker-visible? m-anti))
  (check-true "antipode lm clamped" (marker-clamped? m-anti))
  (check-near "antipode lm on unit rim" 1.0 (unit-radius (marker-x m-anti) (marker-y m-anti)))

  (check-true "back rival exists" (marker? m-rival))
  (check-false "back rival occluded" (marker-visible? m-rival))
  (check-true "back rival clamped" (marker-clamped? m-rival))
  (check-near "back rival on unit rim" 1.0 (unit-radius (marker-x m-rival) (marker-y m-rival)))

  ;; Front rival, antipodal rival, and absent rival.
  (let* ((ms-fr (minimap-markers eq-frame '() front-rival '()))
         (mr-fr (car ms-fr))
         (ms-an (minimap-markers eq-frame '() (scale eq-up -1.0) '()))
         (mr-an (car ms-an))
         (ms-no (minimap-markers eq-frame '() #f '())))
    (check-true "front rival visible" (marker-visible? mr-fr))
    (check-false "front rival not clamped" (marker-clamped? mr-fr))
    (check-false "antipode rival occluded" (marker-visible? mr-an))
    (check-true "antipode rival clamped" (marker-clamped? mr-an))
    (check-near "antipode rival on unit rim" 1.0 (unit-radius (marker-x mr-an) (marker-y mr-an)))
    (check-equal "no rival emits no marker" '() ms-no)))

;; Real planet landmarks produce 6 valid markers inside or clamped to the unit rim.
(let* ((lms (planet-landmarks 7 0 2000.0))
       (ms (minimap-markers eq-frame lms #f '())))
  (check-equal "all 6 landmarks emitted" 6 (length ms))
  (for-each
   (lambda (m)
     (let ((r (unit-radius (marker-x m) (marker-y m))))
       (if (marker-visible? m)
           (begin
             (check-false "visible marker not clamped" (marker-clamped? m))
             (check-true "visible marker inside unit disc" (<= r (+ 1.0 1e-6))))
           (begin
             (check-true "occluded marker clamped" (marker-clamped? m))
             (check-near "occluded marker on unit rim" 1.0 r)))))
   ms))

(use-planet-radius! 2000.0)
(check-done)
