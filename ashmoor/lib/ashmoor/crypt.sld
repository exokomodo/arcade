;; Modular 7x7 tiled room crypt generator (into-the-crypt style).
;; Rooms are snapped together on a grid via BFS from the entrance using
;; typed N/E/S/W connector sockets and accepted neighbor shape rules.
(define-library (ashmoor crypt)
  (export crypt-tile:floor crypt-tile:stone crypt-tile:moss
          room-size directions opposite-direction direction-delta
          room-template? template-id template-name template-shape
          template-sockets template-socket template-accepted-neighbors
          template-rows template-rotation
          room-templates find-template rotate-template
          sockets-compatible? shapes-compatible?
          placed-room? room-gx room-gy room-origin-x room-origin-y
          room-template room-depth room-links
          crypt? crypt-width crypt-height crypt-grid-w crypt-grid-h
          crypt-tiles crypt-rooms crypt-depth-map
          crypt-entrance-room crypt-boss-room
          assemble-crypt)
  (import (scheme base) (scheme cxr) (ashmoor rng))
  (begin
    ;; Match integer tile codes used by (ashmoor world).
    (define crypt-tile:floor 0)
    (define crypt-tile:stone 1)
    (define crypt-tile:moss 7)

    (define room-size 7)
    (define directions '(north east south west))

    (define (opposite-direction dir)
      (case dir
        ((north) 'south)
        ((east) 'west)
        ((south) 'north)
        ((west) 'east)
        (else (error "unknown direction" dir))))

    (define (direction-delta dir)
      (case dir
        ((north) '(0 . -1))
        ((east) '(1 . 0))
        ((south) '(0 . 1))
        ((west) '(-1 . 0))
        (else (error "unknown direction" dir))))

    (define (step-pos pos dir)
      (let ((d (direction-delta dir)))
        (cons (+ (car pos) (car d))
              (+ (cdr pos) (cdr d)))))

    ;; Room templates and compatibility rules.

    (define-record-type <room-template>
      (%make-template id name shape sockets accepted-neighbors rows rotation)
      room-template?
      (id template-id)
      (name template-name)
      (shape template-shape)
      (sockets template-sockets)
      (accepted-neighbors template-accepted-neighbors)
      (rows template-rows)
      (rotation template-rotation))

    (define (template-socket tmpl dir)
      (let ((s (template-sockets tmpl)))
        (case dir
          ((north) (car s))
          ((east) (cadr s))
          ((south) (caddr s))
          ((west) (cadddr s))
          (else (error "unknown direction" dir)))))

    (define (accepted-for shape)
      (case shape
        ((entrance) '(hall hub corridor corner))
        ((hall) '(entrance hall hub corridor corner vault sanctum))
        ((hub) '(entrance hall hub corridor corner vault sanctum))
        ((corridor) '(entrance hall hub corner vault sanctum))
        ((corner) '(entrance hall hub corridor corner vault sanctum))
        ((vault) '(hall hub corridor corner))
        ((sanctum) '(hall hub corridor corner))
        (else '())))

    (define (define-room id name shape sockets rows)
      (%make-template id name shape sockets (accepted-for shape) rows 0))

    ;; Sockets are ordered (north east south west).
    ;; '.' = floor, '#' = stone wall, 'm' = mossy stone wall.
    ;; Socket edge layout: 'none = all solid, 'narrow = index 3 open,
    ;; 'arch / 'sanctum = indices 2,3,4 open.
    (define room-templates
      (list
        (define-room 'entrance-vestibule "Entrance Vestibule" 'entrance
                     '(arch narrow none narrow)
                     '("##...##"
                       "#.....#"
                       "#.#.#.#"
                       "......."
                       "#.....#"
                       "##...##"
                       "#######"))
        (define-room 'pillared-nave "Pillared Nave" 'hall
                     '(arch narrow arch narrow)
                     '("m#...#m"
                       "#.....#"
                       "#.#.#.#"
                       "......."
                       "#.#.#.#"
                       "#.....#"
                       "m#...#m"))
        (define-room 'ossuary-cross "Ossuary Cross" 'hub
                     '(arch arch arch arch)
                     '("##...##"
                       "#m...m#"
                       "......."
                       "...#..."
                       "......."
                       "#m...m#"
                       "##...##"))
        (define-room 'whispering-gallery "Whispering Gallery" 'corridor
                     '(narrow none narrow none)
                     '("###.###"
                       "##...##"
                       "#..#..#"
                       "#.....#"
                       "#..#..#"
                       "##...##"
                       "###.###"))
        (define-room 'sunken-ritual-circle "Sunken Ritual Circle" 'hall
                     '(arch arch none arch)
                     '("##...##"
                       "#m...m#"
                       "......."
                       "......."
                       "......."
                       "#m...m#"
                       "##mmm##"))
        (define-room 'chasm-bridge "Chasm Bridge" 'corridor
                     '(arch none arch none)
                     '("##...##"
                       "#.....#"
                       "#m...m#"
                       "#mm.mm#"
                       "#m...m#"
                       "#.....#"
                       "##...##"))
        (define-room 'corner-crypt "Corner Crypt" 'corner
                     '(arch narrow none none)
                     '("##...##"
                       "#.....#"
                       "#.#...#"
                       "#.#...."
                       "#.....#"
                       "##mmm##"
                       "#######"))
        (define-room 't-junction-alcove "T-Junction Alcove" 'hub
                     '(narrow narrow none arch)
                     '("###.###"
                       "##...##"
                       ".....##"
                       "......."
                       ".....##"
                       "##...##"
                       "###m###"))
        (define-room 'flooded-vault "Flooded Vault" 'vault
                     '(none none narrow none)
                     '("#mmmmm#"
                       "m.....m"
                       "m.m.m.m"
                       "m.....m"
                       "m.m.m.m"
                       "m#...#m"
                       "##m.m##"))
        (define-room 'bone-ossuary-gallery "Bone Ossuary Gallery" 'corridor
                     '(narrow none narrow none)
                     '("###.###"
                       "#.....#"
                       "#m.#.m#"
                       "#..#..#"
                       "#m.#.m#"
                       "#.....#"
                       "###.###"))
        (define-room 'drowned-cistern "Drowned Cistern" 'vault
                     '(none none arch none)
                     '("##mmm##"
                       "m.....m"
                       "m.mmm.m"
                       "m.mmm.m"
                       "m.mmm.m"
                       "m.....m"
                       "##...##"))
        (define-room 'choir-amphitheater "Choir Amphitheater" 'hub
                     '(narrow arch narrow arch)
                     '("###.###"
                       "##...##"
                       "..m.m.."
                       "......."
                       "..m.m.."
                       "##...##"
                       "###.###"))
        (define-room 'grafting-abattoir "Grafting Abattoir" 'vault
                     '(none none narrow none)
                     '("#######"
                       "#..#..#"
                       "#..#..#"
                       "#.....#"
                       "#.mmm.#"
                       "#.....#"
                       "###.###"))
        (define-room 'sunken-bell-well "Sunken Bell-Well" 'hub
                     '(narrow narrow narrow narrow)
                     '("###.###"
                       "#.....#"
                       "#.m.m.#"
                       "...#..."
                       "#.m.m.#"
                       "#.....#"
                       "###.###"))
        (define-room 'spiral-reliquary "Spiral Reliquary" 'corner
                     '(narrow arch none none)
                     '("###.###"
                       "#.....#"
                       "#.###.."
                       "#.#...."
                       "#.###.."
                       "#..m..#"
                       "#######"))
        (define-room 'grand-reliquary-sanctum "Grand Reliquary Sanctum" 'sanctum
                     '(none none sanctum none)
                     '("##m#m##"
                       "#m...m#"
                       "#.....#"
                       "#.....#"
                       "#.....#"
                       "#m...m#"
                       "##...##"))))

    (define (find-template id)
      (let loop ((ts room-templates))
        (cond ((null? ts) #f)
              ((eq? (template-id (car ts)) id) (car ts))
              (else (loop (cdr ts))))))

    (define (rotate-rows-cw rows)
      (let ((last (- room-size 1)))
        (let row-loop ((ny 0) (acc '()))
          (if (= ny room-size)
              (reverse acc)
              (let ((s (make-string room-size #\#)))
                (do ((nx 0 (+ nx 1))) ((= nx room-size))
                  ;; Clockwise 90 deg: new (nx, ny) reads old (ny, last - nx).
                  (string-set! s nx (string-ref (list-ref rows (- last nx)) ny)))
                (row-loop (+ ny 1) (cons s acc)))))))

    (define (rotate-sockets-cw sockets)
      (list (cadddr sockets) (car sockets) (cadr sockets) (caddr sockets)))

    (define (rotate-template tmpl . opt-steps)
      (let ((steps (modulo (if (pair? opt-steps) (car opt-steps) 1) 4)))
        (let loop ((k steps)
                   (sockets (template-sockets tmpl))
                   (rows (template-rows tmpl)))
          (if (= k 0)
              (%make-template (template-id tmpl)
                              (template-name tmpl)
                              (template-shape tmpl)
                              sockets
                              (template-accepted-neighbors tmpl)
                              rows
                              (modulo (+ (template-rotation tmpl) steps) 4))
              (loop (- k 1)
                    (rotate-sockets-cw sockets)
                    (rotate-rows-cw rows))))))

    (define (sockets-compatible? a b)
      (or (and (eq? a 'arch) (eq? b 'arch))
          (and (eq? a 'narrow) (eq? b 'narrow))
          (and (eq? a 'sanctum) (eq? b 'sanctum))
          (and (eq? a 'arch) (eq? b 'sanctum))
          (and (eq? a 'sanctum) (eq? b 'arch))))

    (define (shapes-compatible? a b)
      (and (memq (template-shape b) (template-accepted-neighbors a))
           (memq (template-shape a) (template-accepted-neighbors b))
           #t))

    ;; Placed rooms and assembled crypt structures.

    (define-record-type <placed-room>
      (%make-placed-room gx gy origin-x origin-y template depth links)
      placed-room?
      (gx room-gx)
      (gy room-gy)
      (origin-x room-origin-x)
      (origin-y room-origin-y)
      (template room-template)
      (depth room-depth)
      (links room-links))

    (define-record-type <crypt>
      (%make-crypt width height grid-w grid-h tiles rooms depth-map entrance boss)
      crypt?
      (width crypt-width)
      (height crypt-height)
      (grid-w crypt-grid-w)
      (grid-h crypt-grid-h)
      (tiles crypt-tiles)
      (rooms crypt-rooms)
      (depth-map crypt-depth-map)
      (entrance crypt-entrance-room)
      (boss crypt-boss-room))

    ;; Small list helpers (avoiding vector-map and negative-base expt).

    (define (filter-list keep? xs)
      (let loop ((xs xs) (acc '()))
        (cond ((null? xs) (reverse acc))
              ((keep? (car xs)) (loop (cdr xs) (cons (car xs) acc)))
              (else (loop (cdr xs) acc)))))

    (define (any? pred xs)
      (and (pair? xs) (or (pred (car xs)) (any? pred (cdr xs)))))

    (define (shuffle! rng xs)
      (let* ((n (length xs))
             (vec (list->vector xs)))
        (do ((i (- n 1) (- i 1))) ((<= i 0))
          (let* ((j (rng-int! rng 0 i))
                 (tmp (vector-ref vec i)))
            (vector-set! vec i (vector-ref vec j))
            (vector-set! vec j tmp)))
        (let loop ((i 0) (acc '()))
          (if (= i n) (reverse acc) (loop (+ i 1) (cons (vector-ref vec i) acc))))))

    (define (pos<? a b)
      (or (< (car a) (car b))
          (and (= (car a) (car b)) (< (cdr a) (cdr b)))))

    (define (make-edge a b)
      (if (pos<? a b) (cons a b) (cons b a)))

    (define (edge-member? a b edges)
      (and (member (make-edge a b) edges) #t))

    (define (add-edge a b edges)
      (let ((e (make-edge a b)))
        (if (member e edges) edges (cons e edges))))

    (define (remove-edge a b edges)
      (let ((e (make-edge a b)))
        (filter-list (lambda (x) (not (equal? x e))) edges)))

    (define (replace-placed pos tmpl placed)
      (map (lambda (entry)
             (if (equal? (car entry) pos) (cons pos tmpl) entry))
           placed))

    (define (open-dirs tmpl)
      (filter-list (lambda (d) (not (eq? (template-socket tmpl d) 'none))) directions))

    (define (in-grid-bound? pos max-coord)
      (and (<= (- max-coord) (car pos) max-coord)
           (<= (- max-coord) (cdr pos) max-coord)))

    (define (room-neighbors pos edges)
      (let loop ((es edges) (acc '()))
        (cond ((null? es) acc)
              ((equal? (caar es) pos) (loop (cdr es) (cons (cdar es) acc)))
              ((equal? (cdar es) pos) (loop (cdr es) (cons (caar es) acc)))
              (else (loop (cdr es) acc)))))

    (define (room-degree pos edges)
      (length (room-neighbors pos edges)))

    (define (compute-depths placed edges origin)
      (let loop ((queue (list origin))
                 (depths (list (cons origin 0))))
        (if (null? queue)
            (reverse depths)
            (let* ((cur (car queue))
                   (cd (cdr (assoc cur depths))))
              (let step ((ns (room-neighbors cur edges))
                         (q (cdr queue))
                         (ds depths))
                (if (null? ns)
                    (loop q ds)
                    (let ((nb (car ns)))
                      (if (or (assoc nb ds) (not (assoc nb placed)))
                          (step (cdr ns) q ds)
                          (step (cdr ns)
                                (append q (list nb))
                                (cons (cons nb (+ cd 1)) ds))))))))))

    (define (max-depth-of depths)
      (let loop ((ds depths) (best 0))
        (if (null? ds)
            best
            (loop (cdr ds) (if (> (cdar ds) best) (cdar ds) best)))))

    ;; Precompute all 4 rotations of interior templates.
    (define (interior-base-templates)
      (filter-list (lambda (t)
                     (not (memq (template-shape t) '(entrance sanctum))))
                   room-templates))

    (define (all-interior-rotations)
      (let loop ((ts (interior-base-templates)) (acc '()))
        (if (null? ts)
            (reverse acc)
            (let ((t (car ts)))
              (loop (cdr ts)
                    (append (list (rotate-template t 3)
                                  (rotate-template t 2)
                                  (rotate-template t 1)
                                  (rotate-template t 0))
                            acc))))))

    (define (count-template-id id placed)
      (let loop ((ps placed) (n 0))
        (cond ((null? ps) n)
              ((eq? (template-id (cdar ps)) id) (loop (cdr ps) (+ n 1)))
              (else (loop (cdr ps) n)))))

    (define (count-shape shape placed)
      (let loop ((ps placed) (n 0))
        (cond ((null? ps) n)
              ((eq? (template-shape (cdar ps)) shape) (loop (cdr ps) (+ n 1)))
              (else (loop (cdr ps) n)))))

    (define (has-future-exit? pos tmpl placed max-coord)
      (any? (lambda (d)
              (let ((npos (step-pos pos d)))
                (and (in-grid-bound? npos max-coord)
                     (not (assoc npos placed)))))
            (open-dirs tmpl)))

    (define (min-usage-candidates cands placed)
      (let ((min-c (let loop ((cs cands) (best 1000000))
                     (if (null? cs)
                         best
                         (let ((c (count-template-id (template-id (car cs)) placed)))
                           (loop (cdr cs) (if (< c best) c best)))))))
        (filter-list (lambda (t)
                       (= (count-template-id (template-id t) placed) min-c))
                     cands)))

    (define (compatible-candidates parent dir npos placed max-coord all-rots
                                   allow-vault? need-exit?)
      (let* ((p-sock (template-socket parent dir))
             (opp (opposite-direction dir))
             (base (filter-list
                     (lambda (t)
                       (and (sockets-compatible? p-sock (template-socket t opp))
                            (shapes-compatible? parent t)
                            (or allow-vault? (not (eq? (template-shape t) 'vault)))))
                     all-rots)))
        (if (null? base)
            '()
            (let* ((with-exit (if need-exit?
                                  (filter-list (lambda (t)
                                                 (has-future-exit? npos t placed max-coord))
                                               base)
                                  '()))
                   (pool (if (pair? with-exit) with-exit base)))
              (min-usage-candidates pool placed)))))

    ;; Sanctum placement helpers.

    (define (sanctum-for-dir dir)
      (let ((base (find-template 'grand-reliquary-sanctum)))
        (rotate-template base
                         (case dir
                           ((north) 0)
                           ((east) 1)
                           ((south) 2)
                           ((west) 3)))))

    (define (bridge-rotations)
      (let ((c (find-template 'corner-crypt))
            (t (find-template 't-junction-alcove)))
        (list (rotate-template c 0) (rotate-template c 1)
              (rotate-template c 2) (rotate-template c 3)
              (rotate-template t 0) (rotate-template t 1)
              (rotate-template t 2) (rotate-template t 3))))

    (define (find-direct-sanctum-spots placed depths target-d allow-origin?)
      (let ((sanctum-base (find-template 'grand-reliquary-sanctum)))
        (let loop ((ps placed) (acc '()))
          (if (null? ps)
              acc
              (let* ((pos (caar ps))
                     (tmpl (cdar ps))
                     (d-entry (assoc pos depths)))
                (if (and d-entry
                         (= (cdr d-entry) target-d)
                         (or allow-origin? (not (equal? pos '(0 . 0))))
                         (shapes-compatible? tmpl sanctum-base))
                    (let dloop ((dirs directions) (acc acc))
                      (if (null? dirs)
                          (loop (cdr ps) acc)
                          (let* ((dir (car dirs))
                                 (spos (step-pos pos dir)))
                            (if (and (sockets-compatible? (template-socket tmpl dir) 'sanctum)
                                     (not (assoc spos placed)))
                                (dloop (cdr dirs) (cons (list pos dir spos) acc))
                                (dloop (cdr dirs) acc)))))
                    (loop (cdr ps) acc)))))))

    (define (find-bridge-sanctum-spots placed depths target-d)
      (let ((sanctum-base (find-template 'grand-reliquary-sanctum))
            (bridges (bridge-rotations)))
        (let loop ((ps placed) (acc '()))
          (if (null? ps)
              acc
              (let* ((pos (caar ps))
                     (tmpl (cdar ps))
                     (d-entry (assoc pos depths)))
                (if (and d-entry (= (cdr d-entry) target-d))
                    (let dloop ((dirs directions) (acc acc))
                      (if (null? dirs)
                          (loop (cdr ps) acc)
                          (let* ((dir (car dirs))
                                 (bpos (step-pos pos dir)))
                            (if (and (eq? (template-socket tmpl dir) 'narrow)
                                     (not (assoc bpos placed)))
                                (let bloop ((bs bridges) (acc acc))
                                  (if (null? bs)
                                      (dloop (cdr dirs) acc)
                                      (let ((bt (car bs)))
                                        (if (and (eq? (template-socket bt (opposite-direction dir)) 'narrow)
                                                 (shapes-compatible? tmpl bt)
                                                 (shapes-compatible? bt sanctum-base))
                                            (let sloop ((sdirs directions) (acc acc))
                                              (if (null? sdirs)
                                                  (bloop (cdr bs) acc)
                                                  (let* ((sdir (car sdirs))
                                                         (spos (step-pos bpos sdir)))
                                                    (if (and (sockets-compatible? (template-socket bt sdir) 'sanctum)
                                                             (not (equal? spos pos))
                                                             (not (assoc spos placed)))
                                                        (sloop (cdr sdirs)
                                                               (cons (list pos bpos bt sdir spos) acc))
                                                        (sloop (cdr sdirs) acc)))))
                                            (bloop (cdr bs) acc)))))
                                (dloop (cdr dirs) acc)))))
                    (loop (cdr ps) acc)))))))

    (define (direction-from a b)
      (let ((dx (- (car b) (car a)))
            (dy (- (cdr b) (cdr a))))
        (cond ((and (= dx 0) (= dy -1)) 'north)
              ((and (= dx 1) (= dy 0)) 'east)
              ((and (= dx 0) (= dy 1)) 'south)
              ((and (= dx -1) (= dy 0)) 'west)
              (else #f))))

    (define (find-leaf-replace-arch placed edges depths max-d)
      (let ((sanctum-base (find-template 'grand-reliquary-sanctum)))
        (let loop ((ps placed) (acc '()))
          (if (null? ps)
              acc
              (let* ((pos (caar ps))
                     (d-entry (assoc pos depths))
                     (nbs (room-neighbors pos edges)))
                (if (and d-entry
                         (= (cdr d-entry) max-d)
                         (not (equal? pos '(0 . 0)))
                         (= (length nbs) 1))
                    (let* ((parent-pos (car nbs))
                           (parent-tmpl (cdr (assoc parent-pos placed)))
                           (dir (direction-from parent-pos pos)))
                      (if (and dir
                               (sockets-compatible? (template-socket parent-tmpl dir) 'sanctum)
                               (shapes-compatible? parent-tmpl sanctum-base))
                          (loop (cdr ps) (cons (list pos dir) acc))
                          (loop (cdr ps) acc)))
                    (loop (cdr ps) acc)))))))

    (define (find-leaf-swap-bridge placed edges depths max-d)
      (let ((sanctum-base (find-template 'grand-reliquary-sanctum))
            (bridges (bridge-rotations)))
        (let loop ((ps placed) (acc '()))
          (if (null? ps)
              acc
              (let* ((pos (caar ps))
                     (d-entry (assoc pos depths))
                     (nbs (room-neighbors pos edges)))
                (if (and d-entry
                         (= (cdr d-entry) max-d)
                         (not (equal? pos '(0 . 0)))
                         (= (length nbs) 1))
                    (let* ((parent-pos (car nbs))
                           (parent-tmpl (cdr (assoc parent-pos placed)))
                           (dir (direction-from parent-pos pos)))
                      (if (and dir (eq? (template-socket parent-tmpl dir) 'narrow))
                          (let bloop ((bs bridges) (acc acc))
                            (if (null? bs)
                                (loop (cdr ps) acc)
                                (let ((bt (car bs)))
                                  (if (and (eq? (template-socket bt (opposite-direction dir)) 'narrow)
                                           (shapes-compatible? parent-tmpl bt)
                                           (shapes-compatible? bt sanctum-base))
                                      (let sloop ((sdirs directions) (acc acc))
                                        (if (null? sdirs)
                                            (bloop (cdr bs) acc)
                                            (let* ((sdir (car sdirs))
                                                   (spos (step-pos pos sdir)))
                                              (if (and (sockets-compatible? (template-socket bt sdir) 'sanctum)
                                                       (not (equal? spos parent-pos))
                                                       (not (assoc spos placed)))
                                                  (sloop (cdr sdirs)
                                                         (cons (list pos bt sdir spos) acc))
                                                  (sloop (cdr sdirs) acc)))))
                                      (bloop (cdr bs) acc)))))
                          (loop (cdr ps) acc)))
                    (loop (cdr ps) acc)))))))

    (define (place-sanctum rng placed edges)
      (let* ((depths (compute-depths placed edges '(0 . 0)))
             (max-d (max-depth-of depths))
             ;; Priority 1: attach sanctum at max-d + 1.
             (p1 (find-direct-sanctum-spots placed depths max-d (= max-d 0))))
        (cond
          ((pair? p1)
           (let* ((pick (rng-pick! rng p1))
                  (parent-pos (car pick))
                  (dir (cadr pick))
                  (spos (caddr pick)))
             (list (cons (cons spos (sanctum-for-dir dir)) placed)
                   (add-edge parent-pos spos edges)
                   spos)))
          (else
           ;; Priority 2: bridge narrow room at max-d through a corner/hub to sanctum at max-d + 2.
           (let ((p2 (find-bridge-sanctum-spots placed depths max-d)))
             (cond
               ((pair? p2)
                (let* ((pick (rng-pick! rng p2))
                       (parent-pos (car pick))
                       (bpos (cadr pick))
                       (bt (caddr pick))
                       (sdir (cadddr pick))
                       (spos (car (cddddr pick))))
                  (list (cons (cons spos (sanctum-for-dir sdir))
                              (cons (cons bpos bt) placed))
                        (add-edge bpos spos (add-edge parent-pos bpos edges))
                        spos)))
               (else
                ;; Priority 3: attach sanctum at max-d from a parent at max-d - 1.
                (let ((p3 (if (> max-d 1)
                              (find-direct-sanctum-spots placed depths (- max-d 1) #f)
                              '())))
                  (cond
                    ((pair? p3)
                     (let* ((pick (rng-pick! rng p3))
                            (parent-pos (car pick))
                            (dir (cadr pick))
                            (spos (caddr pick)))
                       (list (cons (cons spos (sanctum-for-dir dir)) placed)
                             (add-edge parent-pos spos edges)
                             spos)))
                    (else
                     ;; Priority 4: replace a degree-1 leaf at max-d whose parent has an arch exit.
                     (let ((p4 (find-leaf-replace-arch placed edges depths max-d)))
                       (cond
                         ((pair? p4)
                          (let* ((pick (rng-pick! rng p4))
                                 (spos (car pick))
                                 (dir (cadr pick)))
                            (list (replace-placed spos (sanctum-for-dir dir) placed)
                                  edges
                                  spos)))
                         (else
                          ;; Priority 5: swap a narrow degree-1 leaf at max-d for a bridge + sanctum.
                          (let ((p5 (find-leaf-swap-bridge placed edges depths max-d)))
                            (cond
                              ((pair? p5)
                               (let* ((pick (rng-pick! rng p5))
                                      (bpos (car pick))
                                      (bt (cadr pick))
                                      (sdir (caddr pick))
                                      (spos (cadddr pick)))
                                 (list (cons (cons spos (sanctum-for-dir sdir))
                                             (replace-placed bpos bt placed))
                                       (add-edge bpos spos edges)
                                       spos)))
                              (else
                               ;; Priority 6: deepest room with depth >= 1 and free arch exit.
                               (let loop ((d max-d))
                                 (let ((cands (find-direct-sanctum-spots placed depths d (= d 0))))
                                   (cond
                                     ((pair? cands)
                                      (let* ((pick (rng-pick! rng cands))
                                             (parent-pos (car pick))
                                             (dir (cadr pick))
                                             (spos (caddr pick)))
                                        (list (cons (cons spos (sanctum-for-dir dir)) placed)
                                              (add-edge parent-pos spos edges)
                                              spos)))
                                     ((> d 0) (loop (- d 1)))
                                     (else (error "could not place grand reliquary sanctum")))))))))))))))))))))

    ;; Rasterization and boundary exit sealing.

    (define (char->crypt-tile ch)
      (case ch
        ((#\.) crypt-tile:floor)
        ((#\m) crypt-tile:moss)
        (else crypt-tile:stone)))

    (define (tile-ref tiles w x y)
      (vector-ref tiles (+ x (* y w))))

    (define (tile-set! tiles w x y val)
      (vector-set! tiles (+ x (* y w)) val))

    (define (rasterize-room! tiles w room)
      (let ((ox (room-origin-x room))
            (oy (room-origin-y room))
            (rows (template-rows (room-template room))))
        (let row-loop ((ry 0) (rs rows))
          (when (pair? rs)
            (let ((row (car rs)))
              (do ((rx 0 (+ rx 1))) ((= rx room-size))
                (tile-set! tiles w (+ ox rx) (+ oy ry)
                           (char->crypt-tile (string-ref row rx)))))
            (row-loop (+ ry 1) (cdr rs))))))

    (define (seal-edge! tiles w room dir)
      (let* ((ox (room-origin-x room))
             (oy (room-origin-y room))
             (last (- room-size 1))
             (coord (lambda (i)
                      (case dir
                        ((north) (cons (+ ox i) oy))
                        ((south) (cons (+ ox i) (+ oy last)))
                        ((west) (cons ox (+ oy i)))
                        ((east) (cons (+ ox last) (+ oy i))))))
             (jamb-a (coord 1))
             (jamb-b (coord (- last 1)))
             (wall-tile (if (or (= (tile-ref tiles w (car jamb-a) (cdr jamb-a)) crypt-tile:moss)
                                (= (tile-ref tiles w (car jamb-b) (cdr jamb-b)) crypt-tile:moss))
                            crypt-tile:moss
                            crypt-tile:stone)))
        (do ((i 0 (+ i 1))) ((= i room-size))
          (let ((c (coord i)))
            (when (= (tile-ref tiles w (car c) (cdr c)) crypt-tile:floor)
              (tile-set! tiles w (car c) (cdr c) wall-tile))))))

    (define (seal-unlinked-exits! tiles w rooms)
      (for-each
        (lambda (r)
          (let ((links (room-links r)))
            (for-each
              (lambda (dir)
                (unless (memq dir links)
                  (seal-edge! tiles w r dir)))
              directions)))
        rooms))

    ;; Public entry point.

    (define (assemble-crypt rng . opt-target-rooms)
      (let* ((target-rooms (max 3 (if (pair? opt-target-rooms) (car opt-target-rooms) 10)))
             (regular-target (- target-rooms 1))
             (max-coord (if (> target-rooms 14) 3 2))
             (all-rots (all-interior-rotations))
             (entrance-tmpl (rotate-template (find-template 'entrance-vestibule)
                                             (rng-int! rng 0 3))))
        ;; Step 1 & 2: BFS expansion from entrance at (0 . 0).
        (let expand ((queue '((0 . 0)))
                     (placed (list (cons '(0 . 0) entrance-tmpl)))
                     (edges '()))
          (if (or (null? queue) (>= (length placed) regular-target))
              ;; Step 3: add occasional loop links between adjacent compatible rooms.
              (let ((edges-with-loops
                      (let outer ((ps placed) (es edges))
                        (if (null? ps)
                            es
                            (let* ((pos-a (caar ps))
                                   (tmpl-a (cdar ps)))
                              (outer (cdr ps)
                                     (let inner ((dirs '(east south)) (es es))
                                       (if (null? dirs)
                                           es
                                           (let* ((dir (car dirs))
                                                  (pos-b (step-pos pos-a dir))
                                                  (entry-b (assoc pos-b placed)))
                                             (if (and entry-b
                                                      (not (edge-member? pos-a pos-b es))
                                                      (sockets-compatible?
                                                        (template-socket tmpl-a dir)
                                                        (template-socket (cdr entry-b)
                                                                         (opposite-direction dir)))
                                                      (shapes-compatible? tmpl-a (cdr entry-b))
                                                      (< (rng-float! rng) 0.55))
                                                 (inner (cdr dirs) (add-edge pos-a pos-b es))
                                                 (inner (cdr dirs) es)))))))))))
                ;; Step 4 & 5: place Grand Reliquary Sanctum at maximum BFS depth.
                (let* ((res (place-sanctum rng placed edges-with-loops))
                       (final-placed (car res))
                       (final-edges (cadr res))
                       (boss-pos (caddr res)))
                  ;; Step 6: normalize grid coordinates, build placed rooms and depth map.
                  (let* ((min-gx (let loop ((ps final-placed) (m (caar (car final-placed))))
                                   (if (null? ps) m
                                       (loop (cdr ps) (min m (caar (car ps)))))))
                         (max-gx (let loop ((ps final-placed) (m (caar (car final-placed))))
                                   (if (null? ps) m
                                       (loop (cdr ps) (max m (caar (car ps)))))))
                         (min-gy (let loop ((ps final-placed) (m (cdar (car final-placed))))
                                   (if (null? ps) m
                                       (loop (cdr ps) (min m (cdar (car ps)))))))
                         (max-gy (let loop ((ps final-placed) (m (cdar (car final-placed))))
                                   (if (null? ps) m
                                       (loop (cdr ps) (max m (cdar (car ps)))))))
                         (grid-w (+ 1 (- max-gx min-gx)))
                         (grid-h (+ 1 (- max-gy min-gy)))
                         (width (* grid-w room-size))
                         (height (* grid-h room-size))
                         (raw-depths (compute-depths final-placed final-edges '(0 . 0)))
                         (shift (lambda (p) (cons (- (car p) min-gx) (- (cdr p) min-gy))))
                         (depth-map (map (lambda (d) (cons (shift (car d)) (cdr d))) raw-depths))
                         (rooms (map (lambda (entry)
                                       (let* ((raw-pos (car entry))
                                              (tmpl (cdr entry))
                                              (norm (shift raw-pos))
                                              (ngx (car norm))
                                              (ngy (cdr norm))
                                              (links (filter-list
                                                       (lambda (dir)
                                                         (edge-member? raw-pos
                                                                       (step-pos raw-pos dir)
                                                                       final-edges))
                                                       directions))
                                              (d-entry (assoc raw-pos raw-depths))
                                              (depth (if d-entry (cdr d-entry) 0)))
                                         (%make-placed-room ngx ngy
                                                            (* ngx room-size)
                                                            (* ngy room-size)
                                                            tmpl depth links)))
                                     (reverse final-placed)))
                         (entrance-norm (shift '(0 . 0)))
                         (boss-norm (shift boss-pos))
                         (find-room (lambda (norm)
                                      (let loop ((rs rooms))
                                        (cond ((null? rs) #f)
                                              ((and (= (room-gx (car rs)) (car norm))
                                                    (= (room-gy (car rs)) (cdr norm)))
                                               (car rs))
                                              (else (loop (cdr rs)))))))
                         (tiles (make-vector (* width height) crypt-tile:stone)))
                    (for-each (lambda (r) (rasterize-room! tiles width r)) rooms)
                    ;; Step 7: seal every unlinked boundary exit with solid stone/moss.
                    (seal-unlinked-exits! tiles width rooms)
                    (%make-crypt width height grid-w grid-h tiles rooms depth-map
                                 (find-room entrance-norm)
                                 (find-room boss-norm)))))
              ;; Pop next BFS room and expand its shuffled open directions.
              (let* ((pos (car queue))
                     (rest-queue (cdr queue))
                     (parent (cdr (assoc pos placed)))
                     (dirs (shuffle! rng (open-dirs parent))))
                (let dloop ((ds dirs)
                            (q rest-queue)
                            (pl placed)
                            (es edges))
                  (if (or (null? ds) (>= (length pl) regular-target))
                      (expand q pl es)
                      (let* ((dir (car ds))
                             (rest-dirs (cdr ds))
                             (npos (step-pos pos dir)))
                        (if (or (assoc npos pl) (not (in-grid-bound? npos max-coord)))
                            (dloop rest-dirs q pl es)
                            (let* ((vault-count (count-shape 'vault pl))
                                   (allow-vault?
                                     (and (< vault-count 2)
                                          (not (and (null? q)
                                                    (null? rest-dirs)
                                                    (< (+ (length pl) 1) regular-target)))))
                                   (need-exit? (< (+ (length pl) 1) regular-target))
                                   (cands (compatible-candidates parent dir npos pl max-coord
                                                                 all-rots allow-vault? need-exit?)))
                              (if (null? cands)
                                  (dloop rest-dirs q pl es)
                                  (let ((chosen (rng-pick! rng cands)))
                                    (dloop rest-dirs
                                           (append q (list npos))
                                           (cons (cons npos chosen) pl)
                                           (add-edge pos npos es))))))))))))))))
