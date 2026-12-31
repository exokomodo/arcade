;; The world editor in Ashmoor: how it sees the moor and the maps behind its doors in 3D, how
;; those are baked and opened, what it checks, and how it gives the game what was changed. Included by main.scm. A camera is (x y z yaw pitch), in tiles
;; and degrees. The engine's space has y up, so the map's (x y z) is its (x z y).

(define ed #f)        ; the editor on screen: the moor's, or that of a level's map
(define ed-scene #f)  ; the world it edits
(define ed-inside #f) ; the (place . location) of that level, or #f on the moor
(define ed-moor #f)   ; the moor's editor, made when it is first opened
(define ed-insides '()) ; the others made so far, as ((map . editor) ...)
(define ed-draft #f)  ; the moor being edited
(define ed-given 0)   ; the draft's revision when the game last got it
(define ed-given-maps #f) ; the same for the maps; see ed-maps-key
(define ed-asking #f) ; the entity ID of the place that Rebake was clicked for
(define ed-problems #f) ; what the last check found, or #f before one
(define ed-path (moor-source (get-environment-variable "BUILD_WORKSPACE_DIRECTORY")
                             (get-environment-variable "KOMODO_CARTRIDGE_DIR")))

(define (editing?) (and ed (editor-open? ed)))
(define (degrees a) (* 180 (/ a pi)))
(define (radians a) (* pi (/ a 180)))

;; The console's (editor) command. Opens at the player, or at the start when they are not outdoors.
(define (editor)
  (km/console-close!)
  (unless ed-moor
    (unless ed-draft (set! ed-draft (moor-draft)))
    (when (file-exists? ed-path) (open-maps! maps-dir (folder-of ed-path)))
    (set! ed-given (world-revision ed-draft))
    (set! ed-given-maps (ed-maps-key))
    (set! ed-moor (make-editor ed-draft
                               (append `((path . ,ed-path) (kinds . ,editor-kinds) (layers . ,editor-layers))
                                       (list (cons 'save ed-save!)
                                             (cons 'beside (lambda (path) (open-maps! (folder-of path) (folder-of path))))
                                             (cons 'fit (lambda (e p) (fit-door ed-draft e p)))
                                             (cons 'inspect ed-inspect) (cons 'aside ed-aside))
                                       ed-view))))
  (ed-show! ed-moor ed-draft #f)
  (let ((start (ed-first (lambda (e) (eq? (entity-kind e) 'spawn)) (vector->list (world-entities ed-draft)))))
    (editor-goto! ed 'fly
                  (cond ((and (ed-playing?) (equal? (game-location game) '(cinderfell . 0)))
                         (list (game-px game) (game-py game) (+ 0.5 (game-vault-z game))
                               (degrees (game-angle game)) (degrees (atan look-pitch focal))))
                        (start (list (entity-x start) (entity-y start) 0.5 (entity-angle start) 0.0))
                        (else (list 0.5 0.5 0.5 0.0 0.0)))
                  #f))
  (when (string=? ed-path "") (editor-say! ed (string-append how-to-save "."))))

;; Has another editor take the screen.
(define (ed-show! editor world inside)
  (when (editing?) (editor-close! ed))
  (set! ed editor)
  (set! ed-scene world)
  (set! ed-inside inside)
  (set! ed-problems #f)
  (set! ed-near-key #f)
  (editor-open! ed))

;; Opens the map of a level that has one.
(define (ed-open-inside! place location)
  (let* ((m (draft-map location))
         (known (ed-first (lambda (entry) (eq? (car entry) m)) ed-insides))
         (editor (if known (cdr known) (ed-make-inside m location)))
         (start (and (not known) (ed-first (lambda (e) (eq? (entity-kind e) 'spawn)) (vector->list (world-entities m))))))
    (unless known (set! ed-insides (cons (cons m editor) ed-insides)))
    (ed-show! editor m (cons place location))
    (when start
      (editor-goto! ed 'fly (list (entity-x start) (entity-y start) 0.5 (entity-angle start) 0.0) #f))))

;; Its Save saves everything, unless another path was typed. Its Load reads just this map.
(define (ed-make-inside m location)
  (let ((path (if (string=? ed-path "") "" (map-path (folder-of ed-path) location))))
    (make-editor m
                 (append `((path . ,path) (kinds . ,map-kinds) (layers . ,map-layers))
                         (list (cons 'save (lambda (w to)
                                             (cond ((not (string=? to path)) (world-save w to))
                                                   ((not (editor-save! ed-moor)) (error (editor-message ed-moor)))))))
                         ed-view))))

(define (ed-save! w path)
  (save-all! w path)
  (for-each (lambda (entry) (editor-saved! (cdr entry))) ed-insides))

;; Tells whether the game has the maps as they are.
(define (ed-maps-key)
  (let ((changes (draft-changes)))
    (cons (car changes) (map (lambda (e) (cons (car e) (cddr e))) (cadr changes)))))

(define (ed-all-problems) (append (moor-problems ed-draft) (map-problems ed-draft)))

(define (ed-playing?) (not (memq (game-state game) '(title chargen custom-class))))

(define (ed-first ok? xs)
  (cond ((null? xs) #f) ((ok? (car xs)) (car xs)) (else (ed-first ok? (cdr xs)))))

(define (draw-editor!)
  (editor-draw! ed)
  (unless (editing?) (ed-leave!)))

;; Gives the game what was changed, unless it could not play in it.
(define (ed-leave!)
  (unless (and (= ed-given (world-revision ed-draft)) (equal? ed-given-maps (ed-maps-key)))
    (let ((problems (ed-all-problems)))
      (if (pair? problems)
          (say! game (string-append "The moor is as it was: " (car (car problems)) "."))
          (begin
            (set! ed-given (world-revision ed-draft))
            (set! ed-given-maps (ed-maps-key))
            (game-change-moor! game (lambda () (adopt-draft! ed-draft) (apply use-maps! (draft-changes)))))))))

;; ── Buttons ──

(define (ed-panel)
  (km/ui-row 18 1)
  (km/ui-label (if ed-inside (level-title (car ed-inside) (cdr ed-inside)) "Moor"))
  (when ed-inside
    (km/ui-row 22 1)
    (when (km/ui-button "ed-back" "Back to the moor") (ed-show! ed-moor ed-draft #f))
    (when ed-inside (ed-level-buttons (car ed-inside))))
  (km/ui-row 22 2)
  (when (km/ui-button "ed-check" "Check")
    (set! ed-problems (ed-check))
    (editor-say! ed (string-append (number->string (length ed-problems)) " problems")))
  (when (km/ui-button "ed-try" "Try here") (ed-try!))
  (when (and (not ed-inside) (ed-first (lambda (entry) (editor-dirty? (cdr entry))) ed-insides))
    (km/ui-row 18 1)
    (km/ui-label "Unsaved maps inside"))
  (when ed-problems
    (km/ui-row 18 1)
    (km/ui-label (cond ((null? ed-problems) "No problems")
                       ((> (length ed-problems) 40) "The first 40 problems")
                       (else "Problems, to go to")))
    (let loop ((ps ed-problems) (i 0))
      (when (and (pair? ps) (< i 40))
        (when (km/ui-button (string-append "ed-problem-" (number->string i)) (car (car ps)))
          (ed-jump! (car ps)))
        (loop (cdr ps) (+ i 1))))))

(define (ed-check)
  (if ed-inside
      (map-check (car ed-inside) (cdr ed-inside) ed-scene)
      (append (map-problems ed-draft) (moor-check ed-draft))))

;; A button for each level that has a map to open.
(define (ed-level-buttons place)
  (for-each
    (lambda (l)
      (when (and (draft-map l) (not (and ed-inside (equal? l (cdr ed-inside))))
                 (km/ui-button (string-append "ed-level-" (number->string (cdr l)))
                               (if (= (place-depth-count place) 1) "Edit inside" (string-append "Edit level " (number->string (cdr l))))))
        (ed-open-inside! place l)))
    (locations place)))

;; Under the properties of a door: turning it, baking what is behind it, and going in.
(define (ed-inspect e)
  (let ((place (entity->place ed-draft e)))
    (when place
      (km/ui-row 22 1)
      (when (km/ui-button "ed-turn" "Turn")
        (editor-put! ed (fit-door ed-draft (entity-with e 'angle (+ 90.0 (entity-angle e))) #f)))
      (when (place-door place) (ed-bake-buttons e place))
      (km/ui-row 22 1)
      (ed-level-buttons place))))

(define (ed-bake-buttons e place)
  (define (seed! n) (editor-put! ed (entity-with-prop e 'seed (modulo n 1000000))))
  (when (place-seed place)
    (km/ui-row 22 2)
    (when (km/ui-button "ed-seed-next" "Next seed") (seed! (+ 1 (place-seed place))))
    (when (km/ui-button "ed-seed-random" "Random") (seed! (int (* 1000000 (km/rand))))))
  (let ((baked (baked? place)))
    (when baked
      (km/ui-row 18 1)
      (km/ui-label (if (place-seed place) "Baked: seed unused" "Baked: plan unused"))) ; about as long as fits
    (if (and baked (eqv? ed-asking (entity-id e)))
        (begin
          (km/ui-row 18 1)
          (km/ui-label "Lose its map edits?")
          (km/ui-row 22 2)
          (when (km/ui-button "ed-rebake" "Rebake") (ed-bake! place))
          (when (km/ui-button "ed-keep" "Keep them") (set! ed-asking #f)))
        (begin
          (km/ui-row 22 1)
          (when (km/ui-button "ed-bake" (if baked "Rebake..." "Bake"))
            (if baked (set! ed-asking (entity-id e)) (ed-bake! place)))))))

(define (ed-bake! place)
  (let ((step (bake! place)))
    (set! ed-asking #f)
    (editor-step! ed-moor (car step) (cdr step))
    (editor-say! ed-moor (string-append "Baked " (place-name place)))))

;; ── Previews ──

;; Under the inspector, a map of each level behind a door, two to a row.
(define ed-preview-size 96)
(define ed-previews (make-vector 4 #f)) ; ((texture size) key . map), where a new map or key is painted again

(define (ed-aside e)
  (let ((place (entity->place ed-draft e)))
    (and place
         (let ((n (min 4 (place-depth-count place))) (step (+ ed-preview-size 8)))
           (cons (* step (quotient (+ n 1) 2))
                 (lambda (x y)
                   (do ((i 0 (+ i 1))) ((= i n))
                     (ed-draw-preview place (cons (place-id place) (+ i 1)) i
                                      (+ x 6 (* step (modulo i 2))) (+ y (* step (quotient i 2)))))))))))

(define (ed-draw-preview place location i x y)
  (let* ((m (draft-map location))
         (key (if m
                  (world-revision m)
                  (list location (place-seed place) (place-theme place) (place-danger place) (place-depth-count place) (place-plan place))))
         (old (vector-ref ed-previews i)))
    (unless (and old (eq? (cddr old) m) (equal? (cadr old) key))
      (vector-set! ed-previews i
                   (cons (ed-paint-preview! (if old (car (car old)) (km/create-texture 64 64 "nearest")) (or m (generate-map place location)))
                         (cons key m))))
    (let* ((painted (vector-ref ed-previews i)) (size (cadr (car painted))) (k (/ ed-preview-size (max (car size) (cdr size)))))
      (km/rect x y ed-preview-size ed-preview-size 14 15 19)
      (km/sprite (car (car painted)) 0 0 (car size) (cdr size)
                 (+ x (/ (- ed-preview-size (* k (car size))) 2)) (+ y (/ (- ed-preview-size (* k (cdr size))) 2))
                 (* k (car size)) (* k (cdr size)))
      (km/text (number->string (cdr location)) (+ x 3) (+ y 3) 1.5 255 245 225))))

;; One pixel to a tile, or fewer for a map too large for that, with everything in it as a dot and
;; walls darker than on the map view. Returns (texture (width . height)), with the size of the picture.
(define (ed-paint-preview! texture m)
  (let* ((w (world-width m)) (h (world-height m)) (cells (world-layer m 'tiles)) (scale (max 1 (/ (max w h) 64)))
         (across (int (/ w scale))) (down (int (/ h scale))))
    (do ((y 0 (+ y 1))) ((= y down))
      (do ((x 0 (+ x 1))) ((= x across))
        (let* ((byte (bytevector-u8-ref cells (+ (int (* scale x)) (* w (int (* scale y))))))
               (tile (assv (integer->char byte) (cddr (car map-layers))))
               (wall? (memv byte ed-plain-walls)))
          (apply km/texture-set-pixel! texture x y
                 (append (map (lambda (v) (if wall? (quotient v 3) v)) (if tile (cddr tile) '(255 0 255))) '(255))))))
    (vector-for-each
      (lambda (e)
        (let ((x (int (/ (entity-x e) scale))) (y (int (/ (entity-y e) scale))))
          (when (and (< -1 x across) (< -1 y down))
            (apply km/texture-set-pixel! texture x y (append (ed-marker-color e) '(255))))))
      (world-entities m))
    (list texture (cons across down))))
(define ed-plain-walls (map char->integer '(#\# #\m #\^ #\h)))

;; Looks down on a problem from the south, in whichever view is open.
(define (ed-jump! problem)
  (let ((x (cadr problem)) (y (caddr problem)))
    (editor-goto! ed (editor-view ed) (list x (+ y 4) 5.0 270.0 -51.0) (cdddr problem))
    (editor-say! ed (car problem))))

;; Leaves, with the player on the open ground nearest to the camera.
(define (ed-try!)
  (let* ((at (editor-spot ed)) (to (ed-open-ground (int (car at)) (int (cadr at)))) (problems (ed-all-problems))
         (location (if ed-inside (cdr ed-inside) '(cinderfell . 0))))
    (cond ((not (and (ed-playing?) (not (eq? (game-state game) 'dead)))) (editor-say! ed "Start a game first, to have someone to put here."))
          ((pair? problems) (editor-say! ed (string-append "The game cannot use this yet: " (car (car problems)) ".")))
          ((and ed-inside (game-shifting? game) (eq? (place-kind (car ed-inside)) 'dungeon))
           (editor-say! ed "This run makes dungeons of its own. Start one in the Standard World."))
          ((not to) (editor-say! ed "There is no open ground near here."))
          (else
           (editor-close! ed)
           (ed-leave!)
           (game-visit! game location (+ 0.5 (car to)) (+ 0.5 (cdr to)) (radians (caddr at)))))))

(define (ed-open-ground cx cy)
  (let ring ((r 0))
    (and (< r 12)
         (or (let loop ((y (- cy r)) (x (- cx r)))
               (cond ((> y (+ cy r)) #f)
                     ((> x (+ cx r)) (loop (+ y 1) (- cx r)))
                     ((and (= r (max (abs (- x cx)) (abs (- y cy)))) (let ((c (ed-cell x y))) (and c (ground-byte? c)))) (cons x y))
                     (else (loop y (+ x 1)))))
             (ring (+ r 1))))))

;; ── Projection ──

;; How every editor draws and picks in the fly view, for make-editor.
(define ed-view
  (list (cons 'panel (lambda () (ed-panel))) (cons 'pick (lambda at (apply ed-pick at)))
        (cons 'draw (lambda (camera) (ed-draw camera))) (cons 'screen->world (lambda at (apply ed-screen->world at)))
        (cons 'world->screen (lambda at (apply ed-world->screen at)))))

(define ed-heights ; in stories of a tile, for each byte
  (let ((v (make-vector 256 0)))
    (do ((i 0 (+ i 1))) ((= i 256) v)
      (unless (ground-byte? i) (vector-set! v i (char->height (integer->char i)))))))

;; Levels of a dungeon or building are one story, and have more kinds of tile.
(define (ed-height byte) (if ed-inside 1 (vector-ref ed-heights byte)))
(define (ed-tile byte) ((if ed-inside map-char->tile char->tile) (integer->char byte)))

(define (ed-cell x y)
  (let ((w (world-width ed-scene)))
    (and (<= 0 x) (< x w) (<= 0 y) (< y (world-height ed-scene))
         (bytevector-u8-ref (world-layer ed-scene 'tiles) (+ x (* y w))))))

;; What of a camera does not depend on the point: #(x y z cos-yaw sin-yaw cos-pitch sin-pitch).
(define (ed-lens camera)
  (let ((yaw (radians (list-ref camera 3))) (pitch (radians (list-ref camera 4))))
    (vector (car camera) (cadr camera) (caddr camera) (cos yaw) (sin yaw) (cos pitch) (sin pitch))))

;; (px py pixels-to-a-tile), or #f behind the camera.
(define (ed-project l x y z)
  (let* ((dx (- x (vector-ref l 0))) (dy (- y (vector-ref l 1))) (dz (- z (vector-ref l 2)))
         (cy (vector-ref l 3)) (sy (vector-ref l 4)) (cp (vector-ref l 5)) (sp (vector-ref l 6))
         (flat (+ (* dx cy) (* dy sy))) (depth (+ (* flat cp) (* dz sp))))
    (and (> depth 0.05)
         (let ((k (/ focal depth)))
           (list (+ (/ screen-w 2) (* k (- (* dy cy) (* dx sy)))) (- (/ screen-h 2) (* k (- (* dz cp) (* flat sp)))) k)))))

(define (ed-world->screen camera x y z) (ed-project (ed-lens camera) x y z))

;; Follows the pointer's ray to the first wall or to the ground, whichever is nearer. The
;; tile the camera is in does not count, so that one can look out of a wall.
(define (ed-screen->world camera sx sy)
  (let* ((l (ed-lens camera)) (x (vector-ref l 0)) (y (vector-ref l 1)) (z (vector-ref l 2))
         (cy (vector-ref l 3)) (sn (vector-ref l 4)) (cp (vector-ref l 5)) (sp (vector-ref l 6))
         (a (/ (- sx (/ screen-w 2)) focal)) (b (/ (- (/ screen-h 2) sy) focal))
         (ahead (- cp (* b sp)))
         (dx (- (* cy ahead) (* sn a))) (dy (+ (* sn ahead) (* cy a))) (dz (+ sp (* b cp)))
         (ddx (if (= dx 0) 1e30 (abs (/ 1.0 dx)))) (ddy (if (= dy 0) 1e30 (abs (/ 1.0 dy))))
         (ground (let ((t (if (= dz 0) -1 (/ (- z) dz)))) (if (< t 0) 1e30 t)))
         (end (* 2 (ed-reach z))))
    (define (at t) (list (+ x (* t dx)) (+ y (* t dy)) 0.0))
    (let loop ((mx (int x)) (my (int y)) (t 0.0) (first? #t)
               (tx (* ddx (if (< dx 0) (- x (int x)) (- (+ 1 (int x)) x))))
               (ty (* ddy (if (< dy 0) (- y (int y)) (- (+ 1 (int y)) y)))))
      (let* ((next (min tx ty)) (c (ed-cell mx my)) (z0 (+ z (* t dz))) (z1 (+ z (* next dz))))
        (cond ((> t end) #f)
              ((and c (not (ground-byte? c)) (not first?) (< (min z0 z1) (ed-height c)) (> (max z0 z1) 0))
               (list (clamp (+ x (* (+ t 1e-4) dx)) mx (+ mx 0.999)) (clamp (+ y (* (+ t 1e-4) dy)) my (+ my 0.999)) 0.0))
              ((<= ground next) (at ground))
              ((< tx ty) (loop (if (< dx 0) (- mx 1) (+ mx 1)) my next #f (+ tx ddx) ty))
              (else (loop mx (if (< dy 0) (- my 1) (+ my 1)) next #f tx (+ ty ddy))))))))

;; ── In 3D ──

;; How far walls and entities are drawn: farther from higher up.
(define (ed-reach z) (clamp (* 2 (abs z)) 80 128))

(define ed-meshes '()) ; ((kind . texture) . mesh)
(define (ed-mesh! kind tex make)
  (let ((key (cons kind tex)))
    (cdr (or (assoc key ed-meshes)
             (let ((entry (cons key (make tex))))
               (set! ed-meshes (cons entry ed-meshes))
               entry)))))

;; A wall on the tile from (0, 0) to (1, 1), so many stories tall. Two stories show the whole
;; picture and one its lower half, or indoors the whole, as in the game. The faces across x are darker.
(define (ed-wall-mesh height inside?)
  (define (sides z)
    (if (= z height)
        `((255 0 0 ,z 0  1 ,z 0  1 ,z 1  0 ,z 1))
        (let* ((h (min height (+ z 2))) (v (if inside? 0 (- 1 (/ (- h z) 2)))))
          (append `((180 ,v 0 ,h 1  1 ,h 1  1 ,z 1  0 ,z 1) (180 ,v 1 ,h 0  0 ,h 0  0 ,z 0  1 ,z 0)
                    (225 ,v 0 ,h 0  0 ,h 1  0 ,z 1  0 ,z 0) (225 ,v 1 ,h 1  1 ,h 0  1 ,z 0  1 ,z 1))
                  (sides h)))))
  (lambda (tex)
    (let ((quads (sides 0)))
      (km/create-mesh (apply append (map cddr quads))
                      (apply append (map (lambda (q) '(0 1 0  0 1 0  0 1 0  0 1 0)) quads))
                      (apply append (map (lambda (q) (make-list 12 (car q))) quads))
                      (let loop ((i (- (length quads) 1)) (acc '()))
                        (if (< i 0) acc (loop (- i 1) (append (map (lambda (n) (+ n (* 4 i))) '(0 1 2 0 2 3)) acc))))
                      (apply append (map (lambda (q) (list 0 (cadr q) 1 (cadr q) 1 1 0 1)) quads))
                      tex))))

;; Ground of one color on that tile, just over the packed ash.
(define (ed-tile-mesh color) (flat-mesh 0 0 1 1 0.02 color))

;; A picture standing on the origin, one tile wide and tall.
(define (ed-sprite-mesh tex)
  (km/create-mesh '(-0.5 1 0  0.5 1 0  0.5 0 0  -0.5 0 0) '(0 1 0  0 1 0  0 1 0  0 1 0) (make-list 12 255)
                  '(0 1 2 0 2 3) '(0 0  1 0  1 1  0 1) tex))

;; Packed ash, with a faint line around each tile to build by.
(define ed-ground-tex #f)
(define (ed-ground-mesh!)
  (unless ed-ground-tex
    (set! ed-ground-tex (km/create-texture 16 16 "nearest"))
    (do ((y 0 (+ y 1))) ((= y 16))
      (do ((x 0 (+ x 1))) ((= x 16))
        (let ((n (if (or (= x 0) (= y 0)) 0.72 (+ 0.86 (* 0.02 (modulo (+ (* x x 7) (* y 13) (* x y 5)) 11))))))
          (km/texture-set-pixel! ed-ground-tex x y (int (* n 98)) (int (* n 82)) (int (* n 67)) 255)))))
  (let ((w (world-width ed-scene)) (h (world-height ed-scene)))
    (ed-mesh! (cons w h) ed-ground-tex
              (lambda (tex)
                (km/create-mesh (list 0 0 0  w 0 0  w 0 h  0 0 h) '(0 1 0  0 1 0  0 1 0  0 1 0) (make-list 12 255)
                                '(0 1 2 0 2 3) (list 0 0  w 0  w h  0 h) tex)))))

;; What is near the camera, looked up again when the world changes or the camera has flown
;; into another area.
(define ed-near-key #f)
(define ed-walls '())    ; (mesh . places) for each kind of tile but packed ash
(define ed-entities '())
(define ed-area 16)      ; tiles

(define (ed-look-around! camera)
  (let* ((bx (int (/ (car camera) ed-area))) (by (int (/ (cadr camera) ed-area))) (reach (ed-reach (caddr camera)))
         (steps (int (/ reach ed-area))) (key (list (world-revision ed-scene) bx by steps)))
    (unless (equal? key ed-near-key)
      (set! ed-near-key key)
      (let ((x0 (* ed-area (- bx steps))) (x1 (* ed-area (+ bx steps 1)))
            (y0 (* ed-area (- by steps))) (y1 (* ed-area (+ by steps 1))))
        (set! ed-walls (ed-walls-in (max 0 x0) (max 0 y0)
                                    (min x1 (world-width ed-scene)) (min y1 (world-height ed-scene))))
        (set! ed-entities (ed-entities-in (world-entities ed-scene) x0 y0 x1 y1))))))

(define (ed-walls-in x0 y0 x1 y1)
  (let ((cells (world-layer ed-scene 'tiles)) (w (world-width ed-scene)) (places (make-vector 256 '())))
    (when (< x0 x1)
      (do ((y y0 (+ y 1))) ((>= y y1)) (ed-scan-row! cells (* y w) x0 x1 y places)))
    (unless ed-inside (ed-put-doors! places x0 y0 x1 y1))
    (let loop ((byte 0) (acc '()))
      (cond ((= byte 256) acc)
            ((and (pair? (vector-ref places byte)) (ed-tile byte))
             => (lambda (tile)
                  (loop (+ byte 1)
                        (cons (cons (if (ground-tile? tile)
                                        (ed-mesh! 'ground (land-color tile) ed-tile-mesh)
                                        (let ((h (ed-height byte)) (inside? (and ed-inside #t)))
                                          (ed-mesh! (cons h inside?) (vector-ref wall-textures tile) (ed-wall-mesh h inside?))))
                                    (vector-ref places byte))
                              acc))))
            (else (loop (+ byte 1) acc))))))

;; The doors of dungeons and buildings stand in place of the wall they are in, as the game puts them.
(define (ed-put-doors! places x0 y0 x1 y1)
  (for-each
    (lambda (e)
      (let ((x (int (entity-x e))) (y (int (entity-y e))) (door (case (entity-kind e) ((dungeon) 66) ((building) 68) (else #f))))
        (when (and door (ed-cell x y))
          (let ((wall (ed-cell x y)) (place (list x 0 y)))
            (vector-set! places wall (filter (lambda (p) (not (equal? p place))) (vector-ref places wall)))
            (vector-set! places door (cons place (vector-ref places door)))))))
    (ed-entities-in (world-entities ed-scene) x0 y0 x1 y1)))

;; A loop of its own, because the runtime compiles such loops well.
(define (ed-scan-row! cells row x end y places)
  (when (< x end)
    (let ((c (bytevector-u8-ref cells (+ row x))))
      (unless (eq? c 46) (vector-set! places c (cons (list x 0 y) (vector-ref places c)))))
    (ed-scan-row! cells row (+ x 1) end y places)))

(define (ed-entities-in all x0 y0 x1 y1)
  (let loop ((i (- (vector-length all) 1)) (acc '()))
    (if (< i 0)
        acc
        (let* ((e (vector-ref all i)) (x (entity-x e)) (y (entity-y e)))
          (loop (- i 1) (if (and (<= x0 x) (< x x1) (<= y0 y) (< y y1)) (cons e acc) acc))))))

;; An entity's picture and how many tiles tall it is, as (art . height), or #f for one that
;; has none and gets a marker.
(define (ed-picture e camera)
  (guard (err (#t #f)) ; a property that is missing or wrong, which a check reports
    (case (entity-kind e)
      ((person townsfolk resident guard)
       (let* ((species (if (eq? (entity-kind e) 'person)
                           (person-species (entity-prop e 'id))
                           (entity-prop e 'species)))
              (toward (atan (- (cadr camera) (entity-y e)) (- (car camera) (entity-x e))))
              (away? (> (abs (wrap-angle (- toward (radians (entity-angle e))))) (/ pi 2))))
         (cons (person-art species (if away? 'back 'front)) (race-height (find-race species)))))
      ((clutter weapon armor organ key arrow) (ed-thing-picture (thing-art! (find-thing (entity-kind e) (entity-prop e 'id)))))
      ((gold potion reliquary crypt-key barrel) (cons (cdr (assq (entity-kind e) sprites)) 0.4))
      ((chest) (cons (cdr (assq 'chest-locked sprites)) 0.5))
      ((plant) (ed-thing-picture (thing-art! (entity-prop e 'id))))
      ((shelf table bed signpost inscription campfire)
       (ed-thing-picture (item-art! (cons 'furniture (entity-kind e))
                                    (lambda () (art->texture (furnishing-art (entity-kind e)))))))
      (else
       (let ((creature (assq (entity-kind e) creature-kinds)))
         (and creature (cons (creature-art! (car creature) 'walk-1) (list-ref creature 10))))))))

(define (ed-thing-picture art) (cons art (* item-pixel (vector-ref art 2))))

(define (ed-width picture)
  (let ((art (car picture))) (* (cdr picture) (/ (vector-ref art 1) (vector-ref art 2)))))

;; Doors stand in walls, so their markers float over them.
(define (ed-marker-z e) (+ (entity-z e) (cond ((memq (entity-kind e) '(house-door dungeon-entrance dungeon building)) 2.4)
                                         ((memq (entity-kind e) '(stairs-down locked-door secret)) 1.4)
                                         ((assq (entity-kind e) editor-kinds) 1.0)
                                         (else 0.5))))

(define (ed-marker-color e)
  (let ((outdoors (assq (entity-kind e) marker-colors)) (indoors (assq (entity-kind e) map-kinds)))
    (cond (outdoors (cdr outdoors)) (indoors (caddr indoors)) (else '(255 0 255)))))

(define (ed-draw camera)
  (let ((l (ed-lens camera)) (reach (ed-reach (caddr camera))))
    (ed-look-around! camera)
    (km/clear 205 150 110)
    (km/camera! (vector-ref l 0) (vector-ref l 2) (vector-ref l 1)
                (* (vector-ref l 3) (vector-ref l 5)) (vector-ref l 6) (* (vector-ref l 4) (vector-ref l 5))
                (* 2 (atan (/ (/ screen-h 2) focal))))
    (km/sun! 0 1 0 0 0 0)
    (km/ambient! 255 255 255) ; always noon, to see by
    (km/haze! (* 0.6 (+ reach (abs (caddr camera)))) (+ reach (abs (caddr camera))) 205 150 110)
    (km/draw-mesh (ed-ground-mesh!) '(0 0 0))
    (for-each (lambda (wall) (km/draw-meshes (car wall) (cdr wall))) ed-walls)
    (let ((turn (atan (- (vector-ref l 3)) (- (vector-ref l 4)))))
      (for-each
        (lambda (e)
          (let ((picture (ed-picture e camera)))
            (if picture
                ;; Alpha just under 255 makes the clear pixels of a picture clear.
                (km/draw-mesh (ed-mesh! 'sprite (vector-ref (car picture) 0) ed-sprite-mesh)
                              (list (entity-x e) (entity-z e) (entity-y e) turn 0 0 (ed-width picture) (cdr picture) 1)
                              255 255 255 254)
                (ed-draw-marker l e))
            (ed-draw-label l e)))
        ed-entities))))

(define (ed-draw-marker l e)
  (let ((p (ed-project l (entity-x e) (entity-y e) (ed-marker-z e)))
        (color (ed-marker-color e)))
    (when p
      (let ((r (clamp (* 0.15 (caddr p)) 3 14)))
        (km/circle (car p) (cadr p) (+ r 2) 20 16 14)
        (apply km/circle (car p) (cadr p) r color)))))

;; What a nearby entity is, where its picture does not say.
(define (ed-draw-label l e)
  (let* ((what (case (entity-kind e)
                 ((spawn) (if ed-inside "Way in" "Start"))
                 ((person house-door) (entity-prop e 'id))
                 ((dungeon-entrance) (entity-prop e 'to))
                 ((townsfolk resident guard landmark settlement wayside site dungeon building anchor) (entity-prop e 'name))
                 ((signpost inscription) (entity-prop e 'text))
                 (else #f)))
         (what (if (symbol? what) (symbol->string what) what))
         (p (and (string? what) (ed-project l (entity-x e) (entity-y e) (ed-marker-z e)))))
    (when (and p (> (caddr p) 40)) ; within about 16 tiles
      (km/text what (+ (car p) 18) (- (cadr p) 5) 1.5 255 245 225))
    ;; How far the selected creature goes, or from how far a place is named.
    (when (eqv? (entity-id e) (editor-selected ed))
      (let ((radius (if (assq (entity-kind e) creature-kinds) roam (entity-prop e 'radius))))
        (when (real? radius) (ed-draw-ring l (entity-x e) (entity-y e) radius))))))

(define (ed-draw-ring l x y r)
  (let loop ((i 0) (from #f))
    (when (<= i 32)
      (let* ((a (* i (/ pi 16))) (to (ed-project l (+ x (* r (cos a))) (+ y (* r (sin a))) 0.02)))
        (when (and from to) (km/line (car from) (cadr from) (car to) (cadr to) 2 230 70 60))
        (loop (+ i 1) to)))))

;; The ID of the entity whose picture or marker is under the pointer, the nearest of several.
(define (ed-pick camera mx my)
  (let ((l (ed-lens camera)))
    (let loop ((es ed-entities) (best #f) (size 0))
      (if (null? es)
          best
          (let* ((e (car es)) (picture (ed-picture e camera))
                 (p (ed-project l (entity-x e) (entity-y e) (if picture (entity-z e) (ed-marker-z e))))
                 (k (if p (caddr p) 0))
                 (w (if picture (max 8 (* 0.5 k (ed-width picture))) 16))
                 (up (and picture p (ed-project l (entity-x e) (entity-y e) (+ (entity-z e) (cdr picture)))))
                 (top (cond (up (cadr up)) (p (- (cadr p) 16)) (else 0))))
            (if (and p (> k size) (<= (abs (- mx (car p))) w) (<= (- top 4) my (+ (cadr p) (if picture 4 16))))
                (loop (cdr es) (entity-id e) k)
                (loop (cdr es) best size)))))))
