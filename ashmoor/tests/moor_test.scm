;; A full-size moor, 2560x2560, with 10,000 creatures, 10,000 items, and 400 people: what is near the
;; player, saving and loading it, and how long things take. Times are printed; they are
;; checked against the budgets only when ASHMOOR_PERF is set, for an optimized build:
;;   bazel test -c opt //ashmoor:moor_test --test_env=ASHMOOR_PERF=1 --test_output=all
;; include resolves against the runfiles root, where Bazel runs tests.
(import (scheme base) (scheme inexact) (scheme time) (scheme write) (scheme process-context) (check)
        (ashmoor rng) (ashmoor people) (ashmoor save)
        (only (prefix (komodo world) km:) km:make-world km:world-add-entity! km:world-cell-set! km:world-put-entity! km:entity-with)
        (only (ashmoor game_crypt) make-level level-creatures level-items level-world make-item)
        (only (ashmoor game_save) game->save-data encode-level apply-level-delta!)
        (only (ashmoor game_state) %levels %levels-set! enter-world! %vault-z-set! creatures-near items-near people-near))
(include "ashmoor/main.scm")

(define perf? (get-environment-variable "ASHMOOR_PERF"))
(define (ms-since start) (* 1000.0 (/ (- (current-jiffy) start) (jiffies-per-second))))
(define (report! name ms budget)
  (display name) (display ": ") (display (/ (round (* 100 ms)) 100)) (display " ms\n")
  (when perf? (check-true (list name "is within" budget "ms") (<= ms budget))))
(define-syntax timed
  (syntax-rules ()
    ((_ name budget body ...)
     (let ((start (current-jiffy)))
       (let ((result (begin body ...)))
         (report! name (ms-since start) budget)
         result)))))

(define (fill! bytes b) (bytevector-copy! bytes 0 (make-bytevector (bytevector-length bytes) b)))

(define size 2560)
(define rng (make-rng 203))

;; One patch in twenty tiles walls, some of them tall, laid 10 by 10.
(define patch 256)
(define wall-count (quotient (* patch patch) 20))
(define tiles (make-bytevector (* size size) tile:floor))
(define tall '())
(do ((i 0 (+ i 1))) ((= i wall-count))
  (let ((x (rng-int! rng 0 (- patch 1))) (y (rng-int! rng 0 (- patch 1))))
    (bytevector-u8-set! tiles (+ x (* y size)) (if (even? i) tile:cliff tile:stone))
    (when (= 0 (modulo i 50)) (set! tall (cons (list x y (+ 3 (modulo i 7))) tall)))))
(do ((y 0 (+ y 1))) ((= y size))
  (let ((from (* (modulo y patch) size)))
    (do ((x (if (< y patch) patch 0) (+ x patch))) ((>= x size))
      (bytevector-copy! tiles (+ x (* y size)) tiles from (+ from patch)))))

(define (open-spot!)
  (let ((x (rng-int! rng 0 (- size 1))) (y (rng-int! rng 0 (- size 1))))
    (if (= tile:floor (bytevector-u8-ref tiles (+ x (* y size))))
        (list (+ x 0.5) (+ y 0.5))
        (open-spot!))))
(define (many n make)
  (let loop ((i 0) (acc '())) (if (= i n) acc (loop (+ i 1) (cons (apply make (open-spot!)) acc)))))
(define kinds '(rat skeleton gulp-hound chitin-stalker lantern-maw pale-choirist))
(define creature-spots (many 10000 (lambda (x y) (list (rng-pick! rng kinds) x y))))
(define item-spots (many 10000 (lambda (x y) (list 'gold x y (rng-int! rng 1 20)))))

(define (load-moor)
  (let ((w (make-world 'exterior "Test Moor" size size (bytevector-copy tiles) 1280.5 1280.5 0.0 '())))
    (make-level 0 w
                (map (lambda (s) (apply make-item s)) item-spots)
                (map (lambda (s) (apply make-creature s)) creature-spots)
                '() '() '() #f '() '())))

;; More townsfolk, spread over the moor.
(for-each
  (lambda (spot)
    (let ((id (string->symbol (string-append "wanderer-" (number->string (car spot)) "-" (number->string (cadr spot))))))
      (add-person!
        `(,id (name . "Wanderer") (species . ashlander) (guild . #f) (rank . 0)
              (home (cinderfell . 0) ,(car spot) ,(cadr spot) 0) (services) (lessons) (level . 1)
              (disposition . 50) (response . flee) (carries) (look . ilsa)))))
  (many 400 list))

(km-init)
(start-run! game 42 (car classes))
(define level (timed "building the map" 2000 (load-moor)))
(define moor (level-world level))
(for-each (lambda (t) (height-set! moor (car t) (cadr t) (caddr t))) tall)

;; ponytail: the moor stands in for Cinderfell until #163 adds an exterior to the place table.
(define (install! level)
  (%levels-set! game (cons (cons '(cinderfell . 0) level) (cdr (%levels game)))))
(install! level)
(define (go! x y angle) (enter-world! game moor x y angle))

;; Only what is near is looked up, wherever the player stands.
(define spots '((3.5 3.5) (1280.5 1280.5) (2556.5 3.5) (640.5 1900.5) (2556.5 2556.5)))
(define (clear-spot! spot)
  (do ((dy -1 (+ dy 1))) ((> dy 1))
    (do ((dx -1 (+ dx 1))) ((> dx 1))
      (tile-set! moor (+ (car spot) dx) (+ (cadr spot) dy) tile:floor))))
(for-each clear-spot! spots)
(for-each
  (lambda (s)
    (check-true (list "few creatures looked up at" s) (< (length (creatures-near game (car s) (cadr s) 24)) 60))
    (check-true (list "few items looked up at" s) (< (length (items-near game (car s) (cadr s) 24)) 60))
    (check-true (list "few people looked up at" s) (< (length (people-near game (car s) (cadr s) 24)) 20)))
  spots)

;; Taking an item far from the origin removes that one.
(let* ((it (car (items-near game 2000 2000 60))) (x (item-x it)) (y (item-y it)))
  (define (here) (filter (lambda (o) (eq? o it)) (items-near game x y 1)))
  (go! x y 0.0)
  (check-equal "it lies there" 1 (length (here)))
  (game-key! game 'e)
  (check-equal "and is taken" 0 (length (here)))
  (check-equal "alone" 9999 (length (game-items game))))

;; A creature is found again after a long walk.
(let ((cr (make-creature 'wight 1290.5 1280.5)))
  (define lvl (make-level 0 moor '() (list cr) '() '() '() #f '() '()))
  (install! lvl)
  (go! 1280.5 1280.5 0.0)
  (creature-wake! cr)
  (do ((x 1280.5 (- x 0.04))) ((< x 1220))
    (do ((dy -2 (+ dy 1))) ((> dy 2)) (tile-set! moor (- x 1) (+ 1280.5 dy) tile:floor))
    (game-teleport! game x 1280.5 0.0)
    (character-health-set! (game-character game) (max-health (game-character game)))
    (game-update! game 1/30 0 0 0))
  (check-true "it followed" (< (creature-x cr) 1240))
  (check-equal "and is looked up where it went" (list cr)
               (creatures-near game (creature-x cr) (creature-y cr) 2))
  (install! level))

;; So is someone who runs away.
(let* ((p (game-person game (car (reverse (people-ids))))) (b (person-body p)) (x (creature-x b)) (y (creature-y b)))
  (do ((dy -1 (+ dy 1))) ((> dy 1))
    (do ((dx -2 (+ dx 1))) ((> dx 30)) (tile-set! moor (+ x dx) (+ y dy) tile:floor)))
  (go! (- x 1) y 0.0)
  (creature-hurt! b 1)
  (do ((i 0 (+ i 1))) ((= i 90))
    (game-teleport! game (- (creature-x b) 1) (creature-y b) 0.0)
    (game-update! game 1/30 0 0 0))
  (check-true "they ran" (> (+ (abs (- (creature-x b) x)) (abs (- (creature-y b) y))) 3))
  (check-true "and are looked up where they are"
              (memq p (people-near game (creature-x b) (creature-y b) 0))))

;; Frames, with the automap closed and at each zoom: the median, at the slowest spot.
(define frames (if perf? 61 3))
(define (insert x xs) (if (or (null? xs) (<= x (car xs))) (cons x xs) (cons (car xs) (insert x (cdr xs)))))
(define (frame-ms)
  (when (> height 0) (%vault-z-set! game (inexact height)))
  (let ((start (current-jiffy)))
    (game-turn! game (/ 6.283 frames))
    (character-health-set! (game-character game) (max-health (game-character game)))
    (km-update 1/60)
    (km-draw)
    (ms-since start)))
(define height 0) ; tiles up that each frame is seen from
(define (median-frame spot)
  (go! (car spot) (cadr spot) 0.0)
  (frame-ms)
  (let loop ((i 0) (times '()))
    (if (= i frames)
        (list-ref times (quotient frames 2))
        (loop (+ i 1) (insert (frame-ms) times)))))
(define (slowest-frame! map-open?)
  (unless (eq? map-open? (game-show-map? game)) (game-key! game 'm))
  (apply max (map median-frame spots)))
(go! 1280.5 1280.5 0.0)
(timed "first frame on the map" 1000 (km-update 1/60) (km-draw))
(report! "a frame" (slowest-frame! #f) 8)
(for-each
  (lambda (view)
    (set! height (car view))
    (set! look-pitch (cadr view))
    (report! (string-append "a frame from " (number->string height) " tiles up, looking "
                            (if (< look-pitch 0) "down" "ahead"))
             ;; ponytail: this map is denser than a moor will be, so roofs and pillars a few
             ;; tiles below the eye cost a little more than the 8 ms that high views keep to.
             (slowest-frame! #f) (if (>= height 30) 8 10)))
  '((2 0) (2 -183) (10 0) (10 -183) (30 0) (30 -183) (320 0) (320 -183)))
(set! height 0)
(set! look-pitch 0)

;; Everything explored.
(explore! moor 1280 1280 3)
(fill! (world-explored moor) 1)
(set! map-world #f)
(timed "drawing the whole automap for the first time" 1000 (sync-map!))
(do ((zoom 0 (+ zoom 1))) ((= zoom (length (map-spans moor))))
  (set! map-zoom zoom)
  (report! (string-append "a frame with the automap at zoom " (number->string zoom))
           (slowest-frame! #t) 8))
(check-equal "it zooms out to the whole moor" size (car (reverse (map-spans moor))))

;; Saving and loading.
(define path (string-append (or (get-environment-variable "TEST_TMPDIR") "/tmp") "/moor-save.scm"))
(for-each (lambda (cr) (creature-hurt! cr 9999))
          (let loop ((cs (level-creatures level)) (i 0)) (if (= i 1000) '() (cons (car cs) (loop (cdr cs) (+ i 1))))))
(check-true "saves" (timed "saving with every tile explored" 500 (game-save! game path)))
(define saved (timed "reading the save" 2000 (read-save-file path)))
(define delta (cdr (assoc '(cinderfell . 0) (save-data-crypts saved))))
(check-equal "a fully explored map is one run" (list 0 (* size size)) (cdr (assq 'explored delta)))
(define again
  (timed "building the map and applying the save" 2000
    (let ((lvl (load-moor))) (apply-level-delta! (game-character game) lvl delta) lvl)))
(check-true "all still explored" (equal? (world-explored moor) (world-explored (level-world again))))
(check-equal "the dead stay dead" 1000
             (length (filter (lambda (cr) (not (creature-alive? cr))) (level-creatures again))))
(check-equal "what was taken stays taken" 9999 (length (level-items again)))
(check-true "a second save is the same" (equal? delta (encode-level again)))

;; A map crossed by long walks, each seven tiles wide.
(fill! (world-explored moor) 0)
(do ((y 0 (+ y 1))) ((= y size))
  (do ((x 10 (+ x 256))) ((>= x size))
    (bytevector-copy! (world-explored moor) (+ x (* y size)) (make-bytevector 7 1))))
(check-true "saves in part" (timed "saving with ten trails explored" 500 (game-save! game path)))
(let ((lvl (load-moor)))
  (apply-level-delta! (game-character game) lvl (cdr (assoc '(cinderfell . 0) (save-data-crypts (read-save-file path)))))
  (check-true "each trail is remembered" (equal? (world-explored moor) (world-explored (level-world lvl)))))

;; Cinderfell remembers too, and keeps its people.
(start-run! game 42 (car classes))
(explore! (game-town game) 4 4 3)
(let ((before (bytevector-copy (world-explored (game-town game)))) (people (length (game-people game))))
  (game-save! game path)
  (start-run! game 7 (car classes))
  (check-true "loads" (game-load! game path))
  (check-true "the town's automap is kept" (equal? before (world-explored (game-town game))))
  (check-equal "its people stay" people (length (game-people game))))
;; The world editor on a map as large, with as many things on it: a frame of the fly view with
;; a tile painted, one with an entity moved, and one in flight. The engine times its own map view.
(let ((w (km:make-world size size '((tiles . #\.)))) (cells (make-bytevector (* size size) 46)))
  (do ((i 0 (+ i 1))) ((= i (* size size)))
    (unless (eq? (bytevector-u8-ref tiles i) 0) (bytevector-u8-set! cells i (if (even? i) 35 83))))
  (bytevector-copy! (world-layer w 'tiles) 0 cells)
  (for-each (lambda (s) (km:world-add-entity! w 'clutter (cadr s) (caddr s) 0.0 0.0 '((id . cup)))) item-spots)
  (km:world-add-entity! w 'spawn 1280.5 1280.5 0.0 0.0 '((name . "Test Moor")))
  (set! ed-draft w))
(define (editor-frames name height change!)
  (define (frame i)
    (let ((start (current-jiffy)))
      (change! i)
      (km-update 1/60)
      (km-draw)
      (ms-since start)))
  (editor-goto! ed 'fly (list 1280.5 1280.5 height 30.0 -25.0) #f)
  (frame 0)
  (let loop ((i 1) (times '()))
    (if (> i frames)
        (report! name (list-ref times (quotient frames 2)) 8)
        (loop (+ i 1) (insert (frame i) times)))))
(editor)
(for-each
  (lambda (height)
    (define (at what) (string-append what " in the editor, " (number->string height) " tiles up"))
    (editor-frames (at "painting") height (lambda (i) (km:world-cell-set! ed-draft 'tiles (+ 1285 i) 1290 (if (even? i) 46 35))))
    (editor-frames (at "moving an entity") height
                   (lambda (i) (km:world-put-entity! ed-draft (km:entity-with (vector-ref (world-entities ed-draft) 5) 'x (+ 1285.5 i)))))
    (editor-frames (at "flying") height
                   (lambda (i) (editor-goto! ed 'fly (list (+ 1280.5 i) 1280.5 height 30.0 -25.0) #f))))
  '(6.0 80.0))
(check-true "picks a tile from up there" (ed-screen->world (editor-camera ed) (/ (km/width) 2) (/ (km/height) 2)))
(editor-close! ed)

(check-done)
