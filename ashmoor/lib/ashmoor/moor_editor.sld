;; What the world editor needs to know about the moor: its tiles and kinds of entity, what is
;; wrong with it, and where to save it. main.scm draws it.
(define-library (ashmoor moor_editor)
  (export moor-draft adopt-draft! ground-byte? editor-layers editor-kinds marker-colors moor-check placement-problems walkable-byte? flood! save-moor! moor-source how-to-save)
  (import (scheme base) (scheme file) (scheme inexact) (scheme process-context) (ashmoor world) (ashmoor moor) (only (ashmoor creature) creature-kinds) (only (ashmoor place) on-step?)
          (only (komodo world) make-world world-assign! world-save world-width world-height world-layer world-cell
                world-entities entity-id entity-kind entity-x entity-y entity-angle))
  (begin
    ;; A world to edit, so that the game never sees one that is half changed. It shares its
    ;; tiles with the game's, any of which is safe.
    (define (moor-draft)
      (let ((w (make-world 1 1 '()))) (world-assign! w moor) w))

    ;; Gives the game what is in the draft.
    (define (adopt-draft! w) (world-assign! moor w))

    ;; See make-editor in the engine's guide for the form of these.
    (define editor-layers
      '((tiles tiles (#\. "Ground" 98 82 67) (#\# "Cliff 2" 102 87 72) (#\^ "Cliff 4" 86 72 59) (#\A "Cliff 9" 70 58 47)
               (#\h "House" 205 192 168) (#\D "House door" 125 82 48) (#\B "Dungeon door" 60 44 34) (#\w "Shrine" 255 150 40)
               (#\S "Stone 2" 125 118 110) (#\I "Stone 6" 108 101 94) (#\P "Stone 8" 92 86 80) (#\T "Stone 12" 76 71 66)
               (#\m "Moss 3" 70 100 58) (#\M "Moss 5" 54 80 45)
               (#\= "Road" 160 136 102) (#\~ "Water" 52 80 98) (#\, "Marsh" 68 82 48)
               (#\: "Ash" 116 112 110) (#\' "Heath" 112 70 92) (#\; "Sand" 176 160 118) (#\` "Black glass" 58 66 74)
               (#\% "Lava" 226 88 24))))

    ;; Is this byte of the tiles layer ground, rather than something that stands on it?
    (define ground-bytes
      (let ((v (make-vector 256 #f)))
        (do ((i 0 (+ i 1))) ((= i 256) v) (vector-set! v i (open-ground? i)))))
    (define (ground-byte? byte) (vector-ref ground-bytes byte))

    ;; Ground that nobody is hurt by walking on.
    (define walkable-bytes
      (let ((v (vector-copy ground-bytes))) (vector-set! v (char->integer #\%) #f) v))
    (define (walkable-byte? byte) (vector-ref walkable-bytes byte))

    (define marker-colors
      (append
       '((spawn 90 230 120) (person 235 190 120) (townsfolk 220 160 160) (resident 240 190 190) (guard 120 150 230) (house-door 170 110 60) (dungeon-entrance 190 80 220)
         (dungeon 190 80 220) (building 170 110 60)
         (shelf 140 100 70) (table 160 120 80) (clutter 200 200 210) (gold 240 200 60) (potion 210 60 90) (signpost 240 220 90) (landmark 120 190 240)
         (settlement 120 230 220) (wayside 150 210 150) (inscription 190 190 180) (campfire 255 140 40) (plant 130 190 80)
         (chest 230 190 60) (site 250 250 120))
       (map (lambda (k) (list (car k) 230 70 60)) creature-kinds)))

    (define labels
      (append
       '((spawn . "Game start") (person . "Person") (townsfolk . "Townsfolk") (resident . "Resident") (guard . "Guard") (house-door . "House door")
         (dungeon-entrance . "Named dungeon") (dungeon . "Dungeon") (building . "Building") (shelf . "Shelf") (table . "Table") (clutter . "Item") (gold . "Marks") (potion . "Potion")
         (signpost . "Signpost") (landmark . "Landmark") (settlement . "Settlement") (wayside . "Small place")
         (inscription . "Inscription") (campfire . "Campfire") (plant . "Plant") (chest . "Chest")
         (site . "Empty site"))
       (map (lambda (k) (cons (car k) (cadr k))) creature-kinds)))

    (define editor-kinds
      (map (lambda (kind)
             (cons (car kind)
                   (cons (cdr (assq (car kind) labels))
                         (cons (cdr (assq (car kind) marker-colors))
                               (map (lambda (p)
                                      (let ((known (cdr p)))
                                        (cond ((eq? known 'text) (list (car p) 'text "Unnamed"))
                                              ((vector? known)
                                               (list (car p) 'number (vector-ref known 2)
                                                     (vector-ref known 0) (vector-ref known 1)))
                                              (else (cons (car p) (cons 'choice known))))))
                                    (cdr kind))))))
           entity-kinds))

    ;; ── Check ──

    ;; Everything wrong, as (text x y . entity ID or #f), what would stop the game first.
    ;; ponytail: walks every tile, which takes a few seconds on a full-size map
    (define (moor-check w)
      (append (moor-problems w) (placement-problems w)))

    (define (cell v) (exact (floor v)))
    (define door-tiles (list (cons 'house-door (char->integer #\D)) (cons 'dungeon-entrance (char->integer #\B))))
    (define wall-kinds '(dungeon building stairs-down)) ; which face out of a wall of any kind

    ;; What is out of place, on the moor or in the map of a dungeon or building.
    (define (placement-problems w)
      (let* ((width (world-width w)) (cells (world-layer w 'tiles)) (all (vector->list (world-entities w)))
             (seen (make-bytevector (bytevector-length cells) 0)))
        (define (problem e text)
          (cons (string-append (symbol->string (entity-kind e)) " " (number->string (entity-id e)) text)
                (cons (entity-x e) (cons (entity-y e) (entity-id e)))))
        (define (open? x y) (let ((byte (world-cell w 'tiles (cell x) (cell y)))) (and byte (walkable-byte? byte))))
        (define (reached? x y) (= 1 (bytevector-u8-ref seen (+ (cell x) (* width (cell y))))))
        (define (near? x y) (and (open? x y) (reached? x y)))
        (define (flood-from! e)
          (when (and (eq? (entity-kind e) 'spawn) (open? (entity-x e) (entity-y e)))
            (flood! cells seen width (list (+ (cell (entity-x e)) (* width (cell (entity-y e))))) 0)))
        (define (entity-problem e)
          (let ((x (entity-x e)) (y (entity-y e)) (door (assq (entity-kind e) door-tiles))
                (a (degrees->radians (entity-angle e))))
            (cond ((not (world-cell w 'tiles (cell x) (cell y))) '()) ; off the map, which moor-problems says
                  (door
                   (let ((x1 (+ x (cos a))) (y1 (+ y (sin a))))
                     (cond ((not (eqv? (cdr door) (world-cell w 'tiles (cell x) (cell y)))) (list (problem e " is not on a door tile")))
                           ((not (open? x1 y1)) (list (problem e " faces a wall or lava")))
                           ((not (reached? x1 y1)) (list (problem e " cannot be reached")))
                           (else '()))))
                  ((memq (entity-kind e) '(locked-door secret)) ; seen from any side
                   (if (or (near? (+ x 1) y) (near? (- x 1) y) (near? x (+ y 1)) (near? x (- y 1))) '() (list (problem e " cannot be reached"))))
                  ((memq (entity-kind e) wall-kinds)
                   (let ((x1 (+ x (cos a))) (y1 (+ y (sin a))))
                     (cond ((open? x y) (list (problem e " is not in a wall")))
                           ((not (open? x1 y1)) (list (problem e " faces a wall or lava")))
                           ((not (reached? x1 y1)) (list (problem e " cannot be reached")))
                           (else '()))))
                  ((not (open? x y)) (list (problem e " is inside a wall or lava")))
                  ((and (eq? (entity-kind e) 'resident)
                        (not (memv #t (map (lambda (b) (and (eq? (entity-kind b) 'building) (on-step? e b))) all))))
                   (list (problem e " lives nowhere: it is not on the doorstep of a building")))
                  ((not (reached? x y)) (list (problem e " cannot be reached")))
                  (else '()))))
        (for-each flood-from! all)
        (append (apply append (map entity-problem all))
                (pockets cells seen width))))

    ;; Ground that is walled off, once for each patch of it.
    (define (pockets cells seen width)
      (let ((n (bytevector-length cells)))
        (let loop ((i 0) (acc '()))
          (cond ((= i n) (reverse acc))
                ((and (walkable-byte? (bytevector-u8-ref cells i)) (eq? 0 (bytevector-u8-ref seen i)))
                 (let ((size (flood! cells seen width (list i) 0)))
                   (loop (+ i 1)
                         (cons (cons (string-append (number->string size) (if (= size 1) " tile" " tiles")
                                                    " of ground cannot be reached")
                                     (cons (+ 0.5 (modulo i width)) (cons (+ 0.5 (quotient i width)) #f)))
                               acc))))
                (else (loop (+ i 1) acc))))))

    ;; Locked doors and secret walls, which only the maps behind doors have, open in the end.
    (define (way? byte) (or (walkable-byte? byte) (eq? byte 43) (eq? byte 63)))

    ;; Marks the ground joined to the cells on the stack, and returns how many cells that is.
    (define (flood! cells seen width stack count)
      (define n (bytevector-length cells))
      (define (visit j stack)
        (if (and (<= 0 j) (< j n) (eq? 0 (bytevector-u8-ref seen j)) (way? (bytevector-u8-ref cells j)))
            (begin (bytevector-u8-set! seen j 1) (cons j stack))
            stack))
      (let loop ((stack (visit (car stack) '())) (count count))
        (if (null? stack)
            count
            (let* ((i (car stack)) (x (modulo i width))
                   (stack (visit (- i width) (visit (+ i width) (cdr stack))))
                   (stack (if (= x 0) stack (visit (- i 1) stack))))
              (loop (if (= x (- width 1)) stack (visit (+ i 1) stack)) (+ count 1))))))

    ;; ── Files ──

    (define how-to-save
      "Start the game with `bazel run -c opt //ashmoor` in the repository, so that the editor can find its source files")

    ;; The world file in the source tree, or "" if that cannot be found. workspace is where
    ;; `bazel run` was typed, and cartridge-dir where Bazel put its copy; without Bazel both are
    ;; #f, and the game reads the source tree itself.
    (define (moor-source workspace cartridge-dir)
      (let ((path (cond ((not cartridge-dir) moor-file)
                        (workspace (string-append workspace "/ashmoor/maps/moor.dronb"))
                        (else ""))))
        (if (and (not (string=? path "")) (file-exists? path)) path "")))

    (define (starts-with? s part)
      (and (>= (string-length s) (string-length part)) (string=? part (substring s 0 (string-length part)))))

    ;; Saves the world, and beside a binary file its text copy. A world that the game could not
    ;; load again, or a path in Bazel's copy of the source tree, is an error.
    (define (save-moor! w path)
      (let ((n (string-length path)) (problems (moor-problems w)))
        (when (or (string=? path "")
                  ;; Bazel runs the game in a copy, so a relative path leads there too.
                  (and (get-environment-variable "KOMODO_CARTRIDGE_DIR")
                       (or (starts-with? path maps-dir) (not (starts-with? path "/")))))
          (error (string-append "Not saved. " how-to-save ".")))
        (when (pair? problems)
          (error (string-append "Not saved, because the game could not load it: " (car (car problems)) ".")))
        (world-save w path)
        (when (and (> n 6) (string=? ".dronb" (substring path (- n 6) n)))
          (world-save w (substring path 0 (- n 1))))))))
