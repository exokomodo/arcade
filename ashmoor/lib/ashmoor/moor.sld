;; The outdoor world file: what the ground is made of, and everything that stands on it. It
;; is a (komodo world), so the world editor can change it. Angles are in degrees, as there.
(define-library (ashmoor moor)
  (export maps-dir moor-file moor load-moor moor-entities wild-creatures make-town degrees->radians)
  (import (scheme base) (scheme file) (scheme inexact) (scheme process-context) (ashmoor world) (ashmoor creature) (ashmoor items)
          (only (komodo world) world-load world-revision world-width world-height world-layer world-entities
                entity-id entity-kind entity-x entity-y entity-angle entity-prop entity-props))
  (begin
    ;; The Bazel rules say where the cartridge is; without them, look from the repository's root.
    (define maps-dir
      (string-append (or (get-environment-variable "KOMODO_CARTRIDGE_DIR") "ashmoor") "/maps"))
    (define moor-file (string-append maps-dir "/moor.dronb"))

    ;; Each kind of entity and its properties, all required, as (name value ...) with the
    ;; values it can have, or (name . text) or (name . number). An entity keeps its ID for good, because saves
    ;; refer to it. Dungeon maps use the same names; see (ashmoor game_map).
    (define entity-kinds
      (append
       (list '(spawn (name . text)) ; where a new game starts
            '(person (id ilsa orlo mirella barnaby))
            '(house-door (id ilsa-door orlo-door mirella-door barnaby-door barnaby-back-door)) ; the same
            '(dungeon-entrance (to vel-aruun skarn-kiln anvil-delve mossback-den tollhouse gullet fourth-sister
                                   marrow-stair drowned-lamps)) ; stands on the door, facing the way out
            '(settlement (name . text) (radius . number)) ; the screen names it this near, in tiles
            '(landmark (name . text) (radius . number)) ; the same, on open ground beside it
            '(signpost (text . text)) ; "Skarn Kiln east, Cinderfell west"
            '(shelf)
            '(table)
            (list 'clutter (cons 'id (map (lambda (c) (cdr (assq 'id c))) clutter-catalog))))
       ;; A creature lives where it is put; see roam in (ashmoor creature).
       (map (lambda (k) (list (car k))) creature-kinds)))

    (define (text x)
      (cond ((string? x) x)
            ((number? x) (number->string x))
            ((symbol? x) (symbol->string x))
            (else "?")))

    (define (fail . parts) (error (apply string-append (map text parts))))

    (define fix "Restore it with `git checkout -- ashmoor/maps/moor.dronb`.")

    ;; The world in a file, once everything in it is known to make sense to the game.
    ;; The fix comes before the reason: the engine cuts a long message short.
    (define (load-moor path)
      (unless (file-exists? path)
        (fail path " is missing. " fix))
      (guard (e ((error-object? e)
                 (fail path " is damaged. " fix " ("
                       (error-object-message e)
                       (if (pair? (error-object-irritants e))
                           (string-append " " (text (car (error-object-irritants e))))
                           "")
                       ")")))
        (let ((w (world-load path)))
          (check-tiles w)
          (vector-for-each (lambda (e) (check-entity w e)) (world-entities w))
          (unless (= (length (entities-of w '(spawn))) 1) (fail "it needs one spawn"))
          (for-each (lambda (kind)
                      (for-each (lambda (id)
                                  (unless (= 1 (count (lambda (e) (eq? (entity-prop e 'id) id)) (entities-of w (list kind))))
                                    (fail "it needs one " kind " who is " id)))
                                (cdr (assq 'id (cdr (assq kind entity-kinds))))))
                    '(person house-door))
          w)))

    ;; What each byte of a map's tiles layer stands for, with 255 for nothing.
    (define (byte-table f)
      (let ((table (make-bytevector 256 255)))
        (do ((i 0 (+ i 1))) ((= i 256) table)
          (bytevector-u8-set! table i (or (f (integer->char i)) 255)))))
    (define tile-table (byte-table char->tile))
    (define height-table (byte-table char->height))

    ;; Where a byte that means nothing is, or n. A loop of its own, as the runtime runs those fast.
    ;; ponytail: this and draw-town visit each tile, which takes seconds on a full-size map (#204)
    (define (find-unknown cells table i n)
      (if (and (< i n) (< (bytevector-u8-ref table (bytevector-u8-ref cells i)) 255))
          (find-unknown cells table (+ i 1) n)
          i))

    (define (check-tiles w)
      (let* ((cells (world-layer w 'tiles)) (width (world-width w)) (n (bytevector-length cells))
             (i (find-unknown cells tile-table 0 n)))
        (when (< i n)
          (fail "unknown tile at " (modulo i width) ", " (quotient i width)))))

    (define (check-entity w e)
      (let ((kind (assq (entity-kind e) entity-kinds))
            (bad (lambda parts (apply fail "entity " (entity-id e) " " parts))))
        (unless kind (bad "has the unknown kind " (entity-kind e)))
        (unless (and (<= 0 (entity-x e)) (< (entity-x e) (world-width w))
                     (<= 0 (entity-y e)) (< (entity-y e) (world-height w)))
          (bad "is off the map"))
        (for-each (lambda (p)
                    (unless (assq (car p) (cdr kind)) (bad "has the unknown property " (car p))))
                  (entity-props e))
        (for-each (lambda (known)
                    (let ((p (assq (car known) (entity-props e))))
                      (unless (and p (case (cdr known)
                                     ((text) (string? (cdr p)))
                                     ((number) (real? (cdr p)))
                                     (else (memq (cdr p) (cdr known)))))
                        (bad "has no valid " (car known)))))
                  (cdr kind))))

    (define (count ok? xs)
      (let loop ((xs xs) (n 0))
        (cond ((null? xs) n) ((ok? (car xs)) (loop (cdr xs) (+ n 1))) (else (loop (cdr xs) n)))))

    (define (entities-of w kinds)
      (let ((all (world-entities w)))
        (let loop ((i (- (vector-length all) 1)) (acc '()))
          (cond ((< i 0) acc)
                ((memq (entity-kind (vector-ref all i)) kinds) (loop (- i 1) (cons (vector-ref all i) acc)))
                (else (loop (- i 1) acc))))))

    (define moor (load-moor moor-file))

    ;; In file order.
    (define (moor-entities . kinds) (entities-of moor kinds))

    ;; New bodies for all that live in the open.
    (define (wild-creatures)
      (map (lambda (e) (make-creature (entity-kind e) (entity-x e) (entity-y e) (entity-id e)))
           (apply moor-entities (map car creature-kinds))))

    (define (degrees->radians a) (* (/ a 180) (* 4 (atan 1))))

    (define (translate! cells table to i n)
      (when (< i n)
        (bytevector-u8-set! to i (bytevector-u8-ref table (bytevector-u8-ref cells i)))
        (translate! cells table to (+ i 1) n)))

    (define (set-heights! w heights width i n)
      (when (< i n)
        (let ((height (bytevector-u8-ref heights i)))
          (unless (= height 2) (height-set! w (modulo i width) (quotient i width) height))
          (set-heights! w heights width (+ i 1) n))))

    (define (draw-town)
      (let* ((cells (world-layer moor 'tiles)) (n (bytevector-length cells))
             (tiles (make-bytevector n)) (heights (make-bytevector n))
             (start (car (moor-entities 'spawn))))
        (translate! cells tile-table tiles 0 n)
        (translate! cells height-table heights 0 n)
        (let ((w (make-world 'town (entity-prop start 'name) (world-width moor) (world-height moor) tiles
                             (entity-x start) (entity-y start) (degrees->radians (entity-angle start)) '())))
          (set-heights! w heights (world-width moor) 0 n)
          w)))

    ;; The outdoors, untouched. It is drawn from the world file once for each change to that.
    (define drawn #f) ; (revision . world)
    (define (make-town)
      (unless (and drawn (= (car drawn) (world-revision moor)))
        (set! drawn (cons (world-revision moor) (draw-town))))
      (copy-world (cdr drawn)))))
