;; The outdoor world file: what the ground is made of, and everything that stands on it. It
;; is a (komodo world), so the world editor can change it. Angles are in degrees, as there.
(define-library (ashmoor moor)
  (export maps-dir moor-file moor load-moor moor-entities make-town degrees->radians
          entity-kinds moor-problems)
  (import (scheme base) (scheme file) (scheme inexact) (scheme process-context) (ashmoor world) (ashmoor items)
          (only (ashmoor character) races race-id) (only (ashmoor creature) creature-kinds)
          (only (komodo world) world-load world-width world-height world-layer world-entities world-revision
                entity-id entity-kind entity-x entity-y entity-angle entity-prop entity-props))
  (begin
    ;; The Bazel rules say where the cartridge is; without them, look from the repository's root.
    (define maps-dir
      (string-append (or (get-environment-variable "KOMODO_CARTRIDGE_DIR") "ashmoor") "/maps"))
    (define moor-file (string-append maps-dir "/moor.dronb"))

    ;; Each kind of entity and its properties, all required, as (name value ...) with the
    ;; values it can have, (name . text), or (name . #(lowest highest)) for a whole number. An
    ;; entity keeps its ID for good, because saves refer to it. Dungeon maps use the same names;
    ;; see (ashmoor game_map).
    (define entity-kinds
      (list ;; Anyone without a row in (ashmoor people).
            (list 'townsfolk '(name . text) (cons 'species (map race-id races))
                  '(guild none hearth-keepers graft-guild deep-watchers) '(level . #(1 50)) '(response flee fight))
            ;; One of each, with a row in (ashmoor people).
            '(person (id ilsa orlo mirella barnaby bosk dolm tansy yarrick pell cinna))
            '(house-door (id ilsa-door orlo-door mirella-door barnaby-door barnaby-back-door)) ; one of each
            '(dungeon-entrance (to vel-aruun)) ; stands on the door, facing the way out
            '(shelf)
            '(table)
            (list 'clutter (cons 'id (map (lambda (c) (cdr (assq 'id c))) clutter-catalog)))
            (list 'creature-area (cons 'creature (map car creature-kinds)) '(count . #(1 20)) '(radius . #(1 40)))
            '(sign (says . text))
            '(landmark (name . text))
            '(spawn (name . text)))) ; where a new game starts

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
        (let* ((w (world-load path)) (problems (moor-problems w)))
          (when (pair? problems) (fail (caar problems)))
          w)))

    ;; What would stop the game from using a world, as (text x y . entity ID or #f).
    (define (moor-problems w)
      (append (tile-problems w)
              (apply append (map (lambda (e) (entity-problems w e)) (vector->list (world-entities w))))
              (one-of w 'spawn (lambda (e) #t) "it needs one spawn")
              (apply append
                     (map (lambda (kind)
                            (apply append
                                   (map (lambda (id)
                                          (one-of w kind (lambda (e) (eq? (entity-prop e 'id) id))
                                                  (string-append "it needs one " (text kind) " who is " (text id))))
                                        (cdr (assq 'id (cdr (assq kind entity-kinds)))))))
                          '(person house-door)))))

    ;; Points at the second of two, if there are too many.
    (define (one-of w kind ok? problem)
      (let ((found (filter ok? (entities-of w (list kind)))))
        (cond ((null? found) (list (cons* problem 0.5 0.5 #f)))
              ((null? (cdr found)) '())
              (else (let ((e (cadr found))) (list (cons* problem (entity-x e) (entity-y e) (entity-id e))))))))

    (define (cons* a b c d) (cons a (cons b (cons c d))))

    ;; The game's tile for each byte of the file, or 255.
    (define tile-of
      (let ((table (make-bytevector 256 255)))
        (do ((i 0 (+ i 1))) ((= i 256) table)
          (let ((tile (char->tile (integer->char i))))
            (when tile (bytevector-u8-set! table i tile))))))

    ;; The first tile the game does not know.
    ;; ponytail: this and make-town visit each tile, half a second each on a full-size map (#204)
    (define (tile-problems w)
      (let* ((cells (world-layer w 'tiles)) (width (world-width w)) (n (bytevector-length cells)))
        (let loop ((i 0))
          (cond ((= i n) '())
                ((= 255 (bytevector-u8-ref tile-of (bytevector-u8-ref cells i)))
                 (let ((x (modulo i width)) (y (quotient i width)))
                   (list (cons* (string-append "unknown tile at " (text x) ", " (text y)) (+ x 0.5) (+ y 0.5) #f))))
                (else (loop (+ i 1)))))))

    (define (entity-problems w e)
      (let ((kind (assq (entity-kind e) entity-kinds)) (x (entity-x e)) (y (entity-y e)))
        (define (bad . parts)
          (list (cons* (apply string-append "entity " (text (entity-id e)) " " (map text parts)) x y (entity-id e))))
        (if (not kind)
            (bad "has the unknown kind " (entity-kind e))
            (append
              (if (and (<= 0 x) (< x (world-width w)) (<= 0 y) (< y (world-height w))) '() (bad "is off the map"))
              (apply append
                     (map (lambda (p) (if (assq (car p) (cdr kind)) '() (bad "has the unknown property " (car p))))
                          (entity-props e)))
              (apply append
                     (map (lambda (known)
                            (let ((p (assq (car known) (entity-props e))))
                              (if (and p (valid? (cdr p) (cdr known))) '() (bad "has no valid " (car known)))))
                          (cdr kind)))))))

    (define (valid? value known)
      (cond ((eq? known 'text) (and (string? value) (not (string=? value ""))))
            ((vector? known)
             (and (exact-integer? value) (<= (vector-ref known 0) value (vector-ref known 1))))
            (else (memq value known))))

    (define (filter keep? xs)
      (cond ((null? xs) '())
            ((keep? (car xs)) (cons (car xs) (filter keep? (cdr xs))))
            (else (filter keep? (cdr xs)))))

    (define (entities-of w kinds)
      (let ((all (world-entities w)))
        (let loop ((i (- (vector-length all) 1)) (acc '()))
          (cond ((< i 0) acc)
                ((memq (entity-kind (vector-ref all i)) kinds) (loop (- i 1) (cons (vector-ref all i) acc)))
                (else (loop (- i 1) acc))))))

    (define moor (load-moor moor-file))

    ;; In file order. Kept until the world changes, because the game asks every frame.
    (define found '()) ; ((kind ...) . entities)
    (define found-at #f)
    (define (moor-entities . kinds)
      (unless (eqv? found-at (world-revision moor))
        (set! found '())
        (set! found-at (world-revision moor)))
      (cdr (or (assoc kinds found)
               (let ((entry (cons kinds (entities-of moor kinds))))
                 (set! found (cons entry found))
                 entry))))

    (define (degrees->radians a) (* (/ a 180) (* 4 (atan 1))))

    (define (make-town)
      (let* ((cells (world-layer moor 'tiles))
             (n (bytevector-length cells))
             (tiles (make-bytevector n))
             (start (car (moor-entities 'spawn))))
        (do ((i 0 (+ i 1))) ((= i n))
          (bytevector-u8-set! tiles i (bytevector-u8-ref tile-of (bytevector-u8-ref cells i))))
        (make-world 'town (entity-prop start 'name) (world-width moor) (world-height moor) tiles
                    (entity-x start) (entity-y start) (degrees->radians (entity-angle start)) '())))))
