;; The outdoor world file: what the ground is made of, and everything that stands on it. It
;; is a (komodo world), so the world editor can change it. Angles are in degrees, as there.
(define-library (ashmoor moor)
  (export moor-file moor load-moor moor-entities make-town degrees->radians)
  (import (scheme base) (scheme file) (scheme inexact) (ashmoor world) (ashmoor items)
          (only (komodo world) world-load world-width world-height world-layer world-entities
                entity-id entity-kind entity-x entity-y entity-angle entity-props))
  (begin
    ;; From the top of the repository, which is also where Bazel runs the game.
    (define moor-file "ashmoor/world/moor.dronb")

    ;; Each kind of entity and its properties, all required, as (name value ...) with the
    ;; values it can have. An entity keeps its ID for good, because saves refer to it.
    (define entity-kinds
      (list '(player-start)
            '(person (who ilsa orlo mirella barnaby))
            '(dungeon-entrance (to vel-aruun)) ; stands on the door, facing the way out
            '(furniture (shape shelf table))
            (list 'loose-item
                  (cons 'thing (map (lambda (c) (cdr (assq 'id c))) clutter-catalog)))))

    (define (text x)
      (cond ((string? x) x)
            ((number? x) (number->string x))
            ((symbol? x) (symbol->string x))
            (else "?")))

    (define (fail . parts) (error (apply string-append (map text parts))))

    ;; The world in a file, once everything in it is known to make sense to the game.
    ;; The fix comes before the reason: the engine cuts a long message short.
    (define (load-moor path)
      (unless (file-exists? path)
        (fail path " is missing. Start the game with `bazel run -c opt //ashmoor`, or restore the "
              "file with `git checkout -- " path "`."))
      (guard (e ((error-object? e)
                 (fail path " is damaged. Restore it with `git checkout -- " path "`. ("
                       (error-object-message e)
                       (if (pair? (error-object-irritants e))
                           (string-append " " (text (car (error-object-irritants e))))
                           "")
                       ")")))
        (let ((w (world-load path)))
          (check-tiles w)
          (vector-for-each (lambda (e) (check-entity w e)) (world-entities w))
          (unless (= (length (entities-of w 'player-start)) 1)
            (fail "it needs one player-start"))
          w)))

    (define (check-tiles w)
      (let ((cells (world-layer w 'tiles)) (width (world-width w)))
        (do ((i 0 (+ i 1))) ((= i (bytevector-length cells)))
          (unless (char->tile (integer->char (bytevector-u8-ref cells i)))
            (fail "unknown tile at " (modulo i width) ", " (quotient i width))))))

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
                      (unless (and p (memq (cdr p) (cdr known)))
                        (bad "has no valid " (car known)))))
                  (cdr kind))))

    (define (entities-of w kind)
      (let ((all (world-entities w)))
        (let loop ((i (- (vector-length all) 1)) (acc '()))
          (cond ((< i 0) acc)
                ((eq? (entity-kind (vector-ref all i)) kind) (loop (- i 1) (cons (vector-ref all i) acc)))
                (else (loop (- i 1) acc))))))

    (define moor (load-moor moor-file))

    ;; In file order.
    (define (moor-entities kind) (entities-of moor kind))

    (define (degrees->radians a) (* (/ a 180) (* 4 (atan 1))))

    (define (make-town)
      (let* ((cells (world-layer moor 'tiles))
             (n (bytevector-length cells))
             (tiles (make-vector n))
             (start (car (moor-entities 'player-start))))
        (do ((i 0 (+ i 1))) ((= i n))
          (vector-set! tiles i (char->tile (integer->char (bytevector-u8-ref cells i)))))
        (make-world 'town "Cinderfell" (world-width moor) (world-height moor) tiles
                    (entity-x start) (entity-y start) (degrees->radians (entity-angle start)) '())))))
