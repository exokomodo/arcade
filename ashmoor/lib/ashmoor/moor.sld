;; The outdoor world file: what the ground is made of, and everything that stands on it. It
;; is a (komodo world), so the world editor can change it. Angles are in degrees, as there.
(define-library (ashmoor moor)
  (export maps-dir moor-file moor moor-corner load-moor moor-entities wild-creatures make-town degrees->radians
          guild-ids entity-kinds moor-problems entity-problems open-ground? place-at settlement-at)
  (import (scheme base) (scheme file) (scheme inexact) (scheme process-context) (scheme read)
          (except (ashmoor world) make-world) (ashmoor items)
          (only (ashmoor alchemy) alchemical-plants armor-catalog armor-id)
          (only (ashmoor character) races race-id skills) (only (ashmoor creature) creature-kinds make-creature) (only (ashmoor dungeon_interact) dungeon-themes)
          (only (komodo world) make-world world-put-entity! entity-with world-load world-width world-height world-layer world-entities world-revision
                entity-id entity-kind entity-x entity-y entity-angle entity-prop entity-props))
  (begin
    ;; The Bazel rules say where the cartridge is; without them, look from the repository's root.
    (define maps-dir
      (string-append (or (get-environment-variable "KOMODO_CARTRIDGE_DIR") "ashmoor") "/maps"))
    (define moor-file (string-append maps-dir "/moor.dronb"))

    ;; Every guild; see (ashmoor factions).
    (define guild-ids
      '(hearth-keepers graft-guild deep-watchers iron-oath glass-college quiet-hands salt-company last-courtesy))
    ;; Whoever can own things.
    (define owners (append '(none ilsa orlo mirella barnaby) guild-ids))

    ;; Each kind of entity and its properties, all required, as (name value ...) with the
    ;; values it can have, (name . text), or (name . #(lowest highest first)) for a whole number
    ;; and what the editor starts it with. An
    ;; entity keeps its ID for good, because saves refer to it. Dungeon maps use the same names;
    ;; see (ashmoor game_map).
    (define entity-kinds
      (append
       (list ;; Anyone without a row in (ashmoor people).
            (list 'townsfolk '(name . text) (cons 'species (map race-id races))
                  (cons 'guild (cons 'none guild-ids)) '(level . #(1 50 5)) '(response flee fight)
                  '(service none graft-bench buy-potion brew-alchemy open-spellmake enchant buy-jar travel) ; see (ashmoor people)
                  (cons 'lesson (cons 'none skills))) ; which they teach up to ten times their level
            ;; One of each, with a row in (ashmoor people).
            '(person (id ilsa orlo mirella barnaby bosk dolm tansy yarrick pell cinna))
            '(house-door (id ilsa-door orlo-door mirella-door barnaby-door barnaby-back-door)) ; one of each
            '(dungeon-entrance (to vel-aruun skarn-kiln anvil-delve mossback-den tollhouse gullet fourth-sister
                                    marrow-stair drowned-lamps)) ; stands on the door, facing the way out
            ;; A dungeon of its own, and the door to it, which takes the place of the wall it stands in and
            ;; faces the way out. The rest is what to generate until it is baked; see (ashmoor place).
            (list 'dungeon '(name . text) (cons 'theme (map car dungeon-themes)) '(seed . #(0 999999 1))
                  '(levels . #(1 4 1)) '(danger . #(1 3 1)))
            ;; The same for a building, laid out as one of these is until it is baked.
            (list 'building '(name . text) '(plan ilsa-house orlo-house mirella-house guild-hall cottage longhouse shop tavern manor)
                  (cons 'owner (cons 'resident owners)))
            '(shelf)
            '(table)
            (list 'clutter (cons 'id (map (lambda (c) (cdr (assq 'id c))) loose-catalog))
                  (cons 'owner owners))
            '(gold (amount . #(1 100 5)))
            '(potion (amount . #(1 5 1)))
            '(signpost (text . text)) ; "Skarn Kiln east, Cinderfell west"
            '(inscription (text . text)) ; words cut in a stone
            '(campfire)
            (list 'plant (cons 'id alchemical-plants)) ; grows back after it is gathered
            ;; Opens by hand at level 0, and otherwise with a pick. Only one, of armor or none, fits.
            (list 'chest '(level . #(0 100 0)) '(gold . #(0 1000 0)) '(potions . #(0 9 0))
                  (cons 'armor (cons 'none (map armor-id armor-catalog))))
            '(landmark (name . text) (radius . #(1 64 5))) ; the screen names it this near, in tiles
            '(settlement (name . text) (radius . #(1 64 5))) ; the same
            ;; Somewhere small to come across. The rumor is what travelers say of it.
            '(wayside (name . text) (radius . #(1 64 5)) (rumor . text))
            ;; Room that the generator left for something to be built. Only the editor shows it.
            '(site (use settlement dungeon place) (name . text))
            '(spawn (name . text)) ; where a new game starts
            ;; Walks the settlement it stands in, and arrests those with a bounty there.
            (list 'guard '(name . text) (cons 'species (map race-id races)) '(level . #(1 50 20)))
            ;; Someone without a row there who lives in a building, and stands on its doorstep in the world file only.
            (list 'resident '(name . text) (cons 'species (map race-id races))
                  (cons 'guild (cons 'none guild-ids)) '(rank . #(1 5 1)) '(level . #(1 50 5)) '(response flee fight)
                  '(service none graft-bench buy-potion brew-alchemy open-spellmake enchant buy-jar guild-stores)
                  (cons 'lesson (cons 'none skills))))
       ;; A creature lives where it is put; see roam in (ashmoor creature).
       (map (lambda (k) (list (car k))) creature-kinds)))

    (define (text x)
      (cond ((string? x) x)
            ((number? x) (number->string x))
            ((symbol? x) (symbol->string x))
            (else "?")))

    (define (fail . parts) (error (apply string-append (map text parts))))

    (define fix "Restore it with `git checkout -- ashmoor/maps/moor.dronb`.")

    ;; Tests of the game's rules set ASHMOOR_AREA to "x y size", in tiles. The moor is then that part of the
    ;; world file, measured from its own corner. They stay quick, and know where things in Cinderfell are.
    (define area
      (let ((text (get-environment-variable "ASHMOOR_AREA")))
        (and text (read (open-input-string (string-append "(" text ")"))))))

    ;; Where the corner of the moor is in the world file.
    (define moor-corner (if area (cons (car area) (cadr area)) '(0 . 0)))

    (define (cut w x y size)
      (let ((part (make-world size size '((tiles . #\.)))) (from (world-layer w 'tiles)))
        (do ((row 0 (+ row 1))) ((= row size))
          (let ((i (+ x (* (world-width w) (+ y row)))))
            (bytevector-copy! (world-layer part 'tiles) (* row size) from i (+ i size))))
        (vector-for-each
          (lambda (e)
            (let ((ex (- (entity-x e) x)) (ey (- (entity-y e) y)))
              (when (and (< 0 ex size) (< 0 ey size)) (world-put-entity! part (entity-with e 'x ex 'y ey)))))
          (world-entities w))
        part))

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

    ;; What each byte of a map's tiles layer stands for, with 255 for nothing.
    (define (byte-table f)
      (let ((table (make-bytevector 256 255)))
        (do ((i 0 (+ i 1))) ((= i 256) table)
          (bytevector-u8-set! table i (or (f (integer->char i)) 255)))))
    (define tile-table (byte-table char->tile))
    (define height-table (byte-table char->height))
    (define tallest (let loop ((i 0) (n 0)) (if (= i 256) n (loop (+ i 1) (max n (bytevector-u8-ref height-table i))))))

    ;; Can one stand on this byte of a tiles layer, in the open or in a dungeon's map?
    (define (open-ground? byte)
      (let ((tile (bytevector-u8-ref tile-table byte))) (and (< tile 255) (ground-tile? tile))))

    ;; Where a byte that means nothing is, or n. A loop of its own, as the runtime runs those fast.
    ;; ponytail: this and draw-town visit each tile, about 0.3 s a pass on a full-size map
    (define (find-unknown cells table i n)
      (if (and (< i n) (< (bytevector-u8-ref table (bytevector-u8-ref cells i)) 255))
          (find-unknown cells table (+ i 1) n)
          i))

    ;; The first tile the game does not know.
    (define (tile-problems w)
      (let* ((cells (world-layer w 'tiles)) (width (world-width w)) (n (bytevector-length cells))
             (i (find-unknown cells tile-table 0 n)))
        (if (= i n)
            '()
            (let ((x (modulo i width)) (y (quotient i width)))
              (list (cons* (string-append "unknown tile at " (text x) ", " (text y)) (+ x 0.5) (+ y 0.5) #f))))))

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

    (define moor (if area (apply cut (world-load moor-file) area) (load-moor moor-file)))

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

    ;; The nearest entity of these kinds whose radius takes in a spot, or #f.
    ;; ponytail: looks at every one of them; keep these in a grid once there are thousands
    (define (place-at x y . kinds)
      (let loop ((es (apply moor-entities kinds)) (best #f) (best-gap 0))
        (if (null? es)
            best
            (let* ((e (car es)) (gap (sqrt (+ (square (- x (entity-x e))) (square (- y (entity-y e)))))))
              (if (and (<= gap (entity-prop e 'radius)) (or (not best) (< gap best-gap)))
                  (loop (cdr es) e gap)
                  (loop (cdr es) best best-gap))))))
    (define (settlement-at x y) (place-at x y 'settlement))

    ;; New bodies for all that live in the open.
    (define (wild-creatures)
      (map (lambda (e) (make-creature (entity-kind e) (entity-x e) (entity-y e) (entity-id e)))
           (apply moor-entities (map car creature-kinds))))

    (define (degrees->radians a) (* (/ a 180) (* 4 (atan 1))))

    (define (translate! cells table to i n)
      (when (< i n)
        (bytevector-u8-set! to i (bytevector-u8-ref table (bytevector-u8-ref cells i)))
        (translate! cells table to (+ i 1) n)))

    (define (draw-town)
      (let* ((cells (world-layer moor 'tiles)) (n (bytevector-length cells))
             (tiles (make-bytevector n)) (heights (make-bytevector n))
             (start (car (moor-entities 'spawn))))
        (translate! cells tile-table tiles 0 n)
        (translate! cells height-table heights 0 n)
        (let ((w (make-land (entity-prop start 'name) (world-width moor) (world-height moor) tiles heights tallest
                            (entity-x start) (entity-y start) (degrees->radians (entity-angle start)))))
          (for-each (lambda (e)
                      (tile-set! w (entity-x e) (entity-y e) (if (eq? (entity-kind e) 'dungeon) tile:door tile:house-door))
                      (height-set! w (entity-x e) (entity-y e) 2))
                    (moor-entities 'dungeon 'building))
          w)))

    ;; The outdoors, untouched. It is drawn from the world file once for each change to that.
    (define drawn #f) ; (revision . world)
    (define (make-town)
      (unless (and drawn (= (car drawn) (world-revision moor)))
        (set! drawn (cons (world-revision moor) (draw-town))))
      (copy-world (cdr drawn)))))
