;; Dungeon levels and the floors of interiors as (komodo world) files, one each, which the
;; world editor can open.
;; Also decides where a run's levels come from: these maps, or the run's seed.
;;
;; The tiles layer is drawn with the characters in tile-chars. An entity is a creature, an item,
;; or a trap by its kind, or one of:
;;   spawn        where one arrives, looking along its angle; its name is the level's
;;   stairs-down  on its tile, its angle pointing out of the wall
;;   anchor       a spot that quests know by name
;;   chest, barrel, locked-door    level is the lock's, or a chest or barrel without one is not
;;                locked, nor is one of level 0; key-id is that of the key that fits, which in a dungeon's doors is the
;;                level's own unless given; the rest is the loot
;;   weapon, armor, organ, clutter, key    a loose thing, named by its id; z is the height it lies at
;;   arrow        amount of them lying loose, named by their id
;;   table, shelf, bed
;;   locker       where a member of the guild that owns the building keeps their own things
;;   secret       on its tile, with the hint it gives when found
;; A locked door, a secret, and a dungeon's stairs down need both the tile and the entity.
;; An interior's doors and stairs are tiles alone: (ashmoor place) says where they lead.
(define-library (ashmoor game_map)
  (export level->world world->level maps-dir map-path load-level run-levels run-level
          map-char->tile tile-chars item-kinds furniture-kinds find-thing plain-weapons generate-map use-maps! level-source)
  (import (scheme base) (scheme cxr) (scheme file) (scheme inexact) (prefix (komodo world) km:)
          (ashmoor world) (only (ashmoor moor) maps-dir) (ashmoor place) (ashmoor creature) (ashmoor dungeon_interact) (ashmoor weapons)
          (ashmoor alchemy) (ashmoor items) (ashmoor rng) (ashmoor game_crypt))
  (begin
    (define pi (* 4 (atan 1)))
    (define (cell v) (exact (floor v)))
    (define (append-map f xs) (apply append (map f xs)))

    (define tile-chars
      (list (cons #\. tile:floor) (cons #\# tile:stone) (cons #\m tile:moss) (cons #\< tile:stairs)
            (cons #\> tile:stairs-down) (cons #\+ tile:locked-door) (cons #\? tile:secret)
            (cons #\h tile:house) (cons #\D tile:house-door) (cons #\^ tile:cliff)
            (cons #\~ tile:water) (cons #\, tile:marsh)))

    (define (map-char->tile c) (let ((known (assv c tile-chars))) (and known (cdr known))))

    ;; The kinds whose tile and entity go together.
    (define (paired-tiles w)
      (list (cons (if (eq? (world-kind w) 'interior) #f tile:stairs-down) 'stairs-down) (cons tile:locked-door 'locked-door) (cons tile:secret 'secret)))

    (define item-kinds '(reliquary gold potion crypt-key weapon armor organ clutter key arrow))
    (define furniture-kinds '(table shelf bed locker))
    (define loot-kinds '(gold organ potion armor clutter key))

    ;; The things a map can name. Weapons are those of the shop and the plain ones.
    (define plain-weapons (map plain-weapon '(blade short-blade blunt spear marksman)))

    (define (find-by-id xs id-of id)
      (cond ((null? xs) #f)
            ((eq? (id-of (car xs)) id) (car xs))
            (else (find-by-id (cdr xs) id-of id))))

    (define (find-thing kind id)
      (or (case kind
            ((weapon) (or (find-weapon id) (find-by-id plain-weapons weapon-id id)))
            ((armor) (find-armor id))
            ((organ) (and (or (find-organ-part id) (organ->alchemical-id id)) id))
            ((key) (find-key id))
            ((arrow) (find-arrow id))
            (else (find-clutter id)))
          (error "the map names an unknown thing" kind id)))

    ;; An item's entity kind and properties.
    (define (item->entry it)
      (let ((thing (item-thing it)))
        (case (item-kind it)
          ((gold potion) (list (item-kind it) (cons 'amount (item-amount it))))
          ((weapon) (list 'weapon (cons 'id (weapon-id thing))))
          ((armor) (list 'armor (cons 'id (armor-id thing))))
          ((organ) (list 'organ (cons 'id thing)))
          ((misc)
           (if (arrow? thing)
               (list 'arrow (cons 'id (cdr (assq 'id thing))) (cons 'amount (item-amount it)))
               (list (if (eq? (cdr (assq 'kind thing)) 'key) 'key 'clutter) (cons 'id (cdr (assq 'id thing))))))
          ((reliquary crypt-key) (list (item-kind it)))
          (else (error "a map cannot hold this item" (item-kind it))))))

    ;; Baking

    (define (tile->byte t)
      (let loop ((cs tile-chars))
        (cond ((null? cs) (error "no map character for tile" t))
              ((= (cdar cs) t) (char->integer (caar cs)))
              (else (loop (cdr cs))))))

    (define (level->world location level)
      (let* ((w (level-world level)) (ww (world-w w)) (wh (world-h w))
             (m (km:make-world ww wh '((tiles . #\.))))
             (add! (lambda (kind x y angle props)
                     (km:world-add-entity! m kind (inexact x) (inexact y) 0.0 angle props)))
             (degrees (lambda (radians) (inexact (/ (* 180 radians) pi)))))
        (do ((i 0 (+ i 1))) ((= i (* ww wh)))
          (km:world-cell-set! m 'tiles (modulo i ww) (quotient i ww) (tile->byte (bytevector-u8-ref (world-tiles w) i))))
        (add! 'spawn (world-spawn-x w) (world-spawn-y w) (degrees (world-spawn-angle w))
              (list (cons 'name (world-name w))))
        (let ((ds (level-down-spot level)))
          (when ds
            (add! 'stairs-down (+ (car ds) 0.5) (+ (cadr ds) 0.5)
                  (degrees (atan (list-ref ds 5) (list-ref ds 4))) '())))
        (for-each (lambda (a) (add! 'anchor (cadr a) (caddr a) 0.0 (list (cons 'name (car a))))) (level-anchors level))
        (for-each (lambda (c) (add! (creature-kind c) (creature-x c) (creature-y c) 0.0 '())) (level-creatures level))
        (for-each (lambda (it)
                    (let ((entry (item->entry it)))
                      (km:world-add-entity! m (car entry) (inexact (item-x it)) (inexact (item-y it))
                                            (inexact (item-z it)) 0.0 (cdr entry))))
                  (level-items level))
        (for-each (lambda (f) (add! (furnishing-kind f) (furnishing-x f) (furnishing-y f) 0.0 '()))
                  (level-furniture level))
        (for-each (lambda (e)
                    (let ((lock (lock-entry-lock e)))
                      (add! (if (eq? (lock-kind lock) 'door) 'locked-door (lock-kind lock))
                            (lock-entry-x e) (lock-entry-y e) 0.0
                            (append (if (eq? (lock-entry-hours e) 'never) '() (list (cons 'level (lock-level lock))))
                                    (if (and (lock-key-id lock)
                                             (not (eq? (lock-key-id lock) (crypt-key-id location))))
                                        (list (cons 'key-id (lock-key-id lock)))
                                        '())
                                    (lock-entry-loot e)))))
                  (level-locks level))
        (for-each (lambda (e)
                    (let ((trap (trap-entry-trap e)))
                      (add! (trap-kind trap) (trap-entry-x e) (trap-entry-y e) 0.0
                            (list (cons 'level (trap-level trap))))))
                  (level-traps level))
        (for-each (lambda (s)
                    (add! 'secret (+ (secret-wall-x s) 0.5) (+ (secret-wall-y s) 0.5) 0.0
                          (list (cons 'hint (secret-wall-hint s)))))
                  (level-secrets level))
        m))

    ;; Loading

    (define (map-tiles m)
      (let* ((bytes (km:world-layer m 'tiles)) (n (bytevector-length bytes)) (tiles (make-bytevector n tile:floor)))
        (do ((i 0 (+ i 1))) ((= i n) tiles)
          (let ((known (assv (integer->char (bytevector-u8-ref bytes i)) tile-chars)))
            (unless known
              (error "unknown tile in the map" (integer->char (bytevector-u8-ref bytes i))
                     (modulo i (km:world-width m)) (quotient i (km:world-width m))))
            (bytevector-u8-set! tiles i (cdr known))))))

    (define (check-paired-tiles w entities)
      (let* ((pairs (paired-tiles w))
             (spots (append-map (lambda (e)
                                  (if (memq (km:entity-kind e) (map cdr pairs))
                                      (list (list (km:entity-kind e) (cell (km:entity-x e)) (cell (km:entity-y e))))
                                      '()))
                                entities))
             (kind-at (lambda (x y) (let ((p (assv (tile-at w x y) pairs))) (and p (cdr p))))))
        (for-each (lambda (s)
                    (unless (eq? (kind-at (cadr s) (caddr s)) (car s))
                      (error "the map has this where its tile is not" s)))
                  spots)
        (do ((i 0 (+ i 1))) ((= i (* (world-w w) (world-h w))))
          (let* ((x (modulo i (world-w w))) (y (quotient i (world-w w))) (kind (kind-at x y)))
            (when (and kind (not (member (list kind x y) spots)))
              (error "the map has this tile without its entity" kind x y))))))

    ;; The editor gives the place, since the game does not know of its changes yet.
    (define (world->level location m . opt-place)
      (let* ((depth (cdr location))
             (place (if (pair? opt-place) (car opt-place) (find-place (car location))))
             (kind (place-kind place))
             (owner (place-owner place))
             (entities (vector->list (km:world-entities m)))
             (of-kind (lambda (kinds) (filter (lambda (e) (memq (km:entity-kind e) kinds)) entities)))
             (need (lambda (e key)
                     (or (km:entity-prop e key)
                         (error "an entity in the map lacks a property" (km:entity-id e) (km:entity-kind e) key))))
             (radians (lambda (e) (/ (* pi (km:entity-angle e)) 180)))
             (spawns (of-kind '(spawn)))
             (stairs (of-kind '(stairs-down))))
        (for-each (lambda (e)
                    (let ((k (km:entity-kind e)))
                      (unless (or (memq k '(spawn stairs-down anchor chest barrel locked-door secret))
                                  (memq k item-kinds) (memq k furniture-kinds) (memq k trap-kinds) (assq k creature-kinds))
                        (error "unknown entity in the map" (km:entity-id e) k))))
                  entities)
        (unless (= (length spawns) 1) (error "a map needs exactly one spawn" (length spawns)))
        (unless (<= (length stairs) 1) (error "a map can have only one stairs-down" (length stairs)))
        (let* ((spawn (car spawns))
               (w (make-world kind (need spawn 'name) (km:world-width m) (km:world-height m) (map-tiles m)
                              (km:entity-x spawn) (km:entity-y spawn) (radians spawn) '())))
          (check-paired-tiles w entities)
          (make-level
            depth w
            (map (lambda (e)
                   (let ((kind (km:entity-kind e)) (x (km:entity-x e)) (y (km:entity-y e))
                         (z (if (= (km:entity-z e) 0) 0 (km:entity-z e)))) ; the floor is an exact 0
                     (case kind
                       ((gold potion) (make-item kind x y (need e 'amount) z #f #f owner))
                       ((crypt-key) (make-item kind x y depth z #f))
                       ((reliquary) (make-item kind x y 1 z #f))
                       (else
                        (let ((thing (find-thing kind (need e 'id))))
                          (make-item (thing-kind thing) x y (if (eq? kind 'arrow) (need e 'amount) 1) z thing #f owner))))))
                 (of-kind item-kinds))
            (map (lambda (e) (make-creature (km:entity-kind e) (km:entity-x e) (km:entity-y e)))
                 (of-kind (map car creature-kinds)))
            (map (lambda (e)
                   (let* ((door? (eq? (km:entity-kind e) 'locked-door))
                          (level (if door? (need e 'level) (km:entity-prop e 'level)))
                          (level (and (not (eqv? level 0)) level)))
                     (make-lock-entry (make-lock (if door? 'door (km:entity-kind e)) (or level 1)
                                                 (or (km:entity-prop e 'key-id)
                                                     (and door? (eq? kind 'dungeon) (crypt-key-id location))))
                                      (km:entity-x e) (km:entity-y e)
                                      (filter (lambda (p) (and (memq (car p) loot-kinds) (not (memv (cdr p) '(0 none))))) (km:entity-props e))
                                      (if level 'always 'never))))
                 (of-kind '(chest barrel locked-door)))
            (map (lambda (e)
                   (make-trap-entry (make-trap (km:entity-kind e) (need e 'level)) (km:entity-x e) (km:entity-y e)))
                 (of-kind trap-kinds))
            (map (lambda (e) (make-secret-wall (cell (km:entity-x e)) (cell (km:entity-y e)) (need e 'hint)))
                 (of-kind '(secret)))
            (and (pair? stairs)
                 (let* ((e (car stairs)) (x (cell (km:entity-x e))) (y (cell (km:entity-y e)))
                        (dx (exact (round (cos (radians e))))) (dy (exact (round (sin (radians e))))))
                   (list x y (+ x dx) (+ y dy) dx dy)))
            (map (lambda (e) (list (need e 'name) (km:entity-x e) (km:entity-y e))) (of-kind '(anchor)))
            (map (lambda (e) (make-furnishing (km:entity-kind e) (km:entity-x e) (km:entity-y e)))
                 (of-kind furniture-kinds))))))

    ;; Files

    (define (map-path dir location)
      (string-append dir "/" (symbol->string (car location)) "-" (number->string (cdr location)) ".dron"))

    (define (load-level dir location)
      (world->level location (km:world-load (map-path dir location))))

    ;; Where levels come from in the running game. The editor may have changed some since the
    ;; files were read, as ((location map . version) ...), with #f for a map that is gone.
    (define source-dir maps-dir)
    (define changed '())
    (define (use-maps! dir maps)
      (set! source-dir dir)
      (set! changed maps))

    ;; A level's map, or #f if it is to be generated.
    (define (level-map location)
      (let ((path (map-path source-dir location)) (new (assoc location changed)))
        (cond (new (cadr new))
              ((file-exists? path) (km:world-load path))
              ((place-door (find-place (car location))) #f)
              (else (km:world-load (map-path maps-dir location))))))

    ;; What a level is made from. A level is as it was unless this changes.
    (define (level-source location)
      (let ((p (find-place (car location))) (new (assoc location changed)))
        (list (place-depth-count p) (place-seed p) (place-theme p) (place-danger p) (place-plan p) (place-owner p)
              (if new (cddr new) source-dir))))

    ;; The map of a level that nobody has baked, of a place that the world file made.
    (define (generate-map place location)
      (if (place-plan place)
          (copy-plan place (km:world-load (map-path maps-dir (cons (place-plan place) (cdr location)))))
          (level->world location (build-crypt-level (place-seed place) location place))))

    ;; Plans that many people live in. What lies about in each house is its own.
    (define common-plans '(cottage longhouse shop tavern manor))
    (define (own-things! m seed)
      (define rng (make-rng seed))
      (define (put! e key value) (km:world-put-entity! m (km:entity-with-prop e key value)))
      (for-each (lambda (e)
                  (case (km:entity-kind e)
                    ((clutter) (case (rng-int! rng 0 5)
                                 ((0) (km:world-remove-entity! m (km:entity-id e)))
                                 ((1 2) (put! e 'id (cdr (assq 'id (rng-pick! rng clutter-catalog)))))
                                 (else #f)))
                    ((gold) (put! e 'amount (rng-int! rng 3 20)))))
                (vector->list (km:world-entities m))))

    ;; An interior's map under another name. It has none of the keys, which fit one door each.
    (define (copy-plan place m)
      (for-each (lambda (e)
                  (case (km:entity-kind e)
                    ((spawn) (km:world-put-entity! m (km:entity-with-prop e 'name (place-name place))))
                    ((key) (km:world-remove-entity! m (km:entity-id e)))
                    ((chest barrel locked-door)
                     (km:world-put-entity!
                       m (km:entity-with e 'props (filter (lambda (p) (not (memq (car p) '(key key-id)))) (km:entity-props e)))))))
                (vector->list (km:world-entities m)))
      (when (memq (place-plan place) common-plans) (own-things! m (km:entity-id (place-door place))))
      m)

    ;; Runs

    ;; A level of a run on its first visit. In a shifting run a dungeon's is generated from the seed.
    (define (run-level seed location shifting?)
      (if (and shifting? (eq? (place-kind (find-place (car location))) 'dungeon))
          (build-crypt-level seed location)
          (let ((level (world->level location (or (level-map location) (generate-map (find-place (car location)) location)))))
            (%level-locks-set! level (append (level-locks level) (passage-locks location)))
            level)))

    ;; The levels a run begins with, as (location . level).
    (define (run-levels seed rng shifting?)
      (if shifting?
          (start-levels seed rng)
          (list (cons '(cinderfell . 0) (town-level))
                (cons '(vel-aruun . 1) (run-level seed '(vel-aruun . 1) #f)))))))
