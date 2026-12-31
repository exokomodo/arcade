;; Every exterior, town, dungeon, and interior by ID. A location is (place-id . depth): depth
;; 0 is a place in the open. A dungeon's levels and an interior's floors count from 1.
(define-library (ashmoor place)
  (export plain region-rows region-row settlement-rows settlement-row on-step? townsfolk-id places find-place entity-place fixed-place door-place place-seed place-theme place-danger place-plan place-door
          location-danger place-id place-kind place-name place-region region-name place-depth-count place-owner place-entrances
          level-name dungeon-levels dungeon-index
          entrance-location entrance-door-x entrance-door-y entrance-x entrance-y entrance-angle
          location? dungeon-at place-around
          place-passages passage-outer passage-inner passage-lock passage-from)
  (import (scheme base) (scheme inexact) (summa dron) (ashmoor moor)
          (only (komodo world) world-revision entity-id entity-kind entity-x entity-y entity-angle entity-prop))
  (begin
    (define-record-type <place>
      (%make-place id kind name region depth-count passages level-names owner seed theme danger plan door)
      place?
      (id place-id)
      (kind place-kind) ; exterior, town, settlement (one that stands in a town's outdoors), dungeon, or interior
      (name place-name)
      (region place-region)
      (depth-count place-depth-count) ; levels of a dungeon or floors of an interior, else 0
      (passages place-passages) ; the doors and stairs of an interior
      (level-names place-level-names) ; of a dungeon, from the top down, else ()
      (owner place-owner) ; the person or guild whose house it is, with all that is in it, or #f
      ;; Of one that the world file makes, or else #f. Any level without a map is generated:
      (seed place-seed)     ; a dungeon's from its seed and theme,
      (theme place-theme)
      (danger place-danger) ; with what one meets this deep below the top, less one, in Vel Aruun,
      (plan place-plan)     ; and a building's from that of the interior with this ID.
      (door place-door))    ; its entity

    ;; One from the table below.
    (define (make-place id kind name region depth-count passages level-names owner)
      (%make-place id kind name region depth-count passages level-names owner #f 'barrow 1 #f #f))

    ;; A door into a dungeon's first level, or one end of a passage: its location and cell, and
    ;; where one stands on coming out of it.
    (define-record-type <entrance>
      (make-entrance location door-x door-y x y angle)
      entrance?
      (location entrance-location)
      (door-x entrance-door-x)
      (door-y entrance-door-y)
      (x entrance-x)
      (y entrance-y)
      (angle entrance-angle))

    ;; Two ends that lead to each other. lock is #f, or (hours level key-id) for a lock on the
    ;; outer end; see lock-entry-state in (ashmoor game_crypt). From inside it always opens.
    (define-record-type <passage>
      (make-passage outer inner lock)
      passage?
      (outer %outer)
      (inner passage-inner)
      (lock passage-lock))

    ;; An outer end outdoors is the ID of its door, which may move while the moor is edited.
    (define (passage-outer w)
      (let ((e (%outer w))) (if (symbol? e) (street e) e)))

    ;; The end at cell (x, y), whose open floor is one step (dx, dy) away.
    (define (end id depth x y dx dy)
      (make-entrance (cons id depth) x y (+ x dx 0.5) (+ y dy 0.5) (atan dy dx)))

    ;; The end outdoors that the world file has under this ID. The same one is returned until
    ;; the door is changed.
    (define streets '()) ; (id entity . entrance)
    (define (street id)
      (let ((e (let loop ((es (moor-entities 'house-door)))
                 (if (eq? (entity-prop (car es) 'id) id) (car es) (loop (cdr es)))))
            (known (assq id streets)))
        (if (and known (eq? (cadr known) e))
            (cddr known)
            (let ((end (entity->entrance e)))
              (set! streets (cons (cons id (cons e end))
                                  (let loop ((ss streets))
                                    (cond ((null? ss) '()) ((eq? (car (car ss)) id) (cdr ss)) (else (cons (car ss) (loop (cdr ss))))))))
              end))))

    ;; Floor 1 is the one the front door opens on. The others may be above or below it.
    (define (interior id name owner floors . passages)
      (make-place id 'interior name 'ashmoor floors passages '() owner))

    (define (dungeon id name . level-names)
      (make-place id 'dungeon name 'ashmoor (length level-names) '() level-names #f))

    ;; People and what they say know it by the settlement of this name in the world file.
    (define (settlement id name region)
      (make-place id 'settlement name region 0 '() '() #f))

    (define (entity->entrance e)
      (let ((x (entity-x e)) (y (entity-y e)) (angle (degrees->radians (entity-angle e))))
        (make-entrance '(cinderfell . 0) (exact (floor x)) (exact (floor y))
                       (+ x (cos angle)) (+ y (sin angle)) angle)))

    (define (find-first ok? xs) (cond ((null? xs) #f) ((ok? (car xs)) (car xs)) (else (find-first ok? (cdr xs)))))

    ;; ── maps/regions.dron, which people in the game know too ──

    ;; A dron value with its maps as alists by symbol, all the way down.
    (define (plain x)
      (cond ((dron-map? x)
             (map (lambda (e) (cons (dron-keyword-name (car e)) (plain (cdr e)))) (dron-map-entries x)))
            ((dron-tagged? x) (plain (dron-tagged-value x)))
            ((pair? x) (map plain x))
            (else x)))

    ;; Its rows, with the middle of each where it is on this moor.
    (define region-rows
      (let ((path (string-append maps-dir "/regions.dron")))
        (guard (e (#t (error (string-append path " is missing or damaged. Restore it with `git checkout -- ashmoor/maps/regions.dron`."))))
          (map (lambda (r)
                 (define (moved key by) (cons key (- (cdr (assq key r)) by)))
                 (for-each (lambda (key) (cdr (assq key r))) '(id name danger)) ; an error without one
                 (append (list (moved 'x (car moor-corner)) (moved 'y (cdr moor-corner))) r))
               (cdr (assq 'regions (plain (dron-read-file path))))))))

    ;; The row that a spot belongs to. One with :within is a part of another, and only takes land from that.
    (define (region-row rows x y)
      (define (nearest rows)
        (define (far r) (+ (square (- (cdr (assq 'x r)) x)) (square (- (cdr (assq 'y r)) y))))
        (let loop ((rs (cdr rows)) (best (car rows)) (best-d (far (car rows))))
          (if (null? rs)
              best
              (let ((d (far (car rs)))) (if (< d best-d) (loop (cdr rs) (car rs) d) (loop (cdr rs) best best-d))))))
      (define (of-parent name) (keep-rows (lambda (r) (let ((w (assq 'within r))) (if w (equal? (cdr w) name) (not name)))) rows))
      (let ((whole (nearest (of-parent #f)))) (nearest (cons whole (of-parent (cdr (assq 'name whole)))))))
    (define (keep-rows ok? rows)
      (cond ((null? rows) '()) ((ok? (car rows)) (cons (car rows) (keep-rows ok? (cdr rows)))) (else (keep-rows ok? (cdr rows)))))

    ;; Every settlement in it, as (region row . settlement row).
    (define settlement-rows
      (apply append (map (lambda (r)
                           (let ((ss (assq 'settlements r))) (if (and ss (pair? (cdr ss))) (map (lambda (s) (cons r s)) (cdr ss)) '())))
                         region-rows)))

    ;; That of the settlement with this ID, or #f.
    (define (settlement-row id)
      (let ((s (find-first (lambda (s) (eq? id (cdr (assq 'id (cdr s))))) settlement-rows))) (and s (cdr s))))

    ;; (id . name), with the name as it is within a sentence.
    (define regions
      (cons '(ashmoor . "Ashmoor")
            (map (lambda (r)
                   (let ((name (cdr (assq 'name r))))
                     (cons (cdr (assq 'id r))
                           (if (and (> (string-length name) 4) (string=? (substring name 0 4) "The "))
                               (string-append "the " (substring name 4 (string-length name)))
                               name))))
                 region-rows)))

    ;; #f for an unknown region.
    (define (region-name id)
      (let ((r (assq id regions))) (and r (cdr r))))

    ;; What a level of a dungeon is called.
    (define (level-name location . place)
      (list-ref (place-level-names (if (pair? place) (car place) (find-place (car location)))) (- (cdr location) 1)))

    ;; How deep in Vel Aruun one would meet the like of a dungeon's level.
    (define (location-danger location . place)
      (+ (cdr location) (place-danger (if (pair? place) (car place) (find-place (car location)))) -1))

    ;; The locations of every level of every dungeon, in table order.
    (define (dungeon-levels)
      (apply append
             (map (lambda (p)
                    (let loop ((depth (length (place-level-names p))) (acc '()))
                      (if (= depth 0) acc (loop (- depth 1) (cons (cons (place-id p) depth) acc)))))
                  (places))))

    ;; How many dungeons the table lists before this one.
    ;; One made in the editor goes by its entity instead, since others come and go.
    (define (dungeon-index id . place)
      (let loop ((ps (if (and (pair? place) (place-door (car place))) place (places))) (n 0))
        (cond ((and (eq? (place-id (car ps)) id) (place-door (car ps))) (+ 1000 (entity-id (place-door (car ps)))))
              ((eq? (place-id (car ps)) id) n)
              ((eq? (place-kind (car ps)) 'dungeon) (loop (cdr ps) (+ n 1)))
              (else (loop (cdr ps) n)))))

    ;; The doors into a place, which the world file has. One leaves a step ahead of the door.
    (define (place-entrances p)
      (if (and (place-door p) (eq? (place-kind p) 'dungeon))
          (list (entity->entrance (place-door p)))
          (named-entrances p)))

    (define (named-entrances p)
      (let loop ((es (moor-entities 'dungeon-entrance)))
        (cond ((null? es) '())
              ((eq? (entity-prop (car es) 'to) (place-id p))
               (cons (entity->entrance (car es)) (loop (cdr es))))
              (else (loop (cdr es))))))

    ;; The region that a settlement stands in, or the one it is listed under while the world file lacks it.
    (define (settlement-region s name)
      (let ((e (find-first (lambda (e) (string=? name (entity-prop e 'name))) (moor-entities 'settlement))))
        (cdr (assq 'id (if e (region-row region-rows (entity-x e) (entity-y e)) (car s))))))

    ;; These are always there. The world file adds others.
    (define table
      (append
      (list (make-place 'cinderfell 'town "Cinderfell" 'ashmoor 0 '() '() #f)) ; and all of the moor around it
      (map (lambda (s) (let ((id (cdr (assq 'id (cdr s)))) (name (cdr (assq 'name (cdr s))))) (settlement id name (settlement-region s name))))
           settlement-rows)
      (list
            (dungeon 'vel-aruun "Vel Aruun Barrow" "Sunken Ossuary" "Whispering Catacombs" "Abyssal Nave")
            (dungeon 'skarn-kiln "Skarn Kiln" "Cold Flues" "Drowned Hearth")
            (dungeon 'anvil-delve "Anvil Delve" "Upper Workings" "Dropped Seam")
            (dungeon 'mossback-den "Mossback Den" "Green Burrow")
            (dungeon 'tollhouse "Nobody's Tollhouse" "Long Table")
            (dungeon 'gullet "The Gullet" "Wet Stair" "Second Stomach" "Quiet End")
            (dungeon 'fourth-sister "The Fourth Sister" "Set for Four")
            (dungeon 'marrow-stair "The Marrow Stair" "First Knuckle" "Second Knuckle" "Third Knuckle" "Marrow")
            (dungeon 'drowned-lamps "The Drowned Lamps" "Settling Tanks" "Lamp Room")
            (interior 'ilsa-house "Ilsa's House" 'ilsa 1
                      (make-passage 'ilsa-door (end 'ilsa-house 1 4 6 0 -1) #f))
            (interior 'orlo-house "Orlo's Workshop" 'graft-guild 2
                      (make-passage 'orlo-door (end 'orlo-house 1 3 6 0 -1)
                                    '(night 30 orlo-key))
                      (make-passage (end 'orlo-house 1 9 5 -1 0) (end 'orlo-house 2 0 1 1 0) #f))
            ;; Mirella is out by day, so that is when she locks up.
            (interior 'mirella-house "Mirella's House" 'mirella 1
                      (make-passage 'mirella-door (end 'mirella-house 1 0 3 1 0)
                                    '(day 25 mirella-key)))
            (interior 'barnaby-house "Barnaby's House" 'barnaby 2
                      (make-passage 'barnaby-door (end 'barnaby-house 1 3 6 0 -1) #f)
                      (make-passage 'barnaby-back-door (end 'barnaby-house 1 6 0 0 1) #f)
                      (make-passage (end 'barnaby-house 1 8 3 -1 0) (end 'barnaby-house 2 6 2 -1 0) #f)))))

    ;; Layouts for building entities that are no place of their own. Here and there a lock's hours are
    ;; a whole number instead: the rank in the guild that owns the building from which it opens.
    (define plans
      (list (interior 'cottage "Cottage" #f 1 (make-passage 'cottage-door (end 'cottage 1 3 5 0 -1) #f))
            (interior 'longhouse "Longhouse" #f 1 (make-passage 'longhouse-door (end 'longhouse 1 6 7 0 -1) #f))
            (interior 'shop "Shop" #f 1 (make-passage 'shop-door (end 'shop 1 4 6 0 -1) #f))
            (interior 'tavern "Tavern" #f 2
                      (make-passage 'tavern-door (end 'tavern 1 5 8 0 -1) #f)
                      (make-passage (end 'tavern 1 12 2 -1 0) (end 'tavern 2 12 2 -1 0) #f))
            (interior 'manor "Manor" #f 2
                      (make-passage 'manor-door (end 'manor 1 7 8 0 -1) #f)
                      (make-passage (end 'manor 1 14 2 -1 0) (end 'manor 2 14 1 -1 0) #f))
            (interior 'guild-hall "Guild Hall" #f 3
                      (make-passage 'guild-hall-door (end 'guild-hall 1 5 7 0 -1) #f)
                      (make-passage (end 'guild-hall 1 11 1 -1 0) (end 'guild-hall 2 11 1 -1 0) '(1 45 #f))
                      (make-passage (end 'guild-hall 2 3 7 0 -1) (end 'guild-hall 3 3 4 0 -1) '(4 65 #f)))))

    ;; The place behind a dungeon or building entity. Its ID is that of the entity, which it keeps for good.
    (define (entity-place e)
      (let ((name (entity-prop e 'name)) (tag (string-append (symbol->string (entity-kind e)) "-" (number->string (entity-id e)))))
        (if (eq? (entity-kind e) 'dungeon)
            (let ((levels (entity-prop e 'levels)))
              (%make-place (string->symbol tag) 'dungeon name 'ashmoor levels '()
                           (let loop ((n levels) (acc '()))
                             (cond ((= levels 1) (list name))
                                   ((= n 0) acc)
                                   (else (loop (- n 1) (cons (string-append name ", level " (number->string n)) acc)))))
                           #f (entity-prop e 'seed) (entity-prop e 'theme) (entity-prop e 'danger) #f e))
            (let ((plan (fixed-place (entity-prop e 'plan))) (owner (entity-prop e 'owner)))
              (%make-place (string->symbol tag) 'interior name 'ashmoor (place-depth-count plan)
                           (building-passages (string->symbol tag) (entity->entrance e) (place-passages plan)) '()
                           (case owner
                             ((none) #f)
                             ((resident) (let ((r (find-first (lambda (r) (on-step? r e)) (moor-entities 'resident)))) (and r (townsfolk-id r))))
                             (else owner))
                           #f #f 1 (place-id plan) e)))))

    ;; Someone of kind resident lives in the building on whose doorstep the world file puts them.
    (define (on-step? r building)
      (let ((a (degrees->radians (entity-angle building))))
        (and (= (floor (entity-x r)) (floor (+ (entity-x building) (cos a))))
             (= (floor (entity-y r)) (floor (+ (entity-y building) (sin a)))))))
    ;; The ID in (ashmoor people) of a townsfolk or resident entity.
    (define (townsfolk-id e) (string->symbol (string-append "townsfolk-" (number->string (entity-id e)))))

    ;; Those of a plan with one front door. Of its locks, only those that open for a rank come along.
    (define (building-passages id front passages)
      (define (moved e) (make-entrance (cons id (cdr (entrance-location e))) (entrance-door-x e) (entrance-door-y e)
                                       (entrance-x e) (entrance-y e) (entrance-angle e)))
      (map (lambda (w) (make-passage (if (symbol? (%outer w)) front (moved (%outer w))) (moved (passage-inner w))
                                        (let ((l (passage-lock w))) (and l (integer? (car l)) l))))
           passages))

    ;; Every place there is, looked up again when the world changes.
    (define known #f) ; (revision . places)
    (define (places)
      (unless (and known (= (car known) (world-revision moor)))
        (set! known (cons (world-revision moor) (append table (map entity-place (moor-entities 'dungeon 'building))))))
      (cdr known))

    (define (find-place id) (place-in (places) id))
    (define (fixed-place id) (place-in (append table plans) id))

    ;; The interior behind a house-door entity.
    (define (door-place id)
      (let loop ((ps table))
        (if (let any ((ws (place-passages (car ps)))) (and (pair? ws) (or (eq? (%outer (car ws)) id) (any (cdr ws)))))
            (car ps)
            (loop (cdr ps)))))

    (define (place-in ps id)
      (let loop ((ps ps))
        (cond ((null? ps) #f)
              ((eq? (place-id (car ps)) id) (car ps))
              (else (loop (cdr ps))))))

    (define (location? x)
      (and (pair? x)
           (exact-integer? (cdr x))
           (let ((p (find-place (car x))))
             (and p
                  (if (> (place-depth-count p) 0)
                      (<= 1 (cdr x) (place-depth-count p))
                      (and (= (cdr x) 0) (not (eq? (place-kind p) 'settlement))))))))

    ;; The settlement around a spot, or else the location's own place.
    (define (place-around location x y)
      (let ((e (and (equal? location '(cinderfell . 0)) (settlement-at x y))))
        (or (and e
                 (let loop ((ps table))
                   (and (pair? ps) (if (string=? (entity-prop e 'name) (place-name (car ps))) (car ps) (loop (cdr ps))))))
            (find-place (car location)))))

    ;; Where the door or stairs at cell (x, y) come out: the other end of their passage, or #f.
    (define (passage-from location x y)
      (define (here? e)
        (and (= (entrance-door-x e) x) (= (entrance-door-y e) y) (equal? (entrance-location e) location)))
      (let next-place ((ps (places)))
        (and (pair? ps)
             (let loop ((ws (place-passages (car ps))))
               (cond ((null? ws) (next-place (cdr ps)))
                     ((here? (passage-outer (car ws))) (passage-inner (car ws)))
                     ((here? (passage-inner (car ws))) (passage-outer (car ws)))
                     (else (loop (cdr ws))))))))

    ;; The dungeon behind the door at cell (x, y), or #f.
    (define (dungeon-at location x y)
      (let loop ((ps (places)))
        (and (pair? ps)
             (if (let any ((es (place-entrances (car ps))))
                   (and (pair? es)
                        (or (and (equal? (entrance-location (car es)) location)
                                 (= (entrance-door-x (car es)) x)
                                 (= (entrance-door-y (car es)) y))
                            (any (cdr es)))))
                 (car ps)
                 (loop (cdr ps))))))))
