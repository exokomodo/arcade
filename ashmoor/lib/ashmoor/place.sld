;; Every exterior, town, dungeon, and interior by ID. A location is (place-id . depth): depth
;; 0 is a place in the open. A dungeon's levels and an interior's floors count from 1.
(define-library (ashmoor place)
  (export places find-place place-id place-kind place-name place-region region-name place-depth-count place-owner place-entrances
          level-name dungeon-levels dungeon-index
          entrance-location entrance-door-x entrance-door-y entrance-x entrance-y entrance-angle
          location? dungeon-at settlement-at
          place-passages passage-outer passage-inner passage-lock passage-from)
  (import (scheme base) (scheme inexact) (ashmoor moor)
          (only (komodo world) entity-x entity-y entity-angle entity-prop))
  (begin
    (define-record-type <place>
      (make-place id kind name region depth-count passages level-names owner)
      place?
      (id place-id)
      (kind place-kind) ; exterior, town, settlement (one that stands in a town's outdoors), dungeon, or interior
      (name place-name)
      (region place-region)
      (depth-count place-depth-count) ; levels of a dungeon or floors of an interior, else 0
      (passages place-passages) ; the doors and stairs of an interior
      (level-names place-level-names) ; of a dungeon, from the top down, else ()
      (owner place-owner)) ; the person or guild whose house it is, with all that is in it, or #f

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

    ;; (id . name)
    (define regions '((ashmoor . "Ashmoor") (heatherback . "Heatherback") (salt-strand . "the Salt Strand")))

    ;; #f for an unknown region.
    (define (region-name id)
      (let ((r (assq id regions))) (and r (cdr r))))

    ;; What a level of a dungeon is called.
    (define (level-name location)
      (list-ref (place-level-names (find-place (car location))) (- (cdr location) 1)))

    ;; The locations of every level of every dungeon, in table order.
    (define (dungeon-levels)
      (apply append
             (map (lambda (p)
                    (let loop ((depth (length (place-level-names p))) (acc '()))
                      (if (= depth 0) acc (loop (- depth 1) (cons (cons (place-id p) depth) acc)))))
                  places)))

    ;; How many dungeons the table lists before this one.
    (define (dungeon-index id)
      (let loop ((ps places) (n 0))
        (cond ((eq? (place-id (car ps)) id) n)
              ((eq? (place-kind (car ps)) 'dungeon) (loop (cdr ps) (+ n 1)))
              (else (loop (cdr ps) n)))))

    ;; The doors into a place, which the world file has. One leaves a step ahead of the door.
    (define (place-entrances p)
      (let loop ((es (moor-entities 'dungeon-entrance)))
        (cond ((null? es) '())
              ((eq? (entity-prop (car es) 'to) (place-id p))
               (cons (entity->entrance (car es)) (loop (cdr es))))
              (else (loop (cdr es))))))

    (define places
      (list (make-place 'cinderfell 'town "Cinderfell" 'ashmoor 0 '() '() #f) ; and all of the moor around it
            (settlement 'hushwick "Hushwick" 'heatherback)
            (settlement 'brinehook "Brinehook" 'salt-strand)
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
                      (make-passage (end 'barnaby-house 1 8 3 -1 0) (end 'barnaby-house 2 6 2 -1 0) #f))))

    (define (find-place id)
      (let loop ((ps places))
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
    (define (settlement-at location x y)
      (define (around? p)
        (and (eq? (place-kind p) 'settlement)
             (let loop ((es (moor-entities 'settlement)))
               (and (pair? es)
                    (or (and (string=? (entity-prop (car es) 'name) (place-name p))
                             (<= (+ (square (- x (entity-x (car es)))) (square (- y (entity-y (car es))))) (square (entity-prop (car es) 'radius))))
                        (loop (cdr es)))))))
      (or (and (equal? location '(cinderfell . 0))
               (let loop ((ps places)) (and (pair? ps) (if (around? (car ps)) (car ps) (loop (cdr ps))))))
          (find-place (car location))))

    ;; Where the door or stairs at cell (x, y) come out: the other end of their passage, or #f.
    (define (passage-from location x y)
      (define (here? e)
        (and (= (entrance-door-x e) x) (= (entrance-door-y e) y) (equal? (entrance-location e) location)))
      (let next-place ((ps places))
        (and (pair? ps)
             (let loop ((ws (place-passages (car ps))))
               (cond ((null? ws) (next-place (cdr ps)))
                     ((here? (passage-outer (car ws))) (passage-inner (car ws)))
                     ((here? (passage-inner (car ws))) (passage-outer (car ws)))
                     (else (loop (cdr ws))))))))

    ;; The dungeon behind the door at cell (x, y), or #f.
    (define (dungeon-at location x y)
      (let loop ((ps places))
        (and (pair? ps)
             (if (let any ((es (place-entrances (car ps))))
                   (and (pair? es)
                        (or (and (equal? (entrance-location (car es)) location)
                                 (= (entrance-door-x (car es)) x)
                                 (= (entrance-door-y (car es)) y))
                            (any (cdr es)))))
                 (car ps)
                 (loop (cdr ps))))))))
