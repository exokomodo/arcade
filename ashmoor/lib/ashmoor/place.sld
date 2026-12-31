;; Every exterior, town, and dungeon by ID. A location is (place-id . depth): depth 0 is a
;; place in the open, and a dungeon's levels count from 1.
(define-library (ashmoor place)
  (export places find-place place-id place-kind place-name place-region region-name place-depth-count place-entrances
          entrance-location entrance-door-x entrance-door-y entrance-x entrance-y entrance-angle
          location? dungeon-at)
  (import (scheme base) (scheme inexact) (ashmoor moor)
          (only (komodo world) entity-x entity-y entity-angle entity-prop))
  (begin
    (define-record-type <place>
      (make-place id kind name region depth-count)
      place?
      (id place-id)
      (kind place-kind) ; exterior, town, or dungeon
      (name place-name)
      (region place-region)
      (depth-count place-depth-count)) ; levels of a dungeon, else 0

    ;; A door into a dungeon's first level: its location and cell, and where one stands on leaving.
    (define-record-type <entrance>
      (make-entrance location door-x door-y x y angle)
      entrance?
      (location entrance-location)
      (door-x entrance-door-x)
      (door-y entrance-door-y)
      (x entrance-x)
      (y entrance-y)
      (angle entrance-angle))

    ;; (id . name)
    (define regions '((ashmoor . "Ashmoor")))

    ;; #f for an unknown region.
    (define (region-name id)
      (let ((r (assq id regions))) (and r (cdr r))))

    (define places
      (list (make-place 'cinderfell 'town "Cinderfell" 'ashmoor 0)
            (make-place 'vel-aruun 'dungeon "Vel Aruun Barrow" 'ashmoor 3)))

    ;; The doors into a place, which the world file has. One leaves a step ahead of the door.
    (define (place-entrances p)
      (let loop ((es (moor-entities 'dungeon-entrance)))
        (cond ((null? es) '())
              ((eq? (entity-prop (car es) 'to) (place-id p))
               (cons (entity->entrance (car es)) (loop (cdr es))))
              (else (loop (cdr es))))))

    (define (entity->entrance e)
      (let ((x (entity-x e)) (y (entity-y e)) (angle (degrees->radians (entity-angle e))))
        (make-entrance '(cinderfell . 0) (exact (floor x)) (exact (floor y))
                       (+ x (cos angle)) (+ y (sin angle)) angle)))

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
                  (if (eq? (place-kind p) 'dungeon)
                      (<= 1 (cdr x) (place-depth-count p))
                      (= (cdr x) 0))))))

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
