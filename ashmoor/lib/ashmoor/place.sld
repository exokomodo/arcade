;; Every exterior, town, dungeon, and interior by ID. A location is (place-id . depth): depth
;; 0 is a place in the open. A dungeon's levels and an interior's floors count from 1.
(define-library (ashmoor place)
  (export places find-place place-id place-kind place-name place-depth-count place-entrances
          entrance-location entrance-door-x entrance-door-y entrance-x entrance-y entrance-angle
          location? dungeon-at
          place-passages passage-outer passage-inner passage-lock passage-from)
  (import (scheme base) (scheme inexact))
  (begin
    (define-record-type <place>
      (make-place id kind name depth-count entrances passages)
      place?
      (id place-id)
      (kind place-kind) ; exterior, town, dungeon, or interior
      (name place-name)
      (depth-count place-depth-count) ; levels of a dungeon or floors of an interior, else 0
      (entrances place-entrances) ; of a dungeon
      (passages place-passages)) ; the doors and stairs of an interior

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
      (outer passage-outer)
      (inner passage-inner)
      (lock passage-lock))

    (define north (* -2 (atan 1)))

    ;; The end at cell (x, y), whose open floor is one step (dx, dy) away.
    (define (end id depth x y dx dy)
      (make-entrance (cons id depth) x y (+ x dx 0.5) (+ y dy 0.5) (atan dy dx)))

    ;; Floor 1 is the one the front door opens on. The others may be above or below it.
    (define (interior id name floors . passages)
      (make-place id 'interior name floors '() passages))

    (define places
      (list (make-place 'cinderfell 'town "Cinderfell" 0 '() '())
            (make-place 'vel-aruun 'dungeon "Vel Aruun Barrow" 3
                        (list (make-entrance '(cinderfell . 0) 11 15 11.5 14.5 north))
                        '())
            (interior 'ilsa-house "Ilsa's House" 1
                      (make-passage (end 'cinderfell 0 5 4 0 1) (end 'ilsa-house 1 4 6 0 -1) #f))
            (interior 'orlo-house "Orlo's Workshop" 2
                      (make-passage (end 'cinderfell 0 6 11 0 1) (end 'orlo-house 1 3 6 0 -1)
                                    '(night 30 orlo-key))
                      (make-passage (end 'orlo-house 1 9 5 -1 0) (end 'orlo-house 2 0 1 1 0) #f))
            ;; Mirella is out by day, so that is when she locks up.
            (interior 'mirella-house "Mirella's House" 1
                      (make-passage (end 'cinderfell 0 19 8 -1 0) (end 'mirella-house 1 0 3 1 0)
                                    '(day 25 mirella-key)))
            (interior 'barnaby-house "Barnaby's House" 2
                      (make-passage (end 'cinderfell 0 15 4 0 1) (end 'barnaby-house 1 3 6 0 -1) #f)
                      (make-passage (end 'cinderfell 0 17 2 0 -1) (end 'barnaby-house 1 6 0 0 1) #f)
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
                      (= (cdr x) 0))))))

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
