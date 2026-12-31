;; Every exterior, town, and dungeon by ID. A location is (place-id . depth): depth 0 is a
;; place in the open, and a dungeon's levels count from 1.
(define-library (ashmoor place)
  (export places find-place place-id place-kind place-name place-region region-name place-depth-count place-entrances
          entrance-location entrance-door-x entrance-door-y entrance-x entrance-y entrance-angle
          location? dungeon-at)
  (import (scheme base) (scheme inexact))
  (begin
    (define-record-type <place>
      (make-place id kind name region depth-count entrances)
      place?
      (id place-id)
      (kind place-kind) ; exterior, town, or dungeon
      (name place-name)
      (region place-region)
      (depth-count place-depth-count) ; levels of a dungeon, else 0
      (entrances place-entrances))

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

    (define north (* -2 (atan 1)))

    ;; (id . name)
    (define regions '((ashmoor . "Ashmoor")))

    ;; #f for an unknown region.
    (define (region-name id)
      (let ((r (assq id regions))) (and r (cdr r))))

    (define places
      (list (make-place 'cinderfell 'town "Cinderfell" 'ashmoor 0 '())
            (make-place 'vel-aruun 'dungeon "Vel Aruun Barrow" 'ashmoor 3
                        (list (make-entrance '(cinderfell . 0) 11 15 11.5 14.5 north)))))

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
