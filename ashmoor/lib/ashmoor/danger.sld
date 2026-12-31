;; Which places are dangerous. That goes by what lives there, and never by the player's level.
(define-library (ashmoor danger)
  (export regions deadly-regions deadly-dungeons)
  (import (scheme base) (summa dron) (only (ashmoor attitudes) plain) (ashmoor moor) (ashmoor place))
  (begin
    (define deadly 3) ; the danger that people and signs warn about, out of 3

    (define (filter keep? xs)
      (cond ((null? xs) '()) ((keep? (car xs)) (cons (car xs) (filter keep? (cdr xs)))) (else (filter keep? (cdr xs)))))

    ;; The rows of maps/regions.dron, with the middle of each where it is on this moor.
    (define regions
      (let* ((path (string-append maps-dir "/regions.dron"))
             (rows (guard (e (#t (error (string-append path " is missing or damaged. Restore it with `git checkout -- ashmoor/maps/regions.dron`."))))
                     (map (lambda (r)
                            (define (moved key by) (cons key (- (cdr (assq key r)) by)))
                            (cdr (assq 'danger r)) ; an error without one
                            (append (list (moved 'x (car moor-corner)) (moved 'y (cdr moor-corner))) r))
                          (cdr (assq 'regions (plain (dron-read-file path))))))))
        (lambda () rows)))

    (define (deadly-regions) (filter (lambda (r) (>= (cdr (assq 'danger r)) deadly)) (regions)))

    ;; Those whose lowest level is as bad as the bottom of Vel Aruun.
    (define (deadly-dungeons)
      (filter (lambda (p) (and (eq? (place-kind p) 'dungeon)
                               (>= (location-danger (cons (place-id p) (place-depth-count p)) p) deadly)))
              (places)))))
