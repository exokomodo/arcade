;; Which places are dangerous. That goes by what lives there, and never by the player's level.
(define-library (ashmoor danger)
  (export regions deadly-regions deadly-dungeons)
  (import (scheme base) (ashmoor place))
  (begin
    (define deadly 3) ; the danger that people and signs warn about, out of 3

    (define (filter keep? xs)
      (cond ((null? xs) '()) ((keep? (car xs)) (cons (car xs) (filter keep? (cdr xs)))) (else (filter keep? (cdr xs)))))

    (define (regions) region-rows)

    (define (deadly-regions) (filter (lambda (r) (>= (cdr (assq 'danger r)) deadly)) (regions)))

    ;; Those whose lowest level is as bad as the bottom of Vel Aruun.
    (define (deadly-dungeons)
      (filter (lambda (p) (and (eq? (place-kind p) 'dungeon)
                               (>= (location-danger (cons (place-id p) (place-depth-count p)) p) deadly)))
              (places)))))
