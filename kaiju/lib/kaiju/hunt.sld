;; What the hunters know. Trouble only counts once somebody reports it or sees it. Then they go to where the kaiju
;; was last seen and search from there, in wider and wider circles, until they find it or give up. They come from
;; police stations and bases, and one that has been wrecked sends nobody for a while.
(define-library (kaiju hunt)
  (export make-hunt hunt-mood hunt-last hunt->list list->hunt hunt-report! hunt-step! hunt-force search-reach alert-after can-hide?
          sight-range witness-reach call-seconds
          branch post-covering post-sending raid-hit! raided? raid-seconds)
  (import (scheme base) (scheme inexact) (kaiju sphere) (kaiju city) (kaiju army))
  (begin
    (define-record-type <hunt>
      (%make-hunt mood last doubt raids)
      hunt?
      (mood hunt-mood hunt-mood-set!)    ; unseen, searched, or seen
      (last hunt-last hunt-last-set!)    ; where it was last seen, as a unit vector, or #f
      (doubt hunt-doubt hunt-doubt-set!) ; seconds since then
      (raids hunt-raids hunt-raids-set!)) ; #(post harm until): how much it was wrecked, and when it is back, or 0
    (define (make-hunt) (%make-hunt 'unseen #f 0.0 '()))
    ;; For snapshots.
    (define (hunt->list h) (list (hunt-mood h) (hunt-last h) (hunt-doubt h) (map vector->list (hunt-raids h))))
    (define (list->hunt x) (%make-hunt (car x) (cadr x) (list-ref x 2) (map list->vector (list-ref x 3))))

    ;; -- Seen and lost ---------------------------------------------------------------------------------
    (define hide-until 40.0) ; meters tall. A bigger kaiju can be seen from everywhere
    (define (can-hide? height) (< height hide-until))
    (define grace 2.0)       ; seconds out of sight before they lose it
    ;; Somebody says it is at `up`. Returns whether that is news.
    (define (hunt-report! h up)
      (let ((news? (eq? 'unseen (hunt-mood h))))
        (unless (eq? 'seen (hunt-mood h)) (hunt-mood-set! h 'searched) (hunt-last-set! h up) (hunt-doubt-set! h 0.0))
        news?))
    ;; One frame, with a kaiju at `up` that somebody sees or not. Returns found, lost, over, or #f.
    (define (hunt-step! h up seen? alert dt)
      (define was (hunt-mood h))
      (hunt-doubt-set! h (if seen? 0.0 (+ (hunt-doubt h) dt)))
      (cond (seen? (hunt-mood-set! h 'seen) (hunt-last-set! h up) (if (eq? was 'seen) #f 'found))
            ((and (eq? was 'seen) (< (hunt-doubt h) grace)) (hunt-last-set! h up) #f) ; they can guess
            ((eq? was 'seen) (hunt-mood-set! h 'searched) 'lost)
            ((and (eq? was 'searched) (<= alert 0.0)) (hunt-mood-set! h 'unseen) (hunt-last-set! h #f) 'over)
            (else #f)))
    ;; Meters around the last place that they search.
    (define (search-reach h) (min 220.0 (+ 40.0 (* 4.0 (hunt-doubt h)))))
    ;; `calm?` is whether it has been out of trouble for a while.
    (define (alert-after alert mood height calm? dt)
      (if (and calm? (not (and (eq? mood 'seen) (can-hide? height)))) (max 0.0 (- alert (* 0.12 dt))) alert))
    ;; How many they send, or half as many where the base is `weak?`.
    (define (hunt-force h alert weak?)
      (cond ((eq? 'unseen (hunt-mood h)) 0) (weak? (quotient (wanted-units alert) 2)) (else (wanted-units alert))))

    ;; How far away it can be seen, if nothing is in the way.
    (define (sight-range kind height)
      (max (* (natural-size) (case kind ((helicopter jet) 180.0) ((destroyer mech) 400.0) (else 110.0))) (* 6.0 height)))
    (define (witness-reach height) (+ 40.0 (* 5.0 height)))
    (define call-seconds 2.5) ; a witness on the phone, who can still be stopped

    ;; -- Stations and bases ----------------------------------------------------------------------------
    (define (branch kind) (if (memq kind '(police armed hunter)) 'police 'base))
    (define (nearest posts kind x y ok?)
      (let loop ((ps posts) (best #f) (gap 1e30))
        (if (null? ps) best
            (let ((g (+ (square (- x (post-x (car ps)))) (square (- y (post-y (car ps)))))))
              (if (and (< g gap) (eq? (branch kind) (post-kind (car ps))) (ok? (car ps))) (loop (cdr ps) (car ps) g) (loop (cdr ps) best gap))))))
    ;; Whose district (x y) is in, for units of this kind, or #f.
    (define (post-covering posts kind x y) (nearest posts kind x y (lambda (p) #t)))
    ;; Who sends them: the same, or the next one while that is out of action. #f if none is left.
    (define (post-sending h posts kind x y now) (nearest posts kind x y (lambda (p) (not (raided? h (post-id p) now)))))

    (define raid-seconds 300.0) ; how long a wrecked post stays out of action
    (define raid-harm 12.0)     ; pieces of wall three meters wide that have to go
    (define (raid-of h id) (let loop ((rs (hunt-raids h))) (and (pair? rs) (if (eq? id (vector-ref (car rs) 0)) (car rs) (loop (cdr rs))))))
    (define (raided? h id now) (let ((r (raid-of h id))) (and r (< now (vector-ref r 2)))))
    ;; Returns #t if this puts it out of action.
    (define (raid-hit! h id harm now)
      (let ((r (or (raid-of h id) (let ((r (vector id 0.0 0.0))) (hunt-raids-set! h (cons r (hunt-raids h))) r))))
        (and (not (raided? h id now))
             (begin
               (when (> (vector-ref r 2) 0.0) (vector-set! r 1 0.0) (vector-set! r 2 0.0)) ; it was rebuilt
               (vector-set! r 1 (+ harm (vector-ref r 1)))
               (and (>= (vector-ref r 1) raid-harm) (begin (vector-set! r 2 (+ now raid-seconds)) #t))))))))
