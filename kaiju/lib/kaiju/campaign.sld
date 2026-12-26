;; What one run has done, from hatching to victory. A campaign is an alist, and updates return a
;; new one:
;;   cycle     how many New Game+ eggs came before
;;   time      seconds played
;;   visited   planets landed on
;;   rulers    planets whose ruler has fallen
;;   quests, rivals, space   how many completed or beaten
;;   won       has the Prime Progenitor been devoured?
(define-library (kaiju campaign)
  (export new-campaign campaign-ref campaign-add campaign-mark campaign-marked? campaign-win
          campaign->entries entries->campaign next-seed format-time)
  (import (scheme base) (scheme inexact))
  (begin
    (define planet-count 5)

    (define (new-campaign . opt-cycle)
      (list (cons 'cycle (if (pair? opt-cycle) (car opt-cycle) 0))
            '(time . 0.0) '(visited 0) '(rulers) '(quests . 0) '(rivals . 0) '(space . 0) '(won . #f)))

    (define (campaign-ref c key) (cdr (assq key c)))
    (define (campaign-set c key value)
      (map (lambda (e) (if (eq? (car e) key) (cons key value) e)) c))
    (define (campaign-add c key amount) (campaign-set c key (+ (campaign-ref c key) amount)))
    (define (campaign-marked? c key planet) (and (memv planet (campaign-ref c key)) #t))
    (define (campaign-mark c key planet)
      (if (campaign-marked? c key planet) c
          (campaign-set c key (cons planet (campaign-ref c key)))))
    (define (campaign-win c) (campaign-set c 'won #t))

    ;; -- Saved form: every entry is a list, ((cycle 0) (visited 0 2) ...) ------------------------
    (define (listy? key) (memq key '(visited rulers)))
    (define (campaign->entries c)
      (map (lambda (e) (if (listy? (car e)) e (list (car e) (cdr e)))) c))

    (define (planets? xs)
      (or (null? xs)
          (and (pair? xs) (exact-integer? (car xs)) (< -1 (car xs) planet-count)
               (list? (cdr xs)) (not (memv (car xs) (cdr xs))) (planets? (cdr xs)))))
    (define (valid? key value)
      (case key
        ((visited rulers) (planets? value))
        ((time) (and (real? value) (finite? value) (>= value 0.0)))
        ((won) (boolean? value))
        (else (and (exact-integer? value) (>= value 0)))))
    ;; The campaign, or #f if anything is missing or out of place.
    (define (entries->campaign entries)
      (and (list? entries)
           (let loop ((template (new-campaign)) (out '()))
             (if (null? template) (reverse out)
                 (let* ((key (caar template)) (e (find-entry entries key)))
                   (and e
                        (or (listy? key) (= (length e) 2))
                        (let ((value (if (listy? key) (cdr e) (cadr e))))
                          (and (valid? key value) (loop (cdr template) (cons (cons key value) out))))))))))
    (define (find-entry entries key)
      (cond ((null? entries) #f)
            ((and (pair? (car entries)) (list? (car entries)) (eq? (caar entries) key)) (car entries))
            (else (find-entry (cdr entries) key))))

    ;; The seed of the solar system that the next New Game+ egg hatches in.
    (define (next-seed seed) (+ 1 (modulo (* 48271 (+ 11 (modulo seed 2147483647))) 2147483646)))

    (define (format-time seconds)
      (let* ((s (exact (floor seconds))) (h (quotient s 3600)) (m (quotient (modulo s 3600) 60))
             (two (lambda (n) (string-append (if (< n 10) "0" "") (number->string n)))))
        (string-append (if (> h 0) (string-append (number->string h) ":" (two m)) (number->string m))
                       ":" (two (modulo s 60)))))))
