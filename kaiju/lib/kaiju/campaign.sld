;; What one run has done, from hatching to victory. A campaign is an alist, and updates return a
;; new one:
;;   cycle     how many New Game+ eggs came before
;;   time      seconds played
;;   visited   planets landed on
;;   rulers    planets whose ruler has fallen
;;   quests, rivals, space   how many completed or beaten
;;   won       has the Prime Progenitor been devoured?
;;   stage-times     seconds played in each stage: ((street 12.5) ...)
;;   missions        finished ones, by ID
;;   checkpoint      (mission step) to go back to, or ()
;;   moves           learned ones, by ID from (kaiju powers)
;;   points          left to spend on them
;;   damage          what is broken in towns: ((planet town block lot age run ...) ...), as (kaiju world)'s
;;                   `world-damage` lists it
;;   eaten-planets   planets that are gone
;;   horrors-seen, horrors-eaten   vast horrors, by kind, as in (kaiju horror)
(define-library (kaiju campaign)
  (export new-campaign campaign-ref campaign-add campaign-mark campaign-unmark campaign-marked? campaign-win
          campaign-play stage-seconds campaign-checkpoint campaign-no-checkpoint campaign-damage max-damage max-damage-numbers fit-damage
          campaign-stages campaign-stage stage-start
          campaign->entries entries->campaign next-seed format-time)
  (import (scheme base) (scheme inexact) (scheme sort) (kaiju stages))
  (begin
    (define planet-count 6)            ; ones with ground, and with those that can only be eaten:
    (define world-count 16)
    (define max-damage 4096)           ; buildings
    (define max-damage-numbers 32768)  ; and numbers for all of them, about 200 kB

    ;; Saves hold a stage by name.
    (define campaign-stages stage-names)
    (define (campaign-stage height) (stage-named (stage-of height)))

    (define (new-campaign . opt-cycle)
      (list (cons 'cycle (if (pair? opt-cycle) (car opt-cycle) 0))
            '(time . 0.0) '(visited 0) '(rulers) '(quests . 0) '(rivals . 0) '(space . 0) '(won . #f)
            '(stage-times) '(missions) '(checkpoint) '(moves) '(points . 0) '(damage) '(eaten-planets) '(horrors-seen) '(horrors-eaten)))
    (define newer '(horrors-seen horrors-eaten)) ; saves from before these have none

    (define (campaign-ref c key) (cdr (assq key c)))
    (define (campaign-set c key value)
      (map (lambda (e) (if (eq? (car e) key) (cons key value) e)) c))
    (define (campaign-add c key amount) (campaign-set c key (+ (campaign-ref c key) amount)))
    ;; For the lists of planets and IDs.
    (define (campaign-marked? c key id) (and (memv id (campaign-ref c key)) #t))
    (define (campaign-mark c key id)
      (if (campaign-marked? c key id) c
          (campaign-set c key (cons id (campaign-ref c key)))))
    (define (campaign-unmark c key id)
      (campaign-set c key (let loop ((ids (campaign-ref c key))) (cond ((null? ids) '()) ((eqv? id (car ids)) (loop (cdr ids))) (else (cons (car ids) (loop (cdr ids))))))))
    (define (campaign-win c) (campaign-set c 'won #t))
    (define (campaign-checkpoint c mission step) (campaign-set c 'checkpoint (list mission step)))
    (define (campaign-no-checkpoint c) (campaign-set c 'checkpoint '()))
    (define (campaign-damage c damage) (campaign-set c 'damage damage))
    ;; As much of the damage as a save has room for. What is oldest goes first: it is closest to being rebuilt.
    (define (fit-damage damage)
      (let loop ((ds (list-sort (lambda (a b) (< (list-ref a 4) (list-ref b 4))) damage)) (count 0) (numbers 0) (out '()))
        (let ((numbers (+ numbers (if (pair? ds) (length (car ds)) 0))))
          (if (or (null? ds) (= count max-damage) (> numbers max-damage-numbers)) (reverse out)
              (loop (cdr ds) (+ count 1) numbers (cons (car ds) out))))))

    (define (stage-seconds c stage)
      (let ((e (assq stage (campaign-ref c 'stage-times)))) (if e (cadr e) 0.0)))
    ;; Counts `seconds` toward both the stage and the total.
    (define (campaign-play c stage seconds)
      (let ((times (campaign-ref c 'stage-times)) (now (list stage (+ (stage-seconds c stage) seconds))))
        (campaign-set (campaign-add c 'time seconds) 'stage-times
                      (if (assq stage times)
                          (map (lambda (e) (if (eq? (car e) stage) now e)) times)
                          (cons now times)))))

    ;; -- Saved form: every entry is a list, ((cycle 0) (visited 0 2) ...) ------------------------
    (define (listy? key) (memq key '(visited rulers stage-times missions checkpoint moves damage eaten-planets horrors-seen horrors-eaten)))
    (define (campaign->entries c)
      (map (lambda (e) (if (listy? (car e)) e (list (car e) (cdr e)))) c))

    (define (all? ok? xs) (or (null? xs) (and (ok? (car xs)) (all? ok? (cdr xs)))))
    (define (distinct? xs) (or (null? xs) (and (not (memv (car xs) (cdr xs))) (distinct? (cdr xs)))))
    (define (planet? x) (and (exact-integer? x) (< -1 x planet-count)))
    (define (world? x) (and (exact-integer? x) (< -1 x world-count)))
    (define (seconds? x) (and (real? x) (finite? x) (>= x 0.0)))
    (define (stage-time? e)
      (and (list? e) (= (length e) 2) (memq (car e) campaign-stages) (seconds? (cadr e))))
    (define (checkpoint? xs)
      (or (null? xs)
          (and (= (length xs) 2) (symbol? (car xs)) (exact-integer? (cadr xs)) (>= (cadr xs) 0))))
    (define (damage? e)
      (and (list? e) (>= (length e) 5) (planet? (car e))
           (all? (lambda (x) (and (real? x) (finite? x))) (cdr e))))
    (define (valid? key value)
      (case key
        ((visited rulers) (and (all? planet? value) (distinct? value)))
        ((eaten-planets) (and (all? world? value) (distinct? value)))
        ((missions moves horrors-seen horrors-eaten) (and (all? symbol? value) (distinct? value)))
        ((checkpoint) (checkpoint? value))
        ((damage) (and (<= (length value) max-damage) (all? damage? value) (<= (apply + (map length value)) max-damage-numbers)))
        ((stage-times) (and (all? stage-time? value) (distinct? (map car value))))
        ((time points) (seconds? value))
        ((won) (boolean? value))
        (else (and (exact-integer? value) (>= value 0)))))
    ;; The campaign, or #f if anything is missing or out of place.
    (define (entries->campaign entries)
      (and (list? entries)
           (let loop ((template (new-campaign)) (out '()))
             (if (null? template) (reverse out)
                 (let* ((key (caar template)) (e (or (find-entry entries key) (and (memq key newer) (list key)))))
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
