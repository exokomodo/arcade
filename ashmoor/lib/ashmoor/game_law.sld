;; Bounties for (ashmoor game): what each crime costs, and what each settlement is owed. Who
;; sees a crime is in (ashmoor game_theft), and who collects is in (ashmoor game_guard).
(define-library (ashmoor game_law)
  (export crime-fine settlement-near settlement-here home-settlement
          game-bounty game-bounties add-bounty! clear-bounty!)
  (import (scheme base) (scheme cxr) (ashmoor moor) (ashmoor people) (except (ashmoor place) settlement-at)
          (ashmoor game_crypt) (ashmoor game_state)
          (only (komodo world) entity-id entity-x entity-y entity-prop))
  (begin
    ;; In marks.
    (define fines '((trespass . 10) (theft . 25) (assault . 40) (murder . 1000)))
    (define (crime-fine crime) (cdr (assq crime fines)))

    ;; A settlement is its entity in the world file. The nearest one keeps the law everywhere,
    ;; however far off, so #f only on a map with none.
    (define (settlement-near x y)
      (let loop ((es (moor-entities 'settlement)) (best #f) (best-d 0))
        (if (null? es)
            best
            (let ((d (+ (square (- (entity-x (car es)) x)) (square (- (entity-y (car es)) y)))))
              (if (or (not best) (< d best-d)) (loop (cdr es) (car es) d) (loop (cdr es) best best-d))))))

    ;; That of a spot anywhere. One under a roof goes by where its front door is.
    (define (settlement-at location x y)
      (if (= (cdr location) 0)
          (settlement-near x y)
          (let* ((place (find-place (car location)))
                 (doors (append (place-entrances place)
                                (filter (lambda (e) (= (cdr (entrance-location e)) 0))
                                        (map passage-outer (place-passages place))))))
            (and (pair? doors) (settlement-near (entrance-x (car doors)) (entrance-y (car doors)))))))

    (define (settlement-here g) (settlement-at (game-location g) (game-px g) (game-py g)))
    (define (home-settlement id)
      (let ((home (person-home id))) (settlement-at (car home) (cadr home) (caddr home))))

    ;; Marks owed to a settlement, or to the one the player is in.
    (define (game-bounty g . settlement)
      (let* ((s (if (pair? settlement) (car settlement) (settlement-here g)))
             (owed (and s (assv (entity-id s) (%bounties g)))))
        (if owed (cdr owed) 0)))

    ;; Every one there is, as (settlement name . marks).
    (define (game-bounties g)
      (map (lambda (s) (cons (entity-prop s 'name) (game-bounty g s)))
           (filter (lambda (s) (> (game-bounty g s) 0)) (moor-entities 'settlement))))

    (define (clear-bounty! g s)
      (%bounties-set! g (filter (lambda (b) (not (eqv? (car b) (entity-id s)))) (%bounties g))))

    (define (add-bounty! g s marks)
      (let ((owed (+ (game-bounty g s) marks)))
        (clear-bounty! g s)
        (%bounties-set! g (cons (cons (entity-id s) owed) (%bounties g)))))))
