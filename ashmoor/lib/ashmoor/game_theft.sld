;; Crime for (ashmoor game): who notices the player, what belongs to whom, being seen to steal,
;; and picking pockets. There are no bounties until #196.
(define-library (ashmoor game_theft)
  (export game-seen? creeping? owner-now container-owner commit-theft! pick-chance pick-pocket!)
  (import (scheme base) (scheme inexact) (ashmoor raycast) (ashmoor character) (ashmoor creature) (ashmoor factions)
          (ashmoor people) (ashmoor place) (ashmoor dungeon_interact)
          (ashmoor game_crypt) (ashmoor game_state) (ashmoor game_body) (ashmoor game_social) (ashmoor game_trade))
  (begin
    (define theft-offense -20) ; to an owner's liking, or a guild's reputation, which counts half
    (define sight-limit 14)    ; tiles; nobody notices the player from farther

    (define (any? ok? xs) (and (pair? xs) (or (ok? (car xs)) (any? ok? (cdr xs)))))

    ;; Being noticed

    (define (within? g cr range)
      (let* ((x (creature-x cr)) (y (creature-y cr)) (dx (- x (game-px g))) (dy (- y (game-py g))))
        (and (creature-alive? cr)
             (<= (+ (* dx dx) (* dy dy)) (* range range))
             (line-of-sight? (game-world g) x y (game-px g) (game-py g) 0.5 (+ 0.5 (game-vault-z g))))))

    (define (facing-player? g p)
      (let ((b (person-body p)))
        (> (+ (* (cos (person-angle p)) (- (game-px g) (creature-x b)))
              (* (sin (person-angle p)) (- (game-py g) (creature-y b))))
           0)))

    ;; Whether someone notices the player now. Footsteps give away what goes on behind them,
    ;; unless the player sneaks and their ears are no better than most.
    (define (notices? g p)
      (let ((id (person-id p)))
        (and (within? g (person-body p) (game-notice-range g id))
             (or (not (game-sneaking? g))
                 (memq 'keen-ears (species-traits id))
                 (facing-player? g p)))))

    (define (witnesses g)
      (filter (lambda (p) (notices? g p)) (near-people g sight-limit)))

    ;; Whether any person or creature is aware of the player.
    (define (game-seen? g)
      (or (pair? (witnesses g))
          (any? (lambda (cr)
                  (and (creature-alive? cr)
                       (or (creature-aggro? cr)
                           (and (not (dozing? g cr)) (within? g cr (stealth-range g wake-range))))))
                (near-creatures g sight-limit))))

    ;; Whether the player is getting past someone who would notice them walking.
    (define (creeping? g)
      (and (game-sneaking? g)
           (not (game-seen? g))
           (or (any? (lambda (p) (within? g (person-body p) (plain-notice-range g (person-id p))))
                     (near-people g sight-limit))
               (any? (lambda (cr) (and (not (dozing? g cr)) (within? g cr wake-range))) (near-creatures g wake-range)))))

    ;; Ownership

    ;; The owner, or #f if there is none or they are dead. A guild never dies.
    (define (owner-now g owner)
      (let ((p (and owner (game-person g owner))))
        (and (or (not p) (person-alive? p)) owner)))

    ;; Whose chest or barrel this is: that of whoever owns the building.
    (define (container-owner g le)
      (and (not (eq? (lock-kind (lock-entry-lock le)) 'door))
           (owner-now g (place-owner (find-place (car (game-location g)))))))

    ;; Call once something of an owner's is in the player's hands. If anyone saw, the owner hears.
    (define (commit-theft! g owner)
      (let ((seen-by (witnesses g)))
        (when (pair? seen-by)
          (if (memq owner faction-ids)
              (adjust-rep! (game-factions g) owner theft-offense)
              (change-liking! g owner theft-offense))
          (say! g (string-append (person-name (person-id (car seen-by))) " sees you steal!")))))

    (define (face-player! g p)
      (let ((b (person-body p)))
        (person-face! p (atan (- (game-py g) (creature-y b)) (- (game-px g) (creature-x b))))))

    ;; Pockets

    ;; Percent.
    (define (pick-chance g id)
      (let ((c (game-character g)))
        (clamp (- (+ 40 (character-skill c 'sneak) (quotient (character-attribute c 'agility) 4))
                  (* 3 (person-level id)))
               5 95)))

    ;; Takes all that a living person carries, once, unless they notice.
    (define (pick-pocket! g p)
      (let* ((id (person-id p)) (name (person-name id)) (b (person-body p)))
        (cond
          ((or (notices? g p) (not (succeeds? g (pick-chance g id))))
           (change-liking! g id theft-offense)
           (face-player! g p)
           (say! g (string-append name " catches you with a hand in their pocket!")))
          (else
           (let ((loot (collect-loot! g (creature-empty! b) id)))
             (cond
               ((null? loot) (say! g (string-append name " has nothing in their pockets.")))
               (else
                (say! g (string-append "You steal " (join-strings loot) " from " name "."))
                (exercise-and-tell! g 'sneak 10)
                (commit-theft! g id))))))))))
