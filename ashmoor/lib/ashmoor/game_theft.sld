;; Crime for (ashmoor game): who notices the player, what belongs to whom, being seen to steal,
;; and picking pockets. Eyewitnesses to these and to violence add to a bounty; see (ashmoor game_law).
(define-library (ashmoor game_theft)
  (export game-seen? creeping? owner-now container-owner commit-theft! pick-chance pick-pocket!
          eyewitness? face-player! calm-again! commit-violence! trespass! check-trespass!)
  (import (scheme base) (scheme inexact) (ashmoor raycast) (ashmoor character) (ashmoor creature) (ashmoor factions)
          (ashmoor people) (ashmoor place) (ashmoor dungeon_interact)
          (only (komodo world) entity-prop)
          (ashmoor game_crypt) (ashmoor game_law) (ashmoor game_routine) (ashmoor game_state) (ashmoor game_body) (ashmoor game_social) (ashmoor game_trade) (ashmoor game_guild))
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

    (define (facing? p x y)
      (let ((b (person-body p)))
        (> (+ (* (cos (person-angle p)) (- x (creature-x b)))
              (* (sin (person-angle p)) (- y (creature-y b))))
           0)))
    (define (facing-player? g p) (facing? p (game-px g) (game-py g)))

    ;; Whether someone notices the player now. Footsteps give away what goes on behind them,
    ;; unless the player sneaks and their ears are no better than most. Sleepers notice nothing.
    (define (notices? g p)
      (let ((id (person-id p)))
        (and (within? g (person-body p) (game-notice-range g id))
             (not (person-asleep? g p))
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

    ;; Whose chest or barrel this is: that of whoever owns the building. A guild's
    ;; members share its supplies, so to them it is nobody's.
    (define (container-owner g le)
      (and (not (eq? (lock-kind (lock-entry-lock le)) 'door))
           (not (shares-supplies? g))
           (owner-now g (place-owner (find-place (car (game-location g)))))))

    ;; Crimes

    ;; Whether someone alive sees the player for who they are. Unlike notices?, ears do not count.
    (define (eyewitness? g p)
      (and (within? g (person-body p) (witness-range g (person-id p))) (facing-player? g p) (not (person-asleep? g p))))

    ;; Adds to the bounty here if there is an eyewitness, who must see the victim too if there
    ;; is one. deed follows "sees you". #t if there was.
    (define (commit-crime! g crime deed . victim)
      (define (sees-victim? p)
        (or (null? victim)
            (eq? p (car victim))
            (let ((from (person-body p)) (to (person-body (car victim))))
              (and (facing? p (creature-x to) (creature-y to))
                   (line-of-sight? (game-world g) (creature-x from) (creature-y from) (creature-x to) (creature-y to))))))
      (let ((town (settlement-here g))
            (seen-by (if (or (null? victim) (equal? (person-location (car victim)) (game-location g)))
                         (filter (lambda (p) (and (eyewitness? g p) (sees-victim? p))) (near-people g (* 1.25 sight-limit)))
                         '())))
        (and town (pair? seen-by)
             (begin
               (add-bounty! g town (crime-fine crime))
               (say! g (string-append (person-name (person-id (car seen-by))) " sees you " deed "!"))
               (say! g (string-append "Your bounty in " (entity-prop town 'name) " rises by "
                                      (number->string (crime-fine crime)) " marks, to "
                                      (number->string (game-bounty g town)) "."))
               #t))))

    ;; Violence. An assault counts once for as long as its victim stays angry, from the first
    ;; blow that anyone sees.
    (define (calm-again! g p) (%assaulted-set! g (filter (lambda (id) (not (eq? id (person-id p)))) (%assaulted g))))

    ;; Call after the player strikes, or strikes at, a person.
    (define (commit-violence! g p)
      (let ((id (person-id p)))
        (cond ((not (person-alive? p))
               (when (commit-crime! g 'murder (string-append "kill " (person-name id)) p)
                 (offend-guild! g (person-guild id))))
              ((memq id (%assaulted g)) #f)
              ((commit-crime! g 'assault (string-append "attack " (person-name id)) p)
               (%assaulted-set! g (cons id (%assaulted g)))
               (offend-guild! g (person-guild id))))))

    ;; Trespass: forcing the door of someone's house, or being in it when the door should be locked,
    ;; or anywhere in a guild's hall that takes a higher rank.
    (define trespass-interval 12) ; hours before the same house can count again

    (define (trespass! g place)
      (let ((last (%trespassed g)))
        (when (and (owner-now g (place-owner place))
                   (not (and last (eq? (car last) (place-id place)) (< (- (game-hours g) (cdr last)) trespass-interval)))
                   (commit-crime! g 'trespass "trespass"))
          (%trespassed-set! g (cons (place-id place) (game-hours g)))
          (when (memq (place-owner place) faction-ids) (offend-guild! g (place-owner place) 'slight)))))

    (define (check-trespass! g)
      (let ((place (find-place (car (game-location g)))))
        (when (any? (lambda (w)
                      (let ((hours (car (passage-lock w))))
                        (if (integer? hours)
                            (and (equal? (entrance-location (passage-inner w)) (game-location g)) (barred? g hours))
                            (shut-at? hours (game-hours g)))))
                    (filter passage-lock (place-passages place)))
          (trespass! g place))))

    ;; Call once something of an owner's is in the player's hands. If anyone saw or heard, the owner knows.
    (define (commit-theft! g owner)
      (let* ((heard-by (witnesses g)) (seen? (commit-crime! g 'theft "steal")))
        (unless (or seen? (pair? heard-by)) (note-deed! g 'steal #t))
        (when (or seen? (pair? heard-by))
          (if (memq owner faction-ids)
              (adjust-rep! (game-factions g) owner theft-offense)
              (change-liking! g owner theft-offense))
          (offend-guild! g (if (memq owner faction-ids) owner (person-guild owner)))
          (unless seen? (say! g (string-append (person-name (person-id (car heard-by))) " hears you steal!"))))))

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
           (say! g (string-append name " catches you with a hand in their pocket!"))
           (commit-crime! g 'theft "steal")
           (offend-guild! g (person-guild id)))
          (else
           (let ((loot (collect-loot! g (creature-empty! b) id)))
             (cond
               ((null? loot) (say! g (string-append name " has nothing in their pockets.")))
               (else
                (say! g (string-append "You steal " (join-strings loot) " from " name "."))
                (exercise-and-tell! g 'sneak 10)
                (commit-theft! g id))))))))))
