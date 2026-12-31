;; Guards for (ashmoor game): their beat, how they come for a player with a bounty, and what the
;; player can do about it once they arrive.
(define-library (ashmoor game_guard)
  (export update-guards! arrest-choices arrest-title arrest-text arrest-key! jail-days)
  (import (scheme base) (scheme inexact) (ashmoor character) (ashmoor creature) (ashmoor people) (ashmoor rng) (ashmoor world)
          (ashmoor game_body) (ashmoor game_crypt) (ashmoor game_law) (ashmoor game_state) (ashmoor game_theft)
          (ashmoor game_trade)
          (only (komodo world) entity-x entity-y entity-prop))
  (begin
    (define beat-speed 1.0)  ; tiles per second
    (define chase-speed 3.2) ; a little faster than most people walk, slower than they sprint
    (define arrest-reach 1.4) ; tiles
    (define right-angle (* 2 (atan 1)))

    (define (guards g radius)
      (filter (lambda (p) (and (person-guard? (person-id p)) (person-alive? p))) (near-people g radius)))

    (define (gap g p)
      (let ((b (person-body p)))
        (sqrt (+ (square (- (creature-x b) (game-px g))) (square (- (creature-y b) (game-py g)))))))

    ;; Moves every guard within radius of the player who has nobody to fight. One who sees a
    ;; player with a bounty comes to arrest them, or joins the fight if they are resisting.
    (define (update-guards! g radius dt)
      (let* ((all (guards g radius))
             (fight? (pair? (filter person-hostile? all)))
             (coming #f))
        (for-each
          (lambda (p)
            (let ((b (person-body p)) (s (home-settlement (person-id p))))
              (cond
                ((or (not (eq? (game-state g) 'explore)) (person-hostile? p) (creature-staggered? b) (creature-down? b)))
                ((and s (> (game-bounty g s) 0) (eyewitness? g p))
                 (face-player! g p)
                 (set! coming (person-id p))
                 (cond
                   (fight? (creature-wake! b) (say! g (string-append (creature-name b) " joins the fight!")))
                   ((and (<= (gap g p) arrest-reach) (< (game-vault-z g) 0.5)) (arrest! g p))
                   (else (unless (eq? (%chaser g) (person-id p))
                           (say! g (string-append (creature-name b) " shouts, \"You there! Stand still!\"")))
                         (when (> (gap g p) 1)
                           (advance! g b (person-angle p) (min (- (gap g p) 1) (* chase-speed (pace-mult g b) dt)))))))
                (s (walk-beat! g p s (* beat-speed (pace-mult g b) dt))))))
          all)
        (%chaser-set! g coming)))

    (define (advance! g b angle step)
      (creature-walk! b (game-world g) (* step (cos angle)) (* step (sin angle))))

    ;; Straight on until something is in the way or the settlement ends, then to one side, or
    ;; back if both are shut.
    (define (walk-beat! g p s step)
      (let* ((b (person-body p)) (x (creature-x b)) (y (creature-y b))
             (ahead (* right-angle (round (/ (person-angle p) right-angle))))
             (side (if (even? (exact (+ (floor x) (floor y)))) right-angle (- right-angle)))
             (free? (lambda (angle reach)
                      (let ((tx (+ x (* reach (cos angle)))) (ty (+ y (* reach (sin angle)))))
                        (and (not (solid? (game-world g) tx ty))
                             (> (+ (square (- tx (game-px g))) (square (- ty (game-py g)))) 0.36)
                             (or (< (from-middle s tx ty) (entity-prop s 'radius))
                                 (< (from-middle s tx ty) (from-middle s x y))))))))
        (person-face! p ahead)
        (unless (and (free? ahead 0.6) (advance! g b ahead step))
          (person-face! p (cond ((free? (+ ahead side) 1) (+ ahead side))
                                ((free? (- ahead side) 1) (- ahead side))
                                (else (+ ahead (* 2 right-angle))))))))

    (define (from-middle s x y)
      (sqrt (+ (square (- x (entity-x s))) (square (- y (entity-y s))))))

    ;; Arrest. The clock stops, as in a conversation, with the guard as who the player deals with.

    (define arrest-choices '(pay serve resist))

    (define (arrest! g p)
      (%dialogue-npc-set! g (person-id p))
      (%dialogue-index-set! g 0)
      (%dialogue-text-set! g (string-append (person-name (person-id p)) " says, \"There is a price on you in "
                                            (entity-prop (law g) 'name) ". Settle it now, one way or another.\""))
      (set-state! g 'arrest))

    (define (law g) (home-settlement (game-dialogue-npc g)))
    (define (owed g) (game-bounty g (law g)))
    (define arrest-text game-dialogue-text)

    ;; A day for each hundred marks, or part of it.
    (define (jail-days marks) (max 1 (quotient (+ marks 99) 100)))

    (define (count n what)
      (string-append (number->string n) " " what (if (= n 1) "" "s")))

    (define (arrest-title g choice)
      (case choice
        ((pay) (string-append "Pay " (count (owed g) "mark") " (you have " (number->string (character-gold (game-character g))) ")"))
        ((serve) (string-append "Serve " (count (jail-days (owed g)) "day") ", grow rusty, and give back what you stole"))
        (else "Resist arrest")))

    ;; It opens unasked, so SPACE and E, which the player may be pressing already, choose nothing.
    (define (arrest-key! g key)
      (let ((n (length arrest-choices)))
        (case key
          ((up w) (%dialogue-index-set! g (cycle (game-dialogue-index g) -1 n)))
          ((down s) (%dialogue-index-set! g (cycle (game-dialogue-index g) 1 n)))
          ((return)
           (case (list-ref arrest-choices (game-dialogue-index g))
             ((pay) (pay! g))
             ((serve) (serve! g))
             (else (resist! g)))))))

    (define (pay! g)
      (let ((c (game-character g)) (marks (owed g)))
        (cond
          ((< (character-gold c) marks)
           (%dialogue-text-set! g (string-append "\"You do not have " (count marks "mark") ". Do not waste my time.\"")))
          (else
           (character-gold-set! c (- (character-gold c) marks))
           (clear-bounty! g (law g))
           (say! g (string-append "You pay " (count marks "mark") ". Your bounty in " (entity-prop (law g) 'name) " is settled."))
           (set-state! g 'explore)))))

    ;; The days cost a point of skill each, from skills at random.
    (define (serve! g)
      (let* ((c (game-character g)) (marks (owed g)) (days (jail-days marks)) (town (entity-prop (law g) 'name))
             (taken? (confiscate-stolen! g))
             (lost (let loop ((n days) (lost '()))
                     (let ((able (filter (lambda (s) (forgettable? c s)) skills)))
                       (if (or (= n 0) (null? able))
                           (filter (lambda (s) (memq s lost)) skills)
                           (let ((s (rng-pick! (%rng g) able)))
                             (forget! c s)
                             (loop (- n 1) (cons s lost))))))))
        (%hours-set! g (+ (game-hours g) (* 24 days)))
        (restore-all! c)
        (clear-bounty! g (law g))
        (set-state! g 'explore)
        (add-journal! g
          (string-append "I served " (count days "day") " in " town " for a bounty of " (count marks "mark") "."
                         (if (null? lost)
                             ""
                             (string-append " I am out of practice: "
                                            (join-strings (map (lambda (s) (string-append (title-words s) " is now " (number->string (character-skill c s))))
                                                               lost))
                                            "."))
                         (if taken? " They took back what I had stolen." "")))
        (say! g (string-append "You serve " (count days "day") " in " town
                               (if taken? ", and lose what you stole." ".")))))

    (define (resist! g)
      (let ((b (person-body (game-person g (game-dialogue-npc g)))))
        (creature-wake! b)
        (say! g (string-append (creature-name b) " draws on you!"))
        (set-state! g 'explore)))))
