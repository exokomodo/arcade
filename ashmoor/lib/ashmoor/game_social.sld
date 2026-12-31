;; Winning people over for (ashmoor game): how each person likes the player, persuasion,
;; whether a merchant takes an offer, and paid trainers.
(define-library (ashmoor game_social)
  (export game-disposition game-liking game-favor change-liking! persuade-approaches persuade-chance persuade!
          haggle-chance merchant-agrees! lesson-hours lesson-price train! social-topics
          carrier-settlement travel-price travel-hours
          game-standing change-standing! guild-quest-deed refuses-service? shops-shut? guild-admits? feelings game-quarter mutter! hush! succeeds?)
  (import (scheme base) (scheme cxr) (scheme inexact) (ashmoor attitudes) (ashmoor character) (ashmoor creature) (ashmoor dialogue) (ashmoor factions)
          (ashmoor people) (only (ashmoor moor) settlement-at) (only (komodo world) entity-x entity-y entity-prop) (ashmoor rng) (ashmoor game_crypt) (ashmoor game_law) (ashmoor game_routine) (ashmoor game_state))
  (begin
    ;; What persuasion, bad offers, and attacks have added to a person's disposition, -100 to 100.
    (define (game-liking g npc)
      (let ((p (assq npc (%likings g)))) (if p (cdr p) 0)))

    (define (change-liking! g npc delta)
      (%likings-set! g (cons (cons npc (clamp (+ (game-liking g npc) delta) -100 100))
                             (filter (lambda (p) (not (eq? (car p) npc))) (%likings g)))))

    ;; What a species makes of the player's deeds, -100 to 100, wherever its people live.
    (define (game-standing g species)
      (let ((p (assq species (%standings g)))) (if p (cdr p) 0)))

    (define (change-standing! g species delta)
      (let* ((before (game-standing g species)) (after (clamp (+ before delta) -100 100)))
        (unless (= before after)
          (%standings-set! g (cons (cons species after)
                                   (filter (lambda (p) (not (eq? (car p) species))) (%standings g))))
          (say! g (string-append (race-name (find-race species)) " folk think "
                                 (if (> after before) "better" "less") " of you.")))))

    ;; What finishing a guild's quest earns with the species of whoever hears the report.
    (define guild-quest-deed 10)

    (define (player-species g) (race-id (character-race (game-character g))))

    ;; What someone makes of the player's species, and their own species of the player.
    (define (species-view g npc)
      (+ (person-attitude npc (player-species g))
         (floor-quotient (game-standing g (person-species npc)) 2)))

    ;; What a person adds to their faction's view of the player: how they felt at first, their
    ;; view of the player's species, their people's of the player, and liking.
    (define (game-favor g npc)
      (+ (person-disposition npc) -50 (species-view g npc) (game-liking g npc)))

    ;; Whether someone will not trade with the player or teach them. Being liked can win them
    ;; over; being disliked only costs more. Nor will a guild that has put the player out.
    (define (refuses-service? g npc)
      (or (memq (guild-relation g npc) '(suspended expelled rival))
          (<= (+ (species-view g npc) (max 0 (game-liking g npc))) refuses-at)))

    ;; How the player stands to someone in their guild; see rank-relation.
    (define (guild-relation g npc) (rank-relation (game-factions g) (person-guild npc) (person-rank npc)))

    ;; Nobody trades or teaches at night, when doors are locked too.
    (define (shops-shut? g) (not (day-hour? (game-hours g))))

    ;; Whether a member of a guild would swear the player in.
    (define (guild-admits? g npc fid)
      (>= (game-disposition g npc) (guild-asks fid (player-species g))))

    ;; How someone feels about the player, for (ashmoor dialogue).
    ;; They have heard of a bounty in the settlement they live in.
    (define (feelings g npc)
      (list (game-disposition g npc) (game-bounty g (home-settlement npc)) (player-species g) (guild-relation g npc)))

    ;; The name of the quarter the player is in, or #f.
    (define (game-quarter g)
      (let ((q (and (not (in-dungeon? g)) (quarter-at (car (game-location g)) (game-px g) (game-py g)))))
        (and q (quarter-name q))))

    ;; Muttering

    (define mutter-gap 20.0) ; seconds between one person and the next
    (define mutter-range 4) ; tiles

    ;; Starts over: nobody has been overheard yet.
    (define (hush! g)
      (%muttered-set! g '())
      (%mutter-wait-set! g mutter-gap))

    ;; Now and then someone calm and near says aloud what they think of the neighbors, once each.
    (define (mutter! g dt)
      (%mutter-wait-set! g (- (%mutter-wait g) dt))
      (when (<= (%mutter-wait g) 0)
        (let ((ps (filter (lambda (p)
                            (let ((dx (- (creature-x (person-body p)) (game-px g)))
                                  (dy (- (creature-y (person-body p)) (game-py g))))
                              (and (person-alive? p) (not (person-hostile? p)) (not (person-asleep? g p))
                                   (not (memq (person-id p) (%muttered g)))
                                   (<= (+ (* dx dx) (* dy dy)) (* mutter-range mutter-range)))))
                          (near-people g mutter-range))))
          (when (pair? ps)
            (let ((id (person-id (car ps))))
              (%muttered-set! g (cons id (%muttered g)))
              (%mutter-wait-set! g mutter-gap)
              (say! g (string-append (person-name id) " mutters, \"" (shared-line id 'mutter (feelings g id)) "\"")))))))

    ;; 0 to 100: their faction's view of the player, Personality, and favor.
    (define (game-disposition g npc)
      (faction-disposition (game-factions g) (game-character g) (npc-faction npc)
                           (game-favor g npc)))

    (define (succeeds? g chance)
      (<= (rng-int! (%rng g) 1 100) chance))

    ;; Persuasion

    ;; (id title chance-bonus gold liking-if-it-works liking-if-not)
    (define persuade-approaches
      '((admire "[Admire]" 0 0 5 -5)
        (taunt "[Taunt]" 0 0 -10 0)
        (bribe-10 "[Bribe 10 marks]" 10 10 8 -5)
        (bribe-100 "[Bribe 100 marks]" 40 100 25 -5)))

    ;; Percent. The more someone has already been charmed, the harder it gets.
    (define (persuade-chance g npc approach)
      (let ((c (game-character g)))
        (clamp (- (+ 30
                     (quotient (character-attribute c 'personality) 2)
                     (quotient (character-skill c 'mercantile) 2)
                     (list-ref (assq approach persuade-approaches) 2))
                  (if (eq? approach 'taunt) 0 (game-liking g npc)))
               0 100)))

    ;; Returns the person's reply. A bribe that is turned down is not paid.
    (define (persuade! g npc approach)
      (let* ((row (assq approach persuade-approaches))
             (gold (list-ref row 3))
             (c (game-character g)))
        (if (< (character-gold c) gold)
            (string-append "You do not have " (number->string gold) " marks to offer.")
            (let ((worked? (succeeds? g (persuade-chance g npc approach))))
              (change-liking! g npc (list-ref row (if worked? 4 5)))
              (when worked?
                (character-gold-set! c (- (character-gold c) gold))
                (exercise-and-tell! g 'mercantile 2))
              (case approach
                ((admire)
                 (if worked?
                     "Well now. You have a kind tongue, and I am not too proud to enjoy it."
                     "Save the honey for your bread. I know flattery when it drips on me."))
                ((taunt)
                 (if worked?
                     "How dare you! I will remember that, and so will my prices."
                     "Is that the best you have? The ash insults me better every morning."))
                (else
                 (if worked?
                     "A gift? I never saw a thing, and I never forget a friend."
                     "Put your purse away. You cannot buy me, and you should not have tried.")))))))

    ;; Haggling

    ;; Percent chance to take an offer in place of the asking price. Nobody sells for
    ;; less than a thing is worth or pays more, so trading in circles never profits.
    (define (haggle-chance g npc buying? worth asking offer)
      (cond ((if buying? (>= offer asking) (<= offer asking)) 100)
            ((if buying? (< offer worth) (> offer worth)) 0)
            (else
             (let ((gap (* 100 (/ (abs (- asking offer)) (max asking offer)))))
               (clamp (exact (round (- (+ (character-skill (game-character g) 'mercantile)
                                          (game-disposition g npc))
                                       (* 4 gap))))
                      0 100)))))

    ;; Puts an offer to a merchant, who thinks less of the player for a bad one.
    (define (merchant-agrees! g npc buying? worth asking offer)
      (let ((chance (haggle-chance g npc buying? worth asking offer)))
        (cond ((= offer asking))
              ((or (= chance 100) (succeeds? g chance))
               (exercise-and-tell! g 'mercantile 4)
               #t)
              (else
               (change-liking! g npc -3)
               (say! g (string-append (npc-title npc) " refuses " (number->string offer) " marks."))
               #f))))

    ;; Trainers

    (define lesson-hours 2)

    (define (lesson-price g npc skill)
      (merchant-buy-price (* 4 (character-skill (game-character g) skill))
                          (game-character g) (game-factions g) (npc-faction npc)
                          (game-favor g npc)))

    ;; Raises a skill by one for gold and time. Returns the trainer's reply.
    (define (train! g npc skill)
      (let* ((c (game-character g))
             (price (lesson-price g npc skill)))
        (cond
          ((>= (character-skill c skill) (cdr (assq skill (person-lessons npc))))
           (string-append "You know as much of " (title-words skill)
                          " as I do. I have nothing left to teach you."))
          ((< (character-gold c) price)
           (string-append "A lesson in " (title-words skill) " costs "
                          (number->string price) " marks. Come back when you have them."))
          (else
           (character-gold-set! c (- (character-gold c) price))
           (%hours-set! g (+ (game-hours g) lesson-hours))
           (exercise-and-tell! g skill (skill-needed c skill))
           (string-append "Two hours of drills, and it sticks. Your " (title-words skill)
                          " is now " (number->string (character-skill c skill)) ".")))))

    ;; Travel

    ;; Someone with the travel service takes the player to any other settlement where someone else has it.
    (define tiles-per-hour 150)
    (define tiles-per-mark 20) ; before bargaining

    ;; The entity of the settlement someone lives in, or #f.
    (define (carrier-settlement npc)
      (let ((home (person-home npc)))
        (and (equal? (car home) '(cinderfell . 0)) (settlement-at (cadr home) (caddr home)))))

    ;; Those with the travel service in other settlements, one in each.
    (define (destinations npc)
      (let loop ((ids (people-ids)) (seen (list (carrier-settlement npc))) (acc '()))
        (if (null? ids)
            (reverse acc)
            (let ((town (and (memq 'travel (person-services (car ids))) (carrier-settlement (car ids)))))
              (if (and town (not (memq town seen)))
                  (loop (cdr ids) (cons town seen) (cons (car ids) acc))
                  (loop (cdr ids) seen acc))))))

    (define (trip-tiles npc to)
      (let ((from (person-home npc)) (town (carrier-settlement to)))
        (sqrt (+ (square (- (entity-x town) (cadr from))) (square (- (entity-y town) (caddr from)))))))

    (define (travel-hours npc to) (exact (ceiling (/ (trip-tiles npc to) tiles-per-hour))))

    (define (travel-price g npc to)
      (merchant-buy-price (max 1 (exact (round (/ (trip-tiles npc to) tiles-per-mark))))
                          (game-character g) (game-factions g) (npc-faction npc) (game-favor g npc)))

    ;; Dialogue rows for all of the above, as (id . title).
    (define (social-topics g npc)
      (append
        (map (lambda (row) (cons (list 'persuade (car row)) (cadr row))) persuade-approaches)
        (map (lambda (lesson)
               (cons (list 'train (car lesson))
                     (string-append "[Train " (title-words (car lesson)) ": "
                                    (cond
                                      ((refuses-service? g npc) "refused]")
                                      ((shops-shut? g) "closed]")
                                      (else
                                        (string-append (number->string (lesson-price g npc (car lesson)))
                                                       " marks, " (number->string lesson-hours) "h]"))))))
             (person-lessons npc))
        (if (memq 'travel (person-services npc))
            (map (lambda (to)
                   (cons (list 'travel to)
                         (string-append "[Travel to " (entity-prop (carrier-settlement to) 'name) ": "
                                        (cond
                                           ((refuses-service? g npc) "refused]")
                                           ((shops-shut? g) "closed]")
                                           (else (string-append (number->string (travel-price g npc to)) " marks, "
                                                           (number->string (travel-hours npc to)) "h]"))))))
                 (destinations npc))
            '())))))
