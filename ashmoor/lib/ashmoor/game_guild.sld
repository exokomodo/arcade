;; What being in a guild comes to for (ashmoor game): its halls and who may go where in them, beds,
;; supply chests and private ones, the guild's stores, duties and errands, bounties that go missing, and what
;; crimes against it cost.
;; The rules of rank, standing, and duties are in (ashmoor factions), and staff in (ashmoor people).
(define-library (ashmoor game_guild)
  (export hall-guild hall-rank barred? shares-supplies? bed-rank chest-rank note-supplies! restock!
          offend-guild! note-deed! guild-topics guild-reply! stores-reply guild-stock duty-objective
          open-chest! chest-rows chest-key! chest-tab-next)
  (import (scheme base) (scheme cxr) (only (komodo world) entity-id entity-prop) (only (ashmoor moor) moor-entities)
          (ashmoor character) (ashmoor alchemy) (ashmoor creature) (ashmoor factions) (ashmoor items) (ashmoor people)
          (ashmoor place) (ashmoor weapons) (ashmoor dungeon_interact)
          (ashmoor game_crypt) (ashmoor game_law) (ashmoor game_social) (ashmoor game_state) (ashmoor game_trade))
  (begin
    ;; Halls. Any building that a guild owns is one.

    (define (hall-guild g)
      (let ((owner (place-owner (find-place (car (game-location g))))))
        (and (memq owner faction-ids) owner)))

    ;; What the player's rank is worth where they are.
    (define (hall-rank g)
      (let ((guild (hall-guild g))) (if guild (welcome-rank (game-factions g) guild) 0)))

    ;; Whether a lock's hours are a rank that the player lacks here.
    (define (barred? g hours)
      (and (integer? hours) (hall-guild g) (< (hall-rank g) hours)))

    ;; What opens at which rank; rank-privileges in (ashmoor factions) says so to the player.
    (define supply-rank 1)
    (define bed-rank 2)
    (define chest-rank 3)

    (define (shares-supplies? g) (>= (hall-rank g) supply-rank))

    ;; A hall's chests fill up again, and its doors are locked again, this long after they were opened.
    (define restock-hours 72)

    (define (supply-key g le) (list (game-location g) (cell (lock-entry-x le)) (cell (lock-entry-y le))))
    (define (cell v) (exact (floor v)))

    (define (note-supplies! g le)
      (when (hall-guild g)
        (%supplies-set! g (cons (cons (supply-key g le) (game-hours g)) (%supplies g)))))

    ;; Call on coming into a level.
    (define (restock! g)
      (when (hall-guild g)
        (for-each (lambda (le)
                    (let ((opened (assoc (supply-key g le) (%supplies g))))
                      (when (and opened (>= (- (game-hours g) (cdr opened)) restock-hours))
                        (restore-closed! (lock-entry-lock le))
                        (%supplies-set! g (filter (lambda (s) (not (equal? (car s) (car opened)))) (%supplies g))))))
                  (game-locks g))))

    ;; Crimes

    ;; Call for a crime that the guild, or #f for none, has learned of. A slight one suspends but never expels.
    (define (offend-guild! g guild . slight?)
      (let ((fst (game-factions g)))
        (when (and guild (not (and (pair? slight?) (not (eq? (faction-standing fst guild) 'good)))))
          (let ((standing (punish-member! fst guild)))
            (when standing
              (let ((news (string-append (if (eq? standing 'expelled) "You are expelled from " "You are suspended from ")
                                         (faction-name (find-faction guild)) ".")))
                (say! g news)
                (add-journal! g (string-append news
                                               (if (> (amends-left fst guild) 0)
                                                   " One of its senior members might take amends."
                                                   " I have run out of ways to say sorry.")))))))))

    ;; Duties

    ;; Call after the player slays a creature or comes to a level; see count-duties!.
    (define (note-deed! g kind target)
      (let ((fst (game-factions g)))
        (for-each (lambda (d)
                    (say! g (string-append (duty-title d) ": "
                                           (if (eq? (duty-state fst d (game-hours g)) 'done)
                                               "done. Report to the guild."
                                               (string-append (number->string (duty-progress fst d)) " of "
                                                              (number->string (duty-count d)) ".")))))
                  (count-duties! fst kind target))))

    (define (duty-goods d)
      (string-append (number->string (duty-count d)) " " (thing-name (duty-target d))))

    ;; What an active duty still wants, for the journal; "" otherwise.
    (define (duty-objective g d)
      (let ((fst (game-factions g)))
        (case (duty-state fst d (game-hours g))
          ((done) (string-append "Report to " (faction-name (find-faction (duty-guild d)))))
          ((active)
           (case (duty-kind d)
             ((slay) (string-append "Slay: " (cadr (assq (duty-target d) creature-kinds)) " ("
                                    (number->string (duty-progress fst d)) "/" (number->string (duty-count d)) ")"))
             ((bring) (string-append "Bring: " (duty-goods d) " (have " (number->string (carried-count g (duty-target d))) ")"))
             ((visit) (string-append "Seek: " (level-name (duty-target d))))
             ((steal) (string-append "Steal unnoticed (" (number->string (duty-progress fst d)) "/" (number->string (duty-count d)) ")"))
             ((kill) (string-append "Kill: " (if (gone? g (duty-target d)) "nobody now" (person-name (duty-target d)))))
             (else (string-append "Deliver to the hall in " (place-name (find-place (duty-target d)))))))
          (else ""))))

    ;; Whether someone is dead, or no longer in the world.
    (define (gone? g id) (let ((p (game-person g id))) (not (and p (person-alive? p)))))

    ;; When the one who asks is gone, anyone in the guild can ask in their place.
    (define (gives? g npc d) (or (eq? (duty-giver d) npc) (gone? g (duty-giver d))))

    ;; Whoever is in the settlement can take what is delivered there, or anyone at all once nobody is left there.
    (define (receives? g npc d)
      (define (there? id) (eq? (place-id (person-settlement id)) (duty-target d)))
      (and (eq? (duty-kind d) 'deliver)
           (or (there? npc)
               (null? (filter (lambda (p) (and (person-alive? p) (eq? (person-guild (person-id p)) (duty-guild d)) (there? (person-id p))))
                              (game-everyone g))))))

    ;; What the player and someone in the duty's guild can do about it now, as (id . title), or #f.
    (define (duty-row g npc d)
      ;; However they came to die, and whenever.
      (when (and (eq? (duty-kind d) 'kill) (eq? (duty-state (game-factions g) d (game-hours g)) 'active) (gone? g (duty-target d)))
        (count-duties! (game-factions g) 'kill (duty-target d)))
      (let* ((fst (game-factions g)) (state (duty-state fst d (game-hours g))))
        (cond
          ((and (eq? state 'open) (>= (active-rank fst (duty-guild d)) (duty-rank d)) (gives? g npc d))
           (cons (list 'duty-take (duty-id d)) (string-append (if (duty-errand? d) "[Quest] " "[Duty] ") (duty-title d))))
          ((eq? state 'done)
           (cons (list 'duty-report (duty-id d)) (string-append "[Report] " (duty-title d))))
          ((and (eq? state 'active) (receives? g npc d))
           (cons (list 'duty-deliver (duty-id d)) (string-append "[Deliver] " (duty-title d))))
          ((and (eq? state 'active) (eq? (duty-kind d) 'bring) (>= (carried-count g (duty-target d)) (duty-count d)))
           (cons (list 'duty-report (duty-id d)) (string-append "[Hand Over] " (duty-goods d))))
          (else #f))))

    ;; Stores

    ;; (rank thing count), by guild. The things made for members come with rank.
    (define stock
      (let ((common (list (list 1 'mending 1) (list 2 (find-arrow 'iron-arrow) arrow-bundle)
                          (list 4 (find-arrow 'black-glass-arrow) arrow-bundle)))
            (made (lambda (low high) (list (list 3 (find-weapon low) 1) (list 5 (find-weapon high) 1)))))
        (list (cons 'hearth-keepers (append common (made 'cairn-maul 'archons-coal)))
              (cons 'graft-guild (append common (made 'bedside-manner 'second-opinion)))
              (cons 'deep-watchers (append common (made 'plumb-line 'deep-sounding)))
              (cons 'iron-oath (append common (made 'oath-sergeant 'last-word-but-one)))
              (cons 'glass-college (append common (made 'marking-pen 'final-draft)))
              (cons 'quiet-hands (append common (made 'borrowed-knife 'empty-hand)))
              (cons 'salt-company (append common (made 'tally-stick 'bottom-line)))
              (cons 'last-courtesy (append common (made 'house-key 'parting-gift))))))

    ;; What a guild sells to someone of a rank, as (index thing count).
    (define (guild-stock guild rank)
      (let loop ((rows (cdr (assq guild stock))) (i 0))
        (cond ((null? rows) '())
              ((>= rank (car (car rows))) (cons (cons i (cdr (car rows))) (loop (cdr rows) (+ i 1))))
              (else (loop (cdr rows) (+ i 1))))))

    (define (stock-price g npc thing count)
      (buying-price g npc (* count (if (eq? thing 'mending) mending-value (thing-value thing)))))

    (define (buy-stock! g npc i)
      (let* ((guild (person-guild npc)) (row (assv i (guild-stock guild (welcome-rank (game-factions g) guild)))))
        (if (not row)
            "That is not for you. Not yet."
            (let* ((thing (cadr row)) (count (caddr row)) (price (stock-price g npc thing count)) (c (game-character g)))
              (cond ((< (character-gold c) price)
                     (string-append "That is " (number->string price) " marks, even for you."))
                    (else
                     (character-gold-set! c (- (character-gold c) price))
                     (game-carry! g thing count)
                     (exercise-and-tell! g 'mercantile 8)
                     (string-append (stack-name thing count) ", for " (number->string price)
                                    " marks. Sign here. No, there.")))))))

    (define (stores-reply g npc)
      (let ((rank (welcome-rank (game-factions g) (person-guild npc))))
        (cond ((= rank 0) "The stores are for members in good standing. It is written on the door, in the small letters.")
              ((< rank (active-rank (game-factions g) (person-guild npc)))
               (string-append "You stand higher with the " (faction-short-name (find-faction (rival-of (person-guild npc))))
                              " than with us. Here is what we sell to newcomers."))
              ((< rank 5) "Take what your rank allows, and sign for it. There is better at the back, for those who rise.")
              (else "All of it is open to you. I only ask that you let me carry it."))))

    ;; Conversation

    (define amends-rank 3) ; of whoever can take them

    ;; For half of what is owed, those who buy stolen goods lose the clerk's page.
    (define (bounty-fee marks) (quotient (+ marks 1) 2))
    (define (bounty-topics g)
      (map (lambda (s)
             (cons (list 'clear-bounty (entity-id s))
                   (string-append "[Lose Bounty in " (entity-prop s 'name) ": " (number->string (bounty-fee (game-bounty g s))) " marks]")))
           (owing-settlements g)))
    (define (owing-settlements g) (filter (lambda (s) (> (game-bounty g s) 0)) (moor-entities 'settlement)))
    (define (lose-bounty! g id)
      (let* ((s (car (filter (lambda (s) (eqv? id (entity-id s))) (moor-entities 'settlement))))
             (owed (game-bounty g s)) (fee (bounty-fee owed)) (c (game-character g)))
        (cond ((= owed 0) "Nobody there has a word against you. We checked, and then we checked their pockets.")
              ((< (character-gold c) fee)
               (string-append "The clerk wants " (number->string fee) " marks. He is dishonest, but he is not cheap."))
              (else
               (character-gold-set! c (- (character-gold c) fee))
               (clear-bounty! g s)
               (add-journal! g (string-append "The Quiet Hands made my bounty in " (entity-prop s 'name) " go missing, for " (number->string fee) " marks."))
               (string-append "There was a page about you in " (entity-prop s 'name) ", and now there is a page about a goat. Mind how you go.")))))

    ;; Rows for someone in a guild, as (id . title).
    (define (guild-topics g npc)
      (let ((guild (person-guild npc)) (fst (game-factions g)))
        (define (keep xs) (filter (lambda (x) x) xs))
        (define closed? (or (refuses-service? g npc) (shops-shut? g)))
        (cond
          ((not guild) '())
          ((eq? (faction-standing fst guild) 'good)
           (if (= (active-rank fst guild) 0)
               '()
               (append
                 (keep (map (lambda (d) (and (eq? (duty-guild d) guild) (duty-row g npc d))) duties))
                 (if (memq 'guild-stores (person-services npc))
                     (map (lambda (row)
                            (cons (list 'stock (car row))
                                  (string-append "[Buy] " (stack-name (cadr row) (caddr row)) " ("
                                                 (number->string (stock-price g npc (cadr row) (caddr row))) " marks)")))
                          (if closed? '() (guild-stock guild (welcome-rank fst guild))))
                     '())
                 (if (and (memq 'fence (person-services npc)) (not closed?)) (bounty-topics g) '()))))
          ((and (>= (person-rank npc) amends-rank) (> (amends-left fst guild) 0))
           (list (cons (list 'amends guild)
                       (string-append "[Make Amends: " (number->string (amends-fee fst guild)) " marks]"))))
          (else '()))))

    (define (amend! g guild)
      (let* ((fst (game-factions g)) (fee (amends-fee fst guild)) (c (game-character g)))
        (cond ((< (character-gold c) fee)
               (string-append "Amends are " (number->string fee) " marks. Sorry is not a coin."))
              ((make-amends! fst guild)
               (character-gold-set! c (- (character-gold c) fee))
               (add-journal! g (string-append "I made amends with " (faction-name (find-faction guild)) "."))
               (string-append "Paid, and written down. You stand among us again as " (faction-rank-name fst guild) ". "
                              (if (> (amends-left fst guild) 0)
                                  "We will do this once more, and not twice."
                                  "We will not do this again.")))
              (else "There is nothing you could offer that we would take."))))

    (define (title-of g guild) (faction-rank-name (game-factions g) guild))

    ;; An order from above, and a request from below.
    (define (duty-asked g npc d)
      (let ((text (duty-text d)) (guild (duty-guild d)))
        (case (rank-relation (game-factions g) guild (person-rank npc))
          ((below) (string-append "Listen, " (title-of g guild) ", for this is an order. " text))
          ((above) (string-append "If it would not trouble you, " (title-of g guild) ". " text))
          (else (string-append "Between the two of us, then. " text)))))

    (define (finish! g npc d)
      (let ((c (game-character g)) (guild (duty-guild d)))
        (cond
          ((not (finish-duty! (game-factions g) d (game-hours g))) "It does not look done to me.")
          (else
           (when (eq? (duty-kind d) 'bring)
             (do ((i 0 (+ i 1))) ((= i (duty-count d))) (remove-carried! g (duty-target d))))
           (character-gold-set! c (+ (character-gold c) (duty-gold d)))
           (add-journal! g (string-append "I did " (if (duty-errand? d) "what was asked" "a duty") " for " (faction-name (find-faction guild)) ": " (duty-title d) "."))
           (say! g (string-append (if (duty-errand? d) "Quest complete: " "Duty done: ") (duty-title d) " (+" (number->string (duty-gold d)) " marks)."))
           (when (duty-errand? d) (change-standing! g (person-species npc) guild-quest-deed))
           (string-append
             (cond ((duty-errand? d) (duty-done d))
                   ((eq? 'below (rank-relation (game-factions g) guild (person-rank npc))) "Adequate. That is praise, so keep it somewhere safe.")
                   ((eq? 'above (rank-relation (game-factions g) guild (person-rank npc))) "You did it yourself? You need not have. Thank you.")
                   (else "Good. One less thing for the two of us."))
             " Here are " (number->string (duty-gold d)) " marks."
             (if (duty-errand? d) "" " Come back in a few days, and there will be more of the same."))))))

    ;; Does what a row of guild-topics says. Returns their answer.
    (define (guild-reply! g npc id)
      (case (car id)
        ((amends) (amend! g (cadr id)))
        ((stock) (buy-stock! g npc (cadr id)))
        ((clear-bounty) (lose-bounty! g (cadr id)))
        (else
         (let ((d (find-duty (cadr id))))
           (case (car id)
             ((duty-take)
              (cond ((accept-duty! (game-factions g) d (game-hours g))
                     (add-journal! g (string-append (if (duty-errand? d) "Quest: " "Duty: ") (duty-title d) ". " (duty-text d)))
                     (duty-asked g npc d))
                    (else "There is nothing of that kind for you now.")))
             ((duty-deliver)
              (restore-duty! (game-factions g) d (+ 1 (duty-count d))) ; this one, and no other guild's
              (finish! g npc d))
             (else (finish! g npc d)))))))

    ;; The private chest. One guild's holds the same things in every hall, because its members carry
    ;; it from one to another. Its things are items, one each, as they would lie on the ground.

    (define (chest g) (let ((c (assq (hall-guild g) (%chests g)))) (if c (cdr c) '())))
    (define (chest-set! g items)
      (%chests-set! g (cons (cons (hall-guild g) items)
                            (filter (lambda (c) (not (eq? (car c) (hall-guild g)))) (%chests g)))))
    (define (item->carried it) (or (item-thing it) 'mending))

    ;; Those who lose their rank can still take out what is theirs.
    (define (open-chest! g)
      (cond ((or (>= (hall-rank g) chest-rank) (pair? (chest g)))
             (%graft-tab-set! g (if (pair? (chest g)) 'take 'put))
             (%sell-index-set! g 0)
             (set-state! g 'chest))
            (else (say! g "A chest of your own comes with a higher rank."))))

    (define (chest-tab-next tab) (if (eq? tab 'put) 'take 'put))

    ;; The open tab's rows, as (thing . count).
    (define (chest-rows g)
      (define (stacks things count)
        (let loop ((ts things) (rows '()))
          (cond ((null? ts) (reverse rows))
                ((pair? (filter (lambda (row) (same-thing? (car row) (car ts))) rows)) (loop (cdr ts) rows))
                (else (loop (cdr ts) (cons (cons (car ts) (count (car ts))) rows))))))
      (if (eq? (game-graft-tab g) 'take)
          (let ((things (map item->carried (chest g))))
            (stacks things (lambda (t) (length (filter (lambda (o) (same-thing? o t)) things)))))
          (stacks (append (if (> (length (game-weapons g)) 1) (game-weapons g) '())
                          (inv-items (game-inventory g)) (inv-potions (game-inventory g))
                          (if (> (game-potions g) 0) '(mending) '()) (inv-organs (game-inventory g)))
                  (lambda (t) (carried-count g t)))))

    (define (put! g thing)
      (cond
        ((< (hall-rank g) chest-rank) (say! g "It is not yours to fill now. Take your things and go."))
        ((and (weapon? thing) (= (length (game-weapons g)) 1)) (say! g "You will not walk the moor empty-handed."))
        (else
         (let ((owner (unmark-stolen! g thing)))
           (remove-carried! g thing)
           (chest-set! g (cons (make-item (thing-kind thing) 0 0 1 0 (and (not (eq? thing 'mending)) thing) #f owner)
                               (chest g)))))))

    (define (take-out! g thing)
      (let loop ((items (chest g)) (kept '()))
        (cond ((null? items) #f)
              ((same-thing? (item->carried (car items)) thing)
               (chest-set! g (append (reverse kept) (cdr items)))
               (game-carry! g thing 1 (item-owner (car items))))
              (else (loop (cdr items) (cons (car items) kept))))))

    ;; ENTER moves one of the selected thing, and R all of them.
    (define (chest-key! g key)
      (let* ((rows (chest-rows g)) (n (length rows)))
        (define (move! row times)
          (let ((had (length (chest g))))
            (do ((i 0 (+ i 1))) ((= i times)) ((if (eq? (game-graft-tab g) 'take) take-out! put!) g (car row)))
            (unless (= had (length (chest g)))
              (emit-cue! g 'block)))
          (%sell-index-set! g (clamp (game-sell-index g) 0 (max 0 (- (length (chest-rows g)) 1)))))
        (case key
          ((escape) (set-state! g 'explore))
          ((tab) (select-tab! g (chest-tab-next (game-graft-tab g))))
          ((up w) (when (> n 0) (%sell-index-set! g (cycle (game-sell-index g) -1 n))))
          ((down s) (when (> n 0) (%sell-index-set! g (cycle (game-sell-index g) 1 n))))
          ((return space e) (when (> n 0) (move! (list-ref rows (game-sell-index g)) 1)))
          ((r) (when (> n 0) (let ((row (list-ref rows (game-sell-index g)))) (move! row (cdr row))))))))))
