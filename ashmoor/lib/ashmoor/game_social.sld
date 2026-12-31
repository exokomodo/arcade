;; Winning people over for (ashmoor game): how each person likes the player, persuasion,
;; whether a merchant takes an offer, and paid trainers.
(define-library (ashmoor game_social)
  (export game-disposition game-liking change-liking! persuade-approaches persuade-chance persuade!
          haggle-chance merchant-agrees! npc-lessons lesson-hours lesson-price train! social-topics)
  (import (scheme base) (ashmoor character) (ashmoor dialogue) (ashmoor factions)
          (ashmoor rng) (ashmoor game_crypt) (ashmoor game_state))
  (begin
    ;; What persuasion and bad offers have added to a person's disposition, -100 to 100.
    (define (game-liking g npc)
      (let ((p (assq npc (%likings g)))) (if p (cdr p) 0)))

    (define (change-liking! g npc delta)
      (%likings-set! g (cons (cons npc (clamp (+ (game-liking g npc) delta) -100 100))
                             (filter (lambda (p) (not (eq? (car p) npc))) (%likings g)))))

    ;; 0 to 100: their faction's view of the player, Personality, and liking.
    (define (game-disposition g npc)
      (faction-disposition (game-factions g) (game-character g) (npc-faction npc)
                           (game-liking g npc)))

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

    ;; What a person teaches, as (skill . their own level).
    (define (npc-lessons npc)
      (case npc
        ((ilsa) '((restoration . 50) (block . 40) (blade . 35)))
        ((orlo) '((grafting . 60) (short-blade . 45) (blunt . 40)))
        ((mirella) '((mercantile . 60) (alchemy . 55) (illusion . 40)))
        ((barnaby) '((mysticism . 60) (alteration . 50) (destruction . 45)))
        (else '())))

    (define (lesson-price g npc skill)
      (merchant-buy-price (* 4 (character-skill (game-character g) skill))
                          (game-character g) (game-factions g) (npc-faction npc)
                          (game-liking g npc)))

    ;; Raises a skill by one for gold and time. Returns the trainer's reply.
    (define (train! g npc skill)
      (let* ((c (game-character g))
             (price (lesson-price g npc skill)))
        (cond
          ((>= (character-skill c skill) (cdr (assq skill (npc-lessons npc))))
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

    ;; Dialogue rows for all of the above, as (id . title).
    (define (social-topics g npc)
      (append
        (map (lambda (row) (cons (list 'persuade (car row)) (cadr row))) persuade-approaches)
        (map (lambda (lesson)
               (cons (list 'train (car lesson))
                     (string-append "[Train " (title-words (car lesson)) ": "
                                    (number->string (lesson-price g npc (car lesson)))
                                    " marks, " (number->string lesson-hours) "h]")))
             (npc-lessons npc))))))
