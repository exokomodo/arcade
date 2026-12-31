;; Gear in use, for (ashmoor game): wear and repair, enchantments and what they do, and the souls
;; that power them. The rules without a game are in (ashmoor gear).
(define-library (ashmoor game_gear)
  (export wear-gear! use-weapon! struck-armor! strike-enchantment! catch-soul! filled-jar
          game-repair-entries game-repair-price game-repair! repair-key!
          game-jar-price game-buy-jar!
          open-enchant! game-enchant-item game-enchant-effect game-enchant-jar game-enchant-price game-enchant! enchant-key!)
  (import (scheme base) (ashmoor alchemy) (ashmoor character) (ashmoor creature) (ashmoor gear) (ashmoor items) (ashmoor people)
          (ashmoor weapons) (ashmoor game_crypt) (ashmoor game_state) (ashmoor game_trade))
  (begin
    ;; Wear

    ;; Puts a thing in another condition and says so when it gets bad. Returns it.
    (define (change! g thing wear enchant)
      (let* ((most (gear-durability thing)) (worn (min most wear)) (new (gear-with thing worn enchant)))
        (define (passes? limit) (and (< (gear-wear thing) limit) (>= worn limit)))
        (swap-gear! g thing new)
        (cond ((passes? most) (say! g (string-append "Your " (thing-name new) " is broken! It is half as good until it is repaired.")))
              ((passes? (quotient most 2)) (say! g (string-append "Your " (thing-name new) " is wearing thin."))))
        new))

    (define (wear-gear! g thing amount)
      (change! g thing (+ (gear-wear thing) amount) (gear-enchant thing)))

    ;; Wears a thing by one blow. If it is enchanted and has a charge, spends it and returns
    ;; (effect magnitude), or else #f.
    (define (use-gear! g thing)
      (let* ((e (gear-enchant thing)) (charged? (and e (> (enchantment-charges e) 0))) (wear (+ 1 (gear-wear thing))))
        (change! g thing wear (if charged? (spend-charge e) e))
        (when (and charged? (= (enchantment-charges e) 1))
          (say! g (string-append "The soul in your " (thing-name thing) " is spent.")))
        (and charged? (list (enchantment-effect e) (enchantment-magnitude e)))))

    ;; Call when a weapon has hit. It may have changed since, while its arrow flew.
    (define (use-weapon! g w)
      (let ((now (cond ((memq w (game-weapons g)) w)
                       ((eq? (weapon-id (game-weapon g)) (weapon-id w)) (game-weapon g))
                       (else #f)))) ; put away or lost, so it is as it was
        (and now (use-gear! g now))))

    ;; Call when the player has been struck, with who did it, or #f, and what the blow was made of. A blow wears
    ;; the soundest piece of armor, so that all of it wears alike. Every enchanted piece
    ;; works. Returns what is left to do to whoever struck, as (effect magnitude) lists.
    (define (struck-armor! g striker kinds)
      (define (worn) (filter armor? (map (lambda (slot) (game-worn-item g slot)) armor-slots)))
      (define (soundest pieces)
        (let loop ((ps (cdr pieces)) (best (car pieces)))
          (cond ((null? ps) best) ((< (armor-wear (car ps)) (armor-wear best)) (loop (cdr ps) (car ps))) (else (loop (cdr ps) best)))))
      (when (and (not (memq 'magic kinds)) (pair? (worn)))
        (wear-gear! g (soundest (worn)) 1))
      (let loop ((pieces (worn)) (left '()))
        (if (null? pieces)
            left
            (let* ((a (car pieces)) (e (armor-enchant a)))
              (cond ((or (not e) (= (enchantment-charges e) 0)
                         (and (eq? (enchantment-effect e) 'cinders) (not (and striker (memq 'blow kinds)))))
                     (loop (cdr pieces) left))
                    (else
                     (change! g a (armor-wear a) (spend-charge e))
                     (let ((c (game-character g)) (n (enchantment-magnitude e)))
                       (case (enchantment-effect e)
                         ((mending) (heal! c n) (loop (cdr pieces) left))
                         ((breath)
                          (character-fatigue-set! c (min (max-fatigue c) (+ (character-fatigue c) (* 3 n))))
                          (loop (cdr pieces) left))
                         (else (loop (cdr pieces) (cons (list 'cinders n) left)))))))))))

    ;; What an enchanted weapon does as it bites, given what it fired; harm! and rot! take the amount.
    (define (strike-enchantment! g fired harm! rot!)
      (when fired
        (let ((n (cadr fired)))
          (case (car fired)
            ((ember) (harm! n))
            ((rot) (rot! (max 1 (quotient n 2))))
            ((thirst)
             (heal! (game-character g) n)
             (callout! g 'leech (string-append "+" (number->string n) " THIRST")))))))

    ;; Repair, at a graft bench

    (define (smith g) (service-provider g 'graft-bench))

    ;; Everything worn or carried that has any wear.
    (define (game-repair-entries g)
      (filter (lambda (thing) (> (gear-wear thing) 0)) (all-gear g)))
    (define (all-gear g) (append (game-weapons g) (map cdr (game-armor-entries g))))

    (define (game-repair-price g thing)
      (buying-price g (smith g)
                    (max 1 (repair-value (if (weapon? thing) (weapon-value thing) (armor-value thing))
                                         (gear-wear thing) (gear-durability thing)))))

    ;; Makes a thing whole. #t, or #f if there is no need or no money.
    (define (game-repair! g thing)
      (and (> (gear-wear thing) 0)
           (pay! g (game-repair-price g thing) (string-append "mending " (thing-name thing)))
           (begin
             (swap-gear! g thing (gear-with thing 0 (gear-enchant thing)))
             (emit-cue! g 'graft)
             (say! g (string-append (person-name (smith g)) " makes your " (thing-name thing) " whole."))
             #t)))

    (define (pay! g price what)
      (let ((c (game-character g)))
        (if (< (character-gold c) price)
            (begin (say! g (string-append "You need " (number->string price) " marks for " what ".")) #f)
            (begin (character-gold-set! c (- (character-gold c) price)) #t))))

    ;; Keys on the bench's repair tab.
    (define (repair-key! g key)
      (let* ((things (game-repair-entries g)) (n (length things)))
        (case key
          ((escape) (set-state! g 'explore))
          ((tab) (select-tab! g 'graft))
          (else
           (when (> n 0)
             (case key
               ((up w) (select-row! g (cycle (game-sell-index g) -1 n)))
               ((down s) (select-row! g (cycle (game-sell-index g) 1 n)))
               ((return space e)
                (let ((i (modulo (game-sell-index g) n)))
                  (when (game-repair! g (list-ref things i))
                    (select-row! g (clamp i 0 (max 0 (- n 2)))))))))))))

    ;; Souls

    (define (pack g) (inv-items (game-inventory g)))
    (define (jars g) (filter soul-in (pack g)))

    ;; Call when the player kills a creature. Its soul goes into an empty jar, or drives out the weakest one weaker than itself.
    (define (catch-soul! g cr)
      (let* ((soul (game-creature-effective-max-hp g cr))
             (weakest (let loop ((js (jars g)) (best #f))
                        (cond ((null? js) best)
                              ((< (soul-in (car js)) (if best (soul-in best) soul)) (loop (cdr js) (car js)))
                              (else (loop (cdr js) best)))))
             (jar (if (member soul-jar (pack g)) soul-jar weakest)))
        (when jar
          (swap-gear! g (car (member jar (pack g))) (filled-jar soul))
          (emit-cue! g 'cast)
          (say! g (string-append "The soul of the " (creature-name cr) " slips into your jar.")))))

    (define (enchanter g) (service-provider g 'enchant))
    (define (game-jar-price g) (buying-price g (service-provider g 'buy-jar) (thing-value soul-jar)))
    (define (game-buy-jar! g)
      (and (pay! g (game-jar-price g) "a soul jar")
           (begin
             (game-carry! g soul-jar 1)
             (say! g "You buy an empty soul jar.")
             #t)))

    ;; Enchanting. The table has three rows, which turn: the thing, the effect, and the soul.

    (define (open-enchant! g)
      (%enchant-row-set! g 0)
      (%enchant-item-set! g 0)
      (%enchant-effect-set! g 0)
      (%enchant-soul-set! g 0)
      (set-state! g 'enchant))

    (define (turned-to xs i) (and (pair? xs) (list-ref xs (modulo i (length xs)))))
    (define (kind-of thing) (if (weapon? thing) 'weapon 'armor))

    (define (game-enchant-item g) (turned-to (all-gear g) (%enchant-item g)))
    ;; What is enchanted already keeps its effect, and can only be recharged.
    (define (game-enchant-effect g)
      (let* ((thing (game-enchant-item g)) (e (gear-enchant thing)))
        (if e (enchantment-effect e) (turned-to (enchantments-for (kind-of thing)) (%enchant-effect g)))))
    ;; The full soul jar, or #f with none.
    (define (game-enchant-jar g) (turned-to (jars g) (%enchant-soul g)))

    ;; Recharging costs what the charges are worth, and enchanting what the whole enchantment is.
    (define (game-enchant-price g thing jar)
      (let ((soul (soul-in jar)))
        (buying-price g (enchanter g)
                      (if (gear-enchant thing)
                          (soul-charges soul)
                          (enchantment-value (enchant-with (car (enchantments-for (kind-of thing))) soul))))))

    ;; Puts the soul in a jar into a thing. #t, or #f after saying why not.
    (define (game-enchant! g thing effect jar)
      (define (refuse text) (say! g text) #f)
      (let ((e (gear-enchant thing)))
        (cond
          ((not jar) (refuse "You need a soul jar with a soul in it."))
          ((and e (= (enchantment-charges e) (enchantment-most e))) (refuse (string-append "Your " (thing-name thing) " can hold no more.")))
          ((not (or e (memq effect (enchantments-for (kind-of thing))))) (refuse "That enchantment will not take."))
          ((not (pay! g (game-enchant-price g thing jar) "the work")) #f)
          (else
           (inv-remove-item! (game-inventory g) jar)
           (let ((new (gear-with thing (gear-wear thing) (if e (recharge-with e (soul-in jar)) (enchant-with effect (soul-in jar))))))
             (swap-gear! g thing new)
             (exercise-and-tell! g 'mysticism 8)
             (emit-cue! g 'cast)
             (say! g (string-append (person-name (enchanter g)) (if e " wakes your " " binds a soul to your ") (thing-name new) "."))
             #t)))))

    (define (enchant-key! g key)
      (define (turn! delta)
        (case (game-enchant-row g)
          ((0) (%enchant-item-set! g (+ (%enchant-item g) delta)))
          ((1) (%enchant-effect-set! g (+ (%enchant-effect g) delta)))
          (else (%enchant-soul-set! g (+ (%enchant-soul g) delta)))))
      (case key
        ((escape) (set-state! g 'explore))
        ((up w) (%enchant-row-set! g (cycle (game-enchant-row g) -1 3)))
        ((down s) (%enchant-row-set! g (cycle (game-enchant-row g) 1 3)))
        ((left a) (turn! -1))
        ((right d) (turn! 1))
        ((return space e) (game-enchant! g (game-enchant-item g) (game-enchant-effect g) (game-enchant-jar g)))))))
