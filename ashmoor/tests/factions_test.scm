(import (scheme base) (check) (ashmoor character) (ashmoor factions))

(define (raises-error? thunk)
  (guard (e (#t #t))
    (thunk)
    #f))

(define (find-class name)
  (let loop ((cs classes))
    (cond ((null? cs) (error "missing class" name))
          ((string=? (class-name (car cs)) name) (car cs))
          (else (loop (cdr cs))))))

(define ashguard (find-class "Ashguard"))

(define (repeat n proc)
  (do ((i 0 (+ i 1))) ((= i n)) (proc)))

(define (train-skill! c skill target)
  (let loop ()
    (when (< (character-skill c skill) target)
      (exercise! c skill 10000)
      (loop))))

;; Uses 10 major/minor increases for level progress plus 10 misc increases for
;; each extra attribute so all chosen attributes gain +5 (except luck +1).
(define (level-up-pair! c prog-skill extra-misc1 extra-misc2 chosen)
  (repeat 10 (lambda () (exercise! c prog-skill 10000)))
  (when extra-misc1 (repeat 10 (lambda () (exercise! c extra-misc1 10000))))
  (when extra-misc2 (repeat 10 (lambda () (exercise! c extra-misc2 10000))))
  (level-up! c chosen))

(define (max-rep-and-stats-for-hearth! st c)
  (join-faction! st 'hearth-keepers)
  (adjust-rep! st 'hearth-keepers 100)
  (repeat 4 (lambda () (level-up-pair! c 'blade 'spear #f '(strength endurance luck))))
  (train-skill! c 'blade 80)
  (train-skill! c 'armor 60))

;; 1. Faction catalog metadata & cross-faction reaction matrix.
(check-equal "faction ids"
             '(hearth-keepers graft-guild deep-watchers iron-oath glass-college quiet-hands salt-company last-courtesy)
             faction-ids)
(check-equal "in the same order" faction-ids (map faction-id factions))
(for-each (lambda (f)
            (check-true "faction predicate" (faction? f))
            (check-true "find-faction round-trips" (eq? f (find-faction (faction-id f))))
            (check-true "find-faction accepts record" (eq? f (find-faction f)))
            (check-true "faction name non-empty" (> (string-length (faction-name f)) 0))
            (check-true "faction desc non-empty" (> (string-length (faction-desc f)) 0))
            (check-true "faction npc-name non-empty" (> (string-length (faction-npc-name f)) 0))
            (check-equal "5 named ranks" 5 (length (faction-ranks f)))
            (check-equal "2 favored attributes" 2 (length (faction-favored-attributes f)))
            (for-each (lambda (a)
                        (check-true "favored attribute valid"
                                    (and (memq a attributes) #t)))
                      (faction-favored-attributes f))
            (check-true "at least 2 favored skills" (>= (length (faction-favored-skills f)) 2))
            (for-each (lambda (s)
                        (check-true "favored skill valid"
                                    (and (memq s skills) #t)))
                      (faction-favored-skills f)))
          factions)

(check-true "unknown faction errors" (raises-error? (lambda () (find-faction 'mudcrab-cult))))
(check-true "hearth-keepers dislike graft-guild"
            (< (faction-reaction 'hearth-keepers 'graft-guild) 0))
(check-true "graft-guild dislikes hearth-keepers"
            (< (faction-reaction 'graft-guild 'hearth-keepers) 0))
(check-true "deep-watchers tolerate hearth-keepers"
            (> (faction-reaction 'deep-watchers 'hearth-keepers) 0))
(check-true "deep-watchers tolerate graft-guild"
            (> (faction-reaction 'deep-watchers 'graft-guild) 0))
(check-true "invalid rank requirements error"
            (raises-error? (lambda () (faction-rank-requirements 0))))
(check-true "rank 6 requirements error"
            (raises-error? (lambda () (faction-rank-requirements 6))))

;; 2. State record, membership, join idempotence, rep clamping.
(let ((st (make-faction-state)))
  (check-true "faction-state predicate" (faction-state? st))
  (check-false "starts non-member" (faction-member? st 'hearth-keepers))
  (check-equal "starts rank 0" 0 (faction-rank st 'hearth-keepers))
  (check-false "rank name #f when non-member" (faction-rank-name st 'hearth-keepers))
  (check-equal "starts rep 0" 0 (faction-rep st 'hearth-keepers))
  (check-true "join returns #t" (join-faction! st 'hearth-keepers))
  (check-true "now a member" (faction-member? st 'hearth-keepers))
  (check-equal "joins at rank 1" 1 (faction-rank st 'hearth-keepers))
  (check-equal "rank 1 name" "Kindler" (faction-rank-name st 'hearth-keepers))
  (check-false "joining twice returns #f" (join-faction! st 'hearth-keepers))
  (check-equal "rep adjusts up" 25 (adjust-rep! st 'hearth-keepers 25))
  (check-equal "rep clamps at 100" 100 (adjust-rep! st 'hearth-keepers 500))
  (check-equal "rep clamps at -100" -100 (adjust-rep! st 'hearth-keepers -500))
  (check-true "non-integer rep delta errors"
              (raises-error? (lambda () (adjust-rep! st 'hearth-keepers 2.5))))
  (check-true "bad state errors"
              (raises-error? (lambda () (faction-rank 'nope 'hearth-keepers)))))

;; 3. Disposition: baseline, Personality, cross-faction reactions, clamping.
(let ((st (make-faction-state))
      (plain (make-character ashguard))
      (low-p (make-character ashguard 'lantern-child))
      (high-p (make-character ashguard 'ashlander 'the-whisperer)))
  (check-equal "neutral baseline 50" 50 (faction-disposition st plain 'hearth-keepers))
  (check-true "low personality lowers disposition"
              (< (faction-disposition st low-p 'hearth-keepers)
                 (faction-disposition st plain 'hearth-keepers)))
  (check-true "high personality raises disposition"
              (> (faction-disposition st high-p 'hearth-keepers)
                 (faction-disposition st plain 'hearth-keepers)))
  (adjust-rep! st 'hearth-keepers 100)
  (check-equal "disposition clamps at 100" 100 (faction-disposition st high-p 'hearth-keepers))
  (adjust-rep! st 'hearth-keepers -200)
  (check-equal "disposition clamps at 0" 0 (faction-disposition st low-p 'hearth-keepers)))

;; Advancing in graft-guild lowers hearth-keepers and slightly lifts deep-watchers.
(let ((st (make-faction-state))
      (c (make-character ashguard)))
  (let ((hk0 (faction-disposition st c 'hearth-keepers))
        (dw0 (faction-disposition st c 'deep-watchers)))
    (join-faction! st 'graft-guild)
    (let ((hk1 (faction-disposition st c 'hearth-keepers))
          (dw1 (faction-disposition st c 'deep-watchers)))
      (check-true "joining graft-guild lowers hearth-keepers" (< hk1 hk0))
      (check-true "joining graft-guild lifts deep-watchers" (> dw1 dw0))
      (adjust-rep! st 'graft-guild 100)
      (level-up-pair! c 'blade 'grafting 'marksman '(intelligence agility luck))
      (train-skill! c 'alchemy 20)
      (train-skill! c 'restoration 35)
      (check-equal "advance graft-guild to rank 2" 2 (advance-rank! st c 'graft-guild))
      (check-true "rank 2 graft-guild lowers hearth-keepers further"
                  (< (faction-disposition st c 'hearth-keepers) hk1))
      (check-true "rank 2 graft-guild lifts deep-watchers further"
                  (> (faction-disposition st c 'deep-watchers) dw1)))))

;; Advancing in hearth-keepers lowers graft-guild and slightly lifts deep-watchers.
(let ((st (make-faction-state))
      (c (make-character ashguard)))
  (let ((gg0 (faction-disposition st c 'graft-guild))
        (dw0 (faction-disposition st c 'deep-watchers)))
    (join-faction! st 'hearth-keepers)
    (let ((gg1 (faction-disposition st c 'graft-guild))
          (dw1 (faction-disposition st c 'deep-watchers)))
      (check-true "joining hearth-keepers lowers graft-guild" (< gg1 gg0))
      (check-true "joining hearth-keepers lifts deep-watchers" (> dw1 dw0)))))

;; 4. Morrowind-style rank advancement gating: membership, rep, attr, primary, secondary.
(let ((st (make-faction-state))
      (c (make-character ashguard)))
  (check-false "cannot advance as non-member" (can-advance-rank? st c 'hearth-keepers))
  (check-false "advance-rank! returns #f as non-member" (advance-rank! st c 'hearth-keepers))
  (join-faction! st 'hearth-keepers)
  ;; Ashguard already meets rank 2 attrs (50/50 >= 45) and skills (30/30 >= 30/15).
  (check-false "rep gate blocks advancement" (can-advance-rank? st c 'hearth-keepers))
  (adjust-rep! st 'hearth-keepers 14)
  (check-false "rep 14 still too low for rank 2" (can-advance-rank? st c 'hearth-keepers))
  (adjust-rep! st 'hearth-keepers 1)
  (check-true "rep 15 unlocks rank 2" (can-advance-rank? st c 'hearth-keepers))
  ;; Full progression 1 -> 2 -> 3 -> 4 -> 5 and cap at 5.
  (check-equal "advance to rank 2" 2 (advance-rank! st c 'hearth-keepers))
  (check-equal "rank 2 name" "Ember-Bearer" (faction-rank-name st 'hearth-keepers))
  (adjust-rep! st 'hearth-keepers 20) ; rep 35
  (check-false "rank 3 blocked by primary skill < 45" (can-advance-rank? st c 'hearth-keepers))
  (train-skill! c 'blade 45)
  (check-true "rank 3 unlocked" (can-advance-rank? st c 'hearth-keepers))
  (check-equal "advance to rank 3" 3 (advance-rank! st c 'hearth-keepers))
  (check-equal "rank 3 name" "Shrine-Warden" (faction-rank-name st 'hearth-keepers))
  (adjust-rep! st 'hearth-keepers 25) ; rep 60
  (check-false "rank 4 blocked by attrs 50 < 60" (can-advance-rank? st c 'hearth-keepers))
  (repeat 2 (lambda () (level-up-pair! c 'blade 'spear #f '(strength endurance luck))))
  (train-skill! c 'armor 35)
  (check-true "rank 4 unlocked" (can-advance-rank? st c 'hearth-keepers))
  (check-equal "advance to rank 4" 4 (advance-rank! st c 'hearth-keepers))
  (check-equal "rank 4 name" "Ash-Deacon" (faction-rank-name st 'hearth-keepers))
  (adjust-rep! st 'hearth-keepers 25) ; rep 85
  (check-false "rank 5 blocked by attrs/skills" (can-advance-rank? st c 'hearth-keepers))
  (repeat 2 (lambda () (level-up-pair! c 'blade 'spear #f '(strength endurance luck))))
  (check-false "rank 5 still blocked before blade 75 / armor 50"
               (can-advance-rank? st c 'hearth-keepers))
  (train-skill! c 'blade 75)
  (train-skill! c 'armor 50)
  (check-true "rank 5 unlocked" (can-advance-rank? st c 'hearth-keepers))
  (check-equal "advance to rank 5" 5 (advance-rank! st c 'hearth-keepers))
  (check-equal "rank 5 name" "Hearth-Archon" (faction-rank-name st 'hearth-keepers))
  (check-false "rank 5 is capped" (can-advance-rank? st c 'hearth-keepers))
  (check-false "advance-rank! returns #f at rank 5" (advance-rank! st c 'hearth-keepers)))

;; Attribute gate isolated on graft-guild (starts int 40, agi 40).
(let ((st (make-faction-state))
      (c (make-character ashguard)))
  (join-faction! st 'graft-guild)
  (adjust-rep! st 'graft-guild 20)
  (train-skill! c 'restoration 30)
  (train-skill! c 'alchemy 15)
  (check-false "attribute gate blocks graft-guild rank 2" (can-advance-rank? st c 'graft-guild))
  (level-up-pair! c 'blade 'grafting 'block '(intelligence agility luck))
  (check-true "raising favored attrs unlocks graft-guild rank 2"
              (can-advance-rank? st c 'graft-guild)))

;; Primary & secondary skill gates isolated on deep-watchers.
(let ((st (make-faction-state))
      (c (make-character ashguard)))
  (join-faction! st 'deep-watchers)
  (adjust-rep! st 'deep-watchers 20)
  (level-up-pair! c 'destruction 'illusion #f '(willpower personality luck))
  ;; willpower 45, personality 45, illusion 15, all other deep-watchers skills 5.
  (check-false "primary skill gate blocks rank 2" (can-advance-rank? st c 'deep-watchers))
  (train-skill! c 'illusion 30)
  ;; illusion 30 >= 30, second-best deep-watchers skill 5 < 15.
  (check-false "secondary skill gate blocks rank 2" (can-advance-rank? st c 'deep-watchers))
  (train-skill! c 'mysticism 15)
  (check-true "raising secondary skill unlocks rank 2" (can-advance-rank? st c 'deep-watchers)))

;; 5. Mercantile & Personality trading prices.
(let ((st-low (make-faction-state))
      (st-mid (make-faction-state))
      (st-high (make-faction-state))
      (c-low (make-character ashguard 'lantern-child))
      (c-mid (make-character ashguard))
      (c-high (make-character ashguard 'hollow-kin 'the-whisperer)))
  (adjust-rep! st-low 'hearth-keepers -100)
  (adjust-rep! st-high 'hearth-keepers 100)
  (train-skill! c-high 'mercantile 100)
  (repeat 7 (lambda () (level-up-pair! c-high 'blade 'illusion #f '(personality luck strength))))
  (for-each
    (lambda (base)
      (for-each
        (lambda (pair)
          (let* ((c (car pair))
                 (st (cdr pair))
                 (buy (merchant-buy-price base c st 'hearth-keepers))
                 (sell (merchant-sell-price base c st 'hearth-keepers))
                 (buy-u (merchant-buy-price base c st #f))
                 (sell-u (merchant-sell-price base c st #f)))
            (check-true "buy is exact integer" (exact-integer? buy))
            (check-true "sell is exact integer" (exact-integer? sell))
            (check-true "sell >= 1" (>= sell 1))
            (check-true "buy >= sell" (>= buy sell))
            (check-true "unaffiliated sell >= 1" (>= sell-u 1))
            (check-true "unaffiliated buy >= sell" (>= buy-u sell-u))))
        (list (cons c-low st-low) (cons c-mid st-mid) (cons c-high st-high))))
    '(1 2 5 10 50 100 500))
  ;; Monotonicity in mercantile, personality, and disposition.
  (let ((c-merc (make-character ashguard))
        (c-pers (make-character ashguard 'hollow-kin)))
    (train-skill! c-merc 'mercantile 60)
    (check-true "higher mercantile lowers buy price"
                (< (merchant-buy-price 100 c-merc st-mid 'hearth-keepers)
                   (merchant-buy-price 100 c-mid st-mid 'hearth-keepers)))
    (check-true "higher mercantile raises sell price"
                (> (merchant-sell-price 100 c-merc st-mid 'hearth-keepers)
                   (merchant-sell-price 100 c-mid st-mid 'hearth-keepers)))
    (check-true "higher personality lowers buy price"
                (< (merchant-buy-price 100 c-pers st-mid 'hearth-keepers)
                   (merchant-buy-price 100 c-mid st-mid 'hearth-keepers)))
    (check-true "higher personality raises sell price"
                (> (merchant-sell-price 100 c-pers st-mid 'hearth-keepers)
                   (merchant-sell-price 100 c-mid st-mid 'hearth-keepers)))
    (check-true "higher disposition lowers buy price"
                (< (merchant-buy-price 100 c-mid st-high 'hearth-keepers)
                   (merchant-buy-price 100 c-mid st-low 'hearth-keepers)))
    (check-true "higher disposition raises sell price"
                (> (merchant-sell-price 100 c-mid st-high 'hearth-keepers)
                   (merchant-sell-price 100 c-mid st-low 'hearth-keepers))))
  ;; Cross-faction hostility worsens trading prices.
  (let ((st-rival (make-faction-state)))
    (join-faction! st-rival 'graft-guild)
    (check-true "joining rival worsens hearth-keepers buy price"
                (> (merchant-buy-price 100 c-mid st-rival 'hearth-keepers)
                   (merchant-buy-price 100 c-mid st-mid 'hearth-keepers))))
  ;; Validation errors.
  (check-true "zero base value errors"
              (raises-error? (lambda () (merchant-buy-price 0 c-mid st-mid 'hearth-keepers))))
  (check-true "negative base value errors"
              (raises-error? (lambda () (merchant-sell-price -5 c-mid st-mid 'hearth-keepers))))
  (check-true "unknown merchant faction errors"
              (raises-error? (lambda () (merchant-buy-price 10 c-mid st-mid 'no-such-guild)))))

;; 6. All 14 branching quests with alternate outcomes.
(check-equal "14 quests total" 14 (length faction-quests))
(for-each (lambda (fid)
            (check-true "each faction has some" (pair? (quests-for-faction fid))))
          faction-ids)
(check-true "unknown quest errors" (raises-error? (lambda () (find-faction-quest 'lost-sock))))

(define (prepare-for-quest! st q)
  (let ((fid (faction-quest-faction q))
        (c (make-character ashguard)))
    (join-faction! st fid)
    (when (> (faction-quest-min-rank q) 2) (restore-rank! st fid (faction-quest-min-rank q)))
    (when (= (faction-quest-min-rank q) 2)
      (adjust-rep! st fid 20)
      (cond ((eq? fid 'hearth-keepers)
             (advance-rank! st c fid))
            ((eq? fid 'graft-guild)
             (level-up-pair! c 'blade 'grafting 'marksman '(intelligence agility luck))
             (train-skill! c 'restoration 30)
             (train-skill! c 'alchemy 15)
             (advance-rank! st c fid))
            ((eq? fid 'deep-watchers)
             (level-up-pair! c 'destruction 'illusion #f '(willpower personality luck))
             (train-skill! c 'illusion 30)
             (train-skill! c 'mysticism 15)
             (advance-rank! st c fid))))))

;; Membership & rank gating plus invalid transitions.
(let ((st (make-faction-state)))
  (check-false "cannot accept rank-1 quest as outsider" (accept-faction-quest! st 'cold-brazier))
  (check-equal "unheard state" 'unheard (quest-state st 'cold-brazier))
  (check-equal "unheard stage 0" 0 (quest-stage st 'cold-brazier))
  (check-false "unheard outcome #f" (quest-outcome st 'cold-brazier))
  (check-equal "unheard journal empty" "" (quest-journal st 'cold-brazier))
  (check-false "advancing unheard returns #f" (advance-faction-quest! st 'cold-brazier))
  (join-faction! st 'hearth-keepers)
  (check-false "rank-2 quest blocked at rank 1" (accept-faction-quest! st 'unquiet-bell))
  (check-equal "accept rank-1 quest -> stage 10" 10 (accept-faction-quest! st 'cold-brazier))
  (check-equal "active state" 'active (quest-state st 'cold-brazier))
  (check-false "cannot accept active quest twice" (accept-faction-quest! st 'cold-brazier))
  (check-true "stage 10 journal non-empty" (> (string-length (quest-journal st 'cold-brazier)) 0))
  (check-true "choice at stage 10 errors"
              (raises-error? (lambda () (advance-faction-quest! st 'cold-brazier 'burn))))
  (check-equal "stage 10 -> 20" 20 (advance-faction-quest! st 'cold-brazier))
  (check-true "stage 20 journal non-empty" (> (string-length (quest-journal st 'cold-brazier)) 0))
  (check-true "missing choice at stage 20 errors"
              (raises-error? (lambda () (advance-faction-quest! st 'cold-brazier))))
  (check-true "invalid choice at stage 20 errors"
              (raises-error? (lambda () (advance-faction-quest! st 'cold-brazier 'dance)))))

;; Exhaustively exercise every branch of all 14 quests.
(for-each
  (lambda (q)
    (let* ((qid (faction-quest-id q))
           (choices (faction-quest-choices q)))
      (check-true "quest predicate" (faction-quest? q))
      (check-true "find-faction-quest round-trips" (eq? q (find-faction-quest qid)))
      (check-equal "quest has 3 branching choices" 3 (length choices))
      (check-true "includes burn/spare/harvest"
                  (and (memq 'burn choices) (memq 'spare choices) (memq 'harvest choices) #t))
      (let ((seen-rewards '())
            (seen-reps '()))
        (for-each
          (lambda (choice)
            (let ((st (make-faction-state))
                  (c (make-character ashguard)))
              (prepare-for-quest! st q)
              (let ((reps-before (map (lambda (fid) (cons fid (faction-rep st fid))) faction-ids))
                    (gold-before (character-gold c)))
                (check-equal "accept quest" 10 (accept-faction-quest! st qid))
                (check-equal "advance to stage 20" 20 (advance-faction-quest! st qid #f))
                (let ((out (advance-faction-quest! st qid choice c))
                      (spec (faction-quest-outcome q choice)))
                  (check-true "outcome predicate" (quest-outcome? out))
                  (check-equal "outcome matches spec" spec out)
                  (check-equal "outcome choice matches" choice (quest-outcome-choice out))
                  (check-equal "completed state" 'completed (quest-state st qid))
                  (check-equal "completed stage 30" 30 (quest-stage st qid))
                  (check-equal "stored outcome matches" out (quest-outcome st qid))
                  (check-equal "journal matches outcome"
                               (quest-outcome-journal out) (quest-journal st qid))
                  (check-equal "gold credited to character"
                               (+ gold-before (quest-outcome-gold out))
                               (character-gold c))
                  (for-each
                    (lambda (rc)
                      (let* ((fid (car rc))
                             (before (cdr (assq fid reps-before))))
                        (check-equal "rep delta applied"
                                     (+ before (cdr rc))
                                     (faction-rep st fid))))
                    (quest-outcome-rep-changes out))
                  (check-false "advancing completed quest returns #f"
                               (advance-faction-quest! st qid choice))
                  (set! seen-rewards (cons (quest-outcome-reward out) seen-rewards))
                  (set! seen-reps (cons (quest-outcome-rep-changes out) seen-reps))))))
          choices)
        (check-false "outcomes yield distinct rewards"
                     (or (eq? (car seen-rewards) (cadr seen-rewards))
                         (eq? (car seen-rewards) (caddr seen-rewards))
                         (eq? (cadr seen-rewards) (caddr seen-rewards))))
        (check-false "outcomes yield distinct rep changes"
                     (or (equal? (car seen-reps) (cadr seen-reps))
                         (equal? (car seen-reps) (caddr seen-reps))
                         (equal? (cadr seen-reps) (caddr seen-reps)))))))
  faction-quests)

;; 7. Rank/quest-gated dialogue topics & responses.
(let ((st (make-faction-state))
      (c (make-character ashguard)))
  (let ((outsider-ids (map car (faction-dialogue-topics st 'hearth-keepers))))
    (check-true "outsider has faction topic" (and (memq 'hearth-keepers outsider-ids) #t))
    (check-true "outsider has join topic" (and (memq 'join outsider-ids) #t))
    (check-true "outsider has rumors topic" (and (memq 'rumors outsider-ids) #t))
    (check-false "outsider lacks duties topic" (memq 'duties outsider-ids))
    (check-false "outsider lacks quest topic" (memq 'cold-brazier outsider-ids)))
  (join-faction! st 'hearth-keepers)
  (let ((r1-ids (map car (faction-dialogue-topics st 'hearth-keepers))))
    (check-true "member has duties" (and (memq 'duties r1-ids) #t))
    (check-true "member has advancement" (and (memq 'advancement r1-ids) #t))
    (check-true "member has rank-1 quest" (and (memq 'cold-brazier r1-ids) #t))
    (check-false "member lacks join" (memq 'join r1-ids))
    (check-false "rank-1 lacks rank-2 quest" (memq 'unquiet-bell r1-ids))
    (check-false "rank-1 lacks clue before stage 20" (memq 'barrow-leech r1-ids)))
  (accept-faction-quest! st 'cold-brazier)
  (advance-faction-quest! st 'cold-brazier)
  (let ((clue-ids (map car (faction-dialogue-topics st 'hearth-keepers))))
    (check-true "stage 20 unlocks clue topic" (and (memq 'barrow-leech clue-ids) #t)))
  (advance-faction-quest! st 'cold-brazier 'burn c)
  (check-true "completed quest response reflects burn"
              (> (string-length (faction-topic-response st c 'hearth-keepers 'cold-brazier)) 0))
  (max-rep-and-stats-for-hearth! st c)
  (check-equal "rank 2" 2 (advance-rank! st c 'hearth-keepers))
  (let ((r2-ids (map car (faction-dialogue-topics st 'hearth-keepers))))
    (check-true "rank 2 unlocks shrine-rites" (and (memq 'shrine-rites r2-ids) #t))
    (check-true "rank 2 unlocks second quest" (and (memq 'unquiet-bell r2-ids) #t)))
  (check-equal "rank 3" 3 (advance-rank! st c 'hearth-keepers))
  (check-equal "rank 4" 4 (advance-rank! st c 'hearth-keepers))
  (let ((r4-ids (map car (faction-dialogue-topics st 'hearth-keepers))))
    (check-true "rank 4 unlocks first-coal secret" (and (memq 'first-coal r4-ids) #t)))
  (check-equal "rank 5" 5 (advance-rank! st c 'hearth-keepers))
  (let ((r5-topics (faction-dialogue-topics st 'hearth-keepers)))
    (check-true "rank 5 replaces advancement with inner-circle"
                (and (memq 'inner-circle (map car r5-topics)) #t))
    (check-false "rank 5 no longer lists advancement"
                 (memq 'advancement (map car r5-topics)))
    (for-each (lambda (t)
                (check-true "every unlocked topic yields non-empty response"
                            (> (string-length
                                 (faction-topic-response st c 'hearth-keepers (car t)))
                               0)))
              r5-topics))
  (check-equal "unknown topic yields empty string"
               ""
               (faction-topic-response st c 'hearth-keepers 'no-such-topic)))

(check-done)
