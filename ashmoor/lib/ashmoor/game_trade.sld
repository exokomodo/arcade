;; Trade and gear for (ashmoor game): prices, the armor and weapon shops, inventory,
;; organ alchemy, spellmaking, and grafting, with the key handlers of their menus.
(define-library (ashmoor game_trade)
  (export game-graft-bases mirella-potion-price weapon-shop-price game-potion-price
          game-weapon-price find-armor-maybe game-armor-price organ->alchemical-id
          game-organ-sell-price game-weapon-sell-price game-armor-entries game-equip-armor!
          game-unequip-slot! buying-price swap-gear! game-total-armor-rating game-block-chance game-walk-speed game-jump-height
          vault-height fortify-height overloaded?
          game-buy-armor! game-sell-organ! game-sell-weapon! game-sell-entries
          game-brewable-organs game-alchemy-slot-1 game-alchemy-slot-2 game-brew-potion!
          game-drink-brewed-potion! inventory-key! select-tab! select-row! game-spellmake-row-kind
          game-spellmake-naming? find-known-spell open-spellmake! game-spellmake-preview
          game-spellmake-price game-craft-spell! spellmake-key! game-available-organs
          game-graft-preview game-graft-comparison game-add-organ! game-equip-weapon! cycle-weapon! game-graft!
          game-buy-weapon! graft-key! quaff!
          shop-stock game-shop-stock arrow-bundle game-stock-price game-buy-arrows!
          quiver-size fill-quiver! game-arrow-count game-arrow game-ready-arrow! cycle-arrow!
          game-carry! collect-loot! join-strings game-drop-item! settle-stolen! confiscate-stolen! game-stolen-count game-stolen-note refuse-stolen! game-misc-stacks game-sell-item! game-item-sell-price
          game-fence game-merchant buying-price mending-value carried-count remove-carried! unmark-stolen!
          stack-name hundredths
          game-row-item game-worn-item game-compared-item game-item-stats select-worn!
          wear-selected! take-off! game-offer haggle! close-deal!)
  (import (scheme base) (scheme inexact) (ashmoor world) (ashmoor raycast) (ashmoor character)
          (ashmoor combat) (ashmoor dialogue) (ashmoor people) (ashmoor weapons) (ashmoor magic) (ashmoor alchemy)
          (ashmoor factions) (ashmoor items) (ashmoor gear) (ashmoor books) (only (ashmoor place) place-id settlement-row)
          (ashmoor game_crypt) (ashmoor game_state) (ashmoor game_body) (ashmoor game_social))
  (begin
    (define mundane-parts '(brass-shrine ash-iron none))
    (define game-graft-bases '(longsword dirk mace staff spear bow))

    (define (take-n xs n)
      (if (or (null? xs) (<= n 0))
          '()
          (cons (car xs) (take-n (cdr xs) (- n 1)))))

    ;; Prices (legacy helpers preserved + mercantile/faction pricing)

    (define (mirella-potion-price c)
      (max 15 (- 25 (quotient (max 0 (- (character-skill c 'mercantile) 15)) 5))))

    (define (weapon-shop-price c w)
      (max 10 (exact (round (* (weapon-value w)
                               (- 1.0 (* 0.004 (max 0 (- (character-skill c 'mercantile) 20)))))))))

    ;; What a merchant asks for a thing of this value, and pays for it.
    (define (buying-price g npc value)
      (merchant-buy-price value (game-character g) (game-factions g) (npc-faction npc)
                          (game-favor g npc)))
    (define (selling-price g npc value)
      (merchant-sell-price value (game-character g) (game-factions g) (npc-faction npc)
                           (game-favor g npc)))

    (define mending-value 79/5)
    ;; Base value 79/5 (15.8) gives exact 25 marks for a default Ashguard with Mirella.
    (define (game-potion-price g)
      (buying-price g (service-provider g 'buy-potion) mending-value))

    (define (game-weapon-price g weapon-or-id)
      (let ((w (cond ((weapon? weapon-or-id) weapon-or-id)
                     ((symbol? weapon-or-id) (find-weapon weapon-or-id))
                     (else #f))))
        (if w
            (buying-price g (game-merchant g) (weapon-value w))
            0)))

    (define (find-armor-maybe ref)
      (cond ((armor? ref) ref)
            ((symbol? ref)
             (let loop ((as armor-catalog))
               (cond ((null? as) #f)
                     ((eq? (armor-id (car as)) ref) (car as))
                     (else (loop (cdr as))))))
            ((string? ref)
             (let loop ((as armor-catalog))
               (cond ((null? as) #f)
                     ((string=? (armor-name (car as)) ref) (car as))
                     (else (loop (cdr as))))))
            (else #f)))

    (define (game-armor-price g armor-or-id)
      (let ((a (find-armor-maybe armor-or-id)))
        (if a
            (buying-price g (game-merchant g) (armor-value a))
            0)))

    (define (game-organ-sell-price g organ-id . opt-npc)
      (selling-price g (if (pair? opt-npc) (car opt-npc) (game-merchant g)) (thing-value organ-id)))

    (define (game-weapon-sell-price g weapon-or-id . opt-npc)
      (let ((w (cond ((weapon? weapon-or-id) weapon-or-id)
                     ((symbol? weapon-or-id) (find-weapon weapon-or-id))
                     (else #f))))
        (if w
            (selling-price g (if (pair? opt-npc) (car opt-npc) (game-merchant g)) (thing-value w))
            0)))

    ;; Whoever the player is dealing with, if they buy stolen goods, or #f. They do nothing else a bench does.
    (define (game-fence g)
      (let ((npc (game-dialogue-npc g))) (and (memq 'fence (person-services npc)) npc)))
    (define (game-merchant g) (or (game-fence g) (service-provider g 'graft-bench)))

    ;; What a graft bench's weapon shop sells: weapons one at a time, arrows by the bundle.
    (define shop-stock (append shop-weapons arrow-catalog))
    (define arrow-bundle 10)
    ;; That of the bench the player is at. maps/regions.dron can say what a settlement has besides the plainest weapon.
    (define (game-shop-stock g)
      (let* ((row (settlement-row (place-id (person-settlement (service-provider g 'graft-bench))))) (goods (and row (assq 'goods row))))
        (if goods (append (list starting-weapon) (map find-weapon (cdr goods)) arrow-catalog) shop-stock)))

    (define (stock-value item) (* (if (arrow? item) arrow-bundle 1) (thing-value item)))
    (define (game-stock-price g item) (buying-price g (game-merchant g) (stock-value item)))

    ;; Haggling. The deal is what is selected at a merchant, as
    ;; (npc buying? worth asking), or #f.
    (define (open-deal g)
      (define smith (game-merchant g))
      (define (buying w value price) (list smith #t (value w) (price g w)))
      (case (game-state g)
        ((dialogue)
         (and (memq 'buy-potion (person-services (game-dialogue-npc g)))
              (not (refuses-service? g (game-dialogue-npc g)))
              (not (shops-shut? g))
              (list (game-dialogue-npc g) #t mending-value (game-potion-price g))))
        ((graft)
         (case (game-graft-tab g)
           ((shop) (buying (list-ref (game-shop-stock g) (game-shop-index g)) stock-value game-stock-price))
           ((armor) (buying (list-ref armor-catalog (game-armor-shop-index g)) armor-value game-armor-price))
           ((sell)
            (let ((entry (item-at (game-sell-entries g) (game-sell-index g))))
              (and entry
                   (list smith #f (thing-value (cdr entry)) (game-item-sell-price g (cdr entry))))))
           (else #f)))
        (else #f)))

    ;; Marks on the table: the asking price unless the player changed it; #f with no deal.
    (define (game-offer g)
      (let ((deal (open-deal g)))
        (and deal (fit-offer deal (or (%offer g) (list-ref deal 3))))))

    ;; Never worse for the player than the asking price.
    (define (fit-offer deal offer)
      (let ((asking (list-ref deal 3)))
        (if (cadr deal) (clamp offer 1 asking) (clamp offer asking (* 4 asking)))))

    ;; Moves the offer by about a twentieth of the asking price.
    (define (haggle! g delta)
      (let ((deal (open-deal g)))
        (when deal
          (let* ((asking (list-ref deal 3))
                 (offer (fit-offer deal (+ (game-offer g) (* delta (max 1 (quotient asking 20)))))))
            (%offer-set! g (if (= offer asking) #f offer))))))

    ;; Trades at the offer if the merchant takes it. (trade! offer) returns #f, having
    ;; said why, when it falls through; an offer the player cannot pay goes straight there.
    (define (close-deal! g trade!)
      (let* ((deal (open-deal g))
             (offer (game-offer g))
             (done (and (or (and (cadr deal) (< (character-gold (game-character g)) offer))
                            (apply merchant-agrees! g (append deal (list offer))))
                        (trade! offer))))
        (when done (%offer-set! g #f))
        done))

    ;; Inventory, Armor & Organ-Brewing Alchemy

    (define (game-armor-entries g)
      (let* ((inv (game-inventory g))
             (eqs (inv-equipped inv))
             (equipped-list
               (let loop ((slots armor-slots) (acc '()))
                 (if (null? slots)
                     (reverse acc)
                     (let ((hit (assq (car slots) eqs)))
                       (if (and hit (armor? (cdr hit)))
                           (loop (cdr slots) (cons (cons 'equipped (cdr hit)) acc))
                           (loop (cdr slots) acc))))))
             (pack-list
               (let loop ((items (inv-items inv)) (acc '()))
                 (if (null? items)
                     (reverse acc)
                     (if (armor? (car items))
                         (loop (cdr items) (cons (cons 'pack (car items)) acc))
                         (loop (cdr items) acc))))))
        (append equipped-list pack-list)))

    ;; The armor in the pack that is just like this one, or else any of its kind, or #f.
    (define (find-owned-armor inv a)
      (define (first ok?) (let ((hits (filter ok? (inv-items inv)))) (and (pair? hits) (car hits))))
      (or (first (lambda (it) (and (armor? it) (same-thing? it a))))
          (first (lambda (it) (and (armor? it) (eq? (armor-id it) (armor-id a)))))))

    (define (game-equip-armor! g armor-or-id)
      (let ((a (find-armor-maybe armor-or-id)))
        (if (not a)
            #f
            (let* ((inv (game-inventory g))
                   (slot (armor-slot a))
                   (cur (assq slot (inv-equipped inv))))
              (cond
                ((and cur (same-thing? (cdr cur) a))
                 (cdr cur))
                ((find-owned-armor inv a)
                 => (lambda (owned)
                      (inv-equip! inv owned)
                      (say! g (string-append "Equipped " (armor-name owned) "."))
                      owned))
                ((and cur (eq? (armor-id (cdr cur)) (armor-id a))) (cdr cur)) ; named by its ID, and worn
                (else
                 (say! g (string-append "You do not own " (armor-name a) "."))
                 #f))))))

    (define (game-unequip-slot! g slot)
      (if (not (memq slot armor-slots))
          #f
          (let ((prev (inv-unequip! (game-inventory g) slot)))
            (when prev
              (say! g (string-append "Unequipped "
                                     (if (armor? prev) (armor-name prev) (symbol->string slot))
                                     ".")))
            prev)))

    (define (game-total-armor-rating g)
      (let ((c (game-character g)))
        (+ (armor-rating c)
           (armor-set-rating c (game-inventory g))
           (if (> (game-shield-time g) 0.0) (game-shield-bonus g) 0))))

    (define (game-block-chance g)
      (block-chance (game-character g)
                    (+ 15 (equipped-block-bonus (game-inventory g)))))

    ;; relief is the weight a Feather effect lifts.
    ;; Weight carried as a share of what the player can bear; relief is weight lifted by magic.
    (define (load-ratio c inv relief)
      (/ (max 0 (- (inv-weight inv) relief)) (max 1 (inv-capacity c))))

    (define (feather-relief g)
      (if (> (game-feather-time g) 0.0) (buff-mag g game-feather-time) 0))

    (define (overloaded? g)
      (> (load-ratio (game-character g) (game-inventory g) (feather-relief g)) 1))

    (define (encumbrance-speed-mult c inv relief)
      (let* ((enc (max 0 (- (armor-encumbrance inv) relief)))
             (ratio (load-ratio c inv relief))
             (armor-drag (min 0.25 (* 0.004 enc)))
             (overload-drag (if (> ratio 1.0)
                                (min 0.20 (* 0.20 (- ratio 1.0)))
                                0.0)))
        (max 0.55 (- 1.0 armor-drag overload-drag))))

    (define (game-walk-speed g)
      (let* ((c (game-character g))
             (swift (if (> (game-swift-time g) 0.0) (buff-mag g game-swift-time) 0))
             (base-speed (+ 2.0 (/ (+ (character-attribute c 'speed) swift) 50)
                            (/ (character-skill c 'athletics) 100)))
             (feather (feather-relief g))
             (trap-mult (if (> (game-trap-status-time g) 0.0)
                            (case (game-trap-status g)
                              ((snared) 0.55)
                              ((ichor-slick) 0.85)
                              (else 1.0))
                            1.0)))
        (* base-speed
           (if (> (game-vault-time g) 0.0) 2.0 1.0)
           (+ 1.0 (* 0.01 feather))
           (if (character-has-trait? c 'slow-walk) slow-walk-pace 1.0)
           (pace-mult g c)
           (encumbrance-speed-mult c (game-inventory g) feather)
           trap-mult
           (if (and (> (game-side-effect-time g) 0.0)
                    (eq? (game-active-side-effect g) 'lead-sluggishness))
               0.85 1.0))))

    (define (jump-trait-mult c)
      (* (if (character-has-trait? c 'jump-bonus) 1.5 1.0)
         (if (character-has-trait? c 'high-jump) 2.0 1.0)))

    ;; Height, in tiles, that Fortify Jump of this magnitude lifts the player.
    (define (vault-height g magnitude)
      (* 0.009 magnitude (jump-trait-mult (game-character g))))

    ;; What Fortify Jump adds to a jump made now.
    (define (fortify-height g)
      (if (> (game-vault-time g) 0.0) (vault-height g (buff-mag g game-vault-time)) 0))

    ;; Height, in tiles, of a jump made now. Distance follows from it, as a
    ;; higher jump spends longer in the air.
    (define (game-jump-height g)
      (let ((c (game-character g)))
        (+ (* (+ 0.2 (* 0.008 (character-skill c 'acrobatics))
                 (* 0.002 (character-attribute c 'strength)))
              (jump-trait-mult c)
              (encumbrance-speed-mult c (game-inventory g) (feather-relief g)))
           (fortify-height g))))

    (define (game-buy-armor! g armor-or-id . offer)
      (let* ((a (find-armor-maybe armor-or-id))
             (c (game-character g)))
        (cond
          ((not a) #f)
          (else
           (let ((price (if (pair? offer) (car offer) (game-armor-price g a))))
             (if (< (character-gold c) price)
                 (begin
                   (say! g (string-append "You need " (number->string price)
                                          " marks for " (armor-name a) "."))
                   #f)
                 (let ((inv (game-inventory g)))
                   (character-gold-set! c (- (character-gold c) price))
                   (inv-add-item! inv a)
                   (inv-equip! inv a)
                   (exercise-and-tell! g 'mercantile 8)
                   (say! g (string-append "Bought and equipped " (armor-name a)
                                          " for " (number->string price) " marks."))
                   a)))))))

    (define (game-sell-organ! g organ-id . offer)
      (let* ((inv (game-inventory g))
             (removed (and (not (refuse-stolen! g organ-id)) (inv-remove-organ! inv organ-id))))
        (if (not removed)
            #f
            (let ((c (game-character g))
                  (price (if (pair? offer) (car offer) (game-organ-sell-price g organ-id))))
              (character-gold-set! c (+ (character-gold c) price))
              (exercise-and-tell! g 'mercantile 6)
              (say! g (string-append "Sold " (title-words organ-id)
                                     " for " (number->string price) " marks."))
              price))))

    ;; Takes one weapon just like this from the player, who must have another. If it is
    ;; in hand, the first of the others is drawn.
    (define (remove-weapon! g weapon)
      (let ((inv (game-inventory g)))
        (when (same-thing? (game-weapon g) weapon)
          (game-equip-weapon! g (car (remove-eq (owned-weapon g weapon) (game-weapons g)))))
        (let ((gone (car (filter (lambda (w) (same-thing? w weapon)) (inv-weapons inv)))))
          (inv-remove-weapon! inv gone)
          (%weapons-set! g (remove-eq gone (game-weapons g)))
          (%weapon-set! g (cdr (assq 'weapon (inv-equipped inv)))))))

    ;; The first weapon carried that is just like this one or has this ID, or #f.
    (define (owned-weapon g weapon-or-id)
      (let loop ((ws (if (memq weapon-or-id (game-weapons g)) (list weapon-or-id) (game-weapons g))))
        (cond ((null? ws) #f)
              ((if (weapon? weapon-or-id) (same-thing? (car ws) weapon-or-id) (eq? (weapon-id (car ws)) weapon-or-id)) (car ws))
              (else (loop (cdr ws))))))

    ;; Puts new, the same thing in another condition, where old is among what the player has. Its mark
    ;; goes with it if all of the kind are stolen; else the honest ones are the ones in use.
    (define (swap-gear! g old new)
      (define (swap xs) (cond ((null? xs) '()) ((eq? (car xs) old) (cons new (cdr xs))) (else (cons (car xs) (swap (cdr xs))))))
      (let ((marks (marks-on g old)))
        (when (and (pair? marks) (= (length marks) (carried-count g old)))
          (%stolen-set! g (cons (cons new (cdar marks)) (remove-eq (car marks) (%stolen g)))))
        (inv-replace! (game-inventory g) old new)
        (when (weapon? old)
          (%weapons-set! g (swap (game-weapons g)))
          (%weapon-set! g (cdr (assq 'weapon (inv-equipped (game-inventory g))))))))

    (define (game-sell-weapon! g weapon-or-id . offer)
      (let ((target (owned-weapon g weapon-or-id)))
        (cond
          ((or (not target) (refuse-stolen! g target)) #f)
          ((<= (length (game-weapons g)) 1)
           (say! g "You cannot sell your last weapon.")
           #f)
          (else
           (let ((c (game-character g))
                 (price (if (pair? offer) (car offer) (game-weapon-sell-price g target))))
             (remove-weapon! g target)
             (character-gold-set! c (+ (character-gold c) price))
             (exercise-and-tell! g 'mercantile 8)
             (say! g (string-append "Sold " (weapon-name target)
                                    " for " (number->string price) " marks."))
             price)))))

    (define (game-sell-entries g)
      (let ((org-entries (map (lambda (id) (cons 'organ id)) (game-organs g)))
            (weap-entries (if (> (length (game-weapons g)) 1)
                              (map (lambda (w) (cons 'weapon w)) (game-weapons g))
                              '()))
            (item-entries (map (lambda (it) (cons 'item it))
                               (one-of-each-arrow (filter (lambda (it) (> (thing-value it) 0))
                                                          (inv-items (game-inventory g)))))))
        (append org-entries weap-entries item-entries)))

    (define (one-of-each-arrow things)
      (let loop ((ts things) (acc '()))
        (cond ((null? ts) (reverse acc))
              ((and (arrow? (car ts)) (memq (car ts) acc)) (loop (cdr ts) acc))
              (else (loop (cdr ts) (cons (car ts) acc))))))

    ;; What a graft bench pays for anything.
    (define (game-item-sell-price g thing) (selling-price g (game-merchant g) (thing-value thing)))

    ;; Sells armor or clutter from the pack. Returns the price, or #f.
    (define (game-sell-item! g thing . offer)
      (and (> (thing-value thing) 0)
           (not (refuse-stolen! g thing))
           (inv-remove-item! (game-inventory g) thing)
           (let ((c (game-character g))
                 (price (if (pair? offer) (car offer) (game-item-sell-price g thing))))
             (character-gold-set! c (+ (character-gold c) price))
             (exercise-and-tell! g 'mercantile (if (armor? thing) 6 1))
             (say! g (string-append "Sold " (thing-name thing) " for " (number->string price) " marks."))
             price)))

    ;; Carrying and dropping things (see (ashmoor items))

    ;; owner is whom it was stolen from, if it was.
    (define (game-carry! g thing count . owner)
      (let ((inv (game-inventory g)))
        (when (and (pair? owner) (car owner))
          (%stolen-set! g (append (%stolen g) (make-list count (cons thing (car owner))))))
        (do ((i 0 (+ i 1))) ((= i count))
          (case (thing-kind thing)
            ((weapon)
             (inv-add-weapon! inv thing)
             (%weapons-set! g (append (game-weapons g) (list thing))))
            ((brew) (inv-add-potion! inv thing))
            ((potion) (%potions-set! g (+ (game-potions g) 1)))
            ((organ) (inv-add-organ! inv thing))
            (else (inv-add-item! inv thing))))))

    ;; Gives the player (kind . what) entries, stolen from owner unless that is #f, and lists
    ;; them in words. Marks look alike, so stolen ones are not told apart.
    (define (collect-loot! g loot owner)
      (map (lambda (entry)
             (let ((what (cdr entry)))
               (define (carry! thing n)
                 (game-carry! g thing n owner)
                 (thing-name thing))
               (case (car entry)
                 ((gold)
                  (let ((c (game-character g)))
                    (character-gold-set! c (+ (character-gold c) what))
                    (string-append (number->string what) " marks")))
                 ((organ) (carry! what 1) (title-words what))
                 ((potion) (carry! 'mending what) "a mending potion")
                 ((armor) (carry! (find-armor what) 1))
                 ((clutter) (carry! (find-clutter what) 1))
                 ((key) (carry! (find-key what) 1))
                 (else (error "unknown loot" entry)))))
           loot))

    (define (join-strings strs)
      (cond ((null? strs) "")
            ((null? (cdr strs)) (car strs))
            (else (string-append (car strs) ", " (join-strings (cdr strs))))))

    ;; Stolen goods

    (define (marks-on g thing) (filter (lambda (s) (same-thing? (car s) thing)) (%stolen g)))

    ;; Takes the mark off one stolen thing carried, and returns whose it was, or #f with none.
    (define (unmark-stolen! g thing)
      (let ((marks (marks-on g thing)))
        (and (pair? marks)
             (begin (%stolen-set! g (remove-eq (car marks) (%stolen g))) (cdr (car marks))))))

    ;; How many of a thing carried are stolen. The honest ones are used up first.
    (define (game-stolen-count g thing) (min (length (marks-on g thing)) (carried-count g thing)))

    ;; " (stolen)", " (2 stolen)" for part of a stack, or "".
    (define (game-stolen-note g thing)
      (let ((n (game-stolen-count g thing)))
        (cond ((= n 0) "")
              ((= n (carried-count g thing)) " (stolen)")
              (else (string-append " (" (number->string n) " stolen)")))))

    ;; Forgets the marks of what has been drunk, brewed, grafted, or shot. Runs before each
    ;; key, so that what the player gets next is not taken for it.
    ;; ponytail: a stolen arrow that is shot and picked up again is honest
    (define (settle-stolen! g)
      (let loop ((old (%stolen g)) (kept '()))
        (cond ((null? old) (%stolen-set! g (reverse kept)))
              ((< (length (filter (lambda (s) (same-thing? (car s) (caar old))) kept))
                  (carried-count g (caar old)))
               (loop (cdr old) (cons (car old) kept)))
              (else (loop (cdr old) kept)))))

    ;; Takes away every stolen thing carried. #f if there was none.
    (define (confiscate-stolen! g)
      (settle-stolen! g)
      (let ((marks (%stolen g)))
        (for-each (lambda (s)
                    ;; Nobody walks the moor empty-handed.
                    (when (and (weapon? (car s)) (null? (cdr (game-weapons g)))) (game-carry! g starting-weapon 1))
                    (remove-carried! g (car s)))
                  marks)
        (%stolen-set! g '())
        (pair? marks)))

    ;; Whether a shop turns a thing down, which it does aloud, because all of them are stolen.
    (define (refuse-stolen! g thing)
      (let ((n (game-stolen-count g thing)))
        (and (not (game-fence g))
             (> n 0)
             (= n (carried-count g thing))
             (begin
               (say! g (string-append (npc-title (game-merchant g)) " will not buy stolen goods."))
               #t))))

    ;; Arrows

    (define quiver-size 20)

    ;; Gives a full quiver to an archer.
    (define (fill-quiver! g)
      (when (pair? (filter weapon-bow? (game-weapons g)))
        (game-carry! g (find-arrow 'iron-arrow) quiver-size)))

    (define (game-arrow-count g arrow)
      (length (filter (lambda (it) (eq? it arrow)) (inv-items (game-inventory g)))))

    ;; Kinds of arrow carried, in the catalog's order.
    (define (quiver g)
      (let ((items (inv-items (game-inventory g))))
        (filter (lambda (a) (memq a items)) arrow-catalog)))

    ;; The arrow the bow would shoot and how many are left, as (arrow . count): the kind
    ;; the player picked, else the first carried. #f with none.
    (define (game-arrow g)
      (let* ((arrows (quiver g)) (picked (find-arrow (%arrow-choice g)))
             (arrow (cond ((null? arrows) #f) ((memq picked arrows) picked) (else (car arrows)))))
        (and arrow (cons arrow (game-arrow-count g arrow)))))

    (define (game-ready-arrow! g arrow)
      (%arrow-choice-set! g (cdr (assq 'id arrow)))
      (say! g (string-append "Readied " (stack-name arrow (game-arrow-count g arrow)) ".")))

    ;; Readies the next kind of arrow carried.
    (define (cycle-arrow! g)
      (let ((ready (game-arrow g)))
        (if ready
            (game-ready-arrow! g (step-in (quiver g) (car ready) 1))
            (say! g "You have no arrows."))))

    (define (worn? g thing)
      (and (armor? thing)
           (let ((worn (game-worn-item g (armor-slot thing)))) (and worn (same-thing? worn thing)))))

    ;; How many of a thing the player has, worn or wielded ones included.
    (define (carried-count g thing)
      (let ((inv (game-inventory g))
            (count (lambda (xs) (length (filter (lambda (x) (same-thing? x thing)) xs)))))
        (case (thing-kind thing)
          ((weapon) (count (game-weapons g)))
          ((brew) (count (inv-potions inv)))
          ((potion) (game-potions g))
          ((organ) (count (inv-organs inv)))
          (else (+ (count (inv-items inv)) (if (worn? g thing) 1 0))))))

    (define (remove-carried! g thing)
      (let ((inv (game-inventory g)))
        (case (thing-kind thing)
          ((weapon) (remove-weapon! g thing))
          ((brew)
           (inv-remove-potion! inv (car (filter (lambda (p) (same-thing? p thing)) (inv-potions inv)))))
          ((potion) (%potions-set! g (- (game-potions g) 1)))
          ((organ) (inv-remove-organ! inv thing))
          (else
           (or (inv-remove-item! inv thing)
               (begin
                 (inv-unequip! inv (armor-slot thing))
                 (inv-remove-item! inv thing)))))))

    ;; A spot in front of the player that is no higher than their feet, clear of other items
    ;; if there is room.
    (define (drop-spot g)
      (let* ((x (game-px g)) (y (game-py g)) (z (game-vault-z g)) (w (game-world g))
             (open (filter
                     (lambda (p)
                       (let ((h (ground-height w (car p) (cdr p))))
                         (and (<= h z)
                              (line-of-sight? w x y (car p) (cdr p) (+ 0.5 z) (+ 0.5 h)))))
                     (apply append
                            (map (lambda (reach)
                                   (map (lambda (turn)
                                          (let ((a (+ (game-angle g) turn)))
                                            (cons (+ x (* reach (cos a))) (+ y (* reach (sin a))))))
                                        '(0 0.3 -0.3 0.6 -0.6)))
                                 '(0.7 0.45 1.0 1.25)))))
             (clear (filter
                      (lambda (p)
                        (null? (filter (lambda (it)
                                         (< (+ (square (- (item-x it) (car p))) (square (- (item-y it) (cdr p))))
                                            (square 0.18)))
                                       (near-items g 2))))
                      open)))
        (cond ((pair? clear) (car clear))
              ((pair? open) (car open))
              (else (cons x y)))))

    ;; Drops one of a thing, or up to count of them as a stack. Stolen ones go first, in a
    ;; stack for each owner, and still belong to them. Returns how many fell.
    (define (game-drop-item! g thing . opt-count)
      (let* ((have (carried-count g thing))
             (spare (if (weapon? thing) (min have (- (length (game-weapons g)) 1)) have))
             (n (min spare (if (pair? opt-count) (car opt-count) 1))))
        (cond
          ((> n 0)
           (let drop! ((left n))
             (when (> left 0)
               (let* ((marks (marks-on g thing))
                      (owner (and (pair? marks) (cdar marks)))
                      (lot (if owner
                               (min left (length (filter (lambda (s) (eq? (cdr s) owner)) marks)))
                               left)))
                 (do ((i 0 (+ i 1))) ((= i lot))
                   (remove-carried! g thing)
                   (when owner
                     (%stolen-set! g (remove-eq (car (filter (lambda (s) (eq? (cdr s) owner)) (marks-on g thing)))
                                                (%stolen g)))))
                 (let* ((spot (drop-spot g)) (x (car spot)) (y (cdr spot)))
                   (add-items! g (list (make-item (thing-kind thing) x y lot
                                                  (+ (exact (ground-height (game-world g) x y))
                                                     (surface-height (game-furniture g) x y))
                                                  (and (not (eq? thing 'mending)) thing)
                                                  #f owner))))
                 (drop! (- left lot)))))
           (say! g (string-append "You drop " (stack-name thing n) ".")))
          ((> have 0) (say! g "You will not walk the moor empty-handed.")))
        n))

    (define (stack-name thing count)
      (if (= count 1)
          (thing-name thing)
          (string-append (thing-name thing) " (" (number->string count) ")")))

    ;; The Misc tab: organs, then everything in the pack but armor, as (thing . count).
    (define (game-misc-stacks g)
      (let* ((inv (game-inventory g))
             (things (append (inv-organs inv) (filter (lambda (it) (not (armor? it))) (inv-items inv)))))
        (let loop ((ts things) (stacks '()))
          (cond ((null? ts) (reverse stacks))
                ((assoc (car ts) stacks) (loop (cdr ts) stacks))
                (else (loop (cdr ts) (cons (cons (car ts) (carried-count g (car ts))) stacks)))))))

    ;; Drops one of the selected row's thing, or all of them.
    (define (drop-selected! g all?)
      (let* ((rows (row-count g))
             (thing (and (> rows 0) (game-row-item g (modulo (game-inv-index g) rows)))))
        (when thing
          (game-drop-item! g thing (if all? (carried-count g thing) 1))
          (%inv-index-set! g (clamp (game-inv-index g) 0 (max 0 (- (row-count g) 1)))))))

    (define (row-count g)
      (case (game-inv-tab g)
        ((armor) (length (game-armor-entries g)))
        ((weapons) (length (game-weapons g)))
        ((potions) (+ 1 (length (game-brewed-potions g))))
        ((misc) (length (game-misc-stacks g)))
        (else 0)))

    (define (remove-at xs idx)
      (let loop ((ls xs) (i 0) (acc '()))
        (cond ((null? ls) (reverse acc))
              ((= i idx) (append (reverse acc) (cdr ls)))
              (else (loop (cdr ls) (+ i 1) (cons (car ls) acc))))))

    (define (game-brewable-organs g)
      (filter organ->alchemical-id (game-organs g)))

    (define (game-alchemy-slot-1 g)
      (let ((os (game-brewable-organs g)))
        (if (null? os)
            #f
            (list-ref os (modulo (%alchemy-idx-1 g) (length os))))))

    (define (game-alchemy-slot-2 g)
      (let ((os (game-brewable-organs g)))
        (if (< (length os) 2)
            #f
            (let* ((i1 (modulo (%alchemy-idx-1 g) (length os)))
                   (rest (remove-at os i1)))
              (list-ref rest (modulo (%alchemy-idx-2 g) (length rest)))))))

    (define (game-brew-potion! g . opts)
      (let* ((o1 (if (pair? opts) (car opts) (game-alchemy-slot-1 g)))
             (o2 (if (and (pair? opts) (pair? (cdr opts)))
                     (cadr opts)
                     (game-alchemy-slot-2 g)))
             (alc1 (and o1 (organ->alchemical-id o1)))
             (alc2 (and o2 (organ->alchemical-id o2))))
        (cond
          ((or (not o1) (not o2))
           (say! g "Select two brewable organs first.")
           #f)
          ((or (not alc1) (not alc2))
           (say! g "Those parts cannot be distilled.")
           #f)
          ((not (has-organ-bag? (game-organs g) (list o1 o2)))
           (say! g "You do not have both organs in your pouch.")
           #f)
          (else
           (let ((inv (game-inventory g)))
             (inv-remove-organ! inv o1)
             (inv-remove-organ! inv o2)
             (%alchemy-idx-1-set! g 0)
             (%alchemy-idx-2-set! g 0)
             (let ((pot (brew-organ-potion (game-character g) alc1 alc2 (%rng g))))
               (if pot
                   (begin
                     (inv-add-potion! inv pot)
                     (exercise-and-tell! g 'alchemy 12)
                     (say! g (string-append "Brewed " (potion-name pot) "!"))
                     pot)
                   (begin
                     (exercise-and-tell! g 'alchemy 4)
                     (say! g "The organs bubble wildly and fizzle into ash.")
                     #f))))))))

    (define (resolve-brewed-potion inv ref)
      (cond ((potion? ref) ref)
            ((exact-integer? ref)
             (let ((ps (inv-potions inv)))
               (if (and (>= ref 0) (< ref (length ps)))
                   (list-ref ps ref)
                   #f)))
            ((string? ref)
             (let loop ((ps (inv-potions inv)))
               (cond ((null? ps) #f)
                     ((string=? (potion-name (car ps)) ref) (car ps))
                     (else (loop (cdr ps))))))
            (else #f)))

    (define (apply-potion-effect! g eff)
      (let ((c (game-character g))
            (eid (car eff))
            (mag (cadr eff))
            (dur (list-ref eff 2)))
        (case eid
          ((restore-health) (heal! c mag))
          ((restore-magicka)
           (character-magicka-set! c (min (max-magicka c) (+ (character-magicka c) mag))))
          ((restore-fatigue)
           (character-fatigue-set! c (min (max-fatigue c) (+ (character-fatigue c) mag))))
          ((detect-horrors night-eye)
           (%detect-time-set! g (max (game-detect-time g) (+ 10.0 dur))))
          ((chameleon)
           (%veil-time-set! g (max (game-veil-time g) (+ 8.0 dur))))
          ((shield-ward resist-poison cure-blight)
           (%shield-time-set! g (max (game-shield-time g) (+ 10.0 dur)))
           (%shield-bonus-set! g (max (game-shield-bonus g) mag)))
          ((fortify-strength fortify-blade fortify-endurance)
           (%fortify-time-set! g (max (game-fortify-time g) (+ 10.0 dur)))
           (%fortify-bonus-set! g (max (game-fortify-bonus g) mag)))
          ((fortify-jump feather fortify-speed)
           (%vault-time-set! g (max (game-vault-time g) (+ 4.0 (min 8.0 dur))))
           (%vault-vz-set! g (max (%vault-vz g) 1.6)))
          (else #f))))

    (define (apply-potion-side-effect! g se)
      (let ((c (game-character g))
            (se-id (car se))
            (sev (cadr se))
            (dur (list-ref se 2)))
        (%side-effect-time-set! g (max (game-side-effect-time g) (+ 6.0 dur)))
        (%active-side-effect-set! g se-id)
        (case se-id
          ((caustic-sting)
           (character-health-set! c (max 1 (- (character-health c)
                                              (resist-damage c (min 6 (max 1 (quotient sev 2))) '(poison)))))
           (say! g "Side effect: Caustic Sting sears your throat!"))
          ((ravenous-hunger)
           (spend-fatigue! c (min 15 sev))
           (say! g "Side effect: Ravenous Hunger gnaws at your belly!"))
          ((chattering-teeth)
           (say! g "Side effect: Chattering Teeth rattle a haunted polka!"))
          ((double-vision)
           (say! g "Side effect: Double Vision splits every candle into twins!"))
          ((stiff-joints)
           (spend-fatigue! c (min 10 sev))
           (say! g "Side effect: Stiff Joints creak like crypt hinges!"))
          ((phantom-whispers)
           (%murmur-time-set! g (max (game-murmur-time g) 0.45))
           (say! g "Side effect: Phantom Whispers gossip in your ears!"))
          ((brittle-skin)
           (say! g "Side effect: Brittle Skin tingles like dried parchment!"))
          ((ringing-ears)
           (say! g "Side effect: Ringing Ears echo a sunken bell!"))
          ((vertigo)
           (say! g "Side effect: Vertigo tilts the moor underfoot!"))
          ((lead-sluggishness)
           (say! g "Side effect: Lead Sluggishness weighs down your boots!"))
          (else
           (say! g (string-append "Side effect: " (title-words se-id) " stirs beneath your ribs."))))))

    (define (game-drink-brewed-potion! g ref)
      (let* ((inv (game-inventory g))
             (pot (resolve-brewed-potion inv ref)))
        (if (not pot)
            #f
            (let ((removed (inv-remove-potion! inv pot)))
              (if (not removed)
                  #f
                  (begin
                    (for-each (lambda (eff) (apply-potion-effect! g eff))
                              (potion-effects removed))
                    (say! g (string-append "You drink " (potion-name removed) "."))
                    (let ((sides (potion-side-effects removed)))
                      (for-each (lambda (se) (apply-potion-side-effect! g se)) sides)
                      (when (pair? sides)
                        (%active-side-effect-set! g (caar sides))))
                    removed))))))

    (define (select-tab! g tab)
      (%list-top-set! g #f)
      (%offer-set! g #f)
      (if (memq (game-state g) '(graft chest))
          (begin
            (%graft-tab-set! g tab)
            (%sell-index-set! g 0))
          (begin
            (%inv-tab-set! g tab)
            (%inv-index-set! g 0)
            (%alchemy-row-set! g 0))))

    (define (select-row! g i)
      (case (game-state g)
        ((dialogue) (%dialogue-index-set! g i))
        ((arrest) (%dialogue-index-set! g i))
        ((chest) (%sell-index-set! g i))
        ((levelup) (%levelup-index-set! g i))
        ((quest-site)
         (%site-index-set! g i)
         (%site-picked-set! g #t))
        ((spellmake) (%spellmake-row-set! g i))
        ((enchant) (%enchant-row-set! g i))
        ((graft)
         (%offer-set! g #f)
         (case (game-graft-tab g)
           ((graft) (%graft-row-set! g i))
           ((shop) (%shop-index-set! g i))
           ((armor) (%armor-shop-index-set! g i))
           (else (%sell-index-set! g i))))
        ((inventory)
         (if (eq? (game-inv-tab g) 'alchemy)
             (%alchemy-row-set! g i)
             (%inv-index-set! g i)))))

    (define (inv-tab-next tab)
      (case tab
        ((armor) 'weapons)
        ((weapons) 'potions)
        ((potions) 'misc)
        ((misc) 'alchemy)
        (else 'armor)))

    (define (inventory-key! g key)
      (case key
        ((escape i) (set-state! g 'explore))
        ((tab) (select-tab! g (inv-tab-next (game-inv-tab g))))
        ((x) (drop-selected! g #f))
        ((r) (drop-selected! g #t))
        (else
         (case (game-inv-tab g)
           ((armor)
            (let* ((entries (game-armor-entries g))
                   (n (length entries)))
              (when (> n 0)
                (case key
                  ((up w) (%inv-index-set! g (cycle (game-inv-index g) -1 n)))
                  ((down s) (%inv-index-set! g (cycle (game-inv-index g) 1 n)))
                  ((return space e)
                   (let* ((idx (modulo (game-inv-index g) n))
                          (entry (list-ref entries idx))
                          (a (cdr entry)))
                     (if (eq? (car entry) 'equipped)
                         (game-unequip-slot! g (armor-slot a))
                         (game-equip-armor! g a))
                     (let ((n2 (length (game-armor-entries g))))
                       (%inv-index-set! g (if (> n2 0) (clamp idx 0 (- n2 1)) 0)))))))))
           ((weapons)
            (let* ((ws (game-weapons g))
                   (n (length ws)))
              (when (> n 0)
                (case key
                  ((up w) (%inv-index-set! g (cycle (game-inv-index g) -1 n)))
                  ((down s) (%inv-index-set! g (cycle (game-inv-index g) 1 n)))
                  ((return space e)
                   (let ((w (list-ref ws (modulo (game-inv-index g) n))))
                     (game-equip-weapon! g w)
                     (say! g (string-append "Equipped " (weapon-name w) "."))))))))
           ((potions)
            (let* ((ps (game-brewed-potions g))
                   (n (+ 1 (length ps))))
              (case key
                ((up w) (%inv-index-set! g (cycle (game-inv-index g) -1 n)))
                ((down s) (%inv-index-set! g (cycle (game-inv-index g) 1 n)))
                ((return space e)
                 (let ((idx (modulo (game-inv-index g) n)))
                   (if (= idx 0)
                       (quaff! g)
                       (begin
                         (game-drink-brewed-potion! g (- idx 1))
                         (let ((n2 (+ 1 (length (game-brewed-potions g)))))
                           (%inv-index-set! g (clamp idx 0 (- n2 1)))))))))))
           ((misc)
            (let ((n (row-count g)))
              (when (> n 0)
                (case key
                  ((up w) (%inv-index-set! g (cycle (game-inv-index g) -1 n)))
                  ((down s) (%inv-index-set! g (cycle (game-inv-index g) 1 n)))
                  ((return space e)
                   (let ((thing (game-row-item g (modulo (game-inv-index g) n))))
                     (cond ((arrow? thing) (game-ready-arrow! g thing))
                           ((book? thing) (read-book! g thing)))))))))
           ((alchemy)
            (let ((os (game-brewable-organs g)))
              (case key
                ((up w down s) (%alchemy-row-set! g (cycle (game-alchemy-row g) 1 2)))
                ((left a)
                 (if (= (game-alchemy-row g) 0)
                     (when (> (length os) 0)
                       (%alchemy-idx-1-set! g (cycle (%alchemy-idx-1 g) -1 (length os))))
                     (when (> (length os) 1)
                       (%alchemy-idx-2-set! g (cycle (%alchemy-idx-2 g) -1 (- (length os) 1))))))
                ((right d)
                 (if (= (game-alchemy-row g) 0)
                     (when (> (length os) 0)
                       (%alchemy-idx-1-set! g (cycle (%alchemy-idx-1 g) 1 (length os))))
                     (when (> (length os) 1)
                       (%alchemy-idx-2-set! g (cycle (%alchemy-idx-2 g) 1 (- (length os) 1))))))
                ((return space e) (game-brew-potion! g)))))))))

    ;; Opens a book. The first reading of one that teaches a skill raises it by a point.
    (define (read-book! g book)
      (let ((id (cdr (assq 'id book))) (skill (book-skill book)))
        (%reading-set! g book)
        (set-state! g 'book)
        (when (and skill (not (memq id (%read g))))
          (%read-set! g (cons id (%read g)))
          (exercise-and-tell! g skill (skill-needed (game-character g) skill)))))

    ;; The paper doll. An item is a thing from (ashmoor items).

    (define (item-at xs i) (and (< -1 i (length xs)) (list-ref xs i)))

    ;; The item on the i-th row of the open tab, or #f.
    (define (game-row-item g i)
      (case (game-inv-tab g)
        ((armor) (let ((entry (item-at (game-armor-entries g) i))) (and entry (cdr entry))))
        ((weapons) (item-at (game-weapons g) i))
        ((potions) (if (= i 0) 'mending (item-at (game-brewed-potions g) (- i 1))))
        ((misc) (let ((stack (item-at (game-misc-stacks g) i))) (and stack (car stack))))
        (else #f)))

    ;; What fills an equipment slot, or #f.
    (define (game-worn-item g slot)
      (if (eq? slot 'weapon)
          (game-weapon g)
          (let ((hit (assq slot (inv-equipped (game-inventory g))))) (and hit (cdr hit)))))

    ;; What the item would replace, or #f.
    (define (game-compared-item g item)
      (cond ((armor? item) (game-worn-item g (armor-slot item)))
            ((weapon? item) (game-weapon g))
            (else #f)))

    ;; Rows of (label text delta quality). delta is the change from what is
    ;; equipped, or #f for equipped items and potions; quality is 1 for a gain, -1
    ;; for a loss, else 0.
    (define (game-item-stats g item)
      (let ((old (game-compared-item g item)))
        (item-stats item old
                    (and old (same-thing? item old)))))

    (define (item-stats item old equipped?)
      (define (row label text value better)
        (let ((delta (and (not equipped?) (hundredths (- (value item) (if old (value old) 0))))))
          (list label text delta
                (cond ((or (not delta) (= delta 0)) 0) ((> (* better delta) 0) 1) (else -1)))))
      (define (number-row label value better) (row label (number->string (hundredths (value item))) value better))
      (define (range-row label range)
        (let ((r (range item)))
          (row label (string-append (number->string (car r)) "-" (number->string (cdr r)))
               (lambda (w) (/ (+ (car (range w)) (cdr (range w))) 2)) 1)))
      (define (effect-rows effects)
        (map (lambda (e)
               (list (title-words (car e))
                     (string-append (number->string (cadr e))
                                    (if (> (list-ref e 2) 0)
                                        (string-append ", " (number->string (list-ref e 2)) "s")
                                        ""))
                     #f 0))
             effects))
      ;; Only once something is worn, and only for what is enchanted.
      (define (condition-rows)
        (let ((percent (lambda (it) (- 100 (exact (round (* 100 (/ (gear-wear it) (gear-durability it)))))))))
          (if (or (> (gear-wear item) 0) (and old (> (gear-wear old) 0)))
              (list (row "Condition" (string-append (number->string (percent item)) "%") percent 1))
              '())))
      (define (enchantment-rows)
        (let ((e (gear-enchant item)))
          (if e
              (list (list (enchantment-title (enchantment-effect e))
                          (string-append (number->string (enchantment-magnitude e)) ", " (number->string (enchantment-charges e))
                                         "/" (number->string (enchantment-most e)) " charges")
                          #f 0))
              '())))
      (cond
        ((armor? item)
         (append
           (list (number-row "Armor" armor-base-rating 1))
           (if (or (> (armor-block-bonus item) 0) (and old (> (armor-block-bonus old) 0)))
               (list (row "Block" (string-append "+" (number->string (armor-block-bonus item)))
                          armor-block-bonus 1))
               '())
           (list (number-row "Weight" armor-weight -1))
           (condition-rows)
           (enchantment-rows)))
        ((weapon? item)
         (append
           (list (range-row "Chop" weapon-chop-range)
                 (range-row "Slash" weapon-slash-range)
                 (range-row "Thrust" weapon-thrust-range)
                 (number-row "Reach" weapon-reach 1)
                 (number-row "Speed" weapon-speed 1)
                 (number-row "Weight" weapon-weight -1))
           (condition-rows)
           (enchantment-rows)
           (map (lambda (trait) (list "Trait" (title-words trait) #f 0)) (weapon-traits item))))
        ((potion? item)
         (append (effect-rows (potion-effects item))
                 (map (lambda (r) (cons (string-append "Side: " (car r)) (cdr r)))
                      (effect-rows (potion-side-effects item)))))
        ((eq? item 'mending) (list (list "Restores" "30 health" #f 0)))
        (else
         (append
           (if (arrow? item)
               (cons (list "Damage" (string-append "+" (number->string (arrow-damage item))) #f 0)
                     (map (lambda (trait) (list "Trait" (title-words trait) #f 0)) (arrow-traits item)))
               '())
           (list (list "Weight" (number->string (hundredths (thing-weight item))) #f 0)
                 (list "Value" (number->string (thing-value item)) #f 0))))))

    (define (hundredths v)
      (let ((r (/ (round (* 100 v)) 100)))
        (if (= r (round r)) (exact (round r)) (inexact r))))

    ;; Opens the tab of the item worn in a slot and selects it.
    (define (select-worn! g slot)
      (let ((item (game-worn-item g slot)) (tab (if (eq? slot 'weapon) 'weapons 'armor)))
        (when item
          (unless (eq? tab (game-inv-tab g)) (select-tab! g tab))
          (let loop ((i 0))
            (cond ((not (game-row-item g i)))
                  ((eq? (game-row-item g i) item) (%inv-index-set! g i))
                  (else (loop (+ i 1))))))))

    ;; Puts the selected item on, or drinks it. Unlike ENTER, never takes it off.
    (define (wear-selected! g)
      (let ((item (game-row-item g (game-inv-index g))))
        (cond ((armor? item) (game-equip-armor! g item))
              (item (inventory-key! g 'return)))))

    ;; Combat always needs a weapon, so only armor comes off.
    (define (take-off! g slot)
      (if (eq? slot 'weapon)
          (say! g "You will not walk the moor empty-handed.")
          (game-unequip-slot! g slot)))

    ;; Spellmaking. The draft is a list of 1 to 4 valid effects.
    ;; Rows are the name, each effect, "add effect" while there is room, and "craft".

    (define spellmake-max-effects 4)
    (define spellmake-name-limit 24)

    (define (game-spellmake-row-kind g)
      (let ((row (game-spellmake-row g))
            (n (length (game-spellmake-effects g))))
        (cond ((= row 0) 'name)
              ((<= row n) 'effect)
              ((and (= row (+ n 1)) (< n spellmake-max-effects)) 'add)
              (else 'craft))))

    (define (spellmake-row-count g)
      (let ((n (length (game-spellmake-effects g))))
        (+ n (if (< n spellmake-max-effects) 3 2))))

    (define (game-spellmake-naming? g)
      (and (eq? (game-state g) 'spellmake) (= (game-spellmake-row g) 0)))

    ;; The nearest valid effect to the one asked for.
    (define (fit-effect id mag dur range)
      (let ((spec (find-effect-spec id)))
        (make-spell-effect id
                           (clamp mag (effect-spec-min-magnitude spec) (effect-spec-max-magnitude spec))
                           (clamp dur (effect-spec-min-duration spec) (effect-spec-max-duration spec))
                           (if (memq range (effect-spec-ranges spec))
                               range
                               (car (effect-spec-ranges spec))))))

    ;; Steps through the catalog past effects the draft already uses.
    (define (unused-effect-id g id delta)
      (let ((used (map spell-effect-id (game-spellmake-effects g))))
        (let loop ((id id))
          (if (memq id used)
              (loop (step-in (map effect-spec-id effect-catalog) id delta))
              id))))

    (define (find-known-spell g name)
      (let loop ((ss (game-spells g)))
        (cond ((null? ss) #f)
              ((string=? (magic-spell-name (car ss)) name) (car ss))
              (else (loop (cdr ss))))))

    (define (default-spell-name g)
      (let ((base "Barnaby's Hex"))
        (let loop ((n 1))
          (let ((name (if (= n 1) base (string-append base " " (number->string n)))))
            (if (find-known-spell g name) (loop (+ n 1)) name)))))

    (define (open-spellmake! g)
      (%spellmake-name-set! g (default-spell-name g))
      (%spellmake-effects-set! g (list (fit-effect (effect-spec-id (car effect-catalog)) 5 5 'self)))
      (%spellmake-row-set! g 1)
      (%spellmake-field-set! g 'effect)
      (%spellmake-note-set! g "")
      (set-state! g 'spellmake))

    (define (game-spellmake-preview g)
      (let ((name (game-spellmake-name g)))
        (craft-custom-spell (if (string=? name "") "Unnamed" name) (game-spellmake-effects g))))

    (define (spell-price g spell)
      (buying-price g (service-provider g 'open-spellmake) (magic-spell-value spell)))

    (define (game-spellmake-price g) (spell-price g (game-spellmake-preview g)))

    (define (blank? str)
      (let loop ((cs (string->list str)))
        (or (null? cs) (and (char=? (car cs) #\space) (loop (cdr cs))))))

    ;; Buys a spell and selects it. Returns the spell, or #f after saying why not.
    (define (game-craft-spell! g name effects)
      (define (refuse text)
        (%spellmake-note-set! g text)
        (say! g text)
        #f)
      (cond
        ((blank? name) (refuse "A spell needs a name."))
        ((find-known-spell g name)
         (refuse (string-append "You already know a spell called " name ".")))
        (else
         (let* ((spell (craft-custom-spell name effects))
                (price (spell-price g spell))
                (c (game-character g)))
           (if (< (character-gold c) price)
               (refuse (string-append "You need " (number->string price) " marks for " name "."))
               (begin
                 (character-gold-set! c (- (character-gold c) price))
                 (%custom-spells-set! g (append (%custom-spells g) (list spell)))
                 (%spell-index-set! g (- (length (game-spells g)) 1))
                 (exercise-and-tell! g 'mercantile 8)
                 (say! g (string-append "Learned " name " for " (number->string price) " marks."))
                 spell))))))

    ;; Changes the selected field: numbers by step, choices one at a time.
    (define (tune-spellmake! g delta step)
      (let* ((i (- (game-spellmake-row g) 1))
             (effects (game-spellmake-effects g))
             (eff (list-ref effects i))
             (id (spell-effect-id eff))
             (mag (spell-effect-magnitude eff))
             (dur (spell-effect-duration eff))
             (range (spell-effect-range eff))
             (tuned (case (game-spellmake-field g)
                      ((effect) (fit-effect (unused-effect-id g id delta) mag dur range))
                      ((magnitude) (fit-effect id (+ mag (* delta step)) dur range))
                      ((duration) (fit-effect id mag (+ dur (* delta step)) range))
                      (else (fit-effect id mag dur
                                        (step-in (effect-spec-ranges (find-effect-spec id))
                                                  range delta))))))
        (%spellmake-effects-set! g (append (take-n effects i)
                                           (list tuned)
                                           (list-tail effects (+ i 1))))))

    (define (remove-spellmake-effect! g)
      (let ((effects (game-spellmake-effects g)))
        (if (null? (cdr effects))
            (%spellmake-note-set! g "A spell needs at least one effect.")
            (let ((left (remove-at effects (- (game-spellmake-row g) 1))))
              (%spellmake-effects-set! g left)
              (%spellmake-row-set! g (min (game-spellmake-row g) (length left)))))))

    (define (spellmake-key! g key)
      (let ((kind (game-spellmake-row-kind g))
            (move! (lambda (delta)
                     (%spellmake-row-set! g (cycle (game-spellmake-row g) delta
                                                   (spellmake-row-count g))))))
        (%spellmake-note-set! g "")
        (case key
          ((escape) (set-state! g 'explore))
          ((up) (move! -1))
          ((down) (move! 1))
          (else
           (if (eq? kind 'name)
               (let ((name (game-spellmake-name g)))
                 (cond ((char? key)
                        (%spellmake-name-set! g (type-name name key spellmake-name-limit)))
                       ((memq key '(return tab)) (move! 1))
                       ((and (eq? key 'backspace) (not (string=? name "")))
                        (%spellmake-name-set! g (substring name 0 (- (string-length name) 1))))))
               (case key
                 ((w) (move! -1))
                 ((s) (move! 1))
                 ((return space e)
                  (case kind
                    ((effect) (move! 1))
                    ((add)
                     (%spellmake-effects-set!
                       g
                       (append (game-spellmake-effects g)
                               (list (fit-effect
                                       (unused-effect-id g (effect-spec-id (car effect-catalog)) 1)
                                       5 5 'self))))
                     (%spellmake-field-set! g 'effect))
                    (else
                     (when (game-craft-spell! g (game-spellmake-name g) (game-spellmake-effects g))
                       (set-state! g 'explore)))))
                 (else
                  (when (eq? kind 'effect)
                    (case key
                      ((left a) (tune-spellmake! g -1 1))
                      ((right d) (tune-spellmake! g 1 1))
                      ((prev-spell) (tune-spellmake! g -1 10))
                      ((next-spell) (tune-spellmake! g 1 10))
                      ((tab)
                       (%spellmake-field-set! g (step-in '(effect magnitude duration range)
                                                          (game-spellmake-field g) 1)))
                      ((backspace x) (remove-spellmake-effect! g)))))))))))

    ;; Grafting & weapon shop

    (define (category-default category)
      (case category
        ((hilt) 'brass-shrine)
        ((edge) 'ash-iron)
        (else 'none)))

    (define (game-available-organs g category)
      (let ((fallback (category-default category)))
        (let loop ((os (game-organs g)) (acc '()))
          (cond ((null? os)
                 (append (reverse acc) (list fallback)))
                (else
                 (let* ((id (car os))
                        (part (find-organ-part id)))
                   (if (and part
                            (eq? (organ-part-category part) category)
                            (not (eq? id fallback))
                            (not (memq id acc)))
                       (loop (cdr os) (cons id acc))
                       (loop (cdr os) acc))))))))

    (define (safe-list-ref xs idx)
      (list-ref xs (modulo idx (length xs))))

    (define (game-graft-preview g)
      (let ((base (safe-list-ref game-graft-bases (game-graft-base-index g)))
            (hilt (safe-list-ref (game-available-organs g 'hilt) (game-graft-hilt-index g)))
            (edge (safe-list-ref (game-available-organs g 'edge) (game-graft-edge-index g)))
            (cat  (safe-list-ref (game-available-organs g 'catalyst) (game-graft-catalyst-index g))))
        (graft-weapon base hilt edge cat)))

    ;; Rows of (label graft-text delta quality equipped-text) for the graft being
    ;; built: its numbers, then its skill with the character's level in it. Always
    ;; compares the numbers, even when both weapons share an ID.
    (define (game-graft-comparison g)
      (let* ((new (game-graft-preview g)) (old (game-weapon g))
             (level (lambda (w) (character-skill (game-character g) (weapon-skill w))))
             (skill-text (lambda (w)
                           (string-append (title-words (weapon-skill w)) " "
                                          (number->string (level w)))))
             (delta (- (level new) (level old))))
        (append
          (let loop ((news (item-stats new old #f)) (olds (item-stats old old #t)))
            (if (or (null? news) (not (list-ref (car news) 2))) ; traits have no delta
                '()
                (cons (append (car news) (list (cadr (car olds))))
                      (loop (cdr news) (cdr olds)))))
          (list (list "Skill" (skill-text new) delta
                      (cond ((> delta 0) 1) ((< delta 0) -1) (else 0))
                      (skill-text old))))))

    (define (game-add-organ! g organ-id)
      (when (or (find-organ-part organ-id) (organ->alchemical-id organ-id))
        (inv-add-organ! (game-inventory g) organ-id)))

    (define (add-weapon-and-equip! g w)
      (let* ((inv (game-inventory g))
             (existing (owned-weapon g w))
             (target (or existing w))
             (cur (assq 'weapon (inv-equipped inv))))
        (unless existing
          (inv-add-weapon! inv target)
          (%weapons-set! g (append (game-weapons g) (list target))))
        (unless (and cur (eq? (cdr cur) target))
          (inv-equip! inv 'weapon target))
        (%charge-set! g 0.0)
        (%weapon-set! g target)))

    (define (game-equip-weapon! g weapon-or-id)
      (let ((target (cond ((weapon? weapon-or-id) weapon-or-id)
                          ((symbol? weapon-or-id) (owned-weapon g weapon-or-id))
                          (else #f))))
        (when target
          (add-weapon-and-equip! g target)
          #t)))

    ;; Draws the next weapon, passing over copies of the same one.
    (define (cycle-weapon! g)
      (let ((ws (let loop ((ws (game-weapons g)) (acc '()))
                  (cond ((null? ws) (reverse acc))
                        ((pair? (filter (lambda (w) (same-thing? w (car ws))) acc)) (loop (cdr ws) acc))
                        (else (loop (cdr ws) (cons (car ws) acc)))))))
        (when (> (length ws) 1)
          (let* ((idx (let loop ((ls ws) (i 0))
                        (cond ((null? ls) 0)
                              ((same-thing? (car ls) (game-weapon g)) i)
                              (else (loop (cdr ls) (+ i 1))))))
                 (next (list-ref ws (modulo (+ idx 1) (length ws)))))
            (game-equip-weapon! g next)
            (say! g (string-append "Equipped " (weapon-name next) "."))))))

    (define (has-organ-bag? bag ids)
      (let loop ((ids ids) (bag bag))
        (cond ((null? ids) #t)
              ((memq (car ids) bag)
               (loop (cdr ids) (remove-eq (car ids) bag)))
              (else #f))))

    (define (game-graft! g base hilt edge catalyst)
      (let ((needed (filter (lambda (id) (not (memq id mundane-parts)))
                            (list hilt edge catalyst))))
        (cond
          ((null? needed)
           (say! g "Bring at least one harvested organ to graft.")
           #f)
          ((not (has-organ-bag? (game-organs g) needed))
           (say! g "You do not have those organs in your pouch.")
           #f)
          (else
           (let ((w (graft-weapon base hilt edge catalyst))
                 (inv (game-inventory g)))
             (for-each (lambda (id) (inv-remove-organ! inv id)) needed)
             (add-weapon-and-equip! g w)
             (exercise-and-tell! g 'grafting 12)
             (%graft-hilt-index-set! g 0)
             (%graft-edge-index-set! g 0)
             (%graft-catalyst-index-set! g 0)
             (emit-cue! g 'graft)
             (say! g (string-append (npc-title (game-merchant g)) " grafts " (weapon-name w) "."))
             w)))))

    (define (game-buy-weapon! g weapon-or-id . offer)
      (let* ((w (cond ((weapon? weapon-or-id) weapon-or-id)
                      ((symbol? weapon-or-id) (find-weapon weapon-or-id))
                      (else #f)))
             (c (game-character g)))
        (cond
          ((not w) #f)
          (else
           (let ((price (if (pair? offer) (car offer) (game-weapon-price g w))))
             (if (< (character-gold c) price)
                 (begin
                   (say! g (string-append "You need " (number->string price)
                                          " marks for " (weapon-name w) "."))
                   #f)
                 (begin
                   (character-gold-set! c (- (character-gold c) price))
                   (add-weapon-and-equip! g w)
                   (exercise-and-tell! g 'mercantile 8)
                   (say! g (string-append "Bought and equipped " (weapon-name w)
                                          " for " (number->string price) " marks."))
                   w)))))))

    ;; Buys a bundle of arrows. Returns the arrow, or #f.
    (define (game-buy-arrows! g arrow . offer)
      (let ((c (game-character g))
            (price (if (pair? offer) (car offer) (game-stock-price g arrow)))
            (bundle (stack-name arrow arrow-bundle)))
        (if (< (character-gold c) price)
            (begin
              (say! g (string-append "You need " (number->string price) " marks for " bundle "."))
              #f)
            (begin
              (character-gold-set! c (- (character-gold c) price))
              (game-carry! g arrow arrow-bundle)
              (exercise-and-tell! g 'mercantile 2)
              (say! g (string-append "Bought " bundle " for " (number->string price) " marks."))
              arrow))))

    (define (cycle-graft-row! g delta)
      (case (game-graft-row g)
        ((0) (%graft-base-index-set! g (cycle (game-graft-base-index g) delta (length game-graft-bases))))
        ((1) (%graft-hilt-index-set! g (cycle (game-graft-hilt-index g) delta (length (game-available-organs g 'hilt)))))
        ((2) (%graft-edge-index-set! g (cycle (game-graft-edge-index g) delta (length (game-available-organs g 'edge)))))
        (else (%graft-catalyst-index-set! g (cycle (game-graft-catalyst-index g) delta (length (game-available-organs g 'catalyst)))))))

    (define (haggle-key! g key)
      (case key
        ((left a) (haggle! g -1))
        ((right d) (haggle! g 1))))

    (define (graft-tab-next tab)
      (case tab
        ((graft) 'shop)
        ((shop) 'armor)
        ((armor) 'sell)
        ((sell) 'repair) ; whose keys are in (ashmoor game_gear)
        (else 'graft)))

    (define (graft-key! g key)
      (when (memq key '(up down w s)) (%offer-set! g #f)) ; the next item has its own price
      (case key
        ((escape) (set-state! g 'explore))
        ((tab) (unless (game-fence g) (select-tab! g (graft-tab-next (game-graft-tab g)))))
        (else
         (case (game-graft-tab g)
           ((graft)
            (case key
              ((up w) (%graft-row-set! g (cycle (game-graft-row g) -1 4)))
              ((down s) (%graft-row-set! g (cycle (game-graft-row g) 1 4)))
              ((left a) (cycle-graft-row! g -1))
              ((right d) (cycle-graft-row! g 1))
              ((return space e)
               (let ((base (safe-list-ref game-graft-bases (game-graft-base-index g)))
                     (hilt (safe-list-ref (game-available-organs g 'hilt) (game-graft-hilt-index g)))
                     (edge (safe-list-ref (game-available-organs g 'edge) (game-graft-edge-index g)))
                     (cat  (safe-list-ref (game-available-organs g 'catalyst) (game-graft-catalyst-index g))))
                 (game-graft! g base hilt edge cat)))))
           ((shop)
            (case key
              ((up w) (%shop-index-set! g (cycle (game-shop-index g) -1 (length (game-shop-stock g)))))
              ((down s) (%shop-index-set! g (cycle (game-shop-index g) 1 (length (game-shop-stock g)))))
              ((return space e)
               (let ((item (list-ref (game-shop-stock g) (game-shop-index g))))
                 (close-deal! g (lambda (offer)
                                  ((if (arrow? item) game-buy-arrows! game-buy-weapon!) g item offer)))))
              (else (haggle-key! g key))))
           ((armor)
            (case key
              ((up w) (%armor-shop-index-set! g (cycle (game-armor-shop-index g) -1 (length armor-catalog))))
              ((down s) (%armor-shop-index-set! g (cycle (game-armor-shop-index g) 1 (length armor-catalog))))
              ((return space e)
               (close-deal! g (lambda (offer)
                                (game-buy-armor! g (list-ref armor-catalog (game-armor-shop-index g)) offer))))
              (else (haggle-key! g key))))
           ((sell)
            (let* ((entries (game-sell-entries g))
                   (n (length entries)))
              (when (> n 0)
                (case key
                  ((up w) (%sell-index-set! g (cycle (game-sell-index g) -1 n)))
                  ((down s) (%sell-index-set! g (cycle (game-sell-index g) 1 n)))
                  ((return space e)
                   (let* ((idx (modulo (game-sell-index g) n))
                          (entry (list-ref entries idx)))
                     (unless (refuse-stolen! g (cdr entry)) ; before any haggling
                       (close-deal! g (lambda (offer)
                                        ((case (car entry)
                                           ((organ) game-sell-organ!)
                                           ((weapon) game-sell-weapon!)
                                           (else game-sell-item!))
                                         g (cdr entry) offer))))
                     (let ((n2 (length (game-sell-entries g))))
                       (%sell-index-set! g (if (> n2 0) (clamp idx 0 (- n2 1)) 0)))))
                  (else (haggle-key! g key))))))))))

    (define (quaff! g)
      (if (> (game-potions g) 0)
          (begin
            (%potions-set! g (- (game-potions g) 1))
            (heal! (game-character g) 30)
            (say! g "You drink a potion of mending."))
          (say! g "You have no potions.")))))
