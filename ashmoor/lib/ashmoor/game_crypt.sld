;; Levels for (ashmoor game): the level record and what stands in it, creature and loot
;; scaling by tier, and seeded placement of stairs, secrets, locks, traps, and anchors.
(define-library (ashmoor game_crypt)
  (export make-lock-entry lock-entry? lock-entry-lock lock-entry-x lock-entry-y lock-entry-loot
          lock-entry-hours lock-entry-state shut-at? passage-locks make-trap-entry trap-entry?
          trap-entry-trap trap-entry-x trap-entry-y make-quest-site quest-site-quest quest-site-x
          quest-site-y game-site-choices make-level level-depth level-world
          level-items %level-items-set! level-item-grid level-creatures %level-creatures-set!
          level-creature-grid level-locks %level-locks-set! level-traps level-secrets
          level-down-spot level-anchors level-furniture make-item item-kind item-x item-y
          item-amount item-z item-thing item-id item-owner entity->item level-taken arrow-item crypt-key-id crypt-key-name crypt-key town-level start-levels build-crypt-level filter)
  (import (scheme base) (scheme cxr) (scheme inexact) (ashmoor rng) (ashmoor world)
          (ashmoor creature) (ashmoor grid) (ashmoor place) (ashmoor dungeon_interact) (ashmoor weapons)
          (ashmoor alchemy) (ashmoor items) (ashmoor moor)
          (only (komodo world) entity-id entity-kind entity-x entity-y entity-z entity-prop))
  (begin
    ;; A lock in its place. hours says when it holds until someone opens it: always, day, or
    ;; night, or never for a chest or barrel that was not locked to begin with.
    (define-record-type <lock-entry>
      (%make-lock-entry lock x y loot hours)
      lock-entry?
      (lock lock-entry-lock)
      (x lock-entry-x)
      (y lock-entry-y)
      (loot lock-entry-loot)
      (hours lock-entry-hours))

    (define (make-lock-entry lock x y loot . hours)
      (%make-lock-entry lock x y loot (if (pair? hours) (car hours) 'always)))

    ;; locked, closed when it takes no more than a hand to open, or open. hours is the
    ;; game's clock.
    (define (lock-entry-state le hours)
      (cond ((lock-opened? (lock-entry-lock le)) 'open)
            ((eq? (lock-entry-hours le) 'never) 'closed)
            ((shut-at? (lock-entry-hours le) hours) 'locked)
            (else 'open)))

    ;; Whether a lock that holds always, by day, or by night holds at this hour.
    (define (shut-at? when hours)
      (not (eq? when (if (day-hour? hours) 'night 'day))))

    ;; The locks on the passages whose outer end is at a location.
    (define (passage-locks location)
      (map (lambda (w)
             (let ((e (passage-outer w)) (l (passage-lock w)))
               (make-lock-entry (make-lock 'door (cadr l) (caddr l))
                                (+ (entrance-door-x e) 0.5) (+ (entrance-door-y e) 0.5) '() (car l))))
           (filter (lambda (w) (and (passage-lock w) (equal? (entrance-location (passage-outer w)) location)))
                   (apply append (map place-passages (places))))))

    (define-record-type <trap-entry>
      (make-trap-entry trap x y)
      trap-entry?
      (trap trap-entry-trap)
      (x trap-entry-x)
      (y trap-entry-y))

    ;; Where a faction quest is decided: its anchor's spot on the current level.
    (define-record-type <quest-site>
      (make-quest-site quest x y)
      quest-site?
      (quest quest-site-quest)
      (x quest-site-x)
      (y quest-site-y))

    (define game-site-choices '(burn spare harvest))

    ;; One level of a dungeon, one floor of an interior, or all of a town. Quests find their spots by name in
    ;; anchors, which is ((name x y) ...).
    (define-record-type <crypt-level>
      (%make-level depth world item-grid creatures creature-grid locks traps secrets down-spot anchors furniture)
      crypt-level?
      (depth level-depth)
      (world level-world)
      (item-grid level-item-grid %item-grid-set!)
      (creatures level-creatures %creatures-set!) ; in the order that saves number them
      (creature-grid level-creature-grid %creature-grid-set!)
      (locks level-locks %level-locks-set!)
      (traps level-traps %level-traps-set!)
      (secrets level-secrets %level-secrets-set!)
      (down-spot level-down-spot)
      (anchors level-anchors)
      (furniture level-furniture))

    ;; Something lying in the world. kind is weapon, armor, organ, brew, or misc for
    ;; amount copies of a thing (see (ashmoor items)); gold, potion, reliquary, and
    ;; crypt-key have no thing. A townsperson is an item too. z is the height it lies at.
    ;; id is that of its entity in the outdoor world file, or #f for anything else. owner is
    ;; the ID of the person or guild it belongs to, or #f.
    (define-record-type <item>
      (%make-item kind x y amount z thing id owner)
      item?
      (kind item-kind)
      (x item-x)
      (y item-y)
      (amount item-amount)
      (z item-z)
      (thing item-thing)
      (id item-id)
      (owner item-owner))

    (define (make-item kind x y amount . z+thing+id+owner)
      (let ((given (append z+thing+id+owner (list-tail '(0 #f #f #f) (length z+thing+id+owner)))))
        (%make-item kind x y amount (car given) (cadr given) (caddr given) (cadddr given))))

    (define (make-level depth world items creatures locks traps secrets down-spot anchors furniture)
      (%make-level depth world (grid-of world item-x item-y items)
                   creatures (grid-of world creature-x creature-y creatures)
                   locks traps secrets down-spot anchors furniture))

    (define (grid-of world x-of y-of things)
      (make-grid (world-w world) (world-h world) x-of y-of things))

    (define (level-items lvl) (grid-all (level-item-grid lvl)))

    (define (%level-items-set! lvl items)
      (%item-grid-set! lvl (grid-of (level-world lvl) item-x item-y items)))

    (define (%level-creatures-set! lvl creatures)
      (%creatures-set! lvl creatures)
      (%creature-grid-set! lvl (grid-of (level-world lvl) creature-x creature-y creatures)))

    ;; Placements

    (define (placements->items ps)
      (let loop ((ps ps) (acc '()))
        (cond ((null? ps) (reverse acc))
              ((memq (caar ps) '(reliquary gold potion))
               (let ((p (car ps)))
                 (loop (cdr ps)
                       (cons (make-item (car p) (cadr p) (caddr p)
                                        (if (pair? (cdddr p)) (car (cdddr p)) 1))
                             acc))))
              (else (loop (cdr ps) acc)))))

    (define rat-upgrade-pool '(rat gulp-hound gulp-hound sunken-thrall chitin-stalker))
    (define skeleton-upgrade-pool '(skeleton chitin-stalker lantern-maw pale-choirist ocular-sentinel mire-shoggoth))
    (define light-upgrade-pool '(rat gulp-hound skeleton sunken-thrall))

    (define (placements->creatures rng ps)
      ;; Collect raw creature placements preserving exact (x, y) coordinates.
      (let* ((raw (let loop ((ps ps) (acc '()))
                    (cond ((null? ps) (reverse acc))
                          ((assq (caar ps) creature-kinds)
                           (loop (cdr ps)
                                 (cons (list (caar ps) (cadar ps) (caddr (car ps))) acc)))
                          (else (loop (cdr ps) acc)))))
             (non-wight-count
               (let loop ((rs raw) (n 0))
                 (cond ((null? rs) n)
                       ((eq? (caar rs) 'wight) (loop (cdr rs) n))
                       (else (loop (cdr rs) (+ n 1))))))
             (kinds (let loop ((rs raw) (nw-idx 0) (acc '()))
                      (if (null? rs)
                          (reverse acc)
                          (let ((k (caar rs)))
                            (if (eq? k 'wight)
                                (loop (cdr rs) nw-idx (cons 'wight acc))
                                (let* ((last-nw? (= nw-idx (- non-wight-count 1)))
                                       (nk (cond
                                             (last-nw? (rng-pick! rng light-upgrade-pool))
                                             ((eq? k 'rat) (rng-pick! rng rat-upgrade-pool))
                                             ((eq? k 'skeleton) (rng-pick! rng skeleton-upgrade-pool))
                                             (else k))))
                                  (loop (cdr rs) (+ nw-idx 1) (cons nk acc))))))))
             (kinds-vec (list->vector kinds)))
        ;; Ensure at least one gulp-hound if >= 2 non-wight spawns.
        (let ((nw-indices (let loop ((i 0) (acc '()))
                            (cond ((= i (vector-length kinds-vec)) (reverse acc))
                                  ((eq? (vector-ref kinds-vec i) 'wight) (loop (+ i 1) acc))
                                  (else (loop (+ i 1) (cons i acc)))))))
          (when (and (>= (length nw-indices) 2)
                     (not (let loop ((is nw-indices))
                            (and (pair? is)
                                 (or (eq? (vector-ref kinds-vec (car is)) 'gulp-hound)
                                     (loop (cdr is)))))))
            (vector-set! kinds-vec (car nw-indices) 'gulp-hound)))
        (let loop ((rs raw) (i 0) (acc '()))
          (if (null? rs)
              (reverse acc)
              (loop (cdr rs) (+ i 1)
                    (cons (make-creature (vector-ref kinds-vec i)
                                         (cadar rs) (caddr (car rs)))
                          acc))))))

    (define (placements->tier-creatures rng tier theme ps)
      (let* ((pool (theme-creatures theme tier))
             (apex (car (reverse pool))))
        (let loop ((ps ps) (acc '()))
          (cond ((null? ps) (reverse acc))
                ((assq (caar ps) creature-kinds)
                 (let ((k (if (eq? (caar ps) 'wight) apex (rng-pick! rng pool))))
                   (loop (cdr ps)
                         (cons (make-creature k (cadar ps) (caddr (car ps))) acc))))
                (else (loop (cdr ps) acc))))))

    (define (placements->tier-items tier ps)
      (let ((scale (tier-loot-scale tier)))
        (let loop ((ps ps) (acc '()))
          (cond ((null? ps) (reverse acc))
                ((memq (caar ps) '(gold potion))
                 (let* ((p (car ps))
                        (raw-amt (if (pair? (cdddr p)) (car (cdddr p)) 1))
                        (amt (if (eq? (car p) 'gold)
                                 (max 1 (exact (round (* raw-amt scale))))
                                 raw-amt)))
                   (loop (cdr ps)
                         (cons (make-item (car p) (cadr p) (caddr p) amt) acc))))
                (else (loop (cdr ps) acc))))))

    (define (cell-clear-of-entities? cx cy spawn-cx spawn-cy items creatures)
      (let ((px (+ cx 0.5)) (py (+ cy 0.5)))
        (and (or (not (= cx spawn-cx)) (not (= cy spawn-cy)))
             (>= (sqrt (+ (square (- px (+ spawn-cx 0.5)))
                          (square (- py (+ spawn-cy 0.5)))))
                 1.5)
             (let loop ((its items))
               (or (null? its)
                   (and (>= (sqrt (+ (square (- px (item-x (car its))))
                                     (square (- py (item-y (car its))))))
                            1.2)
                        (loop (cdr its)))))
             (let loop ((cs creatures))
               (or (null? cs)
                   (and (>= (sqrt (+ (square (- px (creature-x (car cs))))
                                     (square (- py (creature-y (car cs))))))
                            1.2)
                        (loop (cdr cs))))))))

    (define (wall-tile-replaceable? t)
      (or (= t tile:stone) (= t tile:moss)))

    (define (cell-key x y) (+ (* y 1000) x))

    (define (all? pred xs)
      (or (null? xs) (and (pred (car xs)) (all? pred (cdr xs)))))

    ;; A Crypt Key on the floor is a 'crypt-key item whose amount is its level's depth.
    ;; In the pack it is an alist entry whose id matches that level's locked door. Those of
    ;; Vel Aruun have no place in their IDs, from when it was the only dungeon.
    (define (crypt-key-id location)
      (string->symbol (string-append "crypt-key-"
                                     (if (eq? (car location) 'vel-aruun)
                                         ""
                                         (string-append (symbol->string (car location)) "-"))
                                     "d" (number->string (cdr location)))))

    (define (crypt-key-name location)
      (string-append (level-name location) " Crypt Key"))

    (define (crypt-key location)
      (list (cons 'id (crypt-key-id location))
            (cons 'name (crypt-key-name location))
            (cons 'kind 'key)
            (cons 'weight 0.1)))

    (define (tier-organs depth)
      (case depth
        ((1) '(gaping-maw rib-knuckle ichor-sac))
        ((2) '(serrated-mandible coiled-tendril chitin-shard vitreous-eye))
        (else '(vitreous-eye hollow-bell whispering-tendril pale-chitin))))

    ;; Weapons and armor left lying on each tier.
    (define (tier-gear depth)
      (case depth
        ((1) (append (map plain-weapon '(short-blade blunt spear))
                     (map find-armor '(moor-hide-cuirass moor-hide-shield))))
        ((2) (append (map find-weapon '(maw-hilt-dirk iron-claw-mace))
                     (map find-armor '(ash-scale-cuirass iron-plate-shield))))
        (else (append (map find-weapon '(whalers-bone-spear chitin-longblade))
                      (map find-armor '(iron-plate-cuirass pale-chitin-cuirass))))))

    (define (tier-arrows depth)
      (map find-arrow
           (case depth
             ((1) '(bone-arrow iron-arrow))
             ((2) '(iron-arrow fang-arrow bile-arrow))
             (else '(fang-arrow bile-arrow black-glass-arrow)))))

    ;; Furniture, and the things on it. Tables take things about their middle; shelves
    ;; stand (dx . dy) from the wall behind them and take things along it, board by board.

    (define (set-table x y things)
      (let loop ((ts things) (spots '((-0.2 . -0.1) (0.2 . -0.08) (0.0 . 0.12) (0.22 . 0.14))) (acc '()))
        (if (null? ts)
            (reverse acc)
            (loop (cdr ts) (cdr spots)
                  (cons (thing-item (car ts) (+ x (caar spots)) (+ y (cdar spots))
                                    (car (furnishing-heights 'table)))
                        acc)))))

    (define (stock-shelf x y dx dy things)
      (let ((boards (furnishing-heights 'shelf)))
        (let loop ((ts things) (i 0) (acc '()))
          (if (null? ts)
              (reverse acc)
              (let ((along (- (* 0.18 i) 0.27)))
                (loop (cdr ts) (+ i 1)
                      (cons (thing-item (car ts)
                                        (+ x (* 0.1 dx) (* along dy)) (+ y (* 0.1 dy) (* along dx))
                                        (list-ref boards (modulo i 2)))
                            acc)))))))

    (define (thing-item thing x y z)
      (make-item (thing-kind thing) x y 1 z thing))

    ;; An arrow come to rest, or #f for one lost over the edge of the map.
    (define (arrow-item w arrow x y z)
      (and (< 0 x (world-w w)) (< 0 y (world-h w))
           (thing-item arrow x y z)))

    ;; A loose thing or a plant of the world file, where that puts it. The floor is an exact 0.
    (define (entity->item e)
      (let* ((kind (entity-kind e))
             (thing (case kind ((plant) (entity-prop e 'id)) ((clutter) (find-clutter (entity-prop e 'id))) (else #f))))
        (make-item (if thing (thing-kind thing) kind) (entity-x e) (entity-y e) (or (entity-prop e 'amount) 1)
                   (if (= (entity-z e) 0) 0 (entity-z e)) thing (entity-id e)
                   (let ((owner (entity-prop e 'owner))) (and (not (memq owner '(#f none))) owner))))) ; only clutter has one

    (define (town-items) (map entity->item (moor-entities 'clutter 'plant 'gold 'potion)))

    (define (moor-chests)
      (map (lambda (e)
             (define (some kind n) (if (= n 0) '() (list (cons kind n))))
             (let ((level (entity-prop e 'level)) (armor (entity-prop e 'armor)))
               (make-lock-entry (make-lock 'chest (max 1 level)) (entity-x e) (entity-y e)
                                (append (some 'gold (entity-prop e 'gold)) (some 'potion (entity-prop e 'potions))
                                        (if (eq? armor 'none) '() (list (cons 'armor armor))))
                                (if (= level 0) 'never 'always))))
           (moor-entities 'chest)))

    (define (town-furniture)
      (map (lambda (e) (make-furnishing (entity-kind e) (entity-x e) (entity-y e)))
           (moor-entities 'shelf 'table 'signpost 'inscription 'campfire)))

    ;; The entity IDs of what the world file put on a level and someone has since taken.
    (define (level-taken lvl)
      (if (= (level-depth lvl) 0)
          (let ((left (filter (lambda (id) id) (map item-id (level-items lvl)))))
            (filter (lambda (id) (not (memv id left))) (map item-id (town-items))))
          '()))

    (define (tier-lock-loot depth rng)
      (let* ((scale (tier-loot-scale (tier-for-depth depth)))
             (gold (exact (round (* (rng-int! rng 20 45) scale))))
             (armors (case depth
                       ((1) '(moor-hide-helm moor-hide-greaves))
                       ((2) '(ash-scale-helm ash-scale-greaves ash-scale-shield))
                       (else '(pale-chitin-helm pale-chitin-greaves pale-chitin-shield))))
             (organ (rng-pick! rng (tier-organs depth)))
             (loot (list (cons 'gold gold) (cons 'organ organ))))
        (if (< (rng-float! rng) 0.55)
            (cons (cons 'potion 1) loot)
            (cons (cons 'armor (rng-pick! rng armors)) loot))))

    (define (secret-hint-for-index idx)
      (if (= idx 0)
          "The mortar shimmers like oil on swamp water, and a cold draft whispers through."
          "Scratch marks circle a loose keystone; faint humming leaks from the gap behind."))

    ;; Lays a theme's stone and patches of its ground.
    (define (dress! world theme rng)
      (let* ((tiles (world-tiles world)) (named (lambda (name) (and name (cdr (assq name theme-tiles)))))
             (wall (named (theme-wall theme))) (ground (named (theme-ground theme)))
             (around (lambda (i) (+ (quotient (modulo i (world-w world)) 3) (* 1000 (quotient i (* 3 (world-w world))))))))
        (let ((wet (make-vector 100 #f)))
          (when ground
            (do ((i 0 (+ i 1))) ((= i 100)) (vector-set! wet i (< (rng-float! rng) 0.45))))
          (do ((i 0 (+ i 1))) ((= i (bytevector-length tiles)))
            (let ((t (bytevector-u8-ref tiles i)))
              (cond ((and wall (= t tile:stone)) (bytevector-u8-set! tiles i wall))
                    ((and ground (= t tile:floor) (vector-ref wet (modulo (* 7 (around i)) 100)))
                     (bytevector-u8-set! tiles i ground))))))))
    (define theme-tiles (list (cons 'moss tile:moss) (cons 'cliff tile:cliff) (cons 'water tile:water) (cons 'marsh tile:marsh)))

    (define (decorate-crypt-level! location place world items creatures rng)
      (let* ((level (cdr location))
             (depth (location-danger location place)) ; sets the locks, traps, and loot
             (ww (world-w world))
             (wh (world-h world))
             (spawn-cx (exact (floor (world-spawn-x world))))
             (spawn-cy (exact (floor (world-spawn-y world))))
             (dist (flood-distances world spawn-cx spawn-cy))
             (used '())
             (mark-used! (lambda (x y) (set! used (cons (cell-key x y) used))))
             (used? (lambda (x y) (and (memv (cell-key x y) used) #t)))
             (floor-dist (lambda (x y)
                           (if (and (>= x 0) (>= y 0) (< x ww) (< y wh))
                               (vector-ref dist (+ x (* y ww)))
                               -1)))
             (dirs '((1 . 0) (-1 . 0) (0 . 1) (0 . -1)))
             (away-from-spawn? (lambda (x y)
                                 (>= (+ (abs (- x spawn-cx)) (abs (- y spawn-cy))) 2)))
             (find-wall-candidates
               (lambda (min-dist interior?)
                 (let yloop ((y (if interior? 1 0)) (acc '()))
                   (if (>= y (if interior? (- wh 1) wh))
                       acc
                       (yloop (+ y 1)
                              (let xloop ((x (if interior? 1 0)) (acc acc))
                                (if (>= x (if interior? (- ww 1) ww))
                                    acc
                                    (if (and (wall-tile-replaceable? (tile-at world x y))
                                             (not (used? x y))
                                             (away-from-spawn? x y))
                                        (let dloop ((ds dirs) (best #f) (best-d -1))
                                          (if (null? ds)
                                              (xloop (+ x 1)
                                                     (if best
                                                         (cons (list x y (car best) (cdr best) best-d) acc)
                                                         acc))
                                              (let* ((fx (+ x (caar ds)))
                                                     (fy (+ y (cdar ds)))
                                                     (d (floor-dist fx fy)))
                                                (if (and (>= d min-dist)
                                                         (not (used? fx fy))
                                                         (> d best-d))
                                                    (dloop (cdr ds) (cons fx fy) d)
                                                    (dloop (cdr ds) best best-d)))))
                                        (xloop (+ x 1) acc)))))))))
             (find-floor-candidates
               (lambda (min-dist)
                 (let yloop ((y 1) (acc '()))
                   (if (>= y (- wh 1))
                       acc
                       (yloop (+ y 1)
                              (let xloop ((x 1) (acc acc))
                                (if (>= x (- ww 1))
                                    acc
                                    (if (and (= (tile-at world x y) tile:floor)
                                             (>= (floor-dist x y) min-dist)
                                             (not (used? x y))
                                             (cell-clear-of-entities? x y spawn-cx spawn-cy items creatures))
                                        (xloop (+ x 1) (cons (cons x y) acc))
                                        (xloop (+ x 1) acc)))))))))
             ;; Unused reachable floor however crowded, else the spawn cell.
             (any-floor-candidates
               (lambda ()
                 (let loop ((i 0) (acc '()))
                   (if (= i (* ww wh))
                       (if (pair? acc) acc (list (cons spawn-cx spawn-cy)))
                       (let ((x (modulo i ww)) (y (quotient i ww)))
                         (loop (+ i 1)
                               (if (and (> (floor-dist x y) 0) (not (used? x y)))
                                   (cons (cons x y) acc)
                                   acc)))))))
             (down-spot #f)
             (secrets '())
             (locks '())
             (traps '()))
        ;; 1. Place tile:stairs-down on every level but the last in the deepest reachable alcove.
        (when (< level (place-depth-count place))
          (let ((cands (find-wall-candidates 2 #f)))
            (when (pair? cands)
              (let ((best (let loop ((cs (cdr cands)) (b (car cands)))
                            (cond ((null? cs) b)
                                  ((> (list-ref (car cs) 4) (list-ref b 4))
                                   (loop (cdr cs) (car cs)))
                                  (else (loop (cdr cs) b))))))
                (let ((wx (list-ref best 0)) (wy (list-ref best 1))
                      (fx (list-ref best 2)) (fy (list-ref best 3)))
                  (tile-set! world wx wy tile:stairs-down)
                  (mark-used! wx wy)
                  (mark-used! fx fy)
                  (set! down-spot (list wx wy fx fy (- fx wx) (- fy wy))))))))
        ;; 2. Place 1-2 secret illusion walls.
        (let* ((wall-cands (find-wall-candidates 2 #t))
               (target-secrets (min 2 (length wall-cands))))
          (let loop ((i 0) (pool wall-cands))
            (when (and (< i target-secrets) (pair? pool))
              (let* ((pick (rng-pick! rng pool))
                     (sx (list-ref pick 0))
                     (sy (list-ref pick 1))
                     (sw (make-secret-wall sx sy (secret-hint-for-index i))))
                (tile-set! world sx sy tile:secret)
                (mark-used! sx sy)
                (set! secrets (cons sw secrets))
                (loop (+ i 1)
                      (filter (lambda (c)
                                (and (not (used? (car c) (cadr c)))
                                     (>= (+ (abs (- (car c) sx))
                                            (abs (- (cadr c) sy)))
                                         3)))
                              pool))))))
        ;; 3. Place 1 locked door (replacing a solid stone/moss wall, so pathing is preserved).
        (let* ((lvl-lo (case depth ((1) 15) ((2) 30) (else 50)))
               (lvl-hi (case depth ((1) 35) ((2) 55) (else 75)))
               (door-cands (find-wall-candidates 2 #t)))
          (when (pair? door-cands)
            (let* ((pick (rng-pick! rng door-cands))
                   (dx (list-ref pick 0))
                   (dy (list-ref pick 1))
                   (lock (make-lock 'door (rng-int! rng lvl-lo lvl-hi) (crypt-key-id location)))
                   (loot (tier-lock-loot depth rng)))
              (tile-set! world dx dy tile:locked-door)
              (mark-used! dx dy)
              (set! locks (cons (make-lock-entry lock (+ dx 0.5) (+ dy 0.5) loot) locks)))))
        ;; 4. Place 2 locked chests on clear reachable floor cells.
        (let ((lvl-lo (case depth ((1) 15) ((2) 30) (else 50)))
              (lvl-hi (case depth ((1) 35) ((2) 55) (else 75))))
          (let loop ((i 0))
            (when (< i 2)
              (let ((cands (find-floor-candidates 2)))
                (when (pair? cands)
                  (let* ((p (rng-pick! rng cands))
                         (cx (car p)) (cy (cdr p))
                         (lock (make-lock 'chest (rng-int! rng lvl-lo lvl-hi)))
                         (loot (tier-lock-loot depth rng)))
                    (mark-used! cx cy)
                    (set! locks (cons (make-lock-entry lock (+ cx 0.5) (+ cy 0.5) loot) locks))
                    (loop (+ i 1))))))))
        ;; 5. Place 3-5 eldritch traps cycling all 3 trap kinds.
        (let ((trap-count (+ 2 depth))
              (t-lo (case depth ((1) 15) ((2) 35) (else 55)))
              (t-hi (case depth ((1) 30) ((2) 55) (else 80))))
          (let loop ((i 0))
            (when (< i trap-count)
              (let ((cands (let ((far (find-floor-candidates 3)))
                             (if (pair? far) far (find-floor-candidates 2)))))
                (when (pair? cands)
                  (let* ((p (rng-pick! rng cands))
                         (tx (car p)) (ty (cdr p))
                         (kind (list-ref trap-kinds (modulo i (length trap-kinds))))
                         (tr (make-trap kind (rng-int! rng t-lo t-hi))))
                    (mark-used! tx ty)
                    (set! traps (cons (make-trap-entry tr (+ tx 0.5) (+ ty 0.5)) traps))
                    (loop (+ i 1))))))))
        ;; 6. Anchor the shrines, preferring deep, open floor, then place the Crypt Key, and
        ;; last the furniture and loose things.
        ;; New rolls go last, so they never disturb the ones above.
        (let* ((pick-far-cell!
                 (lambda (spots)
                   (let* ((apart? (lambda (c)
                                    (all? (lambda (s)
                                            (>= (+ (abs (- (+ (car c) 0.5) (car s)))
                                                   (abs (- (+ (cdr c) 0.5) (cadr s))))
                                                5))
                                          spots)))
                          (cands (let try ((min-dists '(6 3 1)))
                                   (if (null? min-dists)
                                       (any-floor-candidates)
                                       (let ((cs (filter apart? (find-floor-candidates (car min-dists)))))
                                         (if (pair? cs) cs (try (cdr min-dists)))))))
                          (p (rng-pick! rng cands)))
                     (mark-used! (car p) (cdr p))
                     (list (+ (car p) 0.5) (+ (cdr p) 0.5)))))
               (shrine-1 (pick-far-cell! '()))
               (shrine-2 (pick-far-cell! (list shrine-1)))
               (key-spot (pick-far-cell! (list shrine-1 shrine-2)))
               (key (make-item 'crypt-key (car key-spot) (cadr key-spot) level))
               ;; The reliquary's pedestal stands in the middle of every boss room.
               (boss-room (cdr (assq 'reliquary (world-placements world))))
               (pick-cell! (lambda (fits?)
                             (let* ((cands (find-floor-candidates 2))
                                    (cands (if (pair? cands) cands (any-floor-candidates)))
                                    (fitting (filter fits? cands))
                                    (p (rng-pick! rng (if (pair? fitting) fitting cands))))
                               (mark-used! (car p) (cdr p))
                               p)))
               (wall-by (lambda (c) ; the side of a cell with a wall on it, or #f
                          (let loop ((ds dirs))
                            (cond ((null? ds) #f)
                                  ((wall-tile-replaceable?
                                     (tile-at world (+ (car c) (caar ds)) (+ (cdr c) (cdar ds))))
                                   (car ds))
                                  (else (loop (cdr ds)))))))
               (any-clutter (lambda (n)
                              (let loop ((i 0) (acc '()))
                                (if (= i n) acc (loop (+ i 1) (cons (rng-pick! rng clutter-catalog) acc))))))
               (on-floor (lambda (thing)
                           (let ((c (pick-cell! (lambda (c) #t))))
                             (thing-item thing (+ (car c) 0.5) (+ (cdr c) 0.5) 0))))
               (table-cell (pick-cell! (lambda (c) #t)))
               (table-x (+ (car table-cell) 0.5))
               (table-y (+ (cdr table-cell) 0.5))
               (on-table (set-table table-x table-y (any-clutter 3)))
               (shelf-cell (pick-cell! wall-by))
               (side (or (wall-by shelf-cell) '(0 . 1)))
               (shelf-x (+ (car shelf-cell) 0.5 (* 0.35 (car side))))
               (shelf-y (+ (cdr shelf-cell) 0.5 (* 0.35 (cdr side))))
               (on-shelf (stock-shelf shelf-x shelf-y (- (car side)) (- (cdr side)) (any-clutter 4)))
               (gear (on-floor (rng-pick! rng (tier-gear depth))))
               (organ (on-floor (rng-pick! rng (tier-organs depth))))
               (arrow-cell (pick-cell! (lambda (c) #t)))
               (arrows (make-item 'misc (+ (car arrow-cell) 0.5) (+ (cdr arrow-cell) 0.5)
                                  (rng-int! rng 4 9) 0 (rng-pick! rng (tier-arrows depth)))))
          (make-level level world
                      (append items on-table on-shelf (list gear organ key arrows)) creatures
                      (reverse locks) (reverse traps) (reverse secrets) down-spot
                      (list (cons 'boss-room boss-room)
                            (cons 'shrine-1 shrine-1)
                            (cons 'shrine-2 shrine-2))
                      (list (make-furnishing 'table table-x table-y)
                            (make-furnishing 'shelf shelf-x shelf-y))))))

    ;; What a seed makes of a level. (ashmoor game_map) loads a baked map instead in most runs.
    ;; ponytail: every dungeon shares Vel Aruun's tiers, which is enough to bake from.
    ;; The editor gives the place, since the game does not know of its changes yet.
    (define (build-crypt-level seed location . opt-place)
      (if (equal? location '(vel-aruun . 1))
          (first-level seed (make-rng seed))
          (let* ((place (if (pair? opt-place) (car opt-place) (find-place (car location))))
                 (theme (place-theme place))
                 (tier-rng (make-rng (+ (* seed 131) (* (cdr location) 4099) (* 7919 (dungeon-index (car location) place)))))
                 (tier (tier-for-depth (location-danger location place)))
                 (w (generate-dungeon tier-rng (tier-room-count tier) (level-name location place)))
                 (its (placements->tier-items tier (world-placements w)))
                 (crs (placements->tier-creatures tier-rng tier theme (world-placements w)))
                 (level (decorate-crypt-level! location place w its crs tier-rng)))
            (dress! w theme tier-rng)
            level)))

    ;; The barrow's first level, with Aruun and the reliquary.
    (define (first-level seed rng)
      (let* ((dungeon (generate-dungeon rng))
             (items (placements->items (world-placements dungeon)))
             (creatures (placements->creatures rng (world-placements dungeon))))
        (decorate-crypt-level! '(vel-aruun . 1) (find-place 'vel-aruun) dungeon items creatures
                               (make-rng (+ (* seed 31) 1013)))))

    (define (town-level)
      (make-level 0 (make-town) (town-items) (wild-creatures)
                  (append (passage-locks '(cinderfell . 0)) (moor-chests)) '() '() #f '() (town-furniture)))

    ;; The levels a run with generated dungeons begins with, as (location . level). rng is the
    ;; run's own: the barrow's first level comes from it, and play continues from where that
    ;; leaves it.
    (define (start-levels seed rng)
      (list (cons '(cinderfell . 0) (town-level))
            (cons '(vel-aruun . 1) (first-level seed rng))))

    (define (filter keep? xs)
      (let loop ((xs xs) (acc '()))
        (cond ((null? xs) (reverse acc))
              ((keep? (car xs)) (loop (cdr xs) (cons (car xs) acc)))
              (else (loop (cdr xs) acc)))))))
