;; Versioned, validated s-expression saves for Ashmoor.
;; Pure serialization helpers work headless; file I/O targets $HOME/.ashmoor-save.scm.
(define-library (ashmoor save)
  (export save-version
          make-save-data save-data?
          save-data-version save-data-seed save-data-location
          save-data-x save-data-y save-data-angle save-data-hours
          save-data-character save-data-inventory save-data-organs
          save-data-weapons save-data-mark save-data-quest-stage
          save-data-journal save-data-kills save-data-potions
          save-data-reliquary? save-data-crypts save-data-people save-data-shifting?
          save->sexp sexp->save
          save-path write-save-file! read-save-file
          flags->runs runs->flags!)
  (import (scheme base) (scheme file) (scheme inexact) (scheme process-context)
          (scheme read) (scheme write) (ashmoor gear) (ashmoor place) (only (ashmoor moor) moor-entities) (only (komodo world) entity-x entity-y))
  (begin
    (define save-version 7)
    (define save-tag 'ashmoor-save)
    (define save-filename ".ashmoor-save.scm")

    (define-record-type <save-data>
      (%make-save-data version seed location x y angle hours
                       character inventory organs weapons mark
                       quest-stage journal kills potions reliquary? crypts people shifting?)
      save-data?
      (version save-data-version)
      (seed save-data-seed)
      (location save-data-location)
      (x save-data-x)
      (y save-data-y)
      (angle save-data-angle)
      (hours save-data-hours)
      (character save-data-character)
      (inventory save-data-inventory)
      (organs save-data-organs)
      (weapons save-data-weapons)
      (mark save-data-mark)
      (quest-stage save-data-quest-stage)
      (journal save-data-journal)
      (kills save-data-kills)
      (potions save-data-potions)
      (reliquary? save-data-reliquary?)
      (crypts save-data-crypts)
      (people save-data-people)
      (shifting? save-data-shifting?)) ; every dungeon is generated from the seed

    (define (make-save-data seed location x y angle hours
                            character inventory organs weapons mark
                            quest-stage journal kills potions reliquary? crypts people shifting?)
      (%make-save-data save-version seed location x y angle hours
                       character inventory organs weapons mark
                       quest-stage journal kills potions reliquary? crypts people shifting?))

    ;; Validation primitives

    (define (all? pred xs)
      (cond ((null? xs) #t)
            ((not (pair? xs)) #f)
            ((pred (car xs)) (all? pred (cdr xs)))
            (else #f)))

    (define (finite-real? x)
      (and (real? x) (finite? x)))

    (define (nonneg-real? x)
      (and (finite-real? x) (>= x 0)))

    (define (pos-real? x)
      (and (finite-real? x) (> x 0)))

    (define (nonneg-int? x)
      (and (exact-integer? x) (>= x 0)))

    (define (pos-int? x)
      (and (exact-integer? x) (>= x 1)))

    (define (nonempty-string? x)
      (and (string? x) (> (string-length x) 0)))

    (define (symbol-list? xs)
      (and (list? xs) (all? symbol? xs)))

    (define (valid-alist? xs)
      (and (list? xs)
           (let loop ((rest xs) (seen '()))
             (cond ((null? rest) #t)
                   ((not (pair? (car rest))) #f)
                   (else
                    (let ((k (caar rest)))
                      (and (symbol? k)
                           (not (memq k seen))
                           (loop (cdr rest) (cons k seen)))))))))

    (define (alist-ref alist key)
      (let ((p (assq key alist)))
        (and p (cdr p))))

    (define (alist-has? alist key)
      (and (assq key alist) #t))

    (define (alist-keys-valid? xs required allowed)
      (and (valid-alist? xs)
           (all? (lambda (k) (alist-has? xs k)) required)
           (let ((valid (append required allowed)))
             (all? (lambda (entry) (memq (car entry) valid)) xs))))

    (define (valid-bounded-int-alist? xs lo hi nonempty?)
      (and (valid-alist? xs)
           (or (not nonempty?) (pair? xs))
           (all? (lambda (entry)
                   (let ((v (cdr entry)))
                     (and (exact-integer? v) (<= lo v hi))))
                 xs)))

    (define (valid-damage-range? r)
      (and (pair? r)
           (exact-integer? (car r))
           (exact-integer? (cdr r))
           (>= (car r) 1)
           (<= (car r) (cdr r))))

    ;; Field validators

    (define custom-class-keys '(name desc majors minors favored specialization))

    (define (valid-class? c)
      (cond ((nonempty-string? c) #t)
            ((alist-keys-valid? c custom-class-keys '())
             (and (nonempty-string? (alist-ref c 'name))
                  (string? (alist-ref c 'desc))
                  (let ((majors (alist-ref c 'majors))
                        (minors (alist-ref c 'minors))
                        (favored (alist-ref c 'favored)))
                    (and (symbol-list? majors) (pair? majors)
                         (symbol-list? minors) (pair? minors)
                         (symbol-list? favored) (= (length favored) 2)))
                  (symbol? (alist-ref c 'specialization))))
            (else #f)))

    (define (valid-spell-effect? eff)
      (and (list? eff)
           (= (length eff) 4)
           (symbol? (car eff))
           (nonneg-int? (cadr eff))
           (nonneg-int? (list-ref eff 2))
           (symbol? (list-ref eff 3))))

    (define (valid-spell? sp)
      (cond ((nonempty-string? sp) #t)
            ((alist-keys-valid? sp '(name effects) '(desc school cost value))
             (and (nonempty-string? (alist-ref sp 'name))
                  (let ((effects (alist-ref sp 'effects)))
                    (and (list? effects) (pair? effects) (all? valid-spell-effect? effects)))
                  (or (not (alist-has? sp 'desc)) (string? (alist-ref sp 'desc)))
                  (or (not (alist-has? sp 'school)) (symbol? (alist-ref sp 'school)))
                  (or (not (alist-has? sp 'cost)) (nonneg-int? (alist-ref sp 'cost)))
                  (or (not (alist-has? sp 'value)) (nonneg-int? (alist-ref sp 'value)))))
            (else #f)))

    (define character-required-keys
      '(race birthsign class level attributes skills
             max-health health max-magicka magicka max-fatigue fatigue gold))

    (define character-optional-keys
      '(skill-xp level-progress increases spells traits factions blessed-at topics dispositions standings arrow stolen bounties found gathered read supplies chests))

    (define (valid-character? ch)
      (and (alist-keys-valid? ch character-required-keys character-optional-keys)
           (symbol? (alist-ref ch 'race))
           (symbol? (alist-ref ch 'birthsign))
           (valid-class? (alist-ref ch 'class))
           (pos-int? (alist-ref ch 'level))
           (valid-bounded-int-alist? (alist-ref ch 'attributes) 1 100 #t)
           (valid-bounded-int-alist? (alist-ref ch 'skills) 0 100 #t)
           (let ((mh (alist-ref ch 'max-health))
                 (h (alist-ref ch 'health))
                 (mm (alist-ref ch 'max-magicka))
                 (m (alist-ref ch 'magicka))
                 (mf (alist-ref ch 'max-fatigue))
                 (f (alist-ref ch 'fatigue)))
             (and (pos-real? mh) (nonneg-real? h) (<= h mh)
                  (nonneg-real? mm) (nonneg-real? m) (<= m mm)
                  (nonneg-real? mf) (nonneg-real? f) (<= f mf)))
           (nonneg-int? (alist-ref ch 'gold))
           (or (not (alist-has? ch 'skill-xp))
               (let ((xp (alist-ref ch 'skill-xp)))
                 (and (valid-alist? xp) (all? (lambda (e) (nonneg-real? (cdr e))) xp))))
           (or (not (alist-has? ch 'level-progress))
               (nonneg-int? (alist-ref ch 'level-progress)))
           (or (not (alist-has? ch 'increases))
               (let ((inc (alist-ref ch 'increases)))
                 (and (valid-alist? inc) (all? (lambda (e) (nonneg-int? (cdr e))) inc))))
           (or (not (alist-has? ch 'traits))
               (symbol-list? (alist-ref ch 'traits)))
           (or (not (alist-has? ch 'factions))
               (let ((fac (alist-ref ch 'factions)))
                 (and (valid-alist? fac) (all? (lambda (e) (nonneg-int? (cdr e))) fac))))
           (or (not (alist-ref ch 'blessed-at)) ; absent, or #f when never blessed
               (nonneg-real? (alist-ref ch 'blessed-at)))
           (or (not (alist-has? ch 'topics)) ; absent before topics were learned
               (symbol-list? (alist-ref ch 'topics)))
           (or (not (alist-has? ch 'dispositions)) ; absent before persuasion
               (valid-bounded-int-alist? (alist-ref ch 'dispositions) -100 100 #f))
           (or (not (alist-has? ch 'standings)) ; absent before species kept count
               (valid-bounded-int-alist? (alist-ref ch 'standings) -100 100 #f))
           (or (not (alist-has? ch 'found)) ; absent before the moor had places to find
               (all? pos-int? (alist-ref ch 'found)))
           (or (not (alist-has? ch 'read)) ; absent before books
               (symbol-list? (alist-ref ch 'read)))
           (or (not (alist-has? ch 'gathered)) ; absent before plants grew
               (all? (lambda (p) (and (pair? p) (pos-int? (car p)) (nonneg-real? (cdr p)))) (alist-ref ch 'gathered)))
           (or (not (alist-has? ch 'supplies)) ; this and the next absent before guild halls
               (all? (lambda (s) (and (pair? s) (list? (car s)) (= (length (car s)) 3) (nonneg-real? (cdr s))
                                      (pair? (car (car s))) (all? nonneg-int? (cdr (car s)))))
                     (alist-ref ch 'supplies)))
           (or (not (alist-has? ch 'chests))
               (let ((cs (alist-ref ch 'chests)))
                 (and (valid-alist? cs)
                      (all? (lambda (c) (and (list? (cdr c)) (all? valid-item? (cdr c)))) cs))))
           (or (not (alist-ref ch 'arrow)) ; absent before arrows ran out, or #f when none is picked
               (symbol? (alist-ref ch 'arrow)))
           (or (not (alist-has? ch 'stolen)) ; absent before theft
               (let ((marks (alist-ref ch 'stolen)))
                 (and (list? marks) (all? valid-stolen? marks))))
           (or (not (alist-has? ch 'bounties)) ; absent before bounties
               (let ((bs (alist-ref ch 'bounties)))
                 (and (list? bs) (all? (lambda (b) (and (pair? b) (pos-int? (car b)) (pos-int? (cdr b)))) bs)
                      (let once? ((bs bs))
                        (or (null? bs) (and (not (assv (car (car bs)) (cdr bs))) (once? (cdr bs))))))))
           (or (not (alist-has? ch 'spells))
               (let ((sp (alist-ref ch 'spells)))
                 (and (list? sp) (all? valid-spell? sp))))))

    (define inventory-optional-keys
      '(name kind count weight value slot equipped? armor-class rating charges wear enchant
             potency effects side-effects ingredients))

    ;; What a brewed potion is made of. v1 saves have none of these; an entry with
    ;; any of them must be a whole potion.
    (define potion-keys '(potency effects side-effects ingredients))

    (define (valid-potion-effect? eff)
      (and (list? eff)
           (= (length eff) 3)
           (symbol? (car eff))
           (nonneg-int? (cadr eff))
           (nonneg-int? (list-ref eff 2))))

    (define (valid-potion-fields? entry)
      (or (all? (lambda (k) (not (alist-has? entry k))) potion-keys)
          (and (all? (lambda (k) (alist-has? entry k)) (append '(name weight value) potion-keys))
               (nonneg-int? (alist-ref entry 'potency))
               (list? (alist-ref entry 'effects))
               (all? valid-potion-effect? (alist-ref entry 'effects))
               (list? (alist-ref entry 'side-effects))
               (all? valid-potion-effect? (alist-ref entry 'side-effects))
               (symbol-list? (alist-ref entry 'ingredients)))))

    (define (valid-inventory-entry? entry)
      (cond ((and (pair? entry) (symbol? (car entry)) (pos-int? (cdr entry))) #t)
            ((alist-keys-valid? entry '(id) inventory-optional-keys)
             (and (symbol? (alist-ref entry 'id))
                  (or (not (alist-has? entry 'name)) (nonempty-string? (alist-ref entry 'name)))
                  (or (not (alist-has? entry 'kind)) (symbol? (alist-ref entry 'kind)))
                  (or (not (alist-has? entry 'count)) (pos-int? (alist-ref entry 'count)))
                  (or (not (alist-has? entry 'weight)) (nonneg-real? (alist-ref entry 'weight)))
                  (or (not (alist-has? entry 'value)) (nonneg-int? (alist-ref entry 'value)))
                  (or (not (alist-has? entry 'slot))
                      (let ((s (alist-ref entry 'slot))) (or (not s) (symbol? s))))
                  (or (not (alist-has? entry 'equipped?)) (boolean? (alist-ref entry 'equipped?)))
                  (or (not (alist-has? entry 'armor-class)) (symbol? (alist-ref entry 'armor-class)))
                  (or (not (alist-has? entry 'rating)) (nonneg-real? (alist-ref entry 'rating)))
                  (or (not (alist-has? entry 'charges)) (nonneg-int? (alist-ref entry 'charges)))
                  (valid-gear? entry 'armor armor-durability)
                  (valid-potion-fields? entry)))
            (else #f)))

    ;; Wear and enchantment, which are absent from saves older than both.
    (define (valid-gear? entry kind durability)
      (and (or (not (alist-has? entry 'wear))
               (and (nonneg-int? (alist-ref entry 'wear)) (<= (alist-ref entry 'wear) durability)))
           (or (not (alist-has? entry 'enchant)) (valid-enchantment? (alist-ref entry 'enchant) kind))))

    (define (valid-inventory? inv)
      (and (list? inv) (all? valid-inventory-entry? inv)))

    (define (valid-organs? organs)
      (and (valid-alist? organs)
           (all? (lambda (entry) (pos-int? (cdr entry))) organs)))

    (define weapon-required-keys
      '(id name skill chop slash thrust reach speed weight value traits hilt edge catalyst))

    (define weapon-optional-keys '(equipped? wear enchant))

    (define (valid-weapon? w)
      (and (alist-keys-valid? w weapon-required-keys weapon-optional-keys)
           (symbol? (alist-ref w 'id))
           (nonempty-string? (alist-ref w 'name))
           (symbol? (alist-ref w 'skill))
           (valid-damage-range? (alist-ref w 'chop))
           (valid-damage-range? (alist-ref w 'slash))
           (valid-damage-range? (alist-ref w 'thrust))
           (pos-real? (alist-ref w 'reach))
           (pos-real? (alist-ref w 'speed))
           (nonneg-real? (alist-ref w 'weight))
           (nonneg-int? (alist-ref w 'value))
           (symbol-list? (alist-ref w 'traits))
           (symbol? (alist-ref w 'hilt))
           (symbol? (alist-ref w 'edge))
           (symbol? (alist-ref w 'catalyst))
           (valid-gear? w 'weapon weapon-durability)
           (or (not (alist-has? w 'equipped?)) (boolean? (alist-ref w 'equipped?)))))

    (define (valid-weapons? ws)
      (and (list? ws) (all? valid-weapon? ws)))

    (define (valid-mark? mark)
      (or (not mark)
          (and (alist-keys-valid? mark '(location x y angle) '())
               (location? (alist-ref mark 'location))
               (nonneg-real? (alist-ref mark 'x))
               (nonneg-real? (alist-ref mark 'y))
               (finite-real? (alist-ref mark 'angle)))))

    (define (valid-journal? journal)
      (and (list? journal)
           (all? (lambda (entry)
                   (and (pair? entry)
                        (nonneg-real? (car entry))
                        (nonempty-string? (cdr entry))))
                 journal)))

    ;; What differs from the level as its map or seed has it, as (location . alist).
    ;; Places in the open have them too.
    ;;   slain    (index x y harvested?), index into the level's creatures or the ID of one in the world file, then the IDs
    ;;            of arrows in the body, if any
    ;;   opened   (x y) cells of opened locks
    ;;   traps    (x y detected? disarmed? triggered?)
    ;;   secrets  (x y) cells of revealed secret walls
    ;;   items    everything lying there but what `taken` covers: (kind x y amount) on the floor, or
    ;;            (kind x y amount z thing) with its height and, for what is not gold,
    ;;            a mending potion, the reliquary, or a generated key, the thing as saved
    ;;            in the inventory or weapons, or an organ's symbol. What belongs to someone
    ;;            has the ID of that person or guild after it
    ;;   taken    IDs of world file entities that are gone. Those still in place are in no
    ;;            list, so they follow the file. Saves from before the file lack this field.
    ;;   explored alternating run lengths over the row-major automap, unexplored first
    (define crypt-keys '(slain opened traps secrets items explored))

    (define (row-of? . preds)
      (lambda (row)
        (and (list? row)
             (= (length row) (length preds))
             (let loop ((ps preds) (xs row))
               (or (null? ps)
                   (and ((car ps) (car xs)) (loop (cdr ps) (cdr xs))))))))

    (define valid-cell? (row-of? nonneg-int? nonneg-int?))
    ;; The same, with any number of arrow IDs after it.
    (define (row-with-arrows? . preds)
      (lambda (row)
        (and (list? row)
             (let loop ((ps preds) (xs row))
               (cond ((null? ps) (symbol-list? xs))
                     ((null? xs) #f)
                     (else (and ((car ps) (car xs)) (loop (cdr ps) (cdr xs)))))))))
    (define valid-slain? (row-with-arrows? nonneg-int? nonneg-real? nonneg-real? boolean?))
    (define valid-trap? (row-of? nonneg-int? nonneg-int? boolean? boolean? boolean?))
    (define (plain-kind? k) (memq k '(gold potion reliquary crypt-key)))
    (define valid-plain-item? (row-of? plain-kind? nonneg-real? nonneg-real? nonneg-int?))
    (define (anything? x) #t)
    (define valid-placed-item? (row-of? symbol? nonneg-real? nonneg-real? pos-int? nonneg-real? anything?))
    (define valid-owned-item? (row-of? symbol? nonneg-real? nonneg-real? pos-int? nonneg-real? anything? symbol?))

    ;; A stolen thing carried: (kind thing owner), with the thing as items have it.
    (define (valid-stolen? row)
      (and ((row-of? symbol? anything? symbol?) row)
           (valid-thing? (car row) (cadr row))))

    (define (valid-item? row)
      (or (valid-plain-item? row)
          (and (or (valid-placed-item? row) (valid-owned-item? row))
               (valid-thing? (car row) (list-ref row 5)))))

    (define (valid-thing? kind thing)
      (define (entry? ok-kind?)
        (and (list? thing) (valid-inventory-entry? thing) (ok-kind? (alist-ref thing 'kind))))
      (case kind
        ((gold potion reliquary crypt-key) (not thing))
        ((weapon) (valid-weapon? thing))
        ((armor) (entry? (lambda (k) (eq? k 'armor))))
        ((brew) (and (entry? (lambda (k) (eq? k 'brewed-potion))) (alist-has? thing 'effects)))
        ((organ) (symbol? thing))
        ((misc) (entry? (lambda (k) (not (memq k '(armor brewed-potion))))))
        (else #f)))

    (define (valid-crypts? crypts)
      (and (list? crypts)
           (let loop ((rest crypts) (seen '()))
             (or (null? rest)
                 (let ((entry (car rest)))
                   (and (pair? entry)
                        (location? (car entry))
                        (not (member (car entry) seen))
                        (let ((delta (cdr entry)))
                          (and (alist-keys-valid? delta crypt-keys '(taken))
                               (or (not (alist-has? delta 'taken)) (all? pos-int? (alist-ref delta 'taken)))
                               (all? valid-slain? (alist-ref delta 'slain))
                               (all? valid-cell? (alist-ref delta 'opened))
                               (all? valid-trap? (alist-ref delta 'traps))
                               (all? valid-cell? (alist-ref delta 'secrets))
                               (all? valid-item? (alist-ref delta 'items))
                               (all? nonneg-int? (alist-ref delta 'explored))))
                        (loop (cdr rest) (cons (car entry) seen))))))))

    ;; People as (id location x y angle health hostile? searched?), then
    ;; the IDs of arrows in them, if any. Only those that something has happened to are
    ;; listed. Anyone missing is as the world file and the table in (ashmoor people) have them.
    (define valid-person?
      (row-with-arrows? symbol? location? nonneg-real? nonneg-real? finite-real? nonneg-real?
                        boolean? boolean?))

    (define (valid-people? people)
      (and (list? people)
           (all? valid-person? people)
           (valid-alist? people))) ; no ID twice

    (define (valid-save-data? d)
      (and (save-data? d)
           (exact-integer? (save-data-version d))
           (= (save-data-version d) save-version)
           (nonneg-int? (save-data-seed d))
           (location? (save-data-location d))
           (nonneg-real? (save-data-x d))
           (nonneg-real? (save-data-y d))
           (finite-real? (save-data-angle d))
           (nonneg-real? (save-data-hours d))
           (valid-character? (save-data-character d))
           (valid-inventory? (save-data-inventory d))
           (valid-organs? (save-data-organs d))
           (valid-weapons? (save-data-weapons d))
           (valid-mark? (save-data-mark d))
           (nonneg-int? (save-data-quest-stage d))
           (valid-journal? (save-data-journal d))
           (nonneg-int? (save-data-kills d))
           (nonneg-int? (save-data-potions d))
           (boolean? (save-data-reliquary? d))
           (valid-crypts? (save-data-crypts d))
           (valid-people? (save-data-people d))
           (boolean? (save-data-shifting? d))))

    ;; S-expression conversion

    (define expected-envelope-keys
      '(version seed location x y angle hours
                character inventory organs weapons mark
                quest-stage journal kills potions reliquary? crypts people shifting?))

    (define (save->sexp data)
      (guard (e (#t #f))
        (if (valid-save-data? data)
            (list save-tag
                  (list 'version (save-data-version data))
                  (list 'seed (save-data-seed data))
                  (list 'location (save-data-location data))
                  (list 'x (save-data-x data))
                  (list 'y (save-data-y data))
                  (list 'angle (save-data-angle data))
                  (list 'hours (save-data-hours data))
                  (list 'character (save-data-character data))
                  (list 'inventory (save-data-inventory data))
                  (list 'organs (save-data-organs data))
                  (list 'weapons (save-data-weapons data))
                  (list 'mark (save-data-mark data))
                  (list 'quest-stage (save-data-quest-stage data))
                  (list 'journal (save-data-journal data))
                  (list 'kills (save-data-kills data))
                  (list 'potions (save-data-potions data))
                  (list 'reliquary? (save-data-reliquary? data))
                  (list 'crypts (save-data-crypts data))
                  (list 'people (save-data-people data))
                  (list 'shifting? (save-data-shifting? data)))
            #f)))

    (define (parse-envelope-fields fields)
      (let loop ((rest fields) (acc '()) (seen '()))
        (cond ((null? rest) (reverse acc))
              ((not (and (list? (car rest)) (= (length (car rest)) 2))) #f)
              (else
               (let ((k (caar rest)) (v (car (cdar rest))))
                 (if (and (symbol? k)
                          (memq k expected-envelope-keys)
                          (not (memq k seen)))
                     (loop (cdr rest) (cons (cons k v) acc) (cons k seen))
                     #f))))))

    ;; What versions 1 and 2 called each location. A name they did not know meant town.
    (define old-locations
      '((sunken-ossuary . 1) (vel-aruun-barrow . 1) (whispering-catacombs . 2) (abyssal-nave . 3)
        ("Sunken Ossuary" . 1) ("Vel Aruun Barrow" . 1) ("Whispering Catacombs" . 2)
        ("Abyssal Nave" . 3)))

    (define (old-depth->location depth)
      (if (= depth 0) '(cinderfell . 0) (cons 'vel-aruun (min depth 3))))

    ;; #f, which no version accepts, if name was never valid.
    (define (old-name->location name)
      (and (or (symbol? name) (nonempty-string? name))
           (let ((known (assoc name old-locations)))
             (old-depth->location (if known (cdr known) 0)))))

    (define (migrate-mark mark)
      (and mark
           (let ((depth (assq 'depth mark)))
             (let loop ((fields mark))
               (cond ((null? fields) '())
                     ((eq? (caar fields) 'depth) (loop (cdr fields)))
                     ((eq? (caar fields) 'location)
                      (cons (cons 'location
                                  (cond ((not depth) (old-name->location (cdar fields)))
                                        ((nonneg-int? (cdr depth)) (old-depth->location (cdr depth)))
                                        (else #f)))
                            (loop (cdr fields))))
                     (else (cons (car fields) (loop (cdr fields)))))))))

    ;; Tiles seen, as an automap keeps them and a save lists them

    (define block 64)
    (define blocks (list (make-bytevector block 0) (make-bytevector block 1)))

    ;; Bytes of 0 and 1 as alternating run lengths, starting with a run of 0. Whole blocks
    ;; are passed over at once, since a large map has millions of tiles.
    (define (flags->runs flags)
      (let ((n (bytevector-length flags)))
        (define (solid-block? i flag)
          (and (= 0 (modulo i block))
               (<= (+ i block) n)
               (equal? (bytevector-copy flags i (+ i block)) (list-ref blocks flag))))
        (let loop ((i 0) (flag 0) (start 0) (acc '()))
          (cond ((= i n) (reverse (cons (- n start) acc)))
                ((not (= flag (bytevector-u8-ref flags i))) (loop i (- 1 flag) i (cons (- i start) acc)))
                ((solid-block? i flag) (loop (+ i block) flag start acc))
                (else (loop (+ i 1) flag start acc))))))

    (define (runs->flags! runs flags)
      (let ((n (bytevector-length flags)))
        (let loop ((runs runs) (flag 0) (start 0))
          (when (pair? runs)
            (let ((end (min n (+ start (car runs)))))
              (bytevector-copy! flags start (make-bytevector (- end start) flag))
              (loop (cdr runs) (- 1 flag) end))))))

    ;; The outdoors has twice become part of a larger map: its old width and height, how far in from the corner
    ;; of the new map it is, and how many tiles square that is. These never change, wherever things move since.
    (define town->region '(24 18 100 100 256))      ; v6, from Cinderfell alone
    (define region->moor '(256 256 1088 1216 2560)) ; v7, from the region around it

    (define (move-outdoors fields version old-w old-h dx dy size)
      (define (outdoors? location) (equal? location '(cinderfell . 0)))
      ;; A row with its x at index i and its y after it.
      (define (move-row row i)
        (if (= i 0)
            (append (list (+ (car row) dx) (+ (cadr row) dy)) (cddr row))
            (cons (car row) (move-row (cdr row) (- i 1)))))
      (define (move-runs runs)
        (let ((old (make-bytevector (* old-w old-h) 0)) (new (make-bytevector (* size size) 0)))
          (runs->flags! runs old)
          (do ((y 0 (+ y 1))) ((= y old-h) (flags->runs new))
            (bytevector-copy! new (+ dx (* size (+ y dy))) old (* y old-w) (* (+ y 1) old-w)))))
      (define (move-xy alist)
        (map (lambda (f)
               (case (car f)
                 ((x) (cons 'x (+ (cdr f) dx)))
                 ((y) (cons 'y (+ (cdr f) dy)))
                 (else f)))
             alist))
      (map (lambda (f)
             (let ((v (cdr f)))
               (cons (car f)
                     (case (car f)
                       ((version) version)
                       ((mark) (if (and v (outdoors? (alist-ref v 'location))) (move-xy v) v))
                       ((people) (map (lambda (row) (if (outdoors? (cadr row)) (move-row row 2) row)) v))
                       ((crypts)
                        (map (lambda (level)
                               (if (outdoors? (car level))
                                   (cons (car level)
                                         (map (lambda (d)
                                                (case (car d)
                                                  ((items slain) (cons (car d) (map (lambda (row) (move-row row 1)) (cdr d))))
                                                  ((explored) (cons 'explored (move-runs (cdr d))))
                                                  (else d)))
                                              (cdr level)))
                                   level))
                             v))
                       (else v)))))
           (if (outdoors? (alist-ref fields 'location)) (move-xy fields) fields)))

    ;; Older fields become v7 fields, one version at a time; those of any other version pass
    ;; through. A v1 crypt forgets its changes, as it always did, and is generated afresh.
    ;; Before v3 there was one town and one barrow. A town position keeps its x and y, which
    ;; are then measured within Cinderfell. Before v4 nobody could be hurt, so nobody was saved.
    ;; Before v5 every dungeon came from the run's seed, and those runs keep theirs. v6 added
    ;; the region around Cinderfell, and v7 the rest of the moor.
    (define (migrate-fields fields)
      (case (alist-ref fields 'version)
        ((1) (upgrade fields 2 'crypts '()))
        ((2)
         (migrate-fields
           (map (lambda (f)
                  (cons (car f)
                        (case (car f)
                          ((version) 3)
                          ((location) (old-name->location (cdr f)))
                          ((mark) (migrate-mark (cdr f)))
                          ((crypts) (map (lambda (e) (cons (cons 'vel-aruun (car e)) (cdr e))) (cdr f)))
                          (else (cdr f)))))
                fields)))
        ((3) (upgrade fields 4 'people '()))
        ((4) (upgrade fields 5 'shifting? #t))
        ((5) (migrate-fields (apply move-outdoors fields 6 town->region)))
        ((6) (apply move-outdoors fields 7 region->moor))
        (else fields)))

    ;; A dungeon or building made in the editor can be gone by the time a save is loaded. The save
    ;; then forgets what happened there, and anyone in it is back at the start of the game.
    (define (forget-lost-places fields)
      (define (lost? location)
        (and (pair? location) (symbol? (car location)) (not (location? location))
             (let ((name (symbol->string (car location))))
               (or (starts-with? name "dungeon-") (starts-with? name "building-")))))
      (let ((start (car (moor-entities 'spawn))) (out? (lost? (alist-ref fields 'location))))
        (map (lambda (f)
               (let ((v (cdr f)))
                 (cons (car f)
                       (case (car f)
                         ((location) (if out? '(cinderfell . 0) v))
                         ((x) (if out? (entity-x start) v))
                         ((y) (if out? (entity-y start) v))
                         ((mark) (if (and (pair? v) (pair? (car v)) (alist-has? v 'location) (lost? (alist-ref v 'location))) #f v))
                         ((crypts) (if (list? v) (filter (lambda (level) (not (and (pair? level) (lost? (car level))))) v) v))
                         (else v)))))
             fields)))
    (define (starts-with? s part)
      (and (>= (string-length s) (string-length part)) (string=? part (substring s 0 (string-length part)))))
    (define (filter keep? xs)
      (cond ((null? xs) '()) ((keep? (car xs)) (cons (car xs) (filter keep? (cdr xs)))) (else (filter keep? (cdr xs)))))

    ;; Moves on to a version that added a field. A file that already has it is not of the
    ;; version it claims, and stays as it is, to be refused.
    (define (upgrade fields version key value)
      (if (alist-has? fields key)
          fields
          (migrate-fields
            (cons (cons key value)
                  (map (lambda (f) (if (eq? (car f) 'version) (cons 'version version) f)) fields)))))

    (define (sexp->save sexp)
      (guard (e (#t #f))
        (if (and (list? sexp) (pair? sexp) (eq? (car sexp) save-tag))
            (let* ((parsed (parse-envelope-fields (cdr sexp)))
                   (fields (and parsed (forget-lost-places (migrate-fields parsed)))))
              (if (and fields
                       (all? (lambda (k) (alist-has? fields k)) expected-envelope-keys))
                  (let ((data (%make-save-data
                                (alist-ref fields 'version)
                                (alist-ref fields 'seed)
                                (alist-ref fields 'location)
                                (alist-ref fields 'x)
                                (alist-ref fields 'y)
                                (alist-ref fields 'angle)
                                (alist-ref fields 'hours)
                                (alist-ref fields 'character)
                                (alist-ref fields 'inventory)
                                (alist-ref fields 'organs)
                                (alist-ref fields 'weapons)
                                (alist-ref fields 'mark)
                                (alist-ref fields 'quest-stage)
                                (alist-ref fields 'journal)
                                (alist-ref fields 'kills)
                                (alist-ref fields 'potions)
                                (alist-ref fields 'reliquary?)
                                (alist-ref fields 'crypts)
                                (alist-ref fields 'people)

                                (alist-ref fields 'shifting?))))
                    (and (valid-save-data? data) data))
                  #f))
            #f)))

    ;; File I/O
    ;; Verified in third_party/summa/include/summa/scheme/scheme.h: summa's (scheme file)
    ;; provides file-exists?, delete-file, and call-with-{input,output}-file, and does
    ;; not define rename-file. We stage writes to <path>.tmp, verify by reading back,
    ;; replace <path> only after verification passes, and clean up <path>.tmp.

    (define (save-path)
      (let ((home (get-environment-variable "HOME")))
        (if (and (string? home) (> (string-length home) 0))
            (if (char=? (string-ref home (- (string-length home) 1)) #\/)
                (string-append home save-filename)
                (string-append home "/" save-filename))
            #f)))

    (define (safe-delete-file! path)
      (guard (e (#t #f))
        (when (and (nonempty-string? path) (file-exists? path))
          (delete-file path)
          #t)))

    (define (read-save-file path)
      (guard (e (#t #f))
        (if (and (nonempty-string? path) (file-exists? path))
            (call-with-input-file path
              (lambda (port)
                (let ((datum (read port)))
                  (if (eof-object? datum)
                      #f
                      (let ((extra (read port)))
                        (if (eof-object? extra)
                            (sexp->save datum)
                            #f))))))
            #f)))

    (define (write-text-file! path text)
      (call-with-output-file path
        (lambda (port)
          (write-string text port)
          (flush-output-port port))))

    (define (write-save-file! path data)
      (let ((tmp-path (and (nonempty-string? path) (string-append path ".tmp"))))
        (guard (e (#t (when tmp-path (safe-delete-file! tmp-path)) #f))
          (let ((sexp (and tmp-path (save->sexp data))))
            (if (not sexp)
                #f
                (let* ((out (open-output-string))
                       ;; A save has no cycles, and looking for them is slow in a long one.
                       (_ (begin (write-simple sexp out) (newline out)))
                       (payload (get-output-string out)))
                  (write-text-file! tmp-path payload)
                  (if (not (read-save-file tmp-path))
                      (begin
                        (safe-delete-file! tmp-path)
                        #f)
                      (begin
                        (write-text-file! path payload)
                        (safe-delete-file! tmp-path)
                        #t))))))))))
