;; Armor classes, equipment slots, inventory management, and Morrowind-style
;; organ-brewing alchemy with whimsical Lovecraftian side effects.
(define-library (ashmoor alchemy)
  (export
    ;; Armor catalog & formulas
    armor-classes armor-slots equipment-slots armor-catalog
    armor? find-armor armor-with armor-wear armor-enchant
    armor-id armor-name armor-class armor-slot
    armor-base-rating armor-weight armor-value armor-block-bonus armor-desc
    armor-set-rating armor-encumbrance equipped-block-bonus
    ;; Inventory record & operations
    make-inventory inventory?
    inv-items inv-organs inv-weapons inv-potions inv-equipped
    inv-add-organ! inv-remove-organ!
    inv-add-weapon! inv-remove-weapon!
    inv-add-potion! inv-remove-potion!
    inv-add-item! inv-remove-item! inv-replace!
    inv-equip! inv-unequip!
    inv-weight inv-capacity entry-weight
    ;; Organ-brewing alchemy
    alchemical-organs alchemical-plants organ-alchemical-props
    brew-chance brew-organ-potion organ-potion
    make-potion potion? potion-name potion-effects potion-side-effects
    potion-potency potion-value potion-weight potion-ingredients)
  (import (scheme base) (ashmoor character) (ashmoor gear) (ashmoor rng) (ashmoor weapons))
  (begin
    ;; Helpers (avoid (scheme cxr) beyond car/cdr/cadr/cddr/caar/cdar)

    (define (clamp v lo hi) (max lo (min hi v)))

    (define (filter keep? xs)
      (cond ((null? xs) '())
            ((keep? (car xs)) (cons (car xs) (filter keep? (cdr xs))))
            (else (filter keep? (cdr xs)))))

    (define (index-of-eq x xs)
      (let loop ((i 0) (xs xs))
        (cond ((null? xs) #f)
              ((eq? (car xs) x) i)
              (else (loop (+ i 1) (cdr xs))))))

    (define (dedupe-eq xs)
      (let loop ((xs xs) (acc '()))
        (cond ((null? xs) (reverse acc))
              ((memq (car xs) acc) (loop (cdr xs) acc))
              (else (loop (cdr xs) (cons (car xs) acc))))))

    ;; Safe alist lookup that ignores non-pair elements.
    (define (alist-ref key alist)
      (cond ((not (list? alist)) #f)
            (else
             (let loop ((xs alist))
               (cond ((null? xs) #f)
                     ((and (pair? (car xs)) (eq? (caar xs) key)) (car xs))
                     (else (loop (cdr xs))))))))

    (define (remove-first pred xs)
      (let loop ((xs xs) (acc '()))
        (cond ((null? xs) (values #f (reverse acc)))
              ((pred (car xs))
               (values (car xs) (append (reverse acc) (cdr xs))))
              (else (loop (cdr xs) (cons (car xs) acc))))))

    (define (sum-by f xs)
      (let loop ((xs xs) (total 0))
        (if (null? xs)
            total
            (loop (cdr xs) (+ total (f (car xs)))))))

    (define (assert-inventory inv)
      (when (not (inventory? inv))
        (error "expected an inventory record" inv)))

    (define (assert-character char)
      (when (not (character? char))
        (error "expected a character record" char)))

    ;; Armor catalog & formulas

    (define armor-classes '(light medium heavy chitin))
    (define armor-slots '(helm cuirass greaves shield))
    (define equipment-slots '(helm cuirass greaves shield weapon))

    (define-record-type <armor>
      (%make-armor id name class slot base-rating weight value block-bonus desc wear enchant)
      armor?
      (id armor-id)
      (name armor-base-name)
      (class armor-class)
      (slot armor-slot)
      (base-rating armor-base-rating)
      (weight armor-weight)
      (value armor-value)
      (block-bonus armor-block-bonus)
      (desc armor-desc)
      (wear armor-wear)        ; blows taken since it was whole, up to armor-durability
      (enchant armor-enchant)) ; see (ashmoor gear)

    (define (make-armor id name class slot base-rating weight value block-bonus desc)
      (%make-armor id name class slot base-rating weight value block-bonus desc 0 #f))

    ;; The same armor in another condition. As weapons do, armor never changes.
    (define (armor-with a wear enchant)
      (%make-armor (armor-id a) (armor-base-name a) (armor-class a) (armor-slot a) (armor-base-rating a)
                   (armor-weight a) (armor-value a) (armor-block-bonus a) (armor-desc a) wear enchant))

    (define (armor-name a) (enchanted-name (armor-base-name a) (armor-enchant a)))

    ;; What wear leaves of a rating or block bonus.
    (define (worn-down stat)
      (lambda (a) (* (stat a) (wear-factor (armor-wear a) armor-durability))))

    (define armor-catalog
      (list
        ;; Light: Moor-Hide (total rating 16, weight 13, value 120, block 8)
        (make-armor 'moor-hide-helm "Moor-Hide Hood" 'light 'helm 3 2 20 0
                    "Peat-tanned cowl stitched with sinew to keep cinder-flecks out of the collar.")
        (make-armor 'moor-hide-cuirass "Moor-Hide Jerkin" 'light 'cuirass 6 5 45 0
                    "Supple bog-leather laced tight for quiet steps across heather and stone.")
        (make-armor 'moor-hide-greaves "Moor-Hide Greaves" 'light 'greaves 4 3 30 0
                    "Waxed shin-wraps that shrug off brambles, ash-glass, and barrow rats.")
        (make-armor 'moor-hide-shield "Moor-Hide Buckler" 'light 'shield 3 3 25 8
                    "A light hoop of stretched moor-hide rimmed with blackened willow.")
        ;; Medium: Ash-Scale (total rating 28, weight 26, value 275, block 14)
        (make-armor 'ash-scale-helm "Ash-Scale Helm" 'medium 'helm 5 4 45 0
                    "Overlapping slate-toned scales hammered to shed falling sparks and stray blades.")
        (make-armor 'ash-scale-cuirass "Ash-Scale Cuirass" 'medium 'cuirass 11 10 110 0
                    "Rows of kiln-hardened scales riveted over boiled linen backing.")
        (make-armor 'ash-scale-greaves "Ash-Scale Greaves" 'medium 'greaves 7 6 65 0
                    "Linked scale leggings prized by road wardens who still want to run.")
        (make-armor 'ash-scale-shield "Ash-Scale Heater" 'medium 'shield 5 6 55 14
                    "A kite-curved warden's board faced in overlapping cinder-iron scales.")
        ;; Heavy: Iron-Plate (total rating 46, weight 52, value 555, block 22)
        (make-armor 'iron-plate-helm "Iron-Plate Greathelm" 'heavy 'helm 8 8 90 0
                    "A grim riveted bucket with narrow eye-slits that make whispers sound like bells.")
        (make-armor 'iron-plate-cuirass "Iron-Plate Cuirass" 'heavy 'cuirass 18 20 220 0
                    "Thick forged breast and back plates built to turn axe-chops and barrow-claws.")
        (make-armor 'iron-plate-greaves "Iron-Plate Greaves" 'heavy 'greaves 11 12 130 0
                    "Heavy articulated leg-iron that announces every footstep three halls away.")
        (make-armor 'iron-plate-shield "Iron-Plate Tower Shield" 'heavy 'shield 9 12 115 22
                    "A slab of hammered moor-iron broad enough to hide behind in a choir of horrors.")
        ;; Chitin: Pale-Chitin (total rating 35, weight 18, value 500, block 16)
        (make-armor 'pale-chitin-helm "Pale-Chitin Mask" 'chitin 'helm 6 3 85 0
                    "A chalk-white carapace brow-plate that stays faintly cool against the temples.")
        (make-armor 'pale-chitin-cuirass "Pale-Chitin Carapace" 'chitin 'cuirass 14 7 195 0
                    "Laminated plates peeled from a deep-crypt husk, impossibly light for their strength.")
        (make-armor 'pale-chitin-greaves "Pale-Chitin Greaves" 'chitin 'greaves 8 4 115 0
                    "Ridged ivory segments bound with tendon so they clack softly when you leap.")
        (make-armor 'pale-chitin-shield "Pale-Chitin Buckler-Shell" 'chitin 'shield 7 4 105 16
                    "A curved dome of fossil-hard shell etched with faint spiral ridges.")))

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

    (define (find-armor ref)
      (or (find-armor-maybe ref)
          (error "unknown armor" ref)))

    (define (armor-slot? sym)
      (and (memq sym armor-slots) #t))

    (define (equipment-slot? sym)
      (and (memq sym equipment-slots) #t))

    ;; Extracts <armor> records from an inventory, slot alist, or armor list.
    (define (equipped->armors equipped)
      (cond ((inventory? equipped)
             (equipped->armors (%inv-equipped equipped)))
            ((list? equipped)
             (let loop ((xs equipped) (acc '()))
               (if (null? xs)
                   (reverse acc)
                   (let ((entry (car xs)))
                     (cond ((armor? entry)
                            (loop (cdr xs) (cons entry acc)))
                           ((symbol? entry)
                            (let ((a (find-armor-maybe entry)))
                              (loop (cdr xs) (if a (cons a acc) acc))))
                           ((and (pair? entry) (equipment-slot? (car entry)))
                            (let ((val (cdr entry)))
                              (cond ((armor? val)
                                     (loop (cdr xs) (cons val acc)))
                                    ((symbol? val)
                                     (let ((a (find-armor-maybe val)))
                                       (loop (cdr xs) (if a (cons a acc) acc))))
                                    (else (loop (cdr xs) acc)))))
                           (else (loop (cdr xs) acc)))))))
            (else (error "expected an inventory or equipped list" equipped))))

    ;; Armor rating matches (ashmoor combat): full base rating at Armor skill 30.
    (define (armor-set-rating char equipped)
      (assert-character char)
      (let ((base (sum-by (worn-down armor-base-rating) (equipped->armors equipped))))
        (* base (/ (character-skill char 'armor) 30))))

    (define (armor-encumbrance equipped)
      (sum-by armor-weight (equipped->armors equipped)))

    (define (equipped-block-bonus equipped)
      (sum-by (worn-down armor-block-bonus) (equipped->armors equipped)))

    ;; Organ-brewing alchemy data (defined before inv-weight so organs carry weight)

    (define alchemical-organs
      '(gaping-maw serrated-mandible vitreous-eye ichor-sac rib-spine
        whispering-tendril pale-chitin hollow-bell coiled-tendril rib-knuckle))

    ;; What grows on the moor. A plant is carried, brewed, and sold as an organ is, but weaker.
    (define alchemical-plants '(ember-heather grave-moss ash-cap bog-lantern iron-thistle))

    (define-record-type <organ-spec>
      (make-organ-spec id name prefix noun primary-effect secondary-effect
                       side-effect side-severity base-potency weight value)
      organ-spec?
      (id spec-id)
      (name spec-name)
      (prefix spec-prefix)
      (noun spec-noun)
      (primary-effect spec-primary-effect)
      (secondary-effect spec-secondary-effect)
      (side-effect spec-side-effect)
      (side-severity spec-side-severity)
      (base-potency spec-base-potency)
      (weight spec-weight)
      (value spec-value))

    (define organ-specs
      (list
        (make-organ-spec 'gaping-maw "Gaping Maw" "Gullet" "Maw"
                         'restore-health 'fortify-endurance 'ravenous-hunger 5 14 1.5 45)
        (make-organ-spec 'serrated-mandible "Serrated Mandible" "Fang" "Jaw"
                         'fortify-blade 'fortify-strength 'chattering-teeth 6 13 1.0 38)
        (make-organ-spec 'vitreous-eye "Vitreous Eye" "Lantern" "Eye"
                         'night-eye 'detect-horrors 'double-vision 5 12 0.5 40)
        (make-organ-spec 'ichor-sac "Ichor Sac" "Bile" "Ichor"
                         'restore-health 'cure-blight 'caustic-sting 7 13 0.5 35)
        (make-organ-spec 'rib-spine "Rib-Spine" "Ossuary" "Spine"
                         'fortify-strength 'fortify-endurance 'stiff-joints 6 14 1.5 42)
        (make-organ-spec 'whispering-tendril "Whispering Tendril" "Murmur" "Whisper"
                         'restore-magicka 'night-eye 'phantom-whispers 6 14 0.5 45)
        (make-organ-spec 'pale-chitin "Pale Chitin" "Carapace" "Shell"
                         'shield-ward 'resist-poison 'brittle-skin 5 14 1.0 50)
        (make-organ-spec 'hollow-bell "Hollow Bell" "Belfry" "Bell"
                         'fortify-jump 'feather 'ringing-ears 6 13 1.0 48)
        (make-organ-spec 'coiled-tendril "Coiled Tendril" "Spring" "Coil"
                         'fortify-jump 'fortify-speed 'vertigo 7 15 1.0 45)
        (make-organ-spec 'rib-knuckle "Rib-Knuckle" "Marrow" "Knuckle"
                         'fortify-strength 'restore-fatigue 'lead-sluggishness 8 15 1.5 40)
        (make-organ-spec 'ember-heather "Ember Heather" "Heather" "Ember"
                         'restore-fatigue 'restore-health 'ravenous-hunger 3 8 0.1 6)
        (make-organ-spec 'grave-moss "Grave-Moss" "Barrow" "Moss"
                         'cure-blight 'resist-poison 'stiff-joints 3 8 0.1 8)
        (make-organ-spec 'ash-cap "Ash-Cap" "Cinder" "Cap"
                         'restore-magicka 'detect-horrors 'phantom-whispers 4 9 0.1 10)
        (make-organ-spec 'bog-lantern "Bog-Lantern" "Mire" "Glow"
                         'night-eye 'restore-magicka 'double-vision 4 9 0.1 12)
        (make-organ-spec 'iron-thistle "Iron Thistle" "Thistle" "Barb"
                         'shield-ward 'fortify-endurance 'chattering-teeth 4 9 0.2 10)))

    (define (find-organ-spec-maybe organ)
      (and (symbol? organ)
           (let loop ((os organ-specs))
             (cond ((null? os) #f)
                   ((eq? (spec-id (car os)) organ) (car os))
                   (else (loop (cdr os)))))))

    (define (find-organ-spec organ)
      (or (find-organ-spec-maybe organ)
          (error "unknown alchemical organ" organ)))

    (define (organ-alchemical-props organ)
      (let ((spec (find-organ-spec organ)))
        (list (cons 'id (spec-id spec))
              (cons 'name (spec-name spec))
              (cons 'effects (list (spec-primary-effect spec) (spec-secondary-effect spec)))
              (cons 'side-effects (list (spec-side-effect spec)))
              (cons 'potency (spec-base-potency spec))
              (cons 'weight (spec-weight spec))
              (cons 'value (spec-value spec)))))

    ;; Potions

    (define-record-type <potion>
      (make-potion name effects side-effects potency value weight ingredients)
      potion?
      (name potion-name)
      (effects potion-effects)
      (side-effects potion-side-effects)
      (potency potion-potency)
      (value potion-value)
      (weight potion-weight)
      (ingredients potion-ingredients))

    ;; Inventory record & operations

    (define-record-type <inventory>
      (%make-inventory items organs weapons potions equipped)
      inventory?
      (items %inv-items %inv-items-set!)
      (organs %inv-organs %inv-organs-set!)
      (weapons %inv-weapons %inv-weapons-set!)
      (potions %inv-potions %inv-potions-set!)
      (equipped %inv-equipped %inv-equipped-set!))

    (define (make-inventory)
      (%make-inventory '() '() '() '() '()))

    (define (inv-items inv) (assert-inventory inv) (list-copy (%inv-items inv)))
    (define (inv-organs inv) (assert-inventory inv) (list-copy (%inv-organs inv)))
    (define (inv-weapons inv) (assert-inventory inv) (list-copy (%inv-weapons inv)))
    (define (inv-potions inv) (assert-inventory inv) (list-copy (%inv-potions inv)))
    (define (inv-equipped inv) (assert-inventory inv) (list-copy (%inv-equipped inv)))

    (define (inv-add-organ! inv organ . opt-count)
      (assert-inventory inv)
      (when (not (symbol? organ))
        (error "expected an organ symbol" organ))
      (let ((count (cond ((null? opt-count) 1)
                         ((and (null? (cdr opt-count))
                               (exact-integer? (car opt-count))
                               (> (car opt-count) 0))
                          (car opt-count))
                         (else (error "expected a positive integer count" opt-count)))))
        (let loop ((n count) (acc '()))
          (if (= n 0)
              (%inv-organs-set! inv (append (%inv-organs inv) acc))
              (loop (- n 1) (cons organ acc))))
        organ))

    (define (inv-remove-organ! inv organ)
      (assert-inventory inv)
      (when (not (symbol? organ))
        (error "expected an organ symbol" organ))
      (let-values (((removed rest)
                    (remove-first (lambda (o) (eq? o organ)) (%inv-organs inv))))
        (when removed
          (%inv-organs-set! inv rest))
        removed))

    (define (inv-add-weapon! inv weapon)
      (assert-inventory inv)
      (when (not weapon)
        (error "weapon cannot be #f" weapon))
      (%inv-weapons-set! inv (append (%inv-weapons inv) (list weapon)))
      weapon)

    ;; Takes one weapon out of the pack, not out of the hand. #f if it is not there.
    (define (inv-remove-weapon! inv weapon)
      (assert-inventory inv)
      (let-values (((removed rest)
                    (remove-first (lambda (w) (same-entry? w weapon)) (%inv-weapons inv))))
        (when removed
          (%inv-weapons-set! inv rest))
        removed))

    (define (inv-add-potion! inv potion)
      (assert-inventory inv)
      (when (not (potion? potion))
        (error "expected a potion record" potion))
      (%inv-potions-set! inv (append (%inv-potions inv) (list potion)))
      potion)

    (define (inv-remove-potion! inv ref)
      (assert-inventory inv)
      (cond ((potion? ref)
             (let-values (((removed rest)
                           (remove-first (lambda (p) (eq? p ref)) (%inv-potions inv))))
               (if removed
                   (begin (%inv-potions-set! inv rest) removed)
                   (let-values (((removed2 rest2)
                                 (remove-first (lambda (p) (equal? p ref)) (%inv-potions inv))))
                     (when removed2
                       (%inv-potions-set! inv rest2))
                     removed2))))
            ((string? ref)
             (let-values (((removed rest)
                           (remove-first (lambda (p) (string=? (potion-name p) ref))
                                         (%inv-potions inv))))
               (when removed
                 (%inv-potions-set! inv rest))
               removed))
            (else (error "expected a potion or potion name" ref))))

    (define (inv-add-item! inv item)
      (assert-inventory inv)
      (when (not item)
        (error "item cannot be #f" item))
      (%inv-items-set! inv (append (%inv-items inv) (list item)))
      item)

    ;; Takes one item out of the pack, not off the body. #f if it is not there.
    (define (inv-remove-item! inv item)
      (assert-inventory inv)
      (let-values (((removed rest)
                    (remove-first (lambda (it) (same-entry? it item)) (%inv-items inv))))
        (when removed
          (%inv-items-set! inv rest))
        removed))

    ;; Puts new where old is, on the body or else in the pack. Only one copy changes.
    (define (inv-replace! inv old new)
      (define (swap xs)
        (cond ((null? xs) '())
              ((eq? (car xs) old) (cons new (cdr xs)))
              (else (cons (car xs) (swap (cdr xs))))))
      (assert-inventory inv)
      (let ((worn (let loop ((es (%inv-equipped inv)))
                    (cond ((null? es) #f) ((eq? (cdar es) old) (caar es)) (else (loop (cdr es)))))))
        (if worn
            (set-slot! inv worn new)
            (begin
              (%inv-items-set! inv (swap (%inv-items inv)))
              (%inv-weapons-set! inv (swap (%inv-weapons inv)))))))

    (define (same-entry? a b)
      (or (eq? a b) (equal? a b)))

    (define (set-slot! inv slot item)
      (let loop ((es (%inv-equipped inv)) (acc '()) (prev #f) (found? #f))
        (cond ((null? es)
               (%inv-equipped-set!
                 inv
                 (if found?
                     (reverse acc)
                     (append (reverse acc) (list (cons slot item)))))
               prev)
              ((eq? (caar es) slot)
               (loop (cdr es)
                     (cons (cons slot item) acc)
                     (cdar es)
                     #t))
              (else (loop (cdr es) (cons (car es) acc) prev found?)))))

    (define (inv-equip! inv arg1 . rest)
      (assert-inventory inv)
      (let-values (((slot item)
                    (cond ((null? rest)
                           (cond ((armor? arg1)
                                  (values (armor-slot arg1) arg1))
                                 ((symbol? arg1)
                                  (let ((a (find-armor-maybe arg1)))
                                    (if a
                                        (values (armor-slot a) a)
                                        (values 'weapon arg1))))
                                 ((not arg1)
                                  (error "cannot equip #f" arg1))
                                 (else (values 'weapon arg1))))
                          ((null? (cdr rest))
                           (let ((s arg1) (raw (car rest)))
                             (when (not (equipment-slot? s))
                               (error "unknown equipment slot" s))
                             (if (armor-slot? s)
                                 (let ((a (find-armor raw)))
                                   (when (not (eq? (armor-slot a) s))
                                     (error "armor does not fit slot" s (armor-id a)))
                                   (values s a))
                                 (begin
                                   (when (not raw)
                                     (error "weapon cannot be #f" raw))
                                   (when (armor? raw)
                                     (error "cannot equip armor in weapon slot" (armor-id raw)))
                                   (values 'weapon raw)))))
                          (else (error "too many arguments to inv-equip!" rest)))))
        (if (eq? slot 'weapon)
            (let-values (((_ rest-weapons)
                          (remove-first (lambda (w) (same-entry? w item)) (%inv-weapons inv))))
              (let ((prev (set-slot! inv slot item)))
                (%inv-weapons-set!
                  inv
                  (if prev
                      (append rest-weapons (list prev))
                      rest-weapons))))
            (let-values (((_ rest-items)
                          (remove-first (lambda (it) (same-entry? it item)) (%inv-items inv))))
              (let ((prev (set-slot! inv slot item)))
                (%inv-items-set!
                  inv
                  (if prev
                      (append rest-items (list prev))
                      rest-items)))))
        item))

    (define (inv-unequip! inv slot)
      (assert-inventory inv)
      (when (not (equipment-slot? slot))
        (error "unknown equipment slot" slot))
      (let-values (((entry rest)
                    (remove-first (lambda (e) (eq? (car e) slot)) (%inv-equipped inv))))
        (if (not entry)
            #f
            (let ((prev (cdr entry)))
              (%inv-equipped-set! inv rest)
              (if (eq? slot 'weapon)
                  (%inv-weapons-set! inv (append (%inv-weapons inv) (list prev)))
                  (%inv-items-set! inv (append (%inv-items inv) (list prev))))
              prev))))

    (define (entry-weight x default)
      (cond ((armor? x) (armor-weight x))
            ((weapon? x) (weapon-weight x))
            ((potion? x) (potion-weight x))
            ((and (pair? x) (number? (cdr x))) (cdr x))
            ((alist-ref 'weight x)
             => (lambda (p) (if (number? (cdr p)) (cdr p) default)))
            ((symbol? x)
             (let ((spec (find-organ-spec-maybe x)))
               (if spec (spec-weight spec) default)))
            (else default)))

    (define (inv-weight inv)
      (assert-inventory inv)
      (+ (sum-by (lambda (x) (entry-weight x 1)) (%inv-items inv))
         (sum-by (lambda (x) (entry-weight x 0.5)) (%inv-organs inv))
         (sum-by (lambda (x) (entry-weight x 5)) (%inv-weapons inv))
         (sum-by (lambda (x) (entry-weight x 0.5)) (%inv-potions inv))
         (sum-by (lambda (e)
                    (entry-weight (cdr e) (if (eq? (car e) 'weapon) 5 1)))
                 (%inv-equipped inv))))

    (define (inv-capacity char)
      (assert-character char)
      (* 5 (character-attribute char 'strength)))

    ;; Organ-brewing alchemy

    (define (brew-chance char)
      (assert-character char)
      (let* ((skill (character-skill char 'alchemy))
             (intel (/ (character-attribute char 'intelligence) 5))
             (luck (/ (character-attribute char 'luck) 10))
             (ft (+ 0.75 (* 0.5 (/ (character-fatigue char) (max 1 (max-fatigue char))))))
             (raw (exact (round (* (+ skill intel luck) ft)))))
        (clamp raw 5 95)))

    (define (canonical-pair spec-a spec-b)
      (let* ((order (append alchemical-organs alchemical-plants))
             (ia (index-of-eq (spec-id spec-a) order))
             (ib (index-of-eq (spec-id spec-b) order)))
        (if (<= ia ib)
            (values spec-a spec-b)
            (values spec-b spec-a))))

    (define (pair-match? id1 id2 a b)
      (and (eq? id1 a) (eq? id2 b)))

    ;; Curated names for iconic Morrowind-Lovecraftian organ pairs (canonical order).
    (define (curated-potion-name id1 id2)
      (cond ((pair-match? id1 id2 'gaping-maw 'ichor-sac) "Gullet-Bile Draught")
            ((pair-match? id1 id2 'vitreous-eye 'whispering-tendril) "Lantern-Whisper Tincture")
            ((pair-match? id1 id2 'rib-spine 'rib-knuckle) "Ossuary Titan-Brine")
            ((pair-match? id1 id2 'hollow-bell 'coiled-tendril) "Belfry Leap-Ichor")
            ((pair-match? id1 id2 'serrated-mandible 'rib-knuckle) "Jawbone Ox-Draught")
            ((pair-match? id1 id2 'rib-spine 'pale-chitin) "Carapace Marrow-Salve")
            ((pair-match? id1 id2 'gaping-maw 'rib-spine) "Marrow-Feast Cordial")
            ((pair-match? id1 id2 'serrated-mandible 'ichor-sac) "Fang-Bile Battle-Tonic")
            ((pair-match? id1 id2 'vitreous-eye 'pale-chitin) "Moth-Shell Vigilance")
            ((pair-match? id1 id2 'whispering-tendril 'hollow-bell) "Choir-Mist Philter")
            ((pair-match? id1 id2 'gaping-maw 'coiled-tendril) "Swallow-Spring Brew")
            ((pair-match? id1 id2 'ichor-sac 'pale-chitin) "Silt-Carapace Antidote")
            (else #f)))

    ;; Signature side effect placed first for iconic pairs (canonical order).
    (define (prefer-signature-side-effect id1 id2 sides)
      (let ((preferred
             (cond ((pair-match? id1 id2 'gaping-maw 'ichor-sac) 'caustic-sting)
                   ((pair-match? id1 id2 'vitreous-eye 'whispering-tendril) 'phantom-whispers)
                   ((pair-match? id1 id2 'rib-spine 'rib-knuckle) 'lead-sluggishness)
                   ((pair-match? id1 id2 'hollow-bell 'coiled-tendril) 'vertigo)
                   (else #f))))
        (if (not preferred)
            sides
            (let-values (((hit rest)
                          (remove-first (lambda (s) (eq? (car s) preferred)) sides)))
              (if hit (cons hit rest) sides)))))

    (define (vessel-for-effect eff-id)
      (case eff-id
        ((restore-health) "Draught")
        ((restore-magicka restore-fatigue) "Elixir")
        ((night-eye detect-horrors) "Tincture")
        ((fortify-strength fortify-blade fortify-endurance) "Cordial")
        ((fortify-jump feather fortify-speed) "Philter")
        ((shield-ward resist-poison cure-blight) "Salve")
        (else "Brew")))

    (define (spec-effects spec)
      (list (spec-primary-effect spec) (spec-secondary-effect spec)))

    ;; Rolls brew-chance: the potion, or #f when the brew fizzles.
    (define (brew-organ-potion char organ-a organ-b rng)
      (find-organ-spec organ-a)
      (find-organ-spec organ-b)
      (and (< (rng-int! rng 0 99) (brew-chance char))
           (organ-potion char organ-a organ-b)))

    ;; What two organs make at the character's alchemy skill, with no roll.
    (define (organ-potion char organ-a organ-b)
      (assert-character char)
      (let ((spec-a (find-organ-spec organ-a))
            (spec-b (find-organ-spec organ-b)))
        (let-values (((spec1 spec2) (canonical-pair spec-a spec-b)))
          (let* ((id1 (spec-id spec1))
                 (id2 (spec-id spec2))
                 (same? (eq? id1 id2))
                 (skill (character-skill char 'alchemy))
                 (shared (if same?
                             '()
                             (let ((e2 (spec-effects spec2)))
                               (filter (lambda (e) (and (memq e e2) #t))
                                       (spec-effects spec1)))))
                 (synergy (cond ((pair? shared) 5)
                                (same? 2)
                                (else 0)))
                 (base-potency (quotient (+ (spec-base-potency spec1)
                                            (spec-base-potency spec2))
                                         2))
                 (potency (max 1 (exact (round (* (+ base-potency synergy)
                                                  (+ 0.6 (/ skill 40)))))))
                 (effects
                  (cond (same?
                         (list (list (spec-primary-effect spec1)
                                     potency
                                     (+ 8 (quotient potency 2)))))
                        ((pair? shared)
                         (map (lambda (eff)
                                (list eff
                                      (max 1 (exact (round (* potency 1.2))))
                                      (+ 10 (quotient potency 2))))
                              (dedupe-eq shared)))
                        (else
                         (let* ((p1 (spec-primary-effect spec1))
                                (p2 (spec-primary-effect spec2))
                                (first-eff (list p1 potency (+ 8 (quotient potency 2)))))
                           (if (eq? p1 p2)
                               (list first-eff)
                               (list first-eff
                                     (list p2
                                           (max 1 (exact (round (* potency 0.75))))
                                           (+ 6 (quotient potency 3)))))))))
                 (make-side
                  (lambda (spec)
                    (let ((sev (spec-side-severity spec)))
                      (list (spec-side-effect spec)
                            (max 1 (exact (round (* sev (- 1.15 (/ skill 200))))))
                            (+ 6 (quotient sev 2))))))
                 (raw-sides
                  (if (or same? (eq? (spec-side-effect spec1) (spec-side-effect spec2)))
                      (list (make-side spec1))
                      (list (make-side spec1) (make-side spec2))))
                 (side-effects (prefer-signature-side-effect id1 id2 raw-sides))
                 (name (cond (same?
                              (string-append "Distilled " (spec-name spec1) " Tincture"))
                             ((curated-potion-name id1 id2)
                              => (lambda (n) n))
                             (else
                              (string-append (spec-prefix spec1) "-" (spec-noun spec2) " "
                                             (vessel-for-effect (caar effects))))))
                 (value (max 5 (+ (* 2 potency)
                                  (quotient (+ (spec-value spec1) (spec-value spec2)) 4)))))
            (make-potion name effects side-effects potency value 0.5
                         (list organ-a organ-b))))))))
