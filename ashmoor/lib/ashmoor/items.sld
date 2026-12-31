;; Things that can be carried or lie loose in the world, and the furniture that
;; holds them. A thing is a weapon, an armor, a brewed potion, 'mending (the plain potion),
;; an organ's or a plant's symbol, or an alist with an id, name, kind, and weight: a key, a keepsake,
;; clutter, which also has a value, a book of (ashmoor books), or an arrow, which has a value, damage, and traits.
(define-library (ashmoor items)
  (export clutter-catalog loose-catalog find-clutter soul-jar filled-jar soul-in
          gear-wear gear-enchant gear-with gear-durability house-keys find-key arrow-catalog find-arrow arrow? arrow-damage arrow-traits
          thing-kind thing-name thing-weight thing-value same-thing?
          organ->alchemical-id
          make-furnishing furnishing? furnishing-kind furnishing-x furnishing-y
          furnishing-heights surface-height)
  (import (scheme base) (ashmoor weapons) (ashmoor alchemy) (ashmoor books) (ashmoor gear))
  (begin
    (define (clutter id name weight value)
      (list (cons 'id id) (cons 'name name) (cons 'kind 'clutter)
            (cons 'weight weight) (cons 'value value)))

    (define clutter-catalog
      (list (clutter 'plate "Pewter Plate" 0.8 3)
            (clutter 'cup "Clay Cup" 0.4 2)
            (clutter 'candle "Tallow Candle" 0.2 2)
            (clutter 'bottle "Empty Bottle" 0.5 2)
            (clutter 'hammer "Iron Hammer" 3.0 8)
            (clutter 'tongs "Smith's Tongs" 2.0 6)))

    ;; Catches the soul of whatever its bearer kills; see (ashmoor game_gear).
    (define soul-jar (clutter 'soul-jar "Empty Soul Jar" 1.0 20))
    (define (filled-jar soul)
      (append (clutter 'filled-jar (string-append "Soul Jar (" (number->string soul) ")") 1.0 (+ 20 (quotient soul 2)))
              (list (cons 'charges soul))))
    ;; The strength of the soul in a jar, or #f if this is not a full one.
    (define (soul-in thing) (and (pair? thing) (eq? (field thing 'id) 'filled-jar) (field thing 'charges)))

    ;; All that a map can place by ID. What is scattered at random comes from clutter-catalog alone,
    ;; so that a seed goes on making the same level.
    (define loose-catalog (append clutter-catalog (list soul-jar) book-catalog))

    ;; damage is added to the bow's before the draw and the archer's skill scale both.
    ;; traits work like a weapon's.
    (define (arrow id name weight value damage traits)
      (list (cons 'id id) (cons 'name name) (cons 'kind 'arrow)
            (cons 'weight weight) (cons 'value value)
            (cons 'damage damage) (cons 'traits traits)))

    (define arrow-catalog
      (list (arrow 'bone-arrow "Bone Arrow" 0.05 1 0 '())
            (arrow 'iron-arrow "Iron Arrow" 0.1 2 1 '())
            (arrow 'fang-arrow "Mandible Arrow" 0.1 6 1 '(bleed))
            (arrow 'bile-arrow "Gulp-Bile Arrow" 0.15 8 0 '(caustic))
            (arrow 'black-glass-arrow "Black-Glass Arrow" 0.2 10 4 '())))

    (define (arrow? thing) (and (pair? thing) (eq? (field thing 'kind) 'arrow)))
    (define (arrow-damage a) (field a 'damage))
    (define (arrow-traits a) (field a 'traits))

    ;; The arrow with this ID, or #f.
    (define (find-arrow id)
      (let loop ((as arrow-catalog))
        (cond ((null? as) #f)
              ((eq? (field (car as) 'id) id) (car as))
              (else (loop (cdr as))))))

    (define (field thing key)
      (let ((p (assq key thing))) (and p (cdr p))))

    ;; The keys of buildings. Each fits every lock that names its id.
    (define house-keys
      (map (lambda (k) (list (cons 'id (car k)) (cons 'name (cdr k)) (cons 'kind 'key) (cons 'weight 0.1)))
           '((orlo-key . "Orlo's Key") (mirella-key . "Mirella's Key"))))

    (define (find-by-id things id what)
      (cond ((null? things) (error what id))
            ((eq? (field (car things) 'id) id) (car things))
            (else (find-by-id (cdr things) id what))))
    (define (find-clutter id) (find-by-id loose-catalog id "unknown clutter"))
    (define (find-key id) (find-by-id house-keys id "unknown key"))

    ;; The kind of world item (see make-item) that a thing becomes when dropped.
    (define (thing-kind thing)
      (cond ((weapon? thing) 'weapon)
            ((armor? thing) 'armor)
            ((potion? thing) 'brew)
            ((eq? thing 'mending) 'potion)
            ((symbol? thing) 'organ)
            (else 'misc)))

    (define (organ->alchemical-id id)
      (cond ((or (memq id alchemical-organs) (memq id alchemical-plants)) id)
            ((eq? id 'chitin-shard) 'pale-chitin)
            (else #f)))

    (define (organ-prop id key)
      (let ((alc (organ->alchemical-id id)))
        (and alc (cdr (assq key (organ-alchemical-props alc))))))

    (define (thing-name thing)
      (case (thing-kind thing)
        ((weapon) (weapon-name thing))
        ((armor) (armor-name thing))
        ((brew) (potion-name thing))
        ((potion) "Potion of Mending")
        ((organ)
         (let ((part (find-organ-part thing)))
           (if part (organ-part-name part) (or (organ-prop thing 'name) (symbol->string thing)))))
        (else (or (field thing 'name) "Keepsake"))))

    ;; Mending potions are carried free of weight.
    (define (thing-weight thing)
      (if (eq? thing 'mending) 0 (entry-weight thing 0.5)))

    ;; Weapons and armor alike

    (define (gear-wear thing) (if (weapon? thing) (weapon-wear thing) (armor-wear thing)))
    (define (gear-enchant thing) (if (weapon? thing) (weapon-enchant thing) (armor-enchant thing)))
    (define (gear-with thing wear enchant) ((if (weapon? thing) weapon-with armor-with) thing wear enchant))
    (define (gear-durability thing) (if (weapon? thing) weapon-durability armor-durability))
    (define (gear-value thing new)
      (+ (worn-value new (gear-wear thing) (gear-durability thing)) (enchantment-value (gear-enchant thing))))

    ;; In marks. 0 for what no one will buy.
    (define (thing-value thing)
      (case (thing-kind thing)
        ((weapon) (gear-value thing (weapon-value thing)))
        ((armor) (gear-value thing (armor-value thing)))
        ((brew) (potion-value thing))
        ((potion) 16)
        ((organ)
         (or (organ-prop thing 'value)
             (let ((part (find-organ-part thing))) (if part (organ-part-value part) 25))))
        (else (or (field thing 'value) 0))))

    ;; Whether two things are alike in every way, and so can share a stack.
    (define (same-thing? a b)
      (or (eq? a b)
          (and (eq? (thing-kind a) (thing-kind b))
               (case (thing-kind a)
                 ((weapon) (and (eq? (weapon-id a) (weapon-id b)) (same-condition? a b)))
                 ((armor) (and (eq? (armor-id a) (armor-id b)) (same-condition? a b)))
                 ((brew) (equal? (potion->list a) (potion->list b)))
                 (else (equal? a b))))))

    (define (same-condition? a b)
      (and (= (gear-wear a) (gear-wear b)) (equal? (gear-enchant a) (gear-enchant b))))

    (define (potion->list p)
      (list (potion-name p) (potion-effects p) (potion-side-effects p) (potion-potency p)
            (potion-value p) (potion-weight p) (potion-ingredients p)))

    ;; Furniture is part of a level's layout: it never moves, and is not saved.
    (define-record-type <furnishing>
      (make-furnishing kind x y)
      furnishing?
      (kind furnishing-kind) ; see furnishing-heights
      (x furnishing-x)
      (y furnishing-y))

    ;; How high, in tiles, each surface is that things can lie on, highest first.
    (define (furnishing-heights kind)
      (case kind
        ((table) '(0.35))
        ((shelf) '(0.45 0.2))
        ((bed) '(0.225))
        ((signpost inscription campfire locker) '())
        (else (error "unknown furniture" kind))))

    ;; Height of what a thing set down at (x, y) comes to rest on; 0 is the floor.
    (define (surface-height furniture x y)
      (let loop ((fs furniture))
        (cond ((null? fs) 0)
              ((and (pair? (furnishing-heights (furnishing-kind (car fs))))
                    (< (+ (square (- x (furnishing-x (car fs)))) (square (- y (furnishing-y (car fs)))))
                       (square 0.32)))
               (car (furnishing-heights (furnishing-kind (car fs)))))
              (else (loop (cdr fs))))))))
