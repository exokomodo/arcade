;; Things that can be carried or lie loose in the world, and the furniture that
;; holds them. A thing is a weapon, an armor, a brewed potion, 'mending (the plain potion),
;; an organ's symbol, or an alist with an id, name, kind, and weight: a key, a keepsake,
;; clutter, which also has a value, or an arrow, which has a value, damage, and traits.
(define-library (ashmoor items)
  (export clutter-catalog find-clutter house-keys find-key arrow-catalog find-arrow arrow? arrow-damage arrow-traits
          thing-kind thing-name thing-weight thing-value same-thing?
          organ->alchemical-id
          make-furnishing furnishing? furnishing-kind furnishing-x furnishing-y furnishing-text
          furnishing-heights surface-height)
  (import (scheme base) (ashmoor weapons) (ashmoor alchemy))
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
    (define (find-clutter id) (find-by-id clutter-catalog id "unknown clutter"))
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
      (cond ((memq id alchemical-organs) id)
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

    ;; In marks. 0 for what no one will buy.
    (define (thing-value thing)
      (case (thing-kind thing)
        ((weapon) (weapon-value thing))
        ((armor) (armor-value thing))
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
                 ((weapon) (eq? (weapon-id a) (weapon-id b)))
                 ((armor) (eq? (armor-id a) (armor-id b)))
                 ((brew) (equal? (potion->list a) (potion->list b)))
                 (else (equal? a b))))))

    (define (potion->list p)
      (list (potion-name p) (potion-effects p) (potion-side-effects p) (potion-potency p)
            (potion-value p) (potion-weight p) (potion-ingredients p)))

    ;; Furniture is part of a level's layout: it never moves, and is not saved.
    (define-record-type <furnishing>
      (%make-furnishing kind x y text)
      furnishing?
      (kind furnishing-kind) ; table, shelf, bed, sign, or landmark
      (x furnishing-x)
      (y furnishing-y)
      (text furnishing-text)) ; what one reads on it, or #f

    (define (make-furnishing kind x y . text)
      (%make-furnishing kind x y (and (pair? text) (car text))))

    ;; How high, in tiles, each surface is that things can lie on, highest first.
    (define (furnishing-heights kind)
      (case kind
        ((table) '(0.35))
        ((shelf) '(0.45 0.2))
        ((bed) '(0.225))
        ((sign landmark) '(0))
        (else (error "unknown furniture" kind))))

    ;; Height of what a thing set down at (x, y) comes to rest on; 0 is the floor.
    (define (surface-height furniture x y)
      (let loop ((fs furniture))
        (cond ((null? fs) 0)
              ((< (+ (square (- x (furnishing-x (car fs)))) (square (- y (furnishing-y (car fs)))))
                  (square 0.32))
               (car (furnishing-heights (furnishing-kind (car fs)))))
              (else (loop (cdr fs))))))))
