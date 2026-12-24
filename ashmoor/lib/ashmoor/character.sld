;; Attributes, skills that improve by use, classes, and leveling.
;; Ten major or minor skill increases earn a level, taken by resting; each
;; attribute's bonus grows with the increases of the skills it governs.
(define-library (ashmoor character)
  (export attributes skills skill-governor
          classes class-name class-desc class-majors class-minors class-favored
          make-character character-class character-level
          character-attribute character-skill character-skill-xp skill-needed
          character-health character-magicka character-fatigue
          character-health-set! character-magicka-set! character-fatigue-set!
          max-health max-magicka max-fatigue
          character-gold character-gold-set!
          character-level-progress level-ready? attribute-multiplier
          exercise! level-up! restore-all! hurt! heal! alive?)
  (import (scheme base))
  (begin
    (define attributes
      '(strength intelligence willpower agility speed endurance personality luck))

    (define skills '(blade armor athletics destruction restoration))

    (define (skill-governor skill)
      (case skill
        ((blade) 'strength)
        ((armor) 'endurance)
        ((athletics) 'speed)
        (else 'willpower)))

    (define (index-of x xs)
      (let loop ((i 0) (xs xs))
        (cond ((null? xs) (error "unknown name" x))
              ((eq? (car xs) x) i)
              (else (loop (+ i 1) (cdr xs))))))

    (define-record-type <class>
      (make-class name desc majors minors favored)
      class?
      (name class-name)
      (desc class-desc)
      (majors class-majors)
      (minors class-minors)
      (favored class-favored))

    (define classes
      (list
        (make-class "Ashguard"
                    "A sworn warden of the moor roads. Steel and mail first, prayers after."
                    '(blade armor athletics) '(restoration destruction) '(strength endurance))
        (make-class "Emberwright"
                    "A battlemage of the cinder schools, trading heavy mail for fire."
                    '(destruction blade restoration) '(armor athletics) '(intelligence willpower))
        (make-class "Moorrunner"
                    "A pilgrim scout who lives by quick feet and simple mending charms."
                    '(athletics restoration blade) '(destruction armor) '(agility speed))))

    (define-record-type <character>
      (%make-character class level attrs skills xp progress increases
                       max-health health magicka fatigue gold)
      character?
      (class character-class)
      (level character-level %level-set!)
      (attrs %attrs)
      (skills %skills)
      (xp %xp)
      (progress character-level-progress %progress-set!)
      (increases %increases %increases-set!)
      (max-health max-health %max-health-set!)
      (health character-health %health-set!)
      (magicka character-magicka character-magicka-set!)
      (fatigue character-fatigue character-fatigue-set!)
      (gold character-gold character-gold-set!))

    (define (make-character class)
      (let ((attrs (make-vector (length attributes) 40))
            (levels (make-vector (length skills) 5)))
        (for-each (lambda (a) (vector-set! attrs (index-of a attributes) 50)) (class-favored class))
        (for-each (lambda (s) (vector-set! levels (index-of s skills) 30)) (class-majors class))
        (for-each (lambda (s) (vector-set! levels (index-of s skills) 20)) (class-minors class))
        (let ((c (%make-character class 1 attrs levels (make-vector (length skills) 0) 0
                                  (make-vector (length attributes) 0) 0 0 0 0 25)))
          (%max-health-set! c (quotient (+ (character-attribute c 'strength)
                                           (character-attribute c 'endurance))
                                        2))
          (restore-all! c)
          c)))

    (define (character-attribute c a) (vector-ref (%attrs c) (index-of a attributes)))
    (define (character-skill c s) (vector-ref (%skills c) (index-of s skills)))
    (define (character-skill-xp c s) (vector-ref (%xp c) (index-of s skills)))

    (define (max-magicka c) (character-attribute c 'intelligence))

    (define (max-fatigue c)
      (+ (character-attribute c 'strength) (character-attribute c 'willpower)
         (character-attribute c 'agility) (character-attribute c 'endurance)))

    (define (character-health-set! c v) (%health-set! c (max 0 (min v (max-health c)))))
    (define (hurt! c amount) (character-health-set! c (- (character-health c) amount)))
    (define (heal! c amount) (character-health-set! c (+ (character-health c) amount)))
    (define (alive? c) (> (character-health c) 0))

    (define (restore-all! c)
      (%health-set! c (max-health c))
      (character-magicka-set! c (max-magicka c))
      (character-fatigue-set! c (max-fatigue c)))

    (define (major? c s) (memq s (class-majors c)))

    ;; Practice needed for the next point; majors learn fastest.
    (define (skill-needed c s)
      (let ((level (character-skill c s)))
        (if (major? (character-class c) s) level (* 3/2 level))))

    ;; Adds practice to a skill. Returns #t when the skill rose.
    (define (exercise! c s amount)
      (let* ((i (index-of s skills))
             (xp (+ (vector-ref (%xp c) i) amount)))
        (if (and (>= xp (skill-needed c s)) (< (character-skill c s) 100))
            (let ((gov (index-of (skill-governor s) attributes)))
              (vector-set! (%xp c) i 0)
              (vector-set! (%skills c) i (+ (character-skill c s) 1))
              (%progress-set! c (+ (character-level-progress c) 1))
              (vector-set! (%increases c) gov (+ (vector-ref (%increases c) gov) 1))
              #t)
            (begin (vector-set! (%xp c) i xp) #f))))

    (define (level-ready? c) (>= (character-level-progress c) 10))

    (define (attribute-multiplier c a)
      (let ((n (vector-ref (%increases c) (index-of a attributes))))
        (cond ((eq? a 'luck) 1)
              ((= n 0) 1)
              ((<= n 4) 2)
              ((<= n 7) 3)
              ((<= n 9) 4)
              (else 5))))

    ;; Raises three distinct attributes by their multipliers.
    (define (level-up! c chosen)
      (for-each (lambda (a)
                  (let ((i (index-of a attributes)))
                    (vector-set! (%attrs c) i
                                 (min 100 (+ (vector-ref (%attrs c) i) (attribute-multiplier c a))))))
                chosen)
      (%level-set! c (+ (character-level c) 1))
      (%progress-set! c (- (character-level-progress c) 10))
      (%increases-set! c (make-vector (length attributes) 0))
      (%max-health-set! c (+ (max-health c) (quotient (character-attribute c 'endurance) 10)))
      (restore-all! c))))
