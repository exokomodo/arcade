;; Attributes, weird races, trade-off birthsigns, 18 skills that improve by use,
;; preset and custom classes, and leveling.
;; Ten major or minor skill increases earn a level, taken by resting; each
;; attribute's bonus grows with the increases of the skills it governs.
(define-library (ashmoor character)
  (export attributes skills specializations skill-governor skill-specialization
          classes class? class-name class-desc class-majors class-minors
          class-favored class-specialization make-custom-class custom-class-problem
          races race? race-id race-name race-desc race-height race-mods race-traits
          default-race find-race slow-walk-pace long-arms-reach
          birthsigns birthsign? birthsign-id birthsign-name birthsign-desc
          birthsign-power birthsign-drawback default-birthsign find-birthsign
          make-character character? character-class character-race
          character-birthsign character-magicka-mult character-traits
          character-has-trait? character-level
          character-attribute character-skill character-skill-xp skill-needed
          character-health character-magicka character-fatigue
          character-health-set! character-magicka-set! character-fatigue-set!
          max-health max-magicka max-fatigue
          character-gold character-gold-set!
          character-level-progress level-ready? attribute-multiplier
          character-increase character-restore-growth!
          exercise! forget! forgettable? level-up! restore-all! hurt! heal! healing alive?)
  (import (scheme base))
  (begin
    (define attributes
      '(strength intelligence willpower agility speed endurance personality luck))

    (define skills
      '(blade armor athletics destruction restoration
        short-blade blunt spear marksman block acrobatics
        alteration illusion mysticism alchemy mercantile grafting sneak))

    (define specializations '(combat magic stealth))

    (define (skill-governor skill)
      (case skill
        ((blade blunt acrobatics) 'strength)
        ((alchemy grafting) 'intelligence)
        ((destruction restoration alteration mysticism) 'willpower)
        ((marksman block sneak) 'agility)
        ((athletics short-blade) 'speed)
        ((armor spear) 'endurance)
        ((illusion mercantile) 'personality)
        (else (error "unknown skill" skill))))

    (define (skill-specialization skill)
      (case skill
        ((blade armor athletics blunt spear block) 'combat)
        ((destruction restoration alteration illusion mysticism alchemy grafting) 'magic)
        ((short-blade marksman acrobatics mercantile sneak) 'stealth)
        (else (error "unknown skill" skill))))

    (define (index-of x xs)
      (let loop ((i 0) (xs xs))
        (cond ((null? xs) (error "unknown name" x))
              ((eq? (car xs) x) i)
              (else (loop (+ i 1) (cdr xs))))))

    (define (all-distinct? xs)
      (let loop ((xs xs) (seen '()))
        (cond ((null? xs) #t)
              ((memq (car xs) seen) #f)
              (else (loop (cdr xs) (cons (car xs) seen))))))

    (define (all-in? xs valid)
      (let loop ((xs xs))
        (cond ((null? xs) #t)
              ((memq (car xs) valid) (loop (cdr xs)))
              (else #f))))

    (define (disjoint? xs ys)
      (let loop ((xs xs))
        (cond ((null? xs) #t)
              ((memq (car xs) ys) #f)
              (else (loop (cdr xs))))))

    (define (clamp v lo hi) (max lo (min hi v)))

    (define (dedupe-eq xs)
      (let loop ((xs xs) (acc '()))
        (cond ((null? xs) (reverse acc))
              ((memq (car xs) acc) (loop (cdr xs) acc))
              (else (loop (cdr xs) (cons (car xs) acc))))))

    ;; Races

    ;; height is in tiles, as people stand. Each species has one trait no other has,
    ;; which is its gift, and one that is its cost; (ashmoor game_body) and
    ;; resist-damage say what traits do. Names and descriptions are placeholders.
    (define-record-type <race>
      (make-race id name desc height mods traits)
      race?
      (id race-id)
      (name race-name)
      (desc race-desc)
      (height race-height)
      (mods race-mods)
      (traits race-traits))

    (define races
      (list
        (make-race 'ashlander "Ashlander"
                   "Moor-folk who catch their breath fastest in falling ash, and slowest in stale crypt air."
                   0.95 '()
                   '(ash-lungs stale-breath))
        (make-race 'tide-born "Tide-Born"
                   "Fen gill-folk. One blow in five slides off their slick skin, but daylight dries their gills."
                   0.9 '((agility . 10) (willpower . 10) (endurance . -10))
                   '(slick-skin dry-gills))
        (make-race 'hollow-kin "Hollow-Kin"
                   "Pale husks whose flute-ribs drink one spell in four, too light to keep their feet."
                   1.05 '((intelligence . 10) (personality . 10) (strength . -10))
                   '(spell-absorption hollow-bones))
        (make-race 'spore-folk "Spore-Folk"
                   "Mycelial wanderers. Wounds knit by themselves and poison is half food, but they burn well."
                   0.8 '((endurance . 10) (willpower . 10) (speed . -10))
                   '(slow-regen poison-resistance fire-weakness))
        (make-race 'lantern-child "Lantern-Child"
                   "Light-footed moth-eyed dreamers who see in the dark and squint and miss by day."
                   0.7 '((speed . 10) (luck . 10) (personality . -10))
                   '(dark-sight jump-bonus day-blind))
        (make-race 'quarry-kin "Quarry-Kin"
                   "Slabs of walking stone. Nothing shoves or fells them, and nothing hurries them."
                   1.25 '((strength . 10) (endurance . 10) (agility . -10))
                   '(rooted slow-walk))
        (make-race 'thornback "Thornback"
                   "Squat and quilled. Whoever strikes one is pricked, but the belly underneath is soft."
                   0.75 '((endurance . 10) (agility . 10) (personality . -10))
                   '(quills soft-belly))
        (make-race 'marsh-loper "Marsh-Loper"
                   "All elbows and knees. Long arms strike from farther off; cold blood slows after dark."
                   1.15 '((agility . 10) (speed . 10) (willpower . -10))
                   '(long-arms cold-blood))
        (make-race 'harkener "Harkener"
                   "Great-eared folk who hear beasts through walls, and whom magic hurts the more."
                   0.85 '((luck . 10) (intelligence . 10) (strength . -10))
                   '(keen-ears tender-ears))
        (make-race 'kiln-born "Kiln-Born"
                   "Fired clay around live coals. Their blows burn, but healing takes only by half."
                   1.0 '((strength . 10) (willpower . 10) (luck . -10))
                   '(hot-hands no-knit))))

    (define slow-walk-pace 0.85) ; of anyone else's
    (define long-arms-reach 0.4) ; tiles

    (define default-race (car races))

    (define (find-race ref)
      (cond ((race? ref) ref)
            ((symbol? ref)
             (let loop ((rs races))
               (cond ((null? rs) (error "unknown race" ref))
                     ((eq? (race-id (car rs)) ref) (car rs))
                     (else (loop (cdr rs))))))
            (else (error "unknown race" ref))))

    ;; Birthsigns

    (define-record-type <birthsign>
      (make-birthsign id name desc power drawback
                      attr-mods skill-mods magicka-mult health-mod traits)
      birthsign?
      (id birthsign-id)
      (name birthsign-name)
      (desc birthsign-desc)
      (power birthsign-power)
      (drawback birthsign-drawback)
      (attr-mods %birthsign-attr-mods)
      (skill-mods %birthsign-skill-mods)
      (magicka-mult %birthsign-magicka-mult)
      (health-mod %birthsign-health-mod)
      (traits %birthsign-traits))

    (define birthsigns
      (list
        (make-birthsign 'the-wanderer "The Wanderer"
                        "Born beneath an unremarkable sky; neither blessed nor cursed by the stars."
                        "Steady road-craft with no hidden tether."
                        "None."
                        '() '() 1 0 '())
        (make-birthsign 'the-hungry-star "The Hungry Star"
                        "A void-lit constellation that drinks the aether dry and swells the vessel."
                        "Triples maximum magicka (3x Intelligence)."
                        "Stunted magicka: no passive magicka regeneration."
                        '() '() 3 0 '(stunted-magicka))
        (make-birthsign 'the-leap-frog "The Leap-Frog"
                        "An absurd marsh-constellation whose children bound over rooftops and regret the landing."
                        "+25 Acrobatics, +5 Speed, and absurd jump height."
                        "Fragile knees: harsh fall landings."
                        '((speed . 5)) '((acrobatics . 25)) 1 0 '(high-jump fragile-landing))
        (make-birthsign 'the-sunken-bell "The Sunken Bell"
                        "Drowned bronze tolling beneath the waves; spells glance off, but every step weighs heavy."
                        "+15 Endurance and heavy spell resistance."
                        "Lead-footed: slower walk (-10 Speed)."
                        '((endurance . 15) (speed . -10)) '() 1 0 '(spell-resistance slow-walk))
        (make-birthsign 'the-whisperer "The Whisperer"
                        "A crooked ear among the stars, favoring silver tongues and velvet shadows over iron."
                        "+15 Personality, +15 Illusion, and +15 Mercantile."
                        "Soft hands: -10 Blunt and -10 Armor."
                        '((personality . 15))
                        '((illusion . 15) (mercantile . 15) (blunt . -10) (armor . -10))
                        1 0 '(silver-tongue))
        (make-birthsign 'the-cinder-moth "The Cinder-Moth"
                        "Born flaring in the ash-drafts; quick to strike and bright to behold, easy to snuff."
                        "+10 Speed, +15 Destruction, fast attacks and heightened fire power."
                        "Fragile body (-10 Endurance, -10 starting HP) and a bright aura that betrays stealth."
                        '((speed . 10) (endurance . -10))
                        '((destruction . 15))
                        1 -10 '(fast-attacks fire-power fragile-hp bright-aura))))

    (define default-birthsign (car birthsigns))

    (define (find-birthsign ref)
      (cond ((birthsign? ref) ref)
            ((symbol? ref)
             (let loop ((bs birthsigns))
               (cond ((null? bs) (error "unknown birthsign" ref))
                     ((eq? (birthsign-id (car bs)) ref) (car bs))
                     (else (loop (cdr bs))))))
            (else (error "unknown birthsign" ref))))

    ;; Classes

    (define-record-type <class>
      (make-class name desc majors minors favored specialization)
      class?
      (name class-name)
      (desc class-desc)
      (majors class-majors)
      (minors class-minors)
      (favored class-favored)
      (specialization class-specialization))

    (define (infer-specialization majors minors)
      (let ((counts (make-vector (length specializations) 0)))
        (for-each (lambda (s)
                    (let ((i (index-of (skill-specialization s) specializations)))
                      (vector-set! counts i (+ (vector-ref counts i) 2))))
                  majors)
        (for-each (lambda (s)
                    (let ((i (index-of (skill-specialization s) specializations)))
                      (vector-set! counts i (+ (vector-ref counts i) 1))))
                  minors)
        (let loop ((ss specializations) (i 0) (best 'combat) (best-n -1))
          (cond ((null? ss) best)
                ((> (vector-ref counts i) best-n)
                 (loop (cdr ss) (+ i 1) (car ss) (vector-ref counts i)))
                (else (loop (cdr ss) (+ i 1) best best-n))))))

    (define (make-custom-class name desc majors minors favored . rest)
      (when (not (and (string? name) (> (string-length name) 0)))
        (error "class name must be a non-empty string" name))
      (when (not (string? desc))
        (error "class description must be a string" desc))
      (when (not (and (list? majors) (pair? majors)
                      (all-in? majors skills) (all-distinct? majors)))
        (error "invalid major skills" majors))
      (when (not (and (list? minors) (pair? minors)
                      (all-in? minors skills) (all-distinct? minors)))
        (error "invalid minor skills" minors))
      (when (not (disjoint? majors minors))
        (error "major and minor skills must be disjoint" majors minors))
      (when (not (and (list? favored) (= (length favored) 2)
                      (all-in? favored attributes) (all-distinct? favored)))
        (error "favored attributes must be two distinct valid attributes" favored))
      (let ((spec (cond ((null? rest) (infer-specialization majors minors))
                        ((and (null? (cdr rest)) (memq (car rest) specializations)) (car rest))
                        (else (error "invalid specialization" rest)))))
        (make-class name desc
                    (list-copy majors) (list-copy minors) (list-copy favored)
                    spec)))

    ;; The creator's rules for a player-built class: #f when it is ready,
    ;; otherwise a message naming the first thing to fix.
    (define (custom-class-problem name spec favored majors minors)
      (define (pick-problem picks valid n what)
        (cond ((not (= (length picks) n))
               (string-append "Pick " (number->string n) " " what " ("
                              (number->string (length picks)) " chosen)."))
              ((not (all-in? picks valid)) (string-append "Unknown choice among " what "."))
              ((not (all-distinct? picks)) (string-append "Choose distinct " what "."))
              (else #f)))
      (cond ((let loop ((cs (string->list name)))
               (or (null? cs) (and (char=? (car cs) #\space) (loop (cdr cs)))))
             "Name your class.")
            ((not (memq spec specializations)) "Choose a specialization.")
            ((pick-problem favored attributes 2 "favored attributes"))
            ((not (disjoint? majors minors)) "A skill cannot be both major and minor.")
            ((pick-problem majors skills 3 "major skills"))
            ((pick-problem minors skills 2 "minor skills"))
            (else #f)))

    (define classes
      (list
        (make-class "Ashguard"
                    "A sworn warden of the moor roads. Steel and mail first, prayers after."
                    '(blade armor athletics) '(restoration destruction)
                    '(strength endurance) 'combat)
        (make-class "Emberwright"
                    "A battlemage of the cinder schools, trading heavy mail for fire."
                    '(destruction blade restoration) '(armor athletics)
                    '(intelligence willpower) 'magic)
        (make-class "Moorrunner"
                    "A pilgrim scout who lives by quick feet and simple mending charms."
                    '(athletics restoration blade) '(destruction armor)
                    '(agility speed) 'stealth)
        (make-class "Graft-Surgeon"
                    "A barrow-barber who harvests eldritch organs and stitches living weapons from the spoil."
                    '(grafting short-blade alchemy) '(restoration mysticism)
                    '(intelligence agility) 'magic)
        (make-class "Choir-Breaker"
                    "A bell-hammering heretic who shatters hymns with maddening whispers and heavy iron."
                    '(blunt illusion destruction) '(block alteration)
                    '(willpower personality) 'magic)
        (make-class "Tide-Pilgrim"
                    "A salt-cloaked wanderer who vaults flooded crypts with a barnacled pike and strange charms."
                    '(spear alteration acrobatics) '(marksman mercantile)
                    '(agility willpower) 'stealth)))

    ;; Characters

    (define-record-type <character>
      (%make-character class race birthsign magicka-mult traits
                       level attrs skills xp progress increases
                       max-health health magicka fatigue gold)
      character?
      (class character-class)
      (race character-race)
      (birthsign character-birthsign)
      (magicka-mult character-magicka-mult)
      (traits character-traits)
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

    (define (apply-mods! vec names mods)
      (for-each (lambda (m)
                  (let ((i (index-of (car m) names)))
                    (vector-set! vec i (+ (vector-ref vec i) (cdr m)))))
                mods))

    (define (clamp-vector! vec lo hi)
      (let ((n (vector-length vec)))
        (do ((i 0 (+ i 1))) ((= i n))
          (vector-set! vec i (clamp (vector-ref vec i) lo hi)))))

    (define (make-character class . opts)
      (when (not (class? class))
        (error "expected a class record" class))
      (let* ((race (cond ((null? opts) default-race)
                         (else (find-race (car opts)))))
             (sign (cond ((or (null? opts) (null? (cdr opts))) default-birthsign)
                         ((null? (cddr opts)) (find-birthsign (cadr opts)))
                         (else (error "too many arguments to make-character" opts))))
             (attrs (make-vector (length attributes) 40))
             (levels (make-vector (length skills) 5))
             (traits (dedupe-eq (append (race-traits race) (%birthsign-traits sign)))))
        (for-each (lambda (a) (vector-set! attrs (index-of a attributes) 50))
                  (class-favored class))
        (apply-mods! attrs attributes (race-mods race))
        (apply-mods! attrs attributes (%birthsign-attr-mods sign))
        (clamp-vector! attrs 1 100)
        (for-each (lambda (s) (vector-set! levels (index-of s skills) 30))
                  (class-majors class))
        (for-each (lambda (s) (vector-set! levels (index-of s skills) 20))
                  (class-minors class))
        (apply-mods! levels skills (%birthsign-skill-mods sign))
        (clamp-vector! levels 1 100)
        (let ((c (%make-character class race sign (%birthsign-magicka-mult sign) traits
                                  1 attrs levels (make-vector (length skills) 0) 0
                                  (make-vector (length attributes) 0) 0 0 0 0 25)))
          (%max-health-set!
            c
            (max 10 (+ (quotient (+ (character-attribute c 'strength)
                                    (character-attribute c 'endurance))
                                 2)
                       (%birthsign-health-mod sign))))
          (restore-all! c)
          c)))

    (define (character-has-trait? c trait)
      (and (memq trait (character-traits c)) #t))

    (define (character-attribute c a) (vector-ref (%attrs c) (index-of a attributes)))
    (define (character-skill c s) (vector-ref (%skills c) (index-of s skills)))
    (define (character-skill-xp c s) (vector-ref (%xp c) (index-of s skills)))

    (define (max-magicka c)
      (exact (floor (* (character-attribute c 'intelligence) (character-magicka-mult c)))))

    (define (max-fatigue c)
      (+ (character-attribute c 'strength) (character-attribute c 'willpower)
         (character-attribute c 'agility) (character-attribute c 'endurance)))

    (define (character-health-set! c v) (%health-set! c (max 0 (min v (max-health c)))))
    (define (hurt! c amount) (character-health-set! c (- (character-health c) amount)))
    (define (heal! c amount)
      (character-health-set! c (+ (character-health c) (healing (character-traits c) amount))))
    ;; What someone with these traits gets out of a cure.
    (define (healing traits amount)
      (if (memq 'no-knit traits) (exact (ceiling (/ amount 2))) amount))
    (define (alive? c) (> (character-health c) 0))

    (define (restore-all! c)
      (%health-set! c (max-health c))
      (character-magicka-set! c (max-magicka c))
      (character-fatigue-set! c (max-fatigue c)))

    (define (major? cls s) (memq s (class-majors cls)))
    (define (minor? cls s) (memq s (class-minors cls)))

    ;; Practice needed for the next point; majors learn fastest, misc slowest.
    (define (skill-needed c s)
      (let ((level (character-skill c s))
            (cls (character-class c)))
        (cond ((major? cls s) level)
              ((minor? cls s) (* 3/2 level))
              (else (* 2 level)))))

    ;; Adds practice to a skill. Returns #t when the skill rose.
    ;; All skill rises feed governing attribute multipliers; only major/minor
    ;; rises advance level progress.
    (define (exercise! c s amount)
      (let* ((i (index-of s skills))
             (xp (+ (vector-ref (%xp c) i) amount)))
        (if (and (>= xp (skill-needed c s)) (< (character-skill c s) 100))
            (let ((gov (index-of (skill-governor s) attributes))
                  (cls (character-class c)))
              (vector-set! (%xp c) i 0)
              (vector-set! (%skills c) i (+ (character-skill c s) 1))
              (when (or (major? cls s) (minor? cls s))
                (%progress-set! c (+ (character-level-progress c) 1)))
              (vector-set! (%increases c) gov (+ (vector-ref (%increases c) gov) 1))
              #t)
            (begin (vector-set! (%xp c) i xp) #f))))

    ;; Takes a point off a skill, unless it is already as low as skills go.
    (define skill-floor 5)
    (define (forgettable? c s) (> (character-skill c s) skill-floor))
    (define (forget! c s)
      (when (forgettable? c s)
        (let ((i (index-of s skills)))
          (vector-set! (%skills c) i (- (vector-ref (%skills c) i) 1))
          (vector-set! (%xp c) i 0))))

    ;; Skill rises since the last level-up among the skills an attribute governs.
    (define (character-increase c a) (vector-ref (%increases c) (index-of a attributes)))

    ;; Sets saved growth directly. Each alist maps names to values; names it lacks
    ;; keep their current value.
    (define (character-restore-growth! c level progress max-hp attrs skill-levels xp increases)
      (define (fill! vec names alist)
        (for-each (lambda (name)
                    (let ((p (assq name alist)))
                      (when p (vector-set! vec (index-of name names) (cdr p)))))
                  names))
      (%level-set! c level)
      (%progress-set! c progress)
      (%max-health-set! c max-hp)
      (fill! (%attrs c) attributes attrs)
      (fill! (%skills c) skills skill-levels)
      (fill! (%xp c) skills xp)
      (fill! (%increases c) attributes increases))

    (define (level-ready? c) (>= (character-level-progress c) 10))

    (define (attribute-multiplier c a)
      (let ((n (character-increase c a)))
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
