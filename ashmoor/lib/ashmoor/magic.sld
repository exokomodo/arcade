;; Whimsical Morrowind-style spellbook, effect catalog, cast chance, and
;; custom spellmaking with balanced magicka cost and gold value formulas.
(define-library (ashmoor magic)
  (export magic-schools magic-ranges
          effect-catalog effect-spec? effect-spec-id effect-spec-name
          effect-spec-school effect-spec-base-cost effect-spec-ranges
          effect-spec-min-magnitude effect-spec-max-magnitude
          effect-spec-min-duration effect-spec-max-duration
          effect-spec-desc find-effect-spec
          make-spell-effect spell-effect? spell-effect-id
          spell-effect-magnitude spell-effect-duration spell-effect-range
          effect-magicka-cost
          magic-spells spell-record? magic-spell-name magic-spell-school
          magic-spell-cost magic-spell-value magic-spell-range
          magic-spell-effects magic-spell-desc find-magic-spell
          magic-cast-chance craft-custom-spell)
  (import (scheme base) (ashmoor character))
  (begin
    (define magic-schools
      '(destruction restoration alteration illusion mysticism))

    (define magic-ranges '(self touch target))

    (define-record-type <effect-spec>
      (make-effect-spec id name school base-cost scaling ranges
                        min-magnitude max-magnitude min-duration max-duration desc)
      effect-spec?
      (id effect-spec-id)
      (name effect-spec-name)
      (school effect-spec-school)
      (base-cost effect-spec-base-cost)
      (scaling %effect-spec-scaling)
      (ranges effect-spec-ranges)
      (min-magnitude effect-spec-min-magnitude)
      (max-magnitude effect-spec-max-magnitude)
      (min-duration effect-spec-min-duration)
      (max-duration effect-spec-max-duration)
      (desc effect-spec-desc))

    (define effect-catalog
      (list
        (make-effect-spec 'fire-damage "Fire Damage" 'destruction 10 'scaled
                          '(touch target) 1 100 1 30
                          "Sears flesh and shroud with cinder-flame.")
        (make-effect-spec 'poison-damage "Bile Rot" 'destruction 8 'scaled
                          '(touch target) 1 100 1 60
                          "Wretches bitter moor-bile that chews through bone over time.")
        (make-effect-spec 'restore-health "Restore Health" 'restoration 8 'scaled
                          '(self touch target) 1 100 1 30
                          "Knits torn flesh with hearth-warmth.")
        (make-effect-spec 'fortify-jump "Fortify Jump" 'alteration 2 'scaled
                          '(self touch) 1 500 1 60
                          "Springs the calves with reckless Tarhiel-grade altitude.")
        (make-effect-spec 'mark "Mark" 'mysticism 18 'fixed
                          '(self) 1 1 0 1
                          "Pins a glowing thread of memory to the ground beneath your boots.")
        (make-effect-spec 'recall "Recall" 'mysticism 18 'fixed
                          '(self) 1 1 0 1
                          "Yanks you back across moor and barrow to your Marked stone.")
        (make-effect-spec 'detect-horrors "Detect Horrors" 'mysticism 2 'scaled
                          '(self) 1 100 1 120
                          "Makes lurking crypt-beasts hum through stone walls.")
        (make-effect-spec 'chameleon "Chameleon" 'illusion 2 'scaled
                          '(self touch) 1 100 1 120
                          "Washes your silhouette into shifting ash-veil.")
        (make-effect-spec 'frenzy "Frenzy" 'illusion 2 'scaled
                          '(touch target) 1 100 1 60
                          "Seeds a gibbering fury that makes foes lash out at anything near.")
        (make-effect-spec 'open-lock "Open" 'alteration 8 'scaled
                          '(touch target) 1 100 0 1
                          "Coaxes stubborn tumblers and rusted wards to spring ajar.")
        (make-effect-spec 'telekinesis "Telekinesis" 'mysticism 2 'scaled
                          '(self) 1 50 1 60
                          "Extends a phantom grasping hand to tug levers and distant loot.")
        (make-effect-spec 'feather "Feather" 'alteration 1 'scaled
                          '(self touch) 1 100 1 120
                          "Turns iron packs light as moth-dust.")
        (make-effect-spec 'fortify-speed "Fortify Speed" 'restoration 2 'scaled
                          '(self touch) 1 100 1 120
                          "Hastens sinew and footfall across the volcanic waste.")))

    (define (find-effect-spec id)
      (let loop ((es effect-catalog))
        (cond ((null? es) (error "unknown spell effect" id))
              ((eq? (effect-spec-id (car es)) id) (car es))
              (else (loop (cdr es))))))

    (define-record-type <spell-effect>
      (%make-spell-effect id magnitude duration range)
      spell-effect?
      (id spell-effect-id)
      (magnitude spell-effect-magnitude)
      (duration spell-effect-duration)
      (range spell-effect-range))

    (define (make-spell-effect id magnitude duration range)
      (let ((spec (find-effect-spec id)))
        (when (not (and (exact-integer? magnitude)
                        (<= (effect-spec-min-magnitude spec) magnitude
                            (effect-spec-max-magnitude spec))))
          (error "effect magnitude out of range" id magnitude))
        (when (not (and (exact-integer? duration)
                        (<= (effect-spec-min-duration spec) duration
                            (effect-spec-max-duration spec))))
          (error "effect duration out of range" id duration))
        (when (not (memq range (effect-spec-ranges spec)))
          (error "invalid range for effect" id range))
        (%make-spell-effect id magnitude duration range)))

    (define (range-multiplier range)
      (case range
        ((self touch) 1)
        ((target) 3/2)
        (else (error "unknown spell range" range))))

    (define (range-rank range)
      (case range
        ((self) 0)
        ((touch) 1)
        ((target) 2)
        (else (error "unknown spell range" range))))

    (define (effect-magicka-cost eff)
      (when (not (spell-effect? eff))
        (error "expected a spell effect" eff))
      (let* ((spec (find-effect-spec (spell-effect-id eff)))
             (base (effect-spec-base-cost spec))
             (mult (range-multiplier (spell-effect-range eff))))
        (if (eq? (%effect-spec-scaling spec) 'fixed)
            (max 1 (exact (ceiling (* base mult))))
            (max 1 (exact (ceiling (/ (* base
                                         (spell-effect-magnitude eff)
                                         (+ 1 (spell-effect-duration eff))
                                         mult)
                                      30)))))))

    (define-record-type <spell-record>
      (make-spell-record name school cost value range effects desc)
      spell-record?
      (name magic-spell-name)
      (school magic-spell-school)
      (cost magic-spell-cost)
      (value magic-spell-value)
      (range magic-spell-range)
      (effects magic-spell-effects)
      (desc magic-spell-desc))

    (define (normalize-effect x)
      (cond ((spell-effect? x)
             ;; Re-validate to guarantee integrity.
             (make-spell-effect (spell-effect-id x)
                                (spell-effect-magnitude x)
                                (spell-effect-duration x)
                                (spell-effect-range x)))
            ((and (list? x) (= (length x) 4))
             (make-spell-effect (car x) (cadr x) (list-ref x 2) (list-ref x 3)))
            (else (error "invalid spell effect specification" x))))

    (define (dominant-school effects)
      (let loop ((es effects) (totals '()))
        (if (null? es)
            (let pick ((ts totals) (best #f) (best-cost -1))
              (cond ((null? ts) best)
                    ((> (cdar ts) best-cost)
                     (pick (cdr ts) (caar ts) (cdar ts)))
                    (else (pick (cdr ts) best best-cost))))
            (let* ((eff (car es))
                   (school (effect-spec-school (find-effect-spec (spell-effect-id eff))))
                   (c (effect-magicka-cost eff))
                   (entry (assq school totals)))
              (loop (cdr es)
                    (if entry
                        (map (lambda (p)
                               (if (eq? (car p) school)
                                   (cons school (+ (cdr p) c))
                                   p))
                             totals)
                        (append totals (list (cons school c)))))))))

    (define (widest-range effects)
      (let loop ((es (cdr effects)) (best (spell-effect-range (car effects))))
        (if (null? es)
            best
            (let ((r (spell-effect-range (car es))))
              (loop (cdr es)
                    (if (> (range-rank r) (range-rank best)) r best))))))

    (define (join-effect-names effects)
      (let ((names (map (lambda (e) (effect-spec-name (find-effect-spec (spell-effect-id e))))
                        effects)))
        (cond ((null? names) "")
              ((null? (cdr names)) (car names))
              ((null? (cddr names))
               (string-append (car names) " and " (cadr names)))
              (else
               (let loop ((ns names) (acc ""))
                 (cond ((null? (cdr ns)) (string-append acc "and " (car ns)))
                       (else (loop (cdr ns) (string-append acc (car ns) ", ")))))))))

    (define (sum-costs effects)
      (let loop ((es effects) (total 0))
        (if (null? es)
            total
            (loop (cdr es) (+ total (effect-magicka-cost (car es)))))))

    (define (craft-custom-spell name effects . opt-desc)
      (when (not (and (string? name) (> (string-length name) 0)))
        (error "spell name must be a non-empty string" name))
      (when (not (and (list? effects) (<= 1 (length effects) 8)))
        (error "custom spells require 1 to 8 effects" effects))
      (let* ((normalized (map normalize-effect effects))
             (desc (cond ((null? opt-desc)
                          (string-append "A bespoke incantation weaving "
                                         (join-effect-names normalized) "."))
                         ((and (null? (cdr opt-desc)) (string? (car opt-desc)))
                          (car opt-desc))
                         (else (error "invalid spell description" opt-desc))))
             (cost (sum-costs normalized))
             (value (+ (* 4 cost) (* 10 (- (length normalized) 1))))
             (school (dominant-school normalized))
             (range (widest-range normalized)))
        (make-spell-record name school cost value range normalized desc)))

    (define magic-spells
      (list
        (craft-custom-spell
          "Cinder Dart"
          '((fire-damage 10 1 target))
          "Hurls a sputtering knot of hearth-coal that bites like a hornet.")
        (craft-custom-spell
          "Gulp-Bile Bolt"
          '((poison-damage 5 5 target))
          "Lobs a wobbling sac of peat-bile that sours armor and stews the guts.")
        (craft-custom-spell
          "Mend Flesh"
          '((restore-health 15 1 self))
          "Draws a warm needle of ember-thread across torn skin.")
        (craft-custom-spell
          "Icarian Vault"
          '((fortify-jump 100 3 self))
          "Borrow the sky for three glorious heartbeats; landing arrangements sold separately.")
        (craft-custom-spell
          "Mark"
          '((mark 1 0 self))
          "Scratches an unseen tether-sigil into the stone beneath your boots.")
        (craft-custom-spell
          "Recall"
          '((recall 1 0 self))
          "Folds the moor like damp linen and deposits you sharply upon your Mark.")
        (craft-custom-spell
          "Detect Horrors"
          '((detect-horrors 20 10 self))
          "Teaches the teeth in your jaw to buzz toward lurking barrow-things.")
        (craft-custom-spell
          "Whisper-Veil"
          '((chameleon 35 8 self))
          "Wraps you in pale swamp-static until even ghosts squint past you.")
        (craft-custom-spell
          "Maddening Murmur"
          '((frenzy 25 6 target))
          "Tucks a tiny bickering choir behind a foe's ears until they swing at shadows.")
        (craft-custom-spell
          "Unlatch"
          '((open-lock 40 0 touch))
          "Tickles old iron wards until the latch sighs open in embarrassment.")
        (craft-custom-spell
          "Beckon Hand"
          '((telekinesis 12 10 self))
          "Sends out a chilly borrowed finger to pilfer keys and yank suspicious levers.")
        (craft-custom-spell
          "Feather-Stride"
          '((feather 30 11 self) (fortify-speed 10 11 self))
          "Trades your boots for ash-down and a pair of very impatient heels.")))

    (define (find-magic-spell name)
      (let loop ((ss magic-spells))
        (cond ((null? ss) (error "unknown spell" name))
              ((string=? (magic-spell-name (car ss)) name) (car ss))
              (else (loop (cdr ss))))))

    ;; Same core odds formula as (ashmoor combat). An optional cost overrides
    ;; the spell's own, for casters who pay less than its base price.
    (define (magic-cast-chance c spell . opt-cost)
      (when (not (spell-record? spell))
        (error "expected a spell record" spell))
      (let* ((skill (character-skill c (magic-spell-school spell)))
             (will (/ (character-attribute c 'willpower) 5))
             (luck (/ (character-attribute c 'luck) 10))
             (fatigue-term (+ 0.75 (* 0.5 (/ (character-fatigue c) (max 1 (max-fatigue c))))))
             (cost (if (null? opt-cost) (magic-spell-cost spell) (car opt-cost)))
             (raw (exact (round (* (- (+ (* 2 skill) will luck) cost)
                                   fatigue-term)))))
        (max 0 (min 100 raw))))))
