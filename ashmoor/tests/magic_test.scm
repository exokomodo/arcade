(import (scheme base) (check) (ashmoor character) (ashmoor magic))

(define (raises-error? thunk)
  (guard (e (#t #t))
    (thunk)
    #f))

(define (find-class name)
  (let loop ((cs classes))
    (cond ((null? cs) (error "missing class" name))
          ((string=? (class-name (car cs)) name) (car cs))
          (else (loop (cdr cs))))))

;; Effect catalog metadata.
(check-equal "5 magic schools"
             '(destruction restoration alteration illusion mysticism)
             magic-schools)
(check-equal "3 magic ranges" '(self touch target) magic-ranges)
(check-equal "13 effects in catalog" 13 (length effect-catalog))
(for-each (lambda (spec)
            (check-true "effect-spec predicate" (effect-spec? spec))
            (check-true "effect name non-empty" (> (string-length (effect-spec-name spec)) 0))
            (check-true "effect desc non-empty" (> (string-length (effect-spec-desc spec)) 0))
            (check-true "effect school valid" (and (memq (effect-spec-school spec) magic-schools) #t))
            (check-true "effect base cost positive" (> (effect-spec-base-cost spec) 0))
            (check-true "effect ranges non-empty" (pair? (effect-spec-ranges spec)))
            (check-true "find-effect-spec round-trips"
                        (eq? spec (find-effect-spec (effect-spec-id spec)))))
          effect-catalog)
(check-true "unknown effect errors" (raises-error? (lambda () (find-effect-spec 'turn-into-cheese))))

;; Whimsical spellbook completeness.
(define expected-names
  '("Cinder Dart" "Gulp-Bile Bolt" "Mend Flesh" "Icarian Vault"
    "Mark" "Recall" "Detect Horrors" "Whisper-Veil"
    "Maddening Murmur" "Unlatch" "Beckon Hand" "Feather-Stride"))

(check-equal "12 spells in spellbook" 12 (length magic-spells))
(check-equal "exact spell names" expected-names (map magic-spell-name magic-spells))
(for-each (lambda (sp)
            (check-true "spell-record predicate" (spell-record? sp))
            (check-true "spell school valid" (and (memq (magic-spell-school sp) magic-schools) #t))
            (check-true "spell cost positive" (> (magic-spell-cost sp) 0))
            (check-true "spell value positive" (> (magic-spell-value sp) 0))
            (check-true "spell range valid" (and (memq (magic-spell-range sp) magic-ranges) #t))
            (check-true "spell effects non-empty" (pair? (magic-spell-effects sp)))
            (check-true "spell desc non-empty" (> (string-length (magic-spell-desc sp)) 0))
            (check-true "find-magic-spell round-trips"
                        (eq? sp (find-magic-spell (magic-spell-name sp)))))
          magic-spells)

;; Spot-check classic whimsical spells.
(let ((dart (find-magic-spell "Cinder Dart")))
  (check-equal "cinder dart school" 'destruction (magic-spell-school dart))
  (check-equal "cinder dart cost" 10 (magic-spell-cost dart))
  (check-equal "cinder dart range" 'target (magic-spell-range dart)))

(let ((mend (find-magic-spell "Mend Flesh")))
  (check-equal "mend flesh school" 'restoration (magic-spell-school mend))
  (check-equal "mend flesh cost" 8 (magic-spell-cost mend))
  (check-equal "mend flesh range" 'self (magic-spell-range mend)))

(let ((vault (find-magic-spell "Icarian Vault")))
  (check-equal "icarian vault school" 'alteration (magic-spell-school vault))
  (check-equal "icarian vault cost" 27 (magic-spell-cost vault))
  (check-equal "icarian vault jump magnitude" 100
               (spell-effect-magnitude (car (magic-spell-effects vault)))))

(check-equal "mark school" 'mysticism (magic-spell-school (find-magic-spell "Mark")))
(check-equal "recall school" 'mysticism (magic-spell-school (find-magic-spell "Recall")))
(check-equal "detect horrors school" 'mysticism (magic-spell-school (find-magic-spell "Detect Horrors")))
(check-equal "whisper-veil school" 'illusion (magic-spell-school (find-magic-spell "Whisper-Veil")))
(check-equal "maddening murmur range" 'target (magic-spell-range (find-magic-spell "Maddening Murmur")))
(check-equal "unlatch range" 'touch (magic-spell-range (find-magic-spell "Unlatch")))
(check-equal "beckon hand school" 'mysticism (magic-spell-school (find-magic-spell "Beckon Hand")))

(let ((fs (find-magic-spell "Feather-Stride")))
  (check-equal "feather-stride has 2 effects" 2 (length (magic-spell-effects fs)))
  (check-equal "feather-stride dominant school" 'alteration (magic-spell-school fs))
  (check-equal "feather-stride cost" 20 (magic-spell-cost fs))
  (check-equal "feather-stride value" 90 (magic-spell-value fs)))

;; Cast chance calculation.
(let ((emberwright (make-character (find-class "Emberwright")))
      (ashguard (make-character (find-class "Ashguard")))
      (choir-breaker (make-character (find-class "Choir-Breaker")))
      (dart (find-magic-spell "Cinder Dart"))
      (murmur (find-magic-spell "Maddening Murmur")))
  ;; Matches (ashmoor combat): (2 * 30 + 50 / 5 + 40 / 10 - 10) * 1.25 = 80
  (check-equal "emberwright cinder dart chance" 80 (magic-cast-chance emberwright dart))
  (check-true "choir-breaker casts murmur better than ashguard"
              (> (magic-cast-chance choir-breaker murmur)
                 (magic-cast-chance ashguard murmur)))
  (character-fatigue-set! emberwright 0)
  (check-true "tired caster loses chance"
              (< (magic-cast-chance emberwright dart) 80))
  (let ((absurd (craft-custom-spell "Doom-Sky" '((fire-damage 100 30 target)))))
    (check-equal "cast chance floors at 0" 0 (magic-cast-chance ashguard absurd)))
  (let ((tiny (craft-custom-spell "Warm Toe" '((restore-health 1 1 self))))
        (master (make-character (find-class "Emberwright"))))
    (check-true "cast chance caps at 100" (<= (magic-cast-chance master tiny) 100))
    (check-true "tiny spell is easier" (> (magic-cast-chance master tiny) 50))))

;; Custom spellmaking: formulas, multi-effect school/range, both input forms.
(let ((weak (craft-custom-spell "Spark" '((fire-damage 5 1 touch))))
      (strong (craft-custom-spell "Bonfire" '((fire-damage 20 1 touch))))
      (long (craft-custom-spell "Slow Burn" '((fire-damage 5 5 touch))))
      (ranged (craft-custom-spell "Far Spark" '((fire-damage 5 1 target)))))
  (check-true "higher magnitude costs more" (> (magic-spell-cost strong) (magic-spell-cost weak)))
  (check-true "higher magnitude worth more" (> (magic-spell-value strong) (magic-spell-value weak)))
  (check-true "longer duration costs more" (> (magic-spell-cost long) (magic-spell-cost weak)))
  (check-true "target range costs more than touch" (> (magic-spell-cost ranged) (magic-spell-cost weak))))

(let ((combo (craft-custom-spell
               "Barrow-Jester"
               (list (make-spell-effect 'chameleon 20 5 'self)
                     '(frenzy 30 6 target)))))
  (check-true "spell-record created" (spell-record? combo))
  (check-equal "widest range wins" 'target (magic-spell-range combo))
  (check-equal "dominant school illusion" 'illusion (magic-spell-school combo))
  (check-true "auto desc non-empty" (> (string-length (magic-spell-desc combo)) 0)))

(let ((mixed (craft-custom-spell
               "Searing Grace"
               '((restore-health 1 1 self)
                 (fire-damage 20 2 target)))))
  (check-equal "heavier cost effect picks dominant school" 'destruction (magic-spell-school mixed))
  (check-equal "widest range picks target" 'target (magic-spell-range mixed)))

;; Custom spell validation errors.
(check-true "empty spell name errors"
            (raises-error? (lambda () (craft-custom-spell "" '((mark 1 0 self))))))
(check-true "empty effects list errors"
            (raises-error? (lambda () (craft-custom-spell "Nothing" '()))))
(check-true "too many effects error"
            (raises-error? (lambda ()
                             (craft-custom-spell "Too Much"
                                                 '((mark 1 0 self) (mark 1 0 self)
                                                   (mark 1 0 self) (mark 1 0 self)
                                                   (mark 1 0 self) (mark 1 0 self)
                                                   (mark 1 0 self) (mark 1 0 self)
                                                   (mark 1 0 self))))))
(check-true "unknown effect id errors"
            (raises-error? (lambda () (craft-custom-spell "Bad" '((cheese 1 1 self))))))
(check-true "invalid range for mark errors"
            (raises-error? (lambda () (craft-custom-spell "Bad Mark" '((mark 1 0 target))))))
(check-true "magnitude out of bounds errors"
            (raises-error? (lambda () (craft-custom-spell "Bad Fire" '((fire-damage 0 1 touch))))))
(check-true "non-integer magnitude errors"
            (raises-error? (lambda () (craft-custom-spell "Bad Fire" '((fire-damage 5.5 1 touch))))))
(check-true "duration out of bounds errors"
            (raises-error? (lambda () (craft-custom-spell "Bad Fire" '((fire-damage 5 99 touch))))))

(check-done)
