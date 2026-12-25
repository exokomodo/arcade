(import (scheme base) (check) (ashmoor rng) (ashmoor character) (ashmoor alchemy))

(define (raises-error? thunk)
  (guard (e (#t #t))
    (thunk)
    #f))

(define (find-class name)
  (let loop ((cs classes))
    (cond ((null? cs) (error "missing class" name))
          ((string=? (class-name (car cs)) name) (car cs))
          (else (loop (cdr cs))))))

(define (has-effect? id entries)
  (let loop ((es entries))
    (and (pair? es)
         (or (eq? (caar es) id) (loop (cdr es))))))

(define (effect-entry id entries)
  (let loop ((es entries))
    (cond ((null? es) #f)
          ((eq? (caar es) id) (car es))
          (else (loop (cdr es))))))

(define (first-brew-seed char a b)
  (let loop ((s 1))
    (if (> s 200)
        (error "no succeeding seed found in 1..200" a b)
        (let ((p (brew-organ-potion char a b (make-rng s))))
          (if p s (loop (+ s 1)))))))

(define (class-set class)
  (let loop ((as armor-catalog) (acc '()))
    (cond ((null? as) (reverse acc))
          ((eq? (armor-class (car as)) class)
           (loop (cdr as) (cons (car as) acc)))
          (else (loop (cdr as) acc)))))

(define ashguard (make-character (find-class "Ashguard")))
(define surgeon (make-character (find-class "Graft-Surgeon")))
(define emberwright (make-character (find-class "Emberwright")))

;; Armor catalog completeness & metadata.
(check-equal "4 armor classes" '(light medium heavy chitin) armor-classes)
(check-equal "4 armor slots" '(helm cuirass greaves shield) armor-slots)
(check-equal "16 armor pieces" 16 (length armor-catalog))

(for-each
  (lambda (cls)
    (for-each
      (lambda (slot)
        (let ((matches
               (let loop ((as armor-catalog) (acc '()))
                 (cond ((null? as) acc)
                       ((and (eq? (armor-class (car as)) cls)
                             (eq? (armor-slot (car as)) slot))
                        (loop (cdr as) (cons (car as) acc)))
                       (else (loop (cdr as) acc))))))
          (check-equal "exactly one piece per class/slot" 1 (length matches))))
      armor-slots))
  armor-classes)

(for-each
  (lambda (a)
    (check-true "armor predicate" (armor? a))
    (check-true "armor id symbol" (symbol? (armor-id a)))
    (check-true "armor name non-empty" (> (string-length (armor-name a)) 0))
    (check-true "armor desc non-empty" (> (string-length (armor-desc a)) 0))
    (check-true "armor class valid" (and (memq (armor-class a) armor-classes) #t))
    (check-true "armor slot valid" (and (memq (armor-slot a) armor-slots) #t))
    (check-true "armor base rating positive" (> (armor-base-rating a) 0))
    (check-true "armor weight positive" (> (armor-weight a) 0))
    (check-true "armor value positive" (> (armor-value a) 0))
    (if (eq? (armor-slot a) 'shield)
        (check-true "shield has positive block bonus" (> (armor-block-bonus a) 0))
        (check-equal "non-shield has zero block bonus" 0 (armor-block-bonus a)))
    (check-true "find-armor by record" (eq? a (find-armor a)))
    (check-true "find-armor by id" (eq? a (find-armor (armor-id a))))
    (check-true "find-armor by name" (eq? a (find-armor (armor-name a)))))
  armor-catalog)

(check-true "unknown armor errors" (raises-error? (lambda () (find-armor 'paper-hat))))
(check-false "non-armor fails armor?" (armor? 'moor-hide-helm))

;; Armor ratings, encumbrance, block bonus, and skill scaling.
(let ((light (class-set 'light))
      (medium (class-set 'medium))
      (heavy (class-set 'heavy))
      (chitin (class-set 'chitin)))
  (check-equal "unarmored rating 0" 0 (armor-set-rating ashguard '()))
  (check-equal "unarmored encumbrance 0" 0 (armor-encumbrance '()))
  (check-equal "unarmored block bonus 0" 0 (equipped-block-bonus '()))

  ;; At armor skill 30, Ashguard matches exact base rating totals.
  (check-equal "ashguard light rating" 16 (armor-set-rating ashguard light))
  (check-equal "ashguard medium rating" 28 (armor-set-rating ashguard medium))
  (check-equal "ashguard chitin rating" 35 (armor-set-rating ashguard chitin))
  (check-equal "ashguard heavy rating" 46 (armor-set-rating ashguard heavy))

  ;; Full-set comparisons across classes.
  (check-true "rating light < medium < chitin < heavy"
              (< (armor-set-rating ashguard light)
                 (armor-set-rating ashguard medium)
                 (armor-set-rating ashguard chitin)
                 (armor-set-rating ashguard heavy)))
  (check-equal "light encumbrance" 13 (armor-encumbrance light))
  (check-equal "chitin encumbrance" 18 (armor-encumbrance chitin))
  (check-equal "medium encumbrance" 26 (armor-encumbrance medium))
  (check-equal "heavy encumbrance" 52 (armor-encumbrance heavy))
  (check-true "encumbrance light < chitin < medium < heavy"
              (< (armor-encumbrance light)
                 (armor-encumbrance chitin)
                 (armor-encumbrance medium)
                 (armor-encumbrance heavy)))
  (check-true "block light < medium < chitin < heavy"
              (< (equipped-block-bonus light)
                 (equipped-block-bonus medium)
                 (equipped-block-bonus chitin)
                 (equipped-block-bonus heavy)))
  (check-equal "chitin block bonus" 16 (equipped-block-bonus chitin))

  ;; Skill scaling.
  (check-true "skilled armor wearer exceeds novice"
              (> (armor-set-rating ashguard heavy)
                 (armor-set-rating surgeon heavy)))
  (let ((veteran (make-character (find-class "Ashguard"))))
    (do ((i 0 (+ i 1))) ((= i 15)) (exercise! veteran 'armor 1000))
    (check-true "practicing armor strictly raises rating"
                (> (armor-set-rating veteran medium)
                   (armor-set-rating ashguard medium)))))

;; Equipped accepts inventory, slot alist (ignoring weapons), and id symbols.
(let* ((inv (make-inventory))
       (helm (find-armor 'pale-chitin-helm))
       (shield (find-armor 'pale-chitin-shield)))
  (inv-equip! inv helm)
  (inv-equip! inv shield)
  (inv-equip! inv 'weapon '((name . "Chitin Dagger") (weight . 2)))
  (check-equal "rating from inv-equipped ignores weapon" 13 (armor-set-rating ashguard (inv-equipped inv)))
  (check-equal "rating directly from inv" 13 (armor-set-rating ashguard inv))
  (check-equal "encumbrance from inv-equipped" 7 (armor-encumbrance (inv-equipped inv)))
  (check-equal "block bonus from inv-equipped" 16 (equipped-block-bonus (inv-equipped inv)))
  (check-equal "encumbrance from id symbol list" 5
               (armor-encumbrance '(moor-hide-helm moor-hide-shield))))

;; Inventory CRUD, equip/unequip, weight conservation, and capacity.
(let ((inv (make-inventory)))
  (check-true "inventory predicate" (inventory? inv))
  (check-false "non-inventory fails predicate" (inventory? '()))
  (check-equal "empty items" '() (inv-items inv))
  (check-equal "empty organs" '() (inv-organs inv))
  (check-equal "empty weapons" '() (inv-weapons inv))
  (check-equal "empty potions" '() (inv-potions inv))
  (check-equal "empty equipped" '() (inv-equipped inv))
  (check-equal "empty weight 0" 0 (inv-weight inv))

  ;; Organs CRUD & weight.
  (inv-add-organ! inv 'gaping-maw)
  (inv-add-organ! inv 'gaping-maw)
  (inv-add-organ! inv 'vitreous-eye 2)
  (check-equal "4 organs added" 4 (length (inv-organs inv)))
  (check-near "organs weight" 4.0 (inv-weight inv))
  (check-equal "remove one maw" 'gaping-maw (inv-remove-organ! inv 'gaping-maw))
  (check-equal "3 organs remain" 3 (length (inv-organs inv)))
  (check-near "weight drops by maw weight" 2.5 (inv-weight inv))
  (check-false "remove absent organ returns #f" (inv-remove-organ! inv 'hollow-bell))

  ;; Weapons & items CRUD.
  (let ((w1 '((name . "Iron Longsword") (weight . 6)))
        (w2 '("Ash Spear" . 4))
        (w3 'rusty-club)
        (a1 (find-armor 'moor-hide-cuirass))
        (a2 (find-armor 'iron-plate-cuirass)))
    (inv-add-weapon! inv w1)
    (inv-add-weapon! inv w2)
    (inv-add-weapon! inv w3)
    (check-equal "3 weapons stored" 3 (length (inv-weapons inv)))
    (inv-add-item! inv a1)
    (inv-add-item! inv a2)
    (inv-add-item! inv '((name . "Ember Lantern") (weight . 2)))
    (check-equal "3 items stored" 3 (length (inv-items inv)))
    ;; Weight: organs 2.5 + weapons (6+4+5=15) + items (5+20+2=27) = 44.5
    (check-near "combined inventory weight" 44.5 (inv-weight inv))

    ;; Equip moves item from pack without double-counting weight.
    (inv-equip! inv a1)
    (check-equal "cuirass moved out of items" 2 (length (inv-items inv)))
    (check-equal "1 equipped slot" 1 (length (inv-equipped inv)))
    (check-near "weight conserved on equip" 44.5 (inv-weight inv))

    ;; Swap into occupied slot returns previous armor to inv-items.
    (inv-equip! inv 'cuirass a2)
    (check-equal "items still 2 after swap" 2 (length (inv-items inv)))
    (check-true "old cuirass returned to items" (and (memq a1 (inv-items inv)) #t))
    (check-near "weight conserved on swap" 44.5 (inv-weight inv))

    ;; Equip & swap weapon.
    (inv-equip! inv 'weapon w1)
    (check-equal "2 weapons remain in pack" 2 (length (inv-weapons inv)))
    (check-near "weight conserved on weapon equip" 44.5 (inv-weight inv))
    (inv-equip! inv w2)
    (check-true "previous weapon returned to weapons" (and (memq w1 (inv-weapons inv)) #t))
    (check-near "weight conserved on weapon swap" 44.5 (inv-weight inv))

    ;; Unequip returns items cleanly and empty slot returns #f.
    (check-equal "unequip cuirass returns a2" a2 (inv-unequip! inv 'cuirass))
    (check-false "unequip empty cuirass returns #f" (inv-unequip! inv 'cuirass))
    (check-equal "unequip weapon returns w2" w2 (inv-unequip! inv 'weapon))
    (check-equal "3 items restored" 3 (length (inv-items inv)))
    (check-equal "3 weapons restored" 3 (length (inv-weapons inv)))
    (check-near "weight fully conserved after unequip" 44.5 (inv-weight inv))

    ;; Slot validation errors.
    (check-true "armor in wrong slot errors"
                (raises-error? (lambda () (inv-equip! inv 'helm a1))))
    (check-true "armor in weapon slot errors"
                (raises-error? (lambda () (inv-equip! inv 'weapon a1))))
    (check-true "unknown slot errors"
                (raises-error? (lambda () (inv-equip! inv 'boots a1))))
    (check-true "unknown unequip slot errors"
                (raises-error? (lambda () (inv-unequip! inv 'wings))))
    (check-true "non-potion rejected by inv-add-potion!"
                (raises-error? (lambda () (inv-add-potion! inv 'mud))))))

;; Capacity derived from Strength.
(check-equal "ashguard capacity (str 50)" 250 (inv-capacity ashguard))
(check-equal "emberwright capacity (str 40)" 200 (inv-capacity emberwright))
(let ((strong (make-character (find-class "Ashguard"))))
  (do ((i 0 (+ i 1))) ((= i 10)) (exercise! strong 'blade 1000))
  (level-up! strong '(strength endurance luck))
  (check-true "leveling strength increases capacity"
              (> (inv-capacity strong) (inv-capacity ashguard))))

;; Organ alchemical properties across all 10 required organs.
(define expected-organs
  '(gaping-maw serrated-mandible vitreous-eye ichor-sac rib-spine
    whispering-tendril pale-chitin hollow-bell coiled-tendril rib-knuckle))

(check-equal "10 alchemical organs" expected-organs alchemical-organs)
(for-each
  (lambda (org)
    (let ((props (organ-alchemical-props org)))
      (check-equal "prop id matches" org (cdr (assq 'id props)))
      (check-true "prop name non-empty" (> (string-length (cdr (assq 'name props))) 0))
      (check-true "prop effects non-empty" (pair? (cdr (assq 'effects props))))
      (check-true "prop side-effects non-empty" (pair? (cdr (assq 'side-effects props))))
      (check-true "prop potency positive" (> (cdr (assq 'potency props)) 0))
      (check-true "prop weight positive" (> (cdr (assq 'weight props)) 0))
      (check-true "prop value positive" (> (cdr (assq 'value props)) 0))))
  expected-organs)
(check-true "unknown organ props error"
            (raises-error? (lambda () (organ-alchemical-props 'turnip))))

;; Brew chance formula & fatigue/clamping behavior.
;; Graft-Surgeon: alchemy 30, int 50, luck 40, rested => (30 + 10 + 4) * 1.25 = 55
(check-equal "surgeon brew chance" 55 (brew-chance surgeon))
;; Ashguard: alchemy 5, int 40, luck 40, rested => (5 + 8 + 4) * 1.25 = 21
(check-equal "ashguard brew chance" 21 (brew-chance ashguard))
(let ((tired (make-character (find-class "Graft-Surgeon"))))
  (character-fatigue-set! tired 0)
  (check-equal "tired surgeon brew chance" 33 (brew-chance tired))
  (check-true "tired alchemist loses chance" (< (brew-chance tired) (brew-chance surgeon))))
(let ((master (make-character (find-class "Graft-Surgeon"))))
  (do ((i 0 (+ i 1))) ((= i 65)) (exercise! master 'alchemy 1000))
  (check-equal "brew chance caps at 95" 95 (brew-chance master)))
(let ((novice (make-character (find-class "Ashguard") 'hollow-kin)))
  (character-fatigue-set! novice 0)
  (check-true "brew chance stays within 5..95" (<= 5 (brew-chance novice) 95)))

;; Deterministic seeded brewing.
(let* ((seed (first-brew-seed surgeon 'gaping-maw 'ichor-sac))
       (p1 (brew-organ-potion surgeon 'gaping-maw 'ichor-sac (make-rng seed)))
       (p2 (brew-organ-potion surgeon 'gaping-maw 'ichor-sac (make-rng seed)))
       (p-rev (brew-organ-potion surgeon 'ichor-sac 'gaping-maw (make-rng seed))))
  (check-true "potion predicate" (potion? p1))
  (check-false "non-potion fails predicate" (potion? 'water))
  (check-equal "same seed same name" (potion-name p1) (potion-name p2))
  (check-equal "same seed same effects" (potion-effects p1) (potion-effects p2))
  (check-equal "same seed same side effects" (potion-side-effects p1) (potion-side-effects p2))
  (check-equal "same seed same potency" (potion-potency p1) (potion-potency p2))
  (check-equal "same seed same value" (potion-value p1) (potion-value p2))
  (check-equal "order independent name" (potion-name p1) (potion-name p-rev))
  (check-equal "order independent effects" (potion-effects p1) (potion-effects p-rev))
  (check-equal "order independent side effects" (potion-side-effects p1) (potion-side-effects p-rev))
  (check-equal "gullet-bile name" "Gullet-Bile Draught" (potion-name p1))
  (check-true "gullet-bile heals" (has-effect? 'restore-health (potion-effects p1)))
  (check-true "gullet-bile caustic sting side effect"
              (has-effect? 'caustic-sting (potion-side-effects p1)))
  (check-true "potion weight positive" (> (potion-weight p1) 0))
  (check-true "potion value positive" (> (potion-value p1) 0))

  ;; Inventory potion integration.
  (let ((inv (make-inventory)))
    (inv-add-potion! inv p1)
    (check-equal "potion stored" 1 (length (inv-potions inv)))
    (check-near "inventory weight adds potion" (potion-weight p1) (inv-weight inv))
    (check-equal "remove potion by name" p1 (inv-remove-potion! inv (potion-name p1)))
    (check-false "remove missing potion returns #f" (inv-remove-potion! inv "Ghost Juice"))
    (inv-add-potion! inv p2)
    (check-equal "remove potion by record" p2 (inv-remove-potion! inv p2))
    (check-equal "potions empty again" '() (inv-potions inv))))

;; Iconic Lovecraftian/Morrowind organ pairs with whimsical side effects.
(let* ((s1 (first-brew-seed surgeon 'vitreous-eye 'whispering-tendril))
       (eye-brew (brew-organ-potion surgeon 'vitreous-eye 'whispering-tendril (make-rng s1))))
  (check-equal "lantern-whisper name" "Lantern-Whisper Tincture" (potion-name eye-brew))
  (check-true "eye brew grants night-eye" (has-effect? 'night-eye (potion-effects eye-brew)))
  (check-true "eye brew causes phantom whispers"
              (has-effect? 'phantom-whispers (potion-side-effects eye-brew))))

(let* ((s2 (first-brew-seed surgeon 'rib-knuckle 'rib-spine))
       (titan (brew-organ-potion surgeon 'rib-knuckle 'rib-spine (make-rng s2))))
  (check-equal "ossuary titan name" "Ossuary Titan-Brine" (potion-name titan))
  (check-true "titan grants strength" (has-effect? 'fortify-strength (potion-effects titan)))
  (check-true "titan causes sluggishness"
              (has-effect? 'lead-sluggishness (potion-side-effects titan))))

(let* ((s3 (first-brew-seed surgeon 'coiled-tendril 'hollow-bell))
       (leap (brew-organ-potion surgeon 'coiled-tendril 'hollow-bell (make-rng s3))))
  (check-equal "belfry leap name" "Belfry Leap-Ichor" (potion-name leap))
  (check-true "leap grants fortify-jump" (has-effect? 'fortify-jump (potion-effects leap)))
  (check-true "leap causes vertigo" (has-effect? 'vertigo (potion-side-effects leap))))

;; Same-organ distillation and fallback cross-organ brewing.
(let* ((s4 (first-brew-seed surgeon 'pale-chitin 'pale-chitin))
       (same (brew-organ-potion surgeon 'pale-chitin 'pale-chitin (make-rng s4))))
  (check-equal "distilled chitin name" "Distilled Pale Chitin Tincture" (potion-name same))
  (check-equal "same organ has 1 side effect" 1 (length (potion-side-effects same)))
  (check-true "same organ grants shield-ward" (has-effect? 'shield-ward (potion-effects same))))

(let* ((s5 (first-brew-seed surgeon 'serrated-mandible 'hollow-bell))
       (cross (brew-organ-potion surgeon 'serrated-mandible 'hollow-bell (make-rng s5))))
  (check-true "cross brew is potion" (potion? cross))
  (check-true "cross brew name non-empty" (> (string-length (potion-name cross)) 0))
  (check-equal "cross brew combines 2 primary effects" 2 (length (potion-effects cross)))
  (check-equal "cross brew has 2 side effects" 2 (length (potion-side-effects cross))))

;; Skill scaling: higher Alchemy yields stronger potency, effect magnitude, and value.
(let ((master (make-character (find-class "Graft-Surgeon"))))
  (do ((i 0 (+ i 1))) ((= i 40)) (exercise! master 'alchemy 1000))
  (let* ((seed-low (first-brew-seed ashguard 'gaping-maw 'ichor-sac))
         (seed-high (first-brew-seed master 'gaping-maw 'ichor-sac))
         (p-low (brew-organ-potion ashguard 'gaping-maw 'ichor-sac (make-rng seed-low)))
         (p-high (brew-organ-potion master 'gaping-maw 'ichor-sac (make-rng seed-high)))
         (heal-low (cadr (effect-entry 'restore-health (potion-effects p-low))))
         (heal-high (cadr (effect-entry 'restore-health (potion-effects p-high)))))
    (check-true "potency scales with alchemy" (> (potion-potency p-high) (potion-potency p-low)))
    (check-true "effect magnitude scales with alchemy" (> heal-high heal-low))
    (check-true "value scales with alchemy" (> (potion-value p-high) (potion-value p-low)))))

;; Fizzles occur deterministically and higher skill succeeds more often.
(let ((count-successes
       (lambda (char n)
         (let loop ((s 1) (ok 0) (fizzle 0))
           (if (> s n)
               (cons ok fizzle)
               (if (brew-organ-potion char 'gaping-maw 'ichor-sac (make-rng s))
                   (loop (+ s 1) (+ ok 1) fizzle)
                   (loop (+ s 1) ok (+ fizzle 1))))))))
  (let ((novice-res (count-successes ashguard 100))
        (surgeon-res (count-successes surgeon 100)))
    (check-true "ashguard brews some successes" (> (car novice-res) 0))
    (check-true "ashguard suffers some fizzles" (> (cdr novice-res) 0))
    (check-true "surgeon succeeds more often than ashguard"
                (> (car surgeon-res) (car novice-res)))))

;; Unknown organ raises error in brew-organ-potion.
(check-true "unknown organ in brew errors"
            (raises-error? (lambda () (brew-organ-potion surgeon 'carrot 'ichor-sac (make-rng 1)))))

(check-done)