;; What use does to weapons and armor, and what a soul can add to them. Wear counts the blows a
;; thing has given or taken since it was last whole. An enchantment is (effect magnitude charges
;; most), or #f for none; each time it works, it spends a charge.
(define-library (ashmoor gear)
  (export weapon-durability armor-durability wear-factor worn-value repair-value
          enchantments enchantments-for enchantment-title enchantment-help enchanted-name
          enchantment-effect enchantment-magnitude enchantment-charges enchantment-most
          soul-magnitude soul-charges enchant-with recharge-with spend-charge enchantment-value valid-enchantment?)
  (import (scheme base) (scheme cxr))
  (begin
    (define weapon-durability 200) ; hits until it is broken
    (define armor-durability 100)

    ;; How well something works: as new until half worn, and half as well once broken.
    (define (wear-factor wear durability)
      (min 1 (- 3/2 (/ wear durability))))

    ;; A broken thing is worth half as much, and mending it costs the other half, so that nobody
    ;; profits by mending things to sell.
    (define (repair-value value wear durability)
      (exact (round (* 1/2 value (/ wear durability)))))
    (define (worn-value value wear durability)
      (- value (repair-value value wear durability)))

    ;; (effect kind-of-gear title help); (ashmoor game_gear) carries out the effect.
    (define enchantments
      '((ember weapon "Embers" "burns whatever it hits")
        (rot weapon "Rot" "poisons whatever it hits")
        (thirst weapon "Thirst" "drinks health for its wielder")
        (mending armor "Mending" "heals its wearer when struck")
        (cinders armor "Cinders" "burns whoever strikes its wearer")
        (breath armor "Long Breath" "gives back fatigue when struck")))

    ;; The effects that a weapon or an armor can take.
    (define (enchantments-for kind)
      (let loop ((es enchantments))
        (cond ((null? es) '())
              ((eq? (cadr (car es)) kind) (cons (car (car es)) (loop (cdr es))))
              (else (loop (cdr es))))))
    (define (enchantment-title effect) (caddr (assq effect enchantments)))
    (define (enchantment-help effect) (cadddr (assq effect enchantments)))

    (define enchantment-effect car)
    (define enchantment-magnitude cadr)
    (define enchantment-charges caddr)
    (define enchantment-most cadddr)

    (define (enchanted-name name enchantment)
      (if enchantment (string-append name " of " (enchantment-title (enchantment-effect enchantment))) name))

    ;; A soul is as strong as its owner's health was.
    (define (soul-magnitude soul) (min 12 (+ 2 (quotient soul 12))))
    (define (soul-charges soul) (min 120 (+ 10 soul)))

    (define (enchant-with effect soul)
      (list effect (soul-magnitude soul) (soul-charges soul) (soul-charges soul)))
    (define (recharge-with enchantment soul)
      (with-charges enchantment (min (enchantment-most enchantment) (+ (enchantment-charges enchantment) (soul-charges soul)))))
    (define (spend-charge enchantment) (with-charges enchantment (- (enchantment-charges enchantment) 1)))
    (define (with-charges e charges)
      (list (enchantment-effect e) (enchantment-magnitude e) charges (enchantment-most e)))

    ;; In marks, on top of what the thing itself is worth.
    (define (enchantment-value enchantment)
      (if enchantment (+ (* 10 (enchantment-magnitude enchantment)) (enchantment-charges enchantment)) 0))

    ;; Whether x is an enchantment for this kind of gear, or #f.
    (define (valid-enchantment? x kind)
      (or (not x)
          (and (list? x) (= (length x) 4)
               (memq (car x) (enchantments-for kind))
               (exact-integer? (cadr x)) (<= 1 (cadr x) 12)
               (exact-integer? (caddr x)) (exact-integer? (cadddr x)) (<= 0 (caddr x) (cadddr x) 120))))))
