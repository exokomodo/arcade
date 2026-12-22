;; Between-wave upgrade shop: four random upgrades, bought with scrap.
(define-library (rogue-type shop)
  (export make-shop shop-items shop-selected shop-key! apply-upgrade!
          item-name item-desc item-cost item-purchased?)
  (import (scheme base) (rogue-type rng) (rogue-type player) (rogue-type forcepod))
  (begin
    (define pool
      '#(("Rapid Fire" "Shoot faster" 5 fire-rate)
         ("Damage Up" "+1 bullet damage" 8 damage)
         ("Speed Boost" "Move faster" 4 speed)
         ("Hull Repair" "Restore 2 HP" 6 hp)
         ("Max HP Up" "+1 max HP" 10 max-hp)
         ("Bullet Speed" "Faster projectiles" 5 bullet-speed)
         ("Force Pod Upgrade" "+Damage & absorb radius" 12 pod)))
    (define offered 4)

    (define-record-type <item>
      (make-item name desc cost stat purchased)
      item?
      (name item-name)
      (desc item-desc)
      (cost item-cost)
      (stat item-stat)
      (purchased item-purchased? %purchased-set!))

    (define-record-type <shop>
      (%make-shop items selected)
      shop?
      (items shop-items)
      (selected shop-selected %selected-set!)) ; 0-based

    ;; Partial Fisher-Yates over the pool.
    (define (make-shop rng)
      (let ((deck (vector-copy pool)))
        (let loop ((i (- (vector-length deck) 1)) (left offered) (items '()))
          (if (= left 0)
              (%make-shop (reverse items) 0)
              (let* ((j (rng-int! rng 0 i)) (chosen (vector-ref deck j)))
                (vector-set! deck j (vector-ref deck i))
                (loop (- i 1) (- left 1)
                      (cons (make-item (car chosen) (cadr chosen) (list-ref chosen 2)
                                       (list-ref chosen 3) #f)
                            items)))))))

    (define (apply-upgrade! p stat)
      (case stat
        ((fire-rate) (player-fire-rate-set! p (max 0.04 (- (player-fire-rate p) 0.02))))
        ((damage) (player-bullet-damage-set! p (+ (player-bullet-damage p) 1)))
        ((speed) (player-speed-set! p (+ (player-speed p) 40)))
        ((hp) (player-hp-set! p (min (player-max-hp p) (+ (player-hp p) 2))))
        ((max-hp) (player-max-hp-set! p (+ (player-max-hp p) 1)))
        ((bullet-speed) (player-bullet-speed-set! p (+ (player-bullet-speed p) 100)))
        ((pod) (pod-upgrade! (player-pod p)))))

    (define (buy! shop p)
      (let ((item (list-ref (shop-items shop) (shop-selected shop))))
        (when (>= (player-scrap p) (item-cost item))
          (player-scrap-set! p (- (player-scrap p) (item-cost item)))
          (apply-upgrade! p (item-stat item))
          (%purchased-set! item #t))))

    ;; Returns #t when the player leaves the shop.
    (define (shop-key! shop key p)
      (case key
        ((up w) (%selected-set! shop (max 0 (- (shop-selected shop) 1))) #f)
        ((down s) (%selected-set! shop (min (- offered 1) (+ (shop-selected shop) 1))) #f)
        ((return space z) (buy! shop p) #f)
        ((escape x) #t)
        (else #f)))))
