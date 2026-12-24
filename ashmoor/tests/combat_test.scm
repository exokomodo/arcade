(import (scheme base) (check) (ashmoor rng) (ashmoor character) (ashmoor combat))

(define ashguard (make-character (car classes)))
(define emberwright (make-character (cadr classes)))
(define cinder-dart (car spells))

;; (15 + 30 + 8 + 4) * 1.25 - 5
(check-equal "rested swing" 66 (melee-chance ashguard 5))
(check-equal "chance floors at 5" 5 (melee-chance ashguard 500))
(check-equal "chance caps at 95" 95 (melee-chance ashguard -500))

(let ((tired (make-character (car classes))))
  (character-fatigue-set! tired 0)
  (check-true "tired arms miss more" (< (melee-chance tired 5) (melee-chance ashguard 5))))

(check-equal "armor absorbs" 2 (absorb-damage 5 8))
(check-equal "always at least 1" 1 (absorb-damage 1 100))
(check-equal "no armor, full damage" 7 (absorb-damage 7 0))
(check-near "mail rating" 8 (armor-rating ashguard))

(check-true "battlemages cast more surely"
            (> (cast-chance emberwright cinder-dart) (cast-chance ashguard cinder-dart)))
;; (2 * 30 + 50 / 5 + 40 / 10 - 10) * 1.25
(check-equal "emberwright dart" 80 (cast-chance emberwright cinder-dart))

(check-true "damage in range"
            (let ((rng (make-rng 3)))
              (let loop ((i 0))
                (or (= i 50)
                    (let ((d (melee-damage ashguard rng)))
                      (and (<= 3 d 9) (loop (+ i 1))))))))

(check-true "rolls are seeded"
            (equal? (map (lambda (i) (roll! (make-rng 11) 50)) '(1 2 3))
                    (map (lambda (i) (roll! (make-rng 11) 50)) '(1 2 3))))
(check-false "0% never lands" (roll! (make-rng 4) 0))
(check-true "100% always lands" (roll! (make-rng 4) 100))

(check-done)
