;; Drives the real cartridge's input and drawing through the spellmaking screen.
;; include resolves against the runfiles root, where Bazel runs tests.
(import (scheme base) (check))
(include "ashmoor/main.scm")

(define drawn '())
(define base-text text)
(set! text (lambda (str . rest)
             (set! drawn (cons str drawn))
             (apply base-text str rest)))

(define (contains? str sub)
  (let ((n (string-length sub)))
    (let loop ((i 0))
      (and (<= (+ i n) (string-length str))
           (or (string=? (substring str i (+ i n)) sub) (loop (+ i 1)))))))

(define (drew? sub)
  (let loop ((ds drawn))
    (and (pair? ds) (or (contains? (car ds) sub) (loop (cdr ds))))))

(define (draw!)
  (set! drawn '())
  (km-draw))

(define pressed '())
(define mods 0)
(set! km/key-pressed? (lambda (code) (and (memv code pressed) #t)))
(set! km/mods (lambda () mods))

(define (type! . codes)
  (for-each (lambda (code)
              (set! pressed (list code))
              (km-update 1/60)
              (set! pressed '()))
            codes))

(km-init)
(start-run! game 42 (car classes))
(character-gold-set! (game-character game) 5000)
(game-teleport! game 14.5 7.8 (* -0.5 pi))
(type! 101)
(draw!)
(check-true "topic drawn" (drew? "Craft Custom Spell"))
(type! 101)
(check-equal "spellmaking open" 'spellmake (game-state game))
(check-equal "the opening E is not typed" "Barnaby's Hex" (game-spellmake-name game))
(draw!)
(for-each (lambda (s) (check-true s (drew? s)))
          '("Barnaby's Hex" "Fire Damage" "School" "Range" "Magicka" "Cast chance" "Price"))

;; Letters bound to other keys, V for mute included, are plain text in the name.
(type! 130)
(set! mods 1)
(type! 118)
(set! mods 0)
(type! 118 32 39 101)
(check-equal "typed into the name" "Barnaby's HexVv 'e" (game-spellmake-name game))
(check-false "V did not mute" (mixer-muted? audio-mixer))

;; Fill all four effects and draw on every row, rich and poor.
(type! 131 131 13 131 13 131 13)
(check-equal "four effects" 4 (length (game-spellmake-effects game)))
(do ((i 0 (+ i 1))) ((= i 7))
  (character-gold-set! (game-character game) (if (even? i) 0 5000))
  (draw!)
  (check-true "price drawn" (drew? "marks"))
  (type! 131))
(type! 27)
(check-equal "closed" 'explore (game-state game))

;; HUD and a crowded character sheet keep the active custom spell visible.
(character-gold-set! (game-character game) 5000)
(do ((i 0 (+ i 1))) ((= i 15))
  (game-craft-spell! game (string-append "Hex " (number->string i)) '((feather 5 5 self))))
(draw!)
(check-true "HUD shows the custom spell" (drew? "[27] Hex 14"))
(game-key! game 'c)
(draw!)
(check-true "sheet shows the custom spell" (drew? "> 27 Hex 14"))

(check-done)
