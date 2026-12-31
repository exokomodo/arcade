(import (scheme base) (scheme file) (scheme process-context) (scheme write)
        (check) (ashmoor save))

;; Helper constructors for valid baseline fixtures.
(define (sample-character)
  '((race . hollow-kin)
    (birthsign . the-hungry-star)
    (class . "Graft-Surgeon")
    (level . 4)
    (attributes (strength . 44) (intelligence . 65) (willpower . 52) (agility . 50)
                (speed . 42) (endurance . 41) (personality . 55) (luck . 43))
    (skills (blade . 18) (armor . 12) (athletics . 15) (destruction . 22)
            (restoration . 28) (short-blade . 39) (blunt . 8) (spear . 10)
            (marksman . 9) (block . 14) (acrobatics . 16) (alteration . 24)
            (illusion . 19) (mysticism . 31) (alchemy . 42) (mercantile . 17)
            (grafting . 46))
    (skill-xp (grafting . 12.5) (short-blade . 7) (mysticism . 0))
    (level-progress . 6)
    (increases (intelligence . 4) (agility . 2))
    (max-health . 58)
    (health . 43)
    (max-magicka . 195)
    (magicka . 120)
    (max-fatigue . 187)
    (fatigue . 150.5)
    (gold . 340)
    (traits spell-absorption stunted-magicka)
    (factions (hearth-keepers . 10) (graft-guild . 35))
    (spells "Mark" "Recall"
            ((name . "Mire Whisper")
             (desc . "Makes barrow-things bicker and glow.")
             (school . illusion)
             (cost . 24)
             (value . 106)
             (effects (frenzy 20 6 target) (detect-horrors 15 8 self))))))

(define (sample-weapons)
  '(((id . gullet-mandible-blade)
     (name . "Gulp-Hilt Mandible Blade")
     (skill . blade)
     (chop . (8 . 20))
     (slash . (8 . 19))
     (thrust . (5 . 13))
     (reach . 1.65)
     (speed . 0.95)
     (weight . 11.3)
     (value . 235)
     (traits leech bleed caustic)
     (hilt . gaping-maw)
     (edge . serrated-mandible)
     (catalyst . ichor-sac)
     (equipped? . #t))
    ((id . ocular-ash-staff)
     (name . "Ocular Ash-Staff")
     (skill . blunt)
     (chop . (3 . 9))
     (slash . (3 . 8))
     (thrust . (4 . 11))
     (reach . 1.95)
     (speed . 1.15)
     (weight . 4.8)
     (value . 145)
     (traits siphon true-sight)
     (hilt . coiled-tendril)
     (edge . ash-iron)
     (catalyst . vitreous-eye)
     (equipped? . #f))))

(define (sample-save)
  (make-save-data
    1337
    '(vel-aruun . 1)
    14.25
    27.75
    -1.5707963267948966
    34.5
    (sample-character)
    '((torch . 3)
      ((id . chitin-cuirass) (name . "Carapace Cuirass") (kind . armor) (count . 1)
       (weight . 14.0) (value . 180) (slot . chest) (equipped? . #t)
       (armor-class . chitin) (rating . 18.5))
      ((id . lantern-key) (name . "Brass Eye-Key") (kind . key) (count . 1)
       (slot . #f) (charges . 0)))
    '((gaping-maw . 2) (serrated-mandible . 1) (vitreous-eye . 3) (ichor-sac . 1))
    (sample-weapons)
    '((location . (vel-aruun . 2)) (x . 9.5) (y . 12.5) (angle . 0.75))
    20
    '((31.2 . "Orlo said, \"Bring me a jaw that still bites.\"")
      (12.0 . "Descended past the mossy arch into Vel Aruun."))
    11
    4
    #t
    '(((vel-aruun . 2) (slain (0 9.5 4.5 #t) (3 7.25 8.5 #f))
         (opened (4 6))
         (traps (5 5 #t #f #t))
         (secrets (8 2))
         (items (gold 3.5 3.5 12) (potion 4.5 3.5 1))
         (explored 40 7 2)))
    '((orlo (cinderfell . 0) 9.5 10.5 1.5 0 #f #t))
    #f))

(define (replace-field sexp key value)
  (cons (car sexp)
        (map (lambda (entry)
               (if (eq? (car entry) key)
                   (list key value)
                   entry))
             (cdr sexp))))

(define (remove-field sexp key)
  (cons (car sexp)
        (let loop ((xs (cdr sexp)) (acc '()))
          (cond ((null? xs) (reverse acc))
                ((eq? (caar xs) key) (loop (cdr xs) acc))
                (else (loop (cdr xs) (cons (car xs) acc)))))))

(define (replace-alist-key alist key value)
  (map (lambda (entry)
         (if (eq? (car entry) key)
             (cons key value)
             entry))
       alist))

(define (remove-alist-key alist key)
  (let loop ((xs alist) (acc '()))
    (cond ((null? xs) (reverse acc))
          ((eq? (caar xs) key) (loop (cdr xs) acc))
          (else (loop (cdr xs) (cons (car xs) acc))))))

(define (ends-with? str suffix)
  (let ((slen (string-length str))
        (xlen (string-length suffix)))
    (and (>= slen xlen)
         (string=? (substring str (- slen xlen) slen) suffix))))

;; Version & save-path
(check-equal "save-version is 5" 5 save-version)
(let ((p (save-path)))
  (check-true "save-path is a string under TEST_TMPDIR HOME" (string? p))
  (check-true "save-path ends with /.ashmoor-save.scm" (ends-with? p "/.ashmoor-save.scm")))

;; Full round-trip: rich Lovecraftian overhaul save
(let* ((orig (sample-save))
       (sexp (save->sexp orig))
       (decoded (sexp->save sexp)))
  (check-true "save-data? recognizes record" (save-data? orig))
  (check-false "save-data? rejects non-record" (save-data? sexp))
  (check-true "save->sexp produces list" (list? sexp))
  (check-equal "envelope tag" 'ashmoor-save (car sexp))
  (check-true "sexp->save succeeds" (save-data? decoded))
  (check-equal "version" 5 (save-data-version decoded))
  (check-equal "seed" 1337 (save-data-seed decoded))
  (check-equal "location" '(vel-aruun . 1) (save-data-location decoded))
  (check-near "x" 14.25 (save-data-x decoded))
  (check-near "y" 27.75 (save-data-y decoded))
  (check-near "angle" -1.5707963267948966 (save-data-angle decoded))
  (check-near "hours" 34.5 (save-data-hours decoded))
  (check-equal "character round-trips" (sample-character) (save-data-character decoded))
  (check-equal "inventory round-trips" (save-data-inventory orig) (save-data-inventory decoded))
  (check-equal "organs round-trips" (save-data-organs orig) (save-data-organs decoded))
  (check-equal "weapons round-trips" (sample-weapons) (save-data-weapons decoded))
  (check-equal "mark round-trips" (save-data-mark orig) (save-data-mark decoded))
  (check-equal "quest-stage" 20 (save-data-quest-stage decoded))
  (check-equal "journal round-trips" (save-data-journal orig) (save-data-journal decoded))
  (check-equal "kills" 11 (save-data-kills decoded))
  (check-equal "potions" 4 (save-data-potions decoded))
  (check-equal "reliquary?" #t (save-data-reliquary? decoded))
  (check-equal "crypts round-trip" (save-data-crypts orig) (save-data-crypts decoded))
  (check-equal "re-serialized sexp identical" sexp (save->sexp decoded)))

;; Minimal round-trip: custom class alist, #f mark, empty collections, town location
(let* ((custom-char
         '((race . spore-folk)
           (birthsign . the-leap-frog)
           (class (name . "Maw-Cantor")
                  (desc . "Sings softly into barrow-mouths until they lend a tooth.")
                  (majors grafting illusion acrobatics)
                  (minors spear alchemy)
                  (favored willpower agility)
                  (specialization . magic))
           (level . 1)
           (attributes (strength . 40) (endurance . 40))
           (skills (grafting . 30) (illusion . 30))
           (max-health . 40)
           (health . 40)
           (max-magicka . 40)
           (magicka . 40)
           (max-fatigue . 160)
           (fatigue . 160)
           (gold . 25)))
       (orig (make-save-data 0 '(cinderfell . 0) 11.5 13.5 0.0 9.0
                             custom-char '() '() '() #f 0 '() 0 1 #f '() '() #f))
       (sexp (save->sexp orig))
       (decoded (sexp->save sexp)))
  (check-true "minimal custom-class save round-trips" (save-data? decoded))
  (check-equal "town location preserved" '(cinderfell . 0) (save-data-location decoded))
  (check-equal "false mark preserved" #f (save-data-mark decoded))
  (check-equal "empty organs preserved" '() (save-data-organs decoded))
  (check-equal "empty weapons preserved" '() (save-data-weapons decoded))
  (check-equal "empty journal preserved" '() (save-data-journal decoded))
  (check-equal "false reliquary? preserved" #f (save-data-reliquary? decoded))
  (check-equal "minimal sexp stable" sexp (save->sexp decoded)))

;; save->sexp rejects invalid values instead of raising
(check-false "save->sexp rejects non-record" (save->sexp '(ashmoor-save)))
(check-false "save->sexp rejects non-boolean reliquary?"
             (save->sexp (make-save-data 1 '(cinderfell . 0) 1 1 0 9 (sample-character)
                                         '() '() '() #f 0 '() 0 0 'yes '() '() #f)))
(check-false "save->sexp rejects negative seed"
             (save->sexp (make-save-data -5 '(cinderfell . 0) 1 1 0 9 (sample-character)
                                         '() '() '() #f 0 '() 0 0 #f '() '() #f)))

;; File I/O in TEST_TMPDIR
(define tmp-dir (or (get-environment-variable "TEST_TMPDIR") "/tmp"))
(define test-path (string-append tmp-dir "/ashmoor-save-test.scm"))
(define tmp-stage-path (string-append test-path ".tmp"))
(when (file-exists? test-path) (delete-file test-path))
(when (file-exists? tmp-stage-path) (delete-file tmp-stage-path))

(check-false "missing file returns #f" (read-save-file test-path))
(check-false "#f path returns #f" (read-save-file #f))
(check-false "empty path returns #f" (read-save-file ""))

(let ((s1 (sample-save)))
  (check-true "write-save-file! succeeds" (write-save-file! test-path s1))
  (check-true "save file created" (file-exists? test-path))
  (check-false "temp file cleaned up" (file-exists? tmp-stage-path))
  (let ((loaded (read-save-file test-path)))
    (check-true "read-save-file recovers record" (save-data? loaded))
    (check-equal "file seed" (save-data-seed s1) (save-data-seed loaded))
    (check-equal "file location" (save-data-location s1) (save-data-location loaded))
    (check-near "file angle" (save-data-angle s1) (save-data-angle loaded))
    (check-equal "file character" (save-data-character s1) (save-data-character loaded))
    (check-equal "file weapons" (save-data-weapons s1) (save-data-weapons loaded))
    (check-equal "file organs" (save-data-organs s1) (save-data-organs loaded))
    (check-equal "file mark" (save-data-mark s1) (save-data-mark loaded))
    (check-equal "file journal" (save-data-journal s1) (save-data-journal loaded))))

;; Overwrite existing save cleanly
(let ((s2 (make-save-data 9001 '(cinderfell . 0) 3.5 4.5 1.25 48.0
                          (sample-character) '((bandage . 2)) '((hollow-bell . 1))
                          '() #f 30 '((48.0 . "Returned the reliquary.")) 19 0 #f '() '() #f)))
  (check-true "overwrite succeeds" (write-save-file! test-path s2))
  (check-false "temp file cleaned up after overwrite" (file-exists? tmp-stage-path))
  (let ((loaded (read-save-file test-path)))
    (check-true "overwritten save reads back" (save-data? loaded))
    (check-equal "overwritten seed" 9001 (save-data-seed loaded))
    (check-equal "overwritten quest-stage" 30 (save-data-quest-stage loaded))
    (check-equal "overwritten organs" '((hollow-bell . 1)) (save-data-organs loaded)))
  ;; Invalid write leaves prior good save intact
  (check-false "invalid save write fails"
               (write-save-file! test-path (make-save-data -1 "Bad" 0 0 0 0 '() '() '() '() #f 0 '() 0 0 #f '() '() #f)))
  (check-false "no stray tmp after failed write" (file-exists? tmp-stage-path))
  (let ((still-good (read-save-file test-path)))
    (check-true "previous valid save preserved" (save-data? still-good))
    (check-equal "preserved seed" 9001 (save-data-seed still-good))))

;; Unwritable path and #f path fail gracefully
(check-false "unwritable path returns #f"
             (write-save-file! "/nonexistent/dir/ashmoor-save.scm" (sample-save)))
(check-false "#f path write returns #f" (write-save-file! #f (sample-save)))

;; Corrupted files return #f without raising
(define valid-sexp (save->sexp (sample-save)))
(for-each
  (lambda (pair)
    (call-with-output-file test-path (lambda (port) (write-string (cdr pair) port)))
    (check-false (car pair) (read-save-file test-path)))
  (list (cons "empty file" "")
        (cons "whitespace only" "   \n\t ")
        (cons "truncated sexp" "(ashmoor-save (version 1) (seed 42")
        (cons "stray close paren" ")")
        (cons "scalar datum" "42")
        (cons "dotted envelope" "(ashmoor-save . 1)")
        (cons "trailing garbage"
              (let ((out (open-output-string)))
                (write valid-sexp out)
                (write-string " junk" out)
                (get-output-string out)))))

;; Recovers cleanly after corruption
(check-true "recovers after corrupt file" (write-save-file! test-path (sample-save)))
(check-equal "recovered seed" 1337 (save-data-seed (read-save-file test-path)))

;; Incompatible versions & envelope errors
(check-false "wrong envelope tag" (sexp->save (cons 'wrong-tag (cdr valid-sexp))))
(for-each
  (lambda (bad-ver)
    (check-false "bad version rejected"
                 (sexp->save (replace-field valid-sexp 'version bad-ver))))
  '(0 -1 1 2 3 4 6 99 "1" 1.5 #f))

(check-false "missing required key" (sexp->save (remove-field valid-sexp 'mark)))
(check-false "duplicate key" (sexp->save (append valid-sexp '((kills 1)))))
(check-false "unknown extra key" (sexp->save (append valid-sexp '((mystery 123)))))
(check-false "malformed field pair" (sexp->save (cons 'ashmoor-save (cons '(version 1 2) (cddr valid-sexp)))))

;; Invalid values/ranges across every field
(define bad-char-missing-gold (remove-alist-key (sample-character) 'gold))
(define bad-char-attr-high
  (replace-alist-key (sample-character) 'attributes '((strength . 101))))
(define bad-char-attr-zero
  (replace-alist-key (sample-character) 'attributes '((strength . 0))))
(define bad-char-skill-high
  (replace-alist-key (sample-character) 'skills '((blade . 101))))
(define bad-char-skill-neg
  (replace-alist-key (sample-character) 'skills '((blade . -1))))
(define bad-char-health-over
  (replace-alist-key (sample-character) 'health 999))
(define bad-char-custom-class
  (replace-alist-key (sample-character) 'class
                     '((name . "Bad") (desc . "") (majors blade) (minors armor)
                       (favored strength) (specialization . combat))))
(define bad-char-spell
  (replace-alist-key (sample-character) 'spells
                     '(((name . "Broken") (effects (fire-damage -5 1 target))))))
(define bad-weapon (car (sample-weapons)))

(for-each
  (lambda (case-item)
    (check-false (car case-item) (sexp->save (cdr case-item))))
  (list
    (cons "negative seed" (replace-field valid-sexp 'seed -1))
    (cons "float seed" (replace-field valid-sexp 'seed 1.5))
    (cons "empty string location" (replace-field valid-sexp 'location ""))
    (cons "integer location" (replace-field valid-sexp 'location 7))
    (cons "negative x" (replace-field valid-sexp 'x -0.1))
    (cons "negative y" (replace-field valid-sexp 'y -1))
    (cons "nan angle" (replace-field valid-sexp 'angle +nan.0))
    (cons "inf angle" (replace-field valid-sexp 'angle +inf.0))
    (cons "negative hours" (replace-field valid-sexp 'hours -2.0))
    (cons "character missing gold" (replace-field valid-sexp 'character bad-char-missing-gold))
    (cons "character attr > 100" (replace-field valid-sexp 'character bad-char-attr-high))
    (cons "character attr < 1" (replace-field valid-sexp 'character bad-char-attr-zero))
    (cons "character skill > 100" (replace-field valid-sexp 'character bad-char-skill-high))
    (cons "character skill < 0" (replace-field valid-sexp 'character bad-char-skill-neg))
    (cons "character health > max-health" (replace-field valid-sexp 'character bad-char-health-over))
    (cons "character bad custom class" (replace-field valid-sexp 'character bad-char-custom-class))
    (cons "character bad spell" (replace-field valid-sexp 'character bad-char-spell))
    (cons "inventory zero count" (replace-field valid-sexp 'inventory '((torch . 0))))
    (cons "inventory negative weight"
          (replace-field valid-sexp 'inventory '(((id . lamp) (weight . -1.0)))))
    (cons "organs zero count" (replace-field valid-sexp 'organs '((gaping-maw . 0))))
    (cons "organs negative count" (replace-field valid-sexp 'organs '((gaping-maw . -2))))
    (cons "organs duplicate key"
          (replace-field valid-sexp 'organs '((gaping-maw . 1) (gaping-maw . 2))))
    (cons "weapon inverted damage range"
          (replace-field valid-sexp 'weapons (list (replace-alist-key bad-weapon 'chop '(12 . 4)))))
    (cons "weapon non-positive reach"
          (replace-field valid-sexp 'weapons (list (replace-alist-key bad-weapon 'reach 0))))
    (cons "weapon negative weight"
          (replace-field valid-sexp 'weapons (list (replace-alist-key bad-weapon 'weight -0.5))))
    (cons "mark missing angle"
          (replace-field valid-sexp 'mark '((location . (vel-aruun . 1)) (x . 1.0) (y . 2.0))))
    (cons "negative quest-stage" (replace-field valid-sexp 'quest-stage -10))
    (cons "journal empty text" (replace-field valid-sexp 'journal '((1.0 . ""))))
    (cons "journal negative hour" (replace-field valid-sexp 'journal '((-1.0 . "Oops"))))
    (cons "negative kills" (replace-field valid-sexp 'kills -1))
    (cons "negative potions" (replace-field valid-sexp 'potions -1))
    (cons "non-boolean reliquary?" (replace-field valid-sexp 'reliquary? 'true))))

(check-done)
