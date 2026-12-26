;; Tests atomic save/load, build sharing codes, and cartridge integration.
(import (scheme base) (scheme char) (scheme file) (scheme inexact) (scheme load)
        (scheme process-context) (scheme write) (check)
        (kaiju sphere) (kaiju world) (kaiju build) (kaiju campaign) (kaiju save))
(load "kaiju/tests/driver.scm")

;; -- Helpers -------------------------------------------------------------------------------
(define code-alphabet "0123456789ABCDEFGHJKMNPQRSTVWXYZ")
(define (digit->ch d) (string-ref code-alphabet d))
(define (ch->digit ch)
  (let ((u (char-upcase ch)) (n (string-length code-alphabet)))
    (let loop ((i 0))
      (cond ((= i n) #f)
            ((char=? u (string-ref code-alphabet i)) i)
            (else (loop (+ i 1)))))))

(define (pack-fields fields)
  (let loop ((fs fields) (acc 0))
    (if (null? fs)
        acc
        (loop (cdr fs) (+ (* acc (caar fs)) (cdar fs))))))

(define (make-raw-code q-bulk q-legs q-tail q-jaw
                       i-crest i-claws i-back i-tail-tip i-breath i-stance
                       hide belly plate reserved)
  (let* ((packed (pack-fields
                  (list (cons 128 q-bulk)
                        (cons 128 q-legs)
                        (cons 128 q-tail)
                        (cons 128 q-jaw)
                        (cons 4 i-crest)
                        (cons 4 i-claws)
                        (cons 4 i-back)
                        (cons 4 i-tail-tip)
                        (cons 4 i-breath)
                        (cons 4 i-stance)
                        (cons 8 hide)
                        (cons 8 belly)
                        (cons 8 plate)
                        (cons 2 reserved))))
         (digits (let loop ((k 10) (val packed) (out '()))
                   (if (= k 0) out (loop (- k 1) (quotient val 32) (cons (modulo val 32) out)))))
         (chk (let loop ((ds digits) (acc 17))
                (if (null? ds) (modulo acc 1021) (loop (cdr ds) (modulo (+ (* acc 37) (car ds) 1) 1021)))))
         (c0 (quotient chk 32))
         (c1 (modulo chk 32)))
    (string #\K #\J #\1 #\-
            (digit->ch (list-ref digits 0))
            (digit->ch (list-ref digits 1))
            (digit->ch (list-ref digits 2))
            (digit->ch (list-ref digits 3))
            #\-
            (digit->ch (list-ref digits 4))
            (digit->ch (list-ref digits 5))
            (digit->ch (list-ref digits 6))
            (digit->ch (list-ref digits 7))
            #\-
            (digit->ch (list-ref digits 8))
            (digit->ch (list-ref digits 9))
            (digit->ch c0)
            (digit->ch c1))))

(define (replace-char s i ch)
  (let ((copy (string-copy s)))
    (string-set! copy i ch)
    copy))

(define (make-custom-build bulk legs tail jaw crest claws back tail-tip breath stance hide belly plate)
  (let* ((b default-build)
         (b (build-with-prop b 'bulk bulk))
         (b (build-with-prop b 'legs legs))
         (b (build-with-prop b 'tail tail))
         (b (build-with-prop b 'jaw jaw))
         (b (build-with-part b 'crest crest))
         (b (build-with-part b 'claws claws))
         (b (build-with-part b 'back back))
         (b (build-with-part b 'tail-tip tail-tip))
         (b (build-with-part b 'breath breath))
         (b (build-with-part b 'stance stance))
         (b (build-with-paint b 'hide hide))
         (b (build-with-paint b 'belly belly))
         (b (build-with-paint b 'plate plate)))
    b))

(define (check-build-roundtrip-tol label b)
  (let* ((code (encode-build b))
         (decoded (decode-build code)))
    (check-true (string-append label " encoded") (and (string? code) (= (string-length code) 18)))
    (check-equal (string-append label " deterministic") code (encode-build b))
    (check-true (string-append label " decoded") (build? decoded))
    (check-true (string-append label " bulk tol <= 0.01") (<= (abs (- (build-bulk b) (build-bulk decoded))) 0.0100001))
    (check-true (string-append label " legs tol <= 0.01") (<= (abs (- (build-legs b) (build-legs decoded))) 0.0100001))
    (check-true (string-append label " tail tol <= 0.01") (<= (abs (- (build-tail b) (build-tail decoded))) 0.0100001))
    (check-true (string-append label " jaw tol <= 0.01") (<= (abs (- (build-jaw b) (build-jaw decoded))) 0.0100001))
    (for-each (lambda (slot)
                (check-equal (string-append label " part") (build-part b slot) (build-part decoded slot)))
              part-slots)
    (check-equal (string-append label " hide") (build-hide-idx b) (build-hide-idx decoded))
    (check-equal (string-append label " belly") (build-belly-idx b) (build-belly-idx decoded))
    (check-equal (string-append label " plate") (build-plate-idx b) (build-plate-idx decoded))))

;; -- Build sharing code round-trips --------------------------------------------------------
(let ((code (encode-build default-build)))
  (check-true "default code starts with KJ1-" (and (string? code) (string=? "KJ1-" (substring code 0 4))))
  (check-equal "default code length" 18 (string-length code))
  (check-true "default exact roundtrip" (build-equal? default-build (decode-build code)))
  (check-true "lowercase and whitespace tolerated"
              (build-equal? default-build (decode-build (string-append "  " (string-downcase code) "\n")))))

(for-each
 (lambda (pr)
   (let* ((name (vector-ref pr 0))
          (b (vector-ref pr 2))
          (code (encode-build b))
          (decoded (decode-build code)))
     (check-true (string-append "preset exact roundtrip: " name)
                 (and (build? decoded) (build-equal? b decoded)))))
 build-presets)

;; Min and max extreme bounds.
(let ((lo-build (make-custom-build 0.7 0.7 0.6 0.7 'none 'standard 'plates 'taper 'fire 'biped 0 0 0))
      (hi-build (make-custom-build 1.4 1.4 1.5 1.4 'visor 'four-arms 'wings 'thresher 'acid 'hopper
                                   (- (vector-length hide-palette) 1)
                                   (- (vector-length belly-palette) 1)
                                   (- (vector-length plate-palette) 1))))
  (check-true "min bounds exact roundtrip" (build-equal? lo-build (decode-build (encode-build lo-build))))
  (check-true "max bounds exact roundtrip" (build-equal? hi-build (decode-build (encode-build hi-build)))))

;; 20 varied custom builds via deterministic LCG.
(define rng-state 424242)
(define (roll)
  (set! rng-state (modulo (+ (* rng-state 1103515245) 12345) 2147483648))
  (/ (inexact rng-state) 2147483648.0))
(do ((i 0 (+ i 1))) ((= i 20))
  (check-build-roundtrip-tol (string-append "custom-" (number->string i)) (random-build 4 roll)))

(check-false "encode-build rejects non-build" (encode-build 'not-a-build))

;; -- Build sharing code rejection ----------------------------------------------------------
(for-each
 (lambda (bad)
   (check-false "decode-build rejects malformed input" (decode-build bad)))
 (list #f 42 '() "" "KJ1" "KJ1-0000-0000-000" "KJ1-0000-0000-00000"
       "KJ2-0000-0000-0000" "XX1-0000-0000-0000"
       "KJ10000-0000-00000" "KJ1-00000000-00000"
       "KJ1-IIII-0000-0000" "KJ1-LLLL-0000-0000"
       "KJ1-OOOO-0000-0000" "KJ1-UUUU-0000-0000"
       "KJ1-!!!!-0000-0000"))

(let ((valid (encode-build (vector-ref (list-ref build-presets 1) 2))))
  (for-each
   (lambda (idx)
     (let* ((orig (ch->digit (string-ref valid idx)))
            (alt (digit->ch (modulo (+ orig 1) 32))))
       (check-false "single-char corruption rejected" (decode-build (replace-char valid idx alt)))))
   '(4 5 6 7 9 10 11 12 14 15 16 17))
  ;; Adjacent transposition rejected (pick two differing adjacent chars in payload).
  (let loop ((pairs '((4 5) (5 6) (6 7) (9 10) (10 11) (11 12) (14 15))))
    (when (pair? pairs)
      (let ((a (caar pairs)) (b (cadar pairs)))
        (if (not (char=? (string-ref valid a) (string-ref valid b)))
            (let ((swapped (string-copy valid)))
              (string-set! swapped a (string-ref valid b))
              (string-set! swapped b (string-ref valid a))
              (check-false "adjacent transposition rejected" (decode-build swapped)))
            (loop (cdr pairs)))))))

;; Out-of-range fields with valid checksums must all be rejected.
(for-each
 (lambda (code)
   (check-false "out-of-range build code rejected" (decode-build code)))
 (list (make-raw-code 71 30 40 30 0 0 0 0 0 0 0 0 0 0)   ; q-bulk > 70
       (make-raw-code 30 99 40 30 0 0 0 0 0 0 0 0 0 0)   ; q-legs > 70
       (make-raw-code 30 30 91 30 0 0 0 0 0 0 0 0 0 0)   ; q-tail > 90
       (make-raw-code 30 30 40 120 0 0 0 0 0 0 0 0 0 0)  ; q-jaw > 70
       (make-raw-code 30 30 40 30 0 0 0 0 0 0 0 6 0 0)   ; belly >= 6
       (make-raw-code 30 30 40 30 0 0 0 0 0 0 0 0 7 0)   ; plate >= 7
       (make-raw-code 30 30 40 30 0 0 0 0 0 0 0 0 0 1))) ; reserved != 0

;; -- Pure save serialization ---------------------------------------------------------------
(define sample-build (vector-ref (list-ref build-presets 3) 2))
(define sample-eaten '((0 5 1.0 0.0 0.0) (1 6 0.0 1.0 0.0)))
(define sample-save (make-save-data 12345 1 180.5 sample-build 72.25 sample-eaten))

(check-equal "save-version is 1" 1 save-version)
(check-true "save-data?" (save-data? sample-save))
(check-false "non-save rejected by save-data?" (save-data? '(1 2 3)))
(check-equal "accessor version" 1 (save-data-version sample-save))
(check-equal "accessor seed" 12345 (save-data-seed sample-save))
(check-equal "accessor planet" 1 (save-data-planet sample-save))
(check-near "accessor height" 180.5 (save-data-height sample-save))
(check-true "accessor build" (build-equal? sample-build (save-data-build sample-save)))
(check-near "accessor health" 72.25 (save-data-health sample-save))
(check-equal "accessor eaten" sample-eaten (save-data-eaten sample-save))

(let* ((sexp (save->sexp sample-save))
       (rt (sexp->save sexp)))
  (check-true "sexp round-trips" (save-data? rt))
  (check-equal "rt version" 1 (save-data-version rt))
  (check-equal "rt seed" 12345 (save-data-seed rt))
  (check-equal "rt planet" 1 (save-data-planet rt))
  (check-near "rt height" 180.5 (save-data-height rt))
  (check-near "rt health" 72.25 (save-data-health rt))
  (check-true "rt build" (build-equal? sample-build (save-data-build rt)))
  (check-equal "rt eaten" sample-eaten (save-data-eaten rt)))

(define (sexp-with-field sexp key val)
  (cons (car sexp)
        (map (lambda (entry)
               (if (eq? (car entry) key) (list key val) entry))
             (cdr sexp))))

(define (sexp-without-field sexp key)
  (cons (car sexp)
        (let loop ((xs (cdr sexp)) (out '()))
          (cond ((null? xs) (reverse out))
                ((eq? (caar xs) key) (loop (cdr xs) out))
                (else (loop (cdr xs) (cons (car xs) out)))))))

(define (sexp-with-build-field sexp key val)
  (cons (car sexp)
        (map (lambda (entry)
               (if (eq? (car entry) 'build)
                   (cons 'build
                         (map (lambda (bentry)
                                (if (eq? (car bentry) key) (list key val) bentry))
                              (cdr entry)))
                   entry))
             (cdr sexp))))

(let ((base (save->sexp sample-save))
      (too-many-eaten (let loop ((i 0) (out '()))
                        (if (= i (+ max-eaten 1)) out (loop (+ i 1) (cons '(0 5 1.0 0.0 0.0) out))))))
  (for-each
   (lambda (bad)
     (check-false "sexp->save rejects invalid data" (sexp->save bad)))
   (list 42 '() '(wrong-tag (version 1))
         (sexp-without-field base 'version)
         (sexp-with-field base 'version 0)
         (sexp-with-field base 'version 2)
         (sexp-with-field base 'version 1.0)
         (sexp-with-field base 'seed 1.5)
         (sexp-with-field base 'planet -1)
         (sexp-with-field base 'planet 5)
         (sexp-with-field base 'height 7.5)
         (sexp-with-field base 'height 2501.0)
         (sexp-with-field base 'height +nan.0)
         (sexp-with-field base 'height +inf.0)
         (sexp-with-field base 'health -1.0)
         (sexp-with-field base 'health 100.5)
         (sexp-with-build-field base 'claws 'laser-hands)
         (sexp-with-build-field base 'bulk 2.0)
         (sexp-with-build-field base 'hide 99)
         (sexp-with-field base 'eaten '((9 5 1.0 0.0 0.0)))
         (sexp-with-field base 'eaten '((0 5 0.0 0.0 0.0)))
         (sexp-with-field base 'eaten too-many-eaten))))

;; The campaign record is optional, so saves from before it still load.
(let* ((camp (campaign-win (campaign-mark (campaign-add (new-campaign 1) 'rivals 3) 'visited 2)))
       (sexp (save->sexp (make-save-data 5 2 2500.0 sample-build 100.0 '() camp))))
  (check-equal "campaign round-trips" camp (save-data-campaign (sexp->save sexp)))
  (check-equal "older save starts a fresh campaign" (new-campaign)
               (save-data-campaign (sexp->save (sexp-without-field sexp 'campaign))))
  (check-false "damaged campaign rejected" (sexp->save (sexp-with-field sexp 'campaign 'junk))))

;; -- File I/O in TEST_TMPDIR ---------------------------------------------------------------
(define test-dir (or (get-environment-variable "TEST_TMPDIR") "/tmp"))
(define test-path (string-append test-dir "/kaiju-save-test.scm"))
(define tmp-path (string-append test-path ".tmp"))
(when (file-exists? test-path) (delete-file test-path))
(when (file-exists? tmp-path) (delete-file tmp-path))

(let ((sp (save-path))
      (suffix "/.kaiju-save.scm"))
  (check-true "save-path ends with /.kaiju-save.scm"
              (and (string? sp)
                   (>= (string-length sp) (string-length suffix))
                   (string=? suffix (substring sp (- (string-length sp) (string-length suffix)) (string-length sp))))))

(check-false "missing file returns #f" (read-save-file test-path))
(check-false "#f path returns #f on read" (read-save-file #f))
(check-false "#f path returns #f on write" (write-save-file! sample-save #f))
(check-false "unwritable path returns #f" (write-save-file! sample-save "/nonexistent/dir/kaiju-save.scm"))

(check-true "write-save-file! succeeds" (write-save-file! sample-save test-path))
(check-false ".tmp sibling cleaned up" (file-exists? tmp-path))
(let ((loaded (read-save-file test-path)))
  (check-true "read-save-file returns save" (save-data? loaded))
  (check-equal "file rt planet" 1 (save-data-planet loaded))
  (check-near "file rt height" 180.5 (save-data-height loaded))
  (check-true "file rt build" (build-equal? sample-build (save-data-build loaded)))
  (check-near "file rt health" 72.25 (save-data-health loaded))
  (check-equal "file rt eaten" sample-eaten (save-data-eaten loaded)))

;; Overwriting an existing save safely.
(define alt-build (vector-ref (list-ref build-presets 2) 2))
(define updated-save (make-save-data 999 2 640.0 alt-build 41.0 '((2 4 0.0 0.0 1.0))))
(check-true "overwrite succeeds" (write-save-file! updated-save test-path))
(check-false ".tmp cleaned up after overwrite" (file-exists? tmp-path))
(let ((loaded (read-save-file test-path)))
  (check-equal "overwrite seed" 999 (save-data-seed loaded))
  (check-equal "overwrite planet" 2 (save-data-planet loaded))
  (check-near "overwrite height" 640.0 (save-data-height loaded))
  (check-true "overwrite build" (build-equal? alt-build (save-data-build loaded)))
  (check-near "overwrite health" 41.0 (save-data-health loaded)))

;; Crash recovery from valid staged .tmp when main file is corrupted.
(check-true "stage valid .tmp" (write-save-file! sample-save tmp-path))
(call-with-output-file test-path (lambda (port) (display "(kaiju-save (broken" port)))
(let ((recovered (read-save-file test-path)))
  (check-true "recovers from valid .tmp" (save-data? recovered))
  (check-equal "recovered seed matches staged .tmp" 12345 (save-data-seed recovered)))
(when (file-exists? tmp-path) (delete-file tmp-path))

;; Corrupted files, empty file, trailing garbage, wrong version, out-of-range fields.
(let ((valid-str (let ((out (open-output-string)))
                   (write (save->sexp sample-save) out)
                   (get-output-string out)))
      (old-ver-str (let ((out (open-output-string)))
                     (write (sexp-with-field (save->sexp sample-save) 'version 0) out)
                     (get-output-string out)))
      (new-ver-str (let ((out (open-output-string)))
                     (write (sexp-with-field (save->sexp sample-save) 'version 99) out)
                     (get-output-string out)))
      (bad-field-str (let ((out (open-output-string)))
                       (write (sexp-with-field (save->sexp sample-save) 'height 9999.0) out)
                       (get-output-string out))))
  (for-each
   (lambda (junk)
     (call-with-output-file test-path (lambda (port) (display junk port)))
     (check-false "corrupt/bad file returns #f" (read-save-file test-path)))
   (list "" "(kaiju-save (version 1" "42"
         (string-append valid-str " extra")
         old-ver-str new-ver-str bad-field-str)))

;; Recover cleanly by writing a fresh save after corruption.
(check-true "write after corruption succeeds" (write-save-file! sample-save test-path))
(check-true "read after corruption recovery succeeds" (save-data? (read-save-file test-path)))

;; -- Rival pool ----------------------------------------------------------------------------
(define pool-path (string-append test-dir "/kaiju-rivals-test.scm"))
(define pool-tmp (string-append pool-path ".tmp"))
(define (delete-if-there! p) (when (file-exists? p) (delete-file p)))
(define (write-lines! path lines)
  (delete-if-there! path)
  (call-with-output-file path
    (lambda (port) (for-each (lambda (l) (display l port) (newline port)) lines))))
(define (rival-code n) (encode-build (build-with-prop default-build 'bulk (+ 0.7 (* 0.01 n)))))
(define (rival-codes from to)
  (if (>= from to) '() (cons (rival-code from) (rival-codes (+ from 1) to))))
(delete-if-there! pool-path)
(delete-if-there! pool-tmp)

(check-equal "missing pool file is empty" '() (load-rival-pool pool-path))
(check-true "pool saves" (save-rival-pool! (rival-codes 0 3) pool-path))
(check-equal "pool round-trips in order" (rival-codes 0 3) (load-rival-pool pool-path))
(check-false "pool save cleans up staging file" (file-exists? pool-tmp))
(check-true "pool overwrites" (save-rival-pool! (list (rival-code 5)) pool-path))
(check-equal "overwritten pool" (list (rival-code 5)) (load-rival-pool pool-path))
(check-false "pool save fails without its directory" (save-rival-pool! '() (string-append test-dir "/nope/rivals.scm")))

;; Duplicates, in either letter case, are kept once.
(check-equal "adding a duplicate changes nothing" (rival-codes 0 2) (rival-pool-add (rival-codes 0 2) (rival-code 0)))
(check-equal "adding a lowercase duplicate changes nothing"
             (rival-codes 0 2) (rival-pool-add (rival-codes 0 2) (string-downcase (rival-code 1))))
(check-equal "adding junk changes nothing" (rival-codes 0 2) (rival-pool-add (rival-codes 0 2) "KJ1-BAD!-CODE-0000"))
(check-equal "adding a non-string changes nothing" '() (rival-pool-add '() 42))
(save-rival-pool! (append (rival-codes 0 2) (rival-codes 0 2)) pool-path)
(check-equal "saved pool is deduplicated" (rival-codes 0 2) (load-rival-pool pool-path))

;; The cap drops the oldest entries, both when saving and when loading.
(save-rival-pool! (rival-codes 0 (+ max-rivals 3)) pool-path)
(check-equal "saved pool is capped" (rival-codes 3 (+ max-rivals 3)) (load-rival-pool pool-path))
(write-lines! pool-path (rival-codes 0 (+ max-rivals 3)))
(check-equal "loaded pool is capped" (rival-codes 3 (+ max-rivals 3)) (load-rival-pool pool-path))

;; Corrupt lines are skipped, and nothing in the file is evaluated.
(write-lines! pool-path
              (list "; hand-edited" "(error \"evaluated!\")" "\"" "" (rival-code 1) "\"KJ1-0000-0000-0000\""
                    ")))((" (string-append "  \"" (rival-code 2) "\"  ") "42"))
(check-equal "corrupt entries are ignored" (rival-codes 1 3) (load-rival-pool pool-path))

;; An overwrite interrupted after staging loses nothing.
(write-lines! pool-path (list (substring (rival-code 1) 0 9)))
(write-lines! pool-tmp (rival-codes 1 3))
(check-equal "pool recovers from staging file" (rival-codes 1 3) (load-rival-pool pool-path))
(delete-if-there! pool-tmp)

;; -- Cartridge wiring tests ----------------------------------------------------------------
(define pressed '())
(set! km/key-pressed? (lambda (k) (and (memv k pressed) #t)))
(define (tap-key! k)
  (set! pressed (list k))
  (km-update (/ 1.0 60.0))
  (set! pressed '()))

(define cart-save-path (string-append test-dir "/kaiju-cart-save.scm"))
(when (file-exists? cart-save-path) (delete-file cart-save-path))

;; Configure cartridge state, eat a building, and save.
(grow-to! 120.0)
(set-player-build! alt-build)
(set! health 64.5)
(set! eaten-log '())
(set! eaten-log-len 0)
(set! pending-eaten '())
(go-to! town)
(set! split-budget 100000)
(look-around!)
(let ((bldg (find building?)))
  (check-true "found a building to eat" (and bldg #t))
  (swallow! bldg 0.0))
(check-true "eaten-log recorded entry" (pair? eaten-log))
(define saved-eaten-count (length eaten-log))
(check-true "save-state! writes file" (save-state! cart-save-path))

;; Mutate cartridge state completely, then load back.
(set-player-build! default-build)
(set! health 100.0)
(set! eaten-log '())
(set! eaten-log-len 0)
(set! pending-eaten '())
(set-foot-on! 1)
(grow-to! 8.0)
(check-equal "mutated planet is 1" 1 here)
(check-true "load-state! succeeds" (load-state! cart-save-path))
(check-equal "restored planet is 0" 0 here)
(check-near "restored height" 120.0 height)
(check-near "restored health" 64.5 health)
(check-true "restored build" (build-equal? alt-build player-build))
(check-equal "restored eaten-log length" saved-eaten-count (length eaten-log))

;; Manual save/load hotkeys O (111) and L (108) round-trip through (save-path).
(let ((default-path (save-path)))
  (when (file-exists? default-path) (delete-file default-path))
  (set! flight #f)
  (set! down-until #f)
  (set! health 55.0)
  (grow-to! 95.0)
  (set-player-build! sample-build)
  (tap-key! 111)
  (check-true "O hotkey saved to default path" (file-exists? default-path))
  (set! health 99.0)
  (grow-to! 12.0)
  (set-player-build! default-build)
  (tap-key! 108)
  (check-near "L hotkey restored height" 95.0 height)
  (check-near "L hotkey restored health" 55.0 health)
  (check-true "L hotkey restored build" (build-equal? sample-build player-build)))

;; Build sharing helpers in cartridge.
(grow-to! 120.0) ; Stage 3
(let ((code (encode-build sample-build)))
  (check-true "apply-build-code! accepts valid code at stage 3" (apply-build-code! code))
  (check-true "full build preserved at stage 3" (build-equal? sample-build player-build))
  (check-equal "copy-build-code matches player-build" code (copy-build-code))
  (check-false "apply-build-code! rejects invalid code" (apply-build-code! "KJ1-BAD!-CODE-0000"))
  (check-true "rejected code leaves build unchanged" (build-equal? sample-build player-build))
  (grow-to! 8.0) ; Stage 1
  (check-true "apply-build-code! trims to stage 1 budget" (apply-build-code! code))
  (check-true "applied build valid at stage 1" (build-valid? player-build 1)))

;; PRESETS tab renders cleanly with build code bar.
(open-editor!)
(set! editor-tab 3)
(km-draw)
(close-editor!)

;; arrive! triggers autosave.
(let ((default-path (save-path)))
  (when (file-exists? default-path) (delete-file default-path))
  (set! health 77.0)
  (grow-to! 140.0)
  (set! flight (make-flight))
  (arrive!)
  (check-true "arrive! autosaves" (file-exists? default-path))
  (let ((loaded (read-save-file default-path)))
    (check-true "arrive! save is valid" (save-data? loaded))
    (check-near "arrive! saved height" 140.0 (save-data-height loaded))
    (check-near "arrive! saved health" 77.0 (save-data-health loaded))))

(check-done)
