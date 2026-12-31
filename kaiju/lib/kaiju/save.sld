;; Versioned save/load serialization, compact build sharing codes, and the local rival pool for Kaiju.
;;
;; Note on file writes: summa Scheme's (scheme file) exposes standard R7RS-small
;; file primitives (open-*-file, call-with-*-file, file-exists?, delete-file)
;; and neither (scheme file) nor Komodo FFI exposes POSIX rename-file. To keep
;; saves crash-safe without rename-file, write-save-file! serializes and
;; validates in memory, stages the full payload into a sibling "<path>.tmp"
;; file (closing the port), writes "<path>" (closing the port), and removes
;; "<path>.tmp". read-save-file falls back to "<path>.tmp" if "<path>" is
;; missing or damaged from an interrupted overwrite.
(define-library (kaiju save)
  (export save-version max-eaten save-slots
          make-save-data save-data?
          save-data-version save-data-seed save-data-planet save-data-stage
          save-data-height save-data-build save-data-health save-data-eaten
          save-data-progression save-data-landmarks save-data-comfort save-data-campaign save-data-moment
          save->sexp sexp->save old-save-build
          save-path dev-save-path write-save-file! read-save-file read-old-build
          snapshot-path read-snapshots write-snapshot!
          build->alist parse-build encode-build decode-build
          tuning-path read-tuning-file keep-number!
          max-rivals rival-pool-path rival-pool-add load-rival-pool save-rival-pool!)
  (import (scheme base) (scheme char) (scheme file) (scheme inexact)
          (scheme process-context) (scheme read) (scheme write)
          (kaiju build) (kaiju campaign) (kaiju moment) (kaiju powers) (kaiju tuning)
          (only (kaiju sphere) min-height max-height)
          (only (kaiju progression) make-progression progression? progression->sexp sexp->progression)
          (only (kaiju map) landmark-ids)
          (only (kaiju stages) stage-of)
          (only (kaiju comfort) make-comfort comfort? comfort->sexp sexp->comfort))
  (begin
    (define save-version 3)      ; 1 and 2 are from before the campaign in #208, and only their bodies carry over
    (define save-slots 3)
    (define max-eaten 256)
    (define planet-count 6)
    (define max-eaten-level 20)

    ;; -- Save record -------------------------------------------------------------------------
    (define-record-type <save-data>
      (%make-save-data version seed planet height build health eaten progression landmarks comfort campaign moment)
      save-data?
      (version save-data-version)
      (seed save-data-seed)
      (planet save-data-planet)
      (height save-data-height)
      (build save-data-build)
      (health save-data-health)
      (eaten save-data-eaten)
      (progression save-data-progression)
      (landmarks save-data-landmarks)    ; discovered ones: ((planet id ...) ...)
      (comfort save-data-comfort)
      (campaign save-data-campaign)
      (moment save-data-moment))         ; only in snapshots, or #f: see (kaiju moment)
    (define (save-data-stage data) (campaign-stage (save-data-height data)))

    ;; Optional: progression, landmarks, comfort, and after those a campaign and then a moment. Left out,
    ;; they start fresh.
    (define (make-save-data seed planet height build health eaten . extras)
      (let-values (((progression landmarks comfort . opt-campaign)
                    (if (null? extras)
                        (values (make-progression) '() (make-comfort))
                        (apply values extras))))
        (%make-save-data save-version seed planet height build health eaten progression landmarks comfort
                         (if (pair? opt-campaign) (car opt-campaign) (new-campaign))
                         (and (pair? opt-campaign) (pair? (cdr opt-campaign)) (cadr opt-campaign)))))

    ;; -- Validation helpers ------------------------------------------------------------------
    (define (exact-int-in? x lo hi)
      (and (exact-integer? x) (>= x lo) (<= x hi)))

    (define (finite-real-in? x lo hi)
      (and (real? x) (finite? x) (>= x lo) (<= x hi)))

    (define (construct-build bulk legs tail jaw crest claws back tail-tip breath stance hide belly plate)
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

    (define (valid-alist? entries)
      (let loop ((xs entries))
        (cond ((null? xs) #t)
              ((and (pair? xs) (list? (car xs)) (pair? (car xs)) (symbol? (caar xs)))
               (loop (cdr xs)))
              (else #f))))

    (define (alist-scalar entries key)
      (let ((e (assq key entries)))
        (and e (= (length e) 2) (cadr e))))

    (define (alist-entry entries key)
      (let ((e (assq key entries)))
        (and e (= (length e) 2) e)))

    (define (alist-build entries)
      (let ((e (assq 'build entries)))
        (and e (pair? (cdr e)) (valid-alist? (cdr e)) (cdr e))))

    (define (build->alist b)
      (list (list 'bulk (build-bulk b))
            (list 'legs (build-legs b))
            (list 'tail (build-tail b))
            (list 'jaw (build-jaw b))
            (list 'crest (build-crest b))
            (list 'claws (build-claws b))
            (list 'back (build-back b))
            (list 'tail-tip (build-tail-tip b))
            (list 'breath (build-breath b))
            (list 'stance (build-stance b))
            (list 'hide (build-hide-idx b))
            (list 'belly (build-belly-idx b))
            (list 'plate (build-plate-idx b))))

    (define (parse-part entries slot)
      (let ((id (alist-scalar entries slot)))
        (and (symbol? id) (find-part slot id) id)))

    (define (parse-build entries)
      (let ((bulk (alist-scalar entries 'bulk))
            (legs (alist-scalar entries 'legs))
            (tail (alist-scalar entries 'tail))
            (jaw (alist-scalar entries 'jaw))
            (crest (parse-part entries 'crest))
            (claws (parse-part entries 'claws))
            (back (parse-part entries 'back))
            (tail-tip (parse-part entries 'tail-tip))
            (breath (parse-part entries 'breath))
            (stance (parse-part entries 'stance))
            (hide (alist-scalar entries 'hide))
            (belly (alist-scalar entries 'belly))
            (plate (alist-scalar entries 'plate)))
        (and (finite-real-in? bulk 0.7 1.4)
             (finite-real-in? legs 0.7 1.4)
             (finite-real-in? tail 0.6 1.5)
             (finite-real-in? jaw 0.7 1.4)
             crest claws back tail-tip breath stance
             (exact-int-in? hide 0 (- (vector-length hide-palette) 1))
             (exact-int-in? belly 0 (- (vector-length belly-palette) 1))
             (exact-int-in? plate 0 (- (vector-length plate-palette) 1))
             (construct-build (inexact bulk) (inexact legs) (inexact tail) (inexact jaw)
                              crest claws back tail-tip breath stance
                              hide belly plate))))

    (define (parse-eaten-entry e)
      (and (list? e)
           (= (length e) 5)
           (let ((p (list-ref e 0))
                 (lvl (list-ref e 1))
                 (x (list-ref e 2))
                 (y (list-ref e 3))
                 (z (list-ref e 4)))
             (and (exact-int-in? p 0 (- planet-count 1))
                  (exact-int-in? lvl 0 max-eaten-level)
                  (real? x) (finite? x)
                  (real? y) (finite? y)
                  (real? z) (finite? z)
                  (let ((norm2 (+ (* x x) (* y y) (* z z))))
                    (and (>= norm2 0.5) (<= norm2 1.5)))
                  (list p lvl (inexact x) (inexact y) (inexact z))))))

    (define (parse-eaten xs)
      (and (list? xs)
           (<= (length xs) max-eaten)
           (let loop ((rest xs) (out '()))
             (if (null? rest)
                 (reverse out)
                 (let ((clean (parse-eaten-entry (car rest))))
                   (and clean (loop (cdr rest) (cons clean out))))))))

    ;; Every planet at most once, with distinct IDs from its own catalog.
    (define (valid-landmarks? xs)
      (define (distinct-in? ids known)
        (or (null? ids)
            (and (memq (car ids) known)
                 (not (memq (car ids) (cdr ids)))
                 (distinct-in? (cdr ids) known))))
      (and (list? xs)
           (let loop ((xs xs) (seen '()))
             (or (null? xs)
                 (let ((e (car xs)))
                   (and (list? e)
                        (pair? e)
                        (exact-int-in? (car e) 0 (- planet-count 1))
                        (not (memv (car e) seen))
                        (distinct-in? (cdr e) (landmark-ids (car e)))
                        (loop (cdr xs) (cons (car e) seen))))))))

    ;; -- Pure s-expression serialization -----------------------------------------------------
    (define (save->sexp data)
      (and (save-data? data)
           (build? (save-data-build data))
           (progression? (save-data-progression data))
           (comfort? (save-data-comfort data))
           (append
            (list 'kaiju-save
                  (list 'version (save-data-version data))
                  (list 'seed (save-data-seed data))
                  (list 'planet (save-data-planet data))
                  (list 'height (save-data-height data))
                  (list 'stage (save-data-stage data))
                  (list 'health (save-data-health data))
                  (cons 'build (build->alist (save-data-build data)))
                  (list 'eaten (save-data-eaten data))
                  (cons 'progression (progression->sexp (save-data-progression data)))
                  (cons 'landmarks (save-data-landmarks data))
                  (cons 'comfort (comfort->sexp (save-data-comfort data)))
                  (cons 'campaign (campaign->entries (save-data-campaign data))))
            (if (save-data-moment data) (list (cons 'moment (save-data-moment data))) '()))))

    ;; Saves from before there were moves to learn have no `points`. They could do everything, so they keep what they
    ;; would have learned by now.
    (define (parse-campaign entries stage)
      (or (entries->campaign entries)
          (let ((c (and (list? entries) (entries->campaign (append entries '((points 0))))))) (and c (with-moves-up-to c stage)))))
    (define (sexp->save sexp)
      (and (list? sexp)
           (pair? sexp)
           (eq? (car sexp) 'kaiju-save)
           (valid-alist? (cdr sexp))
           (let* ((entries (cdr sexp))
                  (ver (alist-scalar entries 'version))
                  (seed (alist-scalar entries 'seed))
                  (planet (alist-scalar entries 'planet))
                  (height (alist-scalar entries 'height))
                  (health (alist-scalar entries 'health))
                  (build-entries (alist-build entries))
                  (eaten-entry (alist-entry entries 'eaten)))
             (and (eqv? ver save-version)
                  (exact-integer? seed)
                  (exact-int-in? planet 0 (- planet-count 1))
                  (finite-real-in? height min-height max-height)
                  (eq? (alist-scalar entries 'stage) (campaign-stage height))
                  (finite-real-in? health 0.0 100.0)
                  build-entries
                  eaten-entry
                  (let* ((section (lambda (key parse)
                                    (let ((e (assq key entries))) (and e (parse (cdr e))))))
                         (bld (parse-build build-entries))
                         (clean-eaten (parse-eaten (cadr eaten-entry)))
                         (progression (section 'progression sexp->progression))
                         (landmarks (section 'landmarks (lambda (xs) (and (valid-landmarks? xs) xs))))
                         (comfort (section 'comfort sexp->comfort))
                         (campaign (section 'campaign (lambda (xs) (parse-campaign xs (stage-of height)))))
                         (moment? (assq 'moment entries))
                         (moment (section 'moment (lambda (xs) (parse-moment xs parse-build)))))
                    (and bld clean-eaten progression landmarks comfort campaign (or moment (not moment?))
                         (make-save-data seed planet (inexact height) bld (inexact health) clean-eaten
                                         progression landmarks comfort campaign moment)))))))

    ;; The body in a version 1 or 2 save, or #f if it is some other save or the body is damaged.
    ;; Nothing else in the file is used, so nothing else is checked.
    (define (old-save-build sexp)
      (and (list? sexp)
           (pair? sexp)
           (eq? (car sexp) 'kaiju-save)
           (valid-alist? (cdr sexp))
           (memv (alist-scalar (cdr sexp) 'version) '(1 2))
           (let ((entries (alist-build (cdr sexp))))
             (and entries (parse-build entries)))))

    ;; -- File I/O ----------------------------------------------------------------------------
    (define (home-path name)
      (let ((home (get-environment-variable "HOME")))
        (and home
             (> (string-length home) 0)
             (string-append home "/" name))))

    ;; Optional slot, 1 to save-slots. Slot 1 keeps the name from before there were slots.
    (define (save-path . opt-slot)
      (let ((slot (if (pair? opt-slot) (car opt-slot) 1)))
        (and (exact-int-in? slot 1 save-slots)
             (home-path (if (= slot 1)
                            ".kaiju-save.scm"
                            (string-append ".kaiju-save-" (number->string slot) ".scm"))))))

    ;; Runs changed from the dev menu go here instead, and never in a slot.
    (define (dev-save-path) (home-path ".kaiju-dev-save.scm"))

    (define (serialize-save-string data)
      (let ((sexp (save->sexp data)))
        (and sexp
             (sexp->save sexp)
             (let ((out (open-output-string)))
               (write sexp out)
               (newline out)
               (get-output-string out)))))

    (define (write-text-file! path payload)
      (call-with-output-file path
        (lambda (port)
          (display payload port)
          (flush-output-port port))))

    ;; Stages the payload in "<path>.tmp" first. Returns #f if any write fails.
    (define (write-staged! path payload)
      (guard (e (#t #f))
        (let ((tmp-path (string-append path ".tmp")))
          (write-text-file! tmp-path payload)
          (write-text-file! path payload)
          (when (file-exists? tmp-path)
            (guard (e (#t #f)) (delete-file tmp-path)))
          #t)))

    (define (write-save-file! data . opt-path)
      (let ((path (if (pair? opt-path) (car opt-path) (save-path))))
        (and (string? path)
             (> (string-length path) 0)
             (save-data? data)
             (let ((payload (serialize-save-string data)))
               (and payload (write-staged! path payload))))))

    (define (read-one-save path parse)
      (guard (e (#t #f))
        (and (string? path)
             (> (string-length path) 0)
             (file-exists? path)
             (call-with-input-file path
               (lambda (port)
                 (let* ((datum (read port))
                        (extra (read port)))
                   (and (not (eof-object? datum))
                        (eof-object? extra)
                        (parse datum))))))))

    (define (read-either path parse)
      (and (string? path)
           (> (string-length path) 0)
           (or (read-one-save path parse)
               (read-one-save (string-append path ".tmp") parse))))

    (define (read-save-file . opt-path)
      (read-either (if (pair? opt-path) (car opt-path) (save-path)) sexp->save))

    ;; -- Tuned numbers -----------------------------------------------------------------------
    ;; What the dev menu changed, as (kaiju-tuning (name . value) ...). Nothing reads this file until
    ;; the player asks for it.
    (define (tuning-path) (home-path ".kaiju-tuning.scm"))
    (define (sexp->tuning sexp)
      (and (list? sexp) (pair? sexp) (eq? (car sexp) 'kaiju-tuning)
           (let loop ((es (cdr sexp)) (out '()))
             (cond ((null? es) (reverse out))
                   ;; Skips numbers the game no longer has, or no longer allows.
                   ((and (pair? (car es)) (find-knob (caar es)) (knob-takes? (find-knob (caar es)) (cdar es)))
                    (loop (cdr es) (cons (car es) out)))
                   (else (loop (cdr es) out))))))
    (define (read-tuning-file) (read-either (tuning-path) sexp->tuning)) ; or #f
    ;; Changes one number in the file. The others stay as earlier sessions left them.
    (define (keep-number! name value)
      (let loop ((es (or (read-tuning-file) '())) (out (list (cons name value))))
        (cond ((pair? es) (loop (cdr es) (if (eq? name (caar es)) out (cons (car es) out))))
              ((tuning-path)
               (let ((port (open-output-string)))
                 (write (cons 'kaiju-tuning out) port)
                 (newline port)
                 (write-staged! (tuning-path) (get-output-string port))))
              (else #f))))

    ;; The body in an old save, or #f if there is none or a current save has taken its place.
    (define (read-old-build path)
      (and (not (read-save-file path)) (read-either path old-save-build)))

    ;; -- Snapshots ---------------------------------------------------------------------------
    ;; One file: (kaiju-snapshots ("name" save) ...), each with a moment in its save.
    ;; ponytail: every snapshot rewrites the whole file. Give each its own once someone keeps hundreds.
    (define (snapshot-path) (home-path ".kaiju-snapshots.scm"))
    (define (sexp->snapshots sexp)
      (and (list? sexp)
           (pair? sexp)
           (eq? (car sexp) 'kaiju-snapshots)
           (let loop ((es (cdr sexp)))
             (or (null? es)
                 (and (list? (car es)) (= (length (car es)) 2) (string? (caar es)) (loop (cdr es)))))
           sexp))
    ;; ((name save) ...), oldest first, or #f if the file can't be read. The saves are only checked by
    ;; `sexp->save` once one is used, so a bad one doesn't lose the rest.
    (define (read-snapshots)
      (let* ((path (snapshot-path)) (sexp (read-either path sexp->snapshots)))
        (cond (sexp (cdr sexp))
              ((and path (not (file-exists? path))) '())
              (else #f))))
    ;; Takes the place of any with the same name. Returns #f if that fails, or if it would overwrite a
    ;; file that can't be read.
    (define (write-snapshot! name data)
      (let ((old (read-snapshots)) (sexp (save->sexp data)))
        (and old
             sexp
             (sexp->save sexp)
             (let ((new (list name sexp)) (out (open-output-string)))
               (write (cons 'kaiju-snapshots
                            (if (assoc name old)
                                (map (lambda (e) (if (string=? (car e) name) new e)) old)
                                (append old (list new))))
                      out)
               (newline out)
               (write-staged! (snapshot-path) (get-output-string out))))))

    ;; -- Compact build sharing codes ("KJ1-XXXX-XXXX-XXXX") ---------------------------------
    ;; Crockford Base32 omits I, L, O, U to avoid visual confusion.
    ;; 50 payload bits (10 chars) + 10 checksum bits (2 chars):
    ;;   bulk(7) legs(7) tail(7) jaw(7)
    ;;   crest(2) claws(2) back(2) tail-tip(2) breath(2) stance(2)
    ;;   hide(3) belly(3) plate(3) claws(1), the high bit, which was 0 when there were only four kinds of arms
    (define code-alphabet "0123456789ABCDEFGHJKMNPQRSTVWXYZ")

    (define (clamp-int x lo hi) (max lo (min hi x)))

    (define (quantize x lo max-q)
      (clamp-int (exact (round (* (- x lo) 100.0))) 0 max-q))

    (define (part-index slot id)
      (let loop ((ps (parts-for-slot slot)) (i 0))
        (cond ((null? ps) #f)
              ((eq? (part-id (car ps)) id) i)
              (else (loop (cdr ps) (+ i 1))))))

    (define (part-at-index slot idx)
      (let ((ps (parts-for-slot slot)))
        (and (exact-int-in? idx 0 (- (length ps) 1))
             (part-id (list-ref ps idx)))))

    (define (payload-checksum digits)
      (let loop ((ds digits) (acc 17))
        (if (null? ds)
            (modulo acc 1021)
            (loop (cdr ds) (modulo (+ (* acc 37) (car ds) 1) 1021)))))

    (define (int->base32-digits n count)
      (let loop ((k count) (val n) (out '()))
        (if (= k 0)
            out
            (loop (- k 1) (quotient val 32) (cons (modulo val 32) out)))))

    (define (base32-digits->int digits)
      (let loop ((ds digits) (acc 0))
        (if (null? ds)
            acc
            (loop (cdr ds) (+ (* acc 32) (car ds))))))

    (define (char->digit ch)
      (let ((u (char-upcase ch))
            (n (string-length code-alphabet)))
        (let loop ((i 0))
          (cond ((= i n) #f)
                ((char=? u (string-ref code-alphabet i)) i)
                (else (loop (+ i 1)))))))

    (define (trim-string s)
      (let ((len (string-length s)))
        (let ((start (let loop ((i 0))
                       (if (and (< i len) (char-whitespace? (string-ref s i)))
                           (loop (+ i 1))
                           i)))
              (end (let loop ((j len))
                     (if (and (> j 0) (char-whitespace? (string-ref s (- j 1))))
                         (loop (- j 1))
                         j))))
          (if (>= start end) "" (substring s start end)))))

    (define (digit->char d) (string-ref code-alphabet d))

    (define (pack-fields fields)
      (let loop ((fs fields) (acc 0))
        (if (null? fs)
            acc
            (loop (cdr fs) (+ (* acc (caar fs)) (cdar fs))))))

    (define (encode-build b)
      (and (build? b)
           (let ((i-crest (part-index 'crest (build-crest b)))
                 (i-claws (part-index 'claws (build-claws b)))
                 (i-back (part-index 'back (build-back b)))
                 (i-tail-tip (part-index 'tail-tip (build-tail-tip b)))
                 (i-breath (part-index 'breath (build-breath b)))
                 (i-stance (part-index 'stance (build-stance b)))
                 (hide (build-hide-idx b))
                 (belly (build-belly-idx b))
                 (plate (build-plate-idx b)))
             (and i-crest i-claws i-back i-tail-tip i-breath i-stance
                  (exact-int-in? hide 0 (- (vector-length hide-palette) 1))
                  (exact-int-in? belly 0 (- (vector-length belly-palette) 1))
                  (exact-int-in? plate 0 (- (vector-length plate-palette) 1))
                  (let* ((q-bulk (quantize (build-bulk b) 0.7 70))
                         (q-legs (quantize (build-legs b) 0.7 70))
                         (q-tail (quantize (build-tail b) 0.6 90))
                         (q-jaw (quantize (build-jaw b) 0.7 70))
                         (packed (pack-fields
                                  (list (cons 128 q-bulk)
                                        (cons 128 q-legs)
                                        (cons 128 q-tail)
                                        (cons 128 q-jaw)
                                        (cons 4 i-crest)
                                        (cons 4 (modulo i-claws 4))
                                        (cons 4 i-back)
                                        (cons 4 i-tail-tip)
                                        (cons 4 i-breath)
                                        (cons 4 i-stance)
                                        (cons 8 hide)
                                        (cons 8 belly)
                                        (cons 8 plate)
                                        (cons 2 (quotient i-claws 4)))))
                         (digits (int->base32-digits packed 10))
                         (chk (payload-checksum digits))
                         (c0 (quotient chk 32))
                         (c1 (modulo chk 32)))
                    (string #\K #\J #\1 #\-
                            (digit->char (list-ref digits 0))
                            (digit->char (list-ref digits 1))
                            (digit->char (list-ref digits 2))
                            (digit->char (list-ref digits 3))
                            #\-
                            (digit->char (list-ref digits 4))
                            (digit->char (list-ref digits 5))
                            (digit->char (list-ref digits 6))
                            (digit->char (list-ref digits 7))
                            #\-
                            (digit->char (list-ref digits 8))
                            (digit->char (list-ref digits 9))
                            (digit->char c0)
                            (digit->char c1)))))))

    (define (decode-chars s indices)
      (let loop ((idxs indices) (out '()))
        (if (null? idxs)
            (reverse out)
            (let ((d (char->digit (string-ref s (car idxs)))))
              (and d (loop (cdr idxs) (cons d out)))))))

    (define (decode-build str)
      (and (string? str)
           (let ((s (trim-string str)))
             (and (= (string-length s) 18)
                  (char=? (char-upcase (string-ref s 0)) #\K)
                  (char=? (char-upcase (string-ref s 1)) #\J)
                  (char=? (string-ref s 2) #\1)
                  (char=? (string-ref s 3) #\-)
                  (char=? (string-ref s 8) #\-)
                  (char=? (string-ref s 13) #\-)
                  (let ((all-digits (decode-chars s '(4 5 6 7 9 10 11 12 14 15 16 17))))
                    (and all-digits
                         (let* ((payload-digits (let loop ((i 0) (ds all-digits) (out '()))
                                                  (if (= i 10)
                                                      (reverse out)
                                                      (loop (+ i 1) (cdr ds) (cons (car ds) out)))))
                                (c0 (list-ref all-digits 10))
                                (c1 (list-ref all-digits 11))
                                (got-chk (+ (* c0 32) c1)))
                           (and (= got-chk (payload-checksum payload-digits))
                                (let* ((v0 (base32-digits->int payload-digits))
                                       (claws-high (modulo v0 2))
                                       (v1 (quotient v0 2))
                                       (plate (modulo v1 8))
                                       (v2 (quotient v1 8))
                                       (belly (modulo v2 8))
                                       (v3 (quotient v2 8))
                                       (hide (modulo v3 8))
                                       (v4 (quotient v3 8))
                                       (i-stance (modulo v4 4))
                                       (v5 (quotient v4 4))
                                       (i-breath (modulo v5 4))
                                       (v6 (quotient v5 4))
                                       (i-tail-tip (modulo v6 4))
                                       (v7 (quotient v6 4))
                                       (i-back (modulo v7 4))
                                       (v8 (quotient v7 4))
                                       (i-claws (modulo v8 4))
                                       (v9 (quotient v8 4))
                                       (i-crest (modulo v9 4))
                                       (v10 (quotient v9 4))
                                       (q-jaw (modulo v10 128))
                                       (v11 (quotient v10 128))
                                       (q-tail (modulo v11 128))
                                       (v12 (quotient v11 128))
                                       (q-legs (modulo v12 128))
                                       (q-bulk (quotient v12 128))
                                       (crest (part-at-index 'crest i-crest))
                                       (claws (part-at-index 'claws (+ i-claws (* 4 claws-high))))
                                       (back (part-at-index 'back i-back))
                                       (tail-tip (part-at-index 'tail-tip i-tail-tip))
                                       (breath (part-at-index 'breath i-breath))
                                       (stance (part-at-index 'stance i-stance)))
                                  (and (<= q-bulk 70)
                                       (<= q-legs 70)
                                       (<= q-tail 90)
                                       (<= q-jaw 70)
                                       crest claws back tail-tip breath stance
                                       (exact-int-in? hide 0 (- (vector-length hide-palette) 1))
                                       (exact-int-in? belly 0 (- (vector-length belly-palette) 1))
                                       (exact-int-in? plate 0 (- (vector-length plate-palette) 1))
                                       (construct-build (+ 0.7 (* 0.01 (inexact q-bulk)))
                                                        (+ 0.7 (* 0.01 (inexact q-legs)))
                                                        (+ 0.6 (* 0.01 (inexact q-tail)))
                                                        (+ 0.7 (* 0.01 (inexact q-jaw)))
                                                        crest claws back tail-tip breath stance
                                                        hide belly plate)))))))))))

    ;; -- Local rival pool --------------------------------------------------------------------
    ;; A text file with one build code per line, quoted so that it is also Scheme data. Lines are
    ;; only ever decoded as build codes, never read or evaluated, so players can edit the file.
    (define max-rivals 32)

    (define (rival-pool-path) (home-path ".kaiju-rivals.scm"))

    ;; Appends a code unless it is invalid or already there. A full pool drops its oldest code.
    (define (rival-pool-add pool code)
      (let* ((b (decode-build code))
             (clean (and b (encode-build b))))
        (if (or (not clean) (member clean pool))
            pool
            (let ((next (append pool (list clean))))
              (if (> (length next) max-rivals) (cdr next) next)))))

    (define (unquote-line line)
      (let* ((s (trim-string line)) (n (string-length s)))
        (if (and (>= n 2)
                 (char=? (string-ref s 0) #\")
                 (char=? (string-ref s (- n 1)) #\"))
            (substring s 1 (- n 1))
            s)))

    (define (add-rivals-from-file pool path)
      (guard (e (#t pool))
        (if (file-exists? path)
            (call-with-input-file path
              (lambda (port)
                (let loop ((pool pool))
                  ;; An unreadable line ends the file but keeps the codes before it.
                  (let ((line (guard (e (#t (eof-object))) (read-line port))))
                    (if (eof-object? line)
                        pool
                        (loop (rival-pool-add pool (unquote-line line))))))))
            pool)))

    ;; Valid codes, oldest first. Also picks up a staging file left by an interrupted save.
    (define (load-rival-pool . opt-path)
      (let ((path (if (pair? opt-path) (car opt-path) (rival-pool-path))))
        (if path
            (add-rivals-from-file (add-rivals-from-file '() path) (string-append path ".tmp"))
            '())))

    (define (save-rival-pool! codes . opt-path)
      (let ((path (if (pair? opt-path) (car opt-path) (rival-pool-path))))
        (and path
             (let loop ((codes codes) (pool '()))
               (if (pair? codes)
                   (loop (cdr codes) (rival-pool-add pool (car codes)))
                   (write-staged! path
                                  (apply string-append
                                         (map (lambda (c) (string-append "\"" c "\"\n")) pool))))))))))
