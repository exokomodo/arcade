;; The dev menu's rules: what an entry takes, how it is checked, and where a slider stands for a value.
;; What the entries do is in overlays/dev.scm.
(define-library (kaiju dev)
  (export number-arg choice-arg
          make-entry entry-name entry-example entry-section entry-label entry-about entry-specs entry-get entry-do entry-buttons
          entry-kind entry-rest problem log-scale? value->slider slider->value slider-range value-text wrap-text)
  (import (scheme base) (scheme inexact) (scheme write) (kaiju math_util))
  (begin
    ;; -- What an argument can be: 'flag, 'text for a name in quotes, a number, or a choice --------
    ;; Limits can be procedures, for those that depend on the game. `scale` is linear, log, or whole,
    ;; which is linear without fractions. `rest` is the value that changes nothing, if there is one.
    (define-record-type <number-arg>
      (%number-arg low high scale rest)
      number-arg?
      (low %low) (high %high) (scale number-scale) (rest number-rest))
    (define (number-arg low high scale . opt-rest) (%number-arg low high scale (and (pair? opt-rest) (car opt-rest))))
    (define (now x) (if (procedure? x) (x) x))
    (define (number-low n) (now (%low n)))
    (define (number-high n) (now (%high n)))

    (define longest-text 40)

    ;; `ids` is a procedure that lists the valid symbols or strings.
    (define-record-type <choice-arg>
      (choice-arg ids)
      choice-arg?
      (ids choice-ids))

    ;; -- Entries -------------------------------------------------------------------------------
    ;; `get` returns the value now, or is #f if there is none to show. `buttons` returns the menu's
    ;; buttons, each (label argument ...), and is #f for flags and numbers, which don't need any.
    (define-record-type <entry>
      (make-entry name example section label about specs get do buttons)
      entry?
      (name entry-name)
      (example entry-example)
      (section entry-section)
      (label entry-label)
      (about entry-about)
      (specs entry-specs)
      (get entry-get)
      (do entry-do)
      (buttons entry-buttons))
    (define (entry-kind e)
      (cond ((entry-buttons e) 'buttons) ((memq (car (entry-specs e)) '(flag text)) => car) (else 'number)))
    ;; The arguments that turn an entry off, or #f if it isn't something that stays on.
    (define (entry-rest e)
      (case (entry-kind e)
        ((flag) '(#f))
        ((number) (let ((rest (number-rest (car (entry-specs e))))) (and rest (list rest))))
        (else #f)))

    ;; What is wrong with `args`, or #f if nothing is.
    (define (problem e args)
      (define specs (entry-specs e))
      (and (not (and (= (length args) (length specs)) (every fits? specs args)))
           (string-append (symbol->string (entry-name e)) " takes "
                          (if (null? specs) "nothing" (join (map describe specs) " and "))
                          ", as in " (entry-example e))))
    (define (every ok? xs ys) (or (null? xs) (and (ok? (car xs) (car ys)) (every ok? (cdr xs) (cdr ys)))))
    (define (fits? spec x)
      (cond ((eq? spec 'flag) (boolean? x))
            ((eq? spec 'text) (and (string? x) (<= 1 (string-length x) longest-text)))
            ((number-arg? spec) (and (real? x) (finite? x) (<= (number-low spec) x (number-high spec))
                                 (or (not (eq? (number-scale spec) 'whole)) (integer? x))))
            (else (and (member x ((choice-ids spec))) #t))))
    (define (describe spec)
      (cond ((eq? spec 'flag) "#t or #f")
            ((eq? spec 'text) (string-append "a name of up to " (value-text longest-text) " characters in quotes"))
            ((number-arg? spec) (string-append (if (eq? (number-scale spec) 'whole) "a whole number from " "a number from ")
                                           (value-text (number-low spec)) " to " (value-text (number-high spec))))
            (else (let ((ids ((choice-ids spec))))
                    (string-append "one of these: " (if (null? ids) "none yet" (join (map id-text ids) ", ")))))))
    ;; The way it is typed, without the quote mark of a symbol.
    (define (id-text id)
      (let ((out (open-output-string))) (write id out) (get-output-string out)))
    (define (join strings between)
      (let loop ((ss (cdr strings)) (out (car strings)))
        (if (null? ss) out (loop (cdr ss) (string-append out between (car ss))))))

    ;; A number the way it is typed, to two decimals, or four below 1.
    (define (value-text x)
      (let* ((k (if (< (abs x) 1.0) 10000 100)) (n (exact (round (* k x)))))
        (if (= 0 (modulo n k))
            (number->string (quotient n k))
            (number->string (/ n (inexact k))))))

    ;; -- Sliders -------------------------------------------------------------------------------
    ;; A log slider stands at the power of ten.
    (define (log-scale? n) (eq? (number-scale n) 'log))
    (define (value->slider n x) (if (log-scale? n) (/ (log x) (log 10.0)) (inexact x)))
    (define (slider-range n) (map (lambda (x) (value->slider n x)) (list (number-low n) (number-high n))))
    (define (slider->value n at)
      (clamp (case (number-scale n)
               ((log) (expt 10.0 at))
               ((whole) (exact (round at)))
               (else at))
             (number-low n) (number-high n)))

    ;; `text` in lines of at most `columns` characters, except for longer words.
    (define (wrap-text text columns)
      (define (words s)
        (let loop ((cs (string->list s)) (word '()) (out '()))
          (cond ((null? cs) (reverse (cons (list->string (reverse word)) out)))
                ((char=? (car cs) #\space) (loop (cdr cs) '() (cons (list->string (reverse word)) out)))
                (else (loop (cdr cs) (cons (car cs) word) out)))))
      (let ((ws (words text)))
        (let loop ((ws (cdr ws)) (line (car ws)) (out '()))
          (cond ((null? ws) (reverse (cons line out)))
                ((<= (+ (string-length line) 1 (string-length (car ws))) columns)
                 (loop (cdr ws) (string-append line " " (car ws)) out))
                (else (loop (cdr ws) (car ws) (cons line out)))))))))
