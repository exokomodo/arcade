;; Topics are learned by hearing them, shared between people, kept in saves, and
;; every one of them can be reached from what somebody says.
(import (scheme base) (scheme cxr) (scheme file) (scheme read) (scheme write)
        (scheme process-context) (check)
        (ashmoor character) (ashmoor dialogue) (ashmoor factions) (ashmoor people) (ashmoor game))

(define north (* -2 (atan 1)))
(define (press! g . keys) (for-each (lambda (k) (game-key! g k)) keys))
(define (any? pred xs) (and (pair? xs) (or (pred (car xs)) (any? pred (cdr xs)))))

(define (new-run)
  (let ((g (make-game)))
    (start-run! g 42 (car classes))
    g))

(define (talk! g npc)
  (let ((spot (cdr (assq npc spots))))
    (game-teleport! g (car spot) (cadr spot) (caddr spot))
    (press! g 'e)
    (check-equal "talking" (list 'dialogue npc) (list (game-state g) (game-dialogue-npc g)))))

(define (offers? g key)
  (any? (lambda (t) (eq? (topic-key (car t)) key)) (game-current-dialogue-topics g)))
(define (ask! g key)
  (let loop ((ts (game-current-dialogue-topics g)) (i 0))
    (if (equal? (topic-key (caar ts)) key)
        (game-click! g (list 'row i 'return))
        (loop (cdr ts) (+ i 1)))))

;; A transcript line as plain text.
(define (line-text line)
  (let loop ((segs line) (acc ""))
    (if (null? segs)
        acc
        (loop (cdr segs)
              (string-append acc (make-string (- (caar segs) (string-length acc)) #\space) (cadar segs))))))

;; Replies wrap like any text, and carry their keywords.
(define reply "Mind the Vel Aruun barrow, and Aruun. No organs, no barrowful of ORGANS!")
(check-equal "same lines as plain wrapping" (word-wrap reply 20) (map line-text (link-lines reply 20)))
(check-equal "keywords, longest first, whole words only"
             '((9 "Vel Aruun barrow," barrow))
             (let ((line (car (link-lines reply 80)))) (list (cadr line))))
(check-equal "every keyword"
             '(barrow aruun organs organs)
             (let loop ((segs (car (link-lines reply 80))))
               (cond ((null? segs) '())
                     ((caddr (car segs)) => (lambda (id) (cons id (loop (cdr segs)))))
                     (else (loop (cdr segs))))))
(check-equal "a keyword split over two lines links on both" '(barrow barrow)
             (map (lambda (line) (caddr (car (reverse line)))) (link-lines "go to Vel Aruun" 9)))
(check-equal "nothing said" '() (link-lines "" 20))

(define spots
  (list (list 'orlo 109.5 111.8 north) (list 'barnaby 114.5 107.8 north)
        (list 'ilsa 109.5 106.0 north) (list 'mirella 116.5 109.8 north)))

;; Topics grow from what is heard; services and quest actions need no hint.
(define g (new-run))
(check-equal "knows nothing yet" '() (game-topics g))
(talk! g 'orlo)
(check-true "service listed" (offers? g 'graft-bench))
(check-true "joining listed" (any? (lambda (t) (equal? (car t) '(faction-join graft-guild)))
                                   (game-current-dialogue-topics g)))
(check-true "the greeting taught organs" (offers? g 'organs))
(check-false "the workshop has not come up" (offers? g 'workshop))
(ask! g 'organs)
(check-true "the answer mentioned it" (offers? g 'workshop))
(check-equal "still on the topic just asked" 'organs
             (car (list-ref (game-current-dialogue-topics g) (game-dialogue-index g))))
(check-false "nobody spoke of rumors" (offers? g 'rumors))
(press! g 'escape)

(talk! g 'mirella)
(check-true "potions for sale" (offers? g 'buy-potion))
(check-true "her greeting has rumors" (offers? g 'rumors))
(press! g 'escape)
(talk! g 'orlo)
(check-true "Orlo has heard rumors too" (offers? g 'rumors))
(press! g 'escape)

(set! g (new-run))
(talk! g 'ilsa)
(check-true "the quest is always offered" (offers? g 'barrow))
(check-false "not advice" (offers? g 'advice))
(check-false "nor organs, which only Orlo brings up" (offers? g 'organs))
(ask! g 'barrow)
(check-equal "quest taken" 10 (game-quest-stage g))
(check-true "a new topic from the answer" (offers? g 'reliquary))
(press! g 'escape)

;; The transcript keeps the whole conversation, and starts over with the next one.
(talk! g 'ilsa)
(define (transcript-text g) (map line-text (game-transcript g)))
(define greeting-lines (transcript-text g))
(check-equal "opens with the greeting" (word-wrap (game-dialogue-text g) transcript-width) greeting-lines)
(ask! g 'barrow)
(define after (transcript-text g))
(check-equal "the greeting stays" greeting-lines
             (let loop ((ls after) (n (length greeting-lines)))
               (if (= n 0) '() (cons (car ls) (loop (cdr ls) (- n 1))))))
(check-true "the question is shown" (and (member "Vel Aruun barrow" after) #t))
(check-true "then the answer"
            (and (member (car (word-wrap (game-dialogue-text g) transcript-width)) after) #t))
(press! g 'escape)
(talk! g 'orlo)
(check-false "a new conversation" (member "Vel Aruun barrow" (transcript-text g)))
(press! g 'escape)

;; Saves
(define path (string-append (or (get-environment-variable "TEST_TMPDIR") "/tmp") "/topics-save.scm"))
(define g2 (make-game))
(check-true "saves" (game-save! g path))
(check-true "loads" (game-load! g2 path))
(check-equal "topics survive" (game-topics g) (game-topics g2))
(check-true "and there are some" (pair? (game-topics g2)))

(define (rewrite-topics! change)
  (let ((sexp (call-with-input-file path read)))
    (delete-file path)
    (call-with-output-file path
      (lambda (port)
        (write (map (lambda (field)
                      (if (and (pair? field) (eq? (car field) 'character))
                          (list 'character
                                (let loop ((es (cadr field)))
                                  (cond ((null? es) '())
                                        ((eq? (caar es) 'topics) (append (change (car es)) (loop (cdr es))))
                                        (else (cons (car es) (loop (cdr es)))))))
                          field))
                    sexp)
               port)))))
(rewrite-topics! (lambda (entry) (list (cons 'topics 7))))
(check-false "garbled topics are refused" (game-load! g2 path))
(check-true "saves again" (game-save! g path))
(rewrite-topics! (lambda (entry) '()))
(check-true "an older save loads" (game-load! g2 path))
(check-equal "with nothing learned" '() (game-topics g2))
(delete-file path)
(start-run! g 7 (car classes))
(check-equal "a new run forgets" '() (game-topics g))

(define the-four '(ilsa orlo mirella barnaby)) ; the rest have no lines yet
;; Following keywords from the four greetings reaches every topic.
(set! g (new-run))
(define (ask-everything! npc)
  (talk! g npc)
  (let loop ((asked '()))
    (let ((new (let find ((ts (game-current-dialogue-topics g)))
                 (cond ((null? ts) #f)
                       ((or (member (caar ts) asked)
                            (memq (caar ts) '(graft-bench buy-potion brew-alchemy open-spellmake))
                            (and (pair? (caar ts)) (not (eq? (caaar ts) 'faction-topic))))
                        (find (cdr ts)))
                       (else (caar ts))))))
      (when new
        (ask! g (topic-key new))
        (loop (cons new asked)))))
  (press! g 'escape))
(do ((i 0 (+ i 1))) ((= i 3)) (for-each ask-everything! the-four))
(for-each
  (lambda (npc)
    (talk! g npc)
    (for-each (lambda (t) (check-true (list npc (car t) 'reachable) (offers? g (car t))))
              (npc-topics npc (game-quest-stage g)))
    (check-true (list npc 'own-order) (or (not (npc-faction npc)) (offers? g (npc-faction npc))))
    (press! g 'escape))
  the-four)

(check-done)
