(import (scheme base) (check) (ashmoor dialogue))

(define (titles stage) (map cdr (topics stage)))

(check-equal "first meeting topics"
             '("Cinderfell" "Vel Aruun barrow" "little advice") (titles 0))
(check-true "reliquary unlocked once asked" (member "Ember Reliquary" (titles 10)))
(check-equal "asking about the barrow takes the quest" 10 (topic-effect 'barrow 0))
(check-false "asking twice changes nothing" (topic-effect 'barrow 10))
(check-equal "returning the reliquary" 30 (topic-effect 'reliquary 20))
(check-false "can't return what you don't have" (topic-effect 'reliquary 10))
(check-true "every stage has a journal entry"
            (let loop ((ss '(10 20 30)))
              (or (null? ss) (and (> (string-length (journal-text (car ss))) 0) (loop (cdr ss))))))

(define text (topic-response 'barrow 0))
(define lines (word-wrap text 40))

(check-true "lines fit" (let loop ((ls lines)) (or (null? ls) (and (<= (string-length (car ls)) 40) (loop (cdr ls))))))
(check-equal "wrapping keeps every word"
             text
             (let loop ((ls (cdr lines)) (acc (car lines)))
               (if (null? ls) acc (loop (cdr ls) (string-append acc " " (car ls))))))
(check-equal "long words get their own line" '("a" "abcdefghij" "b") (word-wrap "a abcdefghij b" 4))
(check-equal "empty text" '() (word-wrap "" 10))

(check-done)
