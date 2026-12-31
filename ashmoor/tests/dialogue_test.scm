(import (scheme base) (check) (ashmoor character) (ashmoor factions) (ashmoor people) (ashmoor dialogue))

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

;; Multi-NPC dialogue for eccentric Cinderfell townsfolk.
(check-true "townsfolk roster"
            (let loop ((ids '(ilsa orlo mirella barnaby bosk dolm tansy yarrick pell cinna)))
              (or (null? ids) (and (memq (car ids) (people-ids)) (loop (cdr ids))))))
(check-equal "ilsa title matches npc-name" npc-name (npc-title 'ilsa))
(check-equal "orlo title" "Orlo the Bone-Graft" (npc-title 'orlo))
(check-equal "mirella title" "Mirella the Odd-Broker" (npc-title 'mirella))
(check-equal "barnaby title" "Brother Barnaby" (npc-title 'barnaby))
(check-true "every npc has greeting"
            (let loop ((ids (people-ids)))
              (or (null? ids)
                  (and (> (string-length (npc-greeting (car ids) 0)) 0)
                       (loop (cdr ids))))))
(check-true "everyone with lines has topics and responses"
            (let loop ((ids '(ilsa orlo mirella barnaby)))
              (or (null? ids)
                  (let ((ts (npc-topics (car ids) 0)))
                    (and (pair? ts)
                         (let tloop ((ts ts))
                           (or (null? ts)
                               (and (> (string-length (npc-topic-response (car ids) (caar ts) 0)) 0)
                                    (tloop (cdr ts)))))
                         (loop (cdr ids)))))))
(check-equal "orlo opens graft bench" 'open-graft (npc-topic-action 'orlo 'graft-bench 0))
(check-false "orlo lore topic has no action" (npc-topic-action 'orlo 'organs 0))
(check-equal "mirella sells potions" 'buy-potion (npc-topic-action 'mirella 'buy-potion 0))
(check-equal "barnaby offers spellmaking" "Craft Custom Spell"
             (cdr (assq 'open-spellmake (npc-topics 'barnaby 0))))
(check-equal "barnaby opens spellmaking" 'open-spellmake (npc-topic-action 'barnaby 'open-spellmake 0))
(check-false "barnaby lore topic has no action" (npc-topic-action 'barnaby 'falling-stars 0))
(check-equal "ilsa action delegates to quest effect" 10 (npc-topic-action 'ilsa 'barrow 0))

;; Mirella alchemy action and faction mappings.
(check-equal "mirella buy-potion stays index 0" 'buy-potion (caar (npc-topics 'mirella 0)))
(check-equal "mirella brew-alchemy at index 1" 'brew-alchemy (car (cadr (npc-topics 'mirella 0))))
(check-equal "mirella opens alchemy" 'open-alchemy (npc-topic-action 'mirella 'brew-alchemy 0))
(check-true "mirella brew-alchemy has response"
            (> (string-length (npc-topic-response 'mirella 'brew-alchemy 0)) 0))
(check-equal "ilsa faction" 'hearth-keepers (npc-faction 'ilsa))
(check-equal "orlo faction" 'graft-guild (npc-faction 'orlo))
(check-equal "barnaby faction" 'deep-watchers (npc-faction 'barnaby))
(check-false "mirella is independent" (npc-faction 'mirella))
(let ((fst (make-faction-state))
      (c (make-character (car classes))))
  (check-true "ilsa has faction topics" (pair? (npc-faction-topics 'ilsa fst)))
  (check-equal "mirella has no faction topics" '() (npc-faction-topics 'mirella fst))
  (check-true "ilsa faction topic responds"
              (> (string-length (npc-faction-response 'ilsa fst c 'hearth-keepers)) 0))
  (check-equal "mirella faction response empty"
               ""
               (npc-faction-response 'mirella fst c 'hearth-keepers)))

(check-done)
