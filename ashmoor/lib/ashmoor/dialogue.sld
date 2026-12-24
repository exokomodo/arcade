;; Topic-based conversation with Ilsa Marrow, the quest's journal entries,
;; and word wrapping for both.
;; Quest stages: 0 unheard, 10 accepted, 20 reliquary in hand, 30 returned.
(define-library (ashmoor dialogue)
  (export npc-name greeting topics topic-response topic-effect journal-text quest-reward word-wrap)
  (import (scheme base) (scheme cxr))
  (begin
    (define npc-name "Ilsa Marrow")
    (define quest-reward 100)

    (define (greeting stage)
      (case stage
        ((0) "Another outlander off the ash road. You look like you can swing that blade. Cinderfell could use someone who can.")
        ((10) "Back so soon? The barrow is south of the shrine. The dead won't wait forever, and neither will I.")
        ((20) "That light in your pack. Is that what I think it is?")
        (else "The hearth burns again, thanks to you. Cinderfell remembers its friends.")))

    ;; (id title min-stage)
    (define all-topics
      '((cinderfell "Cinderfell" 0)
        (barrow "Vel Aruun barrow" 0)
        (reliquary "Ember Reliquary" 10)
        (aruun "Aruun" 10)
        (advice "little advice" 0)))

    ;; Available topics as (id . title).
    (define (topics stage)
      (let loop ((ts all-topics) (acc '()))
        (cond ((null? ts) (reverse acc))
              ((>= stage (caddr (car ts))) (loop (cdr ts) (cons (cons (caar ts) (cadar ts)) acc)))
              (else (loop (cdr ts) acc)))))

    (define (topic-response id stage)
      (case id
        ((cinderfell)
         "Cinderfell? Twelve hearths, one shrine, and more ash than bread. The mountain sleeps, mostly. We keep the roads and bury our dead in the old way, under stone.")
        ((barrow)
         (case stage
           ((0) "The barrow under the hill, south of the shrine. My brother Tomas went down to bring back the Ember Reliquary, and he has not come back. Something old walks there now. Bring the reliquary to me, outlander, and the village will pay what it can.")
           ((10) "Take the door in the hill south of the shrine. Bring steel, and rest only where the dead cannot see you.")
           (else "It is quieter under the hill now. Tomas can sleep.")))
        ((reliquary)
         (case stage
           ((10) "A brass urn holding a coal from the first hearth. It has never gone cold. While it burns in our shrine, the dead stay in their beds.")
           ((20) "You found it! I can feel the warmth from here. Here: a hundred marks, and the thanks of every hearth in Cinderfell.")
           (else "It burns in the shrine again. Sleep sound, outlander.")))
        ((aruun)
         "Aruun was a chieftain of the moor before there were roads. They laid him down with the reliquary to keep him there. Take the coal from him, and he will want it back.")
        ((advice)
         "Sleep when you are weary; sleep sorts what the body has learned. But a tired arm misses more than it hits, and the dead never sleep.")
        (else "")))

    ;; The quest stage a topic moves to, or #f.
    (define (topic-effect id stage)
      (cond ((and (eq? id 'barrow) (= stage 0)) 10)
            ((and (eq? id 'reliquary) (= stage 20)) 30)
            (else #f)))

    (define (journal-text stage)
      (case stage
        ((10) "Ilsa Marrow, hedge-priest of Cinderfell, asked me to recover the Ember Reliquary from Vel Aruun barrow, south of the village shrine. Her brother Tomas went in after it and never returned.")
        ((20) "I found the Ember Reliquary in the deepest hall of Vel Aruun. It is warm to the touch. Ilsa Marrow in Cinderfell will want it.")
        ((30) "I returned the Ember Reliquary to Ilsa Marrow, who paid me 100 marks. The coal burns in the shrine again.")
        (else "")))

    ;; Splits text into lines of at most width characters, breaking at spaces.
    (define (word-wrap text width)
      (let loop ((words (split-words text)) (line "") (lines '()))
        (cond ((null? words) (reverse (if (string=? line "") lines (cons line lines))))
              ((string=? line "") (loop (cdr words) (car words) lines))
              ((<= (+ (string-length line) 1 (string-length (car words))) width)
               (loop (cdr words) (string-append line " " (car words)) lines))
              (else (loop words "" (cons line lines))))))

    (define (split-words text)
      (let loop ((i 0) (start 0) (acc '()))
        (cond ((= i (string-length text))
               (reverse (if (> i start) (cons (substring text start i) acc) acc)))
              ((char=? (string-ref text i) #\space)
               (loop (+ i 1) (+ i 1) (if (> i start) (cons (substring text start i) acc) acc)))
              (else (loop (+ i 1) start acc)))))))
