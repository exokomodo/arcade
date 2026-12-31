;; Topic-based conversation with the people of (ashmoor people), the quest's
;; journal entries, and word wrapping.
;; Quest stages: 0 unheard, 10 accepted, 20 reliquary in hand, 30 returned.
(define-library (ashmoor dialogue)
  (export npc-name greeting topics topic-response topic-effect journal-text quest-reward word-wrap
          topic-key transcript-width link-lines
          quest-giver npc-title npc-greeting npc-topics npc-topic-response npc-topic-action
          own-topic? everyday-topic? npc-faction npc-faction-topics npc-faction-response shared-line)
  (import (scheme base) (scheme char) (scheme cxr) (ashmoor attitudes) (ashmoor factions) (ashmoor lines)
          (ashmoor people) (ashmoor place))
  (begin
    (define quest-giver 'ilsa) ; of the Ember Reliquary
    (define npc-name (person-name quest-giver))
    (define quest-reward 100)

    (define npc-title person-name)

    (define (greeting stage)
      (case stage
        ((0) "Another outlander off the ash road. You look like you can swing that blade. Cinderfell could use someone who can.")
        ((10) "Back so soon? The barrow is south of the shrine. The dead won't wait forever, and neither will I.")
        ((20) "That light in your pack. Is that what I think it is?")
        (else "The hearth burns again, thanks to you. Cinderfell remembers its friends.")))

    ;; Here and below, what someone says can depend on feelings: their disposition toward the
    ;; player, the player's bounty, the player's species, and how the player stands in their guild. Left out, they are as at first,
    ;; none, and unknown.
    (define (call-with-feelings npc-id feelings proc)
      (proc (if (pair? feelings) (car feelings) (person-disposition npc-id))
            (if (and (pair? feelings) (pair? (cdr feelings))) (cadr feelings) 0)
            (and (>= (length feelings) 3) (caddr feelings))
            (and (= (length feelings) 4) (cadddr feelings))))

    ;; The line for whoever is most like this person, or "".
    (define (shared-line npc-id topic feelings)
      (or (call-with-feelings npc-id feelings
            (lambda (disposition bounty player standing) (line-text npc-id topic disposition bounty player standing)))
          ""))

    ;; Begins with what they make of the player's species, if they make anything of it.
    (define (npc-greeting npc-id stage . feelings)
      (let ((aside (shared-line npc-id 'aside feelings)))
        (string-append aside (if (string=? aside "") "" " ") (own-greeting npc-id stage feelings))))

    (define (own-greeting npc-id stage feelings)
      (case npc-id
        ((ilsa) (greeting stage))
        ((orlo) "Mind the bone-saw, outlander. Bring me fresh barrow organs and I'll stitch a living blade that drinks back. Short on gristle? I still keep honest steel on the rack.")
        ((mirella) "Step lightly past the jars, dearie. Mending draughts, crooked rumors, and spells the shrine-keepers pretend they never wrote down.")
        ((barnaby) "Hush—hear the sky ticking? Three stars slid down into the salt-bog last night, and the things beneath the moor are humming in answer.")
        (else (shared-line npc-id 'greeting feelings))))

    ;; (id title min-stage)
    (define all-topics
      '((cinderfell "Cinderfell" 0)
        (barrow "Vel Aruun barrow" 0)
        (reliquary "Ember Reliquary" 10)
        (aruun "Aruun" 10)
        (advice "little advice" 0)))

    (define orlo-topics
      '((organs . "harvesting organs")
        (living-blades . "living weapons")
        (workshop . "your workshop")))

    (define npc-faction person-guild)

    (define (npc-faction-topics npc-id fstate)
      (let ((fid (npc-faction npc-id)))
        (if fid (faction-dialogue-topics fstate fid) '())))

    (define (npc-faction-response npc-id fstate char topic-id)
      (let ((fid (npc-faction npc-id)))
        (if fid (faction-topic-response fstate char fid topic-id) "")))

    (define mirella-topics
      '((rumors . "odd rumors")
        (spell-lore . "whimsical spells")
        (icarian . "Icarian Vault")))

    (define barnaby-topics
      '((falling-stars . "falling stars")
        (beneath-moor . "things beneath the moor")
        (birthsigns . "the crooked signs")
        (hollow-choir . "the Hollow Choir")))

    ;; Words that name a topic, in any case. Hearing one teaches the topic.
    (define topic-keywords
      '((barrow "vel" "aruun" "barrow")
        (barrow "vel" "aruun")
        (barrow "barrow")
        (reliquary "ember" "reliquary")
        (reliquary "reliquary")
        (aruun "aruun")
        (advice "advice")
        (organs "organs")
        (living-blades "living" "blade")
        (living-blades "living" "weapons")
        (workshop "workshop")
        (rumors "rumors")
        (latest-rumor "rumor")
        (spell-lore "spells")
        (icarian "icarian" "vault")
        (falling-stars "stars")
        (beneath-moor "things" "beneath" "the" "moor")
        (birthsigns "crooked" "signs")
        (hollow-choir "hollow" "choir")
        (hearth-keepers "hearth-keepers")
        (graft-guild "graft-guild")
        (deep-watchers "deep-watchers")
        (iron-oath "iron" "oath")
        (glass-college "glass" "college")
        (quiet-hands "quiet" "hands")
        (salt-company "salt" "company")
        (last-courtesy "last" "courtesy")))

    ;; The learnable name of a topic id: factions wrap theirs as (faction-topic faction name).
    ;; Services and quest actions have none that can be learned.
    (define (topic-key id)
      (if (pair? id)
          (and (eq? (car id) 'faction-topic) (caddr id))
          id))

    ;; Available topics as (id . title).
    (define (topics stage)
      (let loop ((ts all-topics) (acc '()))
        (cond ((null? ts) (reverse acc))
              ((>= stage (caddr (car ts))) (loop (cdr ts) (cons (cons (caar ts) (cadar ts)) acc)))
              (else (loop (cdr ts) acc)))))

    ;; Services come first, then what only they know, then what they share with others.
    (define (npc-topics npc-id stage . feelings)
      (let ((own (services-and-own-topics npc-id stage)))
        (append own
                (let loop ((ts (call-with-feelings npc-id feelings
                                 (lambda (disposition bounty player standing) (line-topics npc-id disposition bounty player standing)))))
                  (cond ((null? ts) '())
                        ((assq (caar ts) own) (loop (cdr ts)))
                        (else (cons (car ts) (loop (cdr ts)))))))))

    (define (services-and-own-topics npc-id stage)
      (append (let loop ((ids (person-services npc-id)))
                (cond ((null? ids) '())
                      ((service-action (car ids)) (cons (cons (car ids) (service-title (car ids))) (loop (cdr ids))))
                      (else (loop (cdr ids)))))
              (own-topics npc-id stage)))

    (define (own-topic? npc-id id stage)
      (and (assq id (services-and-own-topics npc-id stage)) #t))

    (define (own-topics npc-id stage)
      (case npc-id
        ((ilsa) (topics stage))
        ((orlo) orlo-topics)
        ((mirella) mirella-topics)
        ((barnaby) barnaby-topics)
        (else '())))

    (define (topic-response id stage)
      (case id
        ((cinderfell)
         "Cinderfell? Twelve hearths, one shrine, and more ash than bread. The mountain sleeps, mostly. We Hearth-Keepers mind the roads and bury our dead in the old way, under stone. Ask me for advice before you walk out there.")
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

    (define (orlo-response id)
      (case id
        ((graft-bench)
         "Lay your haul on the slab. Swap between the Graft Bench and the Weapon Shop with TAB.")
        ((organs)
         "When a crypt-beast drops, kneel beside it and press E before the rot sets in. Gulp-hounds yield gaping maws; stalkers keep serrated mandibles and oily chitin; eyes and bells wait deeper. My workshop takes them all.")
        ((living-blades)
         "Bolt a gaping maw onto a tang and it bites down like a terrier—drinks life on every hit. Vitreous eyes steady your aim, ichor sacs weep acid, and hollow bells hum right through a skull.")
        ((workshop)
         "The Graft-Guild pays the rent. Ilsa thinks my trade spoils the shrine-air, yet she never complains when a bone-spear comes back cleaner than her broom. Keep your steel fed and your grip dry.")
        (else "")))

    (define (mirella-response id)
      (case id
        ((buy-potion)
         "Keep the cork tight—it smells like boiled thyme and sheep-tallow, yet it knits ribs quicker than prayer.")
        ((brew-alchemy)
         "Clear a corner of the counter, dearie. Two fresh barrow organs and a steady wrist—just don't blame me if your teeth start humming in three-quarter time.")
        ((rumors)
         "Old Tomas didn't drop his lantern; folks down in Vel Aruun say they hear something singing inside his chest cavity, three notes flat. Also, the ash tastes faintly of licorice on Tuesdays.")
        ((spell-lore)
         "Cycle your little grimoire with 1 through 9 or the bracket keys, then tap F. Mark a dry patch of stone before you descend, lest you wish to jog back up through the teeth. The Icarian Vault is my favorite.")
        ((icarian)
         "Icarian Vault borrows the wind for three glorious heartbeats. I sold a scroll to a poet once—he cleared the shrine roof and named a bog after his knees.")
        (else "")))

    (define (barnaby-response id)
      (case id
        ((open-spellmake)
         "Ah, you want to write in the margins! Name it, knot up to four effects together, and leave the marks on the sill. The sky charges by the syllable.")
        ((enchant)
         "Set it on the sill, and the jar beside it. A soul would sooner be a sword than be nothing. I have asked several.")
        ((buy-jar)
         "Carry it with you when something dies. Do not shake it. If it knocks from the inside, do not knock back.")
        ((falling-stars)
         "Folk call them embers from the mountain. Nonsense! Stars are brass clockwork buttons shaking loose from the firmament. One landed in the peat and began whispering in three-quarter time. Folk born under them carry the crooked signs.")
        ((beneath-moor)
         "Every cairn on Ashmoor is a cork, friend. Vel Aruun leaks pale hymns, gelatinous things with borrowed lanterns, and eyes that refuse to blink when politely asked. We Deep-Watchers count them, and the Hollow Choir counts us.")
        ((birthsigns)
         "Never trust a tidy sky. The Hungry Star triples your well of magicka and starves it dry; the Leap-Frog hands you reckless altitude; the Sunken Bell turns you heavy as bronze against magic.")
        ((hollow-choir)
         "If you hear wet harmonizing behind the moss-stone, keep your lantern low. The Hollow Choir remembers every voice that ever shouted down a well—and it loves a duet.")
        (else "")))

    ;; What only they would say, or else the shared line.
    (define (npc-topic-response npc-id id stage . feelings)
      (let* ((own (case npc-id
                    ((ilsa) (topic-response id stage))
                    ((orlo) (orlo-response id))
                    ((mirella) (mirella-response id))
                    ((barnaby) (barnaby-response id))
                    (else (if (service? id) "Marks first, then we will see to it." "")))))
        (if (string=? own "") (shared-line npc-id id feelings) own)))

    ;; The quest stage a topic moves to, or #f.
    (define (topic-effect id stage)
      (cond ((and (eq? id 'barrow) (= stage 0)) 10)
            ((and (eq? id 'reliquary) (= stage 20)) 30)
            (else #f)))

    ;; What asking does: an integer quest stage, the action of a service, or #f.
    (define (npc-topic-action npc-id id stage)
      (cond ((memq id (person-services npc-id)) (service-action id))
            ((eq? npc-id quest-giver) (topic-effect id stage))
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

    ;; Characters to a line of conversation.
    (define transcript-width 50)

    ;; Wraps as word-wrap does. A line is a list of runs (column text topic), topic
    ;; being the one its words name, or #f.
    (define (link-lines text width)
      (define (add-word line col word topic)
        (let ((run (and (pair? line) (car line))))
          (if (and run (eq? (caddr run) topic))
              (cons (list (car run) (string-append (cadr run) " " word) topic) (cdr line))
              (cons (list col word topic) line))))
      (let loop ((words (tag-topics (split-words text))) (line '()) (col 0) (lines '()))
        (if (null? words)
            (reverse (if (null? line) lines (cons (reverse line) lines)))
            (let* ((word (caar words)) (n (string-length word)))
              (if (or (null? line) (<= (+ col 1 n) width))
                  (let ((at (if (null? line) 0 (+ col 1))))
                    (loop (cdr words) (add-word line at word (cdar words)) (+ at n) lines))
                  (loop words '() 0 (cons (reverse line) lines)))))))

    ;; Pairs each word with the topic it helps name; the longest keyword wins.
    (define (tag-topics words)
      (let loop ((ws words) (keys (map bare-word words)))
        (if (null? ws)
            '()
            (let ((best (longest-keyword keys)))
              (let tag ((n (if best (length (cdr best)) 1)) (ws ws) (keys keys))
                (if (= n 0)
                    (loop ws keys)
                    (cons (cons (car ws) (and best (car best)))
                          (tag (- n 1) (cdr ws) (cdr keys)))))))))

    (define (longest-keyword keys)
      (let loop ((ks all-keywords) (best #f))
        (cond ((null? ks) best)
              ((and (starts-with? keys (cdar ks))
                    (or (not best) (> (length (car ks)) (length best))))
               (loop (cdr ks) (car ks)))
              (else (loop (cdr ks) best)))))

    (define (starts-with? xs prefix)
      (or (null? prefix)
          (and (pair? xs) (string=? (car xs) (car prefix)) (starts-with? (cdr xs) (cdr prefix)))))

    ;; Lowercase, without the punctuation around it.
    (define (bare-word word)
      (define (edge? i) (not (or (char-alphabetic? (string-ref word i)) (char-numeric? (string-ref word i)))))
      (let trim ((start 0) (end (string-length word)))
        (cond ((= start end) "")
              ((edge? start) (trim (+ start 1) end))
              ((edge? (- end 1)) (trim start (- end 1)))
              (else (string-map char-downcase (substring word start end))))))

    (define (split-words text)
      (let loop ((i 0) (start 0) (acc '()))
        (cond ((= i (string-length text))
               (reverse (if (> i start) (cons (substring text start i) acc) acc)))
              ((char=? (string-ref text i) #\space)
               (loop (+ i 1) (+ i 1) (if (> i start) (cons (substring text start i) acc) acc)))
              (else (loop (+ i 1) start acc)))))

    ;; Every place that people live in is a topic of its own, by name, and so is every past event.
    (define all-keywords
      (append (apply append
                     (map (lambda (p)
                            (if (eq? (place-kind p) 'dungeon)
                                '()
                                (list (cons (place-id p) (map bare-word (split-words (place-name p)))))))
                          (places)))
              (map (lambda (event)
                     (let ((words (map bare-word (split-words (cdr event)))))
                       (cons (car event) (if (string=? (car words) "the") (cdr words) words))))
                   history)
              topic-keywords))))
