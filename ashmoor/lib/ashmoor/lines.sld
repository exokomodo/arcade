;; Lines anyone can say, chosen by who is speaking. A row of the table is all it takes to
;; add one.
(define-library (ashmoor lines)
  (export compass add-line! line-topics line-text everyday-topic?)
  (import (scheme base) (scheme cxr) (scheme inexact) (ashmoor attitudes) (ashmoor character) (ashmoor danger) (ashmoor factions) (ashmoor people)
          (ashmoor place) (only (ashmoor moor) moor-entities settlement-at)
          (only (komodo world) entity-x entity-y entity-prop))
  (begin
    ;; Each topic is (id title line ...). A title of #f is never listed. The settlement topic
    ;; goes by the ID and name of the speaker's own.
    (define table
      (append
       '((greeting #f)
        (aside #f)   ; said before a greeting
        (refusal #f) ; said instead of trading or teaching
        (mutter #f)  ; overheard in passing
        (barrow "Vel Aruun barrow")
        (aruun "Aruun")
        (hollow-choir "the Hollow Choir")
        (organs "harvesting organs")
        (my-name "your name")
        (trade "your trade")
        (settlement "")
        (nearby "nearby places")
        (dangers "dangerous places")
        (ruler "who rules here")
        (peoples "the other peoples")
        (quarters "who lives where")
        (latest-rumor "the latest rumor"))
       (map (lambda (event) (list (car event) (cdr event))) history)))

    ;; What everyone can be asked without having heard of it first.
    (define everyday '(my-name trade settlement nearby dangers ruler peoples quarters latest-rumor))

    ;; What a line can require of its speaker, each with how much it narrows things down.
    ;; More conditions always beat fewer, and a person beats everything. Guards live in settlements, so
    ;; neither duty and abroad nor duty
    ;; and standing ever meet.
    (define weights
      '((person . 100000) (duty . 1512) (abroad . 1512) (standing . 1512) (bounty . 1256) (disposition . 1128) (player . 1064) (attitude . 1032) (settlement . 1016)
        (rank . 1008) (guild . 1004) (species . 1002) (region . 1001)))

    (define (weight conditions)
      (apply + (map (lambda (c) (cdr (assq (car c) weights))) conditions)))

    ;; Whether someone lives out on the moor and not in a settlement: a traveler or a hermit.
    (define (abroad? id)
      (let ((home (person-outdoors id)))
        (and (equal? (car home) '(cinderfell . 0)) (not (settlement-at (cadr home) (caddr home))))))

    (define (valid-condition? c)
      (let ((v (cdr c)))
        (case (car c)
          ((person) (memq v (people-ids)))
          ((duty) (eq? v 'guard))
          ((species player) (find-race v))
          ((attitude) (and (list? v) (= (length v) 2) (<= (car v) (cadr v))))
          ((guild) (find-faction v))
          ((rank) (memv v '(1 2 3 4 5))) ; at least
          ((settlement) (find-place v))
          ((region) (region-name v))
          ((abroad) (eq? v #t))
          ((disposition) (and (list? v) (= (length v) 2) (<= 0 (car v) (cadr v) 100))) ; from, to
          ((bounty) (and (exact-integer? v) (> v 0))) ; at least
          ((standing) (memq v '(outsider below level above suspended expelled))) ; the player's in the speaker's guild; see rank-relation in (ashmoor factions)
          (else #f))))

    ;; A line is a list of strings and words to fill in:
    ;;   name, rank, settlement, region   the speaker's own
    ;;   directions                       the way to each place near their home
    ;;   sights                           the way to the two nearest small places or landmarks
    ;;   hearsay                          the way to the nearest small place, and what is said of it
    ;;   dangers                          the way to each deadly region, and to the nearest deadly dungeon
    ;;   player                           the player's species, if a condition is about it
    ;;   (place id)                       the name of a place
    (define (valid-part? part conditions)
      (or (string? part)
          (memq part '(name settlement region directions sights hearsay dangers))
          (and (eq? part 'rank) (assq 'guild conditions))
          (and (eq? part 'player) (or (assq 'player conditions) (assq 'attitude conditions)))
          (and (list? part) (= (length part) 2) (eq? (car part) 'place) (find-place (cadr part)))))

    ;; Adds a row (topic ((condition . value) ...) part ...), raising an error on a bad one.
    ;; Lines are kept most specific first; of two equals, the one added first is used.
    (define (add-line! row)
      (define (check what ok?) (unless ok? (error "bad line" what row)))
      (let ((conditions (cadr row)) (parts (cddr row)))
        (check 'topic (assq (car row) table))
        (for-each (lambda (c) (check (car c) (valid-condition? c))) conditions)
        (check 'text (pair? parts))
        (for-each (lambda (part) (check part (valid-part? part conditions))) parts)
        (set! table
          (map (lambda (topic)
                 (if (eq? (car topic) (car row))
                     (cons (car topic) (cons (cadr topic) (insert (cdr row) (cddr topic))))
                     topic))
               table))))

    (define (insert line lines)
      (if (or (null? lines) (> (weight (car line)) (weight (car (car lines)))))
          (cons line lines)
          (cons (car lines) (insert line (cdr lines)))))

    ;; Whether someone meets every condition, given their disposition and the player's bounty and
    ;; species, and how the player stands in their guild. The last two are #f if unknown, and then no line about them fits.
    ;; settlement and away? are where they live, and whether that is out on the moor.
    (define (meets? id settlement away? disposition bounty player standing conditions)
      (or (null? conditions)
          (let ((v (cdr (car conditions))))
            (and (case (car (car conditions))
                   ((person) (eq? id v))
                   ((duty) (person-guard? id))
                   ((species) (eq? (person-species id) v))
                   ((guild) (eq? (person-guild id) v))
                   ((rank) (>= (person-rank id) v))
                   ((settlement) (and (eq? (place-id settlement) v) (not away?)))
                   ((abroad) away?)
                   ((region) (eq? (place-region settlement) v))
                   ((disposition) (<= (car v) disposition (cadr v)))
                   ((player) (eq? player v))
                   ((standing) (eq? standing v))
                   ((attitude) (and player (<= (car v) (person-attitude id player) (cadr v))))
                   (else (>= bounty v)))
                 (meets? id settlement away? disposition bounty player standing (cdr conditions))))))

    ;; The most specific line someone has on a topic of the table, or #f.
    (define (best-line id settlement away? topic disposition bounty player standing)
      (let loop ((lines (cddr topic)))
        (cond ((null? lines) #f)
              ((meets? id settlement away? disposition bounty player standing (car (car lines))) (car lines))
              (else (loop (cdr lines))))))

    ;; What someone has a line on, as (id . title).
    (define (line-topics id disposition bounty player standing)
      (define settlement (person-settlement id))
      (define away? (abroad? id))
      (let loop ((ts table))
        (cond ((null? ts) '())
              ((and (cadr (car ts)) (best-line id settlement away? (car ts) disposition bounty player standing))
               (cons (if (eq? (car (car ts)) 'settlement)
                         (cons (place-id settlement) (place-name settlement))
                         (cons (car (car ts)) (cadr (car ts))))
                     (loop (cdr ts))))
              (else (loop (cdr ts))))))

    ;; Topics go by the settlement's ID outside this table.
    (define (table-id id topic)
      (if (eq? topic (place-id (person-settlement id))) 'settlement topic))

    (define (everyday-topic? id topic)
      (and (memq (table-id id topic) everyday) #t))

    ;; What someone says on a topic, or #f.
    (define (line-text id topic disposition bounty player standing)
      (let* ((topic (assq (table-id id topic) table))
             (line (and topic (best-line id (person-settlement id) (abroad? id) topic disposition bounty player standing))))
        (and line (apply string-append (map (lambda (part) (fill-in id player part)) (cdr line))))))

    (define (fill-in id player part)
      (cond ((string? part) part)
            ((pair? part) (place-name (find-place (cadr part))))
            (else
             (case part
               ((name) (person-name id))
               ((player) (race-name (find-race player)))
               ((rank) (list-ref (faction-ranks (find-faction (person-guild id))) (- (person-rank id) 1)))
               ((settlement) (place-name (person-settlement id)))
               ((region) (region-name (place-region (person-settlement id))))
               ((sights)
                (let ((es (sights-from id 'wayside 'landmark)))
                  (string-append (way-to-entity id (car es)) " " (way-to-entity id (cadr es)))))
               ((hearsay)
                (let ((e (car (sights-from id 'wayside))))
                  (string-append (way-to-entity id e) " " (entity-prop e 'rumor))))
               ((dangers) (dangers-from id))
               (else (directions id))))))

    (define (gap id e)
      (let ((home (person-outdoors id)))
        (sqrt (+ (square (- (entity-x e) (cadr home))) (square (- (entity-y e) (caddr home)))))))

    ;; The entities of these kinds, nearest to someone's home first, but for the one they are at.
    (define (sights-from id . kinds)
      (define (insert-near e es)
        (if (or (null? es) (< (gap id e) (gap id (car es)))) (cons e es) (cons (car es) (insert-near e (cdr es)))))
      (let loop ((es (apply moor-entities kinds)) (acc '()))
        (cond ((null? es) acc)
              ((<= (gap id (car es)) (entity-prop (car es) 'radius)) (loop (cdr es) acc))
              (else (loop (cdr es) (insert-near (car es) acc))))))

    (define (way-to-entity id e)
      (let ((home (person-outdoors id)))
        (way-to (entity-prop e 'name) (- (entity-x e) (cadr home)) (- (entity-y e) (caddr home)))))
    (define (way-to name east south) (string-append name " lies to the " (compass east south) "."))

    (define (dangers-from id)
      (let* ((home (person-outdoors id)) (p (find-place (car (car home))))
             ;; Someone who lives indoors gives the way from their door.
             (out (and (not (equal? (car home) '(cinderfell . 0)))
                       (car (append (place-entrances p) (map passage-outer (place-passages p))))))
             (x (if out (entrance-x out) (cadr home))) (y (if out (entrance-y out) (caddr home))))
        (define (far e) (+ (square (- (entrance-door-x e) x)) (square (- (entrance-door-y e) y))))
        ;; The door of the nearest of these dungeons, as (place . entrance).
        (define nearest
          (let loop ((ds (apply append (map (lambda (p) (map (lambda (e) (cons p e)) (place-entrances p))) (deadly-dungeons)))) (best #f))
            (cond ((null? ds) best)
                  ((or (not best) (< (far (cdr (car ds))) (far (cdr best)))) (loop (cdr ds) (car ds)))
                  (else (loop (cdr ds) best)))))
        (define ways
          (append (map (lambda (r) (way-to (cdr (assq 'name r)) (- (cdr (assq 'x r)) x) (- (cdr (assq 'y r)) y))) (deadly-regions))
                  (if nearest
                      (list (way-to (place-name (car nearest)) (- (+ (entrance-door-x (cdr nearest)) 0.5) x) (- (+ (entrance-door-y (cdr nearest)) 0.5) y)))
                      '())))
        (apply string-append "Some places are best left alone." (map (lambda (way) (string-append " " way)) ways))))

    ;; The way from someone's home to the three nearest dungeons, and out of the dungeon they
    ;; live in.
    (define (directions id)
      (let* ((home (person-outdoors id)) (location (car home)))
        (define (east e) (- (+ (entrance-door-x e) 0.5) (cadr home)))
        (define (south e) (- (+ (entrance-door-y e) 0.5) (caddr home)))
        (define (far e) (+ (square (east e)) (square (south e))))
        ;; Every door near enough to know of, as (place . entrance).
        (define doors
          (apply append
                 (map (lambda (p)
                        (map (lambda (e) (cons p e))
                             (filter (lambda (e) (equal? (entrance-location e) location)) (place-entrances p))))
                      (places))))
        (define (near? d)
          (< (length (filter (lambda (other) (< (far (cdr other)) (far (cdr d)))) doors)) 3))
        (define (way-out e)
          (string-append "The way out leads to " (place-name (find-place (car (entrance-location e)))) "."))
        (let ((ways (append (map (lambda (d) (way-to (place-name (car d)) (east (cdr d)) (south (cdr d)))) (filter near? doors))
                            (map way-out (place-entrances (person-settlement id))))))
          (if (null? ways)
              (string-append "There is nothing near " (place-name (person-settlement id)) " but open moor.")
              (apply string-append (car ways) (map (lambda (way) (string-append " " way)) (cdr ways)))))))

    (define (filter keep? xs)
      (cond ((null? xs) '())
            ((keep? (car xs)) (cons (car xs) (filter keep? (cdr xs))))
            (else (filter keep? (cdr xs)))))

    ;; y grows southward.
    (define (compass dx dy)
      (vector-ref #("east" "southeast" "south" "southwest" "west" "northwest" "north" "northeast")
                  (modulo (exact (round (/ (atan dy dx) (atan 1)))) 8)))

    (for-each add-line! species-lines)
    (for-each add-line!
      '((greeting () "Ash on your boots, outlander. What do you want?")
        (greeting ((disposition 0 25)) "You again. Say it quickly, and from over there.")
        (greeting ((disposition 75 100)) "There you are, friend. Sit, if you can find a dry stone.")
        (greeting ((duty . guard)) "Move along, outlander, or do not. But keep your hands where I can see them.")
        (greeting ((duty . guard) (bounty . 1)) "You have a nerve, talking to me. There is a price on you in " settlement ".")
        (greeting ((bounty . 1000)) "They say you killed somebody. I have a family, and a loud voice. Keep your distance.")
        (aside ((person . ilsa) (bounty . 1)) "There is a price on you in " settlement ". The shrine does not ask, but the guards will.")
        (aside ((person . orlo) (bounty . 1)) "The guards are asking after you, and they do not knock. Be quick.")
        (aside ((person . mirella) (bounty . 1)) "Somebody has put a price on you, dearie. I only wish I had thought of it.")
        (aside ((person . barnaby) (bounty . 1)) "The guards have your likeness, friend. It is not a kind one.")
        (greeting ((bounty . 1)) "I know what your head is worth. Talk fast, before I do the sums.")
        (greeting ((species . ashlander)) "Mind the step, it is mostly ash. What brings you to my door?")
        (greeting ((species . tide-born)) "Dry day. They are all dry days, up here. What is it, outlander?")
        (greeting ((species . hollow-kin)) "Do not mind the humming. It is only my ribs. Yes?")
        (greeting ((species . spore-folk)) "Slowly, please. I have only just finished sitting down.")
        (greeting ((species . lantern-child)) "Oh! You have a glow about you. Or is that a lamp?")
        (greeting ((species . quarry-kin)) "Speak up. No, you spoke. I am still hearing it. Go on.")
        (greeting ((species . thornback)) "That is close enough. It is for your sake, not mine.")
        (greeting ((species . marsh-loper)) "Mind my elbows. Mind the other one. Now, what is it?")
        (greeting ((species . harkener)) "I heard you come up the road. You favor the left boot. What do you need?")
        (greeting ((species . kiln-born)) "Stand near, if you are cold. Do not lean.")
        (greeting ((abroad . #t)) "Well met. You are the first today who walked up on two legs and said nothing about my bones.")
        (greeting ((guild . hearth-keepers)) "Hearth keep you warm, outlander. Wipe your feet.")
        (greeting ((guild . graft-guild)) "All your fingers still attached? A pity. What can I do for you?")
        (greeting ((guild . deep-watchers)) "Quietly, now. It has only just stopped listening.")

        ;; Rank. Those below the player defer, and those above give orders. The three of Cinderfell who
        ;; greet in words of their own say it first.
        (greeting ((standing . level)) "One of ours. Good. Then we can both complain about the ones upstairs.")
        (greeting ((standing . below)) "There you are. Straighten your collar and listen, because I will say it once. There is work, and it is yours.")
        (greeting ((guild . hearth-keepers) (standing . below)) "Feet wiped? Then stop warming your hands and make yourself useful. There are coals to carry and dead to put back.")
        (greeting ((guild . graft-guild) (standing . below)) "Ah, hands. Attached, even. Wash them, and then do as you are told with them.")
        (greeting ((guild . deep-watchers) (standing . below)) "Stand there. No, there. Now be quiet, and I will tell you where to go and what to count.")
        (greeting ((standing . above)) "Oh! I did not hear you come in. Is there anything you need? Anything at all?")
        (greeting ((guild . hearth-keepers) (standing . above)) "Forgive the state of the hearth, I was about to see to it. Take the warm chair. It is yours, by rights.")
        (greeting ((guild . graft-guild) (standing . above)) "I was not touching it. That is, good day. Shall I clear the bench for you?")
        (greeting ((guild . deep-watchers) (standing . above)) "I have kept the lamps as you like them. Nothing has moved. I counted twice, in case you asked.")
        (greeting ((standing . suspended)) "You are not to be here, and I am not to talk to you. Make amends to someone with a seat, or make yourself scarce.")
        (greeting ((standing . expelled)) "We struck your name out. I held the candle. Say what you came to say to someone who can forgive it, if any will.")
        (aside ((person . ilsa) (standing . below)) "There is work for you in the Ember Hall, and I expect it done.")
        (aside ((person . orlo) (standing . below)) "Vex wants hands at the Whetstone. Yours will do.")
        (aside ((person . barnaby) (standing . below)) "The Sounding House has a chair with your name on it, and a list.")
        (aside ((person . ilsa) (standing . above)) "High rank or not, you still track in ash. Forgive me. Old habit.")
        (aside ((person . orlo) (standing . above)) "You outrank me now. I have hidden the good saw, out of respect.")
        (aside ((person . barnaby) (standing . above)) "I would stand for you, but I am standing already. Consider it done twice.")
        (aside ((person . ilsa) (standing . suspended)) "You are suspended from the Hearth-Keepers. I would take it up with your conscience, and then with me.")
        (aside ((person . orlo) (standing . suspended)) "You are suspended from the Graft-Guild. It is cheaper than being dismantled.")
        (aside ((person . barnaby) (standing . suspended)) "You are suspended from the Deep-Watchers, friend. The lamps have been told.")
        (aside ((person . ilsa) (standing . expelled)) "The Hearth-Keepers have put you out. I still light the shrine for everyone, so stand there, and not here.")
        (aside ((person . orlo) (standing . expelled)) "The Graft-Guild has put you out. I am told to keep my hands to myself, and so are you.")
        (aside ((person . barnaby) (standing . expelled)) "The Deep-Watchers have put you out. I did not see you, friend, and I am looking right at you.")
        (refusal ((standing . suspended)) "Not while you are suspended. Make your amends first.")
        (refusal ((standing . expelled)) "The guild does not trade with those it has put out.")

        (my-name () "I am " name ", of " settlement ". And you are an outlander, by the boots.")
        (my-name ((abroad . #t)) name ". Of nowhere much, lately. I move when the ash gets over my boots.")
        (my-name ((disposition 0 25)) name ". Remember it, and use it less.")
        (my-name ((disposition 75 100)) "Call me " name ". My friends do, and so should you.")
        (my-name ((species . ashlander)) "The name is " name ". My people have swept these steps for longer than there were steps.")
        (my-name ((species . tide-born)) name ". It sounds better underwater, but what does not?")
        (my-name ((species . hollow-kin)) name ". Say it softly, or it echoes in me until supper.")
        (my-name ((species . spore-folk)) name ". It was longer once. Parts of it fell off in the wet.")
        (my-name ((species . lantern-child)) "They call me " name ". The moths call me something else.")
        (my-name ((species . quarry-kin)) name ". I would tell you the long form, but you have only the one life.")
        (my-name ((species . thornback)) name ". We do not shake hands. We nod, and everybody keeps their skin.")
        (my-name ((species . marsh-loper)) name ". Do not get up. I can reach you from here.")
        (my-name ((species . harkener)) name ". There is no need to raise your voice. Please, there is no need.")
        (my-name ((species . kiln-born)) name ". They stamped it on my heel before the firing, so I could not lose it.")
        (my-name ((guild . hearth-keepers)) name ", " rank " of the Hearth-Keepers.")
        (my-name ((guild . graft-guild)) name ", " rank " of the Graft-Guild. I would shake your hand, but I may want to keep it.")
        (my-name ((guild . deep-watchers)) name ", " rank " of the Deep-Watchers. Do not repeat it near a well.")
        (my-name ((person . ilsa)) "Ilsa Marrow, hedge-priest. I light the shrine, I bury the dead, and I ask favors of outlanders.")
        (my-name ((person . orlo)) "Orlo the Bone-Graft. It is a title, and I earned it on both arms.")
        (my-name ((person . mirella)) "Mirella the Odd-Broker, dearie. You would understand if you saw my shelves.")
        (my-name ((person . barnaby)) "Brother Barnaby. Brother to whom, the stars have not said.")

        (trade () "Whatever needs doing. I haul, I mend, and I sweep the ash off " settlement " so that it can fall again.")
        (trade ((abroad . #t)) "I walk, mostly. I carry word one way and salt the other, and I pick what grows beside the road.")
        (trade ((duty . guard)) "I walk " settlement ", end to end, and I look at people. If I see the one I am looking for, I stop walking.")
        (trade ((species . ashlander)) "I cut peat and bank fires. In " settlement " that is a trade, a duty, and most of the conversation.")
        (trade ((species . tide-born)) "I smoke eels and mend nets. Yes, up here. The eels come by cart, and so did I.")
        (trade ((species . hollow-kin)) "I tune things. Pipes, bells, kettles. Whatever rings, I can hear what is wrong with it.")
        (trade ((species . spore-folk)) "I grow supper in the dark. Caps, mostly. No, none of them are relatives.")
        (trade ((species . lantern-child)) "I trim wicks and carry lamps for people who are afraid of the dark. I do not ask why they are.")
        (trade ((species . quarry-kin)) "I hold things up. Walls, roofs, the end of a table. The pay is poor, but nobody rushes me.")
        (trade ((species . thornback)) "I card wool. I need no tools for it, and I am tired of hearing that this is funny.")
        (trade ((species . marsh-loper)) "I pick fruit, patch roofs, and fetch cats. Nobody in the parish owns a ladder now.")
        (trade ((species . harkener)) "I listen at walls for rats, rot, and leaks. I also hear everything else, and that costs extra to forget.")
        (trade ((species . kiln-born)) "I dry laundry and warm bricks. In winter I am invited everywhere.")
        (trade ((guild . hearth-keepers)) "I serve the Hearth-Keepers as " rank ". I carry coals, mend cairns, and count the graves twice.")
        (trade ((guild . hearth-keepers) (rank . 4)) "I am " rank " of the Hearth-Keepers. Others carry the coals now. I carry the blame when one goes out.")
        (trade ((guild . graft-guild)) "I am " rank " in the Graft-Guild. Bring me harvested organs and I will find each a better home.")
        (trade ((guild . graft-guild) (rank . 4)) "I am " rank " of the Graft-Guild. I no longer cut. I point, and somebody nervous cuts.")
        (trade ((guild . deep-watchers)) "I watch, as " rank " of the Deep-Watchers. We map the barrows, and then we map what moved.")
        (trade ((guild . deep-watchers) (rank . 4)) "I am " rank " of the Deep-Watchers. I read the maps the young ones bring back, and I count the young ones.")
        (trade ((person . mirella)) "I buy what is strange and sell what is useful, dearie. You would be surprised how often it is the same jar.")

        (settlement () settlement "? It keeps the rain off, some nights. Out here in " region " that is all one asks.")
        (settlement ((abroad . #t)) settlement "? I have slept there. The beds are softer than the road, and they charge you for it.")
        (settlement ((disposition 0 25)) settlement " was quieter before you came.")
        (settlement ((settlement . cinderfell)) "Cinderfell is one shrine, a few roofs, and a great deal of ash. You learn to like the taste.")
        (settlement ((settlement . cinderfell) (species . tide-born)) "Cinderfell? There is not a drop in it to breathe. Still, nobody here has ever drowned.")
        (settlement ((settlement . cinderfell) (species . hollow-kin)) "Cinderfell hums, if you stand still. The shrine is a low note, and the barrow is a lower one.")
        (settlement ((settlement . cinderfell) (species . spore-folk)) "Cinderfell keeps too many fires for my liking. Warm people, though. I stand near the people.")
        (settlement ((settlement . cinderfell) (species . lantern-child)) "Cinderfell has the best windows on the moor. I have looked in all of them. Politely.")
        (settlement ((settlement . cinderfell) (species . quarry-kin)) "Cinderfell is new. Give it a thousand years, and it will be a decent hill.")
        (settlement ((settlement . cinderfell) (species . thornback)) "Cinderfell has wide doors and people who knock first. I ask no more of a town.")
        (settlement ((settlement . cinderfell) (species . marsh-loper)) "Cinderfell has low lintels. I have met every one of them, forehead first.")
        (settlement ((settlement . cinderfell) (species . harkener)) "Cinderfell is loud. Everyone here snores in a different key, and I could name them for you.")
        (settlement ((settlement . cinderfell) (species . kiln-born)) "Cinderfell suits me. It is the only town where the ash on the floor is not blamed on me.")
        (settlement ((settlement . cinderfell) (guild . hearth-keepers)) "Cinderfell stands because its shrine is lit. Ask Ilsa Marrow what happens when it is not.")
        (settlement ((settlement . cinderfell) (guild . graft-guild)) "Cinderfell pays badly and dies often. One makes a living. Orlo makes several.")
        (settlement ((settlement . cinderfell) (guild . deep-watchers)) "Cinderfell is a lid with houses on it. Pleasant houses. I sleep on the upper floor.")

        (settlement ((settlement . hushwick)) "Hushwick has no doors, because doors slam, and no roofs, because rain is company. Keep your voice down and you may stay as long as you like.")
        (settlement ((settlement . hushwick) (species . harkener)) "We built Hushwick as far as we could get from the sea, the forges, and the singing. Then you walked up, in those boots.")
        (settlement ((settlement . hushwick) (species . marsh-loper)) "Heather all the way to the sky and not one lintel. Run, jump, and come down where you please. I can teach you the middle part.")
        (settlement ((settlement . hushwick) (guild . deep-watchers)) "The stones south of Hushwick were here first. We only stand in the middle, listen, and write down what they do not say.")
        (settlement ((settlement . brinehook)) "Brinehook is five dead whales and whoever was hungry enough to stay. The ribs keep the wind off. The smell keeps the rest off.")
        (settlement ((settlement . brinehook) (species . tide-born)) "You can hear the sea from Brinehook, and that is as near as it gets. We hook what it leaves behind, and we do not ask it for more.")
        (settlement ((settlement . brinehook) (guild . graft-guild)) "A whale is a great many parts that have stopped arguing. Where else would the Graft-Guild put a bench?")

        (nearby () directions " Take a light, and tell somebody before you go.")
        (nearby ((abroad . #t)) sights " " directions " Sleep light if you sleep out there.")
        (nearby ((disposition 0 25)) directions " Go and see it. Take your time.")
        (nearby ((species . spore-folk)) directions " I walked there once. It took a season, but I stopped to root.")
        (nearby ((species . lantern-child)) directions " It glows a little at night, if you let your eyes go soft.")
        (nearby ((guild . hearth-keepers)) directions " Leave the dead as you find them, unless they get up.")
        (nearby ((guild . graft-guild)) directions " Bring a sack, and do not squeeze the contents.")
        (nearby ((guild . deep-watchers)) directions " It was there this morning, at least. We check.")

        (dangers () dangers " What lives there will not go easy on you because you are new.")
        (dangers ((abroad . #t)) dangers " I walk around all of them, and my knees know every extra mile.")
        (dangers ((disposition 0 25)) dangers " You, though, should see them all. Go alone.")
        (dangers ((duty . guard)) dangers " I do not patrol there. Nobody who did came back to be paid.")
        (dangers ((guild . hearth-keepers)) dangers " We have run out of people to send after the last ones.")
        (dangers ((guild . graft-guild)) dangers " The best organs on the moor are out there, and so are six people I sent to fetch them.")
        (dangers ((guild . deep-watchers)) dangers " We mapped them once. The maps came back.")

        (ruler () "Whoever shouts last. It is quieter than it sounds.")
        (ruler ((abroad . #t)) "Out here? The weather, mostly. It does not hold audiences.")
        (ruler ((settlement . cinderfell)) "Nobody, on paper. The shrine is lit or it is not, and we all do as Ilsa Marrow says until it is.")
        (ruler ((settlement . hushwick)) "Whoever is quietest. We held a vote once, and everybody was too polite to count it out loud.")
        (ruler ((settlement . brinehook)) "The best harpoon does. It changes hands at the winter supper, and we try to hold it before the drinking.")

        (latest-rumor () "They say somebody heard hammering under " (place vel-aruun) ", from the inside.")
        (latest-rumor ((abroad . #t)) hearsay)
        (latest-rumor ((duty . guard) (bounty . 1)) "I hear there is a price on you in " settlement ". I heard it from me.")
        (latest-rumor ((bounty . 1000)) "They say there is a killer loose in " settlement ". They say it, and then they look at you.")
        (latest-rumor ((bounty . 1)) "They say there is a price on somebody in " settlement ". They say the boots match yours.")
        (latest-rumor ((settlement . cinderfell)) "Somebody leaves a lamp at the door of " (place vel-aruun) " every evening. By morning it is empty, and it has been cleaned.")
        (latest-rumor ((person . pell)) "I have a cousin in " (place hushwick) ", west in the heather, who can cross a gravel yard without a sound. She teaches it, if you ask quietly.")
        (latest-rumor ((person . yarrick)) "They want hunters in " (place brinehook) ", out southeast on the sand. A captain there will teach you the spear, if the walk does not teach you something first.")
        (latest-rumor ((settlement . hushwick)) "Hounds have dug in all over the heather, three to a hole. Stay on the road, and if you hear panting that is not yours, do not run.")
        (latest-rumor ((settlement . brinehook)) "Something with too many legs is burrowing in the dunes. They keep away from the road. Nobody has asked them why.")
        (latest-rumor ((settlement . cinderfell) (species . tide-born)) "The water in the bottom of " (place vel-aruun) " is salt. The sea is nowhere near it. Nobody else finds that rude.")
        (latest-rumor ((settlement . cinderfell) (species . hollow-kin)) "Something in " (place vel-aruun) " has learned a new note. I would rather not say how I know.")
        (latest-rumor ((settlement . cinderfell) (species . spore-folk)) "The moss on the door of " (place vel-aruun) " has stopped growing on one side. The inside.")
        (latest-rumor ((settlement . cinderfell) (species . lantern-child)) "There was a light at the door of " (place vel-aruun) " last night. It waved. I waved back.")
        (latest-rumor ((settlement . cinderfell) (species . quarry-kin)) (place vel-aruun) " has settled a finger deeper since spring. I felt it in my feet. Hills do not usually hurry.")
        (latest-rumor ((settlement . cinderfell) (species . thornback)) (place vel-aruun) " coughed up a pack mule on market day. It was thinner, and it would not go near anybody with a lamp.")
        (latest-rumor ((settlement . cinderfell) (species . marsh-loper)) (place vel-aruun) " has fresh footprints at the door, long ones, all going in. I counted my cousins. We are none of us missing.")
        (latest-rumor ((settlement . cinderfell) (species . harkener)) (place vel-aruun) " knocks at night. Three, then two, then three. Last night something in the village knocked back.")
        (latest-rumor ((settlement . cinderfell) (species . kiln-born)) (place vel-aruun) " breathes warm air in the mornings. I went and stood in it. It felt like being recognized.")
        (latest-rumor ((settlement . cinderfell) (guild . hearth-keepers)) "We found a cairn stone turned over between here and " (place vel-aruun) ". Stones do not do that by themselves, or did not.")
        (latest-rumor ((settlement . cinderfell) (guild . graft-guild)) "Orlo paid double for something out of " (place vel-aruun) " and will not say what. It is in the blue jar. It knocks.")
        (latest-rumor ((settlement . cinderfell) (guild . deep-watchers)) "We measured the first hall of " (place vel-aruun) " again. It is a pace longer than it was. We are hoping the pace is ours.")

        (barrow () (place vel-aruun) "? Old, deep, and badly closed. People go in for gold and come out for good, if they come out.")
        (barrow ((species . hollow-kin)) (place vel-aruun) " sings through my ribs when the wind is right. I have asked it to stop.")
        (barrow ((guild . hearth-keepers)) (place vel-aruun) " is ours to keep shut. We do not keep it well enough. If you go down, burn what you can and bury the rest.")
        (barrow ((guild . graft-guild)) (place vel-aruun) " is the best larder on the moor. Everything in it is fresh, considering.")
        (barrow ((guild . deep-watchers)) (place vel-aruun) " has three levels we agree on. Sketch what you see, and do not sketch it twice.")
        (barrow ((person . mirella))
         "I buy what climbs out of it and never ask what it wanted. Take a mending draught down with you, dearie. Take two.")
        (barrow ((person . barnaby))
         "The oldest cork of them all. Aruun was hammered in to stop the neck, and corks do not enjoy their work.")

        (aruun ((person . barnaby))
         "A chieftain, Ilsa says. The sky says a doorman. He was not laid down to rest, friend. He was laid down to lean on the door.")

        (hollow-choir () "The singing under the moor? I put a pillow over my head, like everybody else.")
        (hollow-choir ((species . hollow-kin)) "People ask whether they are cousins of mine. They are not. We checked.")
        (hollow-choir ((guild . deep-watchers)) "We count their voices every new moon. We do not enjoy how the sum comes out.")
        (hollow-choir ((person . ilsa))
         "Barnaby's word for the singing below. I call it the unburied. Leave them a prayer or a blade, but never a verse in return.")
        (hollow-choir ((person . orlo))
         "Lovely lungs. If one of them drops, bring me the bell from its chest before it stops humming.")
        (hollow-choir ((person . mirella))
         "They sing in threes, always a note flat. I stopped my ears with candle wax once and heard them better.")

        (organs ((guild . graft-guild)) "Cut quickly, wrap it wet, and never put two in one jar. They talk.")
        (organs ((guild . hearth-keepers)) "What is laid under stone should stay whole. I will say no more, and you should do no more.")
        (organs ((person . ilsa))
         "Orlo's trade. What is laid under stone should stay whole. Still, I would rather you came back alive than clean.")))

    ;; What maps/regions.dron has people say of their settlement and of who rules it, and what whoever that is says.
    (for-each
      (lambda (s)
        (define (says topic key)
          (let ((text (assq key s))) (when text (add-line! (list topic (list (cons 'settlement (cdr (assq 'id s)))) (cdr text))))))
        (says 'settlement 'about)
        (says 'ruler 'rule)
        (says 'latest-rumor 'rumor)
        (when (assq 'ruler s)
          (for-each (lambda (id)
                      (add-line! (list 'ruler (list (cons 'person id)) "I do. Somebody has to, and I was the only one sitting down.")))
                    (filter (lambda (id) (string=? (cdr (assq 'ruler s)) (person-name id))) (people-ids)))))
      (map cdr settlement-rows))))
