;; Everyone who can be met, by ID. A row of the table is all it takes to add someone.
;; A <person> is one of them in a running game, with a creature for a body.
(define-library (ashmoor people)
  (export add-person! sync-townsfolk! people-ids person-name person-species person-guild person-rank person-home person-bed person-outdoors person-settlement
          person-guard? person-stays? person-services person-lessons person-level person-disposition person-response
          services service? service-title service-action
          make-people person-id person-body person-angle person-face! person-go! person-plan person-plan-set!
          person-location person-alive? person-hostile? person-coward?
          person->row person-changed? restore-person! arrow-ids restore-arrows!)
  (import (scheme base) (scheme cxr) (scheme inexact) (ashmoor character) (ashmoor creature) (ashmoor factions)
          (ashmoor items) (ashmoor moor) (ashmoor place)
          (only (komodo world) entity-id entity-kind entity-x entity-y entity-angle entity-prop))
  (begin
    ;; (id title action); (ashmoor game) carries out the action.
    (define services
      '((graft-bench "Graft & Weapon Shop" open-graft)
        (buy-potion "Buy Mending Potion" buy-potion)
        (brew-alchemy "Brew Organ Draught" open-alchemy)
        (open-spellmake "Craft Custom Spell" open-spellmake)
        (enchant "Enchant Weapons & Armor" open-enchant)
        (buy-jar "Buy Soul Jar" buy-jar)
        (guild-stores "Guild Stores" guild-stores) ; this and the next are for members; see (ashmoor game_guild)
        (fence "Sell Stolen Goods" open-fence)
        ;; Each settlement they go to is listed instead of this; see destinations in (ashmoor game_social).
        (travel "Travel" #f)))
    (define (service? id) (and (assq id services) #t))
    (define (service-title id) (cadr (assq id services)))
    (define (service-action id) (caddr (assq id services)))

    ;; Each row is (id (field . value) ...), with every field:
    ;;   name        as shown
    ;;   species     a race from (ashmoor character), which also sets their size, traits, and picture
    ;;   guild rank  a faction and a rank in it from 1 to 5, or #f and 0
    ;;   home        (location x y angle), where they stand and which way they face, or moor for
    ;;               where the world file puts them
    ;;   services    IDs from the list above
    ;;   lessons     what they train, as (skill . their own level)
    ;;   level       sets their health and fighting skill
    ;;   disposition toward the player at first, from 0 to 100; 50 is neutral
    ;;   response    fight or flee, when attacked
    ;;   carries     what their pockets or corpse hold: (gold . marks), (potion . count), (organ . id), (armor . id)
    ;; and three that most rows leave out:
    ;;   duty        guard, for someone who patrols the settlement they live in; see (ashmoor game_guard)
    ;;   bed         (location x y angle), where they sleep; without one, they do at home; see (ashmoor game_routine)
    ;;   stays       #t for someone who keeps no hours, and is up and wherever they are left day and night
    (define table '())

    (define person-fields
      '(name species guild rank home services lessons level disposition response carries))

    (define (all? pred xs)
      (or (null? xs) (and (pred (car xs)) (all? pred (cdr xs)))))

    ;; Raises an error on a bad row, so a mistake in the table shows at startup.
    (define (add-person! row)
      (define (field key)
        (cdr (or (assq key (cdr row)) (error "person lacks a field" (car row) key))))
      (define (check key ok?) (unless ok? (error "bad field for person" (car row) key)))
      (for-each field person-fields)
      (check 'id (and (symbol? (car row)) (not (assq (car row) table))))
      (check 'name (string? (field 'name)))
      (find-race (field 'species))
      (if (field 'guild)
          (begin
            (find-faction (field 'guild))
            (check 'rank (memv (field 'rank) '(1 2 3 4 5))))
          (check 'rank (eqv? (field 'rank) 0)))
      (let ((home (field 'home)))
        (check 'home (if (eq? home 'moor) (moor-person (car row)) (and (list? home) (= (length home) 4) (location? (car home)) (all? real? (cdr home))))))
      (check 'services (all? service? (field 'services)))
      (check 'lessons (all? (lambda (e)
                              (and (pair? e) (skill-governor (car e)) (exact-integer? (cdr e)) (<= 1 (cdr e) 100)))
                            (field 'lessons)))
      (check 'level (and (exact-integer? (field 'level)) (>= (field 'level) 1)))
      (check 'disposition (and (exact-integer? (field 'disposition)) (<= 0 (field 'disposition) 100)))
      (check 'response (memq (field 'response) '(fight flee)))
      (check 'carries (all? (lambda (e)
                              (and (pair? e)
                                   (case (car e)
                                     ((gold potion) (and (exact-integer? (cdr e)) (> (cdr e) 0)))
                                     ((organ armor) (symbol? (cdr e)))
                                     (else #f))))
                            (field 'carries)))
      (let ((bed (assq 'bed (cdr row))))
        (check 'bed (or (not bed) (and (list? bed) (= (length bed) 5) (location? (cadr bed)) (all? real? (cddr bed))))))
      (check 'duty (memq (cdr (or (assq 'duty (cdr row)) '(duty . guard))) '(guard)))
      (check 'stays (boolean? (cdr (or (assq 'stays (cdr row)) '(stays . #t)))))
      (set! table (append table (list row))))

    (define (people-ids) (map car table))

    (define (person-field id key)
      (cdr (assq key (cdr (or (assq id table) (error "unknown person" id))))))
    (define (person-name id) (person-field id 'name))
    (define (person-species id) (person-field id 'species))
    (define (person-guild id) (person-field id 'guild))
    (define (person-rank id) (person-field id 'rank))
    (define (person-home id)
      (let ((home (person-field id 'home)))
        (if (eq? home 'moor)
            (let ((e (moor-person id)))
              (list '(cinderfell . 0) (entity-x e) (entity-y e) (degrees->radians (entity-angle e))))
            home)))

    (define (person-bed id)
      (let ((bed (assq 'bed (cdr (assq id table))))) (and bed (cdr bed))))
    ;; (location x y) of someone's home as seen from the moor: the front door, if they live in a building.
    (define (person-outdoors id)
      (let* ((home (person-home id)) (p (find-place (car (car home)))) (door (place-door p)))
        (cond (door (list '(cinderfell . 0) (entity-x door) (entity-y door)))
              ((eq? (place-kind p) 'interior)
               (let ((front (passage-outer (car (place-passages p)))))
                 (list (entrance-location front) (+ (entrance-door-x front) 0.5) (+ (entrance-door-y front) 0.5))))
              (else home))))

    ;; The place someone is from: the settlement around their home, or else the location's own.
    (define (person-settlement id)
      (let ((home (person-outdoors id))) (place-around (car home) (cadr home) (caddr home))))

    ;; Someone's entity in the world file, or #f.
    (define (moor-person id)
      (let loop ((es (moor-entities 'person)))
        (cond ((null? es) #f)
              ((eq? (entity-prop (car es) 'id) id) (car es))
              (else (loop (cdr es))))))
    (define (person-guard? id) (and (assq 'duty (cdr (assq id table))) #t))
    (define (person-stays? id) (cdr (or (assq 'stays (cdr (assq id table))) '(stays . #f))))
    (define (person-services id) (person-field id 'services))
    (define (person-lessons id) (person-field id 'lessons))
    (define (person-level id) (person-field id 'level))
    (define (person-disposition id) (person-field id 'disposition))
    (define (person-response id) (person-field id 'response))

    ;; The world file has Cinderfell's folk on floor cells clear of column x=111.5, which
    ;; smoke_test walks.
    (for-each add-person!
      `((ilsa (name . "Ilsa Marrow") (species . ashlander) (guild . hearth-keepers) (rank . 3)
              (home . moor) (services)
              (lessons (restoration . 50) (block . 40) (blade . 35)) (level . 8)
              (disposition . 50) (response . fight) (carries (gold . 30) (potion . 1))
              (bed (ilsa-house . 1) 1.7 1.4 0.0))
        (orlo (name . "Orlo the Bone-Graft") (species . hollow-kin) (guild . graft-guild) (rank . 3)
              (home . moor) (services graft-bench)
              (lessons (grafting . 60) (short-blade . 45) (blunt . 40)) (level . 10)
              (disposition . 50) (response . fight) (carries (gold . 120) (organ . rib-spine))
              (bed (orlo-house . 1) 7.6 1.4 0.0))
        (mirella (name . "Mirella the Odd-Broker") (species . tide-born) (guild . #f) (rank . 0)
                 (home . moor) (services buy-potion brew-alchemy)
                 (lessons (mercantile . 60) (alchemy . 55) (illusion . 40)) (level . 5)
                 (disposition . 50) (response . flee) (carries (gold . 90) (potion . 1))
                 (bed (mirella-house . 1) 7.3 1.4 0.0))
        (barnaby (name . "Brother Barnaby") (species . lantern-child) (guild . deep-watchers) (rank . 3)
                 (home . moor) (services open-spellmake enchant buy-jar)
                 (lessons (mysticism . 60) (alteration . 50) (destruction . 45)) (level . 6)
                 (disposition . 50) (response . flee) (carries (gold . 25))
                 (bed (barnaby-house . 2) 1.6 1.4 0.0))
        ;; One of each species not yet in town, with placeholder names and no lines of their own.
        ;; Each lives in their people's quarter; see maps/species.dron.
        (bosk (name . "Bosk") (species . spore-folk) (guild . #f) (rank . 0)
              (home . moor) (services) (lessons) (level . 4)
              (disposition . 50) (response . flee) (carries (gold . 8)))
        (dolm (name . "Dolm") (species . quarry-kin) (guild . #f) (rank . 0)
              (home . moor) (services) (lessons) (level . 9)
              (disposition . 50) (response . fight) (carries (gold . 20)))
        (tansy (name . "Tansy Quill") (species . thornback) (guild . #f) (rank . 0)
               (home . moor) (services buy-potion) (lessons) (level . 5)
               (disposition . 50) (response . fight) (carries (gold . 14)))
        (yarrick (name . "Yarrick Longshank") (species . marsh-loper) (guild . #f) (rank . 0)
                 (home . moor) (services travel) (lessons) (level . 6)
                 (disposition . 50) (response . flee) (carries (gold . 11)))
        (pell (name . "Pell") (species . harkener) (guild . #f) (rank . 0)
              (home . moor) (services) (lessons) (level . 4)
              (disposition . 50) (response . flee) (carries (gold . 9)))
        (cinna (name . "Cinna Ashpot") (species . kiln-born) (guild . #f) (rank . 0)
               (home . moor) (services) (lessons) (level . 6)
               (disposition . 50) (response . fight) (carries (gold . 16)))
        ;; Those who are at home while the four with houses are out.
        (wren-marrow (name . "Wren Marrow") (species . ashlander) (guild . #f) (rank . 0)
              (home (ilsa-house . 1) 6.5 1.6 1.57) (services) (lessons) (level . 3)
              (disposition . 50) (response . flee) (carries (gold . 5)))
        (stitch (name . "Stitch") (species . hollow-kin) (guild . #f) (rank . 0)
                (home (orlo-house . 1) 8.5 1.6 1.57) (services) (lessons) (level . 4)
                (disposition . 50) (response . flee) (carries (gold . 7)))
        (coral-odd (name . "Coral Odd") (species . tide-born) (guild . #f) (rank . 0)
               (home (mirella-house . 1) 6.5 4.6 -1.57) (services) (lessons) (level . 3)
               (disposition . 50) (response . flee) (carries (gold . 12)))
        (little-moth (name . "Moth") (species . lantern-child) (guild . #f) (rank . 0)
              (home (barnaby-house . 1) 6.5 4.5 3.14) (services) (lessons) (level . 2)
              (disposition . 50) (response . flee) (carries (gold . 3)))))

    ;; Who keeps each guild's hall in a settlement: its head, who mostly stays by the hearth, someone
    ;; who minds the stores, and someone new, upstairs. Each is (id name species rank (service ...)
    ;; (lesson ...) level response). They are only there while the world file has the hall.
    (define hall-staff
      '((hearth-keepers cinderfell
         (orla "Hearth-Warden Orla" ashlander 4 () ((restoration . 75) (block . 65)) 16 fight)
         (wick "Wick Tallow" lantern-child 2 (guild-stores) ((restoration . 35)) 6 flee)
         (cole "Cole Banks" thornback 1 () () 4 fight))
        (hearth-keepers hushwick
         (edda "Cairn-Mother Edda" quarry-kin 4 () ((blade . 65) (armor . 60)) 17 fight)
         (sorrel "Sorrel Keep" harkener 2 (guild-stores) ((athletics . 40)) 6 flee)
         (bram "Bram Stile" marsh-loper 1 () () 4 flee))
        (graft-guild cinderfell
         (vex "Chirurgeon Vex" hollow-kin 4 () ((grafting . 85) (alchemy . 75)) 15 fight)
         (nib "Nib" spore-folk 2 (guild-stores) ((alchemy . 35)) 5 flee)
         (tully "Tully Splint" ashlander 1 () () 4 flee))
        (graft-guild brinehook
         (marl "Mother Marl" tide-born 4 () ((short-blade . 70) (grafting . 65)) 16 fight)
         (pinch "Pinch" marsh-loper 2 (guild-stores) ((mercantile . 40)) 6 flee)
         (osk "Osk Rendle" quarry-kin 1 () () 7 fight))
        (deep-watchers cinderfell
         (soren "Lamplighter Soren" lantern-child 4 () ((mysticism . 85) (illusion . 70)) 14 flee)
         (taper "Taper Lune" harkener 2 (guild-stores) ((alteration . 35)) 5 flee)
         (dov "Dov Inkstain" tide-born 1 () () 4 flee))
        (deep-watchers hushwick
         (hark "Hark Nine-Bells" harkener 4 () ((mysticism . 65) (spear . 60)) 15 fight)
         (mim "Mim" spore-folk 2 (guild-stores) ((illusion . 40)) 5 flee)
         (perrin "Perrin Low" thornback 1 () () 5 fight))
        (iron-oath cinderfell
         (harl "Captain Harl Dunmar" thornback 4 () ((blade . 75) (block . 70)) 18 fight)
         (gritta "Gritta Hobnail" quarry-kin 2 (guild-stores) ((blunt . 45)) 9 fight)
         (rusk "Rusk" kiln-born 1 () () 6 fight))
        (iron-oath brinehook
         (thessaly "Sergeant Thessaly" ashlander 4 () ((armor . 75) (spear . 65)) 18 fight)
         (mudge "Mudge" marsh-loper 2 (guild-stores) ((athletics . 40)) 8 fight)
         (corin "Corin Dent" tide-born 1 () () 5 fight))
        (glass-college cinderfell
         (ysolde "Provost Ysolde" lantern-child 4 () ((destruction . 80) (alteration . 70)) 15 fight)
         (quill "Quillon Ash" spore-folk 2 (guild-stores open-spellmake) ((alchemy . 40)) 6 flee)
         (pim "Pim Halfword" harkener 1 () () 4 flee))
        (glass-college hushwick
         (aldous "Reader Aldous" hollow-kin 4 () ((destruction . 65) (alteration . 65)) 14 flee)
         (sedge "Sedge" tide-born 2 (guild-stores open-spellmake) ((illusion . 40)) 6 flee)
         (lark "Lark Unlettered" ashlander 1 () () 4 flee))
        (quiet-hands cinderfell
         (may "Mother Maybe" marsh-loper 4 () ((short-blade . 65) (illusion . 60)) 14 fight)
         (figs "Figs" spore-folk 2 (guild-stores fence) ((mercantile . 45)) 6 flee)
         (nobody-much "Nobody Much" harkener 1 () () 5 flee))
        (quiet-hands brinehook
         (slip "Uncle Slip" tide-born 4 () ((sneak . 75) (acrobatics . 65)) 14 flee)
         (button "Button" lantern-child 2 (guild-stores fence) ((sneak . 40)) 6 flee)
         (dregs "Dregs" thornback 1 () () 6 fight))
        (salt-company cinderfell
         (ottoline "Factor Ottoline" ashlander 4 () ((mercantile . 80) (restoration . 55)) 13 flee)
         (tally "Tally Brine" tide-born 2 (guild-stores buy-potion) ((alchemy . 35)) 6 flee)
         (hod "Hod" quarry-kin 1 () () 7 fight))
        (salt-company brinehook
         (brisk "Factor Brisk" marsh-loper 4 () ((mercantile . 75) (athletics . 60)) 13 flee)
         (penny "Penny Scales" kiln-born 2 (guild-stores buy-potion) ((spear . 35)) 7 fight)
         (oakum "Oakum Reeve" hollow-kin 1 () () 5 flee))
        (last-courtesy cinderfell
         (amiable "Host Amiable" hollow-kin 4 () ((short-blade . 80) (alchemy . 65)) 18 fight)
         (lint "Lint" harkener 2 (guild-stores) ((illusion . 45)) 9 fight)
         (gentle "Gentle Bo" quarry-kin 1 () () 9 fight))
        (last-courtesy hushwick
         (solace "Hostess Solace" lantern-child 4 () ((sneak . 80) (marksman . 70)) 18 fight)
         (crumb "Crumb" spore-folk 2 (guild-stores) ((sneak . 45)) 8 fight)
         (tidy "Tidy Marsh" marsh-loper 1 () () 6 fight))))

    ;; Where the three stand, as (floor x y angle).
    (define hall-spots '((1 2.5 3.6 1.57) (1 7.5 2.5 1.57) (2 8.5 5.0 0.0)))

    ;; Rows for the staff of every hall on the map. A second hall of a guild in one settlement has none.
    (define (staff-rows)
      (let loop ((es (moor-entities 'building)) (manned '()))
        (if (null? es)
            '()
            (let* ((e (car es))
                   (town (place-id (place-around '(cinderfell . 0) (entity-x e) (entity-y e))))
                   (staff (and (eq? (entity-prop e 'plan) 'guild-hall)
                               (let find ((rows hall-staff))
                                 (cond ((null? rows) #f)
                                       ((and (eq? (car (car rows)) (entity-prop e 'owner)) (eq? (cadr (car rows)) town)) (car rows))
                                       (else (find (cdr rows))))))))
              (if (and staff (settlement-at (entity-x e) (entity-y e)) (not (memq staff manned)))
                  (append (map (lambda (p spot)
                                 (let ((field (lambda (i) (list-ref p i))))
                                   `(,(field 0) (name . ,(field 1)) (species . ,(field 2)) (guild . ,(car staff)) (rank . ,(field 3))
                                                (home ,(cons (place-id (entity-place e)) (car spot)) ,@(cdr spot))
                                                (services ,@(field 4)) (lessons ,@(field 5)) (level . ,(field 6)) (disposition . 50)
                                                (response . ,(field 7)) (carries (gold . ,(* 6 (field 3)))))))
                               (cddr staff) hall-spots)
                          (loop (cdr es) (cons staff manned)))
                  (loop (cdr es) manned))))))

    ;; Where those who live in a building of each plan stand, in the order of the world file, as (floor x y angle).
    (define plan-spots
      `((cottage (1 1.6 3.5 0.0) (1 5.4 3.4 3.14))
        (longhouse (1 5.5 3.5 1.57) (1 9.5 5.4 3.14) (1 2.5 5.4 0.0))
        (shop (1 4.5 2.5 1.57) (1 7.4 5.4 3.14))
        (tavern (1 9.5 5.5 3.14) (1 3.5 5.5 0.0) (2 3.5 4.5 0.0))
        (manor (1 7.5 2.6 1.57) (1 2.5 6.5 0.0) (2 4.5 3.5 1.57))
        (ilsa-house (1 6.5 5.5 3.14) (1 5.5 2.5 1.57))
        (orlo-house (1 4.5 4.5 3.14) (1 8.5 4.5 3.14))
        (mirella-house (1 3.5 3.5 3.14) (1 3.5 2.5 3.14))
        (guild-hall ,@hall-spots)))

    ;; The residents of the world file that have a building, with the home of each.
    (define homes '())
    (define (housed)
      (set! homes
        (apply append
               (map (lambda (b)
                      (define spots (cdr (assq (entity-prop b 'plan) plan-spots)))
                      (let loop ((rs (moor-entities 'resident)) (left spots))
                        (cond ((null? rs) '())
                              ((not (on-step? (car rs) b)) (loop (cdr rs) left))
                              (else
                               (let ((spot (car left)))
                                 (cons (cons (car rs) (cons (cons (place-id (entity-place b)) (car spot)) (cdr spot)))
                                       (loop (cdr rs) (if (null? (cdr left)) spots (cdr left)))))))))
                    (moor-entities 'building))))
      (map car homes))
    (define (resident-home e) (cdr (assq e homes)))

    ;; The world file's townsfolk, residents, guards, and guild halls' staff, as rows of the table. Call it again when the file changes.
    (define townsfolk '()) ; their IDs
    (define (sync-townsfolk!)
      (set! table (let loop ((rows table))
                    (cond ((null? rows) '())
                          ((memq (car (car rows)) townsfolk) (loop (cdr rows)))
                          (else (cons (car rows) (loop (cdr rows)))))))
      (set! townsfolk
        (map (lambda (e)
               (let ((id (townsfolk-id e))
                     (guild (entity-prop e 'guild)))
                 (add-person!
                   `(,id (name . ,(entity-prop e 'name)) (species . ,(entity-prop e 'species))
                         (guild . ,(and (not (eq? guild 'none)) guild)) (rank . ,(if (eq? guild 'none) 0 (or (entity-prop e 'rank) 1)))
                         (home ,@(if (eq? (entity-kind e) 'resident)
                                     (resident-home e)
                                     (list '(cinderfell . 0) (entity-x e) (entity-y e) (degrees->radians (entity-angle e)))))
                         (services ,@(let ((s (entity-prop e 'service))) (if (eq? s 'none) '() (list s))))
                         (lessons ,@(let ((s (entity-prop e 'lesson))) (if (eq? s 'none) '() (list (cons s (min 100 (* 10 (entity-prop e 'level))))))))
                         (level . ,(entity-prop e 'level)) (disposition . 50)
                         (response . ,(entity-prop e 'response)) (carries (gold . ,(+ 4 (entity-prop e 'level))))))
                 id))
             (append (moor-entities 'townsfolk) (housed))))
      (set! townsfolk
        (append
          townsfolk
          (map (lambda (e)
                 (let ((id (string->symbol (string-append "guard-" (number->string (entity-id e))))))
                   (add-person!
                     `(,id (name . ,(entity-prop e 'name)) (species . ,(entity-prop e 'species)) (guild . #f) (rank . 0)
                           (home (cinderfell . 0) ,(entity-x e) ,(entity-y e) ,(degrees->radians (entity-angle e)))
                           (services) (lessons) (level . ,(entity-prop e 'level)) (disposition . 50)
                           (response . fight) (carries (gold . ,(+ 4 (entity-prop e 'level)))) (duty . guard)))
                   id))
               (moor-entities 'guard))
          (map (lambda (row) (add-person! row) (car row)) (staff-rows)))))
    (sync-townsfolk!)

    ;; In a running game

    (define-record-type <person>
      (%make-person id location body angle plan)
      person?
      (id person-id)
      (location person-location %location-set!)
      (body person-body)
      (angle person-angle person-face!) ; radians, as the player's
      (plan person-plan person-plan-set!)) ; how they get to where they should be, or #f; see (ashmoor game_routine)

    (define (make-person id location body angle) (%make-person id location body angle #f))

    ;; Puts someone somewhere else. Call forget-places! in (ashmoor game_state) after it.
    (define (person-go! p location x y angle)
      (%location-set! p location)
      (creature-place! (person-body p) x y)
      (person-face! p angle))

    (define (new-person id)
      (let* ((home (person-home id)) (n (person-level id))
             (race (find-race (person-species id)))
             (trait? (lambda (t) (memq t (race-traits race)))))
        (make-person id (car home)
                     ;; Stats as in creature-kinds. What they carry is taken as organs are.
                     (make-body 'person
                                (list (person-name id) (+ 20 (* 5 n)) (+ 45 (* 2 n)) (+ 8 n)
                                      (+ 2 (quotient n 3)) (+ 6 (quotient (* 2 n) 3))
                                      (if (trait? 'slow-walk) (* slow-walk-pace 1.5) 1.5)
                                      (if (trait? 'long-arms) (+ long-arms-reach 1.2) 1.2)
                                      1.3 (race-height race) 0.35 (person-field id 'carries))
                                (cadr home) (caddr home))
                     (cadddr home))))

    ;; Everyone, alive and at home.
    (define (make-people) (map new-person (people-ids)))

    (define (person-alive? p) (creature-alive? (person-body p)))
    ;; Attacked, and not yet calm. A coward flees instead of fighting.
    (define (person-hostile? p) (and (person-alive? p) (creature-aggro? (person-body p))))
    (define (person-coward? p) (eq? (person-response (person-id p)) 'flee))

    ;; Saves: (id location x y angle health hostile? emptied?), then the IDs of arrows in them.
    (define (person->row p)
      (let ((b (person-body p)))
        (append (list (person-id p) (person-location p) (creature-x b) (creature-y b) (person-angle p)
                      (creature-hp b) (person-hostile? p) (creature-harvested? b))
                (arrow-ids b))))

    ;; Whether a save must hold them. The rest follow the world file and the table.
    (define (person-changed? p)
      (not (equal? (person->row p) (person->row (new-person (person-id p))))))

    ;; Arrows stuck in a body, as saves list them.
    (define (arrow-ids b) (map (lambda (a) (cdr (assq 'id a))) (creature-arrows b)))
    (define (restore-arrows! b ids)
      (for-each (lambda (id) (let ((a (find-arrow id))) (when a (creature-lodge! b a)))) (reverse ids)))

    (define (restore-person! p row)
      (let ((b (person-body p)) (field (lambda (i) (list-ref row i))))
        (%location-set! p (field 1))
        (person-face! p (field 4))
        (restore-arrows! b (list-tail row 8))
        (if (> (field 5) 0)
            (creature-restore! b (field 2) (field 3) (field 5) (field 6) (field 7))
            (creature-restore-slain! b (field 2) (field 3) (field 7)))))))
