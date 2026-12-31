;; What species traits do to a body, for (ashmoor game). The same rules serve the player's
;; character and the people they meet; creatures have no traits. Damage is in resist-damage.
(define-library (ashmoor game_body)
  (export body-owner species-traits traits-of trait? daytime? breath-mult pace-mult blow-mult dazzle
          slick-chance absorb-chance quill-damage ember-damage knit-rate
          arm-reach game-notice-range game-hearing)
  (import (scheme base) (ashmoor character) (ashmoor creature) (ashmoor people) (ashmoor game_state))
  (begin
    (define slick-chance 20)  ; percent of blows that slide off slick-skin
    (define absorb-chance 25) ; percent of spells that spell-absorption drinks
    (define quill-damage 2)   ; to whoever lands a blow on quills
    (define ember-damage 3)   ; of fire, added to a blow from hot-hands
    (define knit-rate 0.5)    ; health a second, with slow-regen

    ;; Whose body this is, or #f for a creature.
    (define (body-owner g cr)
      (and (eq? (creature-kind cr) 'person)
           (let owner-in ((ps (people-near g (creature-x cr) (creature-y cr) 0)) (rest (game-everyone g)))
             (cond ((pair? ps)
                    (if (eq? (person-body (car ps)) cr) (car ps) (owner-in (cdr ps) rest)))
                   ((pair? rest) (owner-in rest '())) ; someone in another place
                   (else #f)))))

    (define (species-traits id) (race-traits (find-race (person-species id))))

    ;; who is a character or a creature.
    (define (traits-of g who)
      (cond ((character? who) (character-traits who))
            ((body-owner g who) => (lambda (p) (species-traits (person-id p))))
            (else '())))
    (define (trait? g who trait) (and (memq trait (traits-of g who)) #t))

    ;; From 6:00 to 18:00.
    (define (daytime? g) (<= 6 (floor-remainder (floor (game-hours g)) 24) 17))
    (define (in-sunlight? g) (and (not (in-dungeon? g)) (daytime? g)))

    ;; How fast fatigue comes back here and now, as a multiple.
    (define (breath-mult g traits)
      (cond ((and (in-dungeon? g) (memq 'stale-breath traits)) 0.75)
            ((and (not (in-dungeon? g)) (memq 'ash-lungs traits)) 1.25)
            ((and (in-sunlight? g) (memq 'dry-gills traits)) 0.7)
            (else 1)))

    ;; Cold blood is slow after dark.
    (define (pace-mult g who)
      (if (and (not (daytime? g)) (trait? g who 'cold-blood)) 0.8 1))

    ;; How far a blow shoves someone, and how much it winds them, as a multiple.
    (define (blow-mult g who) (if (trait? g who 'hollow-bones) 1.5 1))

    ;; What sunlight takes off someone's chance to hit, in percent.
    (define (dazzle g who)
      (if (and (in-sunlight? g) (trait? g who 'day-blind)) 15 0))

    ;; What someone's arms add to a weapon's reach, in tiles.
    (define (arm-reach g who) (if (trait? g who 'long-arms) long-arms-reach 0))

    ;; How far off, in tiles, a person can make out the player here and now. An angry one
    ;; gives up on a player farther away.
    (define (game-notice-range g id)
      (let ((traits (species-traits id)))
        (max (cond ((in-sunlight? g) (if (memq 'day-blind traits) 7 14))
                   ((memq 'dark-sight traits) 14)
                   (else 5))
             (if (memq 'keen-ears traits) 9 0))))

    ;; How far off, in tiles, the player hears creatures through walls; 0 for most.
    (define (game-hearing g) (if (trait? g (game-character g) 'keen-ears) 9 0))))
