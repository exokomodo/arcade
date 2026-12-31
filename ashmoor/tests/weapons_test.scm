(import (scheme base) (check) (ashmoor weapons))

(define (all? pred xs)
  (or (null? xs) (and (pred (car xs)) (all? pred (cdr xs)))))

(define (valid-sprite-char? ch)
  (or (char=? ch #\.)
      (and (assv ch weapon-palette) #t)))

(define (rows-valid? rows)
  (and (= (length rows) 24)
       (all? (lambda (row)
               (and (string? row)
                    (= (string-length row) 16)
                    (let loop ((i 0))
                      (or (= i 16)
                          (and (valid-sprite-char? (string-ref row i))
                               (loop (+ i 1)))))))
             rows)))

(define (rows-contain-char? rows ch)
  (let loop ((rs rows))
    (and (pair? rs)
         (or (let inner ((i 0))
               (and (< i (string-length (car rs)))
                    (or (char=? (string-ref (car rs) i) ch)
                        (inner (+ i 1)))))
             (loop (cdr rs))))))

(define (valid-range? r)
  (and (pair? r)
       (>= (car r) 1)
       (>= (cdr r) (car r))))

(define (valid-weapon? w)
  (and (weapon? w)
       (symbol? (weapon-id w))
       (string? (weapon-name w))
       (> (string-length (weapon-name w)) 0)
       (and (memq (weapon-skill w) weapon-skills) #t)
       (valid-range? (weapon-chop-range w))
       (valid-range? (weapon-slash-range w))
       (valid-range? (weapon-thrust-range w))
       (> (weapon-reach w) 0)
       (> (weapon-speed w) 0)
       (> (weapon-weight w) 0)
       (>= (weapon-value w) 0)
       (all? (lambda (t) (and (memq t living-traits) #t)) (weapon-traits w))
       (let ((h (find-organ-part (weapon-hilt-part w)))
             (e (find-organ-part (weapon-edge-part w)))
             (c (find-organ-part (weapon-catalyst-part w))))
         (and h (eq? (organ-part-category h) 'hilt)
              e (eq? (organ-part-category e) 'edge)
              c (eq? (organ-part-category c) 'catalyst)))))

;; Organ parts catalog
(check-equal "thirteen organ parts" 13 (length organ-parts))
(check-equal "four hilts" 4 (length (organ-parts-by-category 'hilt)))
(check-equal "four edges" 4 (length (organ-parts-by-category 'edge)))
(check-equal "five catalysts" 5 (length (organ-parts-by-category 'catalyst)))
(check-false "unknown organ part returns #f" (find-organ-part 'nonexistent-organ))

(let ((maw (find-organ-part 'gaping-maw)))
  (check-true "gaping-maw exists" (organ-part? maw))
  (check-equal "gaping-maw category" 'hilt (organ-part-category maw))
  (check-equal "gaping-maw title" "Gulp-Hilt" (organ-part-title maw))
  (check-equal "gaping-maw traits" '(leech) (organ-part-traits maw)))

;; Starting weapon and shop catalog
(check-true "starting weapon valid" (valid-weapon? starting-weapon))
(check-equal "starting weapon id" 'ash-iron-longsword (weapon-id starting-weapon))
(check-true "shop weapons non-empty" (>= (length shop-weapons) 6))
(check-true "all shop weapons valid" (all? valid-weapon? shop-weapons))
(check-true "all guild weapons valid" (all? valid-weapon? guild-weapons))
(check-true "all relics valid" (all? valid-weapon? relics))
(check-true "all relics drawn" (all? (lambda (w) (rows-valid? (weapon-sprite-rows w))) relics))
(check-true "find-weapon finds spear" (weapon? (find-weapon 'whalers-bone-spear)))
(check-false "find-weapon unknown returns #f" (find-weapon 'missing-blade))

(check-true "all five weapon skills represented in shop"
            (all? (lambda (sk)
                    (let loop ((ws shop-weapons))
                      (and (pair? ws)
                           (or (eq? (weapon-skill (car ws)) sk)
                               (loop (cdr ws))))))
                  weapon-skills))

(let ((spear (find-weapon 'whalers-bone-spear))
      (mace (find-weapon 'iron-claw-mace)))
  (check-true "spear thrusts harder than chops"
              (> (cdr (weapon-range spear 'thrust)) (cdr (weapon-range spear 'chop))))
  (check-true "mace chops harder than thrusts"
              (> (cdr (weapon-range mace 'chop)) (cdr (weapon-range mace 'thrust))))
  (check-true "spear outranges mace" (> (weapon-reach spear) (weapon-reach mace))))

;; Grafting weapons
(let ((maw-blade (graft-weapon 'longsword 'gaping-maw 'serrated-mandible 'none)))
  (check-true "maw blade valid" (valid-weapon? maw-blade))
  (check-equal "maw blade name" "Gulp-Hilt Mandible Blade" (weapon-name maw-blade))
  (check-equal "maw blade skill" 'blade (weapon-skill maw-blade))
  (check-equal "maw blade traits" '(leech bleed) (weapon-traits maw-blade))
  (check-true "maw blade leeches" (weapon-has-trait? maw-blade 'leech))
  (check-true "maw blade bleeds" (weapon-has-trait? maw-blade 'bleed))
  (check-false "maw blade has no whisper" (weapon-has-trait? maw-blade 'whisper))
  ;; (4 . 11) + (2 . 4) + (1 . 3) = (7 . 18)
  (check-equal "maw blade chop range" '(7 . 18) (weapon-chop-range maw-blade))
  ;; (3 . 9) + (1 . 2) + (3 . 6) = (7 . 17)
  (check-equal "maw blade slash range" '(7 . 17) (weapon-slash-range maw-blade))
  ;; (2 . 7) + (1 . 3) + (1 . 2) = (4 . 12)
  (check-equal "maw blade thrust range" '(4 . 12) (weapon-thrust-range maw-blade))
  ;; 30 + 55 + 60 + 0 + 25 synergy = 170
  (check-equal "maw blade value with synergy" 170 (weapon-value maw-blade))
  ;; Re-grafting the same parts onto the weapon record must be idempotent.
  (let ((regrafted (graft-weapon maw-blade 'gaping-maw 'serrated-mandible 'none)))
    (check-equal "re-graft keeps name" (weapon-name maw-blade) (weapon-name regrafted))
    (check-equal "re-graft keeps chop range" (weapon-chop-range maw-blade) (weapon-chop-range regrafted))
    (check-equal "re-graft keeps slash range" (weapon-slash-range maw-blade) (weapon-slash-range regrafted))
    (check-equal "re-graft keeps thrust range" (weapon-thrust-range maw-blade) (weapon-thrust-range regrafted))
    (check-equal "re-graft keeps value" (weapon-value maw-blade) (weapon-value regrafted))))

;; Three-part graft with trait deduplication (rib-knuckle bleed + rib-spine bleed + hollow-bell siphon/whisper)
(let ((bell-spear (graft-weapon 'spear 'rib-knuckle 'rib-spine 'hollow-bell)))
  (check-true "bell spear valid" (valid-weapon? bell-spear))
  (check-equal "bell spear name" "Bell-Crowned Rib-Knuckle Rib-Spine Spear" (weapon-name bell-spear))
  (check-equal "deduped traits" '(bleed siphon whisper) (weapon-traits bell-spear)))

;; Accepts <organ-part> records and #f defaults, plus all base kinds
(let ((from-records (graft-weapon 'dirk
                                  (find-organ-part 'coiled-tendril)
                                  (find-organ-part 'chitin-shard)
                                  (find-organ-part 'vitreous-eye)))
      (defaults (graft-weapon 'longsword #f #f #f)))
  (check-true "record-grafted dirk valid" (valid-weapon? from-records))
  (check-equal "record-grafted dirk skill" 'short-blade (weapon-skill from-records))
  (check-equal "record-grafted dirk traits" '(siphon caustic true-sight) (weapon-traits from-records))
  (check-equal "default hilt" 'brass-shrine (weapon-hilt-part defaults))
  (check-equal "default edge" 'ash-iron (weapon-edge-part defaults))
  (check-equal "default catalyst" 'none (weapon-catalyst-part defaults))
  (check-equal "default name" "Ash-Iron Blade" (weapon-name defaults))
  (check-equal "default traits empty" '() (weapon-traits defaults)))

(check-true "all base chassis graft cleanly"
            (all? (lambda (base)
                    (valid-weapon? (graft-weapon base 'gaping-maw 'chitin-shard 'ichor-sac)))
                  '(longsword dirk mace staff spear bow)))

;; Modular 16x24 ASCII pixel-art composer
(check-true "all shop weapon sprites valid"
            (all? (lambda (w) (rows-valid? (weapon-sprite-rows w))) shop-weapons))

;; Check every hilt x edge x catalyst combination on longsword
(check-true "all 80 hilt x edge x catalyst combos valid"
            (let ((hilts (organ-parts-by-category 'hilt))
                  (edges (organ-parts-by-category 'edge))
                  (cats (organ-parts-by-category 'catalyst)))
              (all? (lambda (h)
                      (all? (lambda (e)
                              (all? (lambda (c)
                                      (rows-valid? (weapon-sprite-rows (graft-weapon 'longsword h e c))))
                                    cats))
                            edges))
                    hilts)))

;; Maw hilt sprite shows crimson mouth, white teeth, wet pink inner mouth, and black gullet
(let* ((maw-blade (graft-weapon 'longsword 'gaping-maw 'serrated-mandible 'none))
       (rows (weapon-sprite-rows maw-blade))
       (hilt-section (list (list-ref rows 14) (list-ref rows 15) (list-ref rows 16)
                           (list-ref rows 17) (list-ref rows 18) (list-ref rows 19))))
  (check-true "maw hilt has crimson flesh" (rows-contain-char? hilt-section #\R))
  (check-true "maw hilt has ivory teeth" (rows-contain-char? hilt-section #\w))
  (check-true "maw hilt has wet pink gums" (rows-contain-char? hilt-section #\p))
  (check-true "maw hilt has dark gullet" (rows-contain-char? hilt-section #\k)))

;; Distinctness when changing hilt, edge, catalyst, or skill
(let ((base (weapon-sprite-rows (graft-weapon 'longsword 'brass-shrine 'ash-iron 'none)))
      (diff-hilt (weapon-sprite-rows (graft-weapon 'longsword 'gaping-maw 'ash-iron 'none)))
      (diff-edge (weapon-sprite-rows (graft-weapon 'longsword 'brass-shrine 'chitin-shard 'none)))
      (diff-cat (weapon-sprite-rows (graft-weapon 'longsword 'brass-shrine 'ash-iron 'vitreous-eye)))
      (diff-skill (weapon-sprite-rows (graft-weapon 'spear 'brass-shrine 'ash-iron 'none)))
      (diff-mandible (weapon-sprite-rows (graft-weapon 'longsword 'brass-shrine 'serrated-mandible 'none)))
      (diff-spine (weapon-sprite-rows (graft-weapon 'longsword 'brass-shrine 'rib-spine 'none))))
  (check-false "changing hilt changes sprite" (equal? base diff-hilt))
  (check-false "changing edge changes sprite" (equal? base diff-edge))
  (check-false "changing catalyst changes sprite" (equal? base diff-cat))
  (check-false "changing skill changes sprite" (equal? base diff-skill))
  (check-false "mandible differs from ash-iron" (equal? base diff-mandible))
  (check-false "rib-spine differs from mandible" (equal? diff-mandible diff-spine)))

;; Two-frame living animation
(define (section rows from to)
  (let loop ((i from) (acc '()))
    (if (= i to) (reverse acc) (loop (+ i 1) (cons (list-ref rows i) acc)))))

(check-true "every part combo is valid in both frames, and frame 0 matches the 1-arg call"
            (all? (lambda (h)
                    (all? (lambda (c)
                            (let ((w (graft-weapon 'longsword h 'ash-iron c)))
                              (and (rows-valid? (weapon-sprite-rows w 1))
                                   (rows-valid? (weapon-sprite-rows w 0 1))
                                   (equal? (weapon-sprite-rows w) (weapon-sprite-rows w 0)))))
                          (organ-parts-by-category 'catalyst)))
                  (organ-parts-by-category 'hilt)))

(let* ((maw (graft-weapon 'longsword 'gaping-maw 'serrated-mandible 'none))
       (open (weapon-sprite-rows maw))
       (shut (weapon-sprite-rows maw 1)))
  (check-false "maw clamps shut" (equal? (section open 14 20) (section shut 14 20)))
  (check-equal "the blade holds still" (section open 0 14) (section shut 0 14))
  (check-false "no gullet shows when shut" (rows-contain-char? (section shut 14 20) #\p))
  (check-true "teeth show when shut" (rows-contain-char? (section shut 14 20) #\w)))

(for-each
  (lambda (cat)
    (let ((w (graft-weapon 'longsword 'gaping-maw 'ash-iron cat)))
      (check-false (string-append (symbol->string cat) " animates")
                   (equal? (section (weapon-sprite-rows w 0) 20 24)
                           (section (weapon-sprite-rows w 1) 20 24)))
      (check-equal "the catalyst frame leaves the hilt alone"
                   (section (weapon-sprite-rows w 0) 0 20)
                   (section (weapon-sprite-rows w 0 1) 0 20))
      (check-equal "the catalyst frame defaults to the hilt frame"
                   (weapon-sprite-rows w 1) (weapon-sprite-rows w 1 1))))
  '(vitreous-eye ichor-sac hollow-bell))

(check-equal "mundane weapons do not animate"
             (weapon-sprite-rows starting-weapon) (weapon-sprite-rows starting-weapon 1))

(check-done)
