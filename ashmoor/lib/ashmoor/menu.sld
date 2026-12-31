;; Menu layout and mouse targets, in pixels for a w by h window. The cartridge
;; draws from these same rects, so clicks stay aligned at any size.
(define-library (ashmoor menu)
  (export offer-text-rect graft-compare-rect ui-scale-for menu-panel menu-row-rect menu-window list-window
          chargen-x chargen-width chargen-column-rect chargen-item-rect
          custom-box-rect custom-item-rect spellmake-row-rect spellmake-cells
          menu-list menu-scroll! menu-wheel! dialogue-topics-rect transcript-window transcript-segments
          journal-lines
          doll-rect doll-slot-rect drop-action item-action?
          menu-targets target-rect target-action target-label menu-target-at menu-hit scroll->key)
  (import (scheme base) (scheme cxr)
          (ashmoor character) (ashmoor weapons) (ashmoor alchemy) (ashmoor items) (ashmoor books) (ashmoor magic)
          (ashmoor dialogue) (ashmoor game))
  (begin
    (define (clamp v lo hi) (max lo (min hi v)))

    (define (ui-scale-for w h)
      (clamp (min (/ w 960.0) (/ h 540.0)) 0.75 2.0))

    ;; Rects are lists: (x y w h). Offsets below are unscaled, from (ox, oy).
    (define (rect s ox oy x y w h)
      (list (+ ox (* s x)) (+ oy (* s y)) (* s w) (* s h)))

    (define (rect-contains? r x y)
      (and (<= (car r) x) (< x (+ (car r) (caddr r)))
           (<= (cadr r) y) (< y (+ (cadr r) (cadddr r)))))

    (define (panel-size g)
      (case (game-state g)
        ((dialogue) '(820 . 420))
        ((levelup) '(440 . 420))
        ((quest-site arrest) '(700 . 330))
        ((book) '(560 . 420))
        ((journal) '(780 . 470))
        ((sheet) '(820 . 500))
        (else '(820 . 460))))

    (define (menu-panel g w h)
      (let* ((s (ui-scale-for w h)) (size (panel-size g))
             (pw (* s (car size))) (ph (* s (cdr size))))
        (list (/ (- w pw) 2) (/ (- h ph) 2) pw ph)))

    (define (in-panel g w h x y rw rh)
      (let ((p (menu-panel g w h)))
        (rect (ui-scale-for w h) (car p) (cadr p) x y rw rh)))

    (define (menu-tab g)
      (case (game-state g)
        ((graft chest) (game-graft-tab g))
        ((inventory) (game-inv-tab g))
        (else #f)))

    ;; The box of the i-th row on screen in the open menu.
    (define (menu-row-rect g w h i)
      (define (row x y pitch rw rh) (in-panel g w h x (+ y (* pitch i)) rw rh))
      (case (game-state g)
        ((dialogue) (row 494 48 26 306 22))
        ((levelup) (row 16 86 24 408 20))
        ((quest-site arrest) (row 16 184 30 668 26))
        ((enchant) (row 16 78 58 788 46))
        (else
         (case (menu-tab g)
           ((graft) (row 16 78 46 390 38))
           ((alchemy) (row 16 98 54 430 44))
           (else (row 16 70 41 (if (eq? (game-state g) 'inventory) 560 788) 36))))))

    ;; The graft being built against the equipped weapon, right of the bench's rows.
    (define (graft-compare-rect g w h) (in-panel g w h 428 74 374 324))

    ;; The paper doll, right of the inventory's rows.
    (define (doll-rect g w h) (in-panel g w h 588 66 216 352))
    (define (doll-slot-rect g w h slot)
      (define (slot-box x y bw bh) (in-panel g w h x y bw bh))
      (case slot
        ((helm) (slot-box 636 92 120 58))
        ((cuirass) (slot-box 636 158 120 66))
        ((weapon) (slot-box 592 232 102 70))
        ((shield) (slot-box 698 232 102 70))
        (else (slot-box 636 310 120 66))))

    ;; Lists longer than the screen scroll to keep the selection near the middle.
    ;; Returns (selected first end), all zero for an empty list.
    (define (list-window index n visible)
      (let* ((sel (clamp index 0 (max 0 (- n 1))))
             (start (clamp (- sel (quotient visible 2)) 0 (max 0 (- n visible)))))
        (list sel start (min n (+ start visible)))))

    ;; The open list as (index count visible), or #f when the screen has none.
    (define (menu-list g)
      (case (game-state g)
        ((dialogue)
         (list (game-dialogue-index g) (length (game-current-dialogue-topics g)) 11))
        ((journal) ; opens on the newest line
         (let ((n (length (journal-lines g)))) (list (- n 1) n 30)))
        ((sheet) (list (game-spell-index g) (length (game-spells g)) 12))
        ((chest) (list (game-sell-index g) (length (chest-rows g)) 8))
        ((graft inventory)
         (case (menu-tab g)
           ((shop) (list (game-shop-index g) (length (game-shop-stock g)) 8))
           ((sell) (list (game-sell-index g) (length (game-sell-entries g)) 8))
           ((repair) (list (game-sell-index g) (length (game-repair-entries g)) 8))
           ((weapons) (list (game-inv-index g) (length (game-weapons g)) 8))
           ((potions) (list (game-inv-index g) (+ 1 (length (game-brewed-potions g))) 8))
           ((misc) (list (game-inv-index g) (length (game-misc-stacks g)) 8))
           ((armor)
            (if (eq? (game-state g) 'graft)
                (list (game-armor-shop-index g) (length armor-catalog) 7)
                (list (game-inv-index g) (length (game-armor-entries g)) 7)))
           (else #f)))
        (else #f)))

    ;; (selected first end) of the open list: where the wheel left it, or
    ;; around the selection.
    (define (menu-window g)
      (let* ((ls (menu-list g)) (n (cadr ls)) (visible (caddr ls))
             (win (list-window (car ls) n visible))
             (top (game-list-top g)))
        (if top
            (let ((start (clamp top 0 (max 0 (- n visible)))))
              (list (car win) start (min n (+ start visible))))
            win)))

    ;; Scrolls the open list one row per wheel event; wheel up shows earlier rows.
    (define (menu-scroll! g delta)
      (let ((ls (menu-list g)))
        (when (and ls (not (= delta 0)))
          (game-set-list-top! g (clamp (+ (cadr (menu-window g)) (if (> delta 0) -1 1))
                                       0 (max 0 (- (cadr ls) (caddr ls))))))))

    ;; Turns the wheel over (x, y): a conversation scrolls apart from its topics.
    (define (menu-wheel! g w h x y delta)
      (cond ((not (and (eq? (game-state g) 'dialogue)
                       (not (rect-contains? (dialogue-topics-rect g w h) x y))))
             (menu-scroll! g delta))
            ((not (= delta 0))
             (game-set-transcript-top! g (+ (cadr (transcript-window g)) (if (> delta 0) -1 1))))))

    (define (dialogue-topics-rect g w h) (in-panel g w h 490 32 314 334))

    (define transcript-visible 21)

    ;; (count first end) of the conversation's lines, at the newest unless scrolled back.
    (define (transcript-window g)
      (let* ((n (length (game-transcript g)))
             (last (max 0 (- n transcript-visible)))
             (start (clamp (or (game-transcript-top g) last) 0 last)))
        (list n start (min n (+ start transcript-visible)))))

    ;; Runs of text on screen as (rect text kind): kind is asked, #f, or, for a
    ;; keyword this person can be asked about, the action that asks.
    (define (transcript-segments g w h)
      (define topics (game-current-dialogue-topics g))
      (define (ask topic)
        (let loop ((ts topics) (i 0))
          (cond ((null? ts) #f)
                ((eq? (topic-key (caar ts)) topic) (list 'row i 'return))
                (else (loop (cdr ts) (+ i 1))))))
      (let* ((win (transcript-window g)) (start (cadr win)) (end (caddr win)))
        (let loop ((ls (list-tail (game-transcript g) start)) (i 0))
          (if (= i (- end start))
              '()
              (append
                (map (lambda (run)
                       (let ((topic (caddr run)))
                         (list (in-panel g w h (+ 16 (* 8.7 (car run))) (+ 38 (* 16 i))
                                         (* 8.7 (string-length (cadr run))) 15)
                               (cadr run)
                               (if (eq? topic 'asked) topic (and topic (ask topic))))))
                     (car ls))
                (loop (cdr ls) (+ i 1)))))))

    ;; The journal as lines of (kind . text), oldest entry first; kind is date or text.
    (define (journal-lines g)
      (let loop ((es (game-journal g)) (acc '()))
        (if (null? es)
            acc
            (loop (cdr es)
                  (append (list (cons 'date (hours->clock (caar es))))
                          (map (lambda (line) (cons 'text line)) (word-wrap (cdar es) 44))
                          (if (null? acc) '() (cons (cons 'text "") acc)))))))

    ;; Character creation: three columns, 284 wide and 18 apart.
    (define chargen-width 888)
    (define (chargen-x w h) (/ (- w (* (ui-scale-for w h) chargen-width)) 2))
    (define (chargen-column-rect w h col)
      (rect (ui-scale-for w h) (chargen-x w h) 0 (* col 302) 66 284 316))
    (define (chargen-item-rect w h col i)
      (rect (ui-scale-for w h) (chargen-x w h) 0 (+ 8 (* col 302)) (+ 98 (* 28 i)) 268 25))

    ;; Custom class: the name and specialization above three columns of picks, on
    ;; the same columns as character creation.
    (define (custom-column section)
      (case section ((name favored) 0) ((specialization majors) 302) (else 604)))
    (define (custom-box-rect w h section)
      (define (box y bw bh)
        (rect (ui-scale-for w h) (chargen-x w h) 0 (custom-column section) y bw bh))
      (case section
        ((name) (box 56 284 50))
        ((specialization) (box 56 586 50))
        ((status) (rect (ui-scale-for w h) (chargen-x w h) 0 0 446 chargen-width 56))
        (else (box 118 284 318))))
    (define (custom-item-rect w h section i)
      (let ((b (custom-box-rect w h section)) (s (ui-scale-for w h)))
        (if (eq? section 'specialization)
            (rect s (car b) (cadr b) (+ 6 (* 190 i)) 24 184 22)
            (rect s (car b) (cadr b) 6 (+ 23 (* 16 i)) 272 15))))

    ;; Spellmaking: the name, each effect, "add effect" while there is room, and craft.
    (define (spellmake-row-rect g w h i)
      (define (row y rh) (in-panel g w h 16 y 500 rh))
      (let ((n (length (game-spellmake-effects g))))
        (cond ((= i 0) (row 36 32))
              ((<= i n) (row (+ 76 (* 58 (- i 1))) 50))
              ((and (= i (+ n 1)) (< n 4)) (row (+ 76 (* 58 n)) 28))
              (else (row 316 34)))))
    ;; Fields of an effect row as (field x width), x from the panel's edge.
    (define spellmake-cells
      '((effect 18 182) (magnitude 202 98) (duration 302 98) (range 402 112)))

    ;; A target is a rect, an action for game-click! (or (mute), which the
    ;; cartridge handles), and the label of its button, or #f for a plain row.
    (define (target r action label) (list r action label))
    (define target-rect car)
    (define target-action cadr)
    (define target-label caddr)

    (define (map-range f start end)
      (if (< start end) (cons (f start) (map-range f (+ start 1) end)) '()))

    (define (chargen-targets w h)
      (define (column col n)
        (map-range (lambda (i) (target (chargen-item-rect w h col i) (list 'chargen col i) #f)) 0 n))
      (append (column 0 (+ 1 (length classes)))
              (column 1 (length races))
              (column 2 (length birthsigns))
              (list (target (rect (ui-scale-for w h) (chargen-x w h) h 768 -32 120 24)
                            '(key return) "Begin"))))

    (define (title-targets g w h)
      (define (button y action label)
        (target (rect (ui-scale-for w h) (/ w 2) 0 -110 y 220 22) action label))
      (append
        (list (button 360 '(key return) "ENTER: Start Journey")
              (button 388 '(key tab)
                      (if (game-new-shifting? g) "TAB: Shifting Barrows" "TAB: Standard World")))
        (if (game-save-exists?)
            (list (button 416 '(key l) "L: Load Chronicle"))
            '())))

    (define (pause-targets w h)
      (define (button i action label)
        (target (rect (ui-scale-for w h) (/ w 2) (/ h 2) -110 (* 32 i) 220 26) action label))
      (list (button 0 '(key escape) "ENTER: Resume")
            (button 1 '(key o) "O: Save Chronicle")
            (button 2 '(key l) "L: Load Chronicle")
            (button 3 '(mute) "V: Mute")
            (button 4 '(key q) "Q: Title")))

    (define (tab-targets g w h pitch tabs)
      (map-range (lambda (i)
                   (let ((tab (list-ref tabs i)))
                     (target (in-panel g w h (+ 16 (* pitch i)) 32 (- pitch 8) 24)
                             (list 'tab (car tab)) (cdr tab))))
                 0 (length tabs)))

    ;; Rows from start to end; clicking one selects it, then presses keys.
    (define (row-targets g w h start end . keys)
      (map-range (lambda (i)
                   (target (menu-row-rect g w h (- i start)) (cons 'row (cons i keys)) #f))
                 start end))

    ;; Rows whose right end holds < and > buttons that cycle a part.
    (define (cycle-row-targets g w h n)
      (define s (ui-scale-for w h))
      (define (row i)
        (let* ((r (menu-row-rect g w h i))
               (right (+ (car r) (caddr r)))
               (arrow (lambda (x key label)
                        (target (rect s right (cadr r) x 6 28 26) (list 'row i key) label))))
          (list (target (list (car r) (cadr r) (- (caddr r) (* s 72)) (cadddr r)) (list 'row i) #f)
                (arrow -68 'left "<")
                (arrow -34 'right ">"))))
      (apply append (map-range row 0 n)))

    (define (confirm-target g w h label)
      (list (target (in-panel g w h 664 430 140 24) '(key return) label)))

    ;; Buttons that drop the selected item, on tabs that have one.
    (define (drop-targets g w h)
      (if (or (eq? (menu-tab g) 'alchemy) (= (cadr (menu-list g)) 0))
          '()
          (list (target (in-panel g w h 432 430 90 24) '(key x) "X: Drop")
                (target (in-panel g w h 530 430 126 24) '(key r) "R: Drop All"))))

    ;; < and > lower and raise the offer; the cartridge writes it between them.
    (define (offer-text-rect g w h) (in-panel g w h 558 (offer-y g) 72 24))
    (define (offer-y g) (if (eq? (game-state g) 'dialogue) 386 430))
    (define (offer-targets g w h)
      (if (game-offer g)
          (list (target (in-panel g w h 528 (offer-y g) 28 24) '(key left) "<")
                (target (in-panel g w h 632 (offer-y g) 28 24) '(key right) ">"))
          '()))

    ;; Selecting is a click on the row; the button acts on the selection.
    (define (list-targets g w h label)
      (let ((win (menu-window g)))
        (if (= (caddr win) 0)
            '()
            (append (row-targets g w h (cadr win) (caddr win))
                    (confirm-target g w h label)))))

    (define (custom-class-targets w h)
      (define (picks section options)
        (map-range (lambda (i) (target (custom-item-rect w h section i) (list 'custom section i) #f))
                   0 (length options)))
      (let ((b (custom-box-rect w h 'status)) (s (ui-scale-for w h)))
        (append (list (target (custom-box-rect w h 'name) '(custom name) #f))
                (picks 'specialization specializations)
                (picks 'favored attributes)
                (picks 'majors skills)
                (picks 'minors skills)
                (list (target (rect s (car b) (cadr b) 626 16 120 24) '(key escape) "Back")
                      (target (rect s (car b) (cadr b) 754 16 120 24) '(key return) "Begin")))))

    (define (spellmake-targets g w h)
      (define n (length (game-spellmake-effects g)))
      (define (cells i)
        (let ((r (spellmake-row-rect g w h i)))
          (map (lambda (c)
                 (let ((c-rect (in-panel g w h (cadr c) 0 (caddr c) 0)))
                   (target (list (car c-rect) (cadr r) (caddr c-rect) (cadddr r))
                           (list 'field i (car c)) #f)))
               spellmake-cells)))
      (define (button x bw key label)
        (target (in-panel g w h x 405 bw 24) (list 'key key) label))
      (append
        (list (target (spellmake-row-rect g w h 0) '(row 0) #f))
        (apply append (map-range cells 1 (+ n 1)))
        (map-range (lambda (i) (target (spellmake-row-rect g w h i) (list 'row i 'return) #f))
                   (+ n 1) (+ n (if (< n 4) 3 2)))
        ;; These act on the selected field.
        (if (eq? (game-spellmake-row-kind g) 'effect)
            (append
              (list (button 72 50 'left "<") (button 128 50 'right ">")
                    (button 240 130 'x "Remove Effect"))
              (if (memq (game-spellmake-field g) '(magnitude duration))
                  (list (button 16 50 'prev-spell "< 10") (button 184 50 'next-spell "10 >"))
                  '()))
            '())
        (list (button 704 100 'escape "Leave"))))

    ;; Choices are final: a row only marks one, and its button appears once marked.
    (define (quest-site-targets g w h)
      (append
        (row-targets g w h 0 (length game-site-choices))
        (list (target (in-panel g w h 424 298 110 24) '(key escape) "Leave It Be"))
        (if (game-site-picked? g)
            (list (target (in-panel g w h 544 298 140 24) '(key return)
                          (string-append "Decide: "
                                         (case (list-ref game-site-choices (game-site-index g))
                                           ((burn) "Burn") ((spare) "Spare") (else "Harvest")))))
            '())))

    (define (doll-targets g w h)
      (apply append
             (map (lambda (slot)
                    (if (game-worn-item g slot)
                        (list (target (doll-slot-rect g w h slot) (list 'doll slot) #f))
                        '()))
                  equipment-slots)))

    ;; True for actions on an inventory item, which can be double-clicked and dragged.
    (define (item-action? g action)
      (and (eq? (game-state g) 'inventory)
           (not (eq? (game-inv-tab g) 'alchemy))
           (memq (car action) '(row doll))
           #t))

    ;; What dropping an item at (x, y) does, given the action it was picked up by, or #f.
    (define (drop-action g w h action x y)
      (let ((on-doll? (rect-contains? (doll-rect g w h) x y)))
        (case (car action)
          ((row) (and on-doll? (not (eq? (game-inv-tab g) 'misc)) '(wear)))
          ((doll) (and (not on-doll?) (list 'take-off (cadr action))))
          (else #f))))

    (define (menu-targets g w h)
      (case (game-state g)
        ((title) (title-targets g w h))
        ((chargen) (chargen-targets w h))
        ((dialogue)
         (let ((win (menu-window g)))
           (append (row-targets g w h (cadr win) (caddr win) 'return)
                   (let loop ((segs (transcript-segments g w h)))
                     (cond ((null? segs) '())
                           ((pair? (caddr (car segs)))
                            (cons (target (caar segs) (caddr (car segs)) #f) (loop (cdr segs))))
                           (else (loop (cdr segs)))))
                   (offer-targets g w h)
                   (list (target (in-panel g w h 704 386 100 24) '(key escape) "Close")))))
        ((graft)
         (append (tab-targets g w h 108 (if (game-fence g)
                                            '((sell . "Sell Goods"))
                                            '((graft . "Graft Bench") (shop . "Weapon Shop")
                                              (armor . "Armor Shop") (sell . "Sell Loot") (repair . "Repair"))))
                 (case (menu-tab g)
                   ((graft) (append (cycle-row-targets g w h 4) (confirm-target g w h "Graft")))
                   ((sell) (append (list-targets g w h "Sell") (offer-targets g w h)))
                   ((repair) (list-targets g w h "Repair"))
                   (else (append (list-targets g w h "Buy") (offer-targets g w h))))))
        ((chest)
         (append (tab-targets g w h 136 '((put . "Put Away") (take . "Take Out")))
                 (list-targets g w h (if (eq? (menu-tab g) 'take) "Take" "Put Away"))
                 (if (> (cadr (menu-list g)) 0)
                     (list (target (in-panel g w h 530 430 126 24) '(key r) "R: All of Them"))
                     '())))
        ((inventory)
         (append (tab-targets g w h 90 '((armor . "Armor") (weapons . "Weapons")
                                         (potions . "Potions") (misc . "Misc") (alchemy . "Alchemy")))
                 (drop-targets g w h)
                 (if (eq? (menu-tab g) 'alchemy) '() (doll-targets g w h))
                 (case (menu-tab g)
                   ((alchemy) (append (cycle-row-targets g w h 2) (confirm-target g w h "Brew")))
                   ((potions) (list-targets g w h "Drink"))
                   ((misc)
                    (let ((win (menu-window g)))
                      (append (row-targets g w h (cadr win) (caddr win))
                              (cond ((arrow? (game-row-item g (car win))) (confirm-target g w h "Ready"))
                                    ((book? (game-row-item g (car win))) (confirm-target g w h "Read"))
                                    (else '())))))
                   ((armor) (list-targets g w h "Equip / Unequip"))
                   (else (list-targets g w h "Equip")))))
        ((enchant)
         (append (cycle-row-targets g w h 3)
                 (confirm-target g w h "Enchant")
                 (list (target (in-panel g w h 552 430 104 24) '(key escape) "Leave"))))
        ((book) (list (target (in-panel g w h 434 386 110 22) '(key escape) "Close")))
        ((levelup) (row-targets g w h 0 (length attributes) 'return))
        ((paused) (pause-targets w h))
        ((custom-class) (custom-class-targets w h))
        ((spellmake) (spellmake-targets g w h))
        ((quest-site) (quest-site-targets g w h))
        ((arrest)
         (append (row-targets g w h 0 (length arrest-choices))
                 (list (target (in-panel g w h 544 298 140 24) '(key return) "Decide"))))
        ((journal)
         (list (target (in-panel g w h 654 438 110 22) '(key escape) "Close")))
        ((sheet)
         (list (target (in-panel g w h 694 472 110 22) '(key escape) "Close")))
        ((dead)
         (list (target (rect (ui-scale-for w h) (/ w 2) (/ h 2) -120 26 240 26)
                       '(key return) "ENTER: Return to Title")))
        (else '())))

    ;; The target under the pointer, or #f.
    (define (menu-target-at g w h x y)
      (let loop ((ts (menu-targets g w h)))
        (cond ((null? ts) #f)
              ((rect-contains? (target-rect (car ts)) x y) (car ts))
              (else (loop (cdr ts))))))

    (define (menu-hit g w h x y)
      (let ((t (menu-target-at g w h x y)))
        (and t (target-action t))))

    ;; Wheel up steps back a spell and wheel down steps forward, once per event.
    (define (scroll->key delta)
      (cond ((> delta 0) 'prev-spell)
            ((< delta 0) 'next-spell)
            (else #f)))))
