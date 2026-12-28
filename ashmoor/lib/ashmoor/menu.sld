;; Menu layout and mouse targets, in pixels for a w by h window. The cartridge
;; draws from these same rects, so clicks stay aligned at any size.
(define-library (ashmoor menu)
  (export ui-scale-for menu-panel menu-row-rect menu-window list-window
          chargen-x chargen-width chargen-column-rect chargen-item-rect
          menu-list menu-scroll! journal-lines
          menu-targets target-rect target-action target-label menu-target-at menu-hit scroll->key)
  (import (scheme base) (scheme cxr)
          (ashmoor character) (ashmoor weapons) (ashmoor alchemy) (ashmoor magic)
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
        ((graft) (game-graft-tab g))
        ((inventory) (game-inv-tab g))
        (else #f)))

    ;; The box of the i-th row on screen in the open menu.
    (define (menu-row-rect g w h i)
      (define (row x y pitch rw rh) (in-panel g w h x (+ y (* pitch i)) rw rh))
      (case (game-state g)
        ((dialogue) (row 494 48 26 306 22))
        ((levelup) (row 16 86 24 408 20))
        (else
         (case (menu-tab g)
           ((graft) (row 16 78 46 390 38))
           ((alchemy) (row 16 98 54 430 44))
           (else (row 16 (if (and (eq? (game-state g) 'inventory) (eq? (menu-tab g) 'armor)) 102 70)
                      41 788 36))))))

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
        ((graft inventory)
         (case (menu-tab g)
           ((shop) (list (game-shop-index g) (length shop-weapons) 8))
           ((sell) (list (game-sell-index g) (length (game-sell-entries g)) 8))
           ((weapons) (list (game-inv-index g) (length (game-weapons g)) 8))
           ((potions) (list (game-inv-index g) (+ 1 (length (game-brewed-potions g))) 8))
           ((armor)
            (if (eq? (game-state g) 'graft)
                (list (game-armor-shop-index g) (length armor-catalog) 7)
                (list (game-inv-index g) (length (game-armor-entries g)) 6)))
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
      (rect (ui-scale-for w h) (chargen-x w h) 0 (+ 8 (* col 302)) (+ 102 (* 39 i)) 268 34))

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

    (define (title-targets w h)
      (define (button y action label)
        (target (rect (ui-scale-for w h) (/ w 2) 0 -110 y 220 22) action label))
      (cons (button 360 '(key return) "ENTER: Start Journey")
            (if (game-save-exists?)
                (list (button 388 '(key l) "L: Load Chronicle"))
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

    ;; Selecting is a click on the row; the button acts on the selection.
    (define (list-targets g w h label)
      (let ((win (menu-window g)))
        (if (= (caddr win) 0)
            '()
            (append (row-targets g w h (cadr win) (caddr win))
                    (confirm-target g w h label)))))

    (define (menu-targets g w h)
      (case (game-state g)
        ((title) (title-targets w h))
        ((chargen) (chargen-targets w h))
        ((dialogue)
         (let ((win (menu-window g)))
           (append (row-targets g w h (cadr win) (caddr win) 'return)
                   (list (target (in-panel g w h 704 386 100 24) '(key escape) "Close")))))
        ((graft)
         (append (tab-targets g w h 136 '((graft . "Graft Bench") (shop . "Weapon Shop")
                                          (armor . "Armor Shop") (sell . "Sell Loot")))
                 (case (menu-tab g)
                   ((graft) (append (cycle-row-targets g w h 4) (confirm-target g w h "Graft")))
                   ((sell) (list-targets g w h "Sell"))
                   (else (list-targets g w h "Buy")))))
        ((inventory)
         (append (tab-targets g w h 112 '((armor . "Armor") (weapons . "Weapons")
                                          (potions . "Potions") (alchemy . "Alchemy")))
                 (case (menu-tab g)
                   ((alchemy) (append (cycle-row-targets g w h 2) (confirm-target g w h "Brew")))
                   ((potions) (list-targets g w h "Drink"))
                   ((armor) (list-targets g w h "Equip / Unequip"))
                   (else (list-targets g w h "Equip")))))
        ((levelup) (row-targets g w h 0 (length attributes) 'return))
        ((paused) (pause-targets w h))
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
