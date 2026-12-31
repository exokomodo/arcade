;; Pixel art for loose things and the furniture they lie on. Rows of palette characters
;; as in main.scm, where '.' is clear; each pixel is item-pixel tiles wide.
(define-library (ashmoor item_art)
  (export item-art furnishing-art item-pixel)
  (import (scheme base) (ashmoor books) (ashmoor weapons) (ashmoor alchemy) (ashmoor items))
  (begin
    (define item-pixel 0.025)

    (define clutter-art
      '((plate "..mmmmmm.." "mwwwwwwwwm" ".MmmmmmmM.")
        (cup "bbbbb.." "bBBBbbb" "bbbbb.b" "bbbbbb." ".bbb..." ".BBB...")
        (candle "..o.." "..O.." "..k.." ".www." ".wgw." ".wwg." "YyyyY")
        (bottle "..hh.." "..CC.." "..cC.." ".cCCc." "cCwCCc" "cCwCCc" "cCCCCc" ".cccc.")
        (hammer "mmmm.........." "mMMmbbbbbbbbbb" "mMMmBBBBBBBBBB" "MMMM..........")
        (tongs "MMMMMM........" "m....MMM...MMM" ".......MMMM..." "m....MMM...MMM" "MMMMMM........")
        (soul-jar "..hhhh.." "..bBBb.." ".mCCCCm." "mC....Cm" "mC....Cm" "mC....Cm" "mCC..CCm" ".mmmmmm.")
        (filled-jar "..hhhh.." "..bBBb.." ".mCCCCm." "mCc.G.Cm" "mC.GGcCm" "mCcGwGCm" "mCCGGCCm" ".mmmmmm.")))

    ;; Lying shut. 1 and 2 are its cover, which tells the ones that teach from the rest.
    (define book '("..11111111." ".1111Y1111w" "11111111ww2" "222222222w2" "wwwwwwwww2." "222222222.."))

    (define organ-art
      '((gaping-maw "..RRRRRR.." ".RrrrrrrR." "RrwrwrwrrR" "Rrkkkkkkr." "RrkkkkkkrR" "RrrwrwrwrR" ".RRRRRRRR.")
        (coiled-tendril "...VVVV..." "..VpvvpV.." ".Vv....vV." ".Vp.VV.pV." ".vV..vVVv." "..VVVV..VV" "....vvvvv.")
        (rib-knuckle "w..w..w..w" "ww.ww.ww.w" ".wwwwwwww." "..gwwwwg.." "...gggg...")
        (serrated-mandible "....BBBB...." "..BBbbbbBB.." ".BbbkwkwkbB." "Bbbw......bB" "bbk........b" "bw..........")
        (rib-spine "............w." "..w..w..w.www." "wwwwwwwwwwwwg." ".gggggggggg...")
        (chitin-shard "....M....." "...MkM...." "..MkVkM..." ".MkkVkkM.." "MkkkaVkkM." "kkkkkkkkkk")
        (vitreous-eye "..wwww.." ".wwCCww." "wwCaaCww" "wwCkkCww" "wwCaaCwg" ".wwCCwg." "..RggR..")
        (ichor-sac "...hh..." "..cGGc.." ".cGGGGc." "cGGwGGGc" "cGwGGGGc" "cGGGGGGc" ".cccccc.")
        (whispering-tendril "v..V..v...v" ".v.V.v..V.." "..vVv.vV..." ".VVpVVVpVV." "vVVVVVVVVVv")
        (hollow-bell "....Y...." "...YyY..." "..YyyyY.." "..YyOyY.." ".YyyyyyY." "YYYYYYYYY" "...kYk...")
        (pale-chitin "...wwww..." ".wwCwwCww." "wwCwwwwCww" "wCwwggwwCw" "ggg....ggg")
        (ember-heather "..e...o..e." ".eoe.eoe.o." "..L..oLe.e." "e..L..L.L.." "oe.L.L.L..." ".L..LLL...." "..LLLL.....")
        (grave-moss "....ll...l.." ".l.lLLl.lLl." "lLlLLLLlLLLl" "LLLLLLLLLLLL" ".BLLBLLLLB..")
        (ash-cap "...ggg..." ".ggwggmg." "gwggmgggm" "MMMwwMMMM" "...ww...." "...ww.gg." "..wwwgmmg" "..www.ww.")
        (bog-lantern "....y..." "...yOy.." "..yOOOy." "..yOOOy." "...yOy.." "....L..." ".l..L.l." ".LL.L.L." "..LLLLL.")
        (iron-thistle "...V.V..." "..VpVpV.." "..mVVVm.." "..mMMMm.." ".m.MMM.m." "....L...." "m.L.L.L.m" ".mLLLLLm." "....L....")))

    ;; 1, 2, and 3 are the light, middle, and dark of the armor's material.
    (define armor-art
      '((helm "...1111..." "..122221.." ".12222223." ".12222223." ".1kkkkkk3." ".12232223." ".122..223." "..22..23..")
        (cuirass "11..........13" "1221......1223" "12222111122223" ".322222222223." "..1222332223.."
                 "..1222332223.." "..1222222223.." "..1223333223.." "..1222222223.." "...33333333...")
        (greaves "..11111111.." "..12222223.." "..12233223.." "..122..223.." "..122..223.." "..112..123.."
                 "..122..223.." "..122..223.." ".1222..2223.")
        (shield "..11111111.." ".1222222223." "122223322223" "122233332223" "122333333223" "122233332223"
                "122223322223" ".1222222223." "..12222223.." "...322223..." "....3333....")))

    (define armor-colors
      '((light #\b #\h #\B) (medium #\g #\m #\M) (heavy #\m #\M #\k) (chitin #\w #\C #\g)))

    (define flask
      '("...hh..." "...CC..." "...CC..." "..1CC1.." ".112211." "12w22221" "12w22221" "12222221" ".111111."))

    ;; Leaning in the ground, fletching up. 1 and 2 are its fletching, 3 its shaft.
    (define planted-arrow
      '("1.1....." "121....." "1211...." ".121...." "..33...." "...3...." "...33..." "....3..."
        "....33.." ".....3.." ".....33." "......3."))

    (define arrow-colors
      '((bone-arrow #\w #\g #\w) (iron-arrow #\m #\w #\b) (fang-arrow #\R #\r #\b)
        (bile-arrow #\G #\c #\b) (black-glass-arrow #\V #\k #\M)))

    (define keepsake
      '("..Y..Y.." ".Y....Y." "..Y..Y.." "..yyyy.." ".yRRRRy." ".yRrrRy." "..yyyy.."))

    (define table
      '("bbbbbbbbbbbbbbbbbbbbbbbbbb" "BBBBBBBBBBBBBBBBBBBBBBBBBB" ".hbbbbbbbbbbbbbbbbbbbbbbh."
        ".bB....................bB." ".bB....................bB." ".bB....................bB."
        ".bB....................bB." ".bB....................bB." ".bB....................bB."
        ".bBBBBBBBBBBBBBBBBBBBBBbB." ".bB....................bB." ".bB....................bB."
        ".bB....................bB." ".hh....................hh."))

    ;; Its boards are level with furnishing-heights.
    (define shelf
      (let ((open "bBkkkkkkkkkkkkkkkkkkkkkkkkBb")
            (board "bbbbbbbbbbbbbbbbbbbbbbbbbbbb")
            (edge "BBBBBBBBBBBBBBBBBBBBBBBBBBBB"))
        (append (list board edge) (make-list 6 open) (list board edge) (make-list 8 open)
                (list board edge) (make-list 4 open) (list board edge))))

    ;; A standing slab with words cut in it.
    (define inscription
      '("....mmmmmmmm...." "..mmggggggggmm.." ".mggggggggggggM." ".mggggggggggggM." "mgkkgkgkkkgkkggM" "mggggggggggggggM"
        "mgkgkkkgkkgkkkgM" "mggggggggggggggM" "mgkkkgkgkkkgkggM" "mggggggggggggggM" "mggkkgkkgkkkgggM" "mggggggggggggggM"
        "mggggggggggggggM" "mgggggggggmggggM" "mggggmggggggggMM" "mgggggggggggggMM" ".mgggLgggggggLM." "lLmgLLLgggLgLLLl"))

    (define campfire
      '("......e......." ".....eo..e...." "....eoe..e...." "....eOoeoe...." "...eoOOoOe...." "...eOOOOoe...." "..eoOyyOOoe..."
        ".hhBoyyyoBhh.." "hBBhhBBhhBBhhh" ".gkkhBhhBhkkg." "gmgkgmgkgmgkmg"))

    (define signpost
      (let ((post "............bB............"))
        (append (list post
                      ".bbbbbbbbbbbbbbbbbbbbbbb.." ".bBkBkkBkBBkkBkkBkBkBBBbb." ".bBBBBBBBBBBBBBBBBBBBBBBbb"
                      ".bBkkBkBkkBkBBkkBkkBBBBbb." ".bbbbbbbbbbbbbbbbbbbbbbb.." post
                      "..bbbbbbbbbbbbbbbbbbbbbbb." ".bbBBBkBkkBkBkkBBkBkkBkBb." "bbBBBBBBBBBBBBBBBBBBBBBBb."
                      ".bbBBkkBkBkkBBkBkkBkBkkBb." "..bbbbbbbbbbbbbbbbbbbbbbb.")
                (make-list 17 post)
                (list "..........hhbBhh.........."))))

    (define bed
      '("bb................................bb" "bB................................bB"
        "bBwwwww...........................bB" "bBwwwwww..........................bB"
        "bBgwwwwwRRRRRRRRRRRRRRRRRRRRRRRRRRbB" "bBRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRRbB"
        "bBRRRrRRRRRRRrRRRRRRRrRRRRRRRrRRRRbB" "bBrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrbB"
        "bBbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbB" "bBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBbB"
        "bB................................bB" "bB................................bB"
        "hh................................hh"))

    ;; Where a member of a guild keeps their own things.
    (define locker
      (let ((side "bBBBBBBBBBBBBBBBBBBb") (panel "bBhhhhhhhhhhhhhhhhBb"))
        (append (list "bbbbbbbbbbbbbbbbbbbb" side panel) (make-list 4 "bBhBBBBBBBBBBBBBBhBb")
                (list "bBhBBBBBBBYYBBBBBhBb" "bBhBBBBBBBYYBBBBBhBb") (make-list 4 "bBhBBBBBBBBBBBBBBhBb")
                (list panel side "bbbbbbbbbbbbbbbbbbbb" "hh................hh"))))

    (define (furnishing-art kind)
      (case kind ((locker) locker) ((table) table) ((bed) bed) ((signpost) signpost) ((inscription) inscription) ((campfire) campfire) (else shelf)))

    (define (recolor rows changes)
      (map (lambda (row)
             (string-map (lambda (ch) (let ((c (assv ch changes))) (if c (cdr c) ch))) row))
           rows))

    (define (potion-colors p)
      (case (and (pair? (potion-effects p)) (caar (potion-effects p)))
        ((restore-health cure-blight) '(#\r . #\R))
        ((restore-magicka fortify-willpower) '(#\V . #\a))
        ((restore-fatigue fortify-endurance) '(#\Y . #\y))
        (else '(#\c . #\G))))

    ;; A weapon's sprite stands on end, tip up; laid down, its tip is to the right.
    (define (lay-down rows)
      (let ((standing (reverse rows)))
        (let loop ((x (- (string-length (car rows)) 1)) (acc '()))
          (if (< x 0)
              acc
              (let ((row (list->string (map (lambda (r) (string-ref r x)) standing))))
                (loop (- x 1) (if (blank? row) acc (cons row acc))))))))

    (define (blank? row)
      (let loop ((cs (string->list row)))
        (or (null? cs) (and (char=? (car cs) #\.) (loop (cdr cs))))))

    ;; Rows for a thing of (ashmoor items) other than 'mending or a key. A weapon's
    ;; are in weapon-palette.
    (define (item-art thing)
      (case (thing-kind thing)
        ((weapon) (lay-down (weapon-sprite-rows thing)))
        ((armor)
         (recolor (cdr (assq (armor-slot thing) armor-art))
                  (map cons '(#\1 #\2 #\3) (cdr (assq (armor-class thing) armor-colors)))))
        ((brew)
         (let ((colors (potion-colors thing)))
           (recolor flask (list (cons #\1 (car colors)) (cons #\2 (cdr colors))))))
        ((organ) (cdr (or (assq thing organ-art) (car organ-art))))
        (else
         (let* ((id (cdr (assq 'id thing))) (art (assq id clutter-art)))
           (cond ((arrow? thing)
                  (recolor planted-arrow (map cons '(#\1 #\2 #\3) (cdr (assq id arrow-colors)))))
                 (art (cdr art))
                 ((book? thing) (recolor book (if (book-skill thing) '((#\1 . #\R) (#\2 . #\r)) '((#\1 . #\b) (#\2 . #\B)))))
                 (else keepsake))))))))
