;; Ashmoor cartridge: input, the first-person view, and menus.
;; Game rules live in lib/ashmoor/.
(import (scheme base) (scheme cxr) (scheme file) (scheme inexact) (scheme process-context)
        (ashmoor world) (ashmoor raycast) (ashmoor lighting) (ashmoor character) (ashmoor combat)
        (ashmoor creature) (ashmoor creature_art) (ashmoor people) (ashmoor gear) (ashmoor books) (ashmoor items) (ashmoor item_art) (ashmoor dialogue) (ashmoor weapons) (ashmoor magic)
        (ashmoor alchemy) (ashmoor factions) (ashmoor dungeon_interact)
        (ashmoor save) (ashmoor audio) (ashmoor game) (ashmoor menu) (ashmoor moor_editor) (ashmoor map_editor) (ashmoor game_map) (ashmoor place) (ashmoor editor)
        (only (ashmoor moor) moor-problems)
        (only (komodo world) world-save world-width world-height world-layer world-entities world-revision world-entity
              entity-id entity-kind entity-x entity-y entity-z entity-angle entity-prop entity-with entity-with-prop))

(define game (make-game))
(define audio-mixer (make-audio-mixer))
(define crypt-drone (make-drone-scheduler 4.5))

(define (play-audio-cue! cue)
  (for-each
    (lambda (n)
      (km/play-tone (symbol->string (note-wave n))
                    (note-freq n)
                    (note-duration n)
                    (note-volume n)))
    (mixer-cue-notes audio-mixer cue)))

(define pi (* 4 (atan 1)))
(define screen-w 960)
(define screen-h 540)
(define base-horizon (/ screen-h 2))
(define look-pitch 0) ; pixels the horizon is shifted by mouse look
(define horizon base-horizon)
(define plane-len 0.75)
(define focal (/ (/ screen-w 2) plane-len))
(define col-w 4)
(define columns (quotient screen-w col-w))

;; For each column of the last walls drawn, what covers things behind it, nearest first:
;; (distance . y), where anything farther is hidden from y down.
(define covers (make-vector columns '()))

(define (clamp v lo hi) (max lo (min hi v)))
(define (lerp a b t) (+ a (* (- b a) t)))
(define (int v) (exact (floor v)))

(define (ui-scale) (ui-scale-for screen-w screen-h))

(define (wrap-angle a)
  (- a (* 2 pi (floor (/ (+ a pi) (* 2 pi))))))

(define (sync-viewport!)
  (let ((w (exact (round (km/width))))
        (h (exact (round (km/height)))))
    (when (and (> w 0) (> h 0) (or (not (= w screen-w)) (not (= h screen-h))))
      (set! screen-w w)
      (set! screen-h h)
      (set! base-horizon (/ screen-h 2))
      (set! col-w (max 2 (exact (round (* 4 (/ screen-w 960.0))))))
      (set! columns (max 1 (quotient (+ screen-w (- col-w 1)) col-w)))
      (set! focal (* (/ screen-h 540.0) 640.0))
      (set! plane-len (/ (/ screen-w 2.0) focal))
      (set! covers (make-vector columns '()))
      (let ((max-pitch (int (* 0.34 screen-h))))
        (set! look-pitch (clamp look-pitch (- max-pitch) max-pitch)))
      (set! horizon (+ base-horizon look-pitch))
      (for-each (lambda (f)
                  (when (> (vector-ref f 0) screen-w)
                    (vector-set! f 0 (modulo (int (vector-ref f 0)) screen-w)))
                  (when (> (vector-ref f 1) screen-h)
                    (vector-set! f 1 (modulo (int (vector-ref f 1)) screen-h))))
                ash))))

;; Input

;; Note: 'b' (98) and mouse button 2 handle hold-to-block in explore mode;
;; 'space' (32) held charges a leap in explore mode, tapped it jumps, and in menus it confirms.
;; 'z' (122) sneaks or stands; 'm' (109) toggles automap; 't' (116) readies the next arrow; 'v' (118) toggles audio mute; 'o' saves; 'l' loads.
;; '-' (45) and '=' (61) zoom the open automap.
(define key-codes
  (append
    '((13 . return) (27 . escape) (8 . backspace) (32 . space) (9 . tab)
      (128 . left) (129 . right) (130 . up) (131 . down)
      (91 . prev-spell) (93 . next-spell) (118 . toggle-mute)
      (45 . zoom-out) (61 . zoom-in))
    (map (lambda (c) (cons (char->integer c) (string->symbol (string c))))
         (string->list "wasdefhqrjcmxioltz"))
    (map (lambda (c) (cons (char->integer c) c)) (string->list "0123456789"))))

;; While a class or spell name has focus, letters type instead of acting as hotkeys.
(define name-key-codes
  (append
    '((13 . return) (27 . escape) (8 . backspace) (9 . tab)
      (128 . left) (129 . right) (130 . up) (131 . down))
    (map (lambda (c) (cons (char->integer c) c))
         (string->list "abcdefghijklmnopqrstuvwxyz0123456789 -'"))))

(define (any-down? . codes)
  (and (pair? codes)
       (or (km/key-down? (car codes)) (apply any-down? (cdr codes)))))

;; The later direction wins when both are held.
(define (axis negative? positive?)
  (cond (positive? 1) (negative? -1) (else 0)))

(define mouse-yaw-sensitivity 0.0025) ; radians per pixel
(define mouse-pitch-sensitivity 1.0)  ; horizon pixels per pixel
(define recapture? #f) ; a menu took the mouse from look; give it back when it closes

(define double-click-time 0.4) ; seconds
(define click-slop 6)          ; pixels a click may wander, before ui scaling
(define last-click #f)         ; (x y time) of a click that selected an item
(define drag #f)               ; (action x y item) while the button holds an item

(define (near? x y x2 y2)
  (let ((slop (* click-slop (ui-scale))))
    (and (<= (abs (- x x2)) slop) (<= (abs (- y y2)) slop))))

(define (dragging?)
  (and drag (not (near? (km/mouse-x) (km/mouse-y) (cadr drag) (caddr drag)))))

;; A click acts at once. A second one in the same place presses ENTER on the item
;; the first selected, even if the list has scrolled under the pointer.
(define (menu-click! x y)
  (let ((action (menu-hit game screen-w screen-h x y)))
    (cond ((and last-click (eq? (game-state game) 'inventory)
                (<= (- (km/time) (caddr last-click)) double-click-time)
                (near? x y (car last-click) (cadr last-click)))
           (set! last-click #f)
           (game-key! game 'return))
          (else
           (set! last-click #f)
           (cond ((not action))
                 ((eq? (car action) 'mute) (mixer-toggle-mute! audio-mixer))
                 (else
                  (let ((item (action-item action)))
                    (game-click! game action)
                    (when item
                      (set! last-click (list x y (km/time)))
                      (set! drag (list action x y item))))))))))

;; Letting go drops the item; leaving the inventory just lets go of it.
(define (update-drag!)
  (when drag
    (cond ((not (eq? (game-state game) 'inventory)) (set! drag #f))
          (else
           (when (dragging?) (set! last-click #f))
           (unless (km/mouse-down? 0)
             (let ((action (and (dragging?)
                                (drop-action game screen-w screen-h (car drag)
                                             (km/mouse-x) (km/mouse-y)))))
               (set! drag #f)
               (when action (game-click! game action))))))))

(define (km-update frame-dt)
  (sync-viewport!)
  (unless (editing?) (update-game! frame-dt)))

(define (update-game! frame-dt)
  (when (and (eq? (game-state game) 'title) (km/key-pressed? 27))
    (exit))
  (let ((dt (min frame-dt 1/30))
        (uncaptured-by-esc? #f)
        (started-in-explore? (eq? (game-state game) 'explore)))
    (when (and started-in-explore? (km/mouse-captured?) (km/key-pressed? 27))
      (km/mouse-capture! #f)
      (set! uncaptured-by-esc? #t))
    (for-each (lambda (k)
                (let ((code (car k)) (sym (cdr k)))
                  (when (and (km/key-pressed? code)
                             (not (and uncaptured-by-esc? (= code 27))))
                    (case sym
                      ((toggle-mute) (mixer-toggle-mute! audio-mixer))
                      ((zoom-out) (zoom-map! 1))
                      ((zoom-in) (zoom-map! -1))
                      ((space) (if (eq? (game-state game) 'explore) (game-begin-leap! game) (game-key! game sym)))
                      (else (game-key! game sym))))))
              (if (or (game-custom-naming? game) (game-spellmake-naming? game))
                  name-key-codes
                  key-codes))
    ;; Click captures the mouse for relative look; hold LMB to charge, B/RMB to block.
    (if (eq? (game-state game) 'explore)
        (begin
          (let ((key (scroll->key (km/scroll-y))))
            (when key (game-key! game key)))
          (when (and started-in-explore? (km/mouse-pressed? 0))
            (if (km/mouse-captured?)
                (game-begin-charge! game)
                (km/mouse-capture! #t)))
          (unless (and (km/mouse-captured?) (km/mouse-down? 0))
            (game-release-charge! game))
          (unless (km/key-down? 32) (game-release-leap! game))
          (game-set-block! game (or (km/key-down? 98) (km/mouse-down? 2)))
          (game-set-sprint! game (odd? (km/mods))) ; bit 0 is Shift
          (when (km/mouse-captured?)
            (game-turn! game (* mouse-yaw-sensitivity (km/mouse-dx)))
            (let ((max-pitch (int (* 0.34 screen-h))))
              (set! look-pitch (clamp (- look-pitch (* mouse-pitch-sensitivity (km/mouse-dy)))
                                      (- max-pitch) max-pitch)))))
        (begin
          (game-set-block! game #f)
          (game-set-sprint! game #f)
          (when (km/mouse-captured?)
            (km/mouse-capture! #f)
            (set! recapture? #t))
          (when (eq? (game-state game) 'title) (set! recapture? #t)) ; look around at once in a new game
          (unless started-in-explore?
            (menu-wheel! game screen-w screen-h (km/mouse-x) (km/mouse-y) (km/scroll-y)))
          (when (and (km/mouse-pressed? 0) (not started-in-explore?))
            (menu-click! (km/mouse-x) (km/mouse-y)))))
    (update-drag!)
    (when (and recapture? (eq? (game-state game) 'explore))
      (km/mouse-capture! #t)
      (set! recapture? #f))
    (set! horizon (+ base-horizon look-pitch))
    (game-set-pitch! game (atan look-pitch focal))
    (game-update! game dt
                  (axis (any-down? 115 131) (any-down? 119 130))
                  (axis (km/key-down? 97) (km/key-down? 100))
                  (axis (km/key-down? 128) (km/key-down? 129)))
    ;; A hymn rattles the view.
    (when (eq? (game-state game) 'explore)
      (let ((shake (game-shake-time game)))
        (set! horizon (+ horizon (int (* 24 shake (sin (* 60 shake)))) (int (round (view-bob))))))
      (update-sway! dt))
    (for-each play-audio-cue! (game-drain-audio-cues! game))
    (when (and (eq? (game-state game) 'explore) (> (dungeon-depth) 0))
      (let ((dc (drone-step! crypt-drone dt)))
        (when dc (play-audio-cue! dc))))
    (for-each (lambda (s) (ash-update! s dt)) ash)
    (publish-state!)))

;; The crosshair stays in the middle of the view, apart from bob and shake.
(define (crosshair-y) (- horizon look-pitch))

;; Pixels the horizon rocks by, once per stride. The crosshair moves with it, so
;; aim is unaffected.
(define (view-bob)
  (if (game-airborne? game)
      0
      (* 4 (ui-scale) (game-pace game) (cos (* 2 pi (game-stride game))))))

;; Pixels, before scaling, that the weapon trails a turn by.
(define turn-sway 0.0)
(define sway-angle 0.0)
(define (update-sway! dt)
  (let ((turned (wrap-angle (- (game-angle game) sway-angle))))
    (set! sway-angle (game-angle game))
    (set! turn-sway (* (clamp (- turn-sway (* 90 turned)) -36 36) (exp (* -8 dt))))))

;; How far to the ground a knocked down player is: 1 when flat, 0 on their feet.
(define (fall-amount)
  (let ((left (game-down-time game)))
    (clamp (min (/ (- player-down-seconds left) 0.15) (/ left 0.35)) 0 1)))

;; Height of the eyes above where they are when standing.
(define (eye-z) (- (game-vault-z game) (* 0.32 (fall-amount)) (if (game-sneaking? game) 0.1 0)))

(define (publish-state!)
  (km/set-state! "screen" (game-state game))
  (when (eq? (game-state game) 'custom-class)
    (km/set-state! "custom-class-name" (game-custom-name game))
    (km/set-state! "custom-class-favored" (length (game-custom-favored game))))
  (unless (memq (game-state game) '(title chargen custom-class))
    (let ((c (game-character game)))
      (km/set-state! "seed" (game-seed game))
      (km/set-state! "location" (if (outdoors?) (game-place-name game) (world-name (game-world game))))
      (km/set-state! "quest-stage" (game-quest-stage game))
      (km/set-state! "level" (character-level c))
      (km/set-state! "health" (character-health c))
      (km/set-state! "gold" (character-gold c)))))

;; Pixel art. Each sprite is rows of palette characters; '.' is clear.

(define palette
  '((#\k 20 16 14) (#\r 110 40 30) (#\R 150 60 40) (#\s 210 170 130) (#\h 70 50 40)
    (#\w 225 220 200) (#\g 160 155 140) (#\e 255 140 40) (#\b 110 85 60) (#\B 70 55 40)
    (#\p 220 140 140) (#\y 240 200 60) (#\Y 170 130 30) (#\o 255 120 30) (#\O 255 220 120)
    (#\c 90 200 140) (#\C 190 230 220) (#\m 140 140 150) (#\M 80 80 90) (#\v 50 40 60)
    (#\V 80 65 95) (#\G 150 255 170) (#\a 70 220 240)
    (#\l 130 160 70) (#\L 75 105 45) (#\t 200 95 55) (#\T 130 55 35)))

;; A picture of each species, by ID. Heads fill rows 2 to 7 away from the edges, where
;; from-behind looks for a face, and row 4 starts with the color of the back of the head.
(define species-art
  '((ashlander ; ash-red robe, dark hair
     "......hhhh......" ".....hhhhhh....." "....hhhhhhhh...." "....hhsssshh...."
     "....hhksskhh...." "....hhsssshh...." ".....hssssh....." "......hssh......"
     ".....RRRRRR....." "....RRRyyRRR...." "...RRRRyyRRRR..." "...RRRRRRRRRR..."
     "..sRRRRRRRRRRs.." "..sRRRrRRrRRRs.." "...RRRrRRrRRR..." "...RRRrRRrRRR..."
     "...RRRrRRrRRR..." "..RRRRrRRrRRRR.." "..RRRRrRRrRRRR.." "..RRRRrRRrRRRR.."
     ".RRRRRrRRrRRRRR." ".RRRRRrRRrRRRRR." ".rrrrrrrrrrrrrr." "..kkk......kkk..")
    (tide-born ; finned teal head, gills, violet wraps
     ".......cc......." "......cCCc......" "..c..cccccc..c.." "..cccccccccccc.."
     "...ccwkcckwcc..." "..cccccccccccc.." ".....cGccGc....." "......cGGc......"
     "....VVcGGcVV...." "...VVVVccVVVV..." "..cVVVVyyVVVVc.." "..cVVVVVVVVVVc.."
     "..ccVVVVVVVVcc.." "...cVVcVVcVVc..." "...CVVcVVcVVC..." "....VVcVVcVV...."
     "....VVcVVcVV...." "...VVVcVVcVVV..." "...VVVcVVcVVV..." "...vvvvVVvvvv..."
     "....cc....cc...." "....cc....cc...." "..cccc....cccc.." ".CCCCC....CCCCC.")
    (hollow-kin ; bone-white, narrow, ribs with holes
     ".....wwww....." "....wwwwww...." "....wwwwww...." "....wkwwkw...."
     "....wkwwkw...." "....wwwwww...." ".....wkkw....." "......ww......"
     "......gg......" "...wwwwwwww..." "..ww.kwwk.ww.." "..w.wwwwww.w.."
     "..w..kwwk..w.." "..w.wwwwww.w.." "..w..kwwk..w.." "..w..wwww..w.."
     "..g...gg...g.." "..w..BBBB..w.." "..w.BBBBBB.w.." "....BB..BB...."
     "....ww..ww...." "....gg..gg...." "....ww..ww...." "...www..www...")
    (spore-folk ; a wide speckled cap on a pale stalk
     "......RRRRRR......" "...RRRRwwRRRRRR..." "..RRwwRRRRRRwwRR.." ".RRRwwRRRwwRRwwRR."
     "RRRRRRRRRwwRRRRRRR" "rrrrrrrrrrrrrrrrrr" "....ppsssssspp...." ".....sskssks......"
     ".....ssssssss....." "......ssssss......" ".....LLllllLL....." "....LLllllllLL...."
     "...sLlllLLlllLs..." "...sLllllllllLs..." "...sLlLllllLlLs..." "....LlllllllLL...."
     "....LLllLLllLL...." "....LLLLLLLLLL...." "......ss..ss......" ".....sss..sss.....")
    (lantern-child ; moth antennae, amber eyes, folded wings
     "...Y......Y..." "....Y....Y...." ".....V..V....." "....VVVVVV...."
     "...VyyVVyyV..." "...VyOVVOyV..." "....VVVVVV...." ".....VwwV....."
     "..YyVVVVVVyY.." ".YyYVvvvvVYyY." "YyyYVvyyvVYyyY" "YyOYVvyyvVYOyY"
     "YyyYVvvvvVYyyY" ".YyYVvvvvVYyY." ".YyyVvvvvVyyY." "..YYVvvvvVYY.."
     "....VV..VV...." "....vv..vv....")
    (quarry-kin ; a slab with a small sunk head
     "........mmmmmm........" ".......mmmmmmmm......." ".......mmmmmmmm......."
     "...MmmmmaammaammmmM..." "..MmmmmmmmmmmmmmmmmM.." ".MmmmmmmkkkkkkmmmmmmM."
     ".MmmMmmmmmmmmmmmmMmmM." "MmmmmmmmmMmmmmmmmmmmmM" "MmmmMmmmmmmmmmmMmmmmmM" "MmmmMmmmmmmMmmmMmmmmmM"
     "MmmMMmmmMmmmmmmMMmmmmM" "MmmM.mmmmmmmmmmm.MmmmM" "MmmM.mmmmmmMmmmm.MmmmM" "MmmM.BBBBBBBBBBB.MmmmM"
     "MmmM.bBBBBBBBBBb.MmmmM" "mmmm.bBBBBBBBBBb.mmmmm" "mmmm.mmmmm.mmmmm.mmmmm" ".mm..mmmmm.mmmmm..mmm."
     ".....mmmmm.mmmmm......" ".....MmmmM.MmmmM......" ".....MmmmM.MmmmM......" "....MMMMMM.MMMMMM.....")
    (thornback ; a round back bristling with quills
     "...w....w..w....w..." ".w..b.w.bb.w.b..w..." "..b.bb.bbbb.bb.b..w." "w..bbbbbbbbbbbbb.b.."
     ".b.bbBssssssBbbbb..w" "..bbbsskssksbbbb.b.." "w.bbbssssssssbbbbb.." ".bbbb.skkkks.bbbb.w."
     "wbbbbpppppppppbbbbb." ".bbbppppppppppppbbbw" "bbbBppppppppppppBbb." "wbbBppppppppppppBbbw"
     ".bbBppppppppppppBbb." ".sbBBppppppppppBBbs." ".ss.BBBBBBBBBBBB.ss." "....BBBBB..BBBBB...."
     "....hhhh....hhhh...." "...kkkkk....kkkkk...")
    (marsh-loper ; reed-thin, arms to the ankles
     ".......LLLL......." "......LLLLLL......" "......LLLLLL......" "......LyLLyL......"
     "......LLLLLL......" ".......LllL......." "........LL........" "........LL........"
     "...LLLLLllLLLLL..." "..LL...LllL...LL.." ".LL....LllL....LL." ".LL....LllL....LL."
     ".L.....tttt.....L." ".L.....tttt.....L." ".L.....tttt.....L." ".LL....LLLL....LL."
     "..L....L..L....L.." "..L....L..L....L.." "..L...LL..LL...L.." "..L...L....L...L.."
     ".lll..L....L..lll." ".l.l..L....L..l.l." "......LL..LL......" ".....LLL..LLL.....")
    (harkener ; ears wider than the shoulders, blue shawl
     "pp................pp" "ppp..............ppp" "pppp...ssssss...pppp" ".pppp.ssssssss.pppp."
     ".ppppssssssssssppp.." "..pppsskkssskksspp.." "...ppssssssssss.pp.." "......sssppsss......"
     ".......ssssss......." ".....aaaaaaaaaa....." "....aaaaaaaaaaaa...." "...aaaCaaaaaaCaaa..."
     "...saaaCaaaaCaaas..." "...s.aaaaCCaaaa.s..." "...s.aaaaaaaaaa.s..." ".....CaaaaaaaaC....."
     ".....vvvvvvvvvv....." ".....vvvv..vvvv....." "......ss....ss......" ".....sss....sss.....")
    (kiln-born ; terracotta, cracks glowing, a chimney head
     "......TkeekT......" ".......TooT......." ".....TttttttT....." "....TtttttttttT..."
     "....TtOOtttOOtT..." "....TtttttttttT..." "....TttoOOOottT..." ".....TttttttT....."
     "...TtttttttttttT.." "..TttttottttttttT." ".TtttttootttttotT." ".Ttt.ttttotttt.ttT"
     ".Ttt.tttooottt.ttT" ".Ttt.tttoOotto.ttT" ".Ttt.tttooottt.ttT" ".Ttt.tttttttttttT."
     "..oo.Tttttttt.oo.." ".....TTTTTTTT....." ".....ttt..ttt....." ".....tto..ttt....."
     ".....ttt..ott....." "....TTTT..TTTT....")))

;; Someone seen from behind: the color at the edge of the head covers the face.
(define (from-behind rows)
  (let ((back (let loop ((cs (string->list (list-ref rows 4))))
                (if (char=? (car cs) #\.) (loop (cdr cs)) (car cs)))))
    (let loop ((rows rows) (y 0))
      (cond ((null? rows) '())
            ((<= 2 y 7)
             (let* ((row (car rows)) (w (string-length row)))
               (cons (string-append (substring row 0 5)
                                    (string-map (lambda (c) (if (memv c '(#\s #\k #\w #\y #\o #\O #\a)) back c))
                                                (substring row 5 (- w 5)))
                                    (substring row (- w 5) w))
                     (loop (cdr rows) (+ y 1)))))
            (else (cons (car rows) (loop (cdr rows) (+ y 1))))))))

;; Someone on the ground: the picture turned on its side.
(define (lying rows)
  (let loop ((x 0))
    (if (= x (string-length (car rows)))
        '()
        (cons (list->string (map (lambda (row) (string-ref row x)) rows)) (loop (+ x 1))))))

(define art-reliquary
  '("....oOOo...." "....oOOo...." "...yyyyyy..." "....YyyY...." "...yyyyyy..."
    "..yyYooYyy.." "..yyoOOoyy.." "..yyYooYyy.." "...yyyyyy..." "....YyyY...."
    "...yyyyyy..." "..YYYYYYYY.."))

(define art-gold
  '("............" "............" ".....yy....." "....yYyy...." "...yyyYyy..."
    "..yYyyyyYy.." ".yyyYyyyyYy." "YYYYYYYYYYYY"))

(define art-key
  '("...yyyyyy..." "..yyYYYYyy.." "..yY.OO.Yy.." "..yYOkkOYy.." "..yY.OO.Yy.."
    "..yyYYYYyy.." "...yyyyyy..." ".....yY....." ".....yY....." ".....yY....."
    ".....yYyyy.." ".....yYYYy.." ".....yY....." ".....yYyy..." ".....yYYy..." ".....YY....."))

(define art-potion
  '("...hh..." "...CC..." "...CC..." "..CccC.." ".CccccC." "CccccccC"
    "CccccccC" "CccccccC" "CccccccC" ".CccccC." "..CCCC.." "........"))

(define art-dart
  '("..oooo.." ".oOOOOo." "oOOOOOOo" "oOOyyOOo" "oOOyyOOo" "oOOOOOOo" ".oOOOOo." "..oooo.."))

(define art-bile
  '("..cccc.." ".cGGGGc." "cGGCCGGc" "cGcGGcGc" "cGGCCGGc" "cGGGGGGc" ".kcccck." "..kkkk.."))

;; Horrors' shots: a ragged sour glob, and a violet eye in a pale halo.
(define art-enemy-bile
  '("..y..Y.." ".yYyyY.." "yYycyyYy" ".yccGcyY" "YycGGcy." ".yyccyyY" "Y.YyyY.." "..y..Y.y"))

(define art-gaze-orb
  '("..vVVv.." ".VCwwCV." "vCwRRwCv" "VwRkkRwV" "VwRkkRwV" "vCwRRwCv" ".VCwwCV." "..vVVv.."))

;; Seen from behind: pale fletching around a dark nock.
(define art-arrow
  '("...ww..." "...ww..." "...gg..." "wwgkkgww" "wwgkkgww" "...gg..." "...ww..." "...ww..."))

;; A floating cyan and gold diamond over a cold brazier.
(define art-quest-site
  '(".......aa......." "......aCCa......" ".....aCwwCa....." "....aCwOOwCa...."
    "...aCwOyyOwCa..." "...aCwOyyOwCa..." "....aCwOOwCa...." ".....aCwwCa....."
    "......aCCa......" ".......aa......." "................" "...c..a..c......"
    "..yyyyyyyyyyyy.." "..YoOoOOoOoOoY.." "...YYYYYYYYYY..." ".....YyyyyY....."
    "......YyyY......" "......YyyY......" "....YYyyyyYY...." "...kkkkkkkkkk..."))

;; Drawn in greys and tinted by the light it casts.
(define art-sconce
  '("...ww..." "...ww..." "..wwww.." "..wwww.." ".wwwwww." ".wwwwww." "..wwww.." ".mmmmmm."
    "..MMMM.." "...MM..." "...MM..." "...MM..."))

(define art-chest-locked
  '("................" "................" "..BBBBBBBBBBBB.." ".BbyyyyyyyyyybB."
    ".BbBBBBBBBBBBbB." ".bbyyyyyyyyyybb." ".bBBBByyyyBBBBb." ".bBBBByOOyBBBBb."
    ".bBBBByOOyBBBBb." ".bBBBByyyyBBBBb." ".bBBBBBBBBBBBBb." ".kBBBBBBBBBBBBk."
    "..kkkkkkkkkkkk.." "................"))

(define art-chest-open
  '("..BBBBBBBBBBBB.." ".BbbbbbbbbbbbbB." ".BkkkkkkkkkkkkB." ".BkkkkkkkkkkkkB."
    "..bkkkkkkkkkkb.." ".bbyyyyyyyyyybb." ".bBBBBBBBBBBBBb." ".bBBBByyyyBBBBb."
    ".bBBBBBBBBBBBBb." ".bBBBBBBBBBBBBb." ".kBBBBBBBBBBBBk." "..kkkkkkkkkkkk.."
    "................" "................"))

(define art-barrel
  '("...bbbbbb..." "..bBBBBBBb.." ".mmmmmmmmmm." ".bbBbbbbBbb." "bbbBbbbbBbbb" "bbbBbbbbBbbb"
    "mmmmmmmmmmmm" "bbbBbbbbBbbb" "bbbBbbbbBbbb" ".bbBbbbbBbb." ".mmmmmmmmmm." "..BBBBBBBB.."))

(define art-barrel-open
  '("...bbbbbb..." "..bkkkkkkb.." ".mbkkkkkkbm." ".bbbbbbbbbb." "bbbBbbbbBbbb" "bbbBbbbbBbbb"
    "mmmmmmmmmmmm" "bbbBbbbbBbbb" "bbbBbbbbBbbb" ".bbBbbbbBbb." ".mmmmmmmmmm." "..BBBBBBBB.."))

(define art-trap-maw-snare
  '("................" "................" "....krr..rrk...." "..rRwkwkkwkwRr.."
    ".RkpkkkkkkkkpkR." ".rRkwkwkkwkwRr.." "..rRrrrrrrrrRr.." "...kkkkkkkkkk..."
    "................" "................"))

(define art-trap-ichor-vent
  '("................" "................" "......cGGc......" "....kcccccck...."
    "...kcGkkkkGck..." "..kcckGGGGkcck.." "...kcckkkkcck..." "....kcccccck...."
    ".....kkkkkk....." "................"))

(define art-trap-whisper-eye
  '("................" "................" "....vvCCCCvv...." "..vVCwwwwwwCVv.."
    ".vVCwwrGGrwwCVv." ".vVCwwrkkrwwCVv." "..vVCwwwwwwCVv.." "....vvCCCCvv...."
    "................" "................"))

(define (art->texture rows . pal)
  (let* ((palette (if (pair? pal) (car pal) palette))
         (h (length rows)) (w (string-length (car rows)))
         (tex (km/create-texture w h "nearest")))
    (do ((y 0 (+ y 1)) (rows rows (cdr rows))) ((= y h))
      (do ((x 0 (+ x 1))) ((= x w))
        (let ((entry (assv (string-ref (car rows) x) palette)))
          (if entry
              (km/texture-set-pixel! tex x y (cadr entry) (caddr entry) (cadddr entry) 255)
              (km/texture-set-pixel! tex x y 0 0 0 0)))))
    (vector tex w h)))

(define (paint-rows! tex rows pal)
  (let ((h (length rows)))
    (do ((y 0 (+ y 1)) (rows rows (cdr rows))) ((= y h))
      (let ((row (car rows)) (w (string-length (car rows))))
        (do ((x 0 (+ x 1))) ((= x w))
          (let ((entry (assv (string-ref row x) pal)))
            (if entry
                (km/texture-set-pixel! tex x y (cadr entry) (caddr entry) (cadddr entry) 255)
                (km/texture-set-pixel! tex x y 0 0 0 0))))))))

;; Wall textures, 32 wide and two 32-pixel stories tall, painted with the
;; engine's seeded RNG. Town walls show both stories; barrow walls the lower.

(define (paint-texture shade)
  (let ((tex (km/create-texture 32 64 "nearest")))
    (do ((y 0 (+ y 1))) ((= y 64))
      (do ((x 0 (+ x 1))) ((= x 32))
        (let ((c (shade x y (km/rand-range 0.85 1.15))))
          (km/texture-set-pixel! tex x y (int (clamp (car c) 0 255)) (int (clamp (cadr c) 0 255))
                                 (int (clamp (caddr c) 0 255)) 255))))
    tex))

(define (scale-rgb n r g b) (list (* n r) (* n g) (* n b)))

(define (tiled shade)
  (lambda (x y n) (shade x (modulo y 32) n)))

;; The door fills the lower story; the mound's stone rises above it.
(define (door-stories x y n)
  (if (< y 32) (stone-shade x y n) (door-shade x (- y 32) n)))

(define (brick x y n r g b)
  (let* ((row (quotient y 8)) (offset (if (even? row) 0 8)))
    (if (or (= (modulo y 8) 0) (= (modulo (+ x offset) 16) 0))
        (scale-rgb n 45 40 38)
        (scale-rgb n r g b))))

(define (stone-shade x y n) (brick x y n 105 98 90))

(define (moss-shade x y n)
  (if (< (+ (abs (- x 10)) (* 2 (abs (- y 22))) (* 20 (- n 0.85))) 14)
      (scale-rgb n 60 110 50)
      (stone-shade x y n)))

(define (window-pane? x y)
  (and (<= 11 x 20) (<= 5 y 12) (not (= x 15)) (not (= x 16)) (not (= y 8))))

(define (house-shade x y n)
  (cond ((or (< x 3) (> x 28) (< y 3) (<= 15 y 17) (= (abs (- x (- 31 y))) 1))
         (scale-rgb n 85 58 36))
        ((window-pane? x y) (list 60 55 40))
        ((and (<= 11 x 20) (<= 5 y 12)) (scale-rgb n 85 58 36))
        (else (scale-rgb n 205 192 168))))

;; The panes of house-shade's windows, on both stories, in white to be tinted.
(define (paint-window-glow)
  (let ((tex (km/create-texture 32 64 "nearest")))
    (do ((y 0 (+ y 1))) ((= y 64) tex)
      (do ((x 0 (+ x 1))) ((= x 32))
        (let ((v (if (window-pane? x (modulo y 32)) 255 0)))
          (km/texture-set-pixel! tex x y v v v v))))))

(define (cliff-shade x y n)
  (let ((band (modulo (+ y (quotient x 6)) 7)))
    (scale-rgb n (+ 90 (* 4 band)) (+ 78 (* 3 band)) (+ 66 (* 2 band)))))

;; Stone with a glowing ember slit, for the hearth shrine.
(define (shrine-shade x y n)
  (cond ((and (<= 14 x 17) (<= 6 y 27))
         (if (> y 20) (list 255 (* n 150) 40) (scale-rgb n 40 26 20)))
        ((and (<= 12 x 19) (<= 4 y 29)) (scale-rgb n 150 140 125))
        (else (brick x y n 125 120 112))))

(define (door-shade x y n)
  (cond ((or (< x 4) (> x 27) (< y 3)) (stone-shade x y n))
        ((or (<= 7 y 9) (<= 23 y 25)) (scale-rgb n 70 70 78))
        ((= (modulo x 6) 3) (scale-rgb n 55 36 22))
        (else (scale-rgb n 112 76 46))))

(define (house-door-shade x y n)
  (cond ((or (< x 6) (> x 25) (< y 4)) (if (or (< x 3) (> x 28) (< y 3)) (scale-rgb n 85 58 36) (scale-rgb n 205 192 168)))
        ((and (<= 21 x 22) (<= 17 y 18)) (scale-rgb n 215 175 65))
        ((= (modulo x 5) 0) (scale-rgb n 60 38 24))
        (else (scale-rgb n 125 82 48))))

(define (house-door-stories x y n)
  (if (< y 32) (house-shade x y n) (house-door-shade x (- y 32) n)))

(define (stairs-shade x y n)
  (if (< (modulo y 6) 2) (scale-rgb n 150 145 135) (scale-rgb n 85 80 75)))

(define (locked-door-shade x y n)
  (cond ((or (< x 3) (> x 28) (< y 3)) (stone-shade x y n))
        ((and (<= 13 x 18) (<= 14 y 21))
         (if (and (<= 15 x 16) (<= 16 y 19)) (list 24 20 18) (scale-rgb n 215 175 65)))
        ((or (= (modulo x 6) 2) (<= 7 y 9) (<= 24 y 26)) (scale-rgb n 75 78 88))
        (else (scale-rgb n 62 42 28))))

(define (secret-wall-shade x y n)
  (let ((diag (abs (- x (- 31 y)))))
    (cond ((and (<= 7 x 24) (<= 5 y 27) (<= diag 0))
           (scale-rgb n 42 52 56))
          ((and (<= 10 x 21) (<= 12 y 23) (= (abs (- x (+ 8 (quotient y 2)))) 1))
           (scale-rgb n 58 95 72))
          (else (moss-shade x y n)))))

(define (stairs-down-shade x y n)
  (cond ((or (< x 5) (> x 26) (< y 4)) (stone-shade x y n))
        ((< (modulo y 5) 2)
         (let ((fade (clamp (- 1.0 (/ y 36.0)) 0.25 0.9)))
           (scale-rgb (* n fade) 75 155 165)))
        (else (scale-rgb n 28 38 46))))

(define wall-textures #f)
(define window-glow-tex #f)
(define sprites #f)
(define weapon-texs (make-vector 16 #f)) ; one per bow frame x hilt frame x catalyst frame
(define graft-preview-tex #f)
(define cached-weapon-ids (make-vector 16 #f))
(define cached-preview-id #f)

;; The texture for a (hilt . catalyst) frame pair and a bow frame, painted on first use.
(define (weapon-tex! w frames bow)
  (let* ((i (+ (* 4 bow) (* 2 (car frames)) (cdr frames)))
         (tex (vector-ref weapon-texs i)))
    (unless (eq? (weapon-id w) (vector-ref cached-weapon-ids i))
      (paint-rows! tex (weapon-sprite-rows w (car frames) (cdr frames) bow) weapon-palette)
      (vector-set! cached-weapon-ids i (weapon-id w)))
    tex))

(define (ensure-preview-tex! w)
  (when (and graft-preview-tex (not (eq? (weapon-id w) cached-preview-id)))
    (paint-rows! graft-preview-tex (weapon-sprite-rows w) weapon-palette)
    (set! cached-preview-id (weapon-id w))))

;; Creature art, painted on first use: ((kind . frame) . art), where art is
;; #(texture width height).
(define creature-arts '())
(define (creature-art! kind frame)
  (let ((key (cons kind frame)))
    (cdr (or (assoc key creature-arts)
             (let ((entry (cons key (art->texture (creature-art kind frame)))))
               (set! creature-arts (cons entry creature-arts))
               entry)))))

;; ((species (view . art) ...) ...), where a view is front, back, or down.
(define person-arts '())
(define (person-art species view)
  (cdr (assq view (cdr (assq species person-arts)))))

;; Art for loose things and furniture, painted on first use: ((kind . id) . art).
(define item-arts '())
(define (item-art! key paint)
  (cdr (or (assoc key item-arts)
           (let ((entry (cons key (paint))))
             (set! item-arts (cons entry item-arts))
             entry))))

(define (thing-art! thing)
  (let ((paint (lambda () (art->texture (item-art thing)))))
    (cond ((weapon? thing)
           (item-art! (cons 'weapon (weapon-id thing))
                      (lambda () (art->texture (item-art thing) weapon-palette))))
          ((armor? thing) (item-art! (cons 'armor (armor-id thing)) paint))
          ((potion? thing) (item-art! (cons 'brew (potion-effects thing)) paint))
          ((symbol? thing) (item-art! (cons 'organ thing) paint))
          ((eq? (cdr (assq 'kind thing)) 'key) (cdr (assq 'crypt-key sprites)))
          (else (item-art! (cons 'misc (cdr (assq 'id thing))) paint)))))

(define (km-init)
  (sync-viewport!)
  (set! wall-textures
    (vector #f
            (paint-texture (tiled stone-shade)) (paint-texture (tiled house-shade))
            (paint-texture (tiled cliff-shade)) (paint-texture door-stories)
            (paint-texture (tiled stairs-shade)) (paint-texture (tiled shrine-shade))
            (paint-texture (tiled moss-shade))
            (paint-texture (tiled locked-door-shade))
            (paint-texture (tiled secret-wall-shade))
            (paint-texture (tiled stairs-down-shade))
            (paint-texture house-door-stories)))
  (set! window-glow-tex (paint-window-glow))
  (set! person-arts
    (map (lambda (entry)
           (cons (car entry)
                 (map (lambda (view) (cons (car view) (art->texture ((cdr view) (cdr entry)))))
                      (list (cons 'front values) (cons 'back from-behind) (cons 'down lying)))))
         species-art))
  (set! sprites
    (list (cons 'reliquary (art->texture art-reliquary))
          (cons 'gold (art->texture art-gold))
          (cons 'crypt-key (art->texture art-key))
          (cons 'potion (art->texture art-potion))
          (cons 'dart (art->texture art-dart))
          (cons 'bile (art->texture art-bile))
          (cons 'arrow (art->texture art-arrow))
          (cons 'enemy-bile (art->texture art-enemy-bile))
          (cons 'gaze-orb (art->texture art-gaze-orb))
          (cons 'quest-site (art->texture art-quest-site))
          (cons 'sconce (art->texture art-sconce))
          (cons 'chest-locked (art->texture art-chest-locked))
          (cons 'chest-open (art->texture art-chest-open))
          (cons 'barrel (art->texture art-barrel))
          (cons 'barrel-open (art->texture art-barrel-open))
          (cons 'trap-maw-snare (art->texture art-trap-maw-snare))
          (cons 'trap-ichor-vent (art->texture art-trap-ichor-vent))
          (cons 'trap-whisper-eye (art->texture art-trap-whisper-eye))))
  (do ((i 0 (+ i 1))) ((= i (vector-length weapon-texs)))
    (vector-set! weapon-texs i (km/create-texture 16 24 "nearest")))
  (set! graft-preview-tex (km/create-texture 16 24 "nearest"))
  (vector-fill! cached-weapon-ids #f)
  (set! cached-preview-id #f))

;; Falling ash, in screen space. Uses the engine's RNG so it never disturbs the game's.
;; A fleck is a vector: x y speed drift.

(define (make-fleck)
  (vector (km/rand-range 0 screen-w) (km/rand-range 0 screen-h)
          (km/rand-range 20 60) (km/rand-range -15 15)))

(define ash
  (let loop ((n 90) (acc '()))
    (if (= n 0) acc (loop (- n 1) (cons (make-fleck) acc)))))

(define (ash-update! f dt)
  (vector-set! f 1 (+ (vector-ref f 1) (* (vector-ref f 2) dt)))
  (vector-set! f 0 (+ (vector-ref f 0) (* (vector-ref f 3) dt)))
  (when (> (vector-ref f 1) screen-h)
    (vector-set! f 1 0)
    (vector-set! f 0 (km/rand-range 0 screen-w))))

(define (draw-ash light)
  (let ((v (int (* 200 light))))
    (km/draw-rects-instanced
      (map (lambda (f) (list (vector-ref f 0) (vector-ref f 1) 2 2 v v (- v 10) 170)) ash))))

;; Light

(define (outdoors?) (not (world-indoors? (game-world game))))

;; How deep in a dungeon the player is; 0 anywhere else, floors of a building included.
(define (dungeon-depth) (if (game-crypt-tier game) (game-crypt-depth game) 0))

;; 1 at noon, 0.3 at midnight.
(define (daylight)
  (let ((hod (- (game-hours game) (* 24 (floor (/ (game-hours game) 24))))))
    (+ 0.3 (* 0.7 (clamp (+ 0.3 (* 1.5 (sin (* 2 pi (/ (- hod 6) 24))))) 0 1)))))

(define (sky-top light) (scale-rgb light 120 80 70))
(define (sky-horizon light) (scale-rgb light 205 150 110))

(define (rgb-lerp a b t)
  (map (lambda (x y) (int (lerp x y t))) a b))

(define (gradient y0 y1 top bottom bands)
  (km/draw-rects-instanced
    (let loop ((i 0) (acc '()))
      (if (= i bands)
          acc
          (let ((c (rgb-lerp top bottom (/ (+ i 0.5) bands)))
                (y (lerp y0 y1 (/ i bands))))
            (loop (+ i 1)
                  (cons (list 0 y screen-w (+ 1 (/ (- y1 y0) bands)) (car c) (cadr c) (caddr c) 255)
                        acc)))))))

;; The volcano on the horizon, north-east of Cinderfell.
(define (draw-volcano light)
  (let ((rel (wrap-angle (- -1.25 (game-angle game))))
        (s (ui-scale)))
    (when (< (abs rel) 1.3)
      (let* ((x (+ (/ screen-w 2) (* focal (tan rel))))
             (base (+ horizon (* 4 s)))
             (peak (- horizon (* 170 s)))
             (c (scale-rgb light 70 50 48))
             (glow (+ 0.7 (* 0.3 (sin (* 2 (km/time)))))))
        (do ((i 0 (+ i 1))) ((= i 5))
          (let ((t (/ (+ i (- (km/time) (* 5 (floor (/ (km/time) 5))))) 5)))
            (km/circle (+ x (* 30 s t) (* 10 s (sin (+ i (km/time)))))
                       (- peak (* 10 s) (* 90 s t)) (* s (+ 12 (* 26 t)))
                       (int (* light 90)) (int (* light 80)) (int (* light 80)) (int (* 150 (- 1 t))))))
        (km/triangle (- x (* 420 s)) base (- x (* 40 s)) peak (+ x (* 420 s)) base
                     (int (car c)) (int (cadr c)) (int (caddr c)))
        (km/rect (- x (* 40 s)) peak (* 80 s) (* 14 s) (int (car c)) (int (cadr c)) (int (caddr c)))
        (km/rect (- x (* 30 s)) (- peak (* 3 s)) (* 60 s) (* 5 s) 255 (int (* 110 glow)) 30)))))

;; Floors

;; How far the viewer has walked along the view direction, modulo two courses
;; of flagstones. Accumulated per frame so that turning never slides the floor.
(define floor-phase 0.0)
(define floor-px 0.0)
(define floor-py 0.0)

(define (track-floor!)
  (let* ((px (game-px game)) (py (game-py game)) (a (game-angle game))
         (walked (+ floor-phase (* (- px floor-px) (cos a)) (* (- py floor-py) (sin a)))))
    (set! floor-phase (- walked (* 2 (floor (/ walked 2)))))
    (set! floor-px px)
    (set! floor-py py)))

;; shade maps a depth to the floor's (r g b); contrast is how far the joints
;; and alternating courses stray from it up close,
;; and opacity maps it to how solid the floor is.
(define (draw-floor shade contrast opacity)
  (track-floor!)
  (km/draw-rects-instanced
    (map (lambda (b)
           (let* ((z (caddr b))
                  (mark (case (cadddr b) ((joint) -2.5) ((dark) -0.6) ((light) 0.6) (else 0)))
                  (n (+ 1 (* contrast mark (clamp (- 1 (/ z 14)) 0 1))))
                  (c (shade z))
                  (y (car b)) (h (cadr b)) (solid (opacity z))
                  (faint? (< solid 1)))
             ;; One pixel of overlap hides seams; the nearer band covers it. It would show
             ;; through a faint band, so those meet on whole pixels.
             (list 0 (if faint? (round y) y) screen-w (if faint? (- (round (+ y h)) (round y)) (+ 1 h))
                   (int (clamp (* n (car c)) 0 255)) (int (clamp (* n (cadr c)) 0 255))
                   (int (clamp (* n (caddr c)) 0 255)) (int (* 255 solid)))))
         (filter (lambda (b) (> (opacity (caddr b)) 0))
                 (floor-bands horizon screen-h focal (+ 0.5 (eye-z)) floor-phase)))))

;; The ground that covers the land here, darker underfoot, which gives way to the far land.
(define (draw-town-floor light)
  (define color (land-color (bare-ground (game-world game) (game-px game) (game-py game))))
  (draw-floor (lambda (z)
                (let ((n (* light (lerp 0.57 1 (clamp (/ z 16) 0 1)))))
                  (map (lambda (c) (* n c)) color)))
              0.12 view-fade))

(define (draw-crypt-floor depth-lvl)
  (let ((falloff (crypt-falloff depth-lvl))
        (stone (cond ((>= depth-lvl 3) '(32 37 54)) ((= depth-lvl 2) '(39 51 44)) (else '(58 46 36)))))
    (draw-floor (lambda (z)
                  (let ((n (/ 1 (+ 1 (* falloff z z)))))
                    (map (lambda (c) (+ 3 (* n c))) stone)))
                0.3 (lambda (z) 1))))

;; Lights

;; Dark-sight softens how fast the crypt fades to black with distance.
(define (dark-falloff base)
  (if (character-has-trait? (game-character game) 'dark-sight) (* 0.5 base) base))

(define (crypt-falloff depth-lvl)
  (dark-falloff (cond ((>= depth-lvl 3) 0.08) ((= depth-lvl 2) 0.07) (else 0.06))))

(define ember-tint '(1.0 0.62 0.28))

;; Warm amber, then mossy sickly green, then cold eldritch cyan.
(define (sconce-tint)
  (let ((d (dungeon-depth)))
    (cond ((>= d 3) '(0.3 0.85 1.0)) ((= d 2) '(0.55 1.0 0.35)) (else ember-tint))))

;; Rebuilt when the world changes or the Ember Reliquary is taken.
(define light-grid #f)
(define light-world #f)
(define light-reliquary #f)
(define sconces '())

;; Kept while the player is in a dungeon, since finding the shrines of a large map is slow.
(define open-world #f)
(define open-light-grid #f)

(define (sync-lights!)
  (let* ((w (game-world game))
         (found (if (outdoors?)
                    '()
                    (filter (lambda (it) (eq? (item-kind it) 'reliquary)) (game-items game))))
         (reliquary (and (pair? found) (car found))))
    (define (shrine-glows) (map (lambda (s) (make-light (car s) (cadr s) ember-tint)) (shrine-lights w)))
    (unless (and (eq? w light-world) (eq? reliquary light-reliquary))
      (set! light-world w)
      (set! light-reliquary reliquary)
      (cond
        ((outdoors?)
         (unless (eq? w open-world)
           (set! open-world w)
           (set! open-light-grid (make-light-grid w (shrine-glows))))
         (set! sconces '())
         (set! light-grid open-light-grid))
        (else
         (set! sconces (wall-sconces w))
         (set! light-grid
           (make-light-grid w
             (append
               (if reliquary (list (make-light (item-x reliquary) (item-y reliquary) ember-tint)) '())
               (shrine-glows)
               (let ((tint (sconce-tint)))
                 (map (lambda (s) (make-light (car s) (cadr s) tint)) sconces))))))))))

;; Brightness added to a 0-255 color channel by nearby lights.
(define (light-boost x y)
  (let ((light (light-at light-grid x y (km/time))))
    (if (eq? light unlit) unlit (map (lambda (c) (* 150 c)) light))))

;; Walls

;; Opacity in [0, 1] of the lamplight behind a house's windows, from dusk to
;; dawn. phase sets neighboring windows wavering apart.
(define (window-glow light time phase)
  (if (>= light 0.65)
      0
      (* (clamp (/ (- 0.65 light) 0.15) 0 1)
         (+ 0.86 (* 0.09 (sin (+ phase (* 5 time)))) (* 0.05 (sin (+ (* 2 phase) (* 13 time))))))))

;; Nothing is drawn in detail this many tiles away, and the last stretch before it fades
;; into the far land.
(define view-limit 64)
(define fade-depth 16)
;; Walls lower than the eye are flat color past here, where their texture would only shimmer.
(define texture-limit 20)
(define flat-colors (make-vector (* 2 view-limit 3 32) #f)) ; see shared-color; there are under 32 tiles
(define side-shades (vector 0.7 0.55 1)) ; about the average of a texture, and all of a roof
(define (view-fade depth) (clamp (/ (- view-limit depth) fade-depth) 0 1))

;; One column of a wall's texture, from top to bottom on the screen. line is the height of
;; a story. Walls over two stories repeat the texture, from the ground up.
(define (draw-wall-column tex tx x top bottom line r g b a)
  (let loop ((bottom bottom))
    (let ((stories (min 2 (int (+ 0.5 (/ (- bottom top) line))))))
      (when (and (> stories 0) (> bottom 0))
        (let ((y (- bottom (* stories line))))
          (when (< y screen-h)
            (km/sprite tex tx (- 64 (* 32 stories)) 1 (* 32 stories) x y col-w (* stories line)
                       0 #f #f r g b a))
          (loop y))))))

;; The far land: roads, water, regions, and settlements as flat colors, in one picture
;; with a pixel for each block of tiles. The engine draws it as a mesh, under everything else.
;; ponytail: tall landmarks lie flat past view-limit; give them meshes if that shows.

(define land-colors ; of each tile from above
  (let ((colors (make-vector 256 '(98 82 67))))
    (for-each (lambda (entry) (vector-set! colors (car entry) (cdr entry)))
              `((,tile:stone 112 104 96) (,tile:house 142 74 46) (,tile:cliff 84 70 58)
                (,tile:house-door 142 74 46) (,tile:door 112 104 95) (,tile:shrine 150 140 125) (,tile:moss 70 100 58)
                (,tile:road 160 136 102) (,tile:water 52 80 98) (,tile:marsh 68 82 48)
                (,tile:ash 116 112 110) (,tile:heath 112 70 92) (,tile:sand 176 160 118) (,tile:glass 58 66 74)
                (,tile:lava 226 88 24)))
    colors))
(define (land-color tile) (vector-ref land-colors tile))

(define land-block 4)     ; tiles to a pixel
(define land-reach 20000) ; how far the cliff around the map goes on
(define land-world #f)
(define land-texture #f)
(define land-mesh #f)
(define rim-mesh #f)

;; The color of the block at column bx and row by: that of its middle, unless a road or a
;; building is in it. The tiles on its diagonal are looked at, which no straight road slips
;; between, since a large map has hundreds of thousands of blocks.
(define (land-block-color w bx by)
  (let ((ww (world-w w)) (wh (world-h w)) (x (* land-block bx)) (y (* land-block by)))
    (land-color (block-tile (world-tiles w) (+ x (* ww y)) (+ ww 1)
                            (min land-block (- ww x) (- wh y))))))

;; The tile that stands for the n of them starting at i and step apart.
(define (block-tile tiles i step n)
  (let loop ((i i) (left n) (tile tile:floor))
    (if (= left 0)
        tile
        (let ((t (bytevector-u8-ref tiles i)))
          (cond ((or (= t tile:house) (= t tile:house-door)) t)
                ((or (= t tile:road) (and (= left (quotient (+ n 1) 2)) (not (= tile tile:road))))
                 (loop (+ i step) (- left 1) t))
                (else (loop (+ i step) (- left 1) tile)))))))

(define (paint-land! w tex bx across by)
  (when (< bx across)
    (let ((c (land-block-color w bx by)))
      (km/texture-set-pixel! tex bx by (car c) (cadr c) (caddr c) 255))
    (paint-land! w tex (+ bx 1) across by)))

;; Paints the picture when the player comes to a new outdoor map. It is kept while they are
;; in a dungeon. ponytail: later changes to the map do not show from afar.
(define (sync-land!)
  (let ((w (game-world game)))
    (when (and (outdoors?) (not (eq? w land-world)))
      (let ((across (quotient (+ (world-w w) (- land-block 1)) land-block))
            (down (quotient (+ (world-h w) (- land-block 1)) land-block)))
        ;; Textures cannot be freed, so a map of the same size reuses them.
        (unless (and land-texture (= across (km/texture-width land-texture))
                     (= down (km/texture-height land-texture)))
          (set! land-texture (km/create-texture across down "nearest")))
        (do ((by 0 (+ by 1))) ((= by down))
          (paint-land! w land-texture 0 across by))
        (when land-mesh (km/free-mesh! land-mesh))
        (when rim-mesh (km/free-mesh! rim-mesh))
        (let* ((ww (world-w w)) (wh (world-h w)) (far land-reach)
               (u (/ ww (* land-block across))) (v (/ wh (* land-block down)))
               (rim (land-color tile:cliff)))
          (set! land-mesh (flat-mesh 0 0 ww wh 0 '(255 255 255) (list 0 0 u 0 u v 0 v) land-texture))
          ;; Just under the map, so that no gap shows between them.
          (set! rim-mesh (flat-mesh (- far) (- far) (+ ww far) (+ wh far) -0.5 rim))))
      (set! land-world w))))

;; A mesh of one level rectangle, height tiles up.
(define (flat-mesh x0 y0 x1 y1 height color . uvs+texture)
  (apply km/create-mesh
         (list x0 height y0 x1 height y0 x1 height y1 x0 height y1)
         '(0 1 0 0 1 0 0 1 0 0 1 0)
         (append color color color color)
         '(0 1 2 0 2 3)
         uvs+texture))

;; How far off haze starts and is thickest. The air is clearer higher up.
(define (haze-range)
  (let ((clear (+ 1 (* 0.3 (max 0 (eye-z))))))
    (list (* 5 clear) (* 23 clear))))

;; The haze over something this far away, from 0 to 1.
(define (haze-at dist range) (clamp (/ (- dist (car range)) (- (cadr range) (car range))) 0 1))

(define (draw-land light)
  (let* ((a (game-angle game)) (dx (cos a)) (dy (sin a)) (px (game-px game)) (py (game-py game))
         (range (haze-range)) (tint (* 255 light)) (fog (map int (sky-horizon light)))
         ;; Looking up slides the picture down the screen, so lower the land with distance.
         (k (/ (- base-horizon horizon) focal))
         (lean (list 1 0 0 0
                     (* k dx) 1 (* k dy) (- (* k (+ (* px dx) (* py dy))))
                     0 0 1 0)))
    (km/camera! px (+ 0.5 (eye-z)) py dx 0 dy (* 2 (atan (/ (/ screen-h 2) focal))))
    (km/ambient! 255 255 255)
    (km/sun! 0 1 0 0 0 0)
    (km/haze! (car range) (cadr range) (car fog) (cadr fog) (caddr fog))
    (km/draw-mesh rim-mesh lean tint tint tint)
    (km/draw-mesh land-mesh lean tint tint tint)))

(define (draw-walls)
  (let* ((a (game-angle game)) (dx (cos a)) (dy (sin a))
         (plx (* (- dy) plane-len)) (ply (* dx plane-len))
         (px (game-px game)) (py (game-py game))
         (w (game-world game)) (outside? (outdoors?))
         (bare (if outside? (bare-ground w px py) tile:floor)) ; which the floor shows
         (eye (+ 0.5 (eye-z)))
         ;; A crypt's ceiling keeps anyone from looking over its walls.
         (sight (if outside? eye 0.5))
         (light (if outside? (daylight) 1.0))
         (fog (map int (sky-horizon light)))
         (flicker (+ 0.93 (* 0.07 (sin (* 11 (km/time))))))
         (depth-lvl (dungeon-depth))
         (falloff (crypt-falloff depth-lvl))
         (range (haze-range))
         (lowest (/ (- horizon screen-h) focal))
         (red (cond (outside? 255) ((>= depth-lvl 3) 180) ((= depth-lvl 2) 195) (else 255)))
         (green (cond (outside? 255) ((>= depth-lvl 3) 205) ((= depth-lvl 2) 225) (else 215)))
         (blue (cond (outside? 255) ((>= depth-lvl 3) 245) ((= depth-lvl 2) 205) (else 170))))
    (define (y-of height dist) (- horizon (* (- height eye) (/ focal (max dist 0.05)))))
    ;; How far away the highest part of a hit is, on the screen, and where.
    (define (end-of h) (vector-ref h (if (= (vector-ref h 2) 2) 3 0)))
    ;; Walls indoors reach the ceiling.
    (define (top-of h) (if (or outside? (= (vector-ref h 2) 2)) (y-of (vector-ref h 4) (end-of h)) -1e30))
    ;; The (r g b a) of something flat, dist away, with shade of its color's light.
    (define (flat-color tile shade dist)
      (let ((color (land-color tile)) (haze (if outside? (* 0.85 (haze-at dist range)) 0))
            (n (if outside? (* light shade) (/ (* shade flicker) (+ 1 (* falloff dist dist))))))
        (list (int (lerp (* n (car color)) (car fog) haze))
              (int (lerp (* n (cadr color)) (cadr fog) haze))
              (int (lerp (* n (caddr color)) (caddr fog) haze))
              (int (* 255 (view-fade dist))))))
    ;; The same for side 0, 1, or 2 of a tile, worked out once a frame for each half tile away.
    (define (shared-color tile side dist)
      (let ((i (+ (int (* 2 dist)) (* 2 view-limit (+ side (* 3 tile))))))
        (or (vector-ref flat-colors i)
            (let ((color (flat-color tile (vector-ref side-shades side) dist)))
              (vector-set! flat-colors i color)
              color))))
    ;; Adds a flat piece of the column to rects: a roof, ground of its own color, or a wall
    ;; seen from above and far off.
    (define (add-flat x top bottom color rects)
      (if (< (- bottom top) 0.5) ; too thin to see
          rects
          (cons (cons x (cons top (cons col-w (cons (- bottom top) color)))) rects)))
    ;; cover is as in draw-hit, and top is the y where the hit ends.
    (define (add-top h x top rdx rdy cover rects)
      (let ((dist (vector-ref h 3)) (height (vector-ref h 4)) (tile (vector-ref h 1))
            (low (min screen-h (or cover screen-h))))
        ;; A long one is drawn in pieces, nearest first, since haze thickens along it.
        (let loop ((near (vector-ref h 0)) (rects rects))
          (let* ((far (max (+ near 2) (* 1.2 near)))
                 (last? (>= far dist))
                 (far (if last? dist far))
                 (rects
                   (add-flat x (if last? top (y-of height far)) (min low (y-of height near))
                             ;; Neighboring cells differ a little up close, to show motion. Open ground comes
                             ;; in one piece, not in cells.
                             (if (and (< far 12) (or (= tile tile:road) (not (ground-tile? tile))))
                                 (let* ((middle (/ (+ near far) 2))
                                        (odd (if (odd? (+ (int (+ px (* middle rdx))) (int (+ py (* middle rdy))))) -1 1)))
                                   (flat-color tile (+ 1 (* 0.06 odd (- 1 (/ far 12)))) near))
                                 (shared-color tile 2 near))
                             rects)))
            (if last? rects (loop far rects))))))
    (define (add-face h x top cover rects)
      (let ((dist (vector-ref h 0)))
        (add-flat x top (min screen-h (y-of 0 dist) (or cover screen-h))
                  (shared-color (vector-ref h 1) (vector-ref h 2) dist) rects)))
    ;; Draws one wall, and returns its haze added to fog-rects. cover is the top of the
    ;; nearer wall that hides its foot, or #f.
    (define (draw-hit h x rdx rdy cover fog-rects)
      (let* ((hit-dist (vector-ref h 0)) (tile (vector-ref h 1)) (side (vector-ref h 2))
             (dist (max hit-dist 0.05))
             (fade (view-fade dist)))
        (if (= fade 0)
            fog-rects
            (let* (;; Sampled just short of the wall, in the open cell it faces.
                   (boost (light-boost (+ px (* (- hit-dist 0.01) rdx)) (+ py (* (- hit-dist 0.01) rdy))))
                   (line (/ focal dist))
                   (bottom (+ horizon (* eye line)))
                   (top (y-of (vector-ref h 4) dist))
                   (tx (int (* (vector-ref h 3) 32)))
                   (tx (if (or (and (= side 0) (> rdx 0)) (and (= side 1) (< rdy 0))) (- 31 tx) tx))
                   (side-shade (if (= side 1) 0.8 1.0))
                   (shade (if outside?
                              (* light side-shade)
                              (/ (* side-shade flicker) (+ 1 (* falloff dist dist)))))
                   (haze (if outside? (min 0.85 (haze-at dist range)) 0)))
              (draw-wall-column (vector-ref wall-textures tile) tx x top bottom line
                                (int (min 255 (+ (car boost) (* red shade))))
                                (int (min 255 (+ (cadr boost) (* green shade))))
                                (int (min 255 (+ (caddr boost) (* blue shade))))
                                (int (* 255 fade)))
              (when (= tile tile:house)
                (let* ((phase (+ (* 5 (int (+ px (* (+ hit-dist 0.01) rdx))))
                                 (* 3 (int (+ py (* (+ hit-dist 0.01) rdy))))))
                       (glow (window-glow light (km/time) phase)))
                  (when (> glow 0)
                    (draw-wall-column window-glow-tex tx x top bottom line
                                      255 176 72 (int (* 255 glow fade))))))
              (if (> haze 0)
                  (cons (list x top col-w (- (if cover (min cover bottom) bottom) top)
                              (car fog) (cadr fog) (caddr fog) (int (* 255 haze fade)))
                        fog-rects)
                  fog-rects)))))
    (vector-fill! flat-colors #f)
    (let loop ((c 0) (fog-rects '()))
      (if (= c columns)
          (km/draw-rects-instanced fog-rects) ; in a dungeon, only its water and mud
          (let* ((x (* c col-w))
                 (cam (- (/ (* 2 (+ x (/ col-w 2.0))) screen-w) 1))
                 (rdx (+ dx (* plx cam))) (rdy (+ dy (* ply cam))))
            ;; Far to near, so that nearer walls cover the feet of taller ones.
            ;; Roofs are drawn after every wall, but only where nothing nearer covers them.
            ;; y is where the first of hs ends on the screen.
            (let* ((hs (cast-ray w px py rdx rdy sight view-limit lowest bare))
                   (y (and (pair? hs) (top-of (car hs)))))
              (let hits ((hs hs) (y y) (behind '()) (fog-rects fog-rects))
                (if (null? hs)
                    (begin
                      (vector-set! covers c behind)
                      (loop (+ c 1) fog-rects))
                    (let* ((h (car hs)) (cover (and (pair? (cdr hs)) (top-of (cadr hs)))))
                      (hits (cdr hs) cover (cons (cons (max (end-of h) 0.05) y) behind)
                            (cond ((= (vector-ref h 2) 2) (add-top h x y rdx rdy cover fog-rects))
                                  ((and (> (vector-ref h 0) texture-limit) (< (vector-ref h 4) eye))
                                   (add-face h x y cover fog-rects))
                                  (else (draw-hit h x rdx rdy cover fog-rects)))))))))))))

;; The y at and below which something this far away is hidden in column c.
(define (cover-y c depth)
  (let loop ((cs (vector-ref covers c)) (y 1e30))
    (if (and (pair? cs) (<= (caar cs) depth))
        (loop (cdr cs) (min y (cdar cs)))
        y)))

;; Billboards: (kind x y height elevation flash windup-frac staggered? alive? harvested? frenzied?),
;; and for creatures and people their art as well. The kind of a person is 'person.

;; People breathe and, while calm, shift from foot to foot. Only the picture moves;
;; the game keeps them in place. Whole cycles per day put them exactly there at 9:00.
(define (person-billboard p)
  (let* ((b (person-body p))
         (home (person-home (person-id p)))
         (n (modulo (+ (int (cadr home)) (* 2 (int (caddr home)))) 7)) ; sets neighbors apart
         (species (person-species (person-id p)))
         (asleep? (person-asleep? game p))
         (up? (not (or asleep? (eq? (creature-frame b) 'corpse))))
         (calm? (and up? (not (person-hostile? p))))
         (t (* 2 pi (/ (- (game-hours game) 9.0) 24)))
         (sway (lambda (cycles) (if calm? (* 0.1 (sin (* cycles t))) 0)))
         (toward (atan (- (game-py game) (creature-y b)) (- (game-px game) (creature-x b))))
         (view (cond ((not up?) 'down)
                     ((> (abs (wrap-angle (- toward (person-angle p)))) (/ pi 2)) 'back)
                     (else 'front))))
    (body-billboard b 'person (if asleep? (surface-height (game-furniture game) (creature-x b) (creature-y b)) 0)
                    (sway (+ 60 (* 14 n))) (sway (+ 46 (* 10 n)))
                    (cond ((not up?) (/ (vector-ref (person-art species 'down) 2)
                                        (vector-ref (person-art species 'front) 2)))
                          (calm? (+ 1 (* 0.012 (sin (+ (* 1.7 n) (* 2 (km/time)))))))
                          (else 1.0))
                    (person-art species view))))

;; A creature or a person's body, moved by (ox, oy) and sized by stretch.
;; It is drawn z above the floor.
(define (body-billboard cr kind z ox oy stretch art)
  (let ((lean (* 0.35 (creature-lean cr))))
    (list kind
          (- (+ (creature-x cr) ox) (* lean (sin (game-angle game))))
          (+ (creature-y cr) oy (* lean (cos (game-angle game))))
          (* (creature-scale cr) stretch)
          z (creature-flash cr)
          (if (creature-winding? cr)
              (clamp (- 1.0 (/ (creature-windup cr) (max 0.05 (creature-windup-duration cr)))) 0.0 1.0)
              0.0)
          (creature-staggered? cr) (creature-alive? cr) (creature-harvested? cr) (creature-frenzied? cr)
          art)))

;; How far off the corners of the view are.
(define (view-radius) (* view-limit (sqrt (+ 1 (square plane-len)))))

(define (in-view? x y)
  (< (+ (square (- x (game-px game))) (square (- y (game-py game))))
     (square (view-radius))))

;; Whether an item is an arrow in a wall or ceiling, which is seen from behind.
(define (stuck-arrow? it)
  (and (arrow? (item-thing it))
       (> (item-z it) 0)
       (not (= (item-z it) (surface-height (game-furniture game) (item-x it) (item-y it))))))

(define (billboards)
  (append
    (map (lambda (it)
           (let* ((thing (item-thing it)) (art (and thing (not (stuck-arrow? it)) (thing-art! thing))))
             (list (or art (if thing 'arrow (item-kind it))) (item-x it) (item-y it)
                   (cond (art (* item-pixel (vector-ref art 2)))
                         (thing 0.2)
                         ((eq? (item-kind it) 'reliquary) 0.35)
                         ((eq? (item-kind it) 'gold) 0.22)
                         (else 0.3))
                   (if (or art (not thing)) (item-z it) (- (item-z it) 0.1))
                   0 0.0 #f #t #t #f)))
         (filter (lambda (it) (in-view? (item-x it) (item-y it))) (near-items game (view-radius))))
    ;; ponytail: furniture turns to face the viewer like everything else; give it sides
    ;; when the view can draw solid shapes.
    (map (lambda (f)
           (let ((art (item-art! (cons 'furniture (furnishing-kind f))
                                 (lambda () (art->texture (furnishing-art (furnishing-kind f)))))))
             (list art (furnishing-x f) (furnishing-y f) (* item-pixel (vector-ref art 2))
                   0 0 0.0 #f #t #t #f)))
         (filter (lambda (f) (in-view? (furnishing-x f) (furnishing-y f))) (game-furniture game)))
    (map person-billboard
         (filter (lambda (p) (in-view? (creature-x (person-body p)) (creature-y (person-body p))))
                 (near-people game (view-radius))))
    (map (lambda (cr)
           (let* ((frame (creature-frame cr)) (art (creature-art! (creature-kind cr) frame)))
             (body-billboard cr (creature-kind cr) 0 0 0
                             ;; Corpses lie as low as their art, at the scale of the living.
                             (cond ((eq? frame 'corpse)
                                    (/ (vector-ref art 2)
                                       (vector-ref (creature-art! (creature-kind cr) 'walk-1) 2)))
                                   ((eq? (creature-special cr) 'pounce) 0.65) ; crouched
                                   (else 1.0))
                             art)))
         (filter (lambda (cr) (in-view? (creature-x cr) (creature-y cr)))
                 (near-creatures game (view-radius))))
    (map (lambda (p) (list (projectile-kind p) (projectile-x p) (projectile-y p)
                           (if (eq? (projectile-kind p) 'gaze-orb) 0.32 0.2)
                           ;; Arrows are drawn around where they are.
                           (- (projectile-z p) (if (eq? (projectile-kind p) 'arrow) 0.1 0.15))
                           0 0.0 #f #t #t #f))
         (game-projectiles game))
    (map (lambda (st) (list 'quest-site (quest-site-x st) (quest-site-y st)
                            0.7 0 0 0.0 #f #t #t #f))
         (game-quest-sites game))
    (map (lambda (s) (list 'sconce (car s) (cadr s) 0.3 0.42 0 0.0 #f #t #t #f)) sconces)
    (let loop ((ls (game-locks game)) (acc '()))
      (if (null? ls)
          (reverse acc)
          (let* ((le (car ls))
                 (l (lock-entry-lock le)))
            (loop (cdr ls)
                  (if (not (eq? (lock-kind l) 'door))
                      (cons (list (if (eq? (lock-kind l) 'chest)
                                      (if (lock-opened? l) 'chest-open 'chest-locked)
                                      (if (lock-opened? l) 'barrel-open 'barrel))
                                  (lock-entry-x le) (lock-entry-y le)
                                  0.38 0 0 0.0 #f #t #t #f)
                            acc)
                      acc)))))
    (let loop ((ts (game-traps game)) (acc '()))
      (if (null? ts)
          (reverse acc)
          (let* ((te (car ts))
                 (tr (trap-entry-trap te)))
            (loop (cdr ts)
                  (if (and (trap-detected? tr)
                           (not (trap-disarmed? tr))
                           (not (trap-triggered? tr)))
                      (let ((sk (case (trap-kind tr)
                                  ((maw-snare) 'trap-maw-snare)
                                  ((ichor-vent) 'trap-ichor-vent)
                                  (else 'trap-whisper-eye))))
                        (cons (list sk (trap-entry-x te) (trap-entry-y te)
                                    0.24 0 0 0.0 #f #t #t #f)
                              acc))
                      acc)))))))

(define (filter keep? xs)
  (cond ((null? xs) '())
        ((keep? (car xs)) (cons (car xs) (filter keep? (cdr xs))))
        (else (filter keep? (cdr xs)))))

(define (sort-by key xs)
  (define (insert x sorted)
    (if (or (null? sorted) (>= (key x) (key (car sorted))))
        (cons x sorted)
        (cons (car sorted) (insert x (cdr sorted)))))
  (let loop ((xs xs) (acc '()))
    (if (null? xs) acc (loop (cdr xs) (insert (car xs) acc)))))

(define (draw-billboards)
  (let* ((a (game-angle game)) (dx (cos a)) (dy (sin a))
         (plx (* (- dy) plane-len)) (ply (* dx plane-len))
         (inv (/ 1.0 (- (* plx dy) (* dx ply))))
         (px (game-px game)) (py (game-py game))
         (dz (eye-z))
         (outside? (outdoors?))
         (light (if outside? (daylight) 1.0))
         (sense-range (max (game-hearing game) (if (> (game-detect-time game) 0.0) (game-detect-range game) 0)))
         (true-sight? (weapon-has-trait? (game-weapon game) 'true-sight))
         ;; Depth and offset to the side, then the billboard, for each that may be on screen.
         (placed
           (filter
             (lambda (p) (and (< 0.2 (car p) view-limit) (< (abs (cadr p)) (+ (car p) 2))))
             (map (lambda (b)
                    (let ((rx (- (cadr b) px)) (ry (- (caddr b) py)))
                      (cons (* inv (+ (* (- ply) rx) (* plx ry)))
                            (cons (* inv (- (* dy rx) (* dx ry))) b))))
                  (billboards)))))
    (for-each
      (lambda (p)
        (let ((depth (car p)) (tx (cadr p)) (b (cddr p)))
          (let* ((fade (view-fade depth))
                 (body? (> (length b) 11))
                 (creature? (and body? (not (eq? (car b) 'person))))
                 (art (cond (body? (list-ref b 11))
                            ((vector? (car b)) (car b))
                            (else (cdr (assq (car b) sprites)))))
                 (tex (vector-ref art 0)) (aw (vector-ref art 1)) (ah (vector-ref art 2))
                 (wfrac (list-ref b 6))
                 (winding? (> wfrac 0.0))
                 (staggered? (list-ref b 7))
                 (alive? (list-ref b 8))
                 (harvested? (list-ref b 9))
                 (sense-glow? (and creature? alive?
                                   (or (< depth sense-range) (and true-sight? (< depth 6.0)))))
                 (wobble (if staggered? (* 6 (sin (* 45 (km/time)))) 0))
                 (hscale (if winding? (+ 1.0 (* 0.12 wfrac)) 1.0))
                 (hpx (/ (* focal (list-ref b 3) hscale) depth))
                 (wpx (* hpx (/ aw ah)))
                 (cx (+ (* (/ screen-w 2) (+ 1 (/ tx depth))) wobble))
                 (floor-y (+ horizon (* focal (+ 0.5 dz) (/ 1.0 depth))))
                 (lift (if winding? (* 0.06 hpx) 0))
                 (top (- floor-y hpx lift (/ (* focal (list-ref b 4)) depth)))
                 (left (- cx (/ wpx 2)))
                 (base-shade (if outside? light (/ 1 (+ 1 (* (dark-falloff 0.06) depth depth)))))
                 (shade (cond (sense-glow? (max base-shade 0.85))
                              ((and creature? (not alive?) harvested?) (* 0.45 base-shade))
                              (else base-shade)))
                 (hurt? (> (list-ref b 5) 0))
                 (glow? (memq (car b) '(dart bile enemy-bile gaze-orb reliquary quest-site sconce)))
                 (pulse (+ 0.75 (* 0.25 (sin (* 7 (km/time))))))
                 (r (int (clamp (* 255 (cond (glow? 1)
                                             (winding? (max shade 0.9))
                                             (staggered? (* 0.85 shade))
                                             (sense-glow? (* 0.75 shade))
                                             ((and creature? (not alive?) (not harvested?)) (* pulse shade 1.05))
                                             (else shade)))
                                0 255)))
                 (g (int (clamp (* (cond (hurt? 80)
                                         (winding? 145)
                                         (staggered? 180)
                                         (else 255))
                                   (if glow? 1 shade))
                                0 255)))
                 (bl (int (clamp (* (cond (hurt? 80)
                                          (winding? 110)
                                          (sense-glow? 255)
                                          (staggered? 255)
                                          (outside? 255)
                                          (else 210))
                                    (if glow? 1 shade))
                                 0 255)))
                 (sconce? (eq? (car b) 'sconce))
                 (rgb (cond (sconce? (map (lambda (c) (int (* 255 c)))
                                          (light-at light-grid (cadr b) (caddr b) (km/time))))
                            ;; Combat tells keep their exact colors.
                            ((or glow? hurt? winding? staggered?) (list r g bl))
                            (else (map (lambda (c n) (int (min 255 (+ c n))))
                                       (list r g bl) (light-boost (cadr b) (caddr b)))))))
            (do ((c (max 0 (int (/ left col-w))) (+ c 1)))
                ((or (>= c columns) (> (* c col-w) (+ left wpx))))
              (let ((shown (min 1 (/ (- (cover-y c depth) top) hpx)))) ; how much, from the top down
                (when (> shown 0)
                  (let ((sx (clamp (int (* aw (/ (- (+ (* c col-w) (/ col-w 2.0)) left) wpx))) 0 (- aw 1))))
                    (km/sprite tex sx 0 1 (* shown ah) (* c col-w) top col-w (* shown hpx) 0 #f #f
                               (car rgb) (cadr rgb) (caddr rgb) (int (* 255 fade)))))))
            (when sconce?
              (let ((col (int (/ cx col-w))))
                (when (and (<= 0 col) (< col columns) (< (+ top (* 0.3 hpx)) (cover-y col depth)))
                  (for-each
                    (lambda (size alpha)
                      (km/circle cx (+ top (* 0.3 hpx)) (* size hpx)
                                 (car rgb) (cadr rgb) (caddr rgb) alpha))
                    '(0.9 0.55) '(22 34)))))
            ;; Purple eyes circling above the frenzied
            (when (list-ref b 10)
              (let ((size (clamp (* 0.05 hpx) 2 9)))
                (do ((i 0 (+ i 1))) ((= i 3))
                  (let* ((spin (+ (* 2.4 (km/time)) (* i (/ (* 2 pi) 3))))
                         (ex (+ cx (* 0.3 wpx (cos spin))))
                         (ey (+ (- top (* 0.14 hpx)) (* 0.05 hpx (sin spin))))
                         (col (int (/ ex col-w))))
                    (when (and (<= 0 col) (< col columns) (< ey (cover-y col depth)))
                      (km/circle ex ey (* 1.8 size) 140 50 200 70)
                      (km/circle ex ey size 200 120 255 200)
                      (km/circle ex ey (* 0.45 size) 30 5 45 230))))))
            ;; Windup telegraph bar above charging foes
            (when (and winding? alive? (< depth 8.0))
              (let* ((bw (clamp (* 0.55 wpx) 22 96))
                     (bx (- cx (/ bw 2)))
                     (by (- top 10)))
                (km/rect bx by bw 5 24 12 10 210)
                (km/rect bx by (* bw wfrac) 5 255 (int (* 190 (- 1.0 wfrac))) 40 255)
                (km/rect-lines bx by bw 5 1 255 210 140 230))))))
      (sort-by car placed))))

;; What the string of a bow is doing, for weapon-sprite-rows.
(define (bow-frame)
  (cond ((not (weapon-bow? (game-weapon game))) 0)
        ((game-charging? game)
         (let ((ch (game-charge game)))
           (cond ((< ch 0.25) 0) ((< ch 0.85) 1) (else 2))))
        ((> (game-swing-time game) 0.0) 3)
        (else 0)))

;; Where the weapon is drawn: (x y w h rotation), turning about its center.
(define (weapon-pose)
  (let* ((w (game-weapon game))
         (s (ui-scale))
         (p (game-swing-progress game))
         (t (- 1.0 p))
         (swinging? (> t 0.0))
         (charging? (game-charging? game))
         (blocking? (game-blocking? game))
         (block-flash? (> (game-block-time game) 0.0))
         (ch (game-charge game))
         ;; A bow is drawn up toward the crosshair, trembles while held there, and
         ;; kicks on release.
         (kind (if (weapon-bow? w) 'draw (game-strike-kind game)))
         (tremble (if (>= ch 1.0) (* 1.5 s (sin (* 23 (km/time)))) 0))
         (arc (sin (* pi p)))
         (bob (* 5 s (sin (* 4 (km/time)))))
         (base-w (* 180 s))
         (base-h (* 270 s))
         (dw (if (and swinging? (eq? kind 'thrust)) (* base-w (+ 1.0 (* 0.28 arc))) base-w))
         (dh (if (and swinging? (eq? kind 'thrust)) (* base-h (+ 1.0 (* 0.28 arc))) base-h))
         (dx (cond (blocking? (- (/ screen-w 2) (* 115 s)))
                   (charging?
                    (case kind
                      ((slash) (+ (- screen-w (* 220 s)) (* 45 s ch)))
                      ((thrust) (- (- screen-w (* 220 s)) (* 18 s ch)))
                      ((draw) (- (- screen-w (* 255 s)) (* 90 s ch)))
                      (else (- screen-w (* 230 s)))))
                   (swinging?
                    (case kind
                      ((slash) (- (- screen-w (* 170 s)) (* 470 s p)))
                      ((thrust) (- (- screen-w (* 220 s)) (* 160 s arc)))
                      ((draw) (- (- screen-w (* 255 s)) (* 90 s t)))
                      (else (- (- screen-w (* 225 s)) (* 120 s arc)))))
                   (else (- screen-w (* 255 s)))))
         (dy (cond (blocking? (+ (- screen-h (* 245 s)) (* 8 s (if block-flash? 1 0))))
                   (charging?
                    (case kind
                      ((chop) (- (- screen-h (* 260 s)) (* 55 s ch)))
                      ((thrust) (+ (- screen-h (* 240 s)) (* 38 s ch)))
                      ((draw) (+ (- (- screen-h (* 250 s)) (* 20 s ch)) tremble))
                      (else (- screen-h (* 240 s)))))
                   (swinging?
                    (case kind
                      ((chop) (+ (- screen-h (* 310 s)) (* 185 s p)))
                      ((slash) (+ (- screen-h (* 255 s)) (* 55 s arc)))
                      ((draw) (- (- screen-h (* 250 s)) (* 20 s t) (* 14 s arc)))
                      (else (- (- screen-h (* 245 s)) (* 75 s arc)))))
                   (else (+ (- screen-h (* 250 s)) bob))))
         (rot (cond (blocking? -1.05)
                    (charging?
                     (case kind
                       ((chop) (* 0.35 ch))
                       ((slash) (* 0.65 ch))
                       ((draw) (lerp -0.14 0.0 ch))
                       (else -0.25)))
                    (swinging?
                     (case kind
                       ((chop) (lerp 0.45 -0.85 p))
                       ((slash) (lerp 0.85 -1.15 p))
                       ((draw) (lerp 0.0 -0.14 p))
                       (else -0.32)))
                    (else -0.14)))
         ;; A melee swing is drawn aside so that its tip meets the crosshair at contact.
         (pull (if (and swinging? (not blocking?) (not (eq? kind 'draw))) arc 0))
         (tip (* dh (if (eq? (weapon-skill w) 'short-blade) 1/3 1/2)))
         (tip-x (+ dx (/ dw 2) (* tip (sin rot))))
         (tip-y (- (+ dy (/ dh 2)) (* tip (cos rot))))
         (stride (sin (* 2 pi (game-stride game))))
         (sway (* s (- 1 pull))))
    (list (+ dx (* pull (- (/ screen-w 2) tip-x))
             (* sway (+ turn-sway (* 8 (game-pace game) stride))))
          (+ dy (* pull (- (crosshair-y) tip-y)) (* sway 6 (game-pace game) (abs stride))
             (* 220 s (fall-amount)))
          dw dh rot)))

;; First-person weapon rendered from (weapon-sprite-rows (game-weapon game)).
(define (draw-weapon)
  (let* ((w (game-weapon game))
         (s (ui-scale))
         (pose (weapon-pose))
         (charging? (game-charging? game))
         (ch (game-charge game))
         (block-flash? (> (game-block-time game) 0.0))
         (alpha (if (> (game-veil-time game) 0.0) 145 255))
         (tint-r (if block-flash? 255 255))
         (tint-g (if block-flash? 245 255))
         (tint-b (if block-flash? 150 255)))
    (km/sprite (weapon-tex! w (game-weapon-frames game (km/time)) (bow-frame))
               0 0 16 24 (list-ref pose 0) (list-ref pose 1) (list-ref pose 2) (list-ref pose 3)
               (list-ref pose 4) #f #f tint-r tint-g tint-b alpha)
    ;; Charge gauge below the crosshair while holding attack.
    (when charging?
      (let* ((gw (* 120 s)) (gh (* 7 s))
             (gx (- (/ screen-w 2) (/ gw 2)))
             (gy (+ (crosshair-y) (* 44 s))))
        (km/rect gx gy gw gh 24 18 14 210)
        (km/rect gx gy (* gw ch) gh
                 (int (lerp 210 255 ch)) (int (lerp 180 75 ch)) 45 255)
        (km/rect-lines gx gy gw gh 1 220 190 140 230)))))

;; HUD

(define (text str x y scale r g b a)
  (km/text str x y scale r g b a))

(define (text-center str y scale r g b a)
  (text str (floor (/ (- screen-w (* 6 scale (string-length str))) 2)) y scale r g b a))

(define (bar x y bw bh value max-value r g b)
  (km/rect x y bw bh 20 18 16 200)
  (km/rect x y (* bw (clamp (/ value (max 1 max-value)) 0 1)) bh r g b 255)
  (km/rect-lines x y bw bh 1 200 180 140 200))

(define (draw-compass)
  (let* ((s (ui-scale))
         (cw (* 240 s))
         (cx (/ screen-w 2))
         (x0 (- cx (/ cw 2)))
         (y0 (* 8 s))
         (ch (* 18 s)))
    (km/rect x0 y0 cw ch 20 16 14 170)
    (km/rect-lines x0 y0 cw ch 1 200 170 120 200)
    (km/push-clip x0 y0 cw ch)
    (for-each
      (lambda (mark)
        (let ((rel (wrap-angle (- (cdr mark) (game-angle game)))))
          (when (< (abs rel) 1.7)
            (let ((x (+ cx (* rel (/ (* cw 0.5) 1.6)))))
              (if (string? (car mark))
                  (text (car mark) (- x (* 4 s)) (+ y0 (* 4 s)) (* 1.5 s) 240 210 150 255)
                  (km/rect x (+ y0 (* 12 s)) 1 (* 5 s) 200 170 120 200))))))
      (append (list (cons "N" (* -0.5 pi)) (cons "E" 0) (cons "S" (* 0.5 pi)) (cons "W" pi))
              (map (lambda (i) (cons #f (* i 0.25 pi))) '(-3 -1 1 3))))
    (km/pop-clip)))

;; While a leap charges: how far it goes now, and the farthest it can.
(define (draw-leap-meter)
  (let ((charge (game-leap-charge game)))
    (when (> charge 0)
      (let* ((s (ui-scale)) (w (* 200 s)) (y (+ (crosshair-y) (* 60 s)))
             (tiles (lambda (n) (number->string (int (round n))))))
        (bar (/ (- screen-w w) 2) y w (* 8 s) charge 1 130 (if (= charge 1) 235 190) 235)
        (text-center (string-append "LEAP  " (tiles (game-leap-distance game)) " of "
                                    (tiles (game-leap-farthest game)) " tiles")
                     (+ y (* 12 s)) (* 1.3 s) 215 240 250 255)))))

;; Name, health, and condition of the creature or person under the crosshair.
(define (draw-nameplate)
  (let ((cr (game-target game)))
    (when cr
      (let* ((s (ui-scale))
             (pw (* 200 s))
             (x (/ (- screen-w pw) 2))
             (y (* 30 s))
             (badges (append (if (creature-down? cr) '("DOWN") '())
                             (if (game-asleep? game cr) '("ASLEEP") '())
                             (if (creature-staggered? cr) '("STAGGERED") '())
                             (if (creature-frenzied? cr) '("FRENZIED") '())
                             (if (creature-winding? cr) '("WINDING") '()))))
        (km/rect x y pw (* (if (null? badges) 30 43) s) 20 16 14 200)
        (text-center (creature-name cr) (+ y (* 4 s)) (* 1.3 s) 245 220 180 255)
        (bar (+ x (* 8 s)) (+ y (* 18 s)) (- pw (* 16 s)) (* 7 s)
             (creature-hp cr) (creature-max-hp cr) 200 50 40)
        (unless (null? badges)
          (text-center (join badges) (+ y (* 30 s)) (* 1.0 s) 255 190 90 255))))))

(define (callout-color kind)
  (case kind
    ((crit) '(255 120 50))
    ((dodge) '(190 215 200))
    ((block) '(150 205 255))
    ((stagger) '(255 225 90))
    ((knockdown) '(255 170 60))
    ((leech) '(130 240 140))
    ((unseen) '(200 160 255))
    (else '(255 245 220))))

;; Callouts drift up from the reticle as they fade, the newest lowest.
(define (draw-callouts)
  (let ((s (ui-scale)))
    (let loop ((cs (game-callouts game)) (i 0))
      (when (pair? cs)
        (let* ((left (clamp (/ (callout-time (car cs)) callout-duration) 0 1))
               (y (- (crosshair-y) (* s (+ 32 (* 17 i) (* 18 (- 1 left))))))
               (alpha (int (* 255 left)))
               (rgb (callout-color (callout-kind (car cs))))
               (str (callout-text (car cs))))
          (text-center str (+ y (* 2 s)) (* 2 s) 0 0 0 alpha)
          (text-center str y (* 2 s) (car rgb) (cadr rgb) (caddr rgb) alpha))
        (loop (cdr cs) (+ i 1))))))

(define (draw-messages)
  (let ((s (ui-scale)))
    (let loop ((ms (reverse (let take ((ms (game-messages game)) (n 5))
                              (if (or (null? ms) (= n 0)) '() (cons (car ms) (take (cdr ms) (- n 1)))))))
               (y (* 36 s)))
      (when (pair? ms)
        (let ((alpha (int (* 255 (clamp (cdar ms) 0 1)))))
          (text (caar ms) (+ (* 12 s) 1) (+ y 1) (* 1.5 s) 0 0 0 alpha)
          (text (caar ms) (* 12 s) y (* 1.5 s) 240 225 190 alpha))
        (loop (cdr ms) (+ y (* 16 s)))))))

(define (draw-buff-badges)
  (let* ((s (ui-scale))
         (x (* 14 s))
         (y (* 124 s))
         (step (* 15 s)))
    (when (game-sneaking? game)
      (if (game-seen? game)
          (text "Sneaking: seen" x y (* 1.2 s) 255 150 110 235)
          (text "Sneaking: hidden" x y (* 1.2 s) 170 200 190 235))
      (set! y (+ y step)))
    (when (> (game-vault-time game) 0.0)
      (text (string-append "Vault " (number->string (int (ceiling (game-vault-time game)))) "s")
            x y (* 1.2 s) 180 230 255 235)
      (set! y (+ y step)))
    (when (> (game-detect-time game) 0.0)
      (text (string-append "Detect Horrors " (number->string (int (ceiling (game-detect-time game)))) "s")
            x y (* 1.2 s) 150 255 190 235)
      (set! y (+ y step)))
    (when (> (game-veil-time game) 0.0)
      (text (string-append "Whisper-Veil " (number->string (int (ceiling (game-veil-time game)))) "s")
            x y (* 1.2 s) 210 180 255 235)
      (set! y (+ y step)))
    (when (> (game-shield-time game) 0.0)
      (text (string-append "Shield +" (number->string (game-shield-bonus game))
                           " " (number->string (int (ceiling (game-shield-time game)))) "s")
            x y (* 1.2 s) 170 220 255 235)
      (set! y (+ y step)))
    (when (> (game-fortify-time game) 0.0)
      (text (string-append "Fortify +" (number->string (game-fortify-bonus game))
                           " " (number->string (int (ceiling (game-fortify-time game)))) "s")
            x y (* 1.2 s) 255 190 120 235)
      (set! y (+ y step)))
    (when (and (> (game-side-effect-time game) 0.0) (game-active-side-effect game))
      (text (string-append (title-case (game-active-side-effect game))
                           " " (number->string (int (ceiling (game-side-effect-time game)))) "s")
            x y (* 1.2 s) 235 140 200 235)
      (set! y (+ y step)))
    (when (> (game-beckon-time game) 0.0)
      (text (string-append "Beckon Hand " (number->string (int (ceiling (game-beckon-time game)))) "s")
            x y (* 1.2 s) 170 235 245 235)
      (set! y (+ y step)))
    (when (> (game-feather-time game) 0.0)
      (text (string-append "Feather " (number->string (int (ceiling (game-feather-time game)))) "s")
            x y (* 1.2 s) 205 245 190 235)
      (set! y (+ y step)))
    (when (> (game-swift-time game) 0.0)
      (text (string-append "Fortify Speed " (number->string (int (ceiling (game-swift-time game)))) "s")
            x y (* 1.2 s) 255 225 150 235)
      (set! y (+ y step)))
    (when (and (> (game-trap-status-time game) 0.0) (game-trap-status game))
      (text (string-append (title-case (game-trap-status game))
                           " " (number->string (int (ceiling (game-trap-status-time game)))) "s")
            x y (* 1.2 s) 255 120 110 245)
      (set! y (+ y step)))
    (when (game-blocking? game)
      (text "BLOCKING" x y (* 1.2 s) 255 225 120 245))))

(define (draw-hud)
  (let* ((c (game-character game))
         (s (ui-scale))
         (bw (* 160 s))
         (bh (* 10 s))
         (x (* 16 s))
         (by (- screen-h (* 54 s))))
    (bar x by bw bh (character-health c) (max-health c) 200 40 40)
    (bar x (+ by (* 14 s)) bw bh (character-magicka c) (max-magicka c) 50 80 210)
    (bar x (+ by (* 28 s)) bw bh (character-fatigue c) (max-fatigue c) 50 170 70)
    (text (string-append (number->string (character-health c)) "/" (number->string (max-health c)))
          (+ x bw (* 6 s)) (- by 1) (* 1.2 s) 230 200 190 220)
    (text (string-append (number->string (int (character-magicka c))) "/" (number->string (max-magicka c)))
          (+ x bw (* 6 s)) (+ by (* 13 s)) (* 1.2 s) 190 200 240 220)
    (text (string-append "Potions: " (number->string (game-potions game))
                         "  Brews: " (number->string (length (game-brewed-potions game)))
                         "  Marks: " (number->string (character-gold c))
                         "  Organs: " (number->string (length (game-organs game)))
                         "  AR: " (number->string (int (round (game-total-armor-rating game)))))
          x (- by (* 18 s)) (* 1.15 s) 230 210 160 220)
    (let* ((w (game-weapon game))
           (sp (game-active-spell game))
           (wline (string-append (weapon-name w) " [" (title-case (game-strike-kind game)) "]"
                                 (if (weapon-bow? w) (string-append "  " (arrow-line)) "")))
           (sline (string-append "[" (number->string (+ 1 (game-spell-index game))) "] "
                                 (magic-spell-name sp)
                                 " (" (number->string (game-spell-cost game sp)) "M "
                                 (number->string (game-cast-chance game sp)) "%)")))
      (text wline x (- by (* 34 s)) (* 1.15 s) 225 205 165 220)
      (text-center sline (- screen-h (* 32 s)) (* 1.2 s) 160 215 245 235)))
  (let* ((s (ui-scale))
         (loc-label (if (> (dungeon-depth) 0)
                        (string-append (game-place-name game)
                                       " (Depth " (number->string (dungeon-depth)) ")")
                        (string-append (game-place-name game)
                                       (if (game-quarter game) (string-append ", " (game-quarter game)) ""))))
         (where (string-append loc-label "   " (hours->clock (game-hours game)))))
    (text where (- screen-w (* 12 s) (* 6 (* 1.2 s) (string-length where)))
          (- screen-h (* 32 s)) (* 1.2 s) 230 210 160 220)
    (when (mixer-muted? audio-mixer)
      (let ((mb "[MUTED]"))
        (text mb (- screen-w (* 12 s) (* 6 (* 1.2 s) (string-length mb)))
              (* 12 s) (* 1.2 s) 245 140 120 240))))
  (draw-compass)
  (let ((s (ui-scale)))
    (km/rect (- (/ screen-w 2) 1) (- (crosshair-y) (* 6 s)) 2 (* 12 s) 255 240 210 160)
    (km/rect (- (/ screen-w 2) (* 6 s)) (- (crosshair-y) 1) (* 12 s) 2 255 240 210 160)
    (let ((prompt (game-prompt game)) (detail (game-prompt-detail game)))
      (when prompt (text-center prompt (+ (crosshair-y) (* 20 s)) (* 1.5 s) 255 235 180 255))
      (when detail (text-center detail (+ (crosshair-y) (* 38 s)) (* 1.15 s) 215 205 175 255))))
  (when (game-down? game)
    (text-center "KNOCKED DOWN" (* 0.36 screen-h) (* 3 (ui-scale)) 255 170 60 255))
  (draw-leap-meter)
  (draw-callouts)
  (draw-messages)
  (draw-nameplate)
  (draw-buff-badges)
  (when (game-show-map? game) (draw-automap)))

;; The automap. A map too large to fit is drawn tile by tile around the player, or from
;; further out as a picture with a pixel for each block of tiles.

(define map-ground '(170 150 115 255))
(define map-wall '(70 58 45 255))
(define map-tiles 55) ; across the automap, zoomed all the way in

(define map-zoom 0) ; index into map-spans

;; How many tiles the automap can show across, from the closest view to the whole map.
(define (map-spans w)
  (let ((whole (max (world-w w) (world-h w))))
    (let loop ((span map-tiles))
      (cond ((<= whole span) (list whole))
            ((< (* 2 span) whole) (cons span (loop (* 4 span))))
            (else (list whole))))))

(define (map-span w)
  (let ((spans (map-spans w)))
    (list-ref spans (min map-zoom (- (length spans) 1)))))

(define (zoom-map! delta)
  (when (and (eq? (game-state game) 'explore) (game-show-map? game))
    (set! map-zoom (clamp (+ (min map-zoom (- (length (map-spans (game-world game))) 1)) delta)
                          0 (- (length (map-spans (game-world game))) 1)))))

;; The pictures of map-world, as (tiles to a pixel . texture). They are painted once,
;; and then only around the player.
(define map-world #f)
(define map-textures '())
(define map-x 0) ; where the player was when last painted
(define map-y 0)
(define fine-block 4)
(define coarse-block 16)

;; What the size x size block of tiles at column bx and row by looks like, or #f if unexplored.
;; ponytail: looks at one tile in 16, which no trail slips between, but a lone thin wall can.
(define (block-color w size bx by)
  (let* ((ww (world-w w)) (row (* size by ww))
         (n (tally-rows (world-explored w) (world-tiles w) ww
                        (+ row (* 2 ww) (* size bx) 2)
                        (min (+ row (* size ww)) (* ww (world-h w)))
                        (- (min size (- ww (* size bx))) 2) 0)))
    (cond ((= n 0) #f)
          ((> (* 2 (quotient n 256)) (modulo n 256)) map-wall)
          (else map-ground))))

;; The explored tiles looked at, plus 256 for each that is a wall, in the rows of a block
;; whose first tile is i. These two are loops of their own because the runtime compiles
;; such loops well, and a large map has hundreds of thousands of blocks.
(define (tally-rows explored tiles ww i end width n)
  (if (< i end)
      (tally-rows explored tiles ww (+ i (* fine-block ww)) end width
                  (tally-row explored tiles i (+ i width) n))
      n))

(define (tally-row explored tiles i end n)
  (cond ((>= i end) n)
        ((= 0 (bytevector-u8-ref explored i)) (tally-row explored tiles (+ i fine-block) end n))
        ((ground-tile? (bytevector-u8-ref tiles i)) (tally-row explored tiles (+ i fine-block) end (+ n 1)))
        (else (tally-row explored tiles (+ i fine-block) end (+ n 257)))))

;; Paints the blocks that hold tiles from (x0, y0) to (x1, y1).
(define (paint-map! x0 y0 x1 y1)
  (let ((w map-world))
    (for-each
      (lambda (entry)
        (let* ((size (car entry))
               (bx0 (quotient (max x0 0) size)) (bx1 (quotient (min x1 (- (world-w w) 1)) size))
               (by1 (quotient (min y1 (- (world-h w) 1)) size)))
          (let rows ((by (quotient (max y0 0) size)))
            (when (<= by by1)
              (paint-blocks! w (cdr entry) size bx0 bx1 by)
              (rows (+ by 1))))))
      map-textures)))

(define (paint-blocks! w tex size bx bx1 by)
  (when (<= bx bx1)
    (let ((c (block-color w size bx by)))
      (if c
          (km/texture-set-pixel! tex bx by (car c) (cadr c) (caddr c) 255)
          (km/texture-set-pixel! tex bx by 0 0 0 0)))
    (paint-blocks! w tex size (+ bx 1) bx1 by)))

(define (sync-map!)
  (let ((w (game-world game)) (x (int (game-px game))) (y (int (game-py game))))
    (when (pair? (cdr (map-spans w)))
      (cond
        ((not (eq? w map-world))
         ;; Textures cannot be freed, so a map of the same size reuses them.
         (unless (and map-world (= (world-w w) (world-w map-world)) (= (world-h w) (world-h map-world)))
           (set! map-textures
             (map (lambda (size)
                    (cons size (km/create-texture (quotient (+ (world-w w) (- size 1)) size)
                                                  (quotient (+ (world-h w) (- size 1)) size)
                                                  "nearest")))
                  (list fine-block coarse-block))))
         (set! map-world w)
         (paint-map! 0 0 (world-w w) (world-h w)))
        ((not (and (= x map-x) (= y map-y)))
         (paint-map! (- x 3) (- y 3) (+ x 3) (+ y 3)))) ; as far as explore! reaches
      (set! map-x x)
      (set! map-y y))))

(define (draw-automap)
  (let* ((s (ui-scale))
         (w (game-world game)) (ww (world-w w)) (wh (world-h w))
         (map-max (* 220 s))
         (span (map-span w))
         (picture ; and how many tiles each of its pixels covers, or #f to draw tile by tile
           (and (> span map-tiles)
                (assv (if (> span (* 8 map-tiles)) coarse-block fine-block) map-textures)))
         (cell (if picture (/ map-max span) (max (* 4 s) (floor (/ map-max span)))))
         ;; The part shown: all of a map that fits, else what surrounds the player.
         (shown-w (min ww span)) (shown-h (min wh span))
         (corner (lambda (at shown size)
                   (let ((c (clamp (- (int at) (quotient shown 2)) 0 (- size shown))))
                     (if picture (- c (modulo c (car picture))) c))))
         (x1 (corner (game-px game) shown-w ww))
         (y1 (corner (game-py game) shown-h wh))
         (left (- screen-w (* 20 s) (* cell shown-w))) (top (* 40 s))
         ;; Where the map's own corner would be.
         (x0 (- left (* x1 cell))) (y0 (- top (* y1 cell)))
         (detect? (> (game-detect-time game) 0.0))
         (sense-range (max (game-hearing game) (if detect? (game-detect-range game) 0)))
         (true-sight? (weapon-has-trait? (game-weapon game) 'true-sight)))
    (define (shown? x y)
      (and (<= x1 x) (< x (+ x1 shown-w)) (<= y1 y) (< y (+ y1 shown-h))))
    (define (color-at x y)
      (and (explored? w x y)
           (let ((t (tile-at w x y)))
             (cond ((= t tile:road) '(215 190 140 255))
                   ((= t tile:water) '(95 130 150 255))
                   ((= t tile:lava) '(225 95 35 255))
                   ((ground-tile? t) map-ground)
                   ((or (= t tile:door) (= t tile:house-door) (= t tile:stairs)) '(230 140 40 255))
                   ((= t tile:stairs-down) '(70 215 225 255))
                   ((= t tile:locked-door) '(235 195 60 255))
                   ((and (= t tile:secret) detect?) '(180 105 235 255))
                   (else map-wall)))))
    (km/rect (- left 6) (- top 6) (+ 12 (* cell shown-w)) (+ 12 (* cell shown-h)) 30 24 18 220)
    (km/rect-lines (- left 6) (- top 6) (+ 12 (* cell shown-w)) (+ 12 (* cell shown-h)) 1 200 170 120 220)
    (let ((label (if (> (dungeon-depth) 0)
                     (string-append (game-place-name game)
                                    " (D" (number->string (dungeon-depth)) ")")
                     (string-append (game-place-name game) (if (pair? (cdr (map-spans w))) "   - = zoom" "")))))
      (text label (- left 4) (- top (* 16 s)) (* 1.0 s) 235 215 170 235))
    (if picture
        (let ((n (car picture)))
          (km/sprite (cdr picture) (/ x1 n) (/ y1 n) (/ shown-w n) (/ shown-h n)
                     left top (* cell shown-w) (* cell shown-h) 0 #f #f 255 255 255 255))
        (km/draw-rects-instanced
          (let rows ((y y1) (acc '()))
            (if (= y (+ y1 shown-h))
                acc
                ;; Neighbors of one color share a rectangle, which starts at x-from.
                (let cells ((x x1) (x-from x1) (run #f) (acc acc))
                  (let ((c (and (< x (+ x1 shown-w)) (color-at x y))))
                    (if (and (eq? c run) (< x (+ x1 shown-w)))
                        (cells (+ x 1) x-from run acc)
                        (let ((acc (if run
                                       (cons (append (list (+ x0 (* x-from cell)) (+ y0 (* y cell))
                                                          (* (- x x-from) cell) cell)
                                                    run)
                                             acc)
                                       acc)))
                          (if (< x (+ x1 shown-w))
                              (cells (+ x 1) x c acc)
                              (rows (+ y 1) acc))))))))))
    ;; Places outdoors that the player has found. Names fit only on a close view.
    (when (outdoors?)
      (km/push-clip left top (* cell shown-w) (* cell shown-h))
      (for-each
        (lambda (e)
          (when (shown? (entity-x e) (entity-y e))
            (let ((x (+ x0 (* cell (entity-x e)))) (y (+ y0 (* cell (entity-y e)))) (r (* 3 s)))
              (km/rect (- x r 1) (- y r 1) (+ 2 (* 2 r)) (+ 2 (* 2 r)) 30 24 18 255)
              (km/rect (- x r) (- y r) (* 2 r) (* 2 r) 120 215 235 255)
              (unless picture
                (text (entity-prop e 'name) (+ x (* 6 s)) (- y (* 5 s)) (* 0.85 s) 215 240 245 255)))))
        (game-found-places game))
      (km/pop-clip))
    ;; Explored chests and barrels not yet opened, and detected active traps
    (for-each
      (lambda (le)
        (let ((l (lock-entry-lock le)))
          (when (and (not (eq? (lock-kind l) 'door))
                     (not (lock-opened? l))
                     (shown? (lock-entry-x le) (lock-entry-y le))
                     (explored? w (int (lock-entry-x le)) (int (lock-entry-y le))))
            (km/rect (+ x0 (* cell (lock-entry-x le)) -2)
                     (+ y0 (* cell (lock-entry-y le)) -2)
                     4 4 245 205 60 255))))
      (game-locks game))
    (for-each
      (lambda (te)
        (let ((tr (trap-entry-trap te)))
          (when (and (trap-detected? tr)
                     (not (trap-disarmed? tr))
                     (not (trap-triggered? tr))
                     (shown? (trap-entry-x te) (trap-entry-y te)))
            (km/circle (+ x0 (* cell (trap-entry-x te)))
                       (+ y0 (* cell (trap-entry-y te)))
                       (max 2.0 (* 0.35 cell))
                       255 110 60 245))))
      (game-traps game))
    ;; Creatures heard by keen ears, or shown by Detect Horrors or true-sight
    (when (or (> sense-range 0) true-sight?)
      (for-each
        (lambda (cr)
          (when (and (creature-alive? cr) (shown? (creature-x cr) (creature-y cr)))
            (let* ((dx (- (creature-x cr) (game-px game)))
                   (dy (- (creature-y cr) (game-py game)))
                   (dist (sqrt (+ (* dx dx) (* dy dy)))))
              (when (or (<= dist sense-range)
                        (and true-sight? (<= dist 10.0)))
                (km/circle (+ x0 (* cell (creature-x cr)))
                           (+ y0 (* cell (creature-y cr)))
                           (max 2.5 (* 0.4 cell))
                           255 95 220 240)))))
        (near-creatures game (max 10.0 sense-range))))
    (let ((px (+ x0 (* cell (game-px game)))) (py (+ y0 (* cell (game-py game))))
          (a (game-angle game)))
      (km/triangle (+ px (* 6 (cos a))) (+ py (* 6 (sin a)))
                   (+ px (* 4 (cos (+ a 2.4)))) (+ py (* 4 (sin (+ a 2.4))))
                   (+ px (* 4 (cos (- a 2.4)))) (+ py (* 4 (sin (- a 2.4))))
                   255 60 40))))

(define (draw-key-hints)
  (let ((s (ui-scale)))
    (text-center "WASD move  SHIFT sprint  Z sneak  SPACE jump/leap  CLICK attack  B block  T arrow  1-9/0/[] spell  F cast  E use  I inv  M map  J journal  C self  O save  L load  V mute  ~ console"
                 (- screen-h (* 14 s)) (* 0.85 s) 180 160 130 200)))

;; The world view

(define (draw-world)
  (sync-lights!)
  (sync-land!)
  (sync-map!)
  (if (outdoors?)
      (let* ((light (daylight)) (fog (map int (sky-horizon light))))
        (km/clear (car fog) (cadr fog) (caddr fog)) ; past where the land ends
        (gradient 0 horizon (sky-top light) (sky-horizon light) 16)
        (draw-volcano light)
        (draw-land light)
        (draw-town-floor light))
      (let ((d (dungeon-depth)))
        (cond ((>= d 3)
               (gradient 0 horizon '(12 14 24) '(3 4 8) 10))
              ((= d 2)
               (gradient 0 horizon '(14 20 18) '(4 6 6) 10))
              (else
               (gradient 0 horizon '(22 18 16) '(6 5 5) 10)))
        (draw-crypt-floor d)))
  (draw-walls)
  (draw-billboards)
  (when (outdoors?) (draw-ash (daylight))))

;; Panels

(define (panel x y w h title)
  (let ((s (ui-scale)))
    (km/rect x y w h 28 22 18 235)
    (km/rect-lines x y w h 2 200 170 120 255)
    (km/rect x y w (* 24 s) 70 50 34 255)
    (text title (+ x (* 10 s)) (+ y (* 6 s)) (* 1.5 s) 245 225 180 255)))

;; Shows which part of a list longer than its window is on screen.
(define (draw-scrollbar x y h . window) ; (count first end), or the open list's
  (let* ((win (if (pair? window) (car window) (cons (cadr (menu-list game)) (cdr (menu-window game)))))
         (n (car win)) (shown (- (caddr win) (cadr win))) (s (ui-scale)))
    (when (< shown n)
      (km/rect x y (* 4 s) h 60 48 36 90)
      (km/rect x (+ y (* h (/ (cadr win) n))) (* 4 s) (* h (/ shown n)) 165 120 65 255))))

;; Beside the rows of a bench, shop, or inventory tab.
(define (draw-row-scrollbar)
  (when (menu-list game)
    (let ((r (menu-row-rect game screen-w screen-h 0))
          (last (menu-row-rect game screen-w screen-h (- (caddr (menu-list game)) 1))))
      (draw-scrollbar (+ (car r) (caddr r) (* 4 (ui-scale))) (cadr r)
                      (- (+ (cadr last) (cadddr last)) (cadr r))))))

;; Lights the row, tab, or button a click would act on.
(define (hover-box r)
  (km/rect (car r) (cadr r) (caddr r) (cadddr r) 255 225 150 36)
  (km/rect-lines (car r) (cadr r) (caddr r) (cadddr r) (* 2 (ui-scale)) 255 225 150 255))

;; Every labeled target of the open menu; the open tab is lit.
(define (draw-buttons)
  (let ((s (ui-scale))
        (open-tab (list 'tab (if (memq (game-state game) '(graft chest))
                                 (game-graft-tab game)
                                 (game-inv-tab game)))))
    (for-each
      (lambda (t)
        (when (target-label t)
          (let* ((r (target-rect t)) (label (target-label t))
                 (x (car r)) (y (cadr r)) (w (caddr r)) (h (cadddr r))
                 (lit? (or (not (eq? (car (target-action t)) 'tab))
                           (equal? (target-action t) open-tab))))
            (km/rect x y w h (if lit? 110 42) (if lit? 80 34) (if lit? 50 28) 255)
            (km/rect-lines x y w h 1 200 170 120 255)
            (text label (+ x (/ (- w (* 6.9 s (string-length label))) 2)) (+ y (/ (- h (* 9 s)) 2))
                  (* 1.15 s) 245 225 180 255))))
      (menu-targets game screen-w screen-h))))

(define (draw-row-box r sel?)
  (km/rect (car r) (cadr r) (caddr r) (cadddr r)
           (if sel? 88 38) (if sel? 64 30) (if sel? 42 24) 245)
  (km/rect-lines (car r) (cadr r) (caddr r) (cadddr r) (if sel? 2 1) 200 170 120 255))

(define (draw-lines lines x y scale r g b)
  (let loop ((ls lines) (y y))
    (when (pair? ls)
      (text (car ls) x y scale r g b 255)
      (loop (cdr ls) (+ y (* 11 scale))))))

(define (fmt-wt weight)
  (let ((v (/ (round (* 100 weight)) 100)))
    (if (= v (floor v))
        (number->string (int v))
        (number->string (inexact v)))))

(define (clip-str str max-len)
  (if (<= (string-length str) max-len)
      str
      (string-append (substring str 0 (max 1 (- max-len 2))) "..")))

(define (format-effect-list effs)
  (if (null? effs)
      "None"
      (join (map (lambda (e)
                   (string-append (title-case (car e)) " " (number->string (cadr e))))
                 effs))))

;; The marks on the table, between the buttons that change them.
(define (draw-offer)
  (when (game-offer game)
    (let* ((s (ui-scale)) (r (offer-text-rect game screen-w screen-h))
           (str (string-append (number->string (game-offer game)) " mk")))
      (text str (+ (car r) (/ (- (caddr r) (* 6.9 s (string-length str))) 2)) (+ (cadr r) (* 7 s))
            (* 1.15 s) 245 215 130 255))))

;; What was last said in a shop, over the panel. Menus stop the clock, so only a
;; message from this menu still has all of its time.
(define (draw-shop-message)
  (let ((ms (game-messages game)) (p (menu-panel game screen-w screen-h)) (s (ui-scale)))
    (when (and (pair? ms) (= (cdar ms) 6.0))
      (km/rect (car p) (- (cadr p) (* 24 s)) (caddr p) (* 22 s) 20 16 14 220)
      (text-center (caar ms) (- (cadr p) (* 18 s)) (* 1.4 s) 245 225 180 255))))

(define (draw-dialogue)
  (let* ((s (ui-scale))
         (npc (game-dialogue-npc game))
         (fid (npc-faction npc))
         (header (string-append
                   (npc-title npc)
                   (if fid
                       (string-append "  |  " (faction-name (find-faction fid))
                                      " (" (faction-title (game-factions game) fid) ")")
                       "")
                   "  |  Disp " (number->string (game-disposition game npc))
                   "  |  Marks " (number->string (character-gold (game-character game)))))
         (ts (game-current-dialogue-topics game))
         (n (length ts))
         (win (menu-window game))
         (sel (car win)) (start (cadr win)) (end (caddr win))
         (p (menu-panel game screen-w screen-h))
         (px (car p)) (py (cadr p)) (pw (caddr p)) (ph (cadddr p))
         (tx (+ px (* 490 s))) (tw (* 314 s)))
    (panel px py pw ph (string-append (npc-title npc) header))
    (for-each
      (lambda (seg)
        (let* ((r (car seg)) (kind (caddr seg))
               (rgb (cond ((eq? kind 'asked) '(245 200 120)) (kind '(130 190 255)) (else '(230 215 185)))))
          (text (cadr seg) (car r) (+ (cadr r) (* 2 s)) (* 1.45 s) (car rgb) (cadr rgb) (caddr rgb) 255)))
      (transcript-segments game screen-w screen-h))
    (draw-scrollbar (+ px (* 480 s)) (+ py (* 38 s)) (* 336 s) (transcript-window game))
    (km/rect tx (+ py (* 32 s)) tw (* 334 s) 40 32 26 255)
    (km/rect-lines tx (+ py (* 32 s)) tw (* 334 s) 1 130 105 75 220)
    (when (> start 0)
      (text "^ more topics" (+ tx (* 10 s)) (+ py (* 36 s)) (* 0.95 s) 185 170 140 220))
    (let loop ((i start))
      (when (< i end)
        (let* ((entry (list-ref ts i))
               (id (car entry))
               (label (clip-str (cdr entry) 45))
               (r (menu-row-rect game screen-w screen-h (- i start)))
               (y (+ (cadr r) (* 4 s)))
               (action? (or (and (pair? id) (not (eq? (car id) 'faction-topic)))
                            (service? id))))
          (when (= i sel)
            (km/rect (car r) (cadr r) (caddr r) (cadddr r) 110 80 50 255))
          (text label (+ tx (* 10 s)) y (* 1.05 s)
                (if action? 245 140)
                (if action? 215 175)
                (if action? 130 235)
                255))
        (loop (+ i 1))))
    (when (< end n)
      (text "v more topics" (+ tx (* 10 s)) (+ py (* 348 s)) (* 0.95 s) 185 170 140 220))
    (draw-offer)
    (text (if (game-offer game)
              "W/S choose a topic   A/D offer   ENTER ask   ESC goodbye"
              "W/S choose a topic   ENTER ask   ESC goodbye")
          (+ px (* 16 s)) (+ py ph (* -26 s)) (* 1.15 s) 170 150 120 255)))

(define (draw-quest-site)
  (let* ((s (ui-scale))
         (q (find-faction-quest (game-site-quest game)))
         (p (menu-panel game screen-w screen-h))
         (px (car p)) (py (cadr p)) (pw (caddr p)) (ph (cadddr p))
         (tx (+ px (* 16 s))))
    (panel px py pw ph (faction-quest-title q))
    (draw-lines (word-wrap (faction-quest-desc q) 74)
                tx (+ py (* 40 s)) (* 1.45 s) 190 170 140)
    (draw-lines (word-wrap (faction-quest-scene q) 74)
                tx (+ py (* 98 s)) (* 1.45 s) 230 215 185)
    (let loop ((cs game-site-choices) (i 0))
      (when (pair? cs)
        (let ((r (menu-row-rect game screen-w screen-h i)))
          (when (= i (game-site-index game))
            (km/rect (car r) (cadr r) (caddr r) (cadddr r) 110 80 50 255))
          (text (title-case (car cs)) (+ tx (* 10 s)) (+ (cadr r) (* 6 s)) (* 1.6 s) 245 215 130 255))
        (loop (cdr cs) (+ i 1))))
    (text "W/S choose   ENTER decide for good   ESC leave it be"
          tx (+ py ph (* -26 s)) (* 1.15 s) 170 150 120 255)))

(define (organ-kind id) (if (memq id alchemical-plants) "Plant" "Organ"))
(define (draw-arrest)
  (let* ((s (ui-scale))
         (p (menu-panel game screen-w screen-h))
         (px (car p)) (py (cadr p)) (pw (caddr p)) (ph (cadddr p))
         (tx (+ px (* 16 s))))
    (panel px py pw ph "Under Arrest")
    (draw-lines (word-wrap (arrest-text game) 74) tx (+ py (* 48 s)) (* 1.45 s) 230 215 185)
    (let loop ((cs arrest-choices) (i 0))
      (when (pair? cs)
        (let ((r (menu-row-rect game screen-w screen-h i)))
          (when (= i (game-dialogue-index game))
            (km/rect (car r) (cadr r) (caddr r) (cadddr r) 110 80 50 255))
          (text (arrest-title game (car cs)) (+ tx (* 10 s)) (+ (cadr r) (* 6 s)) (* 1.4 s) 245 215 130 255))
        (loop (cdr cs) (+ i 1))))
    (text "W/S choose   ENTER decide" tx (+ py ph (* -26 s)) (* 1.15 s) 170 150 120 255)))

;; The player's own chest in a guild's hall.
(define (draw-chest)
  (let* ((s (ui-scale))
         (p (menu-panel game screen-w screen-h))
         (px (car p)) (py (cadr p)) (pw (caddr p)) (ph (cadddr p))
         (rows (chest-rows game))
         (win (menu-window game)))
    (panel px py pw ph "Your Chest")
    (if (null? rows)
        (text (if (eq? (game-graft-tab game) 'take) "The chest is empty." "You have nothing to put away.")
              (+ px (* 28 s)) (+ py (* 92 s)) (* 1.25 s) 215 200 175 255)
        (let loop ((i (cadr win)))
          (when (< i (caddr win))
            (let* ((row (list-ref rows i))
                   (r (menu-row-rect game screen-w screen-h (- i (cadr win))))
                   (sel? (= i (car win))))
              (draw-row-box r sel?)
              (text (stack-name (car row) (cdr row)) (+ px (* 26 s)) (+ (cadr r) (* 11 s)) (* 1.2 s)
                    (if sel? 255 225) (if sel? 225 200) 155 255))
            (loop (+ i 1)))))
    (draw-row-scrollbar)
    (text "W/S item   ENTER move one   R move all   TAB other side   ESC close"
          (+ px (* 16 s)) (+ py ph (* -24 s)) (* 1.15 s) 170 150 120 255)))

(define (organ-label id)
  (let ((p (find-organ-part id)))
    (cond (p (organ-part-name p))
          ((organ->alchemical-id id)
           => (lambda (alc) (cdr (assq 'name (organ-alchemical-props alc)))))
          (else (symbol->string id)))))

;; The change from the equipped item: signed, and colored by quality.
(define (draw-delta delta quality unit x y scale)
  (text (string-append (cond ((= delta 0) "same") ((> delta 0) "+") (else ""))
                       (if (= delta 0) "" (number->string delta))
                       unit)
        x y scale
        (case quality ((1) 130) ((-1) 255) (else 150))
        (case quality ((1) 235) ((-1) 120) (else 140))
        (case quality ((1) 140) ((-1) 100) (else 125)) 255))

;; A weapon's name over its traits; those the other weapon lacks get the mark.
(define (draw-graft-side heading w other mark quality x y)
  (let ((s (ui-scale)))
    (text heading x y (* 0.95 s) 200 185 150 255)
    (text (weapon-name w) x (+ y (* 14 s)) (* 1.1 s) 255 225 160 255)
    (if (null? (weapon-traits w))
        (text "No traits" x (+ y (* 30 s)) (* 1.1 s) 150 140 125 255)
        (let loop ((ts (weapon-traits w)) (x x))
          (when (pair? ts)
            (let* ((changed? (not (weapon-has-trait? other (car ts))))
                   (label (string-append (if changed? mark "") (title-case (car ts)))))
              (text label x (+ y (* 30 s)) (* 1.1 s)
                    (if changed? (if (> quality 0) 130 255) 215)
                    (if changed? (if (> quality 0) 235 120) 205)
                    (if changed? (if (> quality 0) 140 100) 180) 255)
              (loop (cdr ts) (+ x (* 6.6 s (+ 1 (string-length label)))))))))))

;; The graft being built beside the equipped weapon.
(define (draw-graft-comparison preview)
  (let* ((s (ui-scale)) (r (graft-compare-rect game screen-w screen-h))
         (rx (car r)) (ry (cadr r)) (old (game-weapon game))
         (rows (game-graft-comparison game))
         (skill-quality (list-ref (assoc "Skill" rows) 3))
         (cell (lambda (str x y r g b) (text str (+ rx (* x s)) y (* 1.1 s) r g b 255))))
    (km/rect rx ry (caddr r) (cadddr r) 36 28 24 245)
    (km/rect-lines rx ry (caddr r) (cadddr r) 1 200 170 120 255)
    (ensure-preview-tex! preview)
    (when graft-preview-tex
      (km/sprite graft-preview-tex 0 0 16 24
                 (+ rx (* 12 s)) (+ ry (* 10 s)) (* 72 s) (* 108 s)
                 0 #f #f 255 255 255 255))
    (draw-graft-side "GRAFT" preview old "+" 1 (+ rx (* 96 s)) (+ ry (* 12 s)))
    (draw-graft-side "EQUIPPED" old preview "-" -1 (+ rx (* 96 s)) (+ ry (* 68 s)))
    (let ((y (+ ry (* 130 s))))
      (cell "Graft" 64 y 240 200 120)
      (cell "Change" 168 y 240 200 120)
      (cell "Equipped" 262 y 240 200 120))
    (let loop ((rows rows) (y (+ ry (* 150 s))))
      (when (pair? rows)
        (let* ((row (car rows)) (new-text (cadr row)) (old-text (list-ref row 4)))
          (cell (car row) 12 y 200 185 150)
          (cell new-text 64 y 255 240 210)
          (draw-delta (caddr row) (cadddr row)
                      (if (and (member (car row) '("Chop" "Slash" "Thrust"))
                               (not (string=? new-text old-text)))
                          " avg" ; the ends of a range can move apart
                          "")
                      (+ rx (* 168 s)) y (* 1.1 s))
          (cell old-text 262 y 215 205 180))
        (loop (cdr rows) (+ y (* 20 s)))))
    (let ((y (+ ry (* 300 s))))
      (cond ((eq? (weapon-id preview) (weapon-id old))
             (cell "You already hold this weapon." 12 y 170 150 120))
            ((not (eq? (weapon-skill preview) (weapon-skill old)))
             (cell (case skill-quality
                     ((1) "Different skill: your higher level helps you hit.")
                     ((-1) "Different skill: your lower level hurts your aim.")
                     (else "Different skill, but your level is the same."))
                   12 y 255 200 110))))))

;; One line of a weapon's skill, ranges, and traits, and one of an arrow's.
;; "  Condition 80%" for what is worn, and the charges of what is enchanted.
(define (gear-text thing)
  (let ((e (gear-enchant thing)))
    (string-append
      (if (> (gear-wear thing) 0)
          (string-append "  Condition " (number->string (- 100 (int (/ (* 100 (gear-wear thing)) (gear-durability thing))))) "%")
          "")
      (if e
          (string-append "  Charges " (number->string (enchantment-charges e)) "/" (number->string (enchantment-most e)))
          ""))))

(define (weapon-text w)
  (define (range label r)
    (string-append label (number->string (car r)) "-" (number->string (cdr r))))
  (string-append (title-case (weapon-skill w))
                 (range "  C:" (weapon-chop-range w))
                 (range " S:" (weapon-slash-range w))
                 (range " T:" (weapon-thrust-range w))
                 (traits-text (weapon-traits w))
                 (gear-text w)))

(define (arrow-text arrow)
  (string-append "Damage +" (number->string (arrow-damage arrow)) (traits-text (arrow-traits arrow))))

(define (traits-text traits)
  (if (null? traits) "" (string-append "  [" (join (map title-case traits)) "]")))

;; The arrow the bow would shoot, and how many there are.
(define (arrow-line)
  (let ((ready (game-arrow game)))
    (if ready
        (string-append (thing-name (car ready)) ": " (number->string (cdr ready)))
        "No arrows")))

(define (draw-graft)
  (let* ((s (ui-scale))
         (c (game-character game))
         (p (menu-panel game screen-w screen-h))
         (px (car p)) (py (cadr p)) (pw (caddr p)) (ph (cadddr p))
         (fence (game-fence game))
         (smith (game-merchant game))
         (tab (game-graft-tab game)))
    (panel px py pw ph (string-append (npc-title smith) (if fence " — No Questions Asked" " — Bench & Shop") "  |  Disposition "
                                      (number->string (game-disposition game smith))))
    (draw-offer)
    (draw-shop-message)
    (text (string-append "Marks: " (number->string (character-gold c))
                         "  Organs: " (number->string (length (game-organs game))))
          (+ px (* 568 s)) (+ py (* 39 s)) (* 1.1 s) 235 215 160 255)
    (case tab
      ((graft)
        (let* ((bases game-graft-bases)
               (hilts (game-available-organs game 'hilt))
               (edges (game-available-organs game 'edge))
               (cats  (game-available-organs game 'catalyst))
               (rows (list
                       (cons "Base Chassis" (title-case (list-ref bases (modulo (game-graft-base-index game) (length bases)))))
                       (cons "Hilt Organ"   (organ-label (list-ref hilts (modulo (game-graft-hilt-index game) (length hilts)))))
                       (cons "Edge Organ"   (organ-label (list-ref edges (modulo (game-graft-edge-index game) (length edges)))))
                       (cons "Catalyst"     (organ-label (list-ref cats (modulo (game-graft-catalyst-index game) (length cats)))))))
               (preview (game-graft-preview game)))
          (let loop ((rs rows) (i 0))
            (when (pair? rs)
              (let* ((r (menu-row-rect game screen-w screen-h i))
                     (y (cadr r))
                     (sel? (= i (game-graft-row game))))
                (draw-row-box r sel?)
                (text (caar rs) (+ px (* 26 s)) (+ y (* 6 s)) (* 1.1 s) 200 185 150 255)
                (text (cdar rs)
                      (+ px (* 26 s)) (+ y (* 20 s)) (* 1.3 s)
                      (if sel? 255 225) (if sel? 230 205) 170 255))
              (loop (cdr rs) (+ i 1))))
          (text "ORGAN POUCH:" (+ px (* 16 s)) (+ py (* 276 s)) (* 1.2 s) 240 200 120 255)
          (let ((pouch-text (if (null? (game-organs game))
                                "Empty — harvest slain crypt horrors with E."
                                (join (map organ-label (game-organs game))))))
            (draw-lines (word-wrap pouch-text 48)
                        (+ px (* 16 s)) (+ py (* 296 s)) (* 1.15 s) 210 200 175))
          (draw-graft-comparison preview)))
      ((shop)
        (let* ((win (menu-window game)) (start (cadr win)) (end (caddr win)))
          (let loop ((i start))
            (when (< i end)
              (let* ((item (list-ref (game-shop-stock game) i))
                     (r (menu-row-rect game screen-w screen-h (- i start)))
                     (y (cadr r))
                     (sel? (= i (car win)))
                     (price (game-stock-price game item)))
                (draw-row-box r sel?)
                (text (stack-name item (if (arrow? item) arrow-bundle 1)) (+ px (* 26 s)) (+ y (* 5 s)) (* 1.25 s)
                      (if sel? 255 225) (if sel? 225 200) 155 255)
                (text (if (arrow? item) (arrow-text item) (weapon-text item))
                      (+ px (* 26 s)) (+ y (* 20 s)) (* 1.0 s) 195 205 180 255)
                (text (string-append (number->string price) " marks")
                      (+ px pw (* -130 s)) (+ y (* 11 s)) (* 1.2 s)
                      (if (>= (character-gold c) price) 245 200)
                      (if (>= (character-gold c) price) 215 110) 105 255))
              (loop (+ i 1))))))
      ((armor)
        (let* ((win (menu-window game))
               (sel (car win)) (start (cadr win)) (end (caddr win))
               (cur-a (list-ref armor-catalog sel)))
          (let loop ((i start))
            (when (< i end)
              (let* ((a (list-ref armor-catalog i))
                     (r (menu-row-rect game screen-w screen-h (- i start)))
                     (y (cadr r))
                     (sel? (= i sel))
                     (price (game-armor-price game a)))
                (draw-row-box r sel?)
                (text (armor-name a) (+ px (* 26 s)) (+ y (* 5 s)) (* 1.2 s)
                      (if sel? 255 225) (if sel? 225 200) 155 255)
                (text (string-append (title-case (armor-class a)) " " (title-case (armor-slot a))
                                     "   AR +" (number->string (armor-base-rating a))
                                     "   Wt " (fmt-wt (armor-weight a))
                                     (if (> (armor-block-bonus a) 0)
                                         (string-append "   Blk +" (number->string (armor-block-bonus a)))
                                         ""))
                      (+ px (* 26 s)) (+ y (* 20 s)) (* 1.0 s) 195 205 180 255)
                (text (string-append (number->string price) " marks")
                      (+ px pw (* -130 s)) (+ y (* 11 s)) (* 1.2 s)
                      (if (>= (character-gold c) price) 245 200)
                      (if (>= (character-gold c) price) 215 110) 105 255))
              (loop (+ i 1))))
          (km/rect (+ px (* 16 s)) (+ py (* 368 s)) (- pw (* 32 s)) (* 52 s) 36 28 24 240)
          (km/rect-lines (+ px (* 16 s)) (+ py (* 368 s)) (- pw (* 32 s)) (* 52 s) 1 160 135 95 220)
          (draw-lines (word-wrap (armor-desc cur-a) 82)
                      (+ px (* 26 s)) (+ py (* 378 s)) (* 1.1 s) 220 210 185)))
      ((sell)
        (let* ((entries (game-sell-entries game))
               (n (length entries)))
          (if (= n 0)
              (text "Nothing to sell — harvest organs or buy a spare weapon."
                    (+ px (* 28 s)) (+ py (* 92 s)) (* 1.25 s) 215 200 175 255)
              (let* ((win (menu-window game))
                     (sel (car win)) (start (cadr win)) (end (caddr win)))
                (let loop ((i start))
                  (when (< i end)
                    (let* ((entry (list-ref entries i))
                           (r (menu-row-rect game screen-w screen-h (- i start)))
                           (y (cadr r))
                           (sel? (= i sel))
                           (thing (cdr entry))
                           (label (string-append
                                    (case (thing-kind thing)
                                      ((organ) (string-append "[" (organ-kind thing) "] ")) ((weapon) "[Weapon] ")
                                      ((armor) "[Armor] ") (else "[Misc] "))
                                    (stack-name thing (if (arrow? thing) (game-arrow-count game thing) 1))
                                    (game-stolen-note game thing)))
                           (price (game-item-sell-price game thing)))
                      (draw-row-box r sel?)
                      (text label (+ px (* 26 s)) (+ y (* 11 s)) (* 1.2 s)
                            (if sel? 255 225) (if sel? 225 200) 155 255)
                      (text (if (and (not fence) (string=? (game-stolen-note game thing) " (stolen)"))
                                "refused"
                                (string-append "+" (number->string price) " marks"))
                            (+ px pw (* -140 s)) (+ y (* 11 s)) (* 1.2 s) 170 235 170 255))
                    (loop (+ i 1)))))))))
    (when (eq? tab 'repair)
      (let ((things (game-repair-entries game)))
        (if (null? things)
            (text "Nothing you own needs mending." (+ px (* 28 s)) (+ py (* 92 s)) (* 1.25 s) 215 200 175 255)
            (let* ((win (menu-window game)) (sel (car win)) (start (cadr win)))
              (let loop ((i start))
                (when (< i (caddr win))
                  (let* ((thing (list-ref things i)) (r (menu-row-rect game screen-w screen-h (- i start))) (y (cadr r)) (sel? (= i sel))
                         (price (game-repair-price game thing)) (able? (>= (character-gold c) price)))
                    (draw-row-box r sel?)
                    (text (thing-name thing) (+ px (* 26 s)) (+ y (* 5 s)) (* 1.25 s) (if sel? 255 225) (if sel? 225 200) 155 255)
                    (text (gear-text thing) (+ px (* 14 s)) (+ y (* 20 s)) (* 1.0 s) 195 205 180 255)
                    (text (string-append (number->string price) " marks") (+ px pw (* -130 s)) (+ y (* 11 s)) (* 1.2 s)
                          (if able? 245 200) (if able? 215 110) 105 255))
                  (loop (+ i 1))))))))
    (draw-row-scrollbar)
    (text (case tab
            ((graft) "W/S row   A/D part   ENTER graft & equip   TAB next tab   ESC close")
            ((shop)  "W/S weapon   A/D offer   ENTER buy & equip   TAB next tab   ESC close")
            ((armor) "W/S armor   A/D offer   ENTER buy & equip   TAB next tab   ESC close")
            ((repair) "W/S item   ENTER repair   TAB next tab   ESC close")
            (else    (if fence
                         "W/S item   A/D offer   ENTER sell   ESC close"
                         "W/S item   A/D offer   ENTER sell   TAB next tab   ESC close")))
          (+ px (* 16 s)) (+ py ph (* -24 s)) (* 1.15 s) 170 150 120 255)))

;; The enchanter's table: three rows that turn, and what would come of them.
(define (draw-enchant)
  (let* ((s (ui-scale)) (c (game-character game)) (p (menu-panel game screen-w screen-h))
         (px (car p)) (py (cadr p)) (ph (cadddr p))
         (thing (game-enchant-item game)) (effect (game-enchant-effect game)) (jar (game-enchant-jar game))
         (recharge? (gear-enchant thing))
         (price (and jar (game-enchant-price game thing jar)))
         (line (lambda (y str r g b) (text str (+ px (* 20 s)) (+ py (* y s)) (* 1.25 s) r g b 255))))
    (panel px py (caddr p) ph (string-append (npc-title (service-provider game 'enchant)) " — Enchanting"))
    (draw-shop-message)
    (text (string-append "Marks: " (number->string (character-gold c))) (+ px (* 20 s)) (+ py (* 42 s)) (* 1.2 s) 235 215 160 255)
    (let loop ((rows (list (cons "Item" (string-append (thing-name thing) (gear-text thing)))
                           (cons (if recharge? "Enchantment (cannot be changed)" "Enchantment")
                                 (string-append (enchantment-title effect) ": " (enchantment-help effect)))
                           (cons "Soul" (if jar (thing-name jar) "None. Carry an empty soul jar when you kill a creature."))))
               (i 0))
      (when (pair? rows)
        (let* ((r (menu-row-rect game screen-w screen-h i)) (y (cadr r)) (sel? (= i (game-enchant-row game))))
          (draw-row-box r sel?)
          (text (caar rows) (+ px (* 26 s)) (+ y (* 7 s)) (* 1.1 s) 200 185 150 255)
          (text (clip-str (cdar rows) 82) (+ px (* 26 s)) (+ y (* 24 s)) (* 1.3 s) (if sel? 255 225) (if sel? 230 205) 170 255))
        (loop (cdr rows) (+ i 1))))
    (when jar
      (let* ((soul (soul-in jar)) (charges (number->string (soul-charges soul))))
        (line 276 (if recharge?
                      (string-append "This soul gives back up to " charges " charges.")
                      (string-append "Strength " (number->string (soul-magnitude soul)) ", " charges " charges, one spent each time it works."))
              170 235 190)
        (line 300 (string-append "Price: " (number->string price) " marks. The soul is used up.")
              (if (>= (character-gold c) price) 245 200) (if (>= (character-gold c) price) 215 110) 105)))
    (text "W/S row   A/D change   ENTER enchant   ESC leave" (+ px (* 16 s)) (+ py ph (* -24 s)) (* 1.15 s) 170 150 120 255)))

(define (draw-book)
  (let* ((s (ui-scale)) (book (game-reading game)) (p (menu-panel game screen-w screen-h))
         (px (car p)) (py (cadr p)) (pw (caddr p)) (ph (cadddr p)))
    (km/rect px py pw ph 214 196 156 250)
    (km/rect-lines px py pw ph 3 120 90 50 255)
    (text (thing-name book) (+ px (* 26 s)) (+ py (* 18 s)) (* 1.9 s) 90 60 30 255)
    (draw-lines (word-wrap (book-text book) 56) (+ px (* 26 s)) (+ py (* 58 s)) (* 1.45 s) 50 35 20)
    (when (book-skill book)
      (text (string-append "On " (title-case (book-skill book)) ". A first reading teaches it.")
            (+ px (* 26 s)) (+ py ph (* -52 s)) (* 1.15 s) 140 40 30 255))
    (text "ESC to close" (+ px (* 26 s)) (+ py ph (* -24 s)) (* 1.15 s) 110 85 55 255)))

(define (draw-spellmake)
  (let* ((s (ui-scale))
         (c (game-character game))
         (p (menu-panel game screen-w screen-h))
         (px (car p)) (py (cadr p)) (pw (caddr p)) (ph (cadddr p))
         (effects (game-spellmake-effects game))
         (row (game-spellmake-row game))
         (kind (game-spellmake-row-kind game))
         (spell (game-spellmake-preview game))
         (price (game-spellmake-price game))
         (affordable? (>= (character-gold c) price))
         (row-box (lambda (i) ; returns its top
                    (let ((r (spellmake-row-rect game screen-w screen-h i)))
                      (draw-row-box r (= i row))
                      (cadr r)))))
    (panel px py pw ph (string-append (npc-title (service-provider game 'open-spellmake)) " - Custom Spellmaking"))
    (row-box 0)
    (text "Name" (+ px (* 26 s)) (+ py (* 47 s)) (* 1.1 s) 200 185 150 255)
    (text (string-append (game-spellmake-name game)
                         (if (and (= row 0) (even? (int (* 2 (km/time))))) "_" ""))
          (+ px (* 90 s)) (+ py (* 46 s)) (* 1.3 s) 255 230 170 255)
    (let loop ((es effects) (i 1))
      (when (pair? es)
        (let* ((eff (car es))
               (sel? (= i row))
               (y (row-box i))
               (cell (lambda (field label value)
                       (let ((dx (+ 8 (cadr (assq field spellmake-cells))))
                             (on? (and sel? (eq? field (game-spellmake-field game)))))
                         (text label (+ px (* dx s)) (+ y (* 8 s)) (* 0.95 s) 200 185 150 255)
                         (text (if on? (string-append "< " value " >") value)
                               (+ px (* dx s)) (+ y (* 26 s)) (* 1.25 s)
                               (if on? 255 215) (if on? 230 205) (if on? 120 180) 255)))))
          (cell 'effect "Effect" (effect-spec-name (find-effect-spec (spell-effect-id eff))))
          (cell 'magnitude "Magnitude" (number->string (spell-effect-magnitude eff)))
          (cell 'duration "Duration" (string-append (number->string (spell-effect-duration eff)) "s"))
          (cell 'range "Range" (title-case (spell-effect-range eff))))
        (loop (cdr es) (+ i 1))))
    (when (< (length effects) 4)
      (let ((y (row-box (+ 1 (length effects)))))
        (text "+ Add effect" (+ px (* 26 s)) (+ y (* 9 s)) (* 1.2 s) 170 220 235 255)))
    (let ((y (row-box (+ (length effects) (if (< (length effects) 4) 2 1)))))
      (text (string-append "Craft for " (number->string price) " marks")
            (+ px (* 26 s)) (+ y (* 11 s)) (* 1.3 s)
            (if affordable? 245 200) (if affordable? 215 110) 105 255))
    ;; What the draft would be.
    (let ((rx (+ px (* 532 s))) (ry (+ py (* 36 s))))
      (km/rect rx ry (* 272 s) (* 314 s) 36 28 24 245)
      (km/rect-lines rx ry (* 272 s) (* 314 s) 1 200 170 120 255)
      (let loop ((ls (list (cons "School" (title-case (magic-spell-school spell)))
                           (cons "Range" (title-case (magic-spell-range spell)))
                           (cons "Magicka" (string-append (number->string (game-spell-cost game spell)) " of "
                                                          (number->string (max-magicka c))))
                           (cons "Cast chance" (string-append (number->string (game-cast-chance game spell)) "%"))
                           (cons "Price" (string-append (number->string price) " marks"))
                           (cons "Your marks" (number->string (character-gold c)))))
                 (y (+ ry (* 14 s))))
        (when (pair? ls)
          (text (caar ls) (+ rx (* 14 s)) y (* 1.15 s) 200 185 150 255)
          (text (cdar ls) (+ rx (* 130 s)) y (* 1.15 s) 255 235 190 255)
          (loop (cdr ls) (+ y (* 22 s)))))
      (draw-lines (word-wrap (magic-spell-desc spell) 34)
                  (+ rx (* 14 s)) (+ ry (* 160 s)) (* 1.1 s) 170 220 235))
    (text (if (eq? kind 'effect)
              (effect-spec-desc (find-effect-spec (spell-effect-id (list-ref effects (- row 1)))))
              "")
          (+ px (* 18 s)) (+ py (* 366 s)) (* 1.15 s) 190 220 200 255)
    (text (game-spellmake-note game) (+ px (* 18 s)) (+ py (* 392 s)) (* 1.25 s) 255 140 110 255)
    (text (if (eq? kind 'name)
              "Type a name   BACKSPACE erase   UP/DOWN row   ESC leave"
              "W/S row   TAB field   A/D change   [ ] by ten   X remove   ENTER select   ESC leave")
          (+ px (* 16 s)) (+ py ph (* -24 s)) (* 1.15 s) 170 150 120 255)))

;; What the character wears, slot by slot, over a rough figure.
(define (draw-doll)
  (let* ((s (ui-scale)) (d (doll-rect game screen-w screen-h))
         (x (car d)) (y (cadr d))
         (limb (lambda (dx dy w h)
                 (km/rect (+ x (* dx s)) (+ y (* dy s)) (* w s) (* h s) 84 66 50 255))))
    (km/rect x y (caddr d) (cadddr d) 36 28 24 245)
    (km/rect-lines x y (caddr d) (cadddr d) 1 200 170 120 255)
    (text "WORN" (+ x (* 10 s)) (+ y (* 8 s)) (* 1.15 s) 240 200 120 255)
    (km/circle (+ x (* 108 s)) (+ y (* 48 s)) (* 34 s) 84 66 50 255)
    (limb 34 84 148 20)
    (limb 26 88 18 82)
    (limb 172 88 18 82)
    (limb 44 160 128 90)
    (limb 60 300 36 20)
    (limb 120 300 36 20)
    (for-each
      (lambda (slot)
        (let* ((r (doll-slot-rect game screen-w screen-h slot)) (item (game-worn-item game slot))
               (sx (+ (car r) (* 6 s))) (sy (cadr r)))
          (km/rect (car r) sy (caddr r) (cadddr r) 30 23 19 (if item 235 190))
          (km/rect-lines (car r) sy (caddr r) (cadddr r) 1 170 140 95 255)
          (text (title-case slot) sx (+ sy (* 6 s)) (* 0.95 s) 200 185 150 255)
          (if item
              (draw-lines (word-wrap (thing-name item) (int (/ (- (caddr r) (* 10 s)) (* 5.7 s))))
                          sx (+ sy (* 20 s)) (* 0.95 s) 255 225 155)
              (text "Empty slot" sx (+ sy (* 20 s)) (* 0.95 s) 140 125 105 255))))
      equipment-slots)
    (draw-lines '("Drag gear here to wear it," "or off to remove it.")
                (+ x (* 28 s)) (+ y (* 322 s)) (* 1.0 s) 170 150 120)))

;; Beside the pointer: the hovered item's stats against what is equipped.
(define (draw-tooltip item)
  (let* ((s (ui-scale))
         (old (game-compared-item game item))
         (rows (game-item-stats game item))
         (note (cond ((not (or (armor? item) (weapon? item))) #f)
                     ((not old) "Nothing worn there")
                     ((not (caddr (car rows))) "Equipped")
                     (else (string-append "Compared with " (thing-name old)))))
         (w (* 310 s)) (h (* s (+ 28 (if note 16 0) (* 15 (length rows)))))
         (x (min (+ (km/mouse-x) (* 16 s)) (- screen-w w)))
         (y (max 0 (min (+ (km/mouse-y) (* 16 s)) (- screen-h h)))))
    (km/rect x y w h 20 15 12 250)
    (km/rect-lines x y w h 1 245 210 135 255)
    (text (clip-str (string-append (thing-name item) (game-stolen-note game item)) 40) (+ x (* 10 s)) (+ y (* 8 s)) (* 1.2 s) 255 225 160 255)
    (when note
      (text (clip-str note 48) (+ x (* 10 s)) (+ y (* 23 s)) (* 1.0 s) 170 150 120 255))
    (let loop ((rows rows) (y (+ y (* s (if note 40 24)))))
      (when (pair? rows)
        (let* ((row (car rows)) (delta (caddr row)) (quality (cadddr row)))
          (text (car row) (+ x (* 10 s)) y (* 1.1 s) 200 185 150 255)
          (text (cadr row) (+ x (* (if (or (armor? item) (weapon? item)) 80 190) s)) y (* 1.1 s) 255 240 210 255)
          (when delta
            (draw-delta delta quality "" (+ x (* 200 s)) y (* 1.1 s))))
        (loop (cdr rows) (+ y (* 15 s)))))))

;; The item an inventory action points at, or #f.
(define (action-item action)
  (and (item-action? game action)
       (if (eq? (car action) 'doll)
           (game-worn-item game (cadr action))
           (game-row-item game (cadr action)))))

;; The dragged item under the pointer, or else what hovering shows.
(define (draw-pointer)
  (if (dragging?)
      (let* ((s (ui-scale)) (x (km/mouse-x)) (y (km/mouse-y))
             (label (thing-name (cadddr drag))) (w (* s (+ 16 (* 6.6 (string-length label))))))
        (when (drop-action game screen-w screen-h (car drag) x y)
          (hover-box (doll-rect game screen-w screen-h)))
        (km/rect x y w (* 20 s) 70 50 34 235)
        (km/rect-lines x y w (* 20 s) 1 245 210 135 255)
        (text label (+ x (* 8 s)) (+ y (* 6 s)) (* 1.1 s) 255 230 170 255))
      (let ((t (menu-target-at game screen-w screen-h (km/mouse-x) (km/mouse-y))))
        (when t
          (hover-box (target-rect t))
          (let ((item (action-item (target-action t))))
            (when item (draw-tooltip item)))))))

(define (draw-inventory)
  (let* ((s (ui-scale))
         (c (game-character game))
         (inv (game-inventory game))
         (p (menu-panel game screen-w screen-h))
         (px (car p)) (py (cadr p)) (pw (caddr p)) (ph (cadddr p))
         (tab (game-inv-tab game)))
    (panel px py pw ph "Inventory & Organ Alchemy")
    (let ((keys (game-crypt-keys game)) (art (cdr (assq 'crypt-key sprites))))
      (when (pair? keys)
        (km/sprite (vector-ref art 0) 0 0 (vector-ref art 1) (vector-ref art 2)
                   (+ px (* 330 s)) (+ py (* 2 s)) (* 15 s) (* 20 s) 0 #f #f 255 255 255 255)
        (text (string-append "Crypt Keys: " (join keys))
              (+ px (* 352 s)) (+ py (* 8 s)) (* 1.15 s) 255 220 120 255)))
    (text (string-append "AR " (number->string (int (round (game-total-armor-rating game))))
                         "  Blk " (number->string (game-block-chance game)) "%"
                         "  Wt " (fmt-wt (inv-weight inv)) "/" (number->string (inv-capacity c))
                         "  Marks " (number->string (character-gold c)))
          (+ px (* 474 s)) (+ py (* 39 s)) (* 1.05 s) 235 215 160 255)
    (case tab
      ((armor)
        (let* ((entries (game-armor-entries game))
               (n (length entries)))
          (if (= n 0)
              (text "No armor owned." (+ px (* 26 s)) (+ py (* 110 s)) (* 1.2 s) 215 200 175 255)
              (let* ((win (menu-window game))
                     (sel (car win)) (start (cadr win)) (end (caddr win))
                     (cur-a (cdr (list-ref entries sel))))
                (let loop ((i start))
                  (when (< i end)
                    (let* ((entry (list-ref entries i))
                           (equipped? (eq? (car entry) 'equipped))
                           (a (cdr entry))
                           (r (menu-row-rect game screen-w screen-h (- i start)))
                           (y (cadr r))
                           (sel? (= i sel)))
                      (draw-row-box r sel?)
                      (text (string-append (if equipped? "[E] " "[ ] ") (armor-name a))
                            (+ px (* 26 s)) (+ y (* 5 s)) (* 1.2 s)
                            (if sel? 255 (if equipped? 200 225))
                            (if sel? 225 (if equipped? 245 200))
                            (if equipped? 185 155) 255)
                      (text (string-append (title-case (armor-class a)) " " (title-case (armor-slot a))
                                           "   AR +" (number->string (armor-base-rating a))
                                           "   Wt " (fmt-wt (armor-weight a))
                                           (if (> (armor-block-bonus a) 0)
                                               (string-append "   Blk +" (number->string (armor-block-bonus a)))
                                               "")
                                           (gear-text a))
                            (+ px (* 26 s)) (+ y (* 20 s)) (* 1.0 s) 195 205 180 255))
                    (loop (+ i 1))))
                (km/rect (+ px (* 16 s)) (+ py (* 366 s)) (* 560 s) (* 54 s) 36 28 24 240)
                (km/rect-lines (+ px (* 16 s)) (+ py (* 366 s)) (* 560 s) (* 54 s) 1 160 135 95 220)
                (draw-lines (word-wrap (armor-desc cur-a) 82)
                            (+ px (* 26 s)) (+ py (* 378 s)) (* 1.1 s) 220 210 185)))))
      ((weapons)
        (let* ((ws (game-weapons game))
               (win (menu-window game))
               (sel (car win)) (start (cadr win)) (end (caddr win)))
          (let loop ((i start))
            (when (< i end)
              (let* ((w (list-ref ws i))
                     (equipped? (eq? w (game-weapon game)))
                     (r (menu-row-rect game screen-w screen-h (- i start)))
                     (y (cadr r))
                     (sel? (= i sel)))
                (draw-row-box r sel?)
                (text (string-append (if equipped? "[E] " "[ ] ") (weapon-name w))
                      (+ px (* 26 s)) (+ y (* 5 s)) (* 1.2 s)
                      (if sel? 255 225) (if sel? 225 200) 155 255)
                (text (clip-str (weapon-text w) 88)
                      (+ px (* 26 s)) (+ y (* 20 s)) (* 1.0 s) 195 205 180 255))
              (loop (+ i 1))))))
      ((potions)
        (let* ((ps (game-brewed-potions game))
               (win (menu-window game))
               (sel (car win)) (start (cadr win)) (end (caddr win)))
          (let loop ((i start))
            (when (< i end)
              (let* ((r (menu-row-rect game screen-w screen-h (- i start)))
                     (y (cadr r))
                     (sel? (= i sel)))
                (draw-row-box r sel?)
                (if (= i 0)
                    (begin
                      (text (string-append "Potion of Mending (x" (number->string (game-potions game)) ")")
                            (+ px (* 26 s)) (+ y (* 5 s)) (* 1.2 s)
                            (if sel? 255 225) (if sel? 225 200) 155 255)
                      (text "Restores 30 Health. Safe, earthy, no whispers."
                            (+ px (* 26 s)) (+ y (* 20 s)) (* 1.0 s) 170 230 185 255))
                    (let ((p (list-ref ps (- i 1))))
                      (text (potion-name p)
                            (+ px (* 26 s)) (+ y (* 5 s)) (* 1.2 s)
                            (if sel? 255 225) (if sel? 225 200) 155 255)
                      (text (clip-str (string-append "Effects: " (format-effect-list (potion-effects p))
                                                     "  |  Side: " (format-effect-list (potion-side-effects p)))
                                      92)
                            (+ px (* 26 s)) (+ y (* 20 s)) (* 0.98 s) 225 165 215 255))))
              (loop (+ i 1))))))
      ((misc)
        (let* ((stacks (game-misc-stacks game)) (win (menu-window game))
               (sel (car win)) (start (cadr win)) (end (caddr win)))
          (when (null? stacks)
            (text "Nothing else in the pack." (+ px (* 26 s)) (+ py (* 110 s)) (* 1.2 s) 215 200 175 255))
          (let loop ((i start))
            (when (< i end)
              (let* ((stack (list-ref stacks i)) (thing (car stack)) (n (cdr stack))
                     (r (menu-row-rect game screen-w screen-h (- i start)))
                     (y (cadr r))
                     (sel? (= i sel)))
                (draw-row-box r sel?)
                (text (string-append
                        (cond ((not (arrow? thing)) "")
                              ((eq? thing (car (game-arrow game))) "[E] ")
                              (else "[ ] "))
                        (stack-name thing n) (game-stolen-note game thing))
                      (+ px (* 26 s)) (+ y (* 5 s)) (* 1.2 s)
                      (if sel? 255 225) (if sel? 225 200) 155 255)
                (text (string-append (if (symbol? thing) (organ-kind thing) (title-case (cdr (assq 'kind thing))))
                                     "   Wt " (fmt-wt (* n (thing-weight thing)))
                                     "   Value " (number->string (* n (thing-value thing)))
                                     (if (arrow? thing) (string-append "   " (arrow-text thing)) ""))
                      (+ px (* 26 s)) (+ y (* 20 s)) (* 1.0 s) 195 205 180 255))
              (loop (+ i 1))))))
      ((alchemy)
        (let* ((o1 (game-alchemy-slot-1 game))
               (o2 (game-alchemy-slot-2 game))
               (chance (brew-chance c))
               (row (game-alchemy-row game)))
          (text (string-append "Alchemy Skill: " (number->string (character-skill c 'alchemy))
                               "   Brew Chance: " (number->string chance) "%")
                (+ px (* 18 s)) (+ py (* 68 s)) (* 1.25 s) 170 235 190 255)
          (let ((draw-slot (lambda (idx label organ)
                             (let* ((r (menu-row-rect game screen-w screen-h idx))
                                    (y (cadr r))
                                    (sel? (= row idx)))
                               (draw-row-box r sel?)
                               (text label (+ px (* 26 s)) (+ y (* 6 s)) (* 1.05 s) 200 185 150 255)
                               (text (if organ (organ-label organ) "None")
                                     (+ px (* 26 s)) (+ y (* 22 s)) (* 1.3 s)
                                     (if sel? 255 225) (if sel? 230 205) 170 255)))))
            (draw-slot 0 "First" o1)
            (draw-slot 1 "Second" o2))
          ;; Preview box on the right
          (let ((rx (+ px (* 464 s))) (ry (+ py (* 98 s))))
            (km/rect rx ry (* 338 s) (* 210 s) 36 28 24 245)
            (km/rect-lines rx ry (* 338 s) (* 210 s) 1 200 170 120 255)
            (text "PROPERTIES" (+ rx (* 14 s)) (+ ry (* 12 s)) (* 1.2 s) 240 200 120 255)
            (let ((show-org (lambda (oy tag org)
                              (let ((alc (and org (organ->alchemical-id org))))
                                (if alc
                                    (let ((props (organ-alchemical-props alc)))
                                      (text (string-append tag ": " (cdr (assq 'name props)))
                                            (+ rx (* 14 s)) oy (* 1.1 s) 245 225 180 255)
                                      (text (string-append "Effects: " (join (map title-case (cdr (assq 'effects props)))))
                                            (+ rx (* 14 s)) (+ oy (* 18 s)) (* 0.98 s) 170 235 190 255)
                                      (text (string-append "Side: " (join (map title-case (cdr (assq 'side-effects props)))))
                                            (+ rx (* 14 s)) (+ oy (* 36 s)) (* 0.98 s) 235 160 215 255))
                                    (text (string-append tag ": None selected")
                                          (+ rx (* 14 s)) oy (* 1.05 s) 180 170 155 255))))))
              (show-org (+ ry (* 42 s)) "1" o1)
              (show-org (+ ry (* 118 s)) "2" o2)))
          (text "BREWABLE:" (+ px (* 18 s)) (+ py (* 232 s)) (* 1.15 s) 240 200 120 255)
          (let ((os (game-brewable-organs game)))
            (if (< (length os) 2)
                (draw-lines (word-wrap "Gather plants on the moor or harvest organs from the dead. Two make a draught." 50)
                            (+ px (* 18 s)) (+ py (* 254 s)) (* 1.1 s) 215 200 175)
                (draw-lines (word-wrap (join (map organ-label os)) 50)
                            (+ px (* 18 s)) (+ py (* 254 s)) (* 1.1 s) 215 200 175))))))
    (unless (eq? tab 'alchemy) (draw-doll))
    (draw-row-scrollbar)
    (text (case tab
            ((armor)   "W/S armor   ENTER equip/unequip   X drop   R drop all   TAB next tab   I/ESC close")
            ((weapons) "W/S weapon   ENTER equip   X drop   R drop all   TAB next tab   I/ESC close")
            ((potions) "W/S potion   ENTER drink   X drop   R drop all   TAB next tab   I/ESC close")
            ((misc)    "W/S item   ENTER read or ready   X drop   R drop all   TAB next tab   I/ESC close")
            (else      "W/S slot   A/D organ   ENTER brew   TAB next tab   I/ESC close"))
          (+ px (* 16 s)) (+ py ph (* -24 s)) (* 1.15 s) 170 150 120 255)))

(define (draw-journal)
  (let* ((s (ui-scale))
         (p (menu-panel game screen-w screen-h))
         (px (car p)) (py (cadr p)) (pw (caddr p)) (ph (cadddr p))
         (mid (+ px (* 450 s)))
         (fst (game-factions game)))
    (km/rect px py pw ph 214 196 156 250)
    (km/rect-lines px py pw ph 3 120 90 50 255)
    (km/rect (- mid 2) (+ py (* 10 s)) 4 (- ph (* 20 s)) 150 125 85 255)
    (text "JOURNAL" (+ px (* 26 s)) (+ py (* 16 s)) (* 1.9 s) 90 60 30 255)
    (if (null? (game-journal game))
        (text "Nothing written yet." (+ px (* 26 s)) (+ py (* 56 s)) (* 1.35 s) 90 70 50 255)
        (let* ((win (menu-window game)) (start (cadr win)))
          (let loop ((ls (list-tail (journal-lines game) start)) (i start))
            (when (< i (caddr win))
              (let ((y (+ py (* 52 s) (* 12.65 s (- i start)))))
                (if (eq? (caar ls) 'date)
                    (text (cdar ls) (+ px (* 26 s)) y (* 1.25 s) 140 40 30 255)
                    (text (cdar ls) (+ px (* 26 s)) y (* 1.15 s) 50 35 20 255)))
              (loop (cdr ls) (+ i 1))))
          (draw-scrollbar (- mid (* 14 s)) (+ py (* 52 s)) (* 380 s))))
    (text "FACTION QUESTS" (+ mid (* 18 s)) (+ py (* 16 s)) (* 1.55 s) 90 60 30 255)
    (let ((shown
            (let loop ((qs faction-quests) (acc '()))
              (if (null? qs)
                  (reverse acc)
                  (let* ((q (car qs))
                         (qid (faction-quest-id q))
                         (qst (quest-state fst qid)))
                    (if (eq? qst 'unheard)
                        (loop (cdr qs) acc)
                        (loop (cdr qs) (cons q acc)))))))
          (work (filter (lambda (d) (not (string=? (duty-objective game d) ""))) duties)))
      (if (and (null? shown) (null? work))
          (draw-lines (word-wrap "Ask in any guild hall to join an order and take on its work." 30)
                      (+ mid (* 18 s)) (+ py (* 54 s)) (* 1.15 s) 90 70 50)
          ;; Duties under way go first, then quests to do, then finished ones, for as many as fit.
          (let ((open? (lambda (q) (eq? (quest-state fst (faction-quest-id q)) 'active))) (done? (lambda (q) (eq? (quest-state fst (faction-quest-id q)) 'completed))))
            (define (duty-entry d) (list (if (duty-errand? d) (duty-title d) (string-append "Duty: " (duty-title d))) (duty-guild d) (duty-objective game d)))
            (define (quest-entry q)
              (let ((qid (faction-quest-id q)))
                (list (faction-quest-title q) (faction-quest-faction q)
                      (if (done? q)
                          (string-append "Done: " (title-case (quest-outcome-choice (quest-outcome fst qid))))
                          (game-quest-objective game qid)))))
            (let loop ((es (append (map duty-entry work)
                                   (map quest-entry (filter open? shown))
                                   (map quest-entry (filter (lambda (q) (not (open? q))) shown))))
                       (y (+ py (* 52 s))))
              (when (and (pair? es) (< y (+ py ph (* -36 s))))
                (let ((e (car es)))
                  (text (car e) (+ mid (* 18 s)) y (* 1.15 s) 120 42 28 255)
                  (text (faction-name (find-faction (cadr e))) (+ mid (* 18 s)) (+ y (* 14 s)) (* 0.98 s) 60 45 28 255)
                  (text (caddr e) (+ mid (* 18 s)) (+ y (* 26 s)) (* 0.98 s) 60 45 28 255)
                  (loop (cdr es) (+ y (* 42 s)))))))))
    (text "ESC or J to close" (+ px (* 26 s)) (+ py ph (* -22 s)) (* 1.2 s) 110 85 55 255)))

(define (title-case sym)
  (let ((s (symbol->string sym)))
    (string-append (string (char-upcase (string-ref s 0))) (substring s 1 (string-length s)))))

(define (draw-sheet)
  (let* ((s (ui-scale))
         (c (game-character game))
         (cls (character-class c))
         (inv (game-inventory game))
         (fst (game-factions game))
         (p (menu-panel game screen-w screen-h))
         (px (car p)) (py (cadr p)) (pw (caddr p)) (ph (cadddr p)))
    (panel px py pw ph
           (string-append (race-name (character-race c)) " " (class-name cls)
                          "  |  " (birthsign-name (character-birthsign c))
                          "  |  Lv " (number->string (character-level c))))
    (text "ATTRIBUTES" (+ px (* 18 s)) (+ py (* 32 s)) (* 1.25 s) 240 200 120 255)
    (let loop ((as attributes) (y (+ py (* 50 s))))
      (when (pair? as)
        (text (title-case (car as)) (+ px (* 18 s)) y (* 1.2 s) 220 205 180 255)
        (text (number->string (character-attribute c (car as)))
              (+ px (* 148 s)) y (* 1.2 s) 255 255 255 255)
        (loop (cdr as) (+ y (* 16 s)))))
    ;; All 18 skills split across 2 compact columns
    (text "SKILLS (18)" (+ px (* 220 s)) (+ py (* 32 s)) (* 1.25 s) 240 200 120 255)
    (let loop ((ss skills) (i 0))
      (when (pair? ss)
        (let* ((sk (car ss))
               (col (if (< i 9) 0 1))
               (row (if (< i 9) i (- i 9)))
               (sx (+ px (* (+ 220 (* col 290)) s)))
               (sy (+ py (* (+ 50 (* row 16)) s)))
               (tag (cond ((memq sk (class-majors cls)) "*")
                          ((memq sk (class-minors cls)) "+")
                          (else " "))))
          (text (string-append tag (title-case sk)) sx sy (* 1.15 s) 220 205 180 255)
          (text (number->string (character-skill c sk))
                (+ sx (* 148 s)) sy (* 1.15 s) 255 255 255 255)
          (km/rect (+ sx (* 182 s)) (+ sy (* 2 s)) (* 76 s) (* 7 s) 50 40 32 255)
          (km/rect (+ sx (* 182 s)) (+ sy (* 2 s))
                   (* 76 s (clamp (/ (character-skill-xp c sk) (max 1 (skill-needed c sk))) 0 1))
                   (* 7 s) 200 160 80 255))
        (loop (cdr ss) (+ i 1))))
    ;; Vitals, traits, weapon, armor & encumbrance
    (text (string-append "HP " (number->string (character-health c)) "/" (number->string (max-health c))
                         "   Magicka " (number->string (int (character-magicka c))) "/" (number->string (max-magicka c))
                         "   Fatigue " (number->string (int (character-fatigue c))) "/" (number->string (max-fatigue c))
                         "   Progress " (number->string (character-level-progress c)) "/10")
          (+ px (* 18 s)) (+ py (* 206 s)) (* 1.18 s) 220 205 180 255)
    (text (string-append "Traits: "
                         (if (null? (character-traits c)) "None"
                             (join (map title-case (character-traits c)))))
          (+ px (* 18 s)) (+ py (* 224 s)) (* 1.1 s) 170 220 245 255)
    (let ((w (game-weapon game)))
      (text (string-append "Weapon: " (weapon-name w)
                           "  (" (title-case (weapon-skill w)) ", traits: "
                           (if (null? (weapon-traits w)) "none"
                               (join (map title-case (weapon-traits w))))
                           ")")
            (+ px (* 18 s)) (+ py (* 242 s)) (* 1.1 s) 235 205 160 255))
    (text (string-append "AR " (number->string (int (round (game-total-armor-rating game))))
                         "  Block " (number->string (game-block-chance game)) "%"
                         "  Enc " (fmt-wt (armor-encumbrance inv))
                         "  Wt " (fmt-wt (inv-weight inv)) "/" (number->string (inv-capacity c))
                         "  Marks " (number->string (character-gold c))
                         "  Brews " (number->string (length (game-brewed-potions game)))
                         "  Organs " (number->string (length (game-organs game))))
          (+ px (* 18 s)) (+ py (* 260 s)) (* 1.08 s) 220 205 180 255)
    ;; Factions summary
    (text "FACTIONS" (+ px (* 18 s)) (+ py (* 284 s)) (* 1.2 s) 240 200 120 255)
    ;; In two columns of four
    (let loop ((fids faction-ids) (i 0))
      (when (pair? fids)
        (let* ((fid (car fids))
               (x (+ px (* (+ 18 (* 268 (quotient i 4))) s)))
               (y (+ py (* (+ 301 (* 14 (modulo i 4))) s)))
               (rk (faction-rank-name fst fid))
               (good? (and rk (eq? (faction-standing fst fid) 'good))))
          (text (faction-short-name (find-faction fid)) x y (* 0.95 s) 230 215 185 255)
          (text (clip-str (faction-title fst fid) (if (and rk (not good?)) 29 20)) (+ x (* 92 s)) y (* 0.95 s)
                (cond (good? 170) (rk 255) (else 165)) (cond (good? 235) (else 160)) (cond (good? 185) (rk 120) (else 150)) 255)
          (when (or good? (not rk)) ; trouble needs the room
            (text (string-append "Rep " (number->string (faction-rep fst fid))) (+ x (* 214 s)) y (* 0.95 s) 210 210 190 255)))
        (loop (cdr fids) (+ i 1))))
    (when (pair? (game-bounties game))
      (text (clip-str (string-append "BOUNTY " (join (map (lambda (b) (string-append (car b) " " (number->string (cdr b))))
                                                          (game-bounties game))))
                      36)
            (+ px (* 210 s)) (+ py (* 284 s)) (* 1.1 s) 255 150 110 255))
    ;; What each species makes of the player, in two columns of five
    (text "STANDING" (+ px (* 556 s)) (+ py (* 284 s)) (* 1.2 s) 240 200 120 255)
    (let loop ((rs races) (i 0))
      (when (pair? rs)
        (let ((x (+ px (* (+ 556 (* 130 (quotient i 5))) s)))
              (y (+ py (* (+ 299 (* 11 (modulo i 5))) s))))
          (text (race-name (car rs)) x y (* 0.95 s) 230 215 185 255)
          (text (number->string (game-standing game (race-id (car rs)))) (+ x (* 90 s)) y (* 0.95 s) 210 210 190 255))
        (loop (cdr rs) (+ i 1))))
    (text "SPELLBOOK (1-9 / 0 / [] select, F cast, H Mend Flesh)"
          (+ px (* 18 s)) (+ py (* 358 s)) (* 1.2 s) 240 200 120 255)
    ;; Twelve at a time, scrolled by the active spell or the wheel.
    (let* ((spells (game-spells game))
           (start (cadr (menu-window game))))
      (draw-scrollbar (+ px (* 804 s)) (+ py (* 376 s)) (* 88 s))
      (let loop ((sp (list-tail spells start)) (i start))
        (when (and (pair? sp) (< i (+ start 12)))
          (let* ((slot (- i start))
                 (col (quotient slot 6))
                 (row (modulo slot 6))
                 (sx (+ px (* (+ 18 (* col 390)) s)))
                 (sy (+ py (* (+ 376 (* row 15)) s)))
                 (sel? (= i (game-spell-index game))))
            (text (string-append (if sel? "> " "  ")
                                 (number->string (+ i 1)) " " (magic-spell-name (car sp))
                                 " (" (number->string (game-spell-cost game (car sp))) "M, "
                                 (number->string (game-cast-chance game (car sp))) "%)")
                  sx sy (* 1.02 s) (if sel? 160 215) (if sel? 235 205) (if sel? 255 180) 255))
          (loop (cdr sp) (+ i 1)))))
    (text "ESC or C to close   (* major, + minor)"
          (+ px (* 18 s)) (+ py ph (* -20 s)) (* 1.1 s) 170 150 120 255)))

(define (draw-levelup)
  (let* ((s (ui-scale))
         (c (game-character game))
         (p (menu-panel game screen-w screen-h))
         (px (car p)) (py (cadr p)) (pw (caddr p)) (ph (cadddr p)))
    (panel px py pw ph
           (string-append "You have reached level " (number->string (+ 1 (character-level c)))))
    (draw-lines (word-wrap "Your days on the moor have changed you. Choose three attributes to raise." 44)
                (+ px (* 20 s)) (+ py (* 36 s)) (* 1.5 s) 230 215 185)
    (let loop ((as attributes) (i 0))
      (when (pair? as)
        (let* ((a (car as))
               (r (menu-row-rect game screen-w screen-h i))
               (y (+ (cadr r) (* 4 s)))
               (chosen? (memq a (game-levelup-chosen game))))
          (when (= i (game-levelup-index game))
            (km/rect (car r) (cadr r) (caddr r) (cadddr r) 110 80 50 255))
          (text (string-append (if chosen? "* " "  ") (title-case a)) (+ px (* 24 s)) y (* 1.5 s)
                (if chosen? 255 220) (if chosen? 220 205) (if chosen? 120 180) 255)
          (text (number->string (character-attribute c a)) (+ px (* 240 s)) y (* 1.5 s) 255 255 255 255)
          (text (string-append "x" (number->string (attribute-multiplier c a)))
                (+ px (* 320 s)) y (* 1.5 s) 140 200 140 255))
        (loop (cdr as) (+ i 1))))
    (text "W/S choose   ENTER mark (the third confirms)"
          (+ px (* 20 s)) (+ py ph (* -34 s)) (* 1.2 s) 170 150 120 255)))

(define (draw-title)
  (let ((s (ui-scale)))
    (gradient 0 horizon '(40 22 20) '(150 80 50) 16)
    (gradient horizon screen-h '(50 38 30) '(18 14 12) 10)
    (let ((x (* screen-w 0.646)) (peak (- horizon (* 140 s))))
      (km/triangle (- x (* 380 s)) (+ horizon (* 4 s)) (- x (* 50 s)) peak
                   (+ x (* 380 s)) (+ horizon (* 4 s)) 30 20 20)
      (km/rect (- x (* 50 s)) peak (* 100 s) (* 16 s) 30 20 20)
      (km/rect (- x (* 38 s)) (- peak (* 3 s)) (* 76 s) (* 5 s)
               255 (int (+ 80 (* 30 (sin (* 2 (km/time)))))) 30))
    (draw-ash 0.9)
    (text-center "ASHMOOR" (* 70 s) (* 6.0 s) 245 200 140 255)
    (text-center "a tale of the ash moors" (* 120 s) (* 2.0 s) 220 170 120 230)
    (text-center "Seed (optional):" (* 300 s) (* 1.5 s) 200 180 150 220)
    (let ((bw (* 220 s)) (bh (* 24 s))
          (bx (/ (- screen-w (* 220 s)) 2)) (by (* 320 s)))
      (km/rect bx by bw bh 30 24 20 230)
      (km/rect-lines bx by bw bh 1 200 150 100 220)
      (text (string-append (game-seed-input game) (if (even? (int (* 2 (km/time)))) "_" ""))
            (+ bx (* 8 s)) (+ by (* 7 s)) (* 1.5 s) 255 210 150 255))
    (text-center (if (game-new-shifting? game)
                     "New dungeons from your seed. The moor and quests stay the same."
                     "The same dungeons for every player.")
                 (* 448 s) (* 1.2 s) 200 180 150 220)
    (text-center "ESC to quit" (* 474 s) (* 1.2 s) 170 140 110 200)))

(define (draw-chargen)
  (let* ((s (ui-scale))
         (active-col (game-chargen-column game))
         (total-w (* chargen-width s))
         (x0 (chargen-x screen-w screen-h))
         (draw-col
           (lambda (col-idx title items sel-idx name-fn)
             (let* ((box (chargen-column-rect screen-w screen-h col-idx))
                    (cx (car box)) (top (cadr box)) (cw (caddr box)) (ch (cadddr box))
                    (active? (= col-idx active-col)))
               (km/rect cx top cw ch (if active? 44 28) (if active? 33 22) (if active? 24 18) 240)
               (km/rect-lines cx top cw ch (if active? 2 1)
                              (if active? 245 165) (if active? 210 140) (if active? 135 100) 255)
               (km/rect cx top cw (* 26 s) (if active? 96 54) (if active? 68 40) (if active? 42 28) 255)
               (text title (+ cx (* 12 s)) (+ top (* 7 s)) (* 1.35 s) 245 225 180 255)
               (let loop ((xs items) (i 0))
                 (when (pair? xs)
                   (let* ((r (chargen-item-rect screen-w screen-h col-idx i))
                          (rx (car r)) (ry (cadr r)) (rw (caddr r)) (rh (cadddr r))
                          (sel? (= i sel-idx)))
                     (km/rect rx ry rw rh
                              (if sel? (if active? 110 74) 36)
                              (if sel? (if active? 80 54) 28)
                              (if sel? (if active? 48 34) 22) 245)
                     (km/rect-lines rx ry rw rh
                                    (if sel? 2 1) 200 170 120 220)
                     (text (name-fn (car xs)) (+ cx (* 18 s)) (+ ry (* 7 s)) (* 1.35 s)
                           (if sel? 255 210) (if sel? 225 185) 145 255))
                   (loop (cdr xs) (+ i 1))))))))
    (gradient 0 screen-h '(30 20 18) '(10 8 8) 12)
    (text-center "WHO ARE YOU, OUTLANDER?" (* 24 s) (* 2.2 s) 245 200 140 255)
    (draw-col 0 "CLASS" (append (map class-name classes) '("+ Custom Class"))
              (game-class-index game) (lambda (name) name))
    (draw-col 1 "RACE" races (game-race-index game) race-name)
    (draw-col 2 "BIRTHSIGN" birthsigns (game-birthsign-index game) birthsign-name)
    ;; Live summary box
    (let* ((custom? (= (game-class-index game) (length classes)))
           (cls (and (not custom?) (list-ref classes (game-class-index game))))
           (race (list-ref races (game-race-index game)))
           (sign (list-ref birthsigns (game-birthsign-index game)))
           (preview (if custom? (game-custom-preview game) (make-character cls race sign)))
           (sy (* 390 s))
           (sh (* 116 s)))
      (km/rect x0 sy total-w sh 32 24 19 240)
      (km/rect-lines x0 sy total-w sh 1 200 170 120 255)
      (text (string-append (race-name race) " " (if custom? (game-custom-name game) (class-name cls))
                           " — " (birthsign-name sign) "   |   " (vitals-line preview))
            (+ x0 (* 14 s)) (+ sy (* 10 s)) (* 1.25 s) 245 220 155 255)
      (text (if custom?
                "Press ENTER to name your own calling and choose its attributes and skills."
                (class-desc cls))
            (+ x0 (* 14 s)) (+ sy (* 30 s)) (* 1.05 s) 220 205 180 255)
      (text (race-desc race) (+ x0 (* 14 s)) (+ sy (* 48 s)) (* 1.05 s) 235 195 150 255)
      (text (string-append "Sign: " (birthsign-power sign) "  |  Drawback: " (birthsign-drawback sign))
            (+ x0 (* 14 s)) (+ sy (* 66 s)) (* 1.05 s) 190 220 190 255)
      (unless custom?
        (text (string-append "Major: " (join (map title-case (class-majors cls)))
                             "   Minor: " (join (map title-case (class-minors cls))))
              (+ x0 (* 14 s)) (+ sy (* 84 s)) (* 1.0 s) 175 205 235 255)
        (text (string-append "Traits: " (join (map title-case (character-traits preview))))
              (+ x0 (* 14 s)) (+ sy (* 100 s)) (* 1.0 s) 175 205 235 255)))
    (text-center "A/D or Left/Right column   W/S choose   ENTER begin   ESC back"
                 (- screen-h (* 24 s)) (* 1.3 s) 170 150 120 255)))

(define (vitals-line c)
  (define (stat label value) (string-append label (if c (number->string (value c)) "--")))
  (string-append (stat "HP " max-health) "  " (stat "MP " max-magicka) "  " (stat "FAT " max-fatigue)))

(define (draw-custom-class)
  (let* ((s (ui-scale))
         (section (game-custom-section game))
         (majors (game-custom-majors game))
         (minors (game-custom-minors game))
         (problem (game-custom-problem game))
         (box (lambda (sec title)
                (let* ((r (custom-box-rect screen-w screen-h sec)) (active? (eq? sec section))
                       (x (car r)) (y (cadr r)) (w (caddr r)) (h (cadddr r)))
                  (km/rect x y w h (if active? 44 28) (if active? 33 22) (if active? 24 18) 240)
                  (km/rect x y w (* 20 s) (if active? 96 54) (if active? 68 40) (if active? 42 28) 255)
                  (km/rect-lines x y w h (if active? 2 1)
                                 (if active? 245 165) (if active? 210 140) (if active? 135 100) 255)
                  (text title (+ x (* 10 s)) (+ y (* 5 s)) (* 1.3 s) 245 225 180 255))))
         (draw-picks
           (lambda (sec title limit names picks clashes note)
             (let ((active? (eq? sec section)))
               (box sec (string-append title " " (number->string (length picks)) "/"
                                       (number->string limit)))
               (let loop ((ns names) (i 0))
                 (when (pair? ns)
                   (let* ((name (car ns))
                          (r (custom-item-rect screen-w screen-h sec i))
                          (x (- (car r) (* 6 s)))
                          (y (+ (cadr r) (* 3 s)))
                          (picked? (memq name picks))
                          (clash? (memq name clashes)))
                     (when (and active? (= i (game-custom-index game)))
                       (km/rect (car r) (cadr r) (caddr r) (cadddr r) 110 80 48 255))
                     (text (string-append (if picked? "[x] " "[ ] ") (title-case name))
                           (+ x (* 12 s)) y (* 1.3 s)
                           (if (or picked? (not clash?)) 255 140)
                           (cond ((and picked? clash?) 110) (picked? 220) (clash? 125) (else 205))
                           (cond ((and picked? clash?) 90) (picked? 120) (clash? 105) (else 180))
                           255)
                     (when clash?
                       (text note (+ x (* 200 s)) y (* 1.1 s) 170 150 120 255)))
                   (loop (cdr ns) (+ i 1))))))))
    (gradient 0 screen-h '(30 20 18) '(10 8 8) 12)
    (text-center "FORGE YOUR OWN CALLING" (* 20 s) (* 2.2 s) 245 200 140 255)
    (box 'name "NAME")
    (text (string-append (game-custom-name game)
                         (if (and (eq? section 'name) (even? (int (* 2 (km/time))))) "_" ""))
          (+ (chargen-x screen-w screen-h) (* 12 s)) (* 85 s) (* 1.5 s) 255 210 150 255)
    (box 'specialization "SPECIALIZATION")
    (let loop ((specs specializations) (i 0))
      (when (pair? specs)
        (let ((chosen? (eq? (car specs) (game-custom-specialization game)))
              (r (custom-item-rect screen-w screen-h 'specialization i)))
          (text (string-append (if chosen? "[x] " "[ ] ") (title-case (car specs)))
                (+ (car r) (* 6 s)) (+ (cadr r) (* 5 s)) (* 1.4 s)
                255 (if chosen? 220 205) (if chosen? 120 180) 255))
        (loop (cdr specs) (+ i 1))))
    (draw-picks 'favored "FAVORED ATTRIBUTES" 2 attributes (game-custom-favored game) '() "")
    (draw-picks 'majors "MAJOR SKILLS" 3 skills majors minors "minor")
    (draw-picks 'minors "MINOR SKILLS" 2 skills minors majors "major")
    (let* ((r (custom-box-rect screen-w screen-h 'status)) (x0 (car r)) (sy (cadr r)))
      (km/rect x0 sy (caddr r) (cadddr r) 32 24 19 240)
      (km/rect-lines x0 sy (caddr r) (cadddr r) 1 200 170 120 255)
      (text (string-append (race-name (list-ref races (game-race-index game))) "  |  "
                           (birthsign-name (list-ref birthsigns (game-birthsign-index game))) "  |  "
                           (vitals-line (game-custom-preview game)))
            (+ x0 (* 14 s)) (+ sy (* 10 s)) (* 1.3 s) 245 220 155 255)
      (text (or problem "Ready. Press ENTER to begin.")
            (+ x0 (* 14 s)) (+ sy (* 33 s)) (* 1.3 s)
            (if problem 255 150) (if problem 150 230) (if problem 110 150) 255))
    (text-center "TAB or Left/Right section   Up/Down choose   SPACE toggle   ENTER begin   ESC back"
                 (- screen-h (* 24 s)) (* 1.3 s) 170 150 120 255)))

(define (join strs)
  (if (null? (cdr strs)) (car strs) (string-append (car strs) ", " (join (cdr strs)))))

(define (km-draw)
  (sync-viewport!)
  (if (editing?) (draw-editor!) (draw-game)))

(define (draw-game)
  (km/clear 10 8 8)
  (case (game-state game)
    ((title) (draw-title))
    ((chargen) (draw-chargen))
    ((custom-class) (draw-custom-class))
    (else
     (draw-world)
     (case (game-state game)
       ((explore)
        (draw-weapon)
        (when (> (game-veil-time game) 0.0)
          (km/rect 0 0 screen-w screen-h 90 60 150 42))
        (when (> (game-murmur-time game) 0.0)
          (km/rect 0 0 screen-w screen-h 145 45 190 (int (* 190 (game-murmur-time game)))))
        (when (> (game-hurt-time game) 0.0)
          (km/rect 0 0 screen-w screen-h 180 0 0 (int (* 300 (game-hurt-time game)))))
        (when (> (game-block-time game) 0.0)
          (km/rect 0 0 screen-w screen-h 240 210 110 (int (* 180 (game-block-time game)))))
        (draw-hud)
        (draw-key-hints))
       ((dialogue) (draw-dialogue))
       ((quest-site) (draw-quest-site))
       ((arrest) (draw-arrest))
       ((chest) (draw-chest))
       ((graft) (draw-graft))
       ((spellmake) (draw-spellmake))
       ((enchant) (draw-enchant))
       ((book) (draw-book))
       ((inventory) (draw-inventory))
       ((journal) (draw-journal))
       ((sheet) (draw-sheet))
       ((levelup) (draw-levelup))
       ((paused)
        (let ((s (ui-scale)))
          (km/rect 0 0 screen-w screen-h 0 0 0 160)
          (text-center "PAUSED" (- (/ screen-h 2) (* 50 s)) (* 3.0 s) 245 200 140 255)))
       ((dead)
        (let ((s (ui-scale)))
          (km/rect 0 0 screen-w screen-h 90 0 0 170)
          (text-center "YOU HAVE DIED" (- (/ screen-h 2) (* 70 s)) (* 4.0 s) 255 200 180 255)
          (text-center (string-append "Level " (number->string (character-level (game-character game)))
                                      "   Foes slain " (number->string (game-kills game))
                                      "   " (hours->clock (game-hours game)))
                       (- (/ screen-h 2) (* 10 s)) (* 1.5 s) 230 200 180 255))))))
  (draw-buttons)
  (draw-pointer))
;; The world editor

(include "ashmoor/editor.scm")
