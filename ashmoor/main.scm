;; Ashmoor cartridge: input, the first-person view, and menus.
;; Game rules live in lib/ashmoor/.
(import (scheme base) (scheme cxr) (scheme inexact) (scheme process-context)
        (ashmoor world) (ashmoor raycast) (ashmoor character) (ashmoor combat)
        (ashmoor creature) (ashmoor dialogue) (ashmoor weapons) (ashmoor magic)
        (ashmoor game))

(define game (make-game))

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
(define zbuf (make-vector columns 1e30))

(define (clamp v lo hi) (max lo (min hi v)))
(define (lerp a b t) (+ a (* (- b a) t)))
(define (int v) (exact (floor v)))

(define (ui-scale)
  (clamp (min (/ screen-w 960.0) (/ screen-h 540.0)) 0.75 2.0))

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
      (set! zbuf (make-vector columns 1e30))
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
;; 'space' (32) triggers hold-to-charge in explore mode and confirm in menus.
(define key-codes
  (append
    '((13 . return) (27 . escape) (8 . backspace) (32 . space) (9 . tab)
      (128 . left) (129 . right) (130 . up) (131 . down)
      (91 . prev-spell) (93 . next-spell))
    (map (lambda (c) (cons (char->integer c) (string->symbol (string c))))
         (string->list "wasdefhqrjcmx"))
    (map (lambda (c) (cons (char->integer c) c)) (string->list "0123456789"))))

(define (any-down? . codes)
  (and (pair? codes)
       (or (km/key-down? (car codes)) (apply any-down? (cdr codes)))))

;; The later direction wins when both are held.
(define (axis negative? positive?)
  (cond (positive? 1) (negative? -1) (else 0)))

(define mouse-yaw-sensitivity 0.0025) ; radians per pixel
(define mouse-pitch-sensitivity 1.0)  ; horizon pixels per pixel

(define (km-update frame-dt)
  (sync-viewport!)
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
                             (not (and uncaptured-by-esc? (= code 27)))
                             (not (and started-in-explore? (= code 32))))
                    (game-key! game sym))))
              key-codes)
    ;; Click captures the mouse for relative look; hold Space/LMB to charge, B/RMB to block.
    (if (eq? (game-state game) 'explore)
        (begin
          (when (km/mouse-pressed? 0)
            (if (km/mouse-captured?)
                (game-begin-charge! game)
                (km/mouse-capture! #t)))
          (when (and started-in-explore? (km/key-pressed? 32))
            (game-begin-charge! game))
          (when (and (game-charging? game)
                     (not (km/key-down? 32))
                     (not (and (km/mouse-captured?) (km/mouse-down? 0))))
            (game-release-charge! game))
          (game-set-block! game (or (km/key-down? 98) (km/mouse-down? 2)))
          (when (km/mouse-captured?)
            (game-turn! game (* mouse-yaw-sensitivity (km/mouse-dx)))
            (let ((max-pitch (int (* 0.34 screen-h))))
              (set! look-pitch (clamp (- look-pitch (* mouse-pitch-sensitivity (km/mouse-dy)))
                                      (- max-pitch) max-pitch)))))
        (begin
          (game-set-block! game #f)
          (when (km/mouse-captured?)
            (km/mouse-capture! #f))))
    (set! horizon (+ base-horizon look-pitch))
    (game-update! game dt
                  (axis (any-down? 115 131) (any-down? 119 130))
                  (axis (km/key-down? 97) (km/key-down? 100))
                  (axis (km/key-down? 128) (km/key-down? 129)))
    (for-each (lambda (s) (ash-update! s dt)) ash)
    (publish-state!)))

(define (publish-state!)
  (km/set-state! "screen" (game-state game))
  (unless (memq (game-state game) '(title chargen))
    (let ((c (game-character game)))
      (km/set-state! "seed" (game-seed game))
      (km/set-state! "location" (world-name (game-world game)))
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
    (#\V 80 65 95) (#\G 150 255 170)))

(define art-npc
  '("......hhhh......" ".....hhhhhh....." "....hhhhhhhh...." "....hhsssshh...."
    "....hhksskhh...." "....hhsssshh...." ".....hssssh....." "......hssh......"
    ".....RRRRRR....." "....RRRyyRRR...." "...RRRRyyRRRR..." "...RRRRRRRRRR..."
    "..sRRRRRRRRRRs.." "..sRRRrRRrRRRs.." "...RRRrRRrRRR..." "...RRRrRRrRRR..."
    "...RRRrRRrRRR..." "..RRRRrRRrRRRR.." "..RRRRrRRrRRRR.." "..RRRRrRRrRRRR.."
    ".RRRRRrRRrRRRRR." ".RRRRRrRRrRRRRR." ".rrrrrrrrrrrrrr." "..kkk......kkk.."))

(define art-npc-orlo
  '(".....kkkkkk....." "....kggggggk...." "....hssssssh...." "....hsksskeh...."
    "....hssssssh...." ".....hBBBBh....." "...wwBBwwBBww..." "..wwgwwwwwwgww.."
    "..sswwwwwwwwss.." ".mM.wwrwwrww.ww." ".mM.wwrwwrww.ss." ".mM.wwBBBBww...."
    ".m..wwwwwwww...." "....wwgwwgww...." "....wwrwwrww...." "...wwwwwwwwww..."
    "...gwwwwwwwwg..." "...gwwBBBBwwg..." "...BBBB..BBBB..." "...BBB....BBB..."
    "...hh......hh..." "...hh......hh..." "..kkk......kkk.." "..kkk......kkk.."))

(define art-npc-mirella
  '("....VVVVVVVV...." "..VVVyyyyyyVVV.." ".VVVVVVVVVVVVVV." "....VVssssVV...."
    "....VskssksV...." "....VssssssV...." ".....VssssV....." "....cCCCCCCc...."
    "...cCVVVVVVCc..." "..ccVVVyyVVVcc.." "..sVVVVVVVVVVs.." "..sVVVVVVVVcGs.."
    "...VVVcVVcVcGc.." "...VVVcVVcVcCc.." "...VVVcVVcV.c..." "..VVVVcVVcVV...."
    "..VVVVcVVcVV...." ".VVVVVcVVcVVV..." ".VVVVVcVVcVVV..." ".vvvvvvVVvvvvv.."
    ".vvvvvYYYYvvvv.." "..vvv......vvv.." "..kkk......kkk.." "..kkk......kkk.."))

(define art-npc-barnaby
  '(".....YYYYYY....." "....YvvvvvvY...." "....vyyyyyyv...." "....vssssssv...."
    "....vskssksv...."  "....vwwwwwsv...." ".....wwwwww....." "......wwww......"
    "...VVVyyyyVVV..." "..VVyVVVVVVyVV.." "..sVVVVyyVVVys.." "..sVVVyVVyVVyY.."
    "...VVVVVVVVVyO.." "...VVyVVVVVVyY.." "...VVVVVVyVVY..." "..VVVVVVVVVVV..."
    "..VVyVVVVVVyVV.." ".VVVVVVyyVVVVV.." ".VVyVVVVVVVVyV.." ".vvvvvyyyyvvvv.."
    ".vvvvvvvvvvvvv.." "..vvv......vvv.." "..kkk......kkk.." "..kkk......kkk.."))

(define art-skeleton
  '("......wwww......" ".....wwwwww....." ".....wkwwkw....." ".....wewwew....."
    ".....wwkkww....." "......wkkw......" ".......ww......." "....wwwwwwww...."
    "...w..wggw..w..." "...w.wwggww.w..." "..w...wggw...w.." "..w..wwggww..w.."
    "..m...wggw...m.." "..m...wwww...w.." "..m....ww....w.." "..m...wwww......"
    "..m..ww..ww....." ".....w....w....." ".....w....w....." ".....w....w....."
    ".....g....g....." ".....w....w....." "....ww....ww...." "....gg....gg...."))

(define art-wight
  '("....y.y..y.y...." "....yyyyyyyy...." "....vvvvvvvv...." "...vvkkkkkkvv..."
    "...vvkGkkGkvv..." "...vvkkkkkkvv..." "...vvvkwwkvvv..." "..vvvvvvvvvvvv.."
    ".vvVVvvvvvvVVvv." ".vVVvvvyyvvvVVv." "mvVVvvvvvvvvVVv." "mvVVvvvvvvvvVVv."
    "mwVVvvvvvvvvVVw." "m.VVvvvvvvvvVV.." "m.VVvvvvvvvvVV.." "m.VVvvvvvvvvVV.."
    "m.VvvvvvvvvvvV.." "..VvvvvvvvvvvV.." "..vvvvvvvvvvvv.." "..vvvvvvvvvvvv.."
    ".vvvvvvvvvvvvvv." ".vVvvVvvvVvvVvv." "vvVvvVvvvVvvVvvv" "v.v.v.v..v.v.v.v"))

(define art-rat
  '("................" "...........bb..." "....BBBBB.bbbb.." "..BBbbbbbBbbeb.."
    ".Bbbbbbbbbbbbbbp" "pBbbbbbbbbbbbbb." "p.Bbbbbbbbbbbb.." ".p.BBBBBBBBBB..."
    "..p.p..p..p....." "................"))

(define art-gulp-hound
  '("....rr....rr...." "...rRrrrrrrRr..." "..rRwkwkwkwkRr.." "..RkpkkkkkkpkR.."
    ".RRkpkkppkkpkRR." ".rRkwkwkwkwkwRr." ".rrRRReeeReRRrr." "..BBbRRRRRRbBB.."
    ".BbbbbpbbpbbbbB." ".bbBbbbbbbbbBbb." "..Bbb..bb..bbB.." "..bb...bb...bb.."
    "..kk...kk...kk.." "................"))

(define art-chitin-stalker
  '("..w.vv....vv.w.." "..wwvVvvvvVvww.." "...vVkekkekVv..." "...VvkwkkwkVv..."
    "..GVvvvvvvvvVG.." "..G.vVccccVv.G.." "...vvVvvvvVvv..." "..c.vVVVVVVv.c.."
    "..c.vvGccGvv.c.." ".c..vVvvvvVv..c." ".v..vVVVVVVv..v." ".v...vv..vv...v."
    ".V...vv..vv...V." ".....vV..Vv....." ".....vV..Vv....." "....vV....Vv...."
    "....vv....vv...." "...vv......vv..." "...kk......kk..." "................"))

(define art-lantern-maw
  '(".......OO......." "......oOOo......" ".......yy......." "......vVVv......"
    ".....vv..vv....." "....rRRRRRRr...." "...rRwkwkwkRr..." "..RRkpkkkkpkRR.."
    "..RkpkkppkkpkR.." "..RkpkkkkkkpkR.." "..rRkwkwkwkwRr.." "...rRRcGGcRRr..."
    "....vVccccVv...." "...vvVcGGcVvv..." "...vVvv..vvVv..." "..vvV.c..c.Vvv.."
    "..vv..G..G..vv.." "..v...c..c...v.." "..v..........v.." "...v..G..G..v..."
    "................" "................"))

(define art-mire-shoggoth
  '("......vVVv......" "....vVVccVVv...." "...VVwkVVkwVV..." "..vVcCGvvGecVv.."
    ".vVVVvvVVvvVVVv." ".vVcVVekkeVVcVv." "vVVvVwkVVkwVvVVv" "vVccVVVVVVVVccVv"
    "vVVvVcGvvGcVvVVv" "vVVVVwkVVkwVVVVv" "vvVvcVVVVVVcvVvv" "vvVVVVccGccVVVvv"
    ".vvVvcVvvVcVvvv." ".vvvvVVccVVvvvv." ".v.vvVVVVVVvv.v." "v..vVVv..vVVv..v"
    "v..vvv.vv.vvv..v" "...vv..vv..vv..." "...c...vv...c..." "................"))

(define art-sunken-thrall
  '("......mMMm......" ".....mCggCm....." "....mgkGkgkm...." "....mggppggm...."
    ".....mggggm....." "....vvMMMMvv...." "...vVmcCCcmVv..." "..vVmmCCCCmmVv.."
    "..mVmmgMMgmmVm.." "..m.mmcCCcmm.m.." "..c.mmMggMmm.c.." "..v.mmMMMMmm.v.."
    "....mVmmmmVm...." "....vVmmmmVv...." "....mmM..Mmm...." "....mmM..Mmm...."
    "....cMM..MMc...." "....mmM..Mmm...." "....vMM..MMv...." "....mMM..MMm...."
    "....MMM..MMM...." "...mMM....MMm..." "...vvv....vvv..." "................"))

(define art-pale-choirist
  '("......wwww......" ".....wwggww....." "....wwkwwkww...." "....wwkkkkww...."
    "....wwkppkww...." ".....wwkkww....." "......wggw......" "....wVVggVVw...."
    "...wwVgCCgVww..." "..CwwVggggVwwC.." "..yYwVgwwgVwYy.." "..yYwVggggVwYy.."
    "...wwVggggVww..." "...wwVVggVVww..." "...wVggggggVw..." "...wVggggggVw..."
    "..wwVggwwggVww.." "..wwVggggggVww.." "..wwVggwwggVww.." ".wwwVVggggVVwww."
    ".wwwVVVVVVVVwww." ".gwwVVggggVVwwg." ".C.wV.g..g.Vw.C." "................"))

(define art-ocular-sentinel
  '("...v..vVVv..v..." "..vV.vCCCCv.Vv.." "..VvCCCCCCCCvV.." ".vvCCwwwwwwCCvv."
    ".vCCwwrrrrwwCCv." "vVCwwrRyyRrwCCVv" "vVCwwrRkkRrwCCVv" "vVCwwrRGGRrwCCVv"
    "vVCwwrRkkRrwCCVv" ".vCCwwrRrrwwCCv." ".vvCCwwwwwwCCvv." "..VvCCrrrrCCvV.."
    "..vV.vCCCCv.Vv.." "...v..vvvv..v..." "..vV.v.vv.v.Vv.." ".vV.v..vv..v.Vv."
    ".v..V..vV..V..v." "v...v..vV..v...v" "....p......p...." "................"))

(define art-hollow-choir
  '("..yY..vVVv..Yy.." "..YywVwkkwVwYy.." "...vVwkGkwVv...." "..vVVrRRRRrVVv.."
    ".vVVrRwkwkwRrVV." ".vVVRkpkkkpkRVv." ".vVVrRkwkwRrVVv." ".wVVvvCCCCvvVVw."
    "wwVVvCwkkwCvVVww" "ggVVvCGGGGCvVVgg" "yYVVvVwkkwVvVVYy" "YywVvVVrrVVvVwYy"
    ".wwVVvRkkRvVVww." ".ggVVvVwwVvVVgg." ".wwVVVVyyVVVVww." "wwVVvvCCCCvvVVww"
    "ggVVvVwwwwVvVVgg" "vVVVVvVggVvVVVVv" "vVVvVVVyyVVVvVVv" "vVvvVvvvvvvVvvVv"
    "vVv.VvVVVVvV.vVv" "vv..vVVvvVVv..vv" "C...vv.CC.vv...C" "................"))

(define art-reliquary
  '("....oOOo...." "....oOOo...." "...yyyyyy..." "....YyyY...." "...yyyyyy..."
    "..yyYooYyy.." "..yyoOOoyy.." "..yyYooYyy.." "...yyyyyy..." "....YyyY...."
    "...yyyyyy..." "..YYYYYYYY.."))

(define art-gold
  '("............" "............" ".....yy....." "....yYyy...." "...yyyYyy..."
    "..yYyyyyYy.." ".yyyYyyyyYy." "YYYYYYYYYYYY"))

(define art-potion
  '("...hh..." "...CC..." "...CC..." "..CccC.." ".CccccC." "CccccccC"
    "CccccccC" "CccccccC" "CccccccC" ".CccccC." "..CCCC.." "........"))

(define art-dart
  '("..oooo.." ".oOOOOo." "oOOOOOOo" "oOOyyOOo" "oOOyyOOo" "oOOOOOOo" ".oOOOOo." "..oooo.."))

(define art-bile
  '("..cccc.." ".cGGGGc." "cGGCCGGc" "cGcGGcGc" "cGGCCGGc" "cGGGGGGc" ".kcccck." "..kkkk.."))

(define (art->texture rows)
  (let* ((h (length rows)) (w (string-length (car rows)))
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

(define (house-shade x y n)
  (cond ((or (< x 3) (> x 28) (< y 3) (<= 15 y 17) (= (abs (- x (- 31 y))) 1))
         (scale-rgb n 85 58 36))
        ((and (<= 11 x 20) (<= 5 y 12))
         (if (or (= x 15) (= x 16) (= y 8)) (scale-rgb n 85 58 36) (list 60 55 40)))
        (else (scale-rgb n 205 192 168))))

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

(define (stairs-shade x y n)
  (if (< (modulo y 6) 2) (scale-rgb n 150 145 135) (scale-rgb n 85 80 75)))

(define wall-textures #f)
(define sprites #f)
(define weapon-tex #f)
(define graft-preview-tex #f)
(define cached-weapon-id #f)
(define cached-preview-id #f)

(define (ensure-weapon-tex! w)
  (when (and weapon-tex (not (eq? (weapon-id w) cached-weapon-id)))
    (paint-rows! weapon-tex (weapon-sprite-rows w) weapon-palette)
    (set! cached-weapon-id (weapon-id w))))

(define (ensure-preview-tex! w)
  (when (and graft-preview-tex (not (eq? (weapon-id w) cached-preview-id)))
    (paint-rows! graft-preview-tex (weapon-sprite-rows w) weapon-palette)
    (set! cached-preview-id (weapon-id w))))

(define (km-init)
  (sync-viewport!)
  (set! wall-textures
    (vector #f
            (paint-texture (tiled stone-shade)) (paint-texture (tiled house-shade))
            (paint-texture (tiled cliff-shade)) (paint-texture door-stories)
            (paint-texture (tiled stairs-shade)) (paint-texture (tiled shrine-shade))
            (paint-texture (tiled moss-shade))))
  (set! sprites
    (list (cons 'npc (art->texture art-npc))
          (cons 'npc-orlo (art->texture art-npc-orlo))
          (cons 'npc-mirella (art->texture art-npc-mirella))
          (cons 'npc-barnaby (art->texture art-npc-barnaby))
          (cons 'skeleton (art->texture art-skeleton))
          (cons 'wight (art->texture art-wight))
          (cons 'rat (art->texture art-rat))
          (cons 'gulp-hound (art->texture art-gulp-hound))
          (cons 'chitin-stalker (art->texture art-chitin-stalker))
          (cons 'lantern-maw (art->texture art-lantern-maw))
          (cons 'mire-shoggoth (art->texture art-mire-shoggoth))
          (cons 'sunken-thrall (art->texture art-sunken-thrall))
          (cons 'pale-choirist (art->texture art-pale-choirist))
          (cons 'ocular-sentinel (art->texture art-ocular-sentinel))
          (cons 'hollow-choir (art->texture art-hollow-choir))
          (cons 'reliquary (art->texture art-reliquary))
          (cons 'gold (art->texture art-gold))
          (cons 'potion (art->texture art-potion))
          (cons 'dart (art->texture art-dart))
          (cons 'bile (art->texture art-bile))))
  (set! weapon-tex (km/create-texture 16 24 "nearest"))
  (set! graft-preview-tex (km/create-texture 16 24 "nearest"))
  (set! cached-weapon-id #f)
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

(define (in-town?) (eq? (world-kind (game-world game)) 'town))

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

;; Walls

(define (draw-walls)
  (let* ((a (game-angle game)) (dx (cos a)) (dy (sin a))
         (plx (* (- dy) plane-len)) (ply (* dx plane-len))
         (px (game-px game)) (py (game-py game))
         (dz (game-vault-z game))
         (w (game-world game)) (town? (in-town?))
         (stories (if town? 2 1))
         (light (if town? (daylight) 1.0))
         (fog (sky-horizon light))
         (flicker (+ 0.93 (* 0.07 (sin (* 11 (km/time)))))))
    (let loop ((c 0) (fog-rects '()))
      (if (= c columns)
          (when town? (km/draw-rects-instanced fog-rects))
          (let* ((cam (- (/ (* 2 (+ (* c col-w) (/ col-w 2.0))) screen-w) 1))
                 (rdx (+ dx (* plx cam))) (rdy (+ dy (* ply cam))))
            (call-with-values
              (lambda () (cast-ray w px py rdx rdy))
              (lambda (dist tile side hit)
                (let* ((dist (max dist 0.05))
                       (line (/ focal dist))
                       (floor-y (+ horizon (* (+ 0.5 dz) line)))
                       (top (- floor-y (* stories line)))
                       (tx (int (* hit 32)))
                       (tx (if (or (and (= side 0) (> rdx 0)) (and (= side 1) (< rdy 0))) (- 31 tx) tx))
                       (side-shade (if (= side 1) 0.8 1.0))
                       (shade (if town?
                                  (* light side-shade)
                                  (/ (* side-shade flicker) (+ 1 (* 0.06 dist dist)))))
                       (v (int (* 255 shade)))
                       (haze (if town? (clamp (/ (- dist 5) 18) 0 0.85) 0)))
                  (vector-set! zbuf c dist)
                  (km/sprite (vector-ref wall-textures tile) tx (- 64 (* 32 stories)) 1 (* 32 stories)
                             (* c col-w) top col-w (* stories line)
                             0 #f #f v (if town? v (int (* 215 shade))) (if town? v (int (* 170 shade))) 255)
                  (loop (+ c 1)
                        (if (> haze 0)
                            (cons (list (* c col-w) top col-w (* stories line)
                                        (int (car fog)) (int (cadr fog)) (int (caddr fog)) (int (* 255 haze)))
                                  fog-rects)
                            fog-rects))))))))))

;; Billboards: (kind x y height elevation flash windup-frac staggered? alive? harvested?)

(define (npc-kind? k)
  (and (memq k '(npc npc-orlo npc-mirella npc-barnaby)) #t))

(define (billboards)
  (append
    (map (lambda (it) (list (item-kind it) (item-x it) (item-y it)
                            (cond ((npc-kind? (item-kind it)) 0.95)
                                  ((eq? (item-kind it) 'reliquary) 0.35)
                                  ((eq? (item-kind it) 'gold) 0.22)
                                  (else 0.3))
                            0 0 0.0 #f #t #t))
         (game-items game))
    (map (lambda (cr)
           (let* ((alive? (creature-alive? cr))
                  (wfrac (if (creature-winding? cr)
                             (clamp (- 1.0 (/ (creature-windup cr)
                                              (max 0.05 (creature-windup-duration cr))))
                                    0.0 1.0)
                             0.0)))
             (list (creature-kind cr) (creature-x cr) (creature-y cr)
                   (if alive? (creature-scale cr) (* 0.28 (creature-scale cr)))
                   0 (creature-flash cr) wfrac (creature-staggered? cr)
                   alive? (creature-harvested? cr))))
         (game-creatures game))
    (map (lambda (p) (list (projectile-kind p) (projectile-x p) (projectile-y p)
                           0.2 0.35 0 0.0 #f #t #t))
         (game-projectiles game))))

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
         (dz (game-vault-z game))
         (town? (in-town?))
         (light (if town? (daylight) 1.0))
         (detect? (> (game-detect-time game) 0.0))
         (true-sight? (weapon-has-trait? (game-weapon game) 'true-sight))
         (placed
           (map (lambda (b)
                  (let ((rx (- (cadr b) px)) (ry (- (caddr b) py)))
                    (cons (* inv (+ (* (- ply) rx) (* plx ry)))
                          (cons (* inv (- (* dy rx) (* dx ry))) b))))
                (billboards))))
    (for-each
      (lambda (p)
        (let ((depth (car p)) (tx (cadr p)) (b (cddr p)))
          (when (> depth 0.2)
            (let* ((entry (assq (car b) sprites))
                   (art (if entry (cdr entry) (cdr (assq 'rat sprites))))
                   (tex (vector-ref art 0)) (aw (vector-ref art 1)) (ah (vector-ref art 2))
                   (wfrac (list-ref b 6))
                   (winding? (> wfrac 0.0))
                   (staggered? (list-ref b 7))
                   (alive? (list-ref b 8))
                   (harvested? (list-ref b 9))
                   (creature? (not (or (npc-kind? (car b))
                                       (memq (car b) '(reliquary gold potion dart bile)))))
                   (sense-glow? (and creature? alive?
                                     (or detect? (and true-sight? (< depth 6.0)))))
                   (wobble (if staggered? (* 6 (sin (* 45 (km/time)))) 0))
                   (hscale (if winding? (+ 1.0 (* 0.12 wfrac)) 1.0))
                   (hpx (/ (* focal (list-ref b 3) hscale) depth))
                   (wpx (* hpx (/ aw ah) (if alive? 1.0 1.45)))
                   (cx (+ (* (/ screen-w 2) (+ 1 (/ tx depth))) wobble))
                   (floor-y (+ horizon (* focal (+ 0.5 dz) (/ 1.0 depth))))
                   (lift (if winding? (* 0.06 hpx) 0))
                   (top (- floor-y hpx lift (/ (* focal (list-ref b 4)) depth)))
                   (left (- cx (/ wpx 2)))
                   (base-shade (if town? light (/ 1 (+ 1 (* 0.06 depth depth)))))
                   (shade (cond (sense-glow? (max base-shade 0.85))
                                ((and creature? (not alive?) harvested?) (* 0.45 base-shade))
                                (else base-shade)))
                   (hurt? (> (list-ref b 5) 0))
                   (glow? (memq (car b) '(dart bile reliquary)))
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
                                            (town? 255)
                                            (else 210))
                                      (if glow? 1 shade))
                                   0 255))))
              (do ((c (max 0 (int (/ left col-w))) (+ c 1)))
                  ((or (>= c columns) (> (* c col-w) (+ left wpx))))
                (when (< depth (vector-ref zbuf c))
                  (let ((sx (clamp (int (* aw (/ (- (+ (* c col-w) (/ col-w 2.0)) left) wpx))) 0 (- aw 1))))
                    (km/sprite tex sx 0 1 ah (* c col-w) top col-w hpx 0 #f #f r g bl 255))))
              ;; Windup telegraph bar above charging foes
              (when (and winding? alive? (< depth 8.0))
                (let* ((bw (clamp (* 0.55 wpx) 22 96))
                       (bx (- cx (/ bw 2)))
                       (by (- top 10)))
                  (km/rect bx by bw 5 24 12 10 210)
                  (km/rect bx by (* bw wfrac) 5 255 (int (* 190 (- 1.0 wfrac))) 40 255)
                  (km/rect-lines bx by bw 5 1 255 210 140 230)))))))
      (sort-by car placed))))

;; First-person weapon rendered from (weapon-sprite-rows (game-weapon game)).
(define (draw-weapon)
  (let* ((w (game-weapon game))
         (s (ui-scale))
         (t (/ (game-swing-time game) 0.3))
         (swinging? (> t 0.0))
         (charging? (game-charging? game))
         (blocking? (game-blocking? game))
         (block-flash? (> (game-block-time game) 0.0))
         (ch (game-charge game))
         (kind (game-strike-kind game))
         (p (- 1.0 t))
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
                      (else (- screen-w (* 230 s)))))
                   (swinging?
                    (case kind
                      ((slash) (- (- screen-w (* 170 s)) (* 470 s p)))
                      ((thrust) (- (- screen-w (* 220 s)) (* 160 s arc)))
                      (else (- (- screen-w (* 225 s)) (* 120 s arc)))))
                   (else (- screen-w (* 255 s)))))
         (dy (cond (blocking? (+ (- screen-h (* 245 s)) (* 8 s (if block-flash? 1 0))))
                   (charging?
                    (case kind
                      ((chop) (- (- screen-h (* 260 s)) (* 55 s ch)))
                      ((thrust) (+ (- screen-h (* 240 s)) (* 38 s ch)))
                      (else (- screen-h (* 240 s)))))
                   (swinging?
                    (case kind
                      ((chop) (+ (- screen-h (* 310 s)) (* 185 s p)))
                      ((slash) (+ (- screen-h (* 255 s)) (* 55 s arc)))
                      (else (- (- screen-h (* 245 s)) (* 75 s arc)))))
                   (else (+ (- screen-h (* 250 s)) bob))))
         (rot (cond (blocking? -1.05)
                    (charging?
                     (case kind
                       ((chop) (* 0.35 ch))
                       ((slash) (* 0.65 ch))
                       (else -0.25)))
                    (swinging?
                     (case kind
                       ((chop) (lerp 0.45 -0.85 p))
                       ((slash) (lerp 0.85 -1.15 p))
                       (else -0.32)))
                    (else -0.14)))
         (alpha (if (> (game-veil-time game) 0.0) 145 255))
         (tint-r (if block-flash? 255 255))
         (tint-g (if block-flash? 245 255))
         (tint-b (if block-flash? 150 255)))
    (ensure-weapon-tex! w)
    (when weapon-tex
      (km/sprite weapon-tex 0 0 16 24 dx dy dw dh rot #f #f tint-r tint-g tint-b alpha))
    ;; Charge gauge below the crosshair while holding attack.
    (when charging?
      (let* ((gw (* 120 s)) (gh (* 7 s))
             (gx (- (/ screen-w 2) (/ gw 2)))
             (gy (+ horizon (* 44 s))))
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
                         "  Marks: " (number->string (character-gold c))
                         "  Organs: " (number->string (length (game-organs game))))
          x (- by (* 18 s)) (* 1.2 s) 230 210 160 220)
    (let* ((w (game-weapon game))
           (sp (game-active-spell game))
           (wline (string-append (weapon-name w) " [" (title-case (game-strike-kind game)) "]"))
           (sline (string-append "[" (number->string (+ 1 (game-spell-index game))) "] "
                                 (magic-spell-name sp)
                                 " (" (number->string (magic-spell-cost sp)) "M "
                                 (number->string (magic-cast-chance c sp)) "%)")))
      (text wline x (- by (* 34 s)) (* 1.15 s) 225 205 165 220)
      (text-center sline (- screen-h (* 32 s)) (* 1.2 s) 160 215 245 235)))
  (let* ((s (ui-scale))
         (where (string-append (world-name (game-world game)) "   " (hours->clock (game-hours game)))))
    (text where (- screen-w (* 12 s) (* 6 (* 1.2 s) (string-length where)))
          (- screen-h (* 24 s)) (* 1.2 s) 230 210 160 220))
  (draw-compass)
  (let ((s (ui-scale)))
    (km/rect (- (/ screen-w 2) 1) (- horizon (* 6 s)) 2 (* 12 s) 255 240 210 160)
    (km/rect (- (/ screen-w 2) (* 6 s)) (- horizon 1) (* 12 s) 2 255 240 210 160)
    (let ((prompt (game-prompt game)))
      (when prompt (text-center prompt (+ horizon (* 20 s)) (* 1.5 s) 255 235 180 255))))
  (draw-messages)
  (draw-buff-badges)
  (when (game-show-map? game) (draw-automap)))

(define (draw-automap)
  (let* ((s (ui-scale))
         (w (game-world game)) (ww (world-w w)) (wh (world-h w))
         (map-max (* 220 s))
         (cell (max 2 (floor (min (/ map-max ww) (/ map-max wh)))))
         (x0 (- screen-w (* 20 s) (* cell ww))) (y0 (* 40 s))
         (detect? (> (game-detect-time game) 0.0))
         (true-sight? (weapon-has-trait? (game-weapon game) 'true-sight)))
    (km/rect (- x0 6) (- y0 6) (+ 12 (* cell ww)) (+ 12 (* cell wh)) 30 24 18 220)
    (km/rect-lines (- x0 6) (- y0 6) (+ 12 (* cell ww)) (+ 12 (* cell wh)) 1 200 170 120 220)
    (km/draw-rects-instanced
      (let loop ((i 0) (acc '()))
        (if (= i (* ww wh))
            acc
            (let ((x (modulo i ww)) (y (quotient i ww)))
              (loop (+ i 1)
                    (if (explored? w x y)
                        (let ((t (tile-at w x y)))
                          (cons (cond ((= t tile:floor) (list (+ x0 (* x cell)) (+ y0 (* y cell)) cell cell 170 150 115 255))
                                      ((or (= t tile:door) (= t tile:stairs))
                                       (list (+ x0 (* x cell)) (+ y0 (* y cell)) cell cell 230 140 40 255))
                                      (else (list (+ x0 (* x cell)) (+ y0 (* y cell)) cell cell 70 58 45 255)))
                                acc))
                        acc))))))
    ;; Detect Horrors / true-sight enemy markers
    (when (or detect? true-sight?)
      (for-each
        (lambda (cr)
          (when (creature-alive? cr)
            (let* ((dx (- (creature-x cr) (game-px game)))
                   (dy (- (creature-y cr) (game-py game)))
                   (dist (sqrt (+ (* dx dx) (* dy dy)))))
              (when (or detect? (<= dist 10.0))
                (km/circle (+ x0 (* cell (creature-x cr)))
                           (+ y0 (* cell (creature-y cr)))
                           (max 2.5 (* 0.4 cell))
                           255 95 220 240)))))
        (game-creatures game)))
    (let ((px (+ x0 (* cell (game-px game)))) (py (+ y0 (* cell (game-py game))))
          (a (game-angle game)))
      (km/triangle (+ px (* 6 (cos a))) (+ py (* 6 (sin a)))
                   (+ px (* 4 (cos (+ a 2.4)))) (+ py (* 4 (sin (+ a 2.4))))
                   (+ px (* 4 (cos (- a 2.4)))) (+ py (* 4 (sin (- a 2.4))))
                   255 60 40))))

(define (draw-key-hints)
  (let ((s (ui-scale)))
    (text-center "WASD move  SPACE charge  B/RMB block  1-9/[] spell  F cast  H mend  E use/harvest  X weapon  M map  J journal  C self"
                 (- screen-h (* 14 s)) (* 0.95 s) 180 160 130 200)))

;; The world view

(define (draw-world)
  (if (in-town?)
      (let ((light (daylight)))
        (gradient 0 horizon (sky-top light) (sky-horizon light) 16)
        (draw-volcano light)
        (gradient horizon screen-h (scale-rgb light 95 80 65) (scale-rgb light 60 48 40) 12))
      (begin
        (gradient 0 horizon '(22 18 16) '(6 5 5) 10)
        (gradient horizon screen-h '(6 5 5) '(48 38 30) 10)))
  (draw-walls)
  (draw-billboards)
  (when (in-town?) (draw-ash (daylight))))

;; Panels

(define (panel x y w h title)
  (let ((s (ui-scale)))
    (km/rect x y w h 28 22 18 235)
    (km/rect-lines x y w h 2 200 170 120 255)
    (km/rect x y w (* 24 s) 70 50 34 255)
    (text title (+ x (* 10 s)) (+ y (* 6 s)) (* 1.5 s) 245 225 180 255)))

(define (draw-lines lines x y scale r g b)
  (let loop ((ls lines) (y y))
    (when (pair? ls)
      (text (car ls) x y scale r g b 255)
      (loop (cdr ls) (+ y (* 11 scale))))))

(define (draw-dialogue)
  (let* ((s (ui-scale))
         (npc (game-dialogue-npc game))
         (stage (game-quest-stage game))
         (ts (npc-topics npc stage))
         (pw (* 760 s)) (ph (* 400 s))
         (px (/ (- screen-w pw) 2)) (py (/ (- screen-h ph) 2))
         (tx (+ px (* 520 s))) (tw (* 224 s)))
    (panel px py pw ph (npc-title npc))
    (draw-lines (word-wrap (game-dialogue-text game) 54)
                (+ px (* 16 s)) (+ py (* 40 s)) (* 1.5 s) 230 215 185)
    (km/rect tx (+ py (* 30 s)) tw (* 300 s) 40 32 26 255)
    (let loop ((ts ts) (i 0))
      (when (pair? ts)
        (let ((y (+ py (* 40 s) (* 24 s i))))
          (when (= i (game-dialogue-index game))
            (km/rect (+ tx (* 4 s)) (- y (* 4 s)) (- tw (* 8 s)) (* 21 s) 110 80 50 255))
          (text (cdar ts) (+ tx (* 10 s)) y (* 1.15 s) 140 175 235 255))
        (loop (cdr ts) (+ i 1))))
    (text "W/S choose a topic   ENTER ask   ESC goodbye"
          (+ px (* 16 s)) (+ py ph (* -26 s)) (* 1.2 s) 170 150 120 255)))

(define (organ-label id)
  (let ((p (find-organ-part id)))
    (if p (organ-part-name p) (symbol->string id))))

(define (draw-graft)
  (let* ((s (ui-scale))
         (c (game-character game))
         (pw (* 800 s)) (ph (* 440 s))
         (px (/ (- screen-w pw) 2)) (py (/ (- screen-h ph) 2))
         (tab (game-graft-tab game)))
    (panel px py pw ph "Orlo the Bone-Graft — Bench & Shop")
    ;; Tab bar
    (let ((g-sel? (eq? tab 'graft)))
      (km/rect (+ px (* 16 s)) (+ py (* 32 s)) (* 170 s) (* 24 s)
               (if g-sel? 110 42) (if g-sel? 80 34) (if g-sel? 50 28) 255)
      (km/rect-lines (+ px (* 16 s)) (+ py (* 32 s)) (* 170 s) (* 24 s) 1 200 170 120 255)
      (text "Graft Bench" (+ px (* 34 s)) (+ py (* 38 s)) (* 1.3 s) 245 225 180 255)
      (km/rect (+ px (* 196 s)) (+ py (* 32 s)) (* 170 s) (* 24 s)
               (if (not g-sel?) 110 42) (if (not g-sel?) 80 34) (if (not g-sel?) 50 28) 255)
      (km/rect-lines (+ px (* 196 s)) (+ py (* 32 s)) (* 170 s) (* 24 s) 1 200 170 120 255)
      (text "Weapon Shop" (+ px (* 214 s)) (+ py (* 38 s)) (* 1.3 s) 245 225 180 255)
      (text (string-append "Marks: " (number->string (character-gold c))
                           "   Organs: " (number->string (length (game-organs game))))
            (+ px (* 410 s)) (+ py (* 39 s)) (* 1.2 s) 235 215 160 255))
    (if (eq? tab 'graft)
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
          ;; Left column: selectors
          (let loop ((rs rows) (i 0))
            (when (pair? rs)
              (let ((y (+ py (* 78 s) (* 46 s i)))
                    (sel? (= i (game-graft-row game))))
                (km/rect (+ px (* 16 s)) y (* 380 s) (* 38 s)
                         (if sel? 88 38) (if sel? 64 30) (if sel? 42 24) 245)
                (km/rect-lines (+ px (* 16 s)) y (* 380 s) (* 38 s) (if sel? 2 1) 200 170 120 255)
                (text (caar rs) (+ px (* 26 s)) (+ y (* 6 s)) (* 1.1 s) 200 185 150 255)
                (text (string-append "< " (cdar rs) " >")
                      (+ px (* 26 s)) (+ y (* 20 s)) (* 1.35 s)
                      (if sel? 255 225) (if sel? 230 205) 170 255))
              (loop (cdr rs) (+ i 1))))
          ;; Organ pouch summary
          (text "ORGAN POUCH:" (+ px (* 16 s)) (+ py (* 276 s)) (* 1.2 s) 240 200 120 255)
          (let ((pouch-text (if (null? (game-organs game))
                                "Empty — harvest slain crypt horrors with E."
                                (join (map organ-label (game-organs game))))))
            (draw-lines (word-wrap pouch-text 46)
                        (+ px (* 16 s)) (+ py (* 296 s)) (* 1.15 s) 210 200 175))
          ;; Right column: live weapon pixel-art preview + stats
          (let ((rx (+ px (* 420 s))) (ry (+ py (* 74 s))))
            (km/rect rx ry (* 360 s) (* 316 s) 36 28 24 245)
            (km/rect-lines rx ry (* 360 s) (* 316 s) 1 200 170 120 255)
            (ensure-preview-tex! preview)
            (when graft-preview-tex
              (km/sprite graft-preview-tex 0 0 16 24
                         (+ rx (* 124 s)) (+ ry (* 14 s)) (* 112 s) (* 168 s)
                         0 #f #f 255 255 255 255))
            (text (weapon-name preview) (+ rx (* 14 s)) (+ ry (* 196 s)) (* 1.2 s) 255 225 160 255)
            (text (string-append "Skill: " (title-case (weapon-skill preview))
                                 "   Reach: " (number->string (weapon-reach preview)))
                  (+ rx (* 14 s)) (+ ry (* 216 s)) (* 1.1 s) 215 205 180 255)
            (let ((ch (weapon-chop-range preview))
                  (sl (weapon-slash-range preview))
                  (th (weapon-thrust-range preview)))
              (text (string-append "Chop " (number->string (car ch)) "-" (number->string (cdr ch))
                                   "  Slash " (number->string (car sl)) "-" (number->string (cdr sl))
                                   "  Thrust " (number->string (car th)) "-" (number->string (cdr th)))
                    (+ rx (* 14 s)) (+ ry (* 234 s)) (* 1.1 s) 215 205 180 255))
            (text (string-append "Traits: "
                                 (if (null? (weapon-traits preview))
                                     "None"
                                     (join (map title-case (weapon-traits preview)))))
                  (+ rx (* 14 s)) (+ ry (* 252 s)) (* 1.1 s) 170 235 190 255)
            (text (string-append "Equipped: " (weapon-name (game-weapon game)))
                  (+ rx (* 14 s)) (+ ry (* 276 s)) (* 1.05 s) 190 180 155 255)))
        ;; Weapon Shop tab
        (let loop ((ws shop-weapons) (i 0))
          (when (pair? ws)
            (let* ((w (car ws))
                   (y (+ py (* 70 s) (* 41 s i)))
                   (sel? (= i (game-shop-index game)))
                   (price (weapon-shop-price c w))
                   (ch (weapon-chop-range w))
                   (sl (weapon-slash-range w))
                   (th (weapon-thrust-range w)))
              (km/rect (+ px (* 16 s)) y (- pw (* 32 s)) (* 36 s)
                       (if sel? 88 38) (if sel? 64 30) (if sel? 42 24) 245)
              (km/rect-lines (+ px (* 16 s)) y (- pw (* 32 s)) (* 36 s) (if sel? 2 1) 200 170 120 255)
              (text (weapon-name w) (+ px (* 26 s)) (+ y (* 5 s)) (* 1.25 s)
                    (if sel? 255 225) (if sel? 225 200) 155 255)
              (text (string-append (title-case (weapon-skill w))
                                   "  C:" (number->string (car ch)) "-" (number->string (cdr ch))
                                   " S:" (number->string (car sl)) "-" (number->string (cdr sl))
                                   " T:" (number->string (car th)) "-" (number->string (cdr th))
                                   (if (null? (weapon-traits w))
                                       ""
                                       (string-append "  [" (join (map title-case (weapon-traits w))) "]")))
                    (+ px (* 26 s)) (+ y (* 20 s)) (* 1.0 s) 195 205 180 255)
              (text (string-append (number->string price) " marks")
                    (+ px pw (* -126 s)) (+ y (* 11 s)) (* 1.25 s)
                    (if (>= (character-gold c) price) 245 200)
                    (if (>= (character-gold c) price) 215 110) 105 255))
            (loop (cdr ws) (+ i 1)))))
    (text (if (eq? tab 'graft)
              "W/S row   A/D part   ENTER graft & equip   TAB shop   ESC close"
              "W/S weapon   ENTER buy & equip   TAB graft bench   ESC close")
          (+ px (* 16 s)) (+ py ph (* -24 s)) (* 1.15 s) 170 150 120 255)))

(define (draw-journal)
  (let* ((s (ui-scale))
         (pw (* 680 s)) (ph (* 460 s))
         (px (/ (- screen-w pw) 2)) (py (/ (- screen-h ph) 2))
         (mid (+ px (/ pw 2))))
    (km/rect px py pw ph 214 196 156 250)
    (km/rect-lines px py pw ph 3 120 90 50 255)
    (km/rect (- mid 2) (+ py (* 10 s)) 4 (- ph (* 20 s)) 150 125 85 255)
    (text "JOURNAL" (+ px (* 30 s)) (+ py (* 16 s)) (* 2.0 s) 90 60 30 255)
    (let ((entries (reverse (game-journal game))))
      (if (null? entries)
          (text "Nothing written yet." (+ px (* 30 s)) (+ py (* 56 s)) (* 1.5 s) 90 70 50 255)
          (let loop ((es entries) (x (+ px (* 30 s))) (y (+ py (* 56 s))))
            (when (pair? es)
              (let* ((lines (word-wrap (cdar es) 32))
                     (height (+ (* 16 s) (* 16 s (length lines)) (* 12 s))))
                (if (and (> (+ y height) (+ py ph (* -20 s))) (= x (+ px (* 30 s))))
                    (loop es (+ mid (* 20 s)) (+ py (* 56 s)))
                    (begin
                      (text (hours->clock (caar es)) x y (* 1.5 s) 140 40 30 255)
                      (draw-lines lines x (+ y (* 16 s)) (* 1.5 s) 50 35 20)
                      (loop (cdr es) x (+ y height)))))))))
    (text "ESC or J to close" (+ px (* 30 s)) (+ py ph (* -22 s)) (* 1.2 s) 110 85 55 255)))

(define (title-case sym)
  (let ((s (symbol->string sym)))
    (string-append (string (char-upcase (string-ref s 0))) (substring s 1 (string-length s)))))

(define (draw-sheet)
  (let* ((s (ui-scale))
         (c (game-character game))
         (cls (character-class c))
         (pw (* 820 s)) (ph (* 470 s))
         (px (/ (- screen-w pw) 2)) (py (/ (- screen-h ph) 2)))
    (panel px py pw ph
           (string-append (race-name (character-race c)) " " (class-name cls)
                          "  |  " (birthsign-name (character-birthsign c))
                          "  |  Lv " (number->string (character-level c))))
    (text "ATTRIBUTES" (+ px (* 18 s)) (+ py (* 34 s)) (* 1.3 s) 240 200 120 255)
    (let loop ((as attributes) (y (+ py (* 54 s))))
      (when (pair? as)
        (text (title-case (car as)) (+ px (* 18 s)) y (* 1.25 s) 220 205 180 255)
        (text (number->string (character-attribute c (car as)))
              (+ px (* 148 s)) y (* 1.25 s) 255 255 255 255)
        (loop (cdr as) (+ y (* 16 s)))))
    ;; All 17 skills split across 2 compact columns
    (text "SKILLS (17)" (+ px (* 220 s)) (+ py (* 34 s)) (* 1.3 s) 240 200 120 255)
    (let loop ((ss skills) (i 0))
      (when (pair? ss)
        (let* ((sk (car ss))
               (col (if (< i 9) 0 1))
               (row (if (< i 9) i (- i 9)))
               (sx (+ px (* (+ 220 (* col 290)) s)))
               (sy (+ py (* (+ 54 (* row 16)) s)))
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
    ;; Vitals, traits, weapon & organs
    (text (string-append "HP " (number->string (character-health c)) "/" (number->string (max-health c))
                         "   Magicka " (number->string (int (character-magicka c))) "/" (number->string (max-magicka c))
                         "   Fatigue " (number->string (int (character-fatigue c))) "/" (number->string (max-fatigue c))
                         "   Progress " (number->string (character-level-progress c)) "/10")
          (+ px (* 18 s)) (+ py (* 210 s)) (* 1.25 s) 220 205 180 255)
    (text (string-append "Traits: "
                         (if (null? (character-traits c)) "None"
                             (join (map title-case (character-traits c)))))
          (+ px (* 18 s)) (+ py (* 230 s)) (* 1.15 s) 170 220 245 255)
    (let ((w (game-weapon game)))
      (text (string-append "Weapon: " (weapon-name w)
                           "  (" (title-case (weapon-skill w)) ", traits: "
                           (if (null? (weapon-traits w)) "none"
                               (join (map title-case (weapon-traits w))))
                           ")")
            (+ px (* 18 s)) (+ py (* 250 s)) (* 1.15 s) 235 205 160 255))
    (text (string-append "Marks: " (number->string (character-gold c))
                         "   Potions: " (number->string (game-potions game))
                         "   Organs: " (number->string (length (game-organs game)))
                         "   Kills: " (number->string (game-kills game)))
          (+ px (* 18 s)) (+ py (* 270 s)) (* 1.15 s) 220 205 180 255)
    (text "SPELLBOOK (1-9 / [] select, F cast, H Mend Flesh)"
          (+ px (* 18 s)) (+ py (* 298 s)) (* 1.25 s) 240 200 120 255)
    (let loop ((sp (game-spells game)) (i 0))
      (when (pair? sp)
        (let* ((col (if (< i 5) 0 1))
               (row (if (< i 5) i (- i 5)))
               (sx (+ px (* (+ 18 (* col 390)) s)))
               (sy (+ py (* (+ 320 (* row 20)) s)))
               (sel? (= i (game-spell-index game))))
          (text (string-append (if sel? "> " "  ")
                               (number->string (+ i 1)) " " (magic-spell-name (car sp))
                               " (" (number->string (magic-spell-cost (car sp))) "M, "
                               (number->string (magic-cast-chance c (car sp))) "%)")
                sx sy (* 1.1 s) (if sel? 160 215) (if sel? 235 205) (if sel? 255 180) 255))
        (loop (cdr sp) (+ i 1))))
    (text "ESC or C to close   (* major, + minor)"
          (+ px (* 18 s)) (+ py ph (* -22 s)) (* 1.15 s) 170 150 120 255)))

(define (draw-levelup)
  (let* ((s (ui-scale))
         (c (game-character game))
         (pw (* 440 s)) (ph (* 420 s))
         (px (/ (- screen-w pw) 2)) (py (/ (- screen-h ph) 2)))
    (panel px py pw ph
           (string-append "You have reached level " (number->string (+ 1 (character-level c)))))
    (draw-lines (word-wrap "Your days on the moor have changed you. Choose three attributes to raise." 44)
                (+ px (* 20 s)) (+ py (* 36 s)) (* 1.5 s) 230 215 185)
    (let loop ((as attributes) (i 0))
      (when (pair? as)
        (let* ((a (car as)) (y (+ py (* 90 s) (* 24 s i)))
               (chosen? (memq a (game-levelup-chosen game))))
          (when (= i (game-levelup-index game))
            (km/rect (+ px (* 16 s)) (- y (* 4 s)) (- pw (* 32 s)) (* 20 s) 110 80 50 255))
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
    (text-center "Press ENTER to begin your journey" (* 370 s) (* 1.5 s) 230 200 160
                 (int (* 255 (+ 0.7 (* 0.3 (sin (* 3 (km/time))))))))
    (text-center "ESC to quit" (* 400 s) (* 1.2 s) 170 140 110 200)))

(define (draw-chargen)
  (let* ((s (ui-scale))
         (active-col (game-chargen-column game))
         (gap (* 18 s))
         (cw (* 284 s))
         (total-w (+ (* 3 cw) (* 2 gap)))
         (x0 (/ (- screen-w total-w) 2))
         (top (* 66 s))
         (ch (* 316 s))
         (draw-col
           (lambda (col-idx title items sel-idx name-fn)
             (let ((cx (+ x0 (* col-idx (+ cw gap))))
                   (active? (= col-idx active-col)))
               (km/rect cx top cw ch (if active? 44 28) (if active? 33 22) (if active? 24 18) 240)
               (km/rect-lines cx top cw ch (if active? 2 1)
                              (if active? 245 165) (if active? 210 140) (if active? 135 100) 255)
               (km/rect cx top cw (* 26 s) (if active? 96 54) (if active? 68 40) (if active? 42 28) 255)
               (text title (+ cx (* 12 s)) (+ top (* 7 s)) (* 1.35 s) 245 225 180 255)
               (let loop ((xs items) (i 0))
                 (when (pair? xs)
                   (let ((ry (+ top (* 38 s) (* 44 s i)))
                         (sel? (= i sel-idx)))
                     (km/rect (+ cx (* 8 s)) ry (- cw (* 16 s)) (* 36 s)
                              (if sel? (if active? 110 74) 36)
                              (if sel? (if active? 80 54) 28)
                              (if sel? (if active? 48 34) 22) 245)
                     (km/rect-lines (+ cx (* 8 s)) ry (- cw (* 16 s)) (* 36 s)
                                    (if sel? 2 1) 200 170 120 220)
                     (text (name-fn (car xs)) (+ cx (* 18 s)) (+ ry (* 11 s)) (* 1.35 s)
                           (if sel? 255 210) (if sel? 225 185) 145 255))
                   (loop (cdr xs) (+ i 1))))))))
    (gradient 0 screen-h '(30 20 18) '(10 8 8) 12)
    (text-center "WHO ARE YOU, OUTLANDER?" (* 24 s) (* 2.2 s) 245 200 140 255)
    (draw-col 0 "CLASS" classes (game-class-index game) class-name)
    (draw-col 1 "RACE" races (game-race-index game) race-name)
    (draw-col 2 "BIRTHSIGN" birthsigns (game-birthsign-index game) birthsign-name)
    ;; Live summary box
    (let* ((cls (list-ref classes (game-class-index game)))
           (race (list-ref races (game-race-index game)))
           (sign (list-ref birthsigns (game-birthsign-index game)))
           (preview (make-character cls race sign))
           (sy (+ top ch (* 12 s)))
           (sh (* 98 s)))
      (km/rect x0 sy total-w sh 32 24 19 240)
      (km/rect-lines x0 sy total-w sh 1 200 170 120 255)
      (text (string-append (race-name race) " " (class-name cls) " — " (birthsign-name sign)
                           "   |   HP " (number->string (max-health preview))
                           "  MP " (number->string (max-magicka preview))
                           "  FAT " (number->string (max-fatigue preview)))
            (+ x0 (* 14 s)) (+ sy (* 10 s)) (* 1.25 s) 245 220 155 255)
      (text (class-desc cls) (+ x0 (* 14 s)) (+ sy (* 30 s)) (* 1.05 s) 220 205 180 255)
      (text (string-append "Sign: " (birthsign-power sign) "  |  Drawback: " (birthsign-drawback sign))
            (+ x0 (* 14 s)) (+ sy (* 48 s)) (* 1.05 s) 190 220 190 255)
      (text (string-append "Major: " (join (map title-case (class-majors cls)))
                           "   Minor: " (join (map title-case (class-minors cls)))
                           "   Traits: " (if (null? (character-traits preview)) "None"
                                             (join (map title-case (character-traits preview)))))
            (+ x0 (* 14 s)) (+ sy (* 68 s)) (* 1.0 s) 175 205 235 255))
    (text-center "A/D or Left/Right column   W/S choose   ENTER begin   ESC back"
                 (- screen-h (* 24 s)) (* 1.3 s) 170 150 120 255)))

(define (join strs)
  (if (null? (cdr strs)) (car strs) (string-append (car strs) ", " (join (cdr strs)))))

(define (km-draw)
  (sync-viewport!)
  (km/clear 10 8 8)
  (case (game-state game)
    ((title) (draw-title))
    ((chargen) (draw-chargen))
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
       ((graft) (draw-graft))
       ((journal) (draw-journal))
       ((sheet) (draw-sheet))
       ((levelup) (draw-levelup))
       ((paused)
        (let ((s (ui-scale)))
          (km/rect 0 0 screen-w screen-h 0 0 0 160)
          (text-center "PAUSED" (- (/ screen-h 2) (* 50 s)) (* 3.0 s) 245 200 140 255)
          (text-center "ENTER to resume   Q to quit to the title"
                       (/ screen-h 2) (* 1.5 s) 220 200 170 255)))
       ((dead)
        (let ((s (ui-scale)))
          (km/rect 0 0 screen-w screen-h 90 0 0 170)
          (text-center "YOU HAVE DIED" (- (/ screen-h 2) (* 70 s)) (* 4.0 s) 255 200 180 255)
          (text-center (string-append "Level " (number->string (character-level (game-character game)))
                                      "   Foes slain " (number->string (game-kills game))
                                      "   " (hours->clock (game-hours game)))
                       (- (/ screen-h 2) (* 10 s)) (* 1.5 s) 230 200 180 255)
          (text-center "Press ENTER to return to the title"
                       (+ (/ screen-h 2) (* 30 s)) (* 1.5 s) 220 180 160 255)))))))