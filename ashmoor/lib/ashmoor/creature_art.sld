;; Pixel art for every creature: two walking frames, and one each for attacking,
;; being hurt, and lying dead. Rows of palette characters as in main.scm, where
;; '.' is clear. A corpse may be any size; its pixels match the living creature's.
(define-library (ashmoor creature_art)
  (export creature-art)
  (import (scheme base))
  (begin
    ;; A copy of rows with some replaced. changes is ((index row) ...).
    (define (redraw rows changes)
      (let ((v (list->vector rows)))
        (for-each (lambda (change) (vector-set! v (car change) (cadr change))) changes)
        (vector->list v)))

    ;; kind standing-rows walk-changes attack-changes hurt-changes corpse-rows.
    (define art
      '((skeleton
         ("......wwww......" ".....wwwwww....." ".....wkwwkw....." ".....wewwew....."
          ".....wwkkww....." "......wkkw......" ".......ww......." "....wwwwwwww...."
          "...w..wggw..w..." "...w.wwggww.w..." "..w...wggw...w.." "..w..wwggww..w.."
          "..m...wggw...m.." "..m...wwww...w.." "..m....ww....w.." "..m...wwww......"
          "..m..ww..ww....." ".....w....w....." ".....w....w....." ".....w....w....."
          ".....g....g....." ".....w....w....." "....ww....ww...." "....gg....gg....")
         ((12 "...m..wggw..m...") (13 "....m.wwww.w....") (14 "....m..ww..w....")
          (15 "....m.wwww......") (16 "....mww..ww.....") (17 "....ww....ww....")
          (18 "...ww......ww...") (19 "...w........w...") (20 "..gg........gg..")
          (21 "..w..........w..") (22 ".ww..........ww.") (23 ".gg..........gg."))
         ((0 "..m...wwww......") (1 "..m..wwwwww.....") (2 "..m..wkwwkw.....")
          (3 "..m..wewwew.....") (4 "..m..wwkkww.....") (5 "..m...wkkw......")
          (6 "..w...wkkw......") (7 "..w.wwwwwwww....") (8 "...ww.wggw..w...")
          (9 ".....wwggww.w...") (10 "......wggw...w..") (11 ".....wwggww..w..")
          (12 "......wggw...m..") (13 "......wwww...w..") (14 ".......ww....w..")
          (15 "......wwww......") (16 ".....ww..ww....."))
         ((0 "........wwww....") (1 ".......wwwwww...") (2 ".......wkwwkw...")
          (3 ".......wwwwww...") (4 ".......wwkkww...") (5 "........wkkw....")
          (6 "........ww......") (8 "..ww..wggw..ww..") (9 ".w...wwggww...w.")
          (10 ".w....wggw....w.") (11 "w....wwggww....w") (12 "m.....wggw......")
          (13 "m.....wwww......") (14 "m......ww.......") (15 "m.....wwww......")
          (16 ".....ww..ww....."))
         ("..wwww......ww........" ".wwwwwg...w.ww..w....." ".wkwkww.wwgwgwgww.ww.."
          ".wwwwww.gwgwgwgwwwwwww" "..wkww.wwwwwwwww...wgg" "mmmmm..ww..gg..wwwwwg."))
        (wight
         ("....y.y..y.y...." "....yyyyyyyy...." "....vvvvvvvv...." "...vvkkkkkkvv..."
          "...vvkGkkGkvv..." "...vvkkkkkkvv..." "...vvvkwwkvvv..." "..vvvvvvvvvvvv.."
          ".vvVVvvvvvvVVvv." ".vVVvvvyyvvvVVv." "mvVVvvvvvvvvVVv." "mvVVvvvvvvvvVVv."
          "mwVVvvvvvvvvVVw." "m.VVvvvvvvvvVV.." "m.VVvvvvvvvvVV.." "m.VVvvvvvvvvVV.."
          "m.VvvvvvvvvvvV.." "..VvvvvvvvvvvV.." "..vvvvvvvvvvvv.." "..vvvvvvvvvvvv.."
          ".vvvvvvvvvvvvvv." ".vVvvVvvvVvvVvv." "vvVvvVvvvVvvVvvv" "v.v.v.v..v.v.v.v")
         ((16 "..VvvvvvvvvvvV..") (18 "...vvvvvvvvvvvv.") (19 "...vvvvvvvvvvvv.")
          (20 "..vvvvvvvvvvvvvv") (21 "..vVvvVvvvVvvVv.") (22 ".vvVvvVvvvVvvVvv")
          (23 ".v.v.v..v.v.v.v."))
         ((0 ".m..y.y..y.y....") (1 ".m..yyyyyyyy....") (2 ".m..vvvvvvvv....")
          (3 ".m.vvkkkkkkvv...") (4 ".m.vvGGkkGGvv...") (5 ".m.vvkkkkkkvv...")
          (6 ".m.vvkkwwkkvv...") (7 ".wvvvvvvvvvvvv..") (8 "wwVVvvvvvvvVVvv.")
          (9 "vVVVvvvyyvvvVVv.") (10 ".vVvvvvvvvvvVVv.") (11 "..VvvvvvvvvvVVv.")
          (12 "..VvvvvvvvvvVVw.") (13 "..VvvvvvvvvvVV..") (14 "..VvvvvvvvvvVV..")
          (15 "..VvvvvvvvvvVV..") (16 "..VvvvvvvvvvvV.."))
         ((0 ".......y.y..y.y.") (1 "......yyyyyyyy..") (2 "......vvvvvvvv..")
          (3 ".....vvkkkkkkvv.") (4 ".....vvkkkkkkvv.") (5 ".....vvkkwwkkvv.")
          (6 ".....vvvkwwkvvv.") (7 "..vvvvvvvvvvvvv.") (8 "vvVVvvvvvvvVVvvv")
          (9 "VVvvvvvyyvvvvvVV") (10 "w..Vvvvvvvvv..Vw") (11 "...Vvvvvvvvv....")
          (12 "..VvvvvvvvvvV...") (13 "..VvvvvvvvvvvV..") (14 "..VvvvvvvvvvvV..")
          (15 "..VvvvvvvvvvvV..") (16 "..VvvvvvvvvvvV.."))
         ("...............yy......." "......vvvvvv...yyy......" "...vvvVVvvvvvvvkkvyy...."
          ".vvvvVvvvvVVvvvkGkvyy..." "vvVvvvvvvvvvVVvkkkvvy..." "v.vvVvvvVvvvvvvvvvvv...."
          "mmmmmmmmmmw.vv..vv......"))
        (rat
         ("................" "...........bb..." "....BBBBB.bbbb.." "..BBbbbbbBbbeb.."
          ".Bbbbbbbbbbbbbbp" "pBbbbbbbbbbbbbb." "p.Bbbbbbbbbbbb.." ".p.BBBBBBBBBB..."
          "..p.p..p..p....." "................")
         ((4 "pBbbbbbbbbbbbbbp") (6 ".pBbbbbbbbbbbb..") (7 "...BBBBBBBBBB...")
          (8 "....p.p...p.p..."))
         ((2 "....BBBBB.bbbbb.") (3 "..BBbbbbbBbbebbp") (4 ".Bbbbbbbbbbbbwkw")
          (5 "pBbbbbbbbbbbkrr.") (6 "p.Bbbbbbbbbbbwww") (7 ".p.BBBBBBBBbbb..")
          (8 "..p.p....p.p...."))
         ((1 "................") (2 "....BBBBB...bb..") (3 "..BBbbbbbBbbbbb.")
          (4 ".Bbbbbbbbbbbbkbb") (5 "pBbbbbbbbbbbbbbp") (6 "p.Bbbbbbbbbbbrr.")
          (8 ".p..p....p...p.."))
         ("....p..p...p...." "...BpbbpbbbpB..." ".pBbbpppppbbbbb." "p.Bbbbbbbbbbkbbp"
          "pp.BBBBBBBBBrr.."))
        (gulp-hound
         ("....rr....rr...." "...rRrrrrrrRr..." "..rRwkwkwkwkRr.." "..RkpkkkkkkpkR.."
          ".RRkpkkppkkpkRR." ".rRkwkwkwkwkwRr." ".rrRRReeeReRRrr." "..BBbRRRRRRbBB.."
          ".BbbbbpbbpbbbbB." ".bbBbbbbbbbbBbb." "..Bbb..bb..bbB.." "..bb...bb...bb.."
          "..kk...kk...kk.." "................")
         ((10 ".Bbb...bb...bbB.") (11 ".bb....bb....bb.") (12 ".kk....kk....kk."))
         ((1 "..rRrrrrrrrrRr..") (2 ".rRwkwkwkwkwkRr.") (3 ".RkkkkkkkkkkkkR.")
          (4 "RRkpkkppppkkpkRR") (5 "RRkpkppppppkpkRR") (6 ".RkkkkppppkkkkR.")
          (7 ".rRwkwkwkwkwkRr.") (8 ".BrRRRRRRRRRRrB."))
         ((2 "..rRrrrrrrrrRr..") (3 "..RkwkwkwkwkwR..") (4 ".RRwkwkwkwkwkRR.")
          (5 ".rRrrrrrrrrrrRr.") (6 ".rrRRRkRRkRRRrr.") (11 ".bb....bb....bb.")
          (12 ".kk....kk....kk."))
         ("...k....k......k...." "..bb....bb....bb...." ".Bbbb..bbbb..bbb.rr."
          ".BbbbpbbbbpbbbRRRRr." "bBbbbbppbbbbbRkwkwRr" ".BBbbbbbbbbbbRppkkRr"
          "..BBBBBBBBBBBrRwkwR."))
        (chitin-stalker
         ("..w.vv....vv.w.." "..wwvVvvvvVvww.." "...vVkekkekVv..." "...VvkwkkwkVv..."
          "..GVvvvvvvvvVG.." "..G.vVccccVv.G.." "...vvVvvvvVvv..." "..c.vVVVVVVv.c.."
          "..c.vvGccGvv.c.." ".c..vVvvvvVv..c." ".v..vVVVVVVv..v." ".v...vv..vv...v."
          ".V...vv..vv...V." ".....vV..Vv....." ".....vV..Vv....." "....vV....Vv...."
          "....vv....vv...." "...vv......vv..." "...kk......kk..." "................")
         ((10 "..v.vVVVVVVv.v..") (11 "..v..vv..vv..v..") (12 "..V..vv..vv..V..")
          (13 "....vV....Vv....") (14 "....vV....Vv....") (15 "...vV......Vv...")
          (16 "...vv......vv...") (17 "..vv........vv..") (18 "..kk........kk.."))
         ((0 "w...vv....vv...w") (1 "ww.wvVvvvvVvw.ww") (2 ".wwvVkekkekVvww.")
          (3 "..wVvkwkkwkvVw..") (4 ".GVvvvwkkwvvvVG.") (5 "G...vVcwwcVv...G")
          (7 "cc..vVVVVVVv..cc") (8 ".cc.vvGccGvv.cc.") (9 "..ccvVvvvvVvcc..")
          (10 "....vVVVVVVv....") (11 ".....vv..vv.....") (12 ".....vv..vv....."))
         ((0 "....vv..w.vv..w.") (1 "....vVvwwvVv.ww.") (2 ".....vVkkkkVvww.")
          (3 ".....VvkkkkvVw..") (5 ".G..vVcGGcVv..G.") (8 ".c..vGGccGGv..c.")
          (9 "c...vVvGvvVv...c") (10 "v...vVVGVVVv...v") (11 "v....vv..vv....v")
          (12 ".....vv..vv....."))
         ("...v...v....v...v....." "...Vv..Vv..vV..vV....." "....vv..vv.vv..vv..w.."
          "..vvVVVVVVVVVVVVvv.ww." ".vVcGccGccGccGcVvVkkvw" ".vvVVVVVVVVVVVVvvvkvw."
          "..G.cGGc...cGc..vvv..."))
        (lantern-maw
         (".......OO......." "......oOOo......" ".......yy......." "......vVVv......"
          ".....vv..vv....." "....rRRRRRRr...." "...rRwkwkwkRr..." "..RRkpkkkkpkRR.."
          "..RkpkkppkkpkR.." "..RkpkkkkkkpkR.." "..rRkwkwkwkwRr.." "...rRRcGGcRRr..."
          "....vVccccVv...." "...vvVcGGcVvv..." "...vVvv..vvVv..." "..vvV.c..c.Vvv.."
          "..vv..G..G..vv.." "..v...c..c...v.." "..v..........v.." "...v..G..G..v..."
          "................" "................")
         ((0 "......OO........") (1 ".....oOOo.......") (2 "......yy........")
          (15 "...vvVc..cVvv...") (16 "...vv.G..G.vv...") (17 "....v..cc..v....")
          (18 "...v...GG...v...") (19 "..v...G..G...v.."))
         ((0 "......oOOo......") (1 ".....oOOOOo.....") (5 "...rRRRRRRRRr...")
          (6 "..rRwkwkwkwkRr..") (7 ".RRkkkkkkkkkkRR.") (8 ".RkpkkppppkkpkR.")
          (9 ".RkpkppppppkpkR.") (10 ".RkkkkppppkkkkR.") (11 ".rRkwkwkwkwkwRr.")
          (12 "..rRRccGGccRRr..") (13 "...vVccGGccVv..."))
         ((0 "................") (1 "...........yy...") (2 ".........yyooy..")
          (3 "......vVVvv.....") (6 "...rRRRRRRRRr...") (7 "..RRrrrrrrrrRR..")
          (8 "..RkwkwkwkwkwR..") (9 "..RwkwkwkwkwkR..") (10 "..rRrrrrrrrrRr.."))
         (".......rRRRRRRr......." ".....rRRwkwkwkRRr....." "....rRkpkkppkkpkRr...."
          "..vvRRkkkkkkkkkkRRvv.." ".vVccRkwkwkwkwkwRcVvyy" "vv.GcvVccGGGGccVvvyyoo"
          "v.GG..cGGccccGc.GG.yy."))
        (mire-shoggoth
         ("......vVVv......" "....vVVccVVv...." "...VVwkVVkwVV..." "..vVcCGvvGecVv.."
          ".vVVVvvVVvvVVVv." ".vVcVVekkeVVcVv." "vVVvVwkVVkwVvVVv" "vVccVVVVVVVVccVv"
          "vVVvVcGvvGcVvVVv" "vVVVVwkVVkwVVVVv" "vvVvcVVVVVVcvVvv" "vvVVVVccGccVVVvv"
          ".vvVvcVvvVcVvvv." ".vvvvVVccVVvvvv." ".v.vvVVVVVVvv.v." "v..vVVv..vVVv..v"
          "v..vvv.vv.vvv..v" "...vv..vv..vv..." "...c...vv...c..." "................")
         ((0 ".......vVVv.....") (1 ".....vVVccVVv...") (7 "vVVccVVVVVVccVVv")
          (14 "..vvVVVVVVVVvv..") (15 ".v.vVVv..vVVv.v.") (16 ".v.vvv.vv.vvv.v.")
          (17 "..v.vv.vv.vv.v..") (18 "..c..c....c..c.."))
         ((0 "v.....vVVv.....v") (1 "vv..vVVccVVv..vv") (2 ".vvVVwkVVkwVVvv.")
          (3 "..vVcCGvvGcCVv..") (6 "vVVkkkkkkkkkkVVv") (7 "vVkwkwkwkwkwkkVv")
          (8 "vVkkppppppppkkVv") (9 "vVkwkwkwkwkwkkVv") (10 "vvVkkkkkkkkkkVvv"))
         ((0 "..c...vVVv...c..") (1 "....vVVccVVv.G..") (2 "...VVkkVVkkVV...")
          (3 "..vVcGGvvGGcVv..") (5 ".vVcVVkkkkVVcVv.") (6 "vVVvVkkVVkkVvVVv")
          (8 "vVVvVcGGGGcVvVVv") (9 "vVVVGkkGGkkGVVVv") (10 "vvVGcVVGGVVcGVvv"))
         ("..........vVVvv........." ".....vvVVVVccVVVvv......" "..vvVVcGVVwkVVGcVVVvv..."
          ".vVVcVVVccVVVVccVVkwVVv." "vVcGGcVVVVVccVVVVcGGcVVv" ".vvvvccvvvvvvvvccvvvvvv."))
        (sunken-thrall
         ("......mMMm......" ".....mCggCm....." "....mgkGkgkm...." "....mggppggm...."
          ".....mggggm....." "....vvMMMMvv...." "...vVmcCCcmVv..." "..vVmmCCCCmmVv.."
          "..mVmmgMMgmmVm.." "..m.mmcCCcmm.m.." "..c.mmMggMmm.c.." "..v.mmMMMMmm.v.."
          "....mVmmmmVm...." "....vVmmmmVv...." "....mmM..Mmm...." "....mmM..Mmm...."
          "....cMM..MMc...." "....mmM..Mmm...." "....vMM..MMv...." "....mMM..MMm...."
          "....MMM..MMM...." "...mMM....MMm..." "...vvv....vvv..." "................")
         ((14 "...mmM....Mmm...") (15 "...mmM....Mmm...") (16 "...cMM....MMc...")
          (17 "..mmM......Mmm..") (18 "..vMM......MMv..") (19 "..mMM......MMm..")
          (20 ".MMM........MMM.") (21 ".mMM........MMm.") (22 ".vvv........vvv."))
         ((1 "cc...mCggCm...cc") (2 ".c..mgkGkgkm..c.") (3 ".m..mgkkkkgm..m.")
          (4 ".mm..mggggm..mm.") (5 "..mmvvMMMMvvmm..") (6 "...mVmcCCcmVm...")
          (7 "....mmCCCCmm....") (8 "....mmgMMgmm....") (9 "....mmcCCcmm....")
          (10 "....mmMggMmm....") (11 "....mmMMMMmm...."))
         ((0 "........mMMm....") (1 ".......mCggCm...") (2 "......mgkkkgkm..")
          (3 "......mggkkggm..") (4 ".......mggggm...") (6 "..vvVmcCCcmVvv..")
          (7 ".vV.mmCCCCmm.Vv.") (8 ".m..mmgMMgmm..m.") (9 "m...mmcCCcmm...m")
          (10 "c...mmMggMmm...c") (11 "....mmMMMMmm...."))
         (".....cc................." "..mMMm..vVvvvv....vv...." ".mggkgmvVmcCCmmMMmmMMvv."
          ".mgkggmmmCCCCMmmMMcMMmvv" "..mggmvvmcCCmmMmmmMMmmv." "ccc..mmmc....vvcc......."))
        (pale-choirist
         ("......wwww......" ".....wwggww....." "....wwkwwkww...." "....wwkkkkww...."
          "....wwkppkww...." ".....wwkkww....." "......wggw......" "....wVVggVVw...."
          "...wwVgCCgVww..." "..CwwVggggVwwC.." "..yYwVgwwgVwYy.." "..yYwVggggVwYy.."
          "...wwVggggVww..." "...wwVVggVVww..." "...wVggggggVw..." "...wVggggggVw..."
          "..wwVggwwggVww.." "..wwVggggggVww.." "..wwVggwwggVww.." ".wwwVVggggVVwww."
          ".wwwVVVVVVVVwww." ".gwwVVggggVVwwg." ".C.wV.g..g.Vw.C." "................")
         ((10 "...yYVgwwgVwYy..") (11 "..yYwVggggVwwYy.") (18 "...wwVggwwggVww.")
          (19 "..wwwVVggggVVwww") (20 "..wwwVVVVVVVVwww") (21 "...wwVVggggVVww.")
          (22 "...C.Vg..g.wV.C."))
         ((0 ".yY...wwww...Yy.") (1 ".yY..wwggww..Yy.") (2 ".Cw.wwkwwkww.wC.")
          (3 "..wwwkkkkkkwww..") (4 "...wwkppppkww...") (5 "....wkppppkw....")
          (6 ".....wkkkkw.....") (8 "....wVgCCgVw....") (9 "....wVggggVw....")
          (10 "....wVgwwgVw....") (11 "....wVggggVw...."))
         ((0 "....wwww........") (1 "...wwggww.......") (2 "..wwkwwkww......")
          (3 "..wwwwwwww......") (4 "..wwwkkwww......") (5 "...wwkkww.......")
          (6 ".....wggw.......") (8 "..wwwVgCCgVwww..") (9 ".CwwwVggggVwwwC.")
          (10 "yYw..VgwwgV..wYy") (11 "yY...VggggV...Yy"))
         ("................ww......" "....wwwwVVwwwwwwwwww...." "..wwVVggggggVVggwwwgww.."
          ".wwVggwwggggCCgggwkkwww." "wwwVVggggggVVwwwwwpkwkw." ".g.wwwww.wwwyYy..wwwww.."))
        (ocular-sentinel
         ("...v..vVVv..v..." "..vV.vCCCCv.Vv.." "..VvCCCCCCCCvV.." ".vvCCwwwwwwCCvv."
          ".vCCwwrrrrwwCCv." "vVCwwrRyyRrwCCVv" "vVCwwrRkkRrwCCVv" "vVCwwrRGGRrwCCVv"
          "vVCwwrRkkRrwCCVv" ".vCCwwrRrrwwCCv." ".vvCCwwwwwwCCvv." "..VvCCrrrrCCvV.."
          "..vV.vCCCCv.Vv.." "...v..vvvv..v..." "..vV.v.vv.v.Vv.." ".vV.v..vv..v.Vv."
          ".v..V..vV..V..v." "v...v..vV..v...v" "....p......p...." "................")
         ((13 "..v...vvvv...v..") (14 "...vVv.vv.vVv...") (15 "..vV..vvvv..Vv..")
          (16 "..v..V.vV.V..v..") (17 "...v.v.vV.v.v...") (18 "......p..p......"))
         ((4 ".vCCwrrrrrrwCCv.") (5 "vVCwrRyyyyRrwCVv") (6 "vVCwrRyGGyRrwCVv")
          (7 "vVCwrRyGGyRrwCVv") (8 "vVCwrRyyyyRrwCVv") (9 ".vCCwrrrrrrwCCv.")
          (14 "vvV.v..vv..v.Vvv") (15 "V..v...vv...v..V"))
         ((3 ".vvCCCCCCCCCCvv.") (4 ".vCCCCCCCCCCCCv.") (5 "vVCCCCCCCCCCCCVv")
          (6 "vVCkkkkkkkkkkCVv") (7 "vVCwwrRkkRrwwCVv") (8 "vVCCCrrrrrrCCCVv")
          (9 ".vCCCCCrrCCCCCv.") (10 ".vvCCCCrCCCCCvv."))
         (".......vvCCCCCv......." ".....vCCwwwwwwCCv....." "....vCwwrRRRrwwwCv...."
          "...vVCwrRkkGRrwwCVv..." "..vVCCwwrRRrrwwCCVvv.." ".vV.vCCwwwwwwCCCv.Vvv."
          "vv.vV.vvCrrCCvv.vV..vv" "v..v.p..rrr..p...vv..v"))
        (hollow-choir
         ("..yY..vVVv..Yy.." "..YywVwkkwVwYy.." "...vVwkGkwVv...." "..vVVrRRRRrVVv.."
          ".vVVrRwkwkwRrVV." ".vVVRkpkkkpkRVv." ".vVVrRkwkwRrVVv." ".wVVvvCCCCvvVVw."
          "wwVVvCwkkwCvVVww" "ggVVvCGGGGCvVVgg" "yYVVvVwkkwVvVVYy" "YywVvVVrrVVvVwYy"
          ".wwVVvRkkRvVVww." ".ggVVvVwwVvVVgg." ".wwVVVVyyVVVVww." "wwVVvvCCCCvvVVww"
          "ggVVvVwwwwVvVVgg" "vVVVVvVggVvVVVVv" "vVVvVVVyyVVVvVVv" "vVvvVvvvvvvVvvVv"
          "vVv.VvVVVVvV.vVv" "vv..vVVvvVVv..vv" "C...vv.CC.vv...C" "................")
         ((10 "ggVVvVwkkwVvVVgg") (11 "yYVvVVrrVVvVwwYy") (19 ".vVvvVvvvvVvvVvv")
          (20 ".vVv.VvVVVvV.Vvv") (21 ".vv..VVvvVVv..vv") (22 "..C..vv.CC.vv..C"))
         ((2 "...vVkkkkkkVv...") (3 "..vVRRRRRRRRVv..") (4 ".vVRkkkkkkkkRVv.")
          (5 ".vVRkkppppkkRVv.") (6 ".vVRkkppppkkRVv.") (7 ".wVVRkkkkkkRVVw.")
          (8 "wwVVvCkkkkCvVVww") (9 "ggVVvCkppkCvVVgg") (10 "yYVVvVkkkkVvVVYy")
          (12 ".wwVVkkkkkkVVww.") (13 ".ggVVkppppkVVgg.") (14 ".wwVVvkkkkvVVww."))
         ((0 "....yY..vVVv..Yy") (1 "....YywVwkkwVwYy") (2 ".....vVwkkkwVv..")
          (3 "...vVVrRRRRrVVv.") (5 ".vVVRrrrrrrrRVv.") (9 "ggVVvCkkkkCvVVgg")
          (12 ".wwVVvRrrRvVVww.") (13 ".ggVVvVrrVvVVgg."))
         ("..........vVVv............" ".....yY.vVVRRRRVv...Yy...."
          "...yYVVVVRkwkwkRVVVVwwYy.." ".vvVVwkkwVRkppkRVvCwkkwVv."
          "vVVvVVwwVVrRRRrVVvCGGGCVVv" "vVvvgGVVvvCCCCvvVVvwwvvvVv"
          "ww.vvVVvVVVVyyVVVVVvVVvvgg" "w..vv..vvvC.vv.Cvvv..vv..w"))))

    ;; The rows of a frame: walk-1, walk-2, attack, hurt, or corpse.
    (define (creature-art kind frame)
      (let* ((entry (cdr (or (assq kind art) (error "no art for creature" kind))))
             (standing (car entry)))
        (case frame
          ((walk-1) standing)
          ((walk-2) (redraw standing (list-ref entry 1)))
          ((attack) (redraw standing (list-ref entry 2)))
          ((hurt) (redraw standing (list-ref entry 3)))
          ((corpse) (list-ref entry 4))
          (else (error "unknown creature frame" frame)))))))
