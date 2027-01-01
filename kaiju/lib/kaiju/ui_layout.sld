;; Where everything goes in the Editor, Star Map, Molt Perks, and Comfort overlays, shared by drawing
;; and hit testing, plus their number formats. A rect is #(x y width height), in pixels.
(define-library (kaiju ui_layout)
  (export in-rect?
          ed-layout ed-tab-rect ed-util-rect ed-preview-rect ed-slider-rect ed-reset-shape-rect ed-part-rect
          ed-swatch-rect ed-preset-rect ed-import-rect ed-save-rival-rect
          starmap-layout starmap-body-pos starmap-body-rect starmap-list-rect
          molt-layout molt-stage-rect molt-respec-rect molt-card-rect molt-tab-rect move-rect move-columns
          comfort-rows comfort-panel-rect comfort-row-rect
          ed-fmt-2 fmt-pct)
  (import (scheme base) (scheme inexact) (kaiju math_util) (only (kaiju solar) landable-count solar-body-ref body-radius star-map-positions))
  (begin
    (define (in-rect? mx my x y w h)
      (and (>= mx x) (<= mx (+ x w)) (>= my y) (<= my (+ y h))))

    ;; -- Formats --
    (define (ed-fmt-2 x)
      (let* ((n (exact (round (* 100.0 x))))
             (ip (quotient n 100))
             (fp (remainder (abs n) 100)))
        (string-append (number->string ip) "." (if (< fp 10) "0" "") (number->string fp) "x")))

    (define (fmt-pct v)
      (string-append (number->string (exact (round (* 100.0 v)))) "%"))

    ;; -- Editor --
    ;; #(w h view-w panel-x panel-w pad inner-w tab-y tab-h body-y body-h util-y util-h)
    (define (ed-layout w h)
      (let* ((panel-w (clamp (* 0.42 w) 390.0 540.0))
             (view-w (- w panel-w))
             (panel-x view-w)
             (pad 16.0)
             (inner-w (- panel-w (* 2.0 pad)))
             (tab-y 16.0) (tab-h 32.0)
             (util-h 34.0) (util-y (- h util-h 14.0))
             (body-y (+ tab-y tab-h 14.0))
             (body-h (- util-y body-y 12.0)))
        (vector w h view-w panel-x panel-w pad inner-w tab-y tab-h body-y body-h util-y util-h)))

    (define (ed-tab-rect lay i)
      (let* ((px (vector-ref lay 3)) (pad (vector-ref lay 5)) (iw (vector-ref lay 6))
             (ty (vector-ref lay 7)) (th (vector-ref lay 8))
             (bw (/ (- iw 18.0) 4.0)))
        (vector (+ px pad (* i (+ bw 6.0))) ty bw th)))

    (define (ed-util-rect lay i)
      (let* ((px (vector-ref lay 3)) (pad (vector-ref lay 5)) (iw (vector-ref lay 6))
             (uy (vector-ref lay 11)) (uh (vector-ref lay 12))
             (bw (/ (- iw 18.0) 4.0)))
        (vector (+ px pad (* i (+ bw 6.0))) uy bw uh)))

    (define (ed-preview-rect lay i)
      (let* ((h (vector-ref lay 1)) (vw (vector-ref lay 2))
             (bw (/ (- vw 56.0) 5.0)))
        (vector (+ 16.0 (* i (+ bw 6.0))) (- h 44.0) bw 30.0)))

    (define (ed-slider-rect lay i)
      (let* ((px (vector-ref lay 3)) (pad (vector-ref lay 5)) (iw (vector-ref lay 6))
             (by (vector-ref lay 9)) (bh (vector-ref lay 10))
             (row-h (min 76.0 (/ (- bh 58.0) 4.0))))
        (vector (+ px pad) (+ by (* i row-h) 24.0) iw 18.0)))

    (define (ed-reset-shape-rect lay)
      (let* ((px (vector-ref lay 3)) (pad (vector-ref lay 5)) (iw (vector-ref lay 6))
             (by (vector-ref lay 9)) (bh (vector-ref lay 10))
             (row-h (min 76.0 (/ (- bh 58.0) 4.0))))
        (vector (+ px pad) (+ by (* 4.0 row-h) 6.0) iw 32.0)))

    ;; `count` is how many parts the row has, if more than four.
    (define (ed-part-rect lay row col . opt-count)
      (let* ((px (vector-ref lay 3)) (pad (vector-ref lay 5)) (iw (vector-ref lay 6))
             (by (vector-ref lay 9)) (bh (vector-ref lay 10))
             (row-h (clamp (/ (- bh 48.0) 6.0) 50.0 74.0))
             (btn-h (- row-h 20.0))
             (count (max 4 (if (pair? opt-count) (car opt-count) 4)))
             (bw (/ (- iw (* 6.0 (- count 1))) count)))
        (vector (+ px pad (* col (+ bw 6.0))) (+ by (* row row-h) 16.0) bw btn-h)))

    (define (ed-swatch-rect lay row col count)
      (let* ((px (vector-ref lay 3)) (pad (vector-ref lay 5)) (iw (vector-ref lay 6))
             (by (vector-ref lay 9)) (bh (vector-ref lay 10))
             (row-h (clamp (/ (- bh 20.0) 3.0) 72.0 108.0))
             (gap 6.0)
             (sw (min 40.0 (/ (- iw (* gap (- count 1))) count)))
             (sh (min 40.0 (- row-h 34.0))))
        (vector (+ px pad (* col (+ sw gap))) (+ by (* row row-h) 24.0) sw sh)))

    (define (ed-preset-rect lay i)
      (let* ((px (vector-ref lay 3)) (pad (vector-ref lay 5)) (iw (vector-ref lay 6))
             (by (vector-ref lay 9)) (bh (vector-ref lay 10))
             (row-h (clamp (/ (- bh 80.0) 4.0) 68.0 96.0)))
        (vector (+ px pad) (+ by (* i row-h)) iw (- row-h 10.0))))

    ;; Below the presets: the import box, a line of feedback, then the build code and SAVE AS RIVAL.
    (define (ed-import-rect lay)
      (vector (+ (vector-ref lay 3) (vector-ref lay 5)) (+ (vector-ref lay 9) (vector-ref lay 10) -78.0)
              (vector-ref lay 6) 26.0))

    (define (ed-save-rival-rect lay)
      (let ((bw 110.0))
        (vector (- (+ (vector-ref lay 3) (vector-ref lay 5) (vector-ref lay 6)) bw)
                (+ (vector-ref lay 9) (vector-ref lay 10) -30.0) bw 26.0)))

    ;; -- Star map --
    ;; #(w h map-w panel-w center-x center-y scale)
    (define (starmap-layout w h)
      (let* ((panel-w (clamp (* 0.30 w) 270.0 340.0))
             (map-w (- w panel-w))
             (cx (* 0.5 map-w))
             (cy (* 0.52 h))
             (scale-r (* 0.42 (min map-w (- h 90.0)))))
        (vector w h map-w panel-w cx cy scale-r)))

    (define (starmap-body-pos lay now solar-idx)
      (let* ((cx (vector-ref lay 4))
             (cy (vector-ref lay 5))
             (sr (vector-ref lay 6))
             (pos (vector-ref (star-map-positions now) solar-idx))
             (b (solar-body-ref solar-idx))
             (rad (if (< solar-idx landable-count) (clamp (* 3.2 (/ (log (body-radius b)) (log 10.0))) 11.0 26.0) (+ 5.0 (* 0.7 (- solar-idx landable-count))))))
        (vector (+ cx (* sr (vector-ref pos 0)))
                (- cy (* sr (vector-ref pos 1)))
                rad)))

    (define (starmap-body-rect lay now solar-idx)
      (let* ((pos (starmap-body-pos lay now solar-idx))
             (bx (vector-ref pos 0))
             (by (vector-ref pos 1))
             (half (+ (vector-ref pos 2) 6.0)))
        (vector (- bx half) (- by half) (* 2.0 half) (* 2.0 half))))

    (define (starmap-list-rect lay solar-idx)
      (let ((px (vector-ref lay 2))
            (pw (vector-ref lay 3)))
        (vector (+ px 14.0) (+ 82.0 (* solar-idx 72.0)) (- pw 28.0) 62.0)))

    ;; -- Molt perks --
    ;; #(w h panel-x panel-y panel-w panel-h)
    (define (molt-layout w h)
      (let* ((pw (clamp (- w 64.0) 640.0 980.0))
             (ph (clamp (- h 64.0) 440.0 620.0))
             (px (* 0.5 (- w pw)))
             (py (* 0.5 (- h ph))))
        (vector w h px py pw ph)))

    (define (molt-stage-rect lay s)
      (let* ((px (vector-ref lay 2))
             (py (vector-ref lay 3))
             (idx (- s 2)))
        (vector (+ px 20.0 (* idx 68.0)) (+ py 52.0) 60.0 26.0)))

    (define (molt-respec-rect lay)
      (let* ((px (vector-ref lay 2))
             (py (vector-ref lay 3))
             (pw (vector-ref lay 4)))
        (vector (- (+ px pw) 136.0) (+ py 18.0) 116.0 28.0)))

    ;; Switches between perks and moves.
    (define (molt-tab-rect lay)
      (vector (- (+ (vector-ref lay 2) (vector-ref lay 4)) 266.0) (+ (vector-ref lay 3) 18.0) 120.0 28.0))
    ;; The moves are in rows of five, with room for three lines under them.
    (define move-columns 5)
    (define (move-rect lay i count)
      (let* ((gap 8.0) (rows (quotient (+ count move-columns -1) move-columns))
             (cw (/ (- (vector-ref lay 4) 40.0 (* gap (- move-columns 1))) move-columns))
             (ch (/ (- (vector-ref lay 5) 154.0 (* gap (- rows 1))) rows)))
        (vector (+ (vector-ref lay 2) 20.0 (* (modulo i move-columns) (+ cw gap)))
                (+ (vector-ref lay 3) 58.0 (* (quotient i move-columns) (+ ch gap))) cw ch)))

    (define (molt-card-rect lay i)
      (let* ((px (vector-ref lay 2))
             (py (vector-ref lay 3))
             (pw (vector-ref lay 4))
             (ph (vector-ref lay 5))
             (gap 14.0)
             (cw (/ (- pw 40.0 (* 2.0 gap)) 3.0))
             (ch (clamp (* 0.30 ph) 112.0 156.0)))
        (vector (+ px 20.0 (* i (+ cw gap))) (+ py 108.0) cw ch)))

    ;; -- Comfort --
    (define comfort-rows 13)
    (define (comfort-pitch h) (min 44.0 (/ (- h 124.0) comfort-rows))) ; from one row to the next
    (define (comfort-panel-rect w h)
      (let ((pw (clamp (* 0.62 w) 480.0 660.0))
            (ph (+ 84.0 (* (comfort-pitch h) comfort-rows))))
        (vector (* 0.5 (- w pw)) (* 0.5 (- h ph)) pw ph)))
    (define (comfort-row-rect w h row)
      (let ((p (comfort-panel-rect w h)))
        (vector (+ (vector-ref p 0) 24.0) (+ (vector-ref p 1) 64.0 (* row (comfort-pitch h))) (- (vector-ref p 2) 48.0) (- (comfort-pitch h) 8.0))))))
