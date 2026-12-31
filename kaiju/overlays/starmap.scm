;; The star map (N). Included by main.scm.

;; The layout for the window as it is now.
(define (starmap-layout) (starmap-layout-in (inexact (km/width)) (inexact (km/height))))
(define (starmap-name s) (planet-name (solar->planet-idx s)))
(define (starmap-body-rect solar-idx) (starmap-body-rect-in (starmap-layout) now solar-idx))

;; Calls (f solar-idx) for every world that is left.
(define (each-body f) (do ((s 0 (+ s 1))) ((= s (solar-body-count))) (unless (gone? (solar->planet-idx s)) (f s))))

(define (update-starmap! dt)
  (define lay (starmap-layout))
  (define mx (km/mouse-x))
  (define my (km/mouse-y))
  (define click? (km/mouse-pressed? 0))
  ;; 1-6 quick select matching solar body order.
  (do ((s 0 (+ s 1))) ((= s landable-count))
    (when (km/key-pressed? (+ 49 s))
      (select-destination! (solar->planet-idx s))))
  (when (km/key-pressed? 9) ; Tab
    (cycle-destination!))
  (when click?
    (let ((best-s #f) (best-d2 1e18))
      (do ((s 0 (+ s 1))) ((= s (solar-body-count)))
        (let* ((rc (starmap-body-rect s))
               (rx (vector-ref rc 0)) (ry (vector-ref rc 1))
               (rw (vector-ref rc 2)) (rh (vector-ref rc 3)))
          (when (and (in-rect? mx my rx ry rw rh) (not (gone? (solar->planet-idx s))))
            (let* ((cx (+ rx (* 0.5 rw))) (cy (+ ry (* 0.5 rh)))
                   (d2 (+ (square (- mx cx)) (square (- my cy)))))
              (when (< d2 best-d2)
                (set! best-s s)
                (set! best-d2 d2))))))
      (if best-s
          (select-destination! (solar->planet-idx best-s))
          (do ((s 0 (+ s 1))) ((= s landable-count))
            (let ((rc (starmap-list-rect lay s)))
              (when (in-rect? mx my (vector-ref rc 0) (vector-ref rc 1)
                              (vector-ref rc 2) (vector-ref rc 3))
                (select-destination! (solar->planet-idx s)))))))))

(define (draw-starmap!)
  (define lay (starmap-layout))
  (define w (vector-ref lay 0))
  (define h (vector-ref lay 1))
  (define map-w (vector-ref lay 2))
  (define panel-w (vector-ref lay 3))
  (define cx (vector-ref lay 4))
  (define cy (vector-ref lay 5))
  (define sr (vector-ref lay 6))
  (define cur-s (planet->solar-idx here))
  (define tgt-s (planet->solar-idx (destination)))
  (define can-go? (or flight (can-leave-body? cur-s height (effective-jump-mult))))
  (km/clear 6 9 20)
  ;; Background stars.
  (do ((i 0 (+ i 1))) ((= i 75))
    (let ((bright (modulo (* i 47) 160)))
      (km/rect (modulo (* i 7919) (exact (round (max 1.0 map-w))))
               (modulo (* i i 311) (exact (round (max 1.0 h))))
               2 2 190 202 232 (+ 55 bright))))
  ;; Concentric orbit rings.
  (each-body
   (lambda (s)
    (let ((orad (* sr (body-orbit-radius (solar-body-ref s)))))
      (km/circle-lines cx cy orad 1.2
                       (if (= s tgt-s) 130 48)
                       (if (= s tgt-s) 120 62)
                       (if (= s tgt-s) 64 96)
                       (if (or (< s landable-count) (= s tgt-s)) 180 0)))))
  ;; Route line between HERE and TARGET.
  (unless (or (gone? here) (gone? (destination)))
   (let ((hp (starmap-body-pos lay now cur-s))
        (tp (starmap-body-pos lay now tgt-s)))
    (km/line (vector-ref hp 0) (vector-ref hp 1)
             (vector-ref tp 0) (vector-ref tp 1)
             2.5 255 214 90 190)))
  ;; Central star.
  (km/circle cx cy 34.0 255 186 70 48)
  (km/circle cx cy 24.0 255 210 100 120)
  (km/circle cx cy 16.0 255 244 196 255)
  ;; Orbiting bodies.
  (each-body
   (lambda (s)
    (let* ((b (solar-body-ref s))
           (atmo (body-atmosphere b))
           (pos (starmap-body-pos lay now s))
           (bx (vector-ref pos 0))
           (by (vector-ref pos 1))
           (rad (vector-ref pos 2))
           (here? (= s cur-s))
           (tgt? (= s tgt-s)))
      (km/circle bx by (* 1.38 rad) (tint atmo 0 1.0) (tint atmo 1 1.0) (tint atmo 2 1.0) 80)
      (km/circle bx by rad (tint atmo 0 1.15) (tint atmo 1 1.15) (tint atmo 2 1.15) 255)
      (km/circle (- bx (* 0.22 rad)) (- by (* 0.22 rad)) (* 0.62 rad)
                 (tint atmo 0 1.35) (tint atmo 1 1.35) (tint atmo 2 1.35) 255)
      (when here?
        (km/circle-lines bx by (+ rad 6.0) 2.2 120 242 186 240))
      (when tgt?
        (km/circle-lines bx by (+ rad 9.0) 2.4 255 214 90 250)))))
  ;; Names go over every body, since some pass each other.
  (each-body
   (lambda (s)
    (let* ((pos (starmap-body-pos lay now s))
           (bx (vector-ref pos 0))
           (by (vector-ref pos 1))
           (rad (vector-ref pos 2))
           (here? (= s cur-s))
           (tgt? (= s tgt-s)))
      (when (or (< s landable-count) tgt? (edible? (solar->planet-idx s)))
       (ed-text-cx (string-append (if (< s landable-count) (string-append "[" (number->string (+ s 1)) "] ") "") (starmap-name s))
                  bx (+ by rad 18.0) 1.2
                  (cond (tgt? 255) (here? 160) (else 216))
                  (cond (tgt? 220) (here? 246) (else 224))
                  (cond (tgt? 110) (here? 196) (else 238))))
      (when here?
        (ed-text-cx "HERE" bx (- by rad 14.0) 1.0 130 246 190))
      (when tgt?
        (ed-text-cx "TARGET" bx (- by rad 14.0) 1.0 255 214 90)))))
  ;; Right panel.
  (km/rect map-w 0 panel-w h 16 20 34 242)
  (km/rect map-w 0 2 h 72 92 128 255)
  (km/text "STAR MAP" (+ map-w 16.0) 18.0 2.0 255 232 180)
  (km/text (if flight "IN SPACE: SWIM TO YOUR TARGET" (if can-go?
               (string-append "READY TO LAUNCH (" (meters-text height) ")")
               (string-append "NEED " (meters-text (/ (body-leave-height (solar-body-ref cur-s))
                                                              (effective-jump-mult)))
                              " TO ESCAPE")))
           (+ map-w 16.0) 48.0 1.2
           (if can-go? 140 240) (if can-go? 236 164) (if can-go? 176 120))
  (each-body
   (lambda (s)
   (when (< s landable-count)
    (let* ((b (solar-body-ref s))
           (atmo (body-atmosphere b))
           (rc (starmap-list-rect lay s))
           (rx (vector-ref rc 0)) (ry (vector-ref rc 1))
           (rw (vector-ref rc 2)) (rh (vector-ref rc 3))
           (here? (= s cur-s))
           (tgt? (= s tgt-s)))
      (km/rect rx ry rw rh
               (cond (tgt? 62) (here? 26) (else 28))
               (cond (tgt? 52) (here? 48) (else 34))
               (cond (tgt? 28) (here? 44) (else 50))
               255)
      (km/rect-lines rx ry rw rh (if (or tgt? here?) 2.0 1.1)
                     (cond (tgt? 255) (here? 120) (else 68))
                     (cond (tgt? 214) (here? 236) (else 86))
                     (cond (tgt? 90) (here? 182) (else 118))
                     255)
      (km/circle (+ rx 20.0) (+ ry (* 0.5 rh)) 10.0
                 (tint atmo 0 1.1) (tint atmo 1 1.1) (tint atmo 2 1.1) 255)
      (km/text (string-append "[" (number->string (+ s 1)) "] " (starmap-name s))
               (+ rx 38.0) (+ ry 12.0) 1.4 240 240 246)
      (if (or here? (welcome? (solar->planet-idx s)))
          (km/text (if (edible? (solar->planet-idx s)) (string-append "r " (meters-text (solar-body-radius b)) "  SMALL ENOUGH TO EAT") (string-append "r " (meters-text (solar-body-radius b)) "  leave " (meters-text (body-leave-height b))))
                   (+ rx 38.0) (+ ry 34.0) 1.0 176 192 214)
          (km/text (string-append "TOO BIG YET: COME BACK AT " (meters-text (/ (body-arrive-height b) (effective-jump-mult))))
                   (+ rx 38.0) (+ ry 34.0) 1.0 240 164 120))
      (when here?
        (km/text "HERE" (- (+ rx rw) 48.0) (+ ry 12.0) 1.0 130 246 190))
      (when tgt?
        (km/text "TARGET" (- (+ rx rw) 62.0) (+ ry 12.0) 1.0 255 214 90))))))
  (let ((goal (destination)))
    (unless (or (landable? goal) (gone? goal))
      (km/text (string-append "TARGET: " (planet-name goal)) (+ map-w 16.0) 526.0 1.4 255 214 90)
      (km/text (string-append "r " (meters-text (planet goal 3)) (if (edible? goal) "  SMALL ENOUGH TO EAT" (string-append "  EAT IT AT " (meters-text (welcome-height goal))))) (+ map-w 16.0) 546.0 1.0 176 192 214)))
  ;; Footer hint.
  (km/rect 0 (- h 30) w 30 8 12 22 190)
  (km/text "Click body or press 1-6 to set target  TAB cycle  N/ESC/ENTER close"
           16 (- h 21) 1.5 200 208 222))
