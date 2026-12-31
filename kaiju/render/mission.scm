;; Missions on screen: where they start and lead, what to do, and the story. Included by main.scm.

(define mission-gold '#(255 214 90))
(define shell-color '#(226 214 188))

;; A ring and a beam where a mission starts or its step leads, and what it protects.
(define (draw-mission-places!)
  (for-each (lambda (up) (draw-spot! (scale up (terrain-radius world up)) up)) (mission-marks))
  (let ((up (guarded-spot)))
    (when up
      (let ((r (max 1.2 (* 0.4 height))) (left (task-ward mission)))
        (ball! (scale up (+ (terrain-radius world up) (* 0.6 r))) (* r (+ 0.4 (* 0.6 left))) shell-color (+ 0.5 (* 0.5 left)) 255)))))

;; How far it is, over the place, or an arrow at the edge of the screen.
(define (draw-mission-labels!)
  (for-each
   (lambda (up)
     (let* ((point (scale up (+ (terrain-radius world up) (* 1.5 height)))) (p (project cam point)) (away (meters-from (frame-up frame) up)))
       (draw-warning! 'mission point 12 #f 255 214 90)
       (when (and (seen? p) (> away (+ 6.0 height))) (ed-text-cx (meters-text away) (sx p) (- (sy p) 14.0) 1.3 255 214 90))))
   (mission-marks)))

(define (draw-mission-panel!)
  (let ((m (mission-offered)) (x (/ (km/width) 2.0)) (y (- (km/height) 250)))
    (when m
      (let ((text (string-append "ENTER  start " (string-upcase (mission-title m)))))
        (km/rect (- x 170) y 340 24 8 12 22 200)
        (ed-text-cx text x (+ y 7) 1.4 255 214 90))))
  (when mission
    (let* ((step (task-step mission)) (status (task-status mission)) (guard? (guarded-spot)) (x 396) (y (if (and rival (rival-apex rival) (eq? (rival-mood rival) 'fight)) 100 48)) (w (min 372 (- (km/width) 564)))) ; short of the minimap
      (km/rect x y w (if guard? 62 46) 8 12 22 200)
      (km/rect-lines x y w (if guard? 62 46) 1.2 255 150 60 220)
      (km/text (string-append (string-upcase (mission-title (task-mission mission))) "  " (whole (+ 1 (task-index mission))) "/" (whole (length (mission-steps (task-mission mission))))) (+ x 12) (+ y 8) 1.2 255 170 90)
      (km/text status (+ x w (- (+ 12 (* 9 (string-length status))))) (+ y 7) 1.5 255 236 190)
      (km/text (step-text step) (+ x 12) (+ y 26) 1.2 232 238 248)
      (when guard?
        (km/rect (+ x 12) (+ y 46) (- w 24) 8 40 44 58 255)
        (km/rect (+ x 12) (+ y 46) (* (- w 24) (task-ward mission)) 8 226 214 188 255)))))

;; What the radio, the news, or someone in the street says. The kaiju never does.
(define (draw-story!)
  (when (and story-line (< now story-until))
    (let*-values (((who r g b) (case (car story-line) ((radio) (values "RADIO" 140 220 170)) ((news) (values "NEWS" 150 200 255)) (else (values "SOMEONE" 255 200 120))))
                  ((text) (values (cadr story-line)))
                  ((wide) (values (* 7.8 (+ (string-length who) 2 (string-length text))))) ((x) (values (- (/ (km/width) 2.0) (* 0.5 wide)))) ((y) (values (- (km/height) 216))))
      (km/rect (- x 14) y (+ wide 28) 26 8 12 22 205)
      (km/text who x (+ y 9) 1.3 r g b)
      (km/text text (+ x (* 7.8 (+ 2 (string-length who)))) (+ y 9) 1.3 238 240 246))))
