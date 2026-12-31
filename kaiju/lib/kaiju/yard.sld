;; The movement test yard: what stands in it, and what its readouts measure. Everything is laid out in
;; body heights, `x` to the right of where the kaiju starts and `y` ahead of it, so it fits any size.
(define-library (kaiju yard)
  (export yard-planet pieces movers piece-kind piece-word piece-x piece-y piece-wide piece-deep piece-tall piece-size piece-pace
          piece-label mover-at
          new-meter meter-step meter-speed meter-top meter-reach meter-air meter-wall
          no-hits add-hit hits-last hits-total hits-count hits-at)
  (import (scheme base) (scheme inexact) (kaiju sphere) (kaiju dev) (kaiju math_util))
  (begin
    ;; It lies on a planet this many body heights in radius: too big to leave, and flat to the eye.
    (define yard-planet 5000.0)

    ;; `size` is the one written on it, after `word`. A gap is only a label. `pace` is how fast it
    ;; drives, as a share of the kaiju's sprint, and 0 for what stands still.
    (define-record-type <piece>
      (piece kind word x y wide deep tall size pace)
      piece?
      (kind piece-kind) ; block, ramp, dummy, crate, truck, or gap
      (word piece-word)
      (x piece-x) (y piece-y)
      (wide piece-wide) (deep piece-deep) (tall piece-tall)
      (size piece-size)
      (pace piece-pace))

    (define (ramp x y run tall wide degrees) (piece 'ramp "RAMP" x (+ y (* 0.5 run)) wide run tall degrees 0.0))

    ;; A ramp up to platforms with wider and wider gaps, straight ahead.
    (define course
      (let loop ((y 21.5) (gaps '(2.0 4.0 8.0 16.0 32.0))
                 (out (list (piece 'block "LEDGE" 0.0 17.5 6.0 8.0 2.0 2.0 0.0) (ramp 0.0 8.0 5.5 2.0 6.0 20))))
        (if (null? gaps) (reverse out)
            (let ((gap (car gaps)))
              (loop (+ y gap 6.0) (cdr gaps)
                    (cons (piece 'block "LEDGE" 0.0 (+ y gap 3.0) 6.0 6.0 2.0 2.0 0.0)
                          (cons (piece 'gap "GAP" 0.0 (+ y (* 0.5 gap)) 6.0 gap 0.0 gap 0.0) out)))))))
    (define pieces
      (append
       course
       (map (lambda (tall y) (piece 'block "WALL" -16.0 y 4.0 8.0 tall tall 0.0)) '(1.0 2.0 4.0 8.0 16.0) '(8.0 18.0 28.0 38.0 48.0))
       (list (piece 'block "WALL" -28.0 28.0 1.0 40.0 6.0 6.0 0.0)) ; long, to run along
       (map (lambda (tall y) (piece 'block "LEDGE" 14.0 y 4.0 3.0 tall tall 0.0)) '(0.15 0.5 1.0 1.5 3.0) '(8.0 13.0 18.0 23.0 28.0))
       (map (lambda (degrees y) (ramp 24.0 y (/ 3.0 (tan (* degrees (/ pi 180.0)))) 3.0 4.0 degrees)) '(10 20 30 45) '(8.0 30.0 43.0 53.0))
       (map (lambda (size x) (piece 'crate "BOX" x 3.0 size size size size 0.0)) '(0.25 0.5 1.0 1.5) '(-3.0 -5.0 -7.5 -11.0))
       (map (lambda (tall x) (piece 'dummy "DUMMY" x 3.0 (* 0.4 tall) (* 0.4 tall) tall tall 0.0)) '(0.5 1.0 2.0) '(4.0 7.0 11.0))))
    ;; They drive from side to side behind the start. Their `wide` is along the way they go.
    (define movers
      (list (piece 'truck "CAR" 0.0 -8.0 1.5 0.8 0.6 1.5 0.3)
            (piece 'truck "TRUCK" 0.0 -14.0 3.0 1.4 1.2 3.0 0.5)
            (piece 'truck "HAULER" 0.0 -22.0 6.0 2.6 2.4 6.0 0.8)))

    ;; Where one that drives `speed` body heights a second is after `seconds`, and which way it faces.
    (define road 20.0) ; to either side
    (define (mover-at speed seconds)
      (let* ((far (* speed seconds)) (lap (* 4.0 road)) (at (- far (* lap (floor (/ far lap))))))
        (if (< at (* 2.0 road)) (values (- at road) 1.0) (values (- (* 3.0 road) at) -1.0))))

    ;; Two lines: its size in body heights, or degrees, and in meters for a kaiju `height` meters tall.
    ;; `speed` is in meters a second.
    (define (piece-label p height speed)
      (list (string-append (piece-word p) " " (value-text (piece-size p)) (if (eq? (piece-kind p) 'ramp) " DEG" "x"))
            (string-append (meters-text (* height (if (eq? (piece-kind p) 'ramp) (piece-tall p) (piece-size p))))
                           (cond ((eq? (piece-kind p) 'ramp) " UP") ((> speed 0.0) (string-append ", " (meters-text speed) "/s")) (else "")))))

    ;; -- Readouts --------------------------------------------------------------------------------
    ;; In meters and seconds. The last jump's stay until the next one, or the next drop off an edge.
    (define-record-type <meter>
      (%meter up feet from-up from-feet flying? speed top reach air wall)
      meter?
      (up m-up) (feet m-feet)                ; where it was last frame,
      (from-up m-from-up) (from-feet m-from-feet) ; and where it took off
      (flying? m-flying?)
      (speed meter-speed) ; over the ground
      (top meter-top)     ; height of the jump,
      (reach meter-reach) ; its length over the ground,
      (air meter-air)     ; its seconds in the air,
      (wall meter-wall))  ; and the highest the feet got up a wall beside it
    (define (new-meter up feet) (%meter up feet up feet #f 0.0 0.0 0.0 0.0 0.0))
    (define (apart a b) (let ((d (add a (scale b -1.0)))) (* (planet-radius) (sqrt (dot d d)))))
    ;; One frame later. `wall` is how high the feet are up a wall it touches, or #f.
    (define (meter-step m dt up feet airborne? wall)
      (let* ((new? (and airborne? (not (m-flying? m))))
             (from-up (if new? (m-up m) (m-from-up m))) (from-feet (if new? (m-feet m) (m-from-feet m)))
             (keep (lambda (x) (if new? 0.0 x)))
             (jumping? (or airborne? (m-flying? m)))) ; the frame it lands on counts
        (%meter up feet from-up from-feet airborne?
                (/ (apart up (m-up m)) dt)
                (if jumping? (max (keep (meter-top m)) (- feet from-feet)) (meter-top m))
                (if jumping? (apart up from-up) (meter-reach m))
                (if jumping? (+ dt (keep (meter-air m))) (meter-air m))
                (max (keep (meter-wall m)) (or wall 0.0)))))

    ;; Damage to the dummies. It adds up until they are left alone for a while.
    (define combo-seconds 2.0)
    (define-record-type <hits>
      (hits last total count at)
      hits?
      (last hits-last) (total hits-total) (count hits-count) (at hits-at))
    (define no-hits (hits 0.0 0.0 0 -100.0))
    (define (add-hit h damage now)
      (if (> (- now (hits-at h)) combo-seconds)
          (hits damage damage 1 now)
          (hits damage (+ damage (hits-total h)) (+ 1 (hits-count h)) now)))))
