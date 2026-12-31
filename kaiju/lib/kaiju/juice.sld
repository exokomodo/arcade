;; Combat juice: hitstop length, flying shards, and fading ground decals. Pools are lists, newest
;; first, and never outgrow their caps.
(define-library (kaiju juice)
  (export hitstop-seconds gentle
          max-shards shard-seconds spawn-shards step-shards shift-shards
          shard? shard-point shard-born shard-size shard-spin shard-color shard-fade
          max-decals make-decal add-decal live-decals
          decal? decal-kind decal-up decal-center decal-ring decal-radius decal-born decal-life decal-fade
          decal-color)
  (import (scheme base) (scheme inexact) (kaiju sphere) (kaiju tuning))
  (begin
    (define (hitstop-seconds) (tuned 'hitstop))
    (define max-shards 64)
    (define shard-seconds 1.6)
    (define max-decals 48)

    ;; Comfort scale 0..1 -> how much of an effect remains. Gentle, but still readable, at 0.
    (define (gentle comfort-scale) (+ 0.3 (* 0.7 comfort-scale)))

    (define (take-up-to xs n)
      (let loop ((xs xs) (n n) (out '()))
        (if (or (<= n 0) (null? xs)) (reverse out) (loop (cdr xs) (- n 1) (cons (car xs) out)))))
    (define (keep ok? xs)
      (let loop ((xs xs) (out '()))
        (cond ((null? xs) (reverse out))
              ((ok? (car xs)) (loop (cdr xs) (cons (car xs) out)))
              (else (loop (cdr xs) out)))))

    ;; -- Shards ------------------------------------------------------------------------------
    (define-record-type <shard>
      (make-shard point velocity born size spin color floor rate)
      shard?
      (point shard-point)
      (velocity shard-velocity)
      (born shard-born)
      (size shard-size)     ; meters
      (spin shard-spin)     ; radians per second
      (color shard-color)
      (floor shard-floor)   ; radius it comes to rest at, or #f when weightless in space
      (rate shard-rate))    ; big debris plays faster than real time, like big jumps

    ;; Adds `n` shards thrown from `point`, mostly along `up`. `rand` is (lambda (lo hi) ...).
    (define (spawn-shards pool n point up size speed spin color floor rate now rand)
      (let loop ((i 0) (pool pool))
        (if (>= i n)
            (take-up-to pool max-shards)
            (let ((aim (add (scale up (rand 0.5 1.0))
                            (vector (rand -0.6 0.6) (rand -0.6 0.6) (rand -0.6 0.6)))))
              (loop (+ i 1)
                    (cons (make-shard point (scale aim speed) now (* size (rand 0.6 1.4))
                                      (* spin (rand -1.0 1.0)) color floor rate)
                          pool))))))

    (define (step-shard s dt)
      (let* ((p (shard-point s)) (v (shard-velocity s)) (floor (shard-floor s))
             (t (* dt (shard-rate s)))
             (moved (add p (scale v t)))
             (with (lambda (p v)
                     (make-shard p v (shard-born s) (shard-size s) (shard-spin s) (shard-color s) floor
                                 (shard-rate s)))))
        (if (not floor)
            (with moved v)
            (let* ((r (sqrt (dot p p)))
                   (gravity (/ (square (escape-speed r)) (* 2.0 r))) ; escape speed is sqrt(2 g r)
                   (up (normalize moved)))
              (if (<= (dot moved up) floor)
                  (with (scale up floor) (vector 0.0 0.0 0.0))
                  (with moved (add v (scale up (- (* gravity t))))))))))
    (define (step-shards pool now dt)
      (map (lambda (s) (step-shard s dt))
           (keep (lambda (s) (< (- now (shard-born s)) shard-seconds)) pool)))
    (define (shift-shards pool by)
      (map (lambda (s)
             (make-shard (add (shard-point s) by) (shard-velocity s) (shard-born s) (shard-size s)
                         (shard-spin s) (shard-color s) (shard-floor s) (shard-rate s)))
           pool))
    ;; Solid at first, gone at the end.
    (define (shard-fade s now)
      (max 0.0 (min 1.0 (* 2.5 (- 1.0 (/ (- now (shard-born s)) shard-seconds))))))

    ;; -- Decals ------------------------------------------------------------------------------
    (define-record-type <decal>
      (%make-decal kind up center ring radius born life)
      decal?
      (kind decal-kind)     ; fire, frost, plasma, acid, or crack
      (up decal-up)
      (center decal-center) ; world points on the ground
      (ring decal-ring)
      (radius decal-radius)
      (born decal-born)
      (life decal-life))
    (define corners 9)

    ;; A ragged patch of ground. `ground` gives the planet's radius along a unit vector.
    (define (make-decal kind up radius ground now rand)
      (let* ((u (normalize up))
             (side (if (< (abs (vector-ref u 1)) 0.9) #(0.0 1.0 0.0) #(1.0 0.0 0.0)))
             (fr (make-frame u side))
             (on-ground (lambda (dir) (scale dir (ground dir))))
             (ring (make-vector corners #f)))
        (do ((i 0 (+ i 1))) ((= i corners))
          (let ((a (/ (* 2.0 pi i) corners)))
            (vector-set! ring i
                         (on-ground (frame-up (frame-walk fr (sin a) (cos a)
                                                          (/ (* radius (rand 0.72 1.0)) (planet-radius))))))))
        (%make-decal kind u (on-ground u) ring radius now (rand 10.0 14.0))))
    (define (add-decal pool decal) (take-up-to (cons decal pool) max-decals))
    (define (live-decals pool now) (keep (lambda (d) (< (- now (decal-born d)) (decal-life d))) pool))
    ;; 1 to 0, easing at both ends.
    (define (decal-fade d now)
      (let ((x (max 0.0 (min 1.0 (/ (- now (decal-born d)) (decal-life d))))))
        (- 1.0 (* x x (- 3.0 (* 2.0 x))))))
    (define (decal-color kind)
      (case kind
        ((frost) #(214 240 255))
        ((crack) #(44 36 32))
        ((plasma) #(136 70 206))
        ((acid) #(112 204 62))
        (else #(36 26 24))))))
