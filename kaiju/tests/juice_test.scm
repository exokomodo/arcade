;; Shard and decal pools: caps, gravity, expiry, and comfort scaling.
(import (scheme base) (scheme inexact) (check) (kaiju sphere) (kaiju juice))

(define (middle lo hi) (* 0.5 (+ lo hi)))
(define up #(0.0 1.0 0.0))
(define ground (planet-radius))
(define (throw pool n floor now)
  (spawn-shards pool n (scale up (+ ground 1.0)) up 1.0 10.0 5.0 #(200 100 50) floor 1.0 now middle))
(define (radius-of s) (sqrt (dot (shard-point s) (shard-point s))))
(define (step-for pool seconds)
  (let loop ((i 0) (pool pool))
    (if (>= i (* 60 seconds)) pool (loop (+ i 1) (step-shards pool 0.0 (/ 1.0 60.0))))))

(check-equal "spawns as many as asked" 5 (length (throw '() 5 ground 0.0)))
(check-equal "shards are capped" max-shards (length (throw (throw '() 60 ground 0.0) 60 ground 0.0)))
(check-near "the newest shards survive the cap" 3.0
            (shard-born (car (throw (throw '() 64 ground 0.0) 1 ground 3.0))))
(let ((shard (throw '() 1 ground 0.0)))
  (check-true "shards fly up" (> (radius-of (car (step-for shard 0.3))) (+ ground 1.5)))
  (check-true "and fall back to the ground" (< (abs (- (radius-of (car (step-for shard 4.0))) ground)) 1e-6))
  (check-equal "shards expire" '() (step-shards shard (+ shard-seconds 0.01) 0.01))
  (check-near "shards start solid" 1.0 (shard-fade (car shard) 0.0))
  (check-near "and end invisible" 0.0 (shard-fade (car shard) shard-seconds)))
(check-true "weightless shards keep going"
            (> (radius-of (car (step-for (throw '() 1 #f 0.0) 4.0))) (+ ground 25.0)))
(check-near "shards can be shifted" (+ ground 3.0)
            (radius-of (car (shift-shards (throw '() 1 #f 0.0) #(0.0 2.0 0.0)))))

(define (decal kind now) (make-decal kind up 10.0 (lambda (dir) (+ ground 2.0)) now middle))
(let ((d (decal 'fire 0.0)))
  (check-true "decals lie on the ground"
              (let ((p (vector-ref (decal-ring d) 3))) (< (abs (- (sqrt (dot p p)) (+ ground 2.0))) 1e-6)))
  (check-true "decals last 10 to 14 seconds" (<= 10.0 (decal-life d) 14.0))
  (check-equal "decals stay while alive" 1 (length (live-decals (list d) 9.9)))
  (check-equal "decals expire" '() (live-decals (list d) 14.1))
  (check-near "decals start opaque" 1.0 (decal-fade d 0.0))
  (check-true "decals fade steadily" (> (decal-fade d 3.0) (decal-fade d 6.0) (decal-fade d 9.0) 0.0)))
(let loop ((i 0) (pool '()))
  (if (< i 100) (loop (+ i 1) (add-decal pool (decal 'acid (inexact i))))
      (begin
        (check-equal "decals are capped" max-decals (length pool))
        (check-near "the newest decal survives" 99.0 (decal-born (car pool))))))
(check-false "elements look different" (equal? (decal-color 'fire) (decal-color 'frost)))
(check-near "full comfort scale keeps everything" 1.0 (gentle 1.0))
(check-true "reduced motion is gentler" (< 0.0 (gentle 0.0) 0.5))

(check-done)
