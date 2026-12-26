(import (scheme base) (check) (kaiju sizes))

;; The one-line comparison in the HUD.
(check-equal "hatchling" "about as tall as a two-story house" (compare-size 8.0))
(check-equal "80 m" "about as tall as a cathedral" (compare-size 80.0))
(check-equal "past everything" "taller than any mountain" (compare-size 2500.0))

;; The chart has every size from the design, in order, then the planet underneath.
(define (heights radius) (map mark-height (size-marks "MOON" radius)))
(check-equal "marks, then the planet's radius"
             '(8.0 15.0 35.0 75.0 160.0 340.0 900.0 1900.0 1000.0) (heights 1000.0))
(check-equal "planet label" "MOON" (mark-label (list-ref (size-marks "MOON" 1000.0) 8)))

;; It zooms out as the kaiju grows, keeping the next two bigger things in full view.
(define (top h radius) (chart-top h (size-marks "HOME" radius)))
(check-near "8 m reaches the steeple" 35.0 (top 8.0 2000.0))
(check-near "80 m reaches the skyscraper" 340.0 (top 80.0 2000.0))
(check-near "500 m reaches the mountain" 1900.0 (top 500.0 2000.0))
(check-near "500 m on a small moon reaches its radius" 1000.0 (top 500.0 1000.0))
(check-near "2,500 m on a big planet reaches its radius" 6000.0 (top 2500.0 6000.0))
(check-near "past everything, the kaiju is the top" 2500.0 (top 2500.0 2000.0))

;; Bars are true to scale until they run off the top.
(check-near "to scale" 0.25 (bar-fraction 10.0 40.0))
(check-near "cut off at the top" 1.0 (bar-fraction 90.0 40.0))
(check-false "a full bar isn't cut off" (off-chart? 40.0 40.0))
(check-true "a taller one is" (off-chart? 41.0 40.0))

(check-done)
