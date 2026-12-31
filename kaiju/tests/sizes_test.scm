;; Familiar sizes, from a man to past the Earth.
(import (scheme base) (check) (kaiju sizes))

;; The one-line comparison in the HUD names whatever is nearest.
(for-each (lambda (h text) (check-equal text (string-append "about as tall as " text) (compare-size h)))
          '(1.8 8.0 80.0 1700.0 9000.0 12.5e6 267e6 1e12)
          '("a man" "a two-story house" "a jumbo jet, stood on end" "a mountain" "Mount Everest" "the Earth is wide"
            "Earth's moon is far" "Earth's moon is far"))

;; The chart has eight sizes around the kaiju's, in order, then the planet underneath.
(define (heights h) (map mark-height (size-marks h "MOON" 4000.0)))
(check-equal "a hatchling's" '(1.8 3.3 5.5 8.0 18.0 35.0 75.0 160.0 4000.0) (heights 1.8))
(check-equal "in the middle" '(35.0 75.0 160.0 340.0 900.0 1900.0 8850.0 22000.0 4000.0) (heights 500.0))
(check-equal "planet label" "MOON" (mark-label (list-ref (size-marks 1.8 "MOON" 4000.0) 8)))

;; There is something not far above and below every size, so the comparison always means something.
(let loop ((h 1.8))
  (when (<= h 267e6)
    (let ((marks (size-marks h "HOME" 10000.0)))
      (check-equal "always as many" 9 (length marks))
      (let ((nearest (let near ((ms marks) (best 1e9))
                       (if (null? (cdr ms)) best
                           (let ((m (mark-height (car ms)))) (near (cdr ms) (min best (max (/ h m) (/ m h)))))))))
        (check-true "something of about its size" (< nearest 2.3)))
      (check-true "the kaiju fits the chart" (<= h (chart-top h marks))))
    (loop (* 1.3 h))))

;; It zooms out as the kaiju grows, keeping the next two bigger things in full view.
(define (top h radius) (chart-top h (size-marks h "HOME" radius)))
(check-near "1.8 m reaches the giraffe" 5.5 (top 1.8 10000.0))
(check-near "80 m reaches the skyscraper" 340.0 (top 80.0 10000.0))
(check-near "500 m on a small moon reaches its radius" 1000.0 (top 500.0 1000.0))
(check-near "267,000 km reaches past Earth's moon" 384400000.0 (top 267e6 10000.0))
(check-near "past everything, the kaiju is the top" 1e9 (top 1e9 10000.0))

;; Bars are true to scale until they run off the top.
(check-near "to scale" 0.25 (bar-fraction 10.0 40.0))
(check-near "cut off at the top" 1.0 (bar-fraction 90.0 40.0))
(check-false "a full bar isn't cut off" (off-chart? 40.0 40.0))
(check-true "a taller one is" (off-chart? 41.0 40.0))

(check-done)
