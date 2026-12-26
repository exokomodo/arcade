;; Familiar things to measure the kaiju against, for the HUD's one-liner and the pause menu's chart.
(define-library (kaiju sizes)
  (export compare-size size-marks mark-height mark-label chart-top bar-fraction off-chart?)
  (import (scheme base))
  (begin
    ;; Height in meters, chart label, and how the HUD puts it.
    (define things
      '((15.0 "HOUSE" "a two-story house") (35.0 "STEEPLE" "a church steeple")
        (75.0 "JUMBO JET" "a jumbo jet, stood on end") (160.0 "CATHEDRAL" "a cathedral")
        (340.0 "SKYSCRAPER" "a skyscraper") (900.0 "TALLEST TOWER" "the tallest tower ever built")
        (1900.0 "MOUNTAIN" "a mountain")))
    (define (mark-height m) (list-ref m 0))
    (define (mark-label m) (list-ref m 1))

    (define (compare-size h)
      (let loop ((ts things))
        (cond ((null? ts) "taller than any mountain")
              ((< h (mark-height (car ts))) (string-append "about as tall as " (list-ref (car ts) 2)))
              (else (loop (cdr ts))))))

    ;; Everything on the chart, left to right.
    (define (size-marks planet-label planet-radius)
      (append '((8.0 "HATCHLING")) things (list (list planet-radius planet-label))))

    ;; Bars are true to scale, so no one zoom suits both a house and a planet. The chart's top is the
    ;; second mark taller than the kaiju, or as near as there is, and whatever is taller runs off it.
    (define (chart-top h marks)
      (define (next-above x)
        (let loop ((ms marks) (best #f))
          (if (null? ms)
              best
              (let ((m (mark-height (car ms))))
                (loop (cdr ms) (if (and (> m x) (or (not best) (< m best))) m best))))))
      (let ((next (next-above h)))
        (if next (or (next-above next) next) h)))
    (define (bar-fraction h top) (min 1.0 (/ h top)))
    (define (off-chart? h top) (> h top))))
