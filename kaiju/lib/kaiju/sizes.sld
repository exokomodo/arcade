;; Familiar things to measure the kaiju against, for the HUD's one-liner and the pause menu's chart.
(define-library (kaiju sizes)
  (export compare-size size-marks mark-height mark-label chart-top bar-fraction off-chart?)
  (import (scheme base))
  (begin
    ;; Height in meters, chart label, and how the HUD puts it. Shortest first, from the smallest
    ;; kaiju to past the largest.
    (define things
      '((1.8 "MAN" "a man") (3.3 "ELEPHANT" "an elephant") (5.5 "GIRAFFE" "a giraffe")
        (8.0 "HOUSE" "a two-story house") (18.0 "OAK TREE" "an old oak tree") (35.0 "STEEPLE" "a church steeple")
        (75.0 "JUMBO JET" "a jumbo jet, stood on end") (160.0 "CATHEDRAL" "a cathedral")
        (340.0 "SKYSCRAPER" "a skyscraper") (900.0 "TALLEST TOWER" "the tallest tower ever built")
        (1900.0 "MOUNTAIN" "a mountain") (8850.0 "EVEREST" "Mount Everest")
        (22000.0 "OLYMPUS MONS" "Olympus Mons, on Mars") (100000.0 "EDGE OF SPACE" "the edge of space")
        (400000.0 "SPACE STATION" "the space station's orbit") (940000.0 "CERES" "Ceres is wide")
        (3475000.0 "EARTH'S MOON" "Earth's moon is wide") (12742000.0 "EARTH" "the Earth is wide")
        (49240000.0 "NEPTUNE" "Neptune is wide") (139800000.0 "JUPITER" "Jupiter is wide")
        (384400000.0 "EARTH TO MOON" "Earth's moon is far")))
    (define (mark-height m) (list-ref m 0))
    (define (mark-label m) (list-ref m 1))

    ;; Names whichever is nearest in size.
    (define (compare-size h)
      (define (apart m) (max (/ h (mark-height m)) (/ (mark-height m) h)))
      (let loop ((ts (cdr things)) (best (car things)))
        (cond ((null? ts) (string-append "about as tall as " (list-ref best 2)))
              ((< (apart (car ts)) (apart best)) (loop (cdr ts) (car ts)))
              (else (loop (cdr ts) best)))))

    ;; What the chart shows for a kaiju `h` tall, left to right: the eight things around its size,
    ;; half of them no taller where there are that many, then the planet.
    (define shown 8)
    (define (size-marks h planet-label planet-radius)
      (let loop ((ts things))
        (if (or (<= (length ts) shown) (> (mark-height (list-ref ts (quotient shown 2))) h))
            (append (vector->list (list->vector ts) 0 (min shown (length ts))) (list (list planet-radius planet-label)))
            (loop (cdr ts)))))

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
