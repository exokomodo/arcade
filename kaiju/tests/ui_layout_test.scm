;; The pure helpers main.scm leans on: number formatting, overlay layout, and the kaiju's body parts.
(import (scheme base) (scheme inexact) (check) (kaiju math_util) (kaiju ui_layout) (kaiju pose)
        (kaiju sphere) (kaiju build))

(check-near "clamp low" 1.0 (clamp 0.0 1.0 2.0))
(check-near "clamp high" 2.0 (clamp 3.0 1.0 2.0))
(check-near "ease stays put with no time" 5.0 (ease 5.0 9.0 3.0 0.0))
(check-true "ease heads for the target" (< 5.0 (ease 5.0 9.0 3.0 0.1) 9.0))
(check-equal "whole" "13" (whole 12.6))
(check-equal "with-commas below a thousand" "999" (with-commas 999.0))
(check-equal "with-commas" "2,500" (with-commas 2500.0))
(check-equal "tint saturates" 255 (tint '#(200 10 10) 0 2.0))

(check-equal "ed-fmt-2 pads" "1.05x" (ed-fmt-2 1.05))
(check-equal "fmt-pct" "70%" (fmt-pct 0.7))
(check-equal "millions" "267,000,000" (with-commas 267e6))
(for-each (lambda (text meters) (check-equal "length" text (meters-text meters)))
          '("1.8 m" "8 m" "10 m" "63 m" "1,250 m" "10 km" "12.5 km" "12,742 km" "267,000 km")
          '(1.8 8.0 9.99 62.6 1250.0 10000.0 12500.0 12742000.0 267e6))

(define (left r) (vector-ref r 0))
(define (top r) (vector-ref r 1))
(define (right r) (+ (vector-ref r 0) (vector-ref r 2)))
(define (bottom r) (+ (vector-ref r 1) (vector-ref r 3)))
(define (inside? r w h) (and (>= (left r) 0.0) (>= (top r) 0.0) (<= (right r) w) (<= (bottom r) h)))
(check-true "in-rect? counts edges" (in-rect? 10.0 20.0 10.0 20.0 5.0 5.0))
(check-false "in-rect? outside" (in-rect? 16.0 20.0 10.0 20.0 5.0 5.0))

;; Every control stays on screen, at the default window size and a small one.
(for-each
 (lambda (w h)
   (let ((ed (ed-layout w h)) (sm (starmap-layout w h)) (mo (molt-layout w h)))
     (for-each (lambda (r) (check-true "on screen" (inside? r w h)))
               (append (map (lambda (i) (ed-tab-rect ed i)) '(0 3)) (map (lambda (i) (ed-util-rect ed i)) '(0 3))
                       (map (lambda (i) (ed-preview-rect ed i)) '(0 4)) (map (lambda (i) (ed-slider-rect ed i)) '(0 3))
                       (map (lambda (i) (ed-preset-rect ed i)) '(0 3))
                       (list (ed-reset-shape-rect ed) (ed-part-rect ed 5 3) (ed-swatch-rect ed 2 7 8)
                             (ed-import-rect ed) (ed-save-rival-rect ed))
                       (map (lambda (s) (starmap-body-rect sm 0.0 s)) '(0 1 2 3 4 5))
                       (map (lambda (s) (starmap-list-rect sm s)) '(0 5))
                       (map (lambda (s) (molt-stage-rect mo s)) '(2 9)) (map (lambda (i) (molt-card-rect mo i)) '(0 2))
                       (list (molt-respec-rect mo) (molt-tab-rect mo) (move-rect mo 0 25) (move-rect mo 24 25))
                       (map (lambda (row) (comfort-row-rect w h row)) '(0 12))))))
 '(1280.0 960.0) '(720.0 540.0))

;; The build decides which body parts there are.
(define frame (make-frame '#(0.0 1.0 0.0) '#(0.0 0.0 1.0)))
(define (parts build)
  (kaiju-parts (make-pose frame (planet-radius) 10.0 0.0 0.0 #f 0.0 0.0 0.0 0.0 0.0 (build-skin build) build 0.0) 0.0))
(define plain (parts default-build))
(check-true "has parts" (> (length plain) 20))
(check-true "all of them near its feet"
            (let ((feet (scale (frame-up frame) (planet-radius))))
              (let loop ((ps plain))
                (or (null? ps)
                    (let ((d (add (vector-ref (car ps) 0) (scale feet -1.0)))) (and (< (dot d d) 400.0) (loop (cdr ps))))))))
(check-true "wings add parts"
            (> (length (parts (build-with-part default-build 'back 'wings))) (- (length plain) 4)))
(check-true "a second pair of arms adds parts"
            (> (length (parts (build-with-part default-build 'claws 'four-arms))) (length plain)))

(check-done)
