;; Swims the real cartridge from Home to every world and back.
(import (scheme base) (scheme load) (check) (kaiju sphere) (kaiju space) (kaiju encounter))
(load "kaiju/tests/driver.scm")

(define (cross! to least)
  (define from here)
  (define (note text) (string-append (planet from 0) " to " (planet to 0) " " text))
  (set! next-rival (+ now 1e6)) (set! rival #f) (set! health 100.0) (set! meal 0.0)
  (leave-planet! 0.0)
  (quiet-space!)
  (check-true (note "can be picked") (select-destination! to))
  (let ((took (swim-to! to 400.0)))
    (check-true (note "takes as long as it should") (and took (> took least)))
    (let loop ((i 0)) (when (and airborne? (< i 200)) (km-update 0.1) (loop (+ i 1))))
    (check-true (note "lands") (and (not airborne?) (= here to)))
    (km-draw)))
(for-each
 (lambda (i)
   (come-to-rest!)
   (set-foot-on! 0)
   (grow-to! (max (height-to-leave) (arrive-height (planet i 3)))) ; the first time it can go
   (cross! i 90.0)
   (grow-to! (max height (height-to-leave))) ; and once it can get back off, which is quicker
   (cross! 0 1.0))
 '(1 2 3 4 5))
(check-done)
