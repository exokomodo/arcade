;; Begins at every stage in the real cartridge and plays each for a few seconds, so that no start can
;; break without anyone noticing.
(import (scheme base) (scheme inexact) (scheme load) (check)
        (kaiju sphere) (kaiju attack) (kaiju build) (kaiju progression) (kaiju campaign) (kaiju comfort) (kaiju space) (kaiju save) (kaiju starts))
(load "kaiju/tests/driver.scm")

;; -- The rules ---------------------------------------------------------------------------------------
(check-equal "the stages that have a world" '(street rooftops skyline giant pelagia ember frost sleeper space) start-ids)
(check-equal "and which one" '(0 0 0 0 4 1 2 5 5) (map (lambda (id) (save-data-planet (start-save id 1 (make-comfort)))) start-ids))
(for-each
 (lambda (id)
   (let* ((name (symbol->string id)) (data (start-save id 42 (make-comfort))) (h (save-data-height data)) (stage (stage-of h)))
     (check-equal (string-append name " is that stage") id (save-data-stage data))
     (check-equal (string-append name " keeps the seed") 42 (save-data-seed data))
     (check-true (string-append name " can be saved") (save-data? (sexp->save (save->sexp data))))
     (check-true (string-append name " can have its body") (build-valid? (save-data-build data) stage))
     (check-equal (string-append name " has a perk for each molt so far") (- stage 1)
                  (length (chosen-perks (save-data-progression data))))))
 start-ids)
(let ((uses (lambda (id) (skill-uses (save-data-progression (start-save id 1 (make-comfort))) 'claws))))
  (check-equal "a hatchling knows nothing" 0 (uses 'street))
  (check-true "and bigger ones are better at it" (< 0 (uses 'rooftops) (uses 'skyline) (uses 'giant) (uses 'space))))

;; -- In the game -------------------------------------------------------------------------------------
(check-equal "(starts) lists them" start-ids (starts))
(check-true "and so does (help)" (has? (km/console-help) "(starts)"))
(check-true "an unknown start names the others" (has? (complaint (lambda () (start! 'moon))) "skyline"))
(check-false "and changes nothing" dev-marked?)
(define seed world-seed-base)

(define (play-start! id)
  (define name (symbol->string id))
  (start! id)
  (check-equal (string-append name " begins there") id (campaign-stage height))
  (check-equal (string-append name " is all one size") (list height height) (list body-h camera-h))
  (check-equal (string-append name " is healthy, in the same system") (list 100.0 seed) (list health world-seed-base))
  (check-equal (string-append name " is in space, or not") (eq? id 'space) (and flight #t))
  (check-true (string-append name " is a marked run") dev-marked?)
  (check-equal (string-append name " has nothing left over") '(() () #f 0.0) (list units shells rival alert))
  (km-draw)
  (let ((at (frame-up frame)) (h height) (y (and flight (flight-at flight))))
    (run! 3 '(119)) ; W
    (km-draw)
    (check-true (string-append name " moves")
                (if flight (> (length-of (minus (flight-at flight) y)) (* 2.0 height)) (> (meters-from at (frame-up frame)) (* 0.5 h)))))
  (run! 1 '(32 119)) ; Space
  (run! 1 '(101 119)) ; E
  (check-equal (string-append name " breathes, if it has learned to") (knows? 'breath) (< (gauge-level fire) 1.0))
  (start-move! 'right)
  (run! 2 '(119))
  (km-draw)
  (check-true (string-append name " is still going") (and (finite? height) (finite? feet) (not down-until)))
  (check-equal (string-append name " is still that stage") id (campaign-stage height)))
(for-each play-start! start-ids)

;; From anywhere, even in the middle of something.
(start! 'space)
(run! 1 '(119))
(start! 'street)
(check-equal "from space back to the street" '(#f 0 1.8) (list flight here height))
(start! 'giant)
(run! 0.5 '(32))
(start! 'skyline)
(check-false "in midair" airborne?)
(check-done)
