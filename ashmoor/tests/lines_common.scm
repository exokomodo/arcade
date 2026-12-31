;; What lines_test and lines_ask_test share: people of every kind, added to the world.
;; ---- A crowd: every species in every guild at every rank, and one who lives underground ----
(define crowd
  (let ((n 0))
    (define (settle! species guild rank home)
      (set! n (+ n 1))
      (let ((id (string->symbol (string-append "crowd-" (number->string n)))))
        (add-person! `(,id (name . ,(string-append "Neighbor " (number->string n))) (species . ,species)
                           (guild . ,guild) (rank . ,rank) (home ,home ,@(if (eq? (car home) 'cinderfell) '(105.5 113.5) '(5.5 13.5)) 0.0) (services) (lessons)
                           (level . 1) (disposition . 50) (response . flee) (carries)))
        id))
    (append
      (let loop ((rs races) (acc '()))
        (if (null? rs)
            acc
            (loop (cdr rs)
                  (append acc
                          (list (settle! (race-id (car rs)) #f 0 '(cinderfell . 0)))
                          (apply append
                                 (map (lambda (fid)
                                        (map (lambda (rank) (settle! (race-id (car rs)) fid rank '(cinderfell . 0)))
                                             '(1 2 3 4 5)))
                                      faction-ids))))))
      (list (settle! 'ashlander #f 0 '(vel-aruun . 1))))))
(define loner (car crowd)) ; an ashlander in no guild
