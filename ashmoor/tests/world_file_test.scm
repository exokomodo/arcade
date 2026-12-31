;; The outdoor world file: its text copy, the messages for a bad one, and saves that follow its entity IDs.
(import (scheme base) (scheme file) (scheme inexact) (scheme process-context) (scheme write) (check)
        (only (komodo world) world-load world-save world->string world-put-entity!
              world-remove-entity! world-add-entity! entity-with entity-with-prop
              entity-id entity-x entity-y entity-prop)
        (ashmoor world) (ashmoor moor) (ashmoor place) (ashmoor character) (ashmoor creature) (ashmoor people) (ashmoor items)
        (ashmoor save) (ashmoor game))

(define tmp (or (get-environment-variable "TEST_TMPDIR") "/tmp"))
(define bad-file (string-append tmp "/bad-moor.dron"))
(define save-file (string-append tmp "/moor-save.scm"))
(define moor-text (string-append maps-dir "/moor.dron"))

(define (keep ok? xs)
  (cond ((null? xs) '()) ((ok? (car xs)) (cons (car xs) (keep ok? (cdr xs)))) (else (keep ok? (cdr xs)))))
(define (contains? s part)
  (let ((n (string-length part)))
    (let loop ((i 0))
      (and (<= (+ i n) (string-length s))
           (or (string=? (substring s i (+ i n)) part) (loop (+ i 1)))))))

;; ---- 1. The text copy in git says what the binary does ----
(check-true "moor.dron and moor.dronb differ. The README says how to make one from the other."
            (string=? (world->string (world-load moor-text)) (world->string (world-load moor-file))))

;; ---- 2. The town is as it was ----
(define town (make-town))
(check-equal "size" '(256 256) (list (world-w town) (world-h town)))
(check-equal "start" (list 111.5 113.5 (* -2 (atan 1)))
             (list (world-spawn-x town) (world-spawn-y town) (world-spawn-angle town)))
(check-equal "people" '((ilsa 109.5) (orlo 109.5) (mirella 116.5) (barnaby 114.5) (bosk 121.5) (dolm 102.5) (tansy 102.5) (yarrick 117.5)
                       (pell 113.5) (cinna 107.5))
             (map (lambda (e) (list (entity-prop e 'id) (entity-x e))) (moor-entities 'person)))
(let ((e (car (place-entrances (find-place 'vel-aruun)))))
  (check-equal "the barrow's door" '((cinderfell . 0) 111 115)
               (list (entrance-location e) (entrance-door-x e) (entrance-door-y e)))
  (check-equal "the way out" (list 111.5 114.5 (* -2 (atan 1)))
               (list (entrance-x e) (entrance-y e) (entrance-angle e))))

;; ---- 3. A bad file names itself, the fix, and what is wrong ----
(define (message path)
  (guard (e ((error-object? e) (error-object-message e))) (load-moor path) "loaded"))
(define (check-refused label path reason)
  (let ((m (message path)))
    (check-true (list label "names the file" m) (contains? m path))
    (check-true (list label "gives the fix" m) (contains? m "git checkout -- ashmoor/maps/moor.dronb"))
    (check-true (list label "says why" m) (contains? m reason))
    ;; The engine keeps 255 characters of an error, and the reason comes last.
    (check-true (list label "is short" m) (< (string-length m) (+ 160 (* 2 (string-length path)))))))
(define (write-text! text) (call-with-output-file bad-file (lambda (port) (write-string text port))))
(define (check-change label change! reason)
  (let ((w (world-load moor-text)))
    (change! w)
    (world-save w bad-file)
    (check-refused label bad-file reason)))
(define (first-of kind) (car (moor-entities kind)))

(check-refused "missing" (string-append tmp "/no-such-moor.dronb") "missing")
(write-text! "^World { :width")
(check-refused "cut short" bad-file "")
(write-text! "7")
(check-refused "another kind of file" bad-file "not a ^World")
(write-text! "^World { :width 1 :height 1 :layers { :ground (\".\") } }")
(check-refused "no tiles" bad-file "tiles")
(write-text! "^World { :width 2 :height 1 :layers { :tiles (\".?\") } }")
(check-refused "unknown tile" bad-file "tile at 1, 0")
(check-change "unknown kind" (lambda (w) (world-add-entity! w 'dragon 5.5 5.5 0.0 0.0 '())) "dragon")
(check-change "no such person"
              (lambda (w) (world-put-entity! w (entity-with-prop (first-of 'person) 'id 'nobody))) "no valid id")
(check-change "missing property"
              (lambda (w) (world-put-entity! w (entity-with (first-of 'dungeon-entrance) 'props '()))) "to")
(check-change "unknown property"
              (lambda (w) (world-put-entity! w (entity-with-prop (first-of 'person) 'hat 'tall))) "hat")
(check-change "off the map"
              (lambda (w) (world-put-entity! w (entity-with (first-of 'person) 'x 99999.5))) "off the map")
(check-change "a person missing"
              (lambda (w) (world-remove-entity! w (entity-id (first-of 'person)))) "person who is ilsa")
(check-change "no start" (lambda (w) (world-remove-entity! w (entity-id (first-of 'spawn)))) "one spawn")
(check-change "two starts" (lambda (w) (world-add-entity! w 'spawn 5.5 5.5 0.0 0.0 '((name . "Elsewhere")))) "one spawn")
(check-true "the real one loads" (load-moor moor-file))

;; ---- 4. A save knows a thing by its ID, so it survives being moved in the editor ----
(define (thing-id it) (cdr (assq 'id (item-thing it))))
;; In town, where every older save was made.
(define (loose g)
  (keep (lambda (it) (and (pair? (item-thing it)) (settlement-at (item-x it) (item-y it)))) (game-items g)))
(define (named g id) (keep (lambda (it) (eq? (thing-id it) id)) (loose g)))
(define (new-run) (let ((g (make-game))) (start-run! g 42 (car classes)) g))
(define (entity-for thing) (car (keep (lambda (e) (eq? (entity-prop e 'id) thing)) (moor-entities 'clutter))))
(define hammer (entity-for 'hammer))
(define plate (entity-for 'plate))

(define old-save ; as version 3 was first written, with every loose thing and no `taken`
  (let ((sexp (save->sexp (game->save-data (new-run)))))
    (map (lambda (f)
           (if (and (pair? f) (eq? (car f) 'crypts))
               (list 'crypts
                     (map (lambda (level)
                            (cons (car level)
                                  (map (lambda (d)
                                         (if (and (eq? (car d) 'items) (equal? (car level) '(cinderfell . 0)))
                                             (list 'items (list 'misc 103.5 112.5 1 0 (find-clutter 'cup)))
                                             d))
                                       (keep (lambda (d) (not (eq? (car d) 'taken))) (cdr level)))))
                          (cadr f)))
               f))
         sexp)))

(let ((g (new-run)) (g2 (make-game)) (all (length (loose (new-run)))))
  ;; Take the hammer and drop it elsewhere; leave the plate alone.
  (let ((it (car (named g 'hammer))))
    (game-teleport! g (+ (item-x it) 0.3) (item-y it) (* 4 (atan 1)))
    (check-equal "aimed at" "E: Steal Iron Hammer" (game-prompt g))
    (game-key! g 'e))
  (game-teleport! g 118.5 113.5 0)
  (game-drop-item! g (find-clutter 'hammer))
  (let ((dropped (item-x (car (named g 'hammer)))))
    (check-true "saves" (game-save! g save-file))
    ;; Then edit the world.
    (world-put-entity! moor (entity-with hammer 'x 105.5 'y 113.5))
    (world-put-entity! moor (entity-with plate 'x 106.5 'y 113.5))
    (world-put-entity! moor (entity-with (first-of 'person) 'x 107.5))
    (check-true "loads" (game-load! g2 save-file))
    (check-equal "a thing left alone is where the world has it now" '(106.5) (map item-x (named g2 'plate)))
    (check-equal "one that was taken is only where it was dropped" (list dropped) (map item-x (named g2 'hammer)))
    (check-equal "nothing lost or doubled" all (length (loose g2)))
    (check-equal "people move too" 107.5 (creature-x (person-body (game-person g2 'ilsa)))))
  (world-add-entity! moor 'clutter 105.5 105.5 0.0 0.0 '((id . tongs)))
  (check-true "loads after an addition" (game-load! g2 save-file))
  (check-equal "a new thing appears" (+ all 1) (length (loose g2)))
  (world-remove-entity! moor (entity-id plate))
  (check-true "loads after a removal" (game-load! g2 save-file))
  (check-equal "a removed thing is gone" '() (named g2 'plate)))

(check-true "an older save is still valid" (sexp->save old-save))
(call-with-output-file save-file (lambda (port) (write old-save port)))
(let ((g (make-game)) (g2 (make-game)))
  (check-true "an older save loads" (game-load! g save-file))
  (check-equal "with only what it lists" '(cup) (map thing-id (loose g)))
  (check-equal "and all that has since been put on the moor"
               (length (keep (lambda (e) (not (settlement-at (entity-x e) (entity-y e)))) (moor-entities 'clutter 'plant)))
               (length (keep (lambda (it) (not (settlement-at (item-x it) (item-y it)))) (game-items g))))
  (check-equal "and everyone in town" (length (keep (lambda (id) (equal? '(cinderfell . 0) (car (person-home id)))) (people-ids))) (length (game-people g)))
  (check-true "saves again" (game-save! g save-file))
  (check-true "loads again" (game-load! g2 save-file))
  (check-equal "still only that" '(cup) (map thing-id (loose g2))))

(for-each (lambda (f) (when (file-exists? f) (delete-file f))) (list bad-file save-file))
(check-done)
