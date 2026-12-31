;; What the world editor needs to know about the dungeons and buildings behind the moor's doors:
;; how a door fits its wall, the maps being edited, baking, what is wrong with a map, and saving
;; them all with the moor. editor.scm draws it.
;;
;; A level has a map once it is baked, or in the table of (ashmoor place). Without one it is
;; generated; see generate-map in (ashmoor game_map).
(define-library (ashmoor map_editor)
  (export fit-door entity->place draft-places locations draft-map draft-level-map baked? bake! open-maps! draft-changes draft-version
          map-problems map-check level-title save-all! folder-of map-layers map-kinds)
  (import (scheme base) (scheme cxr) (scheme file) (scheme inexact) (ashmoor world) (ashmoor moor) (ashmoor place) (ashmoor moor_editor)
          (ashmoor game_map) (ashmoor items) (ashmoor weapons) (ashmoor alchemy) (ashmoor factions) (ashmoor dungeon_interact)
          (only (ashmoor creature) creature-kinds)
          (only (ashmoor game_crypt) level-world level-down-spot filter)
          (only (komodo world) world-load world-save world->string string->world world-revision world-width world-height world-layer
                world-cell world-entities entity-id entity-kind entity-x entity-y entity-prop entity-angle entity-with))
  (begin
    (define (append-map f xs) (apply append (map f xs)))
    (define (cell v) (exact (floor v)))
    (define (any? ok? xs) (and (pair? xs) (or (ok? (car xs)) (any? ok? (cdr xs)))))

    ;; ── Doors ──

    ;; A door goes into the wall at the point (x y), or into the nearest one beside open ground, on
    ;; the face nearest to the point. With no point it only turns, to the nearest of the four sides.
    (define (fit-door w e p)
      (define (open? x y) (let ((byte (world-cell w 'tiles x y))) (and byte (open-ground? byte))))
      (define (wall? x y) (let ((byte (world-cell w 'tiles x y))) (and byte (not (open-ground? byte)))))
      (define (side angle) (let ((n (exact (round (/ angle 90))))) (* 90.0 (modulo n 4))))
      (cond ((not (memq (entity-kind e) '(dungeon building house-door dungeon-entrance))) e)
            ((or (not p) (not (memq (entity-kind e) '(dungeon building)))) (entity-with e 'angle (side (entity-angle e))))
            (else
             (let* ((x (cell (car p))) (y (cell (cadr p))) (fx (- (car p) x)) (fy (- (cadr p) y)) (out? (open? x y)))
               (let loop ((sides (list (list 1 0 0.0 (- 1 fx)) (list 0 1 90.0 (- 1 fy)) (list -1 0 180.0 fx) (list 0 -1 270.0 fy)))
                          (best #f))
                 (cond ((pair? sides)
                        (let* ((s (car sides)) (bx (+ x (car s))) (by (+ y (cadr s))))
                          (loop (cdr sides)
                                (if (and ((if out? wall? open?) bx by) (or (not best) (< (cadddr s) (cadddr best)))) s best))))
                       ((not best) (entity-with e 'angle (side (entity-angle e))))
                       (out? (entity-with e 'x (+ x (car best) 0.5) 'y (+ y (cadr best) 0.5) 'angle (side (+ 180 (caddr best)))))
                       (else (entity-with e 'x (+ x 0.5) 'y (+ y 0.5) 'angle (caddr best)))))))))

    ;; ── Places of the world being edited ──

    ;; The place behind a door, or #f for anything else and for a door that is not filled in yet.
    (define (entity->place w e)
      (case (entity-kind e)
        ((dungeon building) (and (null? (entity-problems w e)) (entity-place e)))
        ((dungeon-entrance) (fixed-place (entity-prop e 'to)))
        ((house-door) (and (memq (entity-prop e 'id) (cdr (assq 'id (cdr (assq 'house-door entity-kinds)))))
                           (door-place (entity-prop e 'id))))
        (else #f)))

    (define (draft-places w)
      (append-map (lambda (e)
                    (let ((p (and (memq (entity-kind e) '(dungeon building)) (entity->place w e)))) (if p (list p) '())))
                  (vector->list (world-entities w))))

    (define (locations p)
      (let loop ((n (place-depth-count p)) (acc '())) (if (= n 0) acc (loop (- n 1) (cons (cons (place-id p) n) acc)))))

    ;; ── Maps ──

    ;; Those read or changed so far, as ((location map . tag) ...). The map is #f for one that is
    ;; gone, and the tag is #f for one that came from its file, or else a number of its own. An entry
    ;; is never changed, so undo can put it back, but its map is.
    (define maps '())
    (define tags 0)
    (define folder maps-dir) ; where the rest are
    (define home #f)         ; where they are saved, if that is another folder with the same files
    (define saved '())       ; ((path . version) ...), for those saved since they were read

    ;; Reads maps from one folder from now on, and forgets the changes. Returns the (undo . redo) of that.
    (define (open-maps! from to)
      (let ((old (list maps folder home saved)) (new (list '() from to '())))
        (define (use! s) (set! maps (car s)) (set! folder (cadr s)) (set! home (caddr s)) (set! saved (cadddr s)))
        (use! new)
        (cons (lambda () (set! new (list maps folder home saved)) (use! old))
              (lambda () (set! old (list maps folder home saved)) (use! new)))))

    ;; The map of a level, or #f if it has none.
    (define (draft-map location)
      (let ((known (assoc location maps)))
        (if known
            (cadr known)
            (let* ((path (map-path folder location))
                   (path (if (and (not (file-exists? path)) (fixed-place (car location))) (map-path maps-dir location) path)))
              (and (file-exists? path)
                   (let ((m (world-load path)))
                     (set! maps (cons (cons location (cons m #f)) maps))
                     m))))))

    ;; What a level looks like with or without one.
    (define (draft-level-map p location) (or (draft-map location) (generate-map p location)))

    (define (baked? p) (any? (lambda (l) (and (draft-map l) #t)) (locations p)))

    ;; #f for a map that is as it was in its file.
    (define (draft-version location)
      (let ((known (assoc location maps)))
        (and known
             (let ((revision (if (cadr known) (world-revision (cadr known)) 0)))
               (and (or (cddr known) (> revision 0)) (cons (cddr known) revision))))))

    ;; Gives every level the map that its seed or plan makes. Returns the (undo . redo) of that.
    (define (bake! p)
      (define (entry location m) (set! tags (+ tags 1)) (cons location (cons m tags)))
      (define (put! entries)
        (set! maps (append entries (filter (lambda (e) (not (assoc (car e) entries))) maps))))
      (let* ((new (map (lambda (l) (entry l (generate-map p l))) (locations p)))
             (old (map (lambda (l) (if (draft-map l) (assoc l maps) (entry l #f))) (locations p))))
        (put! new)
        (cons (lambda () (put! old)) (lambda () (put! new)))))

    ;; What the game needs to play what is here: its folder and its changed maps, for use-maps!. The
    ;; maps are copies, so that later edits do not show there.
    (define given '())
    (define (draft-changes)
      (set! given
        (map (lambda (e)
               (let ((version (draft-version (car e))) (before (assoc (car e) given)))
                 (if (and before (equal? (cddr before) version))
                     before
                     (cons (car e) (cons (and (cadr e) (string->world (world->string (cadr e)))) version)))))
             (filter (lambda (e) (draft-version (car e))) maps)))
      (list folder given))

    ;; ── Check ──

    ;; What would stop the game from using a level's map, or #f. The place is given, since the game
    ;; does not know of changes to it yet.
    (define (map-problem p location m)
      (guard (e ((error-object? e)
                 (apply string-append (error-object-message e)
                        (map (lambda (x)
                               (cond ((symbol? x) (string-append " " (symbol->string x)))
                                     ((number? x) (string-append " " (number->string x)))
                                     ((string? x) (string-append " " x))
                                     (else "")))
                             (error-object-irritants e)))))
        (let* ((level (world->level location m p)) (w (level-world level))
               (ds (level-down-spot level)) (last? (= (cdr location) (place-depth-count p))))
          (cond ((solid? w (world-spawn-x w) (world-spawn-y w)) "the spawn is inside a wall")
                ((eq? (place-kind p) 'interior)
                 (let loop ((ends (append-map (lambda (d) (list (passage-outer d) (passage-inner d))) (place-passages p))))
                   (cond ((null? ends) #f)
                         ((or (not (equal? (entrance-location (car ends)) location)) (end-fits? w (car ends))) (loop (cdr ends)))
                         (else (string-append "it needs its door or stairs at " (number->string (entrance-door-x (car ends))) ", "
                                              (number->string (entrance-door-y (car ends))) ", and room before them")))))
                ((not (memv tile:stairs (bytes->list (world-tiles w)))) "it has no stairs up")
                ((and last? ds) "it has stairs down, but is the last level")
                ((not (or last? ds)) "it needs stairs down to the next level")
                ((and ds (solid? w (list-ref ds 2) (list-ref ds 3))) "its stairs down face a wall")
                (else #f)))))

    (define (end-fits? w e)
      (and (memv (tile-at w (entrance-door-x e) (entrance-door-y e)) (list tile:house-door tile:stairs tile:stairs-down))
           (not (solid? w (entrance-x e) (entrance-y e)))))

    (define (bytes->list b)
      (let loop ((i (- (bytevector-length b) 1)) (acc '())) (if (< i 0) acc (loop (- i 1) (cons (bytevector-u8-ref b i) acc)))))

    (define (level-title p location)
      (string-append (place-name p) (if (= (place-depth-count p) 1) "" (string-append ", level " (number->string (cdr location))))))

    ;; What would stop the game from using the maps with a world, as (text x y . entity ID or #f),
    ;; at the door to each.
    (define (map-problems w)
      (define (problems p locations)
        (append-map (lambda (l)
                      (let* ((m (draft-map l)) (text (and m (map-problem p l m))) (e (place-door p)))
                        (if text
                            (list (cons (string-append (level-title p l) ": " text)
                                        (if e (cons (entity-x e) (cons (entity-y e) (entity-id e))) '(0.5 0.5 . #f))))
                            '())))
                    locations))
      (append (append-map (lambda (p) (problems p (locations p))) (draft-places w))
              ;; Those in the table are as they were, unless they were changed here.
              (append-map (lambda (e)
                            (let ((p (fixed-place (car (car e))))) (if (and p (draft-version (car e))) (problems p (list (car e))) '())))
                          maps)))

    ;; Everything wrong with one map, in the same form.
    (define (map-check p location m)
      (let ((problem (map-problem p location m)))
        (append (if problem (list (cons problem '(0.5 0.5 . #f))) '())
                (append-map (lambda (q)
                              (let ((name (faction-quest-anchor q)))
                                (if (or (not (equal? (faction-quest-location q) location))
                                        (any? (lambda (e) (and (eq? (entity-kind e) 'anchor) (eq? (entity-prop e 'name) name)))
                                              (vector->list (world-entities m))))
                                    '()
                                    (list (cons (string-append (faction-quest-title q) " needs the anchor " (symbol->string name))
                                                '(0.5 0.5 . #f))))))
                            faction-quests)
                (placement-problems m))))

    ;; ── Saving ──

    (define (folder-of path)
      (let loop ((i (- (string-length path) 1)))
        (cond ((< i 0) ".") ((char=? (string-ref path i) #\/) (substring path 0 i)) (else (loop (- i 1))))))

    ;; Saves the moor to its file and the maps beside it, and deletes the maps of what is no longer there.
    (define (save-all! w path)
      (let ((problems (map-problems w)) (to (folder-of path))
            (before (if (file-exists? path) (guard (e (#t '())) (draft-places (world-load path))) '())))
        (when (pair? problems)
          (error (string-append "Not saved, because the game could not load it: " (car (car problems)) ".")))
        (save-moor! w path)
        (let* ((now (draft-places w)) (kept (append-map locations now)))
          (define (put! location)
            (let* ((m (draft-map location)) (version (draft-version location)) (file (map-path to location)) (known (assoc file saved)))
              (unless (if known (equal? (cdr known) version) (and (not version) (equal? to home)))
                (if m (world-save m file) (drop! file))
                (set! saved (cons (cons file version) saved)))))
          (define (drop! file) (when (file-exists? file) (delete-file file)))
          (for-each put! kept)
          (for-each (lambda (e) (when (and (fixed-place (car (car e))) (draft-version (car e))) (put! (car e)))) maps)
          (for-each (lambda (p) (forget! p to kept)) (append before now)))))

    ;; Deletes the files of a place's levels that are not among those kept.
    (define most-levels (vector-ref (cdr (assq 'levels (cdr (assq 'dungeon entity-kinds)))) 1))
    (define (forget! p to kept)
      (do ((n 1 (+ n 1))) ((> n most-levels))
        (let* ((l (cons (place-id p) n)) (file (map-path to l)))
          (when (and (not (member l kept)) (file-exists? file))
            (draft-map l) ; read first, so that undo can bring it back
            (delete-file file)
            (set! saved (cons (cons file 'gone) saved))))))

    ;; ── What a map is made of ──

    ;; See make-editor in the engine's guide for the form of these.
    (define map-layers
      '((tiles tiles (#\. "Floor" 98 82 67) (#\# "Stone" 125 118 110) (#\m "Moss" 70 100 58) (#\^ "Cliff" 102 87 72) (#\h "House" 205 192 168)
               (#\~ "Water" 52 80 98) (#\, "Marsh" 68 82 48) (#\< "Stairs up" 240 220 90) (#\> "Stairs down" 230 140 40)
               (#\D "House door" 125 82 48) (#\+ "Locked door" 190 80 60) (#\? "Secret wall" 190 80 220))))

    (define (ids things) (map (lambda (t) (cdr (assq 'id t))) things))
    (define all-organs (map organ-part-id organ-parts))
    (define all-armor (map armor-id armor-catalog))

    ;; 0 of something, or none, is as good as leaving it out.
    (define loot
      `((level number 0 0 100) (gold number 0 0 1000) (potion number 0 0 9) (organ choice none ,@all-organs) (armor choice none ,@all-armor)
        (clutter choice none ,@(ids clutter-catalog))))

    (define map-kinds
      `((spawn "Way in" (90 230 120) (name text "Unnamed"))
        (stairs-down "Stairs down" (230 140 40))
        (anchor "Quest anchor" (120 190 240) (name choice boss-room shrine-1 shrine-2))
        ,@(map (lambda (k) (list (car k) (cadr k) '(230 70 60))) creature-kinds)
        (chest "Chest" (240 200 90) ,@loot)
        (barrel "Barrel" (150 110 70) ,@loot)
        (locked-door "Locked door" (190 80 60) (level number 20 1 100) ,@(cdr loot))
        (secret "Secret" (190 80 220) (hint text "Scratch marks circle a loose keystone."))
        ,@(map (lambda (k) (list k (symbol->string k) '(235 90 160) '(level number 20 1 100))) trap-kinds)
        (gold "Gold" (250 210 80) (amount number 10 1 1000))
        (potion "Potion" (230 90 90) (amount number 1 1 9))
        (weapon "Weapon" (200 200 210) (id choice ,@(map weapon-id (append plain-weapons shop-weapons guild-weapons relics))))
        (armor "Armor" (160 170 190) (id choice ,@all-armor))
        (organ "Organ" (200 90 130) (id choice ,@all-organs))
        (arrow "Arrows" (210 190 150) (id choice ,@(ids arrow-catalog)) (amount number 5 1 99))
        (clutter "Item" (200 200 210) (id choice ,@(ids clutter-catalog)))
        (key "House key" (240 220 90) (id choice ,@(ids house-keys)))
        (crypt-key "Crypt key" (240 220 90))
        (reliquary "Reliquary" (255 150 40))
        (table "Table" (160 120 80))
        (shelf "Shelf" (140 100 70))
        (bed "Bed" (180 140 140))
        (locker "Private chest" (210 170 90))))))
