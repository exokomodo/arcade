;; How the species see one another: attitudes, the guilds' terms, who lives in which quarter, and
;; the past they argue about. All of it comes from maps/species.dron, so it changes without code.
(define-library (ashmoor attitudes)
  (export plain load-attitudes species-attitude person-attitude refuses-at guild-asks history species-lines
          quarter-at quarter-name quarter-species)
  (import (scheme base) (scheme cxr) (scheme file) (ashmoor character) (ashmoor factions) (ashmoor moor)
          (ashmoor people) (ashmoor place) (only (komodo world) entity-prop entity-x entity-y) (summa dron))
  (begin
    (define fix "Restore it with `git checkout -- ashmoor/maps/species.dron`.")
    (define sections '(toward regions people refuses-at guilds quarters history lines))

    ;; Maps become alists by symbol, all the way down.
    (define (plain x)
      (cond ((dron-map? x)
             (map (lambda (e) (cons (dron-keyword-name (car e)) (plain (cdr e)))) (dron-map-entries x)))
            ((dron-tagged? x) (plain (dron-tagged-value x)))
            ((pair? x) (map plain x))
            (else x)))

    (define (field row key)
      (cdr (or (and (list? row) (assq key row)) (error "missing field" key))))

    ;; The file's sections, once they are known to make sense. Its lines are checked by
    ;; (ashmoor lines). The fix comes before the reason: the engine cuts a long message short.
    (define (load-attitudes path)
      (unless (file-exists? path)
        (error (string-append path " is missing. " fix)))
      (guard (e ((error-object? e)
                 (error (string-append path " is damaged. " fix " (" (error-object-message e)
                                       (let ((irritants (error-object-irritants e)))
                                         (if (and (pair? irritants) (symbol? (car irritants)))
                                             (string-append ": " (symbol->string (car irritants)))
                                             ""))
                                       ")"))))
        (let ((data (plain (dron-read-file path))))
          (for-each (lambda (e) (unless (memq (car e) sections) (error "unknown section" (car e)))) data)
          (for-each (lambda (key) (field data key)) sections)
          (check data)
          data)))

    (define species-ids (map race-id races))

    (define (check data)
      (define (section key) (field data key))
      (define (known kind id ok?) (unless ok? (error (string-append "unknown " kind) id)))
      (define (known-species id) (known "species" id (memq id species-ids)))
      ;; Numbers by species.
      (define (check-row row low high)
        (for-each (lambda (e)
                    (known-species (car e))
                    (unless (and (exact-integer? (cdr e)) (<= low (cdr e) high))
                      (error (string-append "not from " (number->string low) " to " (number->string high)) (car e))))
                  row))
      (define (check-whole row but)
        (for-each (lambda (id) (unless (eq? id but) (field row id))) species-ids))
      (define (check-table table)
        (for-each (lambda (e) (known-species (car e)) (check-row (cdr e) -50 50)) table))
      (check-table (section 'toward))
      (for-each (lambda (id) (check-whole (field (section 'toward) id) id)) species-ids)
      (for-each (lambda (e) (known "region" (car e) (region-name (car e))) (check-table (cdr e))) (section 'regions))
      (for-each (lambda (e) (known "person" (car e) (memq (car e) (people-ids))) (check-row (cdr e) -50 50))
                (section 'people))
      (unless (exact-integer? (section 'refuses-at)) (error "not a whole number" 'refuses-at))
      (for-each (lambda (e) (known "guild" (car e) (memq (car e) faction-ids)) (check-row (cdr e) 0 100))
                (section 'guilds))
      (for-each (lambda (fid) (check-whole (field (section 'guilds) fid) #f)) faction-ids)
      (for-each (lambda (q)
                  (known "settlement" (field q 'settlement) (find-place (field q 'settlement)))
                  (for-each known-species (field q 'species))
                  (let ((area (field q 'area)))
                    (unless (and (string? (field q 'name)) (list? area) (= (length area) 4))
                      (error "bad quarter in" (field q 'settlement)))
                    (for-each (lambda (n) (unless (real? n) (error "bad quarter in" (field q 'settlement)))) area)))
                (section 'quarters))
      (for-each (lambda (e)
                  (unless (and (symbol? (field e 'id)) (string? (field e 'title))) (error "bad event in" 'history)))
                (section 'history)))

    (define data (load-attitudes (string-append maps-dir "/species.dron")))

    (define (look-up table . keys)
      (cond ((not table) #f)
            ((null? keys) table)
            (else (let ((e (assq (car keys) table))) (and e (apply look-up (cdr e) (cdr keys)))))))

    ;; What one species thinks of another, in a region if one is given. Nobody minds their own.
    (define (species-attitude observer target . region)
      (or (and (pair? region) (look-up (field data 'regions) (car region) observer target))
          (look-up (field data 'toward) observer target)
          0))

    ;; What someone thinks of a species: their own view, or that of their people where they live.
    (define (person-attitude id target)
      (or (look-up (field data 'people) id target)
          (species-attitude (person-species id) target
                            (place-region (find-place (car (car (person-home id))))))))

    (define refuses-at (field data 'refuses-at))

    ;; The disposition a guild's member needs before they swear in this species.
    (define (guild-asks fid species) (field (field (field data 'guilds) fid) species))

    ;; Past events, as (id . title).
    (define history
      (map (lambda (e) (cons (field e 'id) (field e 'title))) (field data 'history)))

    ;; Rows for add-line!.
    (define species-lines
      (map (lambda (row)
             (let ((say (field row 'say)))
               (cons (field row 'topic) (cons (field row 'when) (if (list? say) say (list say))))))
           (field data 'lines)))

    ;; The part of a settlement that a spot is in, or #f. The settlement of that name in the world file has the
    ;; middle that quarters are measured from.
    (define (quarter-at place x y)
      (let ((middle (let loop ((es (moor-entities 'settlement)))
                      (cond ((null? es) #f)
                            ((string=? (entity-prop (car es) 'name) (place-name (find-place place))) (car es))
                            (else (loop (cdr es)))))))
        (let loop ((qs (if middle (field data 'quarters) '())))
          (and (pair? qs)
               (let ((area (field (car qs) 'area)) (x (- x (entity-x middle))) (y (- y (entity-y middle))))
                 (if (and (eq? (field (car qs) 'settlement) place)
                          (<= (car area) x) (< x (caddr area))
                          (<= (cadr area) y) (< y (cadddr area)))
                     (car qs)
                     (loop (cdr qs))))))))
    (define (quarter-name q) (field q 'name))
    (define (quarter-species q) (field q 'species))))
