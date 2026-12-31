;; The bake command: writes generated dungeon levels to map files for people to edit.
(define-library (ashmoor bake)
  (export run-bake command-args)
  (import (scheme base) (scheme file) (scheme process-context) (prefix (komodo world) km:)
          (ashmoor place) (ashmoor game_crypt) (ashmoor game_map))
  (begin
    (define (lines s)
      (let loop ((cs (reverse (string->list s))) (line '()) (acc '()))
        (cond ((null? cs) (if (null? line) acc (cons (list->string line) acc)))
              ((char=? (car cs) #\newline)
               (loop (cdr cs) '() (if (null? line) acc (cons (list->string line) acc))))
              (else (loop (cdr cs) (cons (car cs) line) acc)))))

    ;; What was typed after `--`, which the build rule passes one to a line.
    (define (command-args) (lines (or (get-environment-variable "KOMODO_ARGS") "")))

    (define (dungeons) (filter (lambda (p) (eq? (place-kind p) 'dungeon)) (places)))

    (define (usage)
      (apply string-append
             "Usage: bazel run //ashmoor:bake -- <dungeon> <seed> <depth> [--force]\n"
             "Writes one generated level to ashmoor/maps/<dungeon>-<depth>.dron.\n"
             "   or: bazel run //ashmoor:bake -- all\n"
             "Writes every level, as it is now, of the dungeons in the world file that have no map yet.\n"
             "--force replaces a map that is already there, with any edits made to it.\n"
             "Dungeons:\n"
             (map (lambda (p)
                    (string-append "  " (symbol->string (place-id p)) "  " (place-name p) ", depth 1 to "
                                   (number->string (place-depth-count p)) "\n"))
                  (dungeons))))

    (define (find-dungeon name)
      (let loop ((ps (dungeons)))
        (cond ((null? ps) #f)
              ((string=? (symbol->string (place-id (car ps))) name) (car ps))
              (else (loop (cdr ps))))))

    (define (whole-number s)
      (let ((n (string->number s))) (and (exact-integer? n) (>= n 0) n)))

    ;; Returns an exit code and what to tell the user.
    (define (run-bake args dir)
      (let ((force? (and (member "--force" args) #t))
            (args (filter (lambda (a) (not (string=? a "--force"))) args)))
        (cond ((or (member "-h" args) (member "--help" args)) (values 0 (usage)))
              ((equal? args '("all")) (write-missing dir))
              ((not (= (length args) 3)) (values 1 (usage)))
              (else
               (let ((dungeon (find-dungeon (car args)))
                     (seed (whole-number (cadr args)))
                     (depth (whole-number (list-ref args 2))))
                 (cond
                   ((not dungeon)
                    (values 1 (string-append "There is no dungeon called " (car args) ".\n" (usage))))
                   ((not seed)
                    (values 1 (string-append "The seed must be a whole number, such as 42, not " (cadr args) ".\n")))
                   ((not (and depth (<= 1 depth (place-depth-count dungeon))))
                    (values 1 (string-append "The depth of " (place-name dungeon) " goes from 1 to "
                                             (number->string (place-depth-count dungeon)) ", not "
                                             (list-ref args 2) ".\n")))
                   (else (write-map (cons (place-id dungeon) depth) seed dir force?))))))))

    ;; Every level that has a seed of its own and no map.
    (define (write-missing dir)
      (let loop ((ls (filter (lambda (l) (and (place-seed (find-place (car l))) (not (file-exists? (map-path dir l))))) (dungeon-levels))) (count 0))
        (if (null? ls)
            (values 0 (string-append "Wrote " (number->string count) " maps to " dir "\n"))
            (let-values (((code text) (write-map (car ls) (place-seed (find-place (caar ls))) dir #f)))
              (if (= code 0) (loop (cdr ls) (+ count 1)) (values code text))))))

    (define (write-map location seed dir force?)
      (let ((path (map-path dir location)))
        (if (and (file-exists? path) (not force?))
            (values 1 (string-append path " already exists and may have been edited by hand.\n"
                                     "Add --force to replace it.\n"))
            (let ((baked (level->world location (build-crypt-level seed location))))
              (guard (e ((error-object? e)
                         (values 1 (string-append "Could not write " path ": " (error-object-message e)
                                                  "\nCheck that its folder exists and can be written to.\n"))))
                (km:world-save baked path)
                (values 0 (string-append "Wrote " path "\n")))))))))
