;; The engine's world file and world editor can be imported, and round trip a map.
(import (scheme base) (scheme file) (scheme process-context) (prefix (komodo world) w:) (komodo editor) (check))

(define path (string-append (get-environment-variable "HOME") "/moor.dronb"))
(define moor (w:make-world "Moor" 8 4 '((:tiles . #\.))))
(define ed
  (make-editor
    `((world . ,moor) (path . ,path)
      (layers (:tiles tiles (#\. "Ash" 90 80 70) (#\# "Cliff" 60 50 50)))
      (kinds (entrance "Dungeon entrance" 190 90 200 (:seed int 1))))))

(editor-open! ed)
(check-true "the editor opens" (editor-open? ed))
(w:world-set! moor ':tiles 3 2 #\#)
(w:world-add! moor 'entrance 1.5 1.5 0.0 90 '((:seed . 41)))
(editor-save! ed)

(define again (w:world-load path))
(check-equal "terrain survives saving" #\# (w:world-ref again ':tiles 3 2))
(check-equal "a dungeon entrance keeps its seed" 41
             (w:entity-prop (car (w:world-entities again)) ':seed))
(check-done)
