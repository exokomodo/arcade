;; Entry point of `bazel run //ashmoor:bake`; see (ashmoor bake). Runs headless.
(import (scheme base) (scheme process-context) (scheme write) (ashmoor game_map) (ashmoor bake))

;; Under `bazel run` the maps to change are the ones in the repository, not its copies.
(define workspace (get-environment-variable "BUILD_WORKSPACE_DIRECTORY"))

(let-values (((code text) (run-bake (command-args)
                                    (if workspace (string-append workspace "/ashmoor/maps") maps-dir))))
  (display text (if (= code 0) (current-output-port) (current-error-port)))
  (exit code))
