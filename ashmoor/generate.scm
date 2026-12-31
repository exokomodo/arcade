;; Entry point of `bazel run -c opt //ashmoor:generate`; see (ashmoor generate). Runs headless.
(import (scheme base) (scheme process-context) (scheme write) (only (ashmoor moor) maps-dir) (ashmoor bake) (ashmoor generate))

;; Under `bazel run` the maps to change are the ones in the repository, not its copies.
(define workspace (get-environment-variable "BUILD_WORKSPACE_DIRECTORY"))

(let-values (((code text) (run-generate (command-args)
                                        (if workspace (string-append workspace "/ashmoor/maps") maps-dir))))
  (display text (if (= code 0) (current-output-port) (current-error-port)))
  (exit code))
