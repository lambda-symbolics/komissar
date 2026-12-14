(in-package #:komissar)

;;;; -- Test Runner --

(-> run-tests () null)
(defun run-tests ()
  "Run the Komissar test suites."
  (test-shell-parser)
  (test-policy)
  (format t "Komissar tests passed.~%")
  nil)
