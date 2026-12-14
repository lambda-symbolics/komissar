;;;; -- Source Check Tools --

;;; qlot installs a project's dependencies by reading its system definitions.
;;; This system names cheque for the source checks.

(asdf:defsystem #:komissar-check-tools
  :description "Development tools for the Komissar source checks."
  :depends-on  (#:cheque))
