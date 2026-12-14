(asdf:defsystem #:komissar
  :description "Advisory policies for parsed shell command history."
  :author      "Lambda Symbolics OÜ"
  :license     "COLL-Attribution"
  :version     "0.1.0"
  :serial      t
  :depends-on  (#:serapeum)
  :components  ((:module     "src"
                 :serial     t
                 :components ((:file "package")
                              (:file "shell")
                              (:file "policy")
                              (:file "defaults"))))
  :in-order-to ((asdf:test-op (asdf:test-op #:komissar/tests))))

(asdf:defsystem #:komissar/tests
  :description "Tests for komissar."
  :depends-on  (#:komissar)
  :serial      t
  :components  ((:module     "tests"
                 :serial     t
                 :components ((:file "shell-tests")
                              (:file "policy-tests")
                              (:file "tests"))))
  :perform     (asdf:test-op (operation component)
                 (declare (ignore operation component))
                 (uiop:symbol-call '#:komissar '#:run-tests)))
