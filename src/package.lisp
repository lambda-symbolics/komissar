(defpackage #:komissar
  (:documentation "Advisory policies for shell command history.")
  (:use #:cl)
  (:import-from #:serapeum #:->)
  (:export #:parse-shell-command
           #:shell-request
           #:shell-request-source
           #:shell-request-commands
           #:shell-command
           #:shell-command-words
           #:shell-command-redirections
           #:shell-redirection
           #:shell-redirection-operator
           #:shell-redirection-target
           #:shell-redirection-descriptor
           #:shell-redirection-heredoc-body
           #:shell-redirection-heredoc-quoted-p
           #:shell-parse-error
           #:shell-parse-error-position
           #:shell-parse-error-reason
           #:rule
           #:make-rule
           #:rule-identifier
           #:rule-instruction
           #:rule-predicate
           #:rule-models
           #:rule-priority
           #:policy
           #:make-policy
           #:policy-rules
           #:default-policy
           #:reprimand
           #:reprimand-identifier
           #:reprimand-instruction
           #:reprimand-priority
           #:invalid-policy-input
           #:invalid-policy-input-value
           #:invalid-policy-input-description
           #:inspect-command
           #:inspect-commands))
