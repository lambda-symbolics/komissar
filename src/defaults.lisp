(in-package #:komissar)

;;;; -- Default Advisory Rules --

(-> policy--command-name (string) string)
(defun policy--command-name (word)
  "Return the final path component of executable WORD."
  (let ((separator (position #\/ word :from-end t)))
    (if separator (subseq word (1+ separator)) word)))

(-> policy--history-matches-p (list function) boolean)
(defun policy--history-matches-p (history predicate)
  "Return true if PREDICATE matches a parsed command in HISTORY."
  (not (null (some (lambda (request)
                     (some predicate (shell-request-commands request)))
                   history))))

(-> policy--inline-python-p (list t t) boolean)
(defun policy--inline-python-p (history model context)
  "Return true if HISTORY requests Python with the -c option."
  (declare (ignore model context))
  (policy--history-matches-p
   history
   (lambda (command)
     (let ((words (shell-command-words command)))
       (and words
            (member (policy--command-name (first words)) '("python" "python3")
                    :test #'string=)
            (member "-c" (rest words) :test #'string=)
            t)))))

(-> policy--shell-search-p (list t t) boolean)
(defun policy--shell-search-p (history model context)
  "Return true if HISTORY requests rg, grep or sed."
  (declare (ignore model context))
  (policy--history-matches-p
   history
   (lambda (command)
     (let ((words (shell-command-words command)))
       (and words
            (member (policy--command-name (first words)) '("rg" "grep" "sed")
                    :test #'string=)
            t)))))

(-> default-policy () policy)
(defun default-policy ()
  "Return the default interpreter and shell search advisory policy."
  (make-policy
   :rules
   (list
    (make-rule
     :identifier  "interpreter-discipline"
     :instruction "A shell.run call in this logical turn requested an inline interpreter one-liner such as python3 -c. This violates tool policy: route ad hoc computation and text transformation through lisp.eval in a disposable SBCL worker instead of an external interpreter. Unless the user requested Python, the workspace is a Python project, or a required dependency makes Python appropriate, redo comparable work with lisp.eval and do not run further interpreter one-liners."
     :predicate   #'policy--inline-python-p)
    (make-rule
     :identifier  "search-resource-discipline"
     :instruction "A shell.run call in this logical turn requested rg, grep, or sed. Use search.content for content searches, search.files or search.glob for file discovery, resource.read for workspace file reads, and resource.edit for revision-gated edits. For comparable work during this turn, use these tools instead of shell search and editing commands."
     :predicate   #'policy--shell-search-p))))
