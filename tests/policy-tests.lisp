(in-package #:komissar)

;;;; -- Policy Tests --

(-> test-policy () null)
(defun test-policy ()
  "Test default advice, model selection, deduplication and custom history rules."
  (dolist (case '(("rg --files" ("search-resource-discipline"))
                  ("cat x | grep y" ("search-resource-discipline"))
                  ("cd src && /usr/bin/sed -n '1,10p' x" ("search-resource-discipline"))
                  ("echo 'rg grep sed'" nil)
                  ("cat sed.txt" nil)
                  ("python3 -c 'print(42)'" ("interpreter-discipline"))))
    (assert (equal (second case)
                   (mapcar #'reprimand-identifier (inspect-command (first case))))))
  (assert (equal '("interpreter-discipline" "search-resource-discipline")
                 (mapcar #'reprimand-identifier
                         (inspect-commands '("rg x" "python -c 'print(1)'" "rg y")))))
  (let* ((rule    (make-rule :identifier "heredocs" :instruction "Inspect heredocs."
                             :models '("model-a")
                             :predicate
                             (lambda (history model context)
                               (declare (ignore model context))
                               (>= (loop for request in history
                                         sum (loop for command in (shell-request-commands request)
                                                   count (some #'shell-redirection-heredoc-body
                                                               (shell-command-redirections command))))
                                   2))))
         (policy  (make-policy :rules (list rule rule)))
         (history (list (format nil "cat <<EOF~%a~%EOF~%")
                        (format nil "cat <<EOF~%b~%EOF~%"))))
    (assert (equal '("heredocs")
                   (mapcar #'reprimand-identifier
                           (inspect-commands history :model "model-a" :policy policy))))
    (assert (null (inspect-commands history :model "model-b" :policy policy))))
  (let* ((source "echo $(custom-syntax)")
         (rule   (make-rule :identifier "source" :instruction "Inspect source."
                            :predicate (lambda (history model context)
                                         (and (equal model "model-a")
                                              (eq context :example)
                                              (string= source (shell-request-source (first history)))
                                              (shell-request-commands (first history))))))
         (policy (make-policy :rules (list rule))))
    (assert (equal '("source")
                   (mapcar #'reprimand-identifier
                           (inspect-command source :model "model-a"
                                            :context :example :policy policy)))))
  (dolist (thunk (list (lambda () (make-rule :identifier 1))
                       (lambda () (make-policy :rules '(bad)))
                       (lambda () (inspect-commands '(1)))
                       (lambda () (inspect-command "echo" :model 7))))
    (assert (handler-case (progn (funcall thunk) nil)
              (invalid-policy-input () t))))
  nil)
