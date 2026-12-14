(in-package #:komissar)

;;;; -- Policies and Reprimands --

(define-condition invalid-policy-input (error)
  ((value :initarg :value :reader invalid-policy-input-value
          :documentation "The invalid value.")
   (description :initarg :description :reader invalid-policy-input-description
                :documentation "The kind of argument that was invalid."))
  (:report (lambda (condition stream)
             (format stream "Invalid ~A: ~S"
                     (invalid-policy-input-description condition)
                     (invalid-policy-input-value condition))))
  (:documentation "An argument to the policy interface is invalid."))

(defstruct (rule (:constructor %make-rule))
  "A named advisory predicate and its instruction."
  identifier instruction predicate models (priority 40))

(defstruct (policy (:constructor %make-policy))
  "An ordered collection of advisory rules."
  rules)

(defstruct reprimand
  "The identifier, instruction and priority of a matching rule."
  identifier instruction priority)

(-> make-rule (&key (:identifier t) (:instruction t) (:predicate t)
                    (:models t) (:priority t)) rule)
(defun make-rule (&key identifier instruction predicate models (priority 40))
  "Create a rule. MODELS is NIL for all models or a list of model names.
PREDICATE receives a list of shell requests, the model and the caller's context."
  (unless (and (stringp identifier) (plusp (length identifier)))
    (error 'invalid-policy-input :value identifier :description "rule identifier"))
  (unless (stringp instruction)
    (error 'invalid-policy-input :value instruction :description "rule instruction"))
  (unless (functionp predicate)
    (error 'invalid-policy-input :value predicate :description "rule predicate"))
  (unless (and (listp models) (every #'stringp models))
    (error 'invalid-policy-input :value models :description "model selector"))
  (unless (integerp priority)
    (error 'invalid-policy-input :value priority :description "rule priority"))
  (%make-rule :identifier identifier :instruction instruction :predicate predicate
              :models (copy-list models) :priority priority))

(-> make-policy (&key (:rules t)) policy)
(defun make-policy (&key rules)
  "Create a policy from RULES in evaluation order."
  (unless (and (listp rules) (every #'rule-p rules))
    (error 'invalid-policy-input :value rules :description "policy rules"))
  (%make-policy :rules (copy-list rules)))

(-> inspect-commands (t &key (:model t) (:context t) (:policy t)) list)
(defun inspect-commands (history &key model context (policy (default-policy)))
  "Inspect shell command strings in HISTORY and return matching reprimands.
Each predicate receives the complete history of shell requests. A matching
identifier is reported once, in the order of its first matching rule."
  (unless (and (listp history) (every #'stringp history))
    (error 'invalid-policy-input :value history :description "command history"))
  (unless (or (null model) (stringp model))
    (error 'invalid-policy-input :value model :description "model"))
  (unless (policy-p policy)
    (error 'invalid-policy-input :value policy :description "policy"))
  (let ((requests (mapcar (lambda (source)
                            (make-shell-request :source   source
                                                :commands (parse-shell-command source)))
                          history))
        (seen     (make-hash-table :test #'equal))
        (result   nil))
    (dolist (rule (policy-rules policy) (nreverse result))
      (when (and (not (gethash (rule-identifier rule) seen))
                 (or (null (rule-models rule))
                     (member model (rule-models rule) :test #'equal))
                 (funcall (rule-predicate rule) requests model context))
        (setf (gethash (rule-identifier rule) seen) t)
        (push (make-reprimand :identifier  (rule-identifier rule)
                              :instruction (rule-instruction rule)
                              :priority    (rule-priority rule))
              result)))))

(-> inspect-command (string &key (:model t) (:context t) (:policy t)) list)
(defun inspect-command (command &key model context (policy (default-policy)))
  "Inspect one shell COMMAND with MODEL, CONTEXT and POLICY."
  (inspect-commands (list command) :model model :context context :policy policy))
