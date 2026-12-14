(in-package #:komissar)

(defstruct shell-request
  "The source and parsed simple commands of one shell request."
  source commands)

(defstruct shell-command
  "A simple command with literal words and redirections."
  words redirections)

(defstruct shell-redirection
  "A redirection and, for heredocs, its literal body and quoting status."
  operator target descriptor heredoc-body heredoc-quoted-p)

(define-condition shell-parse-error (error)
  ((position :initarg :position :reader shell-parse-error-position
             :documentation "The input position at which parsing failed.")
   (reason :initarg :reason :reader shell-parse-error-reason
           :documentation "The reason parsing failed."))
  (:documentation "A malformed shell input with its position and reason.")
  (:report (lambda (condition stream)
             (format stream "Shell parse error at ~D: ~A"
                     (shell-parse-error-position condition)
                     (shell-parse-error-reason condition)))))

(-> parse-shell-command (string) list)
(defun parse-shell-command (input)
  "Return simple commands in INPUT without evaluating shell expansions.
Words undergo quote removal. Heredoc bodies are literal. Shell expansions,
compound grammar, arithmetic, substitutions and non-POSIX syntax are not
interpreted and must not be used to infer execution or security decisions."
  (let ((position 0) (length (length input)) (commands nil)
        (words nil) (redirections nil) (pending nil) (descriptor nil))
    (labels ((peek () (and (< position length) (char input position)))

             (fail (reason)
               (error 'shell-parse-error :position position :reason reason))

             (blank-p (char)
               (and char (find char '(#\Space #\Tab #\Return))))

             (operator-p (char)
               (and char (find char '(#\| #\& #\; #\( #\) #\< #\> #\Newline))))

             (finish-command ()
               (when (or words redirections)
                 (push (make-shell-command :words        (nreverse words)
                                           :redirections (nreverse redirections))
                       commands)
                 (setf words nil redirections nil)))

             (word ()
               (let ((quoted nil) (started nil))
                 (values
                  (with-output-to-string (out)
                    (loop for char = (peek)
                          while (and char (not (blank-p char))
                                     (not (operator-p char)))
                          do (setf started t)
                             (incf position)
                             (cond
                               ((char= char #\\)
                                (setf quoted t)
                                (unless (peek) (fail "Trailing escape"))
                                (unless (char= (peek) #\Newline)
                                  (write-char (peek) out))
                                (incf position))
                               ((char= char #\')
                                (setf quoted t)
                                (loop while (and (peek) (char/= (peek) #\'))
                                      do (write-char (peek) out) (incf position))
                                (unless (peek) (fail "Unterminated single quote"))
                                (incf position))
                               ((char= char #\")
                                (setf quoted t)
                                (loop while (and (peek) (char/= (peek) #\"))
                                      do (let ((next (peek)))
                                           (incf position)
                                           (if (and (char= next #\\) (peek)
                                                    (find (peek) '(#\$ #\` #\" #\\ #\Newline)))
                                               (progn
                                                 (unless (char= (peek) #\Newline)
                                                   (write-char (peek) out))
                                                 (incf position))
                                               (write-char next out))))
                                (unless (peek) (fail "Unterminated double quote"))
                                (incf position))
                               (t
                                (write-char char out)))))
                  quoted started)))

             (heredocs ()
               (dolist (redirection (nreverse pending))
                 (let ((target (shell-redirection-target redirection))
                       (strip  (string= (shell-redirection-operator redirection) "<<-"))
                       (found  nil))
                   (setf (shell-redirection-heredoc-body redirection)
                         (with-output-to-string (out)
                           (loop while (< position length)
                                 do (let* ((start      position)
                                           (end        (or (position #\Newline input :start position) length))
                                           (line-start (if strip
                                                           (or (position-if-not (lambda (c) (char= c #\Tab)) input :start start :end end) end)
                                                           start))
                                           (line       (subseq input line-start end))
                                           (newline-p  (< end length)))
                                      (setf position (if newline-p (1+ end) end))
                                      (if (string= line target)
                                          (progn (setf found t) (return))
                                          (progn (write-string line out)
                                                 (when newline-p (write-char #\Newline out))))))))
                   (unless found (fail "Unterminated heredoc"))))
               (setf pending nil))

             (redirection ()
               (let* ((start position)
                      (first (peek)))
                 (incf position)
                 (when (and (peek)
                            (or (char= (peek) first)
                                (char= (peek) #\&)
                                (and (char= first #\>) (char= (peek) #\|))))
                   (incf position))
                 (when (and (string= (subseq input start position) "<<")
                            (eql (peek) #\-))
                   (incf position))
                 (let ((operator (subseq input start position)))
                   (loop while (blank-p (peek)) do (incf position))
                   (multiple-value-bind (target quoted started) (word)
                     (unless started (fail "Missing redirection target"))
                     (let ((redirection (make-shell-redirection
                                         :operator operator :target target
                                         :descriptor       descriptor
                                         :heredoc-quoted-p (and quoted t))))
                       (setf descriptor nil)
                       (push redirection redirections)
                      (when (member operator '("<<" "<<-") :test #'string=)
                         (push redirection pending))))))))
      (loop while (peek)
            do (cond
                 ((blank-p (peek))
                  (incf position))
                 ((char= (peek) #\Newline)
                  (incf position) (finish-command) (heredocs))
                 ((char= (peek) #\#)
                  (setf position (or (position #\Newline input :start position) length)))
                 ((find (peek) '(#\< #\>))
                  (redirection))
                 ((find (peek) '(#\| #\& #\; #\( #\)))
                  (let ((char (peek)))
                    (incf position)
                    (when (and (peek) (member char '(#\| #\&)) (char= char (peek)))
                      (incf position)))
                  (finish-command))
                 (t
                  (multiple-value-bind (value quoted started) (word)
                    (when started
                      (if (and (not quoted) (peek) (find (peek) '(#\< #\>))
                               (plusp (length value)) (every #'digit-char-p value))
                          (setf descriptor (parse-integer value))
                          (push value words)))))))
      (when pending (fail "Unterminated heredoc"))
      (finish-command)
      (nreverse commands))))
