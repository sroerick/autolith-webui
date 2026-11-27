;;;; autolith.lisp --- wrapping the autolith CLI and headless run-job jobs.

(in-package #:autolith-webui)

;;; --- cached CLI captures ---

(defparameter *cli-lock* (bt:make-lock "awui-cli"))
(defparameter *cli-cache* (make-hash-table :test #'equal))

(defun run-capture (arguments &key (timeout 120))
  "Run the autolith CLI with ARGUMENTS; return (values stdout stderr exit-code)."
  (handler-case
      (call-with-timeout timeout
        (lambda ()
          (uiop:run-program (cons *autolith-binary* arguments)
                            :output :string
                            :error-output :string
                            :ignore-error-status t)))
    (timeout-condition ()
      (values "" (format nil "autolith ~{~A~^ ~} timed out after ~A s."
                         arguments timeout)
              -1))
    (error (condition)
      (values "" (princ-to-string condition) -1))))

(defun cached-capture (key seconds arguments &key (timeout 120))
  (bt:with-lock-held (*cli-lock*)
    (let ((entry (gethash key *cli-cache*)))
      (if (and entry (< (get-universal-time) (+ (cdr entry) seconds)))
          (car entry)
          (multiple-value-bind (out err code)
              (run-capture arguments :timeout timeout)
            (declare (ignore code))
            (let ((text (cond ((not (blank-p out)) (trim out))
                              ((not (blank-p err))
                               (format nil "(stderr) ~A" (trim err)))
                              (t ""))))
              (setf (gethash key *cli-cache*) (cons text (get-universal-time)))
              text))))))

(defun autolith-version ()
  (cached-capture "version" 600 (list "--version") :timeout 60))

(defun autolith-models ()
  (cached-capture "models" 600 (list "models") :timeout 180))

(defun channel-status-text ()
  "Live channel snapshots from `autolith status --sexp`, one form per line."
  (cached-capture "status" 8 (list "status" "--sexp") :timeout 180))

;;; --- hosted channels ---

(defstruct session-row
  id display-id state started conversation workspace activity attachment pid
  message-count)

(defun status-form-p (form)
  "True for a channel snapshot from either the channel-era
`:WORLD-TERMINAL-STATUS` or the older `:LOCALGROUP-STATUS` header."
  (and (consp form)
       (member (first form) '(:world-terminal-status :localgroup-status))
       (getf (rest form) :session-id)))

(defun read-status-form (chunk)
  "Read one status chunk; ignore anything that is not a snapshot
(such as the `(stderr) ...` note CACHED-CAPTURE emits)."
  (handler-case
      (let ((form (read-state-string (trim chunk))))
        (and (status-form-p form) form))
    (error () nil)))

(defun status-chunks (text)
  "Split status output into top-level chunks. A line starting with `(` begins
a new form; other lines continue it, so a pretty-printed list or a
conversation title containing a newline stays with its form. Chatter such as
`(stderr) ...` becomes its own chunk and READ-STATUS-FORM discards it."
  (let ((chunks '())
        (current '()))
    (flet ((finish ()
             (when current
               (push (format nil "~{~A~^~%~}" (nreverse current)) chunks)
               (setf current '()))))
      (dolist (line (ppcre:split "\\r?\\n" text))
        (when (and (plusp (length line)) (char= (char line 0) #\())
          (finish))
        (when (or current (plusp (length line)))
          (push line current)))
      (finish))
    (nreverse chunks)))

(defun channel-statuses-from-text (text)
  (loop for chunk in (status-chunks text)
        for form = (read-status-form chunk)
        when form collect form))

(defun channel-statuses ()
  (channel-statuses-from-text (channel-status-text)))

(defun universal-time-label (time)
  "Render TIME as the compact UTC label the CLI prints, or NIL."
  (when (integerp time)
    (handler-case
        (multiple-value-bind (second minute hour date month year)
            (decode-universal-time time 0)
          (declare (ignore second))
          (format nil "~4,'0D-~2,'0D-~2,'0DT~2,'0D:~2,'0DZ"
                  year month date hour minute))
      (error () nil))))

(defun keyword-label (value &optional (default ""))
  (cond ((keywordp value) (string-downcase (symbol-name value)))
        ((stringp value) (string-downcase value))
        ((symbolp value) (string-downcase (symbol-name value)))
        (t default)))

(defun channel-row (form)
  (let* ((id (or (state-string form :session-id) ""))
         (title (state-string form :conversation-title))
         (display (or (state-string form :conversation-display-id) id)))
    (make-session-row
     :id id
     :display-id display
     :state (keyword-label (state-field form :state) "unknown")
     :started (or (universal-time-label (state-field form :created-at)) "-")
     :conversation (or title "")
     :workspace (or (state-string form :cwd) "")
     :activity (format nil "q:~D s:~D jobs:~D"
                       (or (state-field form :queued-input-count) 0)
                       (or (state-field form :steering-input-count) 0)
                       (or (state-field form :task-live-count) 0))
     :attachment (keyword-label (state-field form :terminal-attachment) "")
     :pid (state-field form :terminal-client-pid)
     :message-count (or (state-field form :message-count) 0))))

(defun channel-rows (&optional text)
  (mapcar #'channel-row (channel-statuses-from-text (or text (channel-status-text)))))

(defun channel-state-class (state)
  "CSS badge classes for a channel state string."
  (cond ((member state '("active" "working") :test #'string=)
         "badge st-running")
        ((string= state "failed") "badge st-failed")
        ((member state '("paused" "cancelling" "detaching" "stopping")
                 :test #'string=)
         (format nil "badge st-~A" state))
        ((string= state "idle") "badge st-idle")
        (t "badge st-queued")))

(defun channel-tell (session message)
  (run-capture (list "tell" session message) :timeout 240))

(defun channel-pause (session)
  (run-capture (list "pause" session) :timeout 240))

(defun channel-detach (session)
  (run-capture (list "detach" session) :timeout 240))

;;; --- conversations ---

(defun conversations-summary (&optional (limit 8))
  (let* ((directory (conversations-directory))
         (dirs (and (uiop:directory-exists-p directory)
                    (list-subdirectories directory))))
    (values (length dirs)
            (when dirs
              (let ((sorted (sort (copy-list dirs)
                                  (lambda (a b)
                                    (> (or (file-write-date a) 0)
                                       (or (file-write-date b) 0))))))
                (subseq sorted 0 (min limit (length sorted))))))))

;;; --- headless run-job integration ---

(defstruct (job (:conc-name job-))
  id task role permissions timeout-seconds attachments workspace
  status created-at started-at finished-at
  result-text failure-category failure-message trace-id usage
  log-text error-text process)

(defparameter *jobs-lock* (bt:make-lock "awui-jobs"))
(defparameter *jobs* (make-hash-table :test #'equal))

(defun default-workspace ()
  (trim (or (env-value "AUTOLITH_WEBUI_WORKSPACE")
            (namestring (user-homedir-pathname)))))

(defun job-file (id extension)
  (uiop:merge-pathnames* (format nil "~A.~A" id extension) (jobs-directory)))

(defun job-prompt (job)
  (let ((base (format nil
                      "Complete the following task and submit your final answer as a plain string result.~%~%Task:~%~A"
                      (job-task job))))
    (if (job-attachments job)
        (format nil
                "~A~%~%Uploaded attachment files are available at these absolute paths:~{~%~A~}~%Inspect them with your tools as needed."
                base (job-attachments job))
        base)))

(defun job-envelope (job)
  (list :autolith-job
        :version 1
        :id (job-id job)
        :role (job-role job)
        :prompt (job-prompt job)
        :input (list :task (job-task job)
                     :attachments (job-attachments job)
                     :source :autolith-webui)
        :output-contract '(:type :string)
        :timeout-seconds (job-timeout-seconds job)))

(defun write-envelope (path envelope)
  (ensure-directories-exist path)
  (with-open-file (stream path :direction :output :if-exists :supersede
                          :external-format :utf-8)
      (with-standard-io-syntax
        (let ((*print-readably* nil)
              (*print-escape* t)
              (*print-array* nil)
              (*print-circle* nil)
              (*print-pretty* t)
              (*print-case* :downcase))
          (write envelope :stream stream)))
    (terpri stream)))

(defun prune-jobs ()
  (when (> (hash-table-count *jobs*) 80)
    (let* ((entries (sort (loop for id being the hash-keys of *jobs*
                                collect (cons id (job-created-at (gethash id *jobs*))))
                          (lambda (a b) (> (or (cdr a) 0) (or (cdr b) 0)))))
           (doomed (subseq entries 80)))
      (dolist (entry doomed)
        (remhash (car entry) *jobs*)))))

(defun read-stream-file (path &optional (limit 8000))
  (when (uiop:file-exists-p path)
    (last-chars (trim (uiop:read-file-string path)) limit)))

(defun run-job-worker (job)
  (handler-case
      (let* ((input-path (job-file (job-id job) "input"))
             (result-path (job-file (job-id job) "result"))
             (stdout-path (job-file (job-id job) "log"))
             (stderr-path (job-file (job-id job) "err"))
             (deadline (+ (get-universal-time) (job-timeout-seconds job) 180))
             (process nil))
        (write-envelope input-path (job-envelope job))
        (setf (job-started-at job) (get-universal-time)
              (job-status job) :running)
        (unwind-protect
             (progn
               (setf process
                     (uiop:with-current-directory
                         ((uiop:ensure-directory-pathname (job-workspace job)))
                       (uiop:launch-program
                        (list *autolith-binary* "run-job"
                              "--input" (namestring input-path)
                              "--output" (namestring result-path)
                              "--permissions" (job-permissions job))
                        :output stdout-path
                        :error-output stderr-path)))
               (setf (job-process job) process)
               (loop while (and (uiop:process-alive-p process)
                                (< (get-universal-time) deadline))
                     do (sleep 1))
               (when (uiop:process-alive-p process)
                 (ignore-errors (uiop:terminate-process process))
                 (setf (job-status job) :timeout)))
          (when (and process (uiop:process-alive-p process))
            (ignore-errors (uiop:terminate-process process))))
        (setf (job-log-text job) (read-stream-file stdout-path)
              (job-error-text job) (read-stream-file stderr-path))
        (let ((envelope (first (read-state-forms result-path)))
              (status (job-status job)))
          (setf (job-finished-at job) (get-universal-time))
          (cond
            (envelope
             (setf (job-trace-id job) (state-field envelope :trace-id)
                   (job-usage job) (state-field envelope :usage))
             (if (eq (state-field envelope :status) :succeeded)
                 (let ((result (state-field envelope :result)))
                   (setf (job-status job) :succeeded
                         (job-result-text job)
                         (if (stringp result) result (princ-to-string result))))
                 (let ((failure (state-field envelope :failure)))
                   (setf (job-status job) :failed
                         (job-failure-category job)
                         (and failure (state-field failure :category :unknown))
                         (job-failure-message job)
                         (and failure (state-field failure :message
                                                   "The job failed."))))))
            ((eq status :killed) nil)
            ((eq status :timeout)
             (setf (job-status job) :timeout))
            (t
             (setf (job-status job) :crashed)))))
    (error (condition)
      (setf (job-status job) :failed
            (job-failure-message job) (princ-to-string condition)
            (job-finished-at job) (get-universal-time)))))

(defun submit-job (task &key (role "task") (permissions "sandbox") (timeout-seconds 900)
                             (attachments nil) (workspace (default-workspace)))
  "Queue one headless child-agent job; it runs on its own thread via
`autolith run-job` and its result envelope is parsed when it finishes."
  (let* ((id (concatenate 'string "j" (random-id 10)))
         (job (make-job :id id
                        :task (trim task)
                        :role (or role "task")
                        :permissions (or permissions "sandbox")
                        :timeout-seconds (clamp-int (or timeout-seconds 900) 30 86400)
                        :attachments attachments
                        :workspace (if (blank-p workspace) (default-workspace) workspace)
                        :status :queued
                        :created-at (get-universal-time))))
    (bt:with-lock-held (*jobs-lock*)
      (setf (gethash id *jobs*) job)
      (prune-jobs))
    (ignore-errors
     (bt:make-thread (lambda () (run-job-worker job))
                     :name (format nil "awui-job-~A" id)))
    job))

(defun kill-job (id)
  (let ((job (bt:with-lock-held (*jobs-lock*) (gethash id *jobs*))))
    (when (and job (member (job-status job) '(:queued :running)))
      (setf (job-status job) :killed)
      (when (and (job-process job) (uiop:process-alive-p (job-process job)))
        (ignore-errors (uiop:terminate-process (job-process job))))
      job)))

(defun job-list-newest-first ()
  (bt:with-lock-held (*jobs-lock*)
    (sort (loop for job being the hash-values of *jobs* collect job)
          (lambda (a b) (> (or (job-created-at a) 0) (or (job-created-at b) 0))))))
