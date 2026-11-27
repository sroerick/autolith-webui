;;;; main.lisp --- lifecycle, entry points, and offline self-test.

(in-package #:autolith-webui)

(defun main ()
  "Blocking entry point: start the console and park the thread."
  #+sbcl
  (ignore-errors
   (let ((enable (or (find-symbol "ENABLE-INTERRUPT" :sb-sys)
                     (find-symbol "ENABLE-INTERRUPT" :sb-unix))))
     (when enable
       (funcall enable sb-unix:sigint
                (lambda (&rest arguments)
                  (declare (ignore arguments))
                  (stop)
                    (sb-ext:exit :code 0))))))
  (start)
  (log-line "ready - press Ctrl-C to stop")
  (loop (sleep 30)))

(defun executable-main ()
  "Toplevel for the dumped executable."
  (main))

(defun dump-executable (&optional path)
  "Save the current image as a standalone executable that starts the console."
  #+sbcl
  (sb-ext:save-lisp-and-die
   (namestring (or path
                   (uiop:merge-pathnames*
                    "bin/autolith-webui"
                    (uiop:pathname-directory-pathname
                     (asdf:system-source-directory :autolith-webui)))))
   :executable t
   :compression t
   :toplevel #'executable-main)
  #-sbcl
  (error "Dumping an executable requires SBCL."))

;;; --- offline self-test ---

(defun self-test ()
  "Run offline assertions (no network, no autolith CLI); return T on success."
  (format t "~&autolith-webui self-test~%")
  (assert (equal (esc "<a href=\"x\">&'")
                 "&lt;a href=&quot;x&quot;&gt;&amp;&#39;"))
  (assert (equal (render (list :div :class "x" "hi" (list :br)))
                 "<div class=\"x\">hi<br></div>"))
  (assert (equal (percent-decode "a+b%20c%2F") "a b c/"))
  (assert (equal (percent-decode "%E2%9C%93") "✓"))
  (let ((params (parse-urlencoded "a=1&b=two+words&flag")))
    (assert (equal (cdr (assoc "a" params :test #'string=)) "1"))
    (assert (equal (cdr (assoc "b" params :test #'string=)) "two words"))
    (assert (equal (cdr (assoc "flag" params :test #'string=)) "")))
  (let* ((boundary "XyZ123")
         (crlf (coerce (list #\Return #\Newline) 'string))
         (payload (coerce (list (code-char 0) (code-char 1) (code-char 200)
                                (code-char 255) #\Return #\Newline)
                          'string))
         (body-text (format nil "--~A~AContent-Disposition: form-data; name=\"note\"~A~A---hello---~A--~A~AContent-Disposition: form-data; name=\"file\"; filename=\"data.bin\"~AContent-Type: application/octet-stream~A~A~A~A--~A--~A"
                             boundary crlf crlf crlf crlf boundary crlf crlf crlf crlf
                             payload crlf boundary crlf)))
    (let ((request (make-request :body (latin1-octets body-text))))
      (parse-multipart request (format nil "multipart/form-data; boundary=~A" boundary))
      (assert (equal (cdr (assoc "note" (req-params request) :test #'string=))
                     "---hello---"))
      (let ((upload (first (req-files request))))
        (assert (equal (upload-filename upload) "data.bin"))
        (assert (equalp (upload-data upload)
                        (make-array 6 :element-type '(unsigned-byte 8)
                                      :initial-contents '(0 1 200 255 13 10)))))))
  (assert (equal (read-state-string "#A((39) BASE-CHAR . \"abc\")") "abc"))
  (assert (equalp (read-state-string "(:A 1 :B #A((39) BASE-CHAR . \"/home/x/\"))")
                  (list :a 1 :b "/home/x/")))
  (let* ((path (uiop:merge-pathnames* "selftest-envelope.sexp" (jobs-directory)))
         (envelope (list :autolith-job
                         :version 1
                         :id "t-1"
                         :role "task"
                         :prompt "line1
line2 \"quoted\""
                         :input (list :task "write" :attachments (list) :source :autolith-webui)
                         :output-contract (list :type :string)
                         :timeout-seconds 60)))
    (write-envelope path envelope)
    (assert (equal (first (read-state-forms path)) envelope))
    (ignore-errors (delete-file path)))
  (let* ((text (format nil "~A~%~A~%~A~%~A"
                       "(:LOCALGROUP-STATUS :VERSION 1 :SESSION-ID \"N2wXHnH\" :STATE :IDLE :CWD #A((14) BASE-CHAR . \"/home/roerick/\") :CONVERSATION-DISPLAY-ID \"N2wXHnH\" :CONVERSATION-TITLE \"Hi\" :CREATED-AT 0 :QUEUED-INPUT-COUNT 0 :STEERING-INPUT-COUNT 0 :TASK-LIVE-COUNT 0 :TERMINAL-ATTACHMENT :DETACHED)"
                       "(:WORLD-TERMINAL-STATUS :VERSION 2 :SESSION-ID \"X-54EfaE\" :STATE :ACTIVE :CONVERSATION-TITLE \"Legacy\" :CREATED-AT 0)"
                       "(:WORLD-TERMINAL-STATUS :VERSION 2 :SESSION-ID \"M6Apvx5\" :STATE :WORKING :CONVERSATION-TITLE \"line one
line two\" :CREATED-AT 0)"
                       "(stderr) ! Autolith could not start: Unknown command \"localgroup\"."))
         (rows (channel-rows text)))
    (assert (= 3 (length rows)))
    (assert (equal (session-row-id (first rows)) "N2wXHnH"))
    (assert (equal (session-row-display-id (first rows)) "N2wXHnH"))
    (assert (equal (session-row-state (first rows)) "idle"))
    (assert (equal (session-row-conversation (first rows)) "Hi"))
    (assert (equal (session-row-started (first rows)) "1900-01-01T00:00Z"))
    (assert (equal (session-row-workspace (first rows)) "/home/roerick/"))
    (assert (equal (session-row-id (second rows)) "X-54EfaE"))
    (assert (equal (session-row-state (second rows)) "active"))
    (assert (equal (session-row-id (third rows)) "M6Apvx5"))
    (assert (equal (session-row-state (third rows)) "working"))
    (assert (equal (session-row-conversation (third rows)) "line one
line two")))
  (assert (valid-session-id-p "N2wXHnH"))
  (assert (valid-session-id-p "X-54EfaE"))
  (assert (not (valid-session-id-p "../etc/passwd")))
  (assert (not (valid-session-id-p "a/b")))
  (assert (not (valid-session-id-p "")))
  (let ((empty (make-session-row :id "abcd123" :display-id "a-bcd123"
                                 :message-count 0))
        (ready (make-session-row :id "abcd123" :display-id "a-bcd123"
                                 :message-count 1)))
    (assert (search "autolith open a-bcd123"
                    (render (chat-composer-html "abcd123" empty))))
    (assert (search "/chat/send"
                    (render (chat-composer-html "abcd123" ready))))
    (assert (not (search "hello"
                         (render (thread-bubbles-html "zzzzzz" "hello" t)))))
    (assert (search "hello"
                    (render (thread-bubbles-html "zzzzzz" "hello" nil)))))
  (assert (constant-time-equal "secret" "secret"))
  (assert (not (constant-time-equal "secret" "Secret")))
  (assert (not (constant-time-equal "secret" "secretX")))
    (let ((items (chat-items-from-forms
                  (list (list :message :seq 1 :time 4001012146 :role :user
                              :content "hi there")
                        (list :provider-item :seq 2 :time 4001012160 :wire-json
                              "{\"type\":\"message\",\"role\":\"assistant\",\"content\":[{\"type\":\"output_text\",\"text\":\"hello\"}]}")
                        (list :provider-item :seq 3 :time 4001012161 :wire-json
                              "{\"type\":\"function_call\",\"call_id\":\"c1\",\"name\":\"files\",\"arguments\":\"{}\",\"namespace\":\"search\"}")
                        (list :provider-item :seq 4 :time 4001012162 :wire-json
                              "{\"type\":\"reasoning_content\",\"content\":\"thinking\"}")
                        (list :provider-item :seq 5 :time 4001012163 :wire-json
                              "not json")))))
      (assert (= 3 (length items)))
      (assert (eq :user (getf (first items) :kind)))
      (assert (equal "hi there" (getf (first items) :text)))
      (assert (eq :agent (getf (second items) :kind)))
      (assert (equal "hello" (getf (second items) :text)))
      (assert (eq :tool (getf (third items) :kind)))
        (assert (equal "files · search" (getf (third items) :text)))
    (format t "~&all self-tests passed.~%")
    t))
