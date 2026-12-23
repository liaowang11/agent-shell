;;; agent-shell-air-tests.el --- Tests for AIR extension features -*- lexical-binding: t; -*-

;;; Commentary:

;; claude-agent-acp gates these on the client naming them (see
;; `agent-shell--air-client-capabilities-meta').  Payloads copy the wire
;; shapes of its air-extension.ts.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'agent-shell)

(ert-deftest agent-shell-air-names-what-it-renders-test ()
  "Every feature handled here is asked for."
  (let ((named (map-nested-elt (agent-shell--air-client-capabilities-meta)
                               '(jetbrains air capabilities))))
    (dolist (feature '("diffPatch" "recommendedValue" "agentFileChangeReport"
                       "sessionWriterGuard"))
      (should (seq-contains-p named feature)))))


;;; diffPatch

(defun agent-shell-air-tests--patch-item (text)
  "Return the diff content block claude-agent-acp sends for the patch TEXT."
  `((type . "diff") (path . "/src/a.el") (oldText . "") (newText . "")
    (_meta (jetbrains (air (version . 1)
                           (diffPatch (version . 1) (format . "git_patch")
                                      (text . ,text)))))))

(defconst agent-shell-air-tests--patch
  "diff --git a/src/a.el b/src/a.el
--- a/src/a.el
+++ b/src/a.el
@@ -29,3 +29,2 @@
 one
-two
 three
@@ -179 +178,2 @@
 ten
+eleven
"
  "A patch of two hunks.")

(ert-deftest agent-shell-air-diff-patch-becomes-hunks-test ()
  "A patch is read in place of its placeholder texts."
  (should (equal (agent-shell--make-diff-infos
                  :acp-tool-call
                  `((content . [,(agent-shell-air-tests--patch-item
                                  agent-shell-air-tests--patch)])))
                 '(((:old . "one\ntwo\nthree\n") (:new . "one\nthree\n")
                    (:file . "/src/a.el") (:line . 29) (:new-line . 29))
                   ((:old . "ten\n") (:new . "ten\neleven\n")
                    (:file . "/src/a.el") (:line . 179) (:new-line . 178))))))

(ert-deftest agent-shell-air-diff-patch-shows-file-lines-test ()
  "Hunks show the file's own line numbers, under one header and title."
  (let* ((diffs (agent-shell--make-diff-infos
                 :acp-tool-call
                 `((content . [,(agent-shell-air-tests--patch-item
                                 agent-shell-air-tests--patch)]))))
         (text (substring-no-properties (agent-shell--format-diffs-as-text diffs))))
    (should (string-search "@@ -29,3 +29,2 @@" text))
    (should (string-search "@@ -179 +178,2 @@" text))
    (should (= 1 (cl-count ?╭ text)))
    (should (equal (agent-shell--diffs-title diffs) "a.el"))
    (should (equal (agent-shell--diffs-title
                    (cons '((:old . "") (:new . "x") (:file . "/b.el")) diffs))
                   "2 files"))))

(ert-deftest agent-shell-air-unreadable-diff-patch-shows-nothing-test ()
  "The empty placeholders are never shown as if the file was emptied."
  (should-not (agent-shell--make-diff-infos
               :acp-tool-call
               `((content . [,(agent-shell-air-tests--patch-item
                               "GIT binary patch\nliteral 3\n")])))))


;;; recommendedValue

(ert-deftest agent-shell-air-recommended-value-is-labelled-test ()
  "Only the value the agent recommends says so, wherever values are offered."
  (let* ((option (agent-shell--normalize-config-option
                  '((id . "model") (name . "Model") (category . "model")
                    (type . "select") (currentValue . "haiku")
                    (options . [((value . "opus") (name . "Opus"))
                                ((value . "haiku") (name . "Haiku"))])
                    (_meta (jetbrains (air (version . 1) (recommendedValue . "opus")))))))
         (models (agent-shell--config-option-as-models option)))
    (should (equal (mapcar #'car (agent-shell--config-option-value-choices option))
                   '("Opus (recommended)" "Haiku")))
    (should (equal (mapcar #'agent-shell--config-option-value-display-name models)
                   '("Opus (recommended)" "Haiku")))
    ;; The name itself is untouched: the header shows it.
    (should (equal (mapcar (lambda (model) (map-elt model :name)) models)
                   '("Opus" "Haiku")))))


;;; agentFileChangeReport

(defun agent-shell-air-tests--file-report (id &rest fields)
  "Return a `session/update' reporting on request ID with FIELDS."
  `((method . "session/update")
    (params (sessionId . "s1")
            (update (sessionUpdate . "session_info_update")
                    (_meta (jetbrains
                            (air (version . 1)
                                 (agentFileChangeReport
                                  (version . 1) (requestId . ,id) ,@fields))))))))

(ert-deftest agent-shell-air-file-report-emits-files-changed-test ()
  "A turn's report is one `files-changed' event, for that turn only."
  (with-temp-buffer
    (let* ((state (list (cons :buffer (current-buffer))
                        (cons :supports-file-change-report t)
                        (cons :file-change-request-id nil)
                        (cons :request-count 2)
                        (cons :last-activity-time nil)
                        (cons :last-entry-type nil)
                        (cons :active-requests '(((:method . "session/prompt"))))))
           (request (agent-shell--with-file-change-request
                     state '((:method . "session/prompt")
                             (:params (sessionId . "s1") (prompt . [])))))
           (asked (map-nested-elt request '(:params _meta jetbrains air
                                                    agentFileChangeReportRequest)))
           (id (map-elt asked 'requestId))
           (reported '((status . "reported") (paths . ["/src/a.el" "/src/b.el"])
                       (declaredComplete . :false) (truncated . :false)))
           (events nil))
      (should (equal (map-elt asked 'version) 1))
      (should (stringp id))
      (should (equal (map-nested-elt request '(:params sessionId)) "s1"))
      (cl-letf (((symbol-function 'agent-shell--state) (lambda () state))
                ((symbol-function 'agent-shell--emit-event)
                 (lambda (&rest args) (push args events))))
        (agent-shell--on-notification
         :state state
         :acp-notification (apply #'agent-shell-air-tests--file-report "older" reported))
        (should-not events)
        (dotimes (_ 2)
          (agent-shell--on-notification
           :state state
           :acp-notification (apply #'agent-shell-air-tests--file-report id reported)))
        (should (equal events
                       '((:event files-changed
                          :data ((:paths . ("/src/a.el" "/src/b.el"))
                                 (:complete . nil)
                                 (:truncated . nil))))))))))

(ert-deftest agent-shell-air-file-report-silent-when-unavailable-test ()
  "A report that knows nothing, or no changes, is no event."
  (with-temp-buffer
    (let ((state (list (cons :buffer (current-buffer))
                       (cons :file-change-request-id nil)))
          (events 0))
      (cl-letf (((symbol-function 'agent-shell--emit-event)
                 (lambda (&rest _) (cl-incf events))))
        (dolist (report '(((status . "unavailable"))
                          ((status . "reported") (paths . []))
                          ((status . "reported") (paths . ["/a"]))))
          (setf (map-elt state :file-change-request-id) "r1")
          (agent-shell--note-file-changes state (cons '(requestId . "r1") report))))
      (should (= events 1)))))

(ert-deftest agent-shell-air-file-report-asked-only-when-supported-test ()
  "Other agents get the prompt request unchanged."
  (let ((request '((:method . "session/prompt") (:params (sessionId . "s1")))))
    (should (equal (agent-shell--with-file-change-request
                    (list (cons :supports-file-change-report nil)) request)
                   request))))


;;; sessionWriterGuard

(defconst agent-shell-air-tests--held
  '((code . -32600)
    (message . "This Claude session is in use by another Claude process.")
    (data (reason . "thread_active_writer")
          (held (entrypoint . "cli") (status . "busy"))))
  "The refusal of a session another process writes.")

(defun agent-shell-air-tests--restore (answers &optional deadline)
  "Restore a session whose agent gives ANSWERS in turn, until DEADLINE.
Return (OUTCOME . REQUESTS-SENT).  Each answer is an error, or t."
  (with-temp-buffer
    (let ((state (list (cons :client 'client)))
          (sent 0)
          (outcome nil))
      (cl-letf (((symbol-function 'agent-shell--state) (lambda () state))
                ((symbol-function 'run-at-time)
                 (lambda (_time _repeat function &rest args) (apply function args)))
                ((symbol-function 'agent-shell--send-request)
                 (lambda (&rest args)
                   (cl-incf sent)
                   (let ((answer (pop answers)))
                     (if (eq answer t)
                         (funcall (plist-get args :on-success) '((ok . t)))
                       (funcall (plist-get args :on-failure) answer nil))))))
        (agent-shell--send-restore-request
         :request '((:method . "session/resume"))
         :deadline deadline
         :on-success (lambda (_) (setq outcome 'restored))
         :on-failure (lambda (acp-error _) (setq outcome (map-elt acp-error 'code)))))
      (cons outcome sent))))

(ert-deftest agent-shell-air-restore-waits-for-the-old-agent-test ()
  "Reloading a shell waits for the agent it replaces to let go."
  (should (equal (agent-shell-air-tests--restore
                  (list agent-shell-air-tests--held agent-shell-air-tests--held t))
                 '(restored . 3))))

(ert-deftest agent-shell-air-restore-gives-up-on-a-held-session-test ()
  "A session that stays held fails, and any other error does at once."
  (should (equal (agent-shell-air-tests--restore
                  (list agent-shell-air-tests--held t) (- (float-time) 1))
                 '(-32600 . 1)))
  (should (equal (agent-shell-air-tests--restore
                  (list '((code . -32002) (message . "Not found")) t))
                 '(-32002 . 1)))
  (should-not (agent-shell--session-held-p '((code . -32603) (data . "text")))))


;;; contextCompaction

(ert-deftest agent-shell-air-compaction-facts-test ()
  "A compaction's title tells what the agent reports about it."
  (dolist (case '((((trigger . "automatic") (preTokens . 180000)
                    (postTokens . 42000) (durationMs . 5300))
                   . "Compact conversation: automatic, 180k → 42k tokens, 5s")
                  (((trigger . "manual") (preTokens . 180000))
                   . "Compact conversation: manual, from 180k tokens")
                  (nil . "Compact conversation")))
    (should (equal (map-nested-elt
                    (agent-shell--compaction-as-tool-call
                     (list (cons :tool-calls nil) (cons :compaction-summaries nil))
                     `((sessionUpdate . "compaction_update") (compactionId . "c1")
                       (status . "completed")
                       ,@(when (car case)
                           `((_meta (jetbrains (air (version . 1)
                                                    (contextCompaction ,@(car case)))))))))
                    '(params update title))
                   (cdr case)))))

(provide 'agent-shell-air-tests)
;;; agent-shell-air-tests.el ends here
