;;; agent-shell-antigravity-tests.el --- Tests for Antigravity -*- lexical-binding: t; -*-

(require 'ert)
(require 'agent-shell)
(require 'agent-shell-antigravity)

;;; Code:

(ert-deftest agent-shell-antigravity-default-config-options-test ()
  "Test that Antigravity config exposes default config options."
  (let ((default-config-options-fn
         (map-elt (agent-shell-antigravity-make-agent-config) :default-config-options)))

    (let ((agent-shell-antigravity-default-config-options nil))
      (should (null (funcall default-config-options-fn))))

    (let ((agent-shell-antigravity-default-config-options
           '(("model" . "gemini-2.5-pro")
             ("mode" . "auto"))))
      (should (equal (funcall default-config-options-fn)
                     '(("model" . "gemini-2.5-pro")
                       ("mode" . "auto")))))))

(ert-deftest agent-shell-antigravity-auto-review-advertised-test ()
  "Test `agent-shell-antigravity--auto-review-advertised-p' on initialize responses."
  (should (agent-shell-antigravity--auto-review-advertised-p
           '((agentCapabilities (_meta (antigravity (autoReview . t)))))))
  (should (agent-shell-antigravity--auto-review-advertised-p
           '((agentCapabilities (_meta (antigravity (autoReview)))))))
  (should (agent-shell-antigravity--auto-review-advertised-p
           '((agentCapabilities (_meta (antigravity (autoReview (version . 1))))))))
  (should-not (agent-shell-antigravity--auto-review-advertised-p
               '((agentCapabilities (_meta (antigravity (autoReview . :false)))))))
  (should-not (agent-shell-antigravity--auto-review-advertised-p
               '((agentCapabilities (_meta (antigravity (autoReview . :null)))))))
  (should-not (agent-shell-antigravity--auto-review-advertised-p
               '((agentCapabilities (_meta (antigravity (otherCap . t)))))))
  (should-not (agent-shell-antigravity--auto-review-advertised-p
               '((agentCapabilities (_meta (antigravity . t))))))
  (should-not (agent-shell-antigravity--auto-review-advertised-p
               '((protocolVersion . 1)))))

(ert-deftest agent-shell-antigravity-handshake-auto-review-capability-test ()
  "Test `agent-shell--initiate-handshake' records and renders `autoReview'."
  (with-temp-buffer
    (let ((agent-shell--state (agent-shell--make-state :buffer (current-buffer)))
          (rendered-capabilities nil))
      (cl-letf (((symbol-function 'agent-shell--update-bootstrapping-fragment)
                 (cl-function
                  (lambda (&key block-id body &allow-other-keys)
                    (when (equal block-id "agent_capabilities")
                      (setq rendered-capabilities body)))))
                ((symbol-function 'agent-shell--emit-event) #'ignore)
                ((symbol-function 'agent-shell--send-request)
                 (cl-function
                  (lambda (&key on-success &allow-other-keys)
                    (funcall on-success
                             '((protocolVersion . 1)
                               (agentCapabilities
                                (loadSession . t)
                                (_meta (antigravity (autoReview . t))))))))))
        (agent-shell--initiate-handshake
         :shell-buffer (current-buffer)
         :on-initiated #'ignore))
      (should (eq (map-elt agent-shell--state :supports-auto-review) t))
      (should (string-match-p "auto review" (substring-no-properties rendered-capabilities)))))
  (with-temp-buffer
    (let ((agent-shell--state (agent-shell--make-state :buffer (current-buffer)))
          (rendered-capabilities nil))
      (cl-letf (((symbol-function 'agent-shell--update-bootstrapping-fragment)
                 (cl-function
                  (lambda (&key block-id body &allow-other-keys)
                    (when (equal block-id "agent_capabilities")
                      (setq rendered-capabilities body)))))
                ((symbol-function 'agent-shell--emit-event) #'ignore)
                ((symbol-function 'agent-shell--send-request)
                 (cl-function
                  (lambda (&key on-success &allow-other-keys)
                    (funcall on-success
                             '((protocolVersion . 1)
                               (agentCapabilities (loadSession . t))))))))
        (agent-shell--initiate-handshake
         :shell-buffer (current-buffer)
         :on-initiated #'ignore))
      (should-not (map-elt agent-shell--state :supports-auto-review))
      (should-not (string-match-p "auto review" (substring-no-properties rendered-capabilities))))))

(ert-deftest agent-shell-antigravity-parse-and-merge-auto-review-test ()
  "Test parsing, extraction, and merging of `autoReview' metadata."
  (should (equal (agent-shell-antigravity--parse-auto-review
                  '((decision . "auto_approved")
                    (trigger . "safe-read")
                    (reason . "Workspace read allowed.")))
                 '((:decision . auto-approved)
                   (:trigger . "safe-read")
                   (:reason . "Workspace read allowed."))))
  (should (equal (agent-shell-antigravity--parse-auto-review
                  '((outcome . "ask")
                    (escalationTrigger . "destructive-command")
                    (explanation . "Needs confirmation.")))
                 '((:decision . escalated)
                   (:trigger . "destructive-command")
                   (:reason . "Needs confirmation."))))
  (should (equal (agent-shell-antigravity--parse-auto-review
                  '((autoApproved . t)))
                 '((:decision . auto-approved))))
  (should (equal (agent-shell-antigravity--parse-auto-review
                  '((escalated . t)
                    (message . "Outside workspace.")))
                 '((:decision . escalated)
                   (:reason . "Outside workspace."))))
  (should (equal (agent-shell-antigravity--parse-auto-review
                  '((trigger . "outside-workspace")))
                 '((:decision . escalated)
                   (:trigger . "outside-workspace"))))
  (should (equal (agent-shell-antigravity--parse-auto-review
                  '((trigger . "shell-exec")
                    (reason . "Runs rm"))
                  'escalated)
                 '((:decision . escalated)
                   (:trigger . "shell-exec")
                   (:reason . "Runs rm"))))
  (should-not (agent-shell-antigravity--parse-auto-review nil))
  (should-not (agent-shell-antigravity--parse-auto-review '((unknown . "value"))))
  (should (equal (agent-shell-antigravity--extract-auto-review
                  (list '((antigravity (autoReview (decision . "escalated")
                                                   (trigger . "tool-call-trigger"))))
                        '((antigravity (autoReview (reason . "Params reason.")))))
                  'escalated)
                 '((:decision . escalated)
                   (:trigger . "tool-call-trigger")
                   (:reason . "Params reason."))))
  (should (equal (agent-shell-antigravity--merge-auto-review
                  '((:decision . escalated)
                    (:trigger . "network")
                    (:reason . "External host"))
                  '((:decision . auto-approved)))
                 '((:decision . auto-approved)
                   (:trigger . "network")
                   (:reason . "External host")))))

(ert-deftest agent-shell-antigravity-tool-call-auto-review-badge-test ()
  "Tool calls with `autoReview' metadata display status badges in their label."
  (let ((agent-shell-status-kind-label-function
         #'agent-shell--plain-colored-status-kind-label))
    (cl-letf (((symbol-function 'agent-shell--active-requests-p)
               (lambda (_state) t))
              ((symbol-function 'agent-shell--cancel-idle-timer) #'ignore)
              ((symbol-function 'agent-shell--emit-event) #'ignore)
              ((symbol-function 'agent-shell--append-transcript) #'ignore)
              ((symbol-function 'agent-shell--delete-fragment) #'ignore)
              ((symbol-function 'agent-shell--update-fragment) #'ignore))
      (let ((state (agent-shell--make-state :buffer (current-buffer))))
        (map-put! state :last-entry-type "agent_message_chunk")
        ;; Auto-approved tool call
        (agent-shell--on-notification
         :state state
         :acp-notification
         '((method . "session/update")
           (params
            (update
             (sessionUpdate . "tool_call")
             (toolCallId . "tc-auto")
             (title . "Read README.org")
             (status . "completed")
             (kind . "read")
             (_meta (antigravity (autoReview (decision . "auto_approved"))))))))
        (let* ((title (map-elt (agent-shell-make-tool-call-label state "tc-auto") :title))
               (pos (string-search "[auto-approved]" title)))
          (should pos)
          (should (eq (get-text-property pos 'font-lock-face title)
                      'agent-shell-secondary)))
        ;; Escalated with trigger
        (agent-shell--on-notification
         :state state
         :acp-notification
         '((method . "session/update")
           (params
            (update
             (sessionUpdate . "tool_call")
             (toolCallId . "tc-esc")
             (title . "Run command")
             (status . "pending")
             (kind . "execute")
             (_meta (antigravity (autoReview (decision . "escalated")
                                             (trigger . "shell-command"))))))))
        (let* ((title (map-elt (agent-shell-make-tool-call-label state "tc-esc") :title))
               (pos (string-search "[escalated: shell-command]" title)))
          (should pos)
          (should (eq (get-text-property pos 'font-lock-face title)
                      'agent-shell-warning)))
        ;; Subsequent tool_call_update without autoReview preserves badge
        (agent-shell--on-notification
         :state state
         :acp-notification
         '((method . "session/update")
           (params
            (update
             (sessionUpdate . "tool_call_update")
             (toolCallId . "tc-esc")
             (status . "completed")))))
        (let ((title (map-elt (agent-shell-make-tool-call-label state "tc-esc") :title)))
          (should (string-search "[escalated: shell-command]" title)))
        ;; Escalated without trigger
        (agent-shell--on-notification
         :state state
         :acp-notification
         '((method . "session/update")
           (params
            (update
             (sessionUpdate . "tool_call")
             (toolCallId . "tc-esc-no-trig")
             (title . "Edit file.el")
             (status . "pending")
             (kind . "edit")
             (_meta (antigravity (autoReview (decision . "escalated"))))))))
        (let* ((title (map-elt (agent-shell-make-tool-call-label state "tc-esc-no-trig") :title))
               (pos (string-search "[escalated]" title)))
          (should pos)
          (should (eq (get-text-property pos 'font-lock-face title)
                      'agent-shell-warning)))
        ;; Absent autoReview leaves title unchanged
        (agent-shell--on-notification
         :state state
         :acp-notification
         '((method . "session/update")
           (params
            (update
             (sessionUpdate . "tool_call")
             (toolCallId . "tc-plain")
             (title . "file.el")
             (status . "completed")
             (kind . "read")))))
        (should (equal (substring-no-properties
                        (map-elt (agent-shell-make-tool-call-label state "tc-plain") :title))
                       "file.el"))))))

(ert-deftest agent-shell-antigravity-permission-request-auto-review-test ()
  "Permission requests with `autoReview' show the reason and update tool call state."
  (with-temp-buffer
    (let ((agent-shell--state (agent-shell--make-state :buffer (current-buffer)))
          (rendered-fragments nil))
      (cl-letf (((symbol-function 'agent-shell--state)
                 (lambda () agent-shell--state))
                ((symbol-function 'agent-shell--active-requests-p)
                 (lambda (_state) t))
                ((symbol-function 'agent-shell--cancel-idle-timer) #'ignore)
                ((symbol-function 'agent-shell--emit-event) #'ignore)
                ((symbol-function 'agent-shell--update-fragment)
                 (cl-function
                  (lambda (&key block-id label-right &allow-other-keys)
                    (push (cons block-id label-right) rendered-fragments)))))
        ;; Prior tool_call rendered without autoReview (has :group-id)
        (agent-shell--on-notification
         :state agent-shell--state
         :acp-notification
         '((method . "session/update")
           (params
            (update
             (sessionUpdate . "tool_call")
             (toolCallId . "tc-1")
             (title . "Delete temp files")
             (status . "pending")
             (kind . "execute")))))
        (setq rendered-fragments nil)
        ;; Permission request arrives with autoReview on params._meta
        (agent-shell--on-request
         :state agent-shell--state
         :acp-request
         '((id . "req-1")
           (method . "session/request_permission")
           (params
            (toolCall (toolCallId . "tc-1")
                      (title . "Delete temp files")
                      (status . "pending")
                      (kind . "execute"))
            (options . [((kind . "allow_once")
                         (name . "Allow")
                         (optionId . "allow"))
                        ((kind . "reject_once")
                         (name . "Deny")
                         (optionId . "reject"))])
            (_meta (antigravity (autoReview (decision . "escalated")
                                            (trigger . "destructive-command")
                                            (reason . "Command deletes files outside build dir.")))))))
        (let* ((tool-call (map-nested-elt agent-shell--state '(:tool-calls "tc-1")))
               (perm-text (agent-shell--make-tool-call-permission-text
                           :tool-call tool-call
                           :tool-call-id "tc-1"
                           :state agent-shell--state))
               (reason-pos (string-search
                            "Auto-review (destructive-command): Command deletes files outside build dir."
                            perm-text))
               (actions (map-elt tool-call :permission-actions))
               (tc-label-right (cdr (assoc "tc-1" rendered-fragments))))
          (should (equal (map-elt tool-call :auto-review)
                         '((:decision . escalated)
                           (:trigger . "destructive-command")
                           (:reason . "Command deletes files outside build dir."))))
          (should reason-pos)
          (should (eq (get-text-property reason-pos 'font-lock-face perm-text)
                      'agent-shell-warning))
          (should-not (map-elt tool-call :permission-default-to-no))
          (should (equal '("allow_once" "reject_once")
                         (mapcar (lambda (action) (map-elt action :kind)) actions)))
          (should (map-elt (car actions) :char))
          (should tc-label-right)
          (should (string-search "[escalated: destructive-command]"
                                 (substring-no-properties tc-label-right))))
        ;; Also test params.toolCall._meta + params._meta merging and absent autoReview
        (setq rendered-fragments nil)
        (agent-shell--on-request
         :state agent-shell--state
         :acp-request
         '((id . "req-2")
           (method . "session/request_permission")
           (params
            (toolCall (toolCallId . "tc-2")
                      (title . "Write file")
                      (status . "pending")
                      (kind . "edit")
                      (_meta (antigravity (autoReview (trigger . "outside-workspace")))))
            (options . [((kind . "allow_once")
                         (name . "Allow")
                         (optionId . "allow"))])
            (_meta (antigravity (autoReview (reason . "Target path is outside project.")))))))
        (let* ((tool-call (map-nested-elt agent-shell--state '(:tool-calls "tc-2")))
               (perm-text (agent-shell--make-tool-call-permission-text
                           :tool-call tool-call
                           :tool-call-id "tc-2"
                           :state agent-shell--state)))
          (should (equal (map-elt tool-call :auto-review)
                         '((:decision . escalated)
                           (:trigger . "outside-workspace")
                           (:reason . "Target path is outside project."))))
          (should (string-search
                   "Auto-review (outside-workspace): Target path is outside project."
                   perm-text)))
        ;; Request without autoReview keeps permission text clean and skips tool-call re-render
        (setq rendered-fragments nil)
        (agent-shell--on-notification
         :state agent-shell--state
         :acp-notification
         '((method . "session/update")
           (params
            (update
             (sessionUpdate . "tool_call")
             (toolCallId . "tc-plain")
             (title . "Plain tool")
             (status . "pending")
             (kind . "read")))))
        (setq rendered-fragments nil)
        (agent-shell--on-request
         :state agent-shell--state
         :acp-request
         '((id . "req-3")
           (method . "session/request_permission")
           (params
            (toolCall (toolCallId . "tc-plain")
                      (title . "Plain tool")
                      (status . "pending")
                      (kind . "read"))
            (options . [((kind . "allow_once")
                         (name . "Allow")
                         (optionId . "allow"))]))))
        (let* ((tool-call (map-nested-elt agent-shell--state '(:tool-calls "tc-plain")))
               (perm-text (agent-shell--make-tool-call-permission-text
                           :tool-call tool-call
                           :tool-call-id "tc-plain"
                           :state agent-shell--state)))
          (should-not (map-elt tool-call :auto-review))
          (should-not (string-search "Auto-review" perm-text))
          (should-not (assoc "tc-plain" rendered-fragments)))))))

(provide 'agent-shell-antigravity-tests)
;;; agent-shell-antigravity-tests.el ends here
