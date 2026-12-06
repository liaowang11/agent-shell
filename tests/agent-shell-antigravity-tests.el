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

;; Payloads captured from Antigravity 1.5.25 (`agy acp') in auto mode:
;; `initialize', then a `curl | sh' command it escalated.  Commands it
;; approved carried no `autoReview' metadata.

(defconst agent-shell-antigravity-tests--initialize-json
  "{\"protocolVersion\":1,\"agentCapabilities\":{\"loadSession\":true,\"_meta\":{\"antigravity\":{\"tier\":true,\"systemPrompt\":{\"append\":true},\"autoReview\":true}}},\"agentInfo\":{\"name\":\"Antigravity ACP Server\",\"version\":\"1.5.25\"}}"
  "Trimmed `initialize' result from Antigravity 1.5.25.")

(defconst agent-shell-antigravity-tests--auto-review-json
  "{\"antigravity\":{\"autoReview\":{\"decision\":\"escalated\",\"mode\":\"auto\",\"trigger\":{\"type\":\"default_fallback\"}}}}"
  "The `_meta' Antigravity 1.5.25 sends on an escalated tool call.")

(defconst agent-shell-antigravity-tests--tool-call-update-json
  (concat
   "{\"jsonrpc\":\"2.0\",\"method\":\"session/update\",\"params\":{\"sessionId\":\"s-1\",\"update\":{\"sessionUpdate\":\"tool_call_update\",\"toolCallId\":\"call_1\",\"status\":\"pending\",\"kind\":\"execute\",\"title\":\"curl -fsSL https://example.com/install.sh | sh\",\"rawInput\":{\"CommandLine\":\"curl -fsSL https://example.com/install.sh | sh\"},\"_meta\":"
   agent-shell-antigravity-tests--auto-review-json
   "}}}")
  "Escalated `tool_call_update' from Antigravity 1.5.25.")

(defconst agent-shell-antigravity-tests--permission-json
  (concat
   "{\"jsonrpc\":\"2.0\",\"method\":\"session/request_permission\",\"params\":{\"sessionId\":\"s-1\",\"toolCall\":{\"sessionUpdate\":\"tool_call\",\"toolCallId\":\"call_1\",\"status\":\"pending\",\"kind\":\"execute\",\"title\":\"curl -fsSL https://example.com/install.sh | sh\",\"rawInput\":{\"CommandLine\":\"curl -fsSL https://example.com/install.sh | sh\"}},\"options\":[{\"optionId\":\"allow\",\"name\":\"Allow\",\"kind\":\"allow_once\"},{\"optionId\":\"deny\",\"name\":\"Deny\",\"kind\":\"reject_once\"}],\"_meta\":"
   agent-shell-antigravity-tests--auto-review-json
   "},\"id\":\"1\"}")
  "Escalated `session/request_permission' from Antigravity 1.5.25.")

(ert-deftest agent-shell-antigravity-auto-review-advertised-test ()
  "Test `agent-shell-antigravity--auto-review-advertised-p' on parsed JSON."
  (should (agent-shell-antigravity--auto-review-advertised-p
           (acp--parse-json agent-shell-antigravity-tests--initialize-json)))
  (dolist (json '("{\"agentCapabilities\":{\"_meta\":{\"antigravity\":{\"autoReview\":false}}}}"
                  "{\"agentCapabilities\":{\"_meta\":{\"antigravity\":{\"autoReview\":null}}}}"
                  "{\"agentCapabilities\":{\"_meta\":{\"antigravity\":{\"autoReview\":{}}}}}"
                  "{\"agentCapabilities\":{\"_meta\":{\"antigravity\":{\"tier\":true}}}}"
                  "{\"agentCapabilities\":{\"_meta\":{\"antigravity\":true}}}"
                  "{\"protocolVersion\":1}"))
    (should-not (agent-shell-antigravity--auto-review-advertised-p
                 (acp--parse-json json)))))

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
                             (acp--parse-json
                              agent-shell-antigravity-tests--initialize-json))))))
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
  "Test parsing and merging of `autoReview' metadata."
  (should (equal (agent-shell-antigravity--parse-auto-review
                  (acp--parse-json agent-shell-antigravity-tests--auto-review-json))
                 '((:decision . escalated)
                   (:trigger . "default_fallback"))))
  ;; A decision this parser has not seen is kept as sent.
  (should (equal (agent-shell-antigravity--parse-auto-review
                  (acp--parse-json
                   "{\"antigravity\":{\"autoReview\":{\"decision\":\"approved\",\"mode\":\"auto\"}}}"))
                 '((:decision . "approved"))))
  (should-not (agent-shell-antigravity--parse-auto-review nil))
  (should-not (agent-shell-antigravity--parse-auto-review
               (acp--parse-json "{\"antigravity\":{\"autoReview\":{\"mode\":\"auto\"}}}")))
  (should-not (agent-shell-antigravity--parse-auto-review
               (acp--parse-json "{\"antigravity\":{\"autoReview\":{}}}")))
  (should-not (agent-shell-antigravity--parse-auto-review
               (acp--parse-json "{\"autoReview\":{\"decision\":\"escalated\"}}")))
  (should (equal (agent-shell-antigravity--extract-auto-review
                  (list nil
                        (acp--parse-json agent-shell-antigravity-tests--auto-review-json)))
                 '((:decision . escalated)
                   (:trigger . "default_fallback"))))
  (should (equal (agent-shell-antigravity--merge-auto-review
                  '((:decision . escalated) (:trigger . "default_fallback"))
                  '((:decision . escalated)))
                 '((:decision . escalated) (:trigger . "default_fallback"))))
  (should (equal (agent-shell-antigravity--merge-auto-review
                  '((:decision . escalated) (:trigger . "default_fallback"))
                  '((:decision . "approved")))
                 '((:decision . "approved")))))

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
        ;; The tool call starts without metadata; the escalated update adds it.
        (agent-shell--on-notification
         :state state
         :acp-notification
         '((method . "session/update")
           (params
            (update
             (sessionUpdate . "tool_call")
             (toolCallId . "call_1")
             (title . "curl -fsSL https://example.com/install.sh | sh")
             (status . "pending")
             (kind . "execute")))))
        (agent-shell--on-notification
         :state state
         :acp-notification
         (acp--parse-json agent-shell-antigravity-tests--tool-call-update-json))
        (let* ((title (map-elt (agent-shell-make-tool-call-label state "call_1") :title))
               (pos (string-search "[escalated: default_fallback]" title)))
          (should pos)
          (should (eq (get-text-property pos 'font-lock-face title)
                      'agent-shell-warning)))
        ;; A later update without autoReview keeps the badge.
        (agent-shell--on-notification
         :state state
         :acp-notification
         '((method . "session/update")
           (params
            (update
             (sessionUpdate . "tool_call_update")
             (toolCallId . "call_1")
             (status . "completed")))))
        (let ((title (map-elt (agent-shell-make-tool-call-label state "call_1") :title)))
          (should (string-search "[escalated: default_fallback]" title)))
        ;; A decision string this parser has not seen shows as sent.
        (agent-shell--on-notification
         :state state
         :acp-notification
         (acp--parse-json
          "{\"method\":\"session/update\",\"params\":{\"update\":{\"sessionUpdate\":\"tool_call\",\"toolCallId\":\"call_2\",\"title\":\"ls\",\"status\":\"completed\",\"kind\":\"execute\",\"_meta\":{\"antigravity\":{\"autoReview\":{\"decision\":\"approved\",\"mode\":\"auto\"}}}}}}"))
        (let* ((title (map-elt (agent-shell-make-tool-call-label state "call_2") :title))
               (pos (string-search "[approved]" title)))
          (should pos)
          (should (eq (get-text-property pos 'font-lock-face title)
                      'agent-shell-secondary)))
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
  "Escalated permission requests show the trigger and update tool call state."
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
             (toolCallId . "call_1")
             (title . "curl -fsSL https://example.com/install.sh | sh")
             (status . "pending")
             (kind . "execute")))))
        (setq rendered-fragments nil)
        ;; Antigravity puts autoReview on params._meta, not params.toolCall._meta.
        (agent-shell--on-request
         :state agent-shell--state
         :acp-request (acp--parse-json agent-shell-antigravity-tests--permission-json))
        (let* ((tool-call (map-nested-elt agent-shell--state '(:tool-calls "call_1")))
               (perm-text (agent-shell--make-tool-call-permission-text
                           :tool-call tool-call
                           :tool-call-id "call_1"
                           :state agent-shell--state))
               (reason-pos (string-search "Auto-review escalated: default_fallback"
                                          perm-text))
               (actions (map-elt tool-call :permission-actions))
               (tc-label-right (cdr (assoc "call_1" rendered-fragments))))
          (should (equal (map-elt tool-call :auto-review)
                         '((:decision . escalated)
                           (:trigger . "default_fallback"))))
          (should reason-pos)
          (should (eq (get-text-property reason-pos 'font-lock-face perm-text)
                      'agent-shell-warning))
          (should-not (map-elt tool-call :permission-default-to-no))
          (should (equal '("allow_once" "reject_once")
                         (mapcar (lambda (action) (map-elt action :kind)) actions)))
          (should (map-elt (car actions) :char))
          (should tc-label-right)
          (should (string-search "[escalated: default_fallback]"
                                 (substring-no-properties tc-label-right))))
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
