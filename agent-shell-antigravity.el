;;; agent-shell-antigravity.el --- Antigravity agent configurations -*- lexical-binding: t; -*-

;; Copyright (C) 2026 tycho garen <garen@tychoish.com>

;; This package is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.

;; This package is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:
;;
;; This file includes Google Antigravity-specific configurations.
;;
;; Antigravity's CLI ("agy") includes an ACP server via "agy acp".
;; See https://antigravity.google/docs/ide/extensions/acp
;;

;;; Code:

(eval-when-compile
  (require 'cl-lib))
(require 'map)
(require 'seq)
(require 'shell-maker)
(require 'acp)

(declare-function agent-shell--indent-string "agent-shell")
(declare-function agent-shell-welcome-message "agent-shell")
(declare-function agent-shell--make-acp-client "agent-shell")
(declare-function agent-shell-make-agent-config "agent-shell")
(autoload 'agent-shell-make-agent-config "agent-shell")
(declare-function agent-shell--dwim "agent-shell")

(defcustom agent-shell-antigravity-acp-command
  '("agy" "acp")
  "Command and parameters for the Antigravity ACP server.

The first element is the command name, and the rest are command
parameters.  Set the command to an absolute path if \"agy\" isn't on
variable `exec-path'."
  :type '(repeat string)
  :group 'agent-shell)

(defcustom agent-shell-antigravity-environment
  nil
  "Environment variables for the Antigravity ACP server.

This should be a list of environment variables to be used when
starting the Antigravity agent process.

A value given as a function is resolved each time the agent starts,
rather than when this variable is set.  See
`agent-shell-make-environment-variables'."
  :type '(repeat (choice (string :tag "NAME=VALUE")
                         (cons :tag "Resolved at agent start"
                               (string :tag "Name")
                               (function :tag "Value function"))))
  :group 'agent-shell)

(cl-defun agent-shell-antigravity-make-authentication (&key login api-key business agent-platform none)
  "Create Antigravity authentication configuration.

LOGIN when non-nil indicates to use Google account (oauth-personal)
authentication.
API-KEY is the Gemini API key string or function that returns it.
BUSINESS when non-nil indicates to use Gemini Enterprise (oauth-business)
authentication.
AGENT-PLATFORM when non-nil indicates to use Gemini Enterprise Agent
Platform authentication.
NONE when non-nil indicates no authentication method is used (when
authentication is managed externally).

Only one of LOGIN, API-KEY, BUSINESS, AGENT-PLATFORM, or NONE
should be provided."
  (when (> (seq-count #'identity (list login api-key business agent-platform none)) 1)
    (error "Cannot specify multiple authentication methods - choose one"))
  (cond
   (api-key `((:api-key . ,api-key)))
   (business `((:business . t)))
   (agent-platform `((:agent-platform . t)))
   (none `((:none . t)))
   (t `((:login . t)))))

(defcustom agent-shell-antigravity-authentication
  (agent-shell-antigravity-make-authentication :login t)
  "Configuration for Antigravity authentication.

For login-based authentication (default, Google account):

  (setq agent-shell-antigravity-authentication
        (agent-shell-antigravity-make-authentication :login t))

For API key (string):

  (setq agent-shell-antigravity-authentication
        (agent-shell-antigravity-make-authentication :api-key \"your-key\"))

For API key (function):

  (setq agent-shell-antigravity-authentication
        (agent-shell-antigravity-make-authentication :api-key (lambda () ...)))

For Gemini Enterprise (business) authentication:

  (setq agent-shell-antigravity-authentication
        (agent-shell-antigravity-make-authentication :business t))

For Gemini Enterprise Agent Platform authentication:

  (setq agent-shell-antigravity-authentication
        (agent-shell-antigravity-make-authentication :agent-platform t))

For no authentication (when managed externally):

  (setq agent-shell-antigravity-authentication
        (agent-shell-antigravity-make-authentication :none t))"
  :type 'alist
  :group 'agent-shell)

(defun agent-shell-antigravity-key ()
  "Get the Gemini API key."
  (cond ((stringp (map-elt agent-shell-antigravity-authentication :api-key))
         (map-elt agent-shell-antigravity-authentication :api-key))
        ((functionp (map-elt agent-shell-antigravity-authentication :api-key))
         (condition-case _err
             (funcall (map-elt agent-shell-antigravity-authentication :api-key))
           (error
            (error "Gemini API key not found.  Check out `agent-shell-antigravity-authentication'"))))
        (t
         nil)))

(defcustom agent-shell-antigravity-default-config-options
  nil
  "Default Antigravity config options, applied at session start.

An alist of (OPTION . VALUE).  Both are the ids listed under
\"Available config options\" when starting a new shell, so whatever
Antigravity advertises can be set here without further `agent-shell'
changes.  OPTION also accepts the ACP category names (\"model\",
\"mode\") for options carrying one.

For example:

  (setq agent-shell-antigravity-default-config-options
        \\='((\"model\" . \"gemini-2.5-pro\")
          (\"mode\" . \"auto\")))

Options are applied in the order listed.  An option or value
Antigravity does not offer is reported and skipped."
  :type '(alist :key-type string :value-type string)
  :group 'agent-shell)

(defun agent-shell-antigravity-make-agent-config ()
  "Create an Antigravity agent configuration.

Returns an agent configuration alist using `agent-shell-make-agent-config'."
  (agent-shell-make-agent-config
   :identifier 'antigravity
   :mode-line-name "Antigravity"
   :buffer-name "Antigravity"
   :shell-prompt "Antigravity> "
   :shell-prompt-regexp "Antigravity> "
   :welcome-function #'agent-shell-antigravity--welcome-message
   :icon-name "antigravity.png"
   :needs-authentication (not (map-elt agent-shell-antigravity-authentication :none))
   :authenticate-request-maker #'agent-shell-antigravity--authenticate-request
   :client-maker (lambda (buffer)
                   (agent-shell-antigravity-make-client :buffer buffer))
   :default-config-options (lambda () agent-shell-antigravity-default-config-options)
   :install-instructions "See https://antigravity.google/docs/ide/extensions/acp for installation."))

(defun agent-shell-antigravity--authenticate-request ()
  "Return the `authenticate' request for the configured method.

Method resolution follows `agent-shell-antigravity-authentication'."
  ;; TODO: Save authentication methods from initialization and resolve
  ;; :method-id to :method which came from the agent.
  (cond ((map-elt agent-shell-antigravity-authentication :api-key)
         (acp-make-authenticate-request
          :method-id "gemini-api-key"
          :method '((id . "gemini-api-key")
                    (name . "Gemini API key")
                    (description . "Use an API key with Gemini Developer API"))))
        ((map-elt agent-shell-antigravity-authentication :business)
         (acp-make-authenticate-request
          :method-id "oauth-business"
          :method '((id . "oauth-business")
                    (name . "Log in with Gemini Enterprise")
                    (description . "Log in with your Gemini Enterprise account"))))
        ((map-elt agent-shell-antigravity-authentication :agent-platform)
         (acp-make-authenticate-request
          :method-id "agent-platform"
          :method '((id . "agent-platform")
                    (name . "Gemini Enterprise Agent Platform")
                    (description . "Use Gemini Enterprise Agent Platform (formerly Vertex AI)"))))
        ((map-elt agent-shell-antigravity-authentication :none)
         nil)
        (t
         (acp-make-authenticate-request
          :method-id "oauth-personal"
          :method '((id . "oauth-personal")
                    (name . "Log in with Google")
                    (description . "Log in with your Google account"))))))

;;;###autoload
(defun agent-shell-antigravity-start-agent ()
  "Start an interactive Antigravity agent shell."
  (interactive)
  (agent-shell--dwim :config (agent-shell-antigravity-make-agent-config)
                     :new-shell t))

(cl-defun agent-shell-antigravity-make-client (&key buffer)
  "Create an Antigravity ACP client with BUFFER as context.

Uses `agent-shell-antigravity-authentication' for authentication configuration."
  (unless buffer
    (error "Missing required argument: :buffer"))
  (agent-shell--make-acp-client :command (car agent-shell-antigravity-acp-command)
                                :command-params (cdr agent-shell-antigravity-acp-command)
                                :environment-variables (append (when-let* ((api-key (agent-shell-antigravity-key)))
                                                                 (list (format "GEMINI_API_KEY=%s" api-key)))
                                                               agent-shell-antigravity-environment)
                                :context-buffer buffer))

(defun agent-shell-antigravity--welcome-message (config)
  "Return Antigravity ASCII art using `shell-maker' CONFIG."
  (let ((art (agent-shell--indent-string 4 (agent-shell-antigravity--ascii-art)))
        (message (agent-shell-welcome-message config)))
    (concat "\n\n"
            art
            "\n\n"
            message)))

(defun agent-shell-antigravity--ascii-art ()
  "Antigravity ASCII art."
  (let* ((is-dark (eq (frame-parameter nil 'background-mode) 'dark))
         (text (string-trim "
 █████╗ ███╗   ██╗████████╗██╗
██╔══██╗████╗  ██║╚══██╔══╝██║
███████║██╔██╗ ██║   ██║   ██║
██╔══██║██║╚██╗██║   ██║   ██║
██║  ██║██║ ╚████║   ██║   ██║
╚═╝  ╚═╝╚═╝  ╚═══╝   ╚═╝   ╚═╝
 ██████╗ ██████╗  █████╗ ██╗   ██╗██╗████████╗██╗   ██╗
██╔════╝ ██╔══██╗██╔══██╗██║   ██║██║╚══██╔══╝╚██╗ ██╔╝
██║  ███╗██████╔╝███████║██║   ██║██║   ██║    ╚████╔╝
██║   ██║██╔══██╗██╔══██║╚██╗ ██╔╝██║   ██║     ╚██╔╝
╚██████╔╝██║  ██║██║  ██║ ╚████╔╝ ██║   ██║      ██║
 ╚═════╝ ╚═╝  ╚═╝╚═╝  ╚═╝  ╚═══╝  ╚═╝   ╚═╝      ╚═╝
" "\n")))
    (propertize text 'font-lock-face (if is-dark
                                         '(:foreground "#8E75FF" :inherit fixed-pitch)
                                       '(:foreground "#5B3FD9" :inherit fixed-pitch)))))

(defun agent-shell-antigravity--auto-review-advertised-p (acp-response)
  "Return non-nil if ACP-RESPONSE advertises `autoReview' capability.

Checks `agentCapabilities._meta.antigravity.autoReview' in the
`initialize' response.

  (agent-shell-antigravity--auto-review-advertised-p
   \\='((agentCapabilities (_meta (antigravity (autoReview . t))))))
  ;; => t"
  (when-let* ((antigravity (map-nested-elt acp-response '(agentCapabilities _meta antigravity)))
              ((listp antigravity))
              (pair (assq 'autoReview antigravity)))
    (not (memq (cdr pair) '(:false :null)))))

(defun agent-shell-antigravity--non-empty-string (value)
  "Return trimmed VALUE when it is a non-empty string, else nil.

  (agent-shell-antigravity--non-empty-string \"  safe-read  \")
  ;; => \"safe-read\""
  (when (stringp value)
    (let ((trimmed (string-trim value)))
      (unless (string-empty-p trimmed)
        trimmed))))

(defun agent-shell-antigravity--meta-auto-review (meta)
  "Return the raw `autoReview' payload from META, if present.

Checks `antigravity.autoReview' first and falls back to `autoReview'.

  (agent-shell-antigravity--meta-auto-review
   \\='((antigravity (autoReview (decision . \"escalated\")))))
  ;; => ((decision . \"escalated\"))"
  (when (listp meta)
    (or (map-nested-elt meta '(antigravity autoReview))
        (map-elt meta 'autoReview))))

(defun agent-shell-antigravity--parse-auto-review-decision (raw)
  "Parse the auto-review decision from RAW alist.

Returns `auto-approved', `escalated', or nil.

  (agent-shell-antigravity--parse-auto-review-decision
   \\='((decision . \"auto_approved\")))
  ;; => auto-approved"
  (let ((value (or (map-elt raw 'decision)
                   (map-elt raw 'outcome)
                   (map-elt raw 'status)
                   (map-elt raw 'verdict)
                   (map-elt raw 'action))))
    (cond
     ((stringp value)
      (pcase (downcase (string-trim value))
        ((or "auto_approved" "auto-approved" "autoapproved" "approved" "allow")
         'auto-approved)
        ((or "escalated" "escalate" "ask" "review" "needs_review" "require_review" "prompt")
         'escalated)))
     ((eq (map-elt raw 'escalated) t) 'escalated)
     ((eq (map-elt raw 'autoApproved) t) 'auto-approved)
     ((eq (map-elt raw 'autoApproved) :false) 'escalated)
     ((eq (map-elt raw 'escalated) :false) 'auto-approved))))

(defun agent-shell-antigravity--parse-auto-review (raw &optional default-decision)
  "Parse RAW `autoReview' alist into an internal alist.

Returns an alist with any of `:decision', `:trigger', and `:reason', or
nil if no recognized fields are present.  An explicit trigger without a
decision defaults to `escalated'; otherwise, when DEFAULT-DECISION is
non-nil and a reason is present without an explicit decision,
DEFAULT-DECISION is used.

  (agent-shell-antigravity--parse-auto-review
   \\='((decision . \"escalated\") (trigger . \"shell-exec\")))
  ;; => ((:decision . escalated) (:trigger . \"shell-exec\"))"
  (when (and (listp raw) (consp (car-safe raw)))
    (let* ((trigger (agent-shell-antigravity--non-empty-string
                     (or (map-elt raw 'trigger)
                         (map-elt raw 'escalationTrigger))))
           (reason (agent-shell-antigravity--non-empty-string
                    (or (map-elt raw 'reason)
                        (map-elt raw 'explanation)
                        (map-elt raw 'message)
                        (map-elt raw 'summary))))
           (decision (or (agent-shell-antigravity--parse-auto-review-decision raw)
                         (when trigger 'escalated)
                         (when (and default-decision reason)
                           default-decision))))
      (delq nil
            (list (when decision (cons :decision decision))
                  (when trigger (cons :trigger trigger))
                  (when reason (cons :reason reason)))))))

(defun agent-shell-antigravity--merge-auto-review (existing incoming)
  "Merge EXISTING and INCOMING parsed `autoReview' alists.

Non-nil fields in INCOMING override EXISTING while preserving any
earlier fields not present in INCOMING.

  (agent-shell-antigravity--merge-auto-review
   \\='((:decision . escalated) (:trigger . \"network\"))
   \\='((:decision . auto-approved)))
  ;; => ((:decision . auto-approved) (:trigger . \"network\"))"
  (cond ((not existing) incoming)
        ((not incoming) existing)
        (t
         (delq nil
               (mapcar (lambda (key)
                         (when-let* ((val (or (map-elt incoming key)
                                              (map-elt existing key))))
                           (cons key val)))
                       '(:decision :trigger :reason))))))

(defun agent-shell-antigravity--extract-auto-review (metas &optional default-decision)
  "Extract and merge `autoReview' metadata across METAS.

METAS is a list of `_meta' alists ordered from lowest to highest
precedence.  DEFAULT-DECISION is passed to
`agent-shell-antigravity--parse-auto-review'.

  (agent-shell-antigravity--extract-auto-review
   (list \\='((antigravity (autoReview (trigger . \"shell\"))))
         \\='((antigravity (autoReview (reason . \"Needs check\")))))
   \\='escalated)
  ;; => ((:decision . escalated) (:trigger . \"shell\") (:reason . \"Needs check\"))"
  (seq-reduce (lambda (acc meta)
                (if-let* ((raw (agent-shell-antigravity--meta-auto-review meta))
                          (parsed (agent-shell-antigravity--parse-auto-review
                                   raw default-decision)))
                    (agent-shell-antigravity--merge-auto-review acc parsed)
                  acc))
              metas
              nil))

(defun agent-shell-antigravity--format-auto-review-badge (auto-review)
  "Format AUTO-REVIEW as a propertized badge for tool-call labels.

Returns nil when AUTO-REVIEW has no recognized decision.

  (substring-no-properties
   (agent-shell-antigravity--format-auto-review-badge
    \\='((:decision . escalated) (:trigger . \"shell-command\"))))
  ;; => \"[escalated: shell-command]\""
  (pcase (map-elt auto-review :decision)
    ('auto-approved
     (propertize "[auto-approved]" 'font-lock-face 'agent-shell-secondary))
    ('escalated
     (propertize (if-let* ((trigger (map-elt auto-review :trigger)))
                     (format "[escalated: %s]" trigger)
                   "[escalated]")
                 'font-lock-face 'agent-shell-warning))))

(defun agent-shell-antigravity--format-auto-review-reason (auto-review)
  "Format AUTO-REVIEW as a reason string for permission dialogs.

Returns nil when AUTO-REVIEW carries neither a trigger nor a reason.

  (agent-shell-antigravity--format-auto-review-reason
   \\='((:trigger . \"shell\") (:reason . \"Deletes files\")))
  ;; => \"Auto-review (shell): Deletes files\""
  (let ((trigger (map-elt auto-review :trigger))
        (reason (map-elt auto-review :reason)))
    (cond
     ((and trigger reason)
      (format "Auto-review (%s): %s" trigger reason))
     (reason
      (format "Auto-review: %s" reason))
     (trigger
      (format "Auto-review: %s" trigger)))))

(provide 'agent-shell-antigravity)

;;; agent-shell-antigravity.el ends here
