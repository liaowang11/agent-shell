;;; agent-shell.el --- Native agentic integrations for Claude Code, Gemini CLI, etc  -*- lexical-binding: t; -*-

;; Copyright (C) 2024 Alvaro Ramirez

;; Author: Alvaro Ramirez https://xenodium.com
;; URL: https://github.com/xenodium/agent-shell
;; Version: 1.1.21
;; Package-Requires: ((emacs "29.1") (shell-maker "0.98.9") (acp "0.22.1"))

(defconst agent-shell--version "1.1.21")

;; Minimum dependency versions, as declared in the `Package-Requires'
;; header above.  Package managers that resolve versions enforce the
;; header on install; those that only resolve dependency names (straight.el,
;; for one) leave `agent-shell--start' as the sole check, so keep these two
;; in sync with it.
(defconst agent-shell--shell-maker-minimum-version "0.98.9")

(defconst agent-shell--acp-minimum-version "0.22.1")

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
;; `agent-shell' offers a native `comint' shell experience to
;; interact with any agent powered by ACP (Agent Client Protocol).
;;
;; `agent-shell' currently provides access to Claude Code, Cursor,
;; CodeBuddy, Gemini CLI, Goose, Grok Build (xAI), Codex, OpenCode,
;; Qwen, and Auggie amongst other agents.
;;
;; This package depends on the `acp' package to provide the ACP layer
;; as per https://agentclientprotocol.com spec.
;;
;; Report issues at https://github.com/xenodium/agent-shell/issues
;;
;; ✨ Support this work https://github.com/sponsors/xenodium ✨

;;; Code:

(require 'acp)
(eval-when-compile
  (require 'cl-lib))
(require 'color)
(require 'agent-shell-work-buffer)
(require 'dired)
(require 'diff)
(require 'json)
(require 'mailcap)
(require 'map)
(require 'xref)
(require 'agent-shell-artist)
(require 'agent-shell-faces)
(require 'agent-shell-markdown)
(require 'agent-shell-antigravity)
(require 'agent-shell-anthropic)
(require 'agent-shell-auggie)
(require 'agent-shell-block-motion)
(require 'agent-shell-buffer-list)
(require 'agent-shell-buffer-name)
(require 'agent-shell-button)
(require 'agent-shell-chat-mode)
(require 'agent-shell-codebuddy)
(require 'agent-shell-cline)
(require 'agent-shell-command-code)
(require 'agent-shell-completion)
(require 'agent-shell-config)
(require 'agent-shell-cursor)
(require 'agent-shell-deepseek)
(require 'agent-shell-devcontainer)
(require 'agent-shell-devin)
(require 'agent-shell-diff)
(require 'agent-shell-dnd)
(require 'agent-shell-elicitation)
(require 'agent-shell-experimental)
(require 'agent-shell-fork)
(require 'agent-shell-droid)
(require 'agent-shell-github)
(require 'agent-shell-goal)
(require 'agent-shell-google)
(require 'agent-shell-goose)
(require 'agent-shell-heartbeat)
(require 'agent-shell-list-edit)
(require 'agent-shell-active-message)
(require 'agent-shell-hermes)
(require 'agent-shell-junie)
(require 'agent-shell-kimi)
(require 'agent-shell-kiro)
(require 'agent-shell-maki)
(require 'agent-shell-mistral)
(require 'agent-shell-omp)
(require 'agent-shell-openai)
(require 'agent-shell-openclaw)
(require 'agent-shell-opencode)
(require 'agent-shell-path)
(require 'agent-shell-pi)
(require 'agent-shell-project)
(require 'agent-shell-prompt)
(require 'agent-shell-prompt-queue)
(require 'agent-shell-prompt-suggestion)
(require 'agent-shell-qoder)
(require 'agent-shell-qwen)
(require 'agent-shell-rewind)
(require 'agent-shell-scroll)
(require 'agent-shell-session-restore)
(require 'agent-shell-styles)
(require 'agent-shell-subagents)
(require 'agent-shell-update)
(require 'agent-shell-usage)
(require 'agent-shell-worktree)
(require 'agent-shell-ui)
(require 'agent-shell-viewport)
(require 'agent-shell-xai)
(require 'image)
(require 'shell-maker)
(require 'svg nil :noerror)
(require 'transient)

;; Optional system sleep integration (available in Emacs 31.1+).
(declare-function system-sleep-block-sleep "system-sleep")
(declare-function system-sleep-unblock-sleep "system-sleep")

;; Optional flycheck integration (used in agent-shell--get-flycheck-error-context)
(declare-function flycheck-overlay-errors-at "flycheck" (pos))
(declare-function flycheck-error-pos "flycheck" (err))
(declare-function flycheck-error-end-line "flycheck" (err))
(declare-function flycheck-error-end-column "flycheck" (err))
(declare-function flycheck-error-level "flycheck" (err))
(declare-function flycheck-error-message "flycheck" (err))
(declare-function flycheck-error-line "flycheck" (err))
(declare-function flycheck-error-column "flycheck" (err))

;; Declare as special so byte-compilation doesn't turn `let' bindings into
;; lexical bindings (which would not affect `auto-insert' behavior).
(defvar auto-insert)


(defcustom agent-shell-permission-icon "⚠"
  "Icon displayed when shell commands require permission to execute.

You may use \"􀇾\" as an SF Symbol on macOS."
  :type 'string
  :group 'agent-shell)

(defcustom agent-shell-thought-process-icon "✶"
  "Icon displayed during the AI's thought process.

Displays a diamond instead on displays that cannot draw it.

Favour single width icons as they line \"Thinking\" up with the status
icons beside tool calls; wider ones, including most emoji and the SF
Symbols shift it right by the difference."
  :type 'string
  :group 'agent-shell)

(defun agent-shell--thought-process-icon ()
  "Return the thought process icon this display can draw, else nil.

Resolved per call rather than at load time: whether a character is
drawable depends on the frame, which may not exist yet when this file
loads (a daemon starting before its first graphical frame).  Falls back
to a diamond, drawn by most monospace fonts.

  (agent-shell--thought-process-icon)
  ;; => \"⚹\" where its font is available, \"◇\" otherwise"
  (when-let* ((icon agent-shell-thought-process-icon)
              ((not (string-empty-p icon))))
    (if (seq-every-p #'char-displayable-p (string-to-list icon))
        icon
      "◇")))

(defcustom agent-shell-thought-process-expand-by-default nil
  "Whether thought process sections should be expanded by default.

When nil (the default), thought process sections are collapsed.
When non-nil, thought process sections are expanded."
  :type 'boolean
  :group 'agent-shell)

(defcustom agent-shell-tool-use-expand-by-default nil
  "Whether tool use sections should be expanded by default.

When nil (the default), tool use sections are collapsed.
When non-nil, tool use sections are expanded."
  :type 'boolean
  :group 'agent-shell)

(defcustom agent-shell-activity-group-expand-by-default 'latest
  "When activity group sections should be expanded.

An activity group is a run of consecutive agent actions (tool calls,
and eventually thoughts) rendered under one collapsible header.

  nil      Groups start collapsed, showing only the header with its
           aggregated status and completed/total count.
  t        Groups show their members.
  `latest' The group the agent is currently working in shows its
           members, and collapses once the agent moves on to a new
           group or the turn ends.  Keeps the session tidy while
           still making the agent's current activity followable.

Individual members still follow `agent-shell-tool-use-expand-by-default'."
  :type '(choice (const :tag "Never (collapsed)" nil)
                 (const :tag "Always (expanded)" t)
                 (const :tag "While the agent is working in it" latest))
  :group 'agent-shell)

(defun agent-shell--activity-group-initial-expanded-p ()
  "Return non-nil when a newly created activity group starts expanded.

Both t and `latest' start expanded; `latest' collapses the group again
once the agent moves on (see `agent-shell--sync-activity-group-fold')."
  (and agent-shell-activity-group-expand-by-default t))

(defvar agent-shell-mode-hook nil
  "Hook run after an `agent-shell-mode' buffer is fully initialized.
Runs after the buffer-local state has been set up, so it is safe to
call `agent-shell-subscribe-to' from here.")

(defvar agent-shell-incoming-notification-functions nil
  "Abnormal hook to claim incoming ACP notifications.

Each function is called with an alist containing:

  :state            - The shell's state.
  :acp-notification - The notification, after the agent config's
                      `:notification-adapter' (if any) has run.

A function returning non-nil claims the notification: no further
functions run, and neither the agent config's `:notification-handler'
nor the built-in handling sees it.  Return nil for anything not fully
handled.

For example, to handle a custom notification:

  (add-hook \\='agent-shell-incoming-notification-functions
            (lambda (args)
              (when (equal (map-nested-elt args \\='(:acp-notification method))
                           \"_example/status\")
                (message \"%s\" (map-nested-elt
                                args \\='(:acp-notification params text)))
                t)))

Runs for every notification, the main session's included, so a claim
replaces all of its built-in rendering.")

(defvar agent-shell-incoming-request-functions nil
  "Abnormal hook to claim incoming ACP requests.

Each function is called with an alist containing:

  :state       - The shell's state.
  :acp-request - The request.

A function returning non-nil claims the request: no further functions
run, and the built-in handling (permission dialogs included) doesn't
see it.  The claiming function must then respond to the request, or
the agent waits on it indefinitely.  Return nil for anything not
fully handled.

For example, to answer a custom request:

  (add-hook \\='agent-shell-incoming-request-functions
            (lambda (args)
              (when (equal (map-nested-elt args \\='(:acp-request method))
                           \"_example/ask\")
                (acp-send-response
                 :client (map-nested-elt args \\='(:state :client))
                 :response `((:request-id . ,(map-nested-elt
                                              args \\='(:acp-request id)))
                             (:result . ((answer . \"yes\")))))
                t)))")

(defvar agent-shell-outgoing-request-decorator-functions nil
  "Abnormal hook to decorate outgoing ACP requests before they are sent.

Each function is called with an alist containing:

  :state       - The shell's state.
  :acp-request - The request alist (with :method, :params, etc.), as
                 decorated by the functions before it.

Each returns the (possibly modified) request, passed on to the next.
Returning nil leaves the request unchanged.  A function that signals
an error is reported and skipped.

For example, to advertise a client capability:

  (add-hook \\='agent-shell-outgoing-request-decorator-functions
            (lambda (args)
              (when (equal (map-nested-elt args \\='(:acp-request :method))
                           \"initialize\")
                ...)
              (map-elt args :acp-request)))

Runs for every outgoing request, before
`agent-shell-outgoing-request-decorator', which gets the last word.")

(defvar agent-shell-permission-responder-function nil
  "When non-nil, a function called before showing the permission prompt.

Return non-nil to indicate the request was handled (UI is skipped).
Return nil to fall back to the interactive permission dialog.

Called with an alist containing:

  :tool-call - the tool call alist with :title, :kind, :status,
               :permission-request-id, and optionally :diff
  :options   - enriched actions, each with :kind, :option-id,
               :label, :option, :char
  :respond   - function taking an option-id to respond programmatically

See `agent-shell-permission-allow-always' for a built-in handler
that auto-approves all requests.

Example -- auto-approve reads:

  (setq agent-shell-permission-responder-function
        (lambda (permission)
          (when-let* (((equal (map-elt (map-elt permission :tool-call) :kind)
                             \"read\"))
                      (choice (seq-find
                                (lambda (option)
                                  (equal (map-elt option :kind) \"allow_once\"))
                                (map-elt permission :options))))
            (funcall (map-elt permission :respond)
                     (map-elt choice :option-id))
            t)))")

(defun agent-shell-permission-allow-always (permission)
  "Auto-approve all PERMISSION requests.

Intended for use with `agent-shell-permission-responder-function'.

Example:

  (setq agent-shell-permission-responder-function
        #\\='agent-shell-permission-allow-always)"
  (when-let* ((choice (seq-find
                       (lambda (option) (equal (map-elt option :kind) "allow_once"))
                       (map-elt permission :options))))
    (funcall (map-elt permission :respond)
             (map-elt choice :option-id))
    t))

(defcustom agent-shell-user-message-expand-by-default nil
  "Whether user message sections should be expanded by default.

When nil (the default), user message sections are collapsed.
When non-nil, user message sections are expanded."
  :type 'boolean
  :group 'agent-shell)

(defcustom agent-shell-show-config-icons t
  "Whether to show icons in agent config selection."
  :type 'boolean
  :group 'agent-shell)

(defcustom agent-shell-path-resolver-function nil
  "Function for resolving remote paths on the local file-system, and vice versa.

Expects a function that takes the path as its single argument, and
returns the resolved path.  Set to nil to disable mapping."
  :type 'function
  :group 'agent-shell)

(defvaralias
  'agent-shell-container-command-runner
  'agent-shell-command-prefix)

(defcustom agent-shell-command-prefix nil
  "Prefix to apply when executing agent commands and shell commands.

Can be a list of strings or a function or lambda that takes a buffer and
returns a list of strings.

Example for static list of strings:
  \\='(\"devcontainer\" \"exec\" \"--workspace-folder\" \".\")

Example for a lambda:
  (lambda (buffer)
    (let ((config (agent-shell-get-config buffer)))
      (pcase (map-elt config :identifier)
        (\\='claude-code \\='(\"docker\" \"exec\" \"claude-dev\" \"--\"))
        (\\='gemini-cli \\='(\"docker\" \"exec\" \"gemini-dev\" \"--\"))
        (_ (error \"Unknown identifier\")))))"
  :type '(choice (repeat string) function)
  :group 'agent-shell)

(defcustom agent-shell-section-functions nil
  "Abnormal hook run after overlays are applied (experimental).
Called in `agent-shell--update-fragment' after all overlays
are applied.  Each function is called with a range alist containing:
  :block       - The block range with :start and :end positions
  :body        - The body range (if present)
  :label-left  - The left label range (if present)
  :label-right - The right label range (if present)
  :padding     - The padding range with :start and :end (if present)"
  :type 'hook
  :group 'agent-shell)

(defcustom agent-shell-notice-filter-function nil
  "Function to filter or transform notices before they are displayed.

Notices are errors and stderr output reported by the agent, shown
under the \"Notices\" section.

When nil, all notices are displayed unchanged.

Otherwise called with an alist containing:

  :text  The notice text, without its trailing newline.  Agent stderr
         is delivered one line per notice.

Return the text to display (possibly modified), or nil to drop the
notice.

For example, to drop idle-compaction notices:

  (setq agent-shell-notice-filter-function
        (lambda (notice)
          (unless (string-prefix-p \"[idle-compaction]\"
                                   (map-elt notice :text))
            (map-elt notice :text))))"
  :type '(choice (const :tag "Display all" nil) function)
  :group 'agent-shell)

(defcustom agent-shell-highlight-blocks t
  "Whether or not to highlight source blocks."
  :type 'boolean
  :group 'agent-shell)

(defvar agent-shell--stream-render-interval 0.05
  "Seconds to coalesce streamed message and thought chunks before rendering.

Batching avoids re-rendering a growing markdown body on every chunk.
Other fragment or plain text updates flush pending chunks first,
preserving their order.

Nil renders every chunk.")

(defcustom agent-shell-markdown-render-function
  #'agent-shell-markdown-replace-markup
  "Function called to render markdown in the current narrowed buffer.

The function accepts `&key render-images highlight-blocks complete
image-cache-directory' (use `&allow-other-keys' to tolerate keys a
renderer ignores) and is expected to render markdown in the
current buffer.  COMPLETE marks a render nothing will be
appended to, so a renderer holding markup back while it could
still grow can settle it (see
`agent-shell--render-deferred-markup').

Callers narrow the buffer to the target span
\(for example, a fragment body or label) before calling, so the function can
scan the whole accessible portion.

One implementation ships with agent-shell:

  - `agent-shell-markdown-replace-markup' (default): in-place
    renderer that rewrites markup characters into propertized text
    (no overlays).  Faster on streaming workloads by rewriting
    buffer.

Set to a custom function to plug in a different renderer; the
function should accept `&key render-images highlight-blocks
image-cache-directory &allow-other-keys'."
  :type 'function
  :group 'agent-shell)

(cl-defun agent-shell--render-markdown
    (&key (render-images t) (highlight-blocks agent-shell-highlight-blocks)
          (external-renderers t) complete)
  "Render markdown in the current narrowed buffer.

Dispatches to `agent-shell-markdown-render-function', forwarding
RENDER-IMAGES and HIGHLIGHT-BLOCKS.  HIGHLIGHT-BLOCKS defaults to
the current value of `agent-shell-highlight-blocks' so most call
sites can omit it; RENDER-IMAGES defaults to t, override with nil
on label spans where images shouldn't appear.

COMPLETE marks a render nothing will be appended to, so markup the
streaming passes hold back renders now (see
`agent-shell--render-deferred-markup').  Left nil while streaming.

EXTERNAL-RENDERERS defaults to t.  Pass nil on single-line label
spans to suppress `agent-shell-markdown-render-functions'.  Those
renderers (e.g. a LaTeX-math package) draw images, which labels
already opt out of via RENDER-IMAGES, and the render-function
contract gives them no way to tell UI chrome from agent prose.
The hook is bound to nil rather than emptied selectively: nil also
drops the t marker a buffer-local hook value uses to run global
members, so neither local nor global renderers run.

Passes agent-shell's own cache directory as the renderer's remote-image
cache so downloaded images share `agent-shell-cache-dir'."
  (let ((agent-shell-markdown-render-functions
         (when external-renderers
           agent-shell-markdown-render-functions)))
    (funcall agent-shell-markdown-render-function
             :render-images render-images
             :highlight-blocks highlight-blocks
             :complete complete
             :image-cache-directory (agent-shell-cache-dir "content"))))

(defun agent-shell--render-deferred-markup ()
  "Render markup the streaming passes held back, the turn being over.

An image whose markup ends the text rendered so far is left raw: a
`{width=...}' block may still be streaming in behind it, and rendering
before it lands would strand those attributes as literal text (see
`agent-shell-markdown--image-attributes-pending-p').  Likewise a list
item, table row, blockquote line or header on the last line, whose
newline has not arrived, as the rest of its line may still be on its
way.  A response ending in any of these never gets that following
chunk, so its markup stays raw until a render marked complete comes
along.

Re-renders, as complete, every fragment body still holding raw image
markup or ending in a raw list item or table row.  Other bodies are
left untouched, so a turn ending in prose costs one scan.

Collapsed bodies are re-rendered too, unlike while streaming, where
they are skipped because expanding one renders it.  That later render
is not marked complete, so skipping them here would leave an image
ending a folded tool call raw for good.

For example, a body left as \"Here it is\\n\\n![plot](/tmp/plot.png)\"
ends up showing the image, one ending in \"- Last item\" shows its
bullet, while a body of prose is untouched."
  (save-excursion
    (goto-char (point-min))
    (let ((inhibit-read-only t)
          (buffer-undo-list t)
          (regexp (agent-shell-markdown--link-markup-regexp :as-image? t))
          (match nil))
      (while (setq match (text-property-search-forward
                          'agent-shell-ui-section 'body #'eq))
        (save-restriction
          (narrow-to-region (prop-match-beginning match)
                            (prop-match-end match))
          (agent-shell--render-held-back-markup regexp)))))
  ;; Rendering can resize text above the prompt, shifting any unsubmitted
  ;; input away from the undo entries recorded for it.
  (when (agent-shell--live-input-prompt-p comint-last-prompt)
    (agent-shell--reset-undo-history)))

(defun agent-shell--render-held-back-markup (&optional image-regexp)
  "Render the narrowed fragment body as complete if it holds back markup.

A body is re-rendered when it holds raw image markup or ends in a raw
list item, table row, blockquote line or header (see
`agent-shell--render-deferred-markup').  Other bodies are left
untouched.  IMAGE-REGEXP, when given, is the image markup regexp, so a
buffer-wide pass builds it once rather than per body."
  (let ((regexp (or image-regexp
                    (agent-shell-markdown--link-markup-regexp :as-image? t))))
    (when (or (save-excursion
                (goto-char (point-min))
                (re-search-forward regexp nil t))
              ;; A list item whose newline never arrived.
              (save-excursion
                (goto-char (point-max))
                (beginning-of-line)
                (and (looking-at
                      agent-shell-markdown--list-item-last-line-regexp)
                     (not (get-text-property
                           (point) 'agent-shell-markdown-list-rendered))
                     (not (agent-shell-markdown--rendered-list-marker-p
                           (match-beginning 2) (match-end 2)))))
              ;; A blockquote line or header whose newline never
              ;; arrived.  A rendered header has lost its `#'s.
              (save-excursion
                (goto-char (point-max))
                (beginning-of-line)
                (or (and (looking-at-p
                          agent-shell-markdown--blockquote-last-line-regexp)
                         (not (get-text-property
                               (point) 'agent-shell-markdown-frozen)))
                    (looking-at-p
                     agent-shell-markdown--header-last-line-regexp)))
              ;; A table row whose newline never arrived, either
              ;; a whole raw row or the rest of a rendered one.
              (save-excursion
                (goto-char (point-max))
                (beginning-of-line)
                (or (looking-at-p agent-shell-markdown--table-line-regexp)
                    (and (get-text-property
                          (point) 'agent-shell-markdown-table-source)
                         (not (get-text-property
                               (1- (point-max))
                               'agent-shell-markdown-table-source))))))
      (agent-shell--render-markdown-body :complete t))))

(defun agent-shell--settle-open-message (state &optional block-id)
  "Render the markup STATE's open message held back, unless it is BLOCK-ID.

The open message is the dispatching session's last streamed agent
message.  Streaming holds back markup ending it (a list item on the
last line, say) until more of it arrives.  Once the session moves on
to a thought, a tool call, a plan or another message, none will, yet
the turn may run on long after: render that markup now rather than at
the turn's end (see `agent-shell--render-deferred-markup').

Renders where the message did: a native subagent's own buffer, or
the shell and its viewport."
  (when-let* ((open (map-elt (agent-shell--activity-group-session-state state)
                             :open-message))
              ((not (equal (map-elt open :block-id) block-id)))
              (qualified-id (format "%s-%s"
                                    (map-elt open :namespace-id)
                                    (map-elt open :block-id))))
    (agent-shell--activity-group-set-session-fields state (cons :open-message nil))
    ;; Its last chunks may still be batched.  Flush only those: a batch
    ;; for whatever superseded it waits for its own turn.
    (when (equal (map-elt (map-elt state :stream-render-pending) :block-id)
                 (map-elt open :block-id))
      (agent-shell--flush-stream-render state))
    (dolist (buffer (if-let* ((session-key (agent-shell--activity-group-session-key))
                              ((not (eq session-key :root))))
                        (list (agent-shell-subagents--buffer
                               :state state :session-id session-key))
                      (list (map-elt state :buffer)
                            (when-let* ((shell-buffer (map-elt state :buffer))
                                        ((buffer-live-p shell-buffer))
                                        (viewport-buffer (agent-shell-viewport--buffer
                                                          :shell-buffer shell-buffer
                                                          :existing-only t))
                                        ((with-current-buffer viewport-buffer
                                           (derived-mode-p 'agent-shell-viewport-view-mode))))
                              viewport-buffer))))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (save-excursion
            (goto-char (point-max))
            (when-let* ((block
                         ;; The message was just streamed into, so its
                         ;; block is normally cached; a search walks every
                         ;; interval its chunks left (issue #757).
                         (if-let* ((cached (agent-shell-ui--cached-block qualified-id)))
                             (cons (marker-position (map-elt cached :start))
                                   (marker-position (map-elt cached :end)))
                           (when-let* ((match (text-property-search-backward
                                               'agent-shell-ui-state qualified-id
                                               (lambda (id ui-state)
                                                 (equal (map-elt ui-state :qualified-id)
                                                        id)))))
                             (cons (prop-match-beginning match)
                                   (prop-match-end match)))))
                        (body (agent-shell-ui--body-range (car block) (cdr block))))
              (save-restriction
                (narrow-to-region (map-elt body :start) (map-elt body :end))
                (let ((inhibit-read-only t)
                      (buffer-undo-list t))
                  (agent-shell--render-held-back-markup)))
              ;; Rendering can resize text above the prompt, shifting any
              ;; unsubmitted input away from the undo entries recorded for it.
              (when (agent-shell--live-input-prompt-p comint-last-prompt)
                (agent-shell--reset-undo-history)))))))))

(cl-defun agent-shell--render-markdown-body (&key (render-images t) complete)
  "Render the narrowed body region as markdown, keeping its tail hidden.

The render rewrites body chars and can leave the region's trailing
newlines visible (e.g. a fenced block's bottom padding), dropping the
trailing-whitespace `invisible' marking applied on insert.  A block
inserted below then counts those newlines as separation and skips its
own padding, so collapsing this body later swallows the only newlines
before the next block's header, joining both headers on one line.
Re-hide the tail to restore the invariant.  RENDER-IMAGES and COMPLETE
as in `agent-shell--render-markdown'."
  (agent-shell--render-markdown :render-images render-images :complete complete)
  (agent-shell-ui--apply-trailing-whitespace-invisible (point-min) (point-max)))

(defcustom agent-shell-confirm-interrupt t
  "Whether to prompt for confirmation before interrupting.

When non-nil (the default), `agent-shell-interrupt' and related
commands ask \"Interrupt?\" via `y-or-n-p' before cancelling the
in-progress request.  Set to nil to interrupt immediately without
prompting."
  :type 'boolean
  :group 'agent-shell)

(defun agent-shell-interrupt-confirmed-p ()
  "Prompt the user to confirm an interrupt and return non-nil if confirmed.
When `agent-shell-confirm-interrupt' is nil, skip the prompt and return t."
  (or (not agent-shell-confirm-interrupt)
      (y-or-n-p "Interrupt?")))

(defcustom agent-shell-context-sources '(files region error line)
  "Sources to consider when determining \\<agent-shell-mode-map>\\[agent-shell] automatic context.

Each element can be:
- A symbol: `files', `region', `error', or `line'
- A function: Should return context or nil.  Called with no arguments
  or, if it accepts one, with an alist:

    ((:shell-buffer . SHELL-BUFFER))

  SHELL-BUFFER is the shell the context is for, or nil if unknown.
  For example:

    (lambda (data)
      (format \"For %s\" (map-elt data :shell-buffer)))

Sources are checked in order until one returns non-nil."
  :type '(repeat (choice (const :tag "Buffer files" files)
                         (const :tag "Selected region" region)
                         (const :tag "Error at point" error)
                         (const :tag "Current line" line)
                         (function :tag "Custom function")))
  :group 'agent-shell)

(cl-defun agent-shell--make-acp-client (&key command
                                             command-params
                                             environment-variables
                                             context-buffer)
  "Create an ACP client.

COMMAND, COMMAND-PARAMS, ENVIRONMENT-VARIABLES, and CONTEXT-BUFFER are
passed through to `acp-make-client'."
  (let* ((full-command (append (list command) command-params))
         (wrapped-command (agent-shell--build-command-for-execution full-command)))
    (acp-make-client :command (car wrapped-command)
                     :command-params (cdr wrapped-command)
                     :environment-variables environment-variables
                     :context-buffer context-buffer
                     :outgoing-request-decorator (when context-buffer
                                                   (lambda (acp-request)
                                                     (agent-shell--decorate-outgoing-request
                                                      :shell-buffer context-buffer
                                                      :acp-request acp-request))))))

(cl-defun agent-shell--decorate-outgoing-request (&key shell-buffer acp-request)
  "Return ACP-REQUEST as decorated for SHELL-BUFFER.

Runs `agent-shell-outgoing-request-decorator-functions' (including
SHELL-BUFFER's local ones), then the shell's own decorator (see
`agent-shell-outgoing-request-decorator') last.  A decorator returning
nil or signalling an error leaves the request as it was.  For example,
with a hook function adding a `subagents' client capability:

  ((:method . \"initialize\")
   (:params (clientCapabilities (fs (readTextFile . t)))))
  => ((:method . \"initialize\")
      (:params (clientCapabilities (fs (readTextFile . t)) (subagents))))"
  (if (buffer-live-p shell-buffer)
      (with-current-buffer shell-buffer
        (let ((decorated-acp-request acp-request))
          (run-hook-wrapped 'agent-shell-outgoing-request-decorator-functions
                            (lambda (decorator)
                              (setq decorated-acp-request (agent-shell--apply-request-decorator
                                                           :decorator decorator
                                                           :args `((:state . ,agent-shell--state)
                                                                   (:acp-request . ,decorated-acp-request))))
                              ;; Keep going, so every decorator runs.
                              nil))
          (if-let* ((decorator (map-elt agent-shell--state :outgoing-request-decorator)))
              (agent-shell--apply-request-decorator
               :decorator (lambda (args)
                            (funcall decorator (map-elt args :acp-request)))
               :args `((:state . ,agent-shell--state)
                       (:acp-request . ,decorated-acp-request)))
            decorated-acp-request)))
    acp-request))

(cl-defun agent-shell--apply-request-decorator (&key decorator args)
  "Return the request DECORATOR makes of the :acp-request in ARGS.

ARGS is an alist with :state and :acp-request, which DECORATOR is
called with.  When DECORATOR returns nil or signals an error, the
:acp-request in ARGS is returned unchanged.  For example, with ARGS'
:acp-request being ((:method . \"initialize\")):

  DECORATOR returning ((:method . \"initialize\") (:id . 1))
  => ((:method . \"initialize\") (:id . 1))

  DECORATOR returning nil, or signalling an error
  => ((:method . \"initialize\"))"
  (condition-case err
      (or (funcall decorator args)
          (map-elt args :acp-request))
    (error
     (message "agent-shell: request decorator for %s errored: %S"
              (map-nested-elt args '(:acp-request :method)) err)
     (map-elt args :acp-request))))

(defcustom agent-shell-text-file-capabilities t
  "Whether agents are initialized with read/write text file capabilities.

See `acp-make-initialize-request' for details."
  :type 'boolean
  :group 'agent-shell)

(defcustom agent-shell-write-inhibit-minor-modes '(aggressive-indent-mode)
  "List of minor mode commands to inhibit during `fs/write_text_file' edits.

Each element is a minor mode command symbol, such as
`aggressive-indent-mode'.

Agent Shell disables any listed modes that are enabled in the target
buffer before applying `fs/write_text_file' edits, and then restores
them.

Modes whose variables are not buffer-local in the target buffer (for
example, globalized minor modes) are ignored."
  :type '(repeat symbol)
  :group 'agent-shell)

(defcustom agent-shell-display-action
  '(display-buffer-same-window)
  "Display action for agent shell buffers.
See `display-buffer' for the format of display actions."
  :type '(cons (repeat function) alist)
  :group 'agent-shell)

(defcustom agent-shell-file-display-action
  '((display-buffer-reuse-window display-buffer-same-window))
  "Display action for files opened from a link, image, or `@file' mention.

See `display-buffer' for the format of display actions: a list of
functions to try, optionally consed onto an alist of parameters.  The
default reuses a window already showing the file, else takes over the
current one.  To keep the conversation in view instead, open beside it:

  (setq agent-shell-file-display-action
        \\='(display-buffer-pop-up-window))

The window is selected either way, a link being followed to read what
it points at.  Binary files the operating system handles never reach
this: they open externally.

Note `agent-shell-diff-visit-file' ignores this.  It is a command the
user invokes, where replacing the current window is the usual
expectation."
  :type '(cons (repeat function) alist)
  :group 'agent-shell)

;; Injected rather than read directly: agent-shell-markdown.el knows
;; nothing of agent-shell.  Wrapped in a lambda so the setting is read
;; per call, leaving `setq' and let-binding it working.
(setq agent-shell-markdown-open-file-function
      (lambda (path)
        ;; Nil when the action showed nothing (`display-buffer-no-window'
        ;; with `allow-no-window'), which is a legal answer meaning "leave
        ;; point alone" rather than something to select.
        (when-let* ((window (display-buffer (find-file-noselect path)
                                            agent-shell-file-display-action)))
          (select-window window))))

(defcustom agent-shell-prefer-viewport-interaction nil
  "Non-nil makes `agent-shell' prefer viewport interaction over shell interaction.

For example, `agent-shell-send*' will insert text into the viewport
buffer instead of the shell buffer.  If no viewport buffer exists, one
will be created."
  :type 'boolean
  :group 'agent-shell)

(defcustom agent-shell-viewport-dismiss-on-send nil
  "Non-nil dismisses the viewport compose window after sending.

Enables a fire-and-forget workflow: `agent-shell-viewport-compose-send'
queues the composed prompt (or submits it when the shell is idle) and
then dismisses the compose window, restoring the previous window layout.
Prompts are sent without switching to watch the response."
  :type 'boolean
  :group 'agent-shell)
;; `agent-shell-prompt-compose' sets this buffer-locally in the viewport,
;; which transitions between major modes.  Make it permanent-local so
;; transitioning does not reset it.
(put 'agent-shell-viewport-dismiss-on-send 'permanent-local t)

(defcustom agent-shell-viewport-reply-style 'compose
  "How `agent-shell-viewport-reply' and `agent-shell-viewport-quote-reply' reply.

`compose' switches to the compose page, with the selected text, if
any, quoted in the draft.

`minibuffer' reads the reply from the minibuffer and appends it,
after the selected text as a block quote, to the parked draft.  The
start of that text is previewed above the prompt.  The page stays
shown, so several parts of a response can be replied to in turn and
sent together.  RET adds the reply to the draft; \\`C-c C-c' or
\\`M-RET' adds it and sends the draft, as the compose page's keys do.

\\<agent-shell-viewport-view-mode-map>A prefix argument on either command replies in the other style, so
\\[universal-argument] \\[agent-shell-viewport-reply] opens the compose page on the draft."
  :type '(choice (const :tag "Compose page" compose)
                 (const :tag "Minibuffer, appended to the draft" minibuffer))
  :group 'agent-shell)

(defcustom agent-shell-embed-file-size-limit 102400
  "Maximum file size in bytes for embedding with ContentBlock::Resource.
Files larger than this will use ContentBlock::ResourceLink instead.
Default is 100KB (102400 bytes)."
  :type 'integer
  :group 'agent-shell)

(defcustom agent-shell-header-style (if (display-graphic-p) 'graphical 'text)
  "Style for agent shell buffer headers.

Can be one of:

 \\='graphical: Display header with icon and styled text.
 \\='text: Display simple text-only header.
 nil: Display no header.
 A function: Called with a header model alist, returning the
   `header-line-format' to display (or nil for none).

The header model alist holds the header's inputs, including
:buffer-name, :icon-name, :model-name, :thought-level-name,
:mode-name, :project-name, :session-id, :session-title,
:context-indicator, :cost-indicator, :busy-indicator-frame,
:position, :status, :key-hints and :width.  Headers are cached
per model, so the function should rely on the model alone.

For example, a minimal header showing the agent and session title:

  (setq agent-shell-header-style
        (lambda (header-model)
          (concat \" \"
                  (propertize (map-elt header-model :buffer-name)
                              \='face \='agent-shell-buffer-name)
                  (when (map-elt header-model :session-title)
                    (concat \" ➤ \"
                            (propertize (map-elt header-model :session-title)
                                        \='face \='agent-shell-session-title)))
                  (map-elt header-model :busy-indicator-frame))))"
  :type '(choice (const :tag "Graphical" graphical)
                 (const :tag "Text only" text)
                 (const :tag "No header" nil)
                 (function :tag "Custom function"))
  :group 'agent-shell)

(defcustom agent-shell-show-session-id nil
  "Non-nil to display the session ID in the header and session selection.

When enabled, the session ID is shown after the directory path in the
header and as an additional column in the session selection prompt.
Only appears when a session is active."
  :type 'boolean
  :group 'agent-shell)

(defcustom agent-shell-show-session-model nil
  "Non-nil to display each session's model in session selection.

Only agents that report a per-session model (such as claude-agent-acp
with its session index) populate this column."
  :type 'boolean
  :group 'agent-shell)

(defcustom agent-shell-show-welcome-message t
  "Non-nil to show welcome message."
  :type 'boolean
  :group 'agent-shell)

(defcustom agent-shell-show-busy-indicator t
  "Non-nil to show the busy indicator animation in the header and mode line."
  :type 'boolean
  :group 'agent-shell)

(defcustom agent-shell-busy-indicator-frames 'wide
  "Frames for the busy indicator animation.
Can be a symbol selecting a predefined style, a list of frame strings,
a string shown as is, without animating, or a function returning any of
these (or nil to show nothing).  When providing custom frames, do not
include leading spaces as padding is added automatically.

A function takes no arguments and is called in the shell buffer on
every heartbeat tick, so keep it cheap.  For example, to show
\"(connecting)\" until the session starts, and \"(busy)\" after:

  (lambda ()
    (if (agent-shell-session-id) \"(busy)\" \"(connecting)\"))"
  :type '(choice (const :tag "Circle (blinks)" circle)
                 (const :tag "Wave (pulses up and down)" wave)
                 (const :tag "Dots Block (circular spin)" dots-block)
                 (const :tag "Dots Round (circular spin)" dots-round)
                 (const :tag "Wide (horizontal blocks)" wide)
                 (string :tag "Static text")
                 (repeat :tag "Custom frames" string)
                 (function :tag "Function"))
  :group 'agent-shell)

(defcustom agent-shell-inhibit-system-sleep t
  "Non-nil to keep the system awake while an agent is busy.

Long-running agent turns can outlast the system idle-sleep timeout,
suspending the machine (and the agent) before the turn completes.  When
non-nil, `agent-shell' blocks system idle sleep for the duration of each
turn and releases the block once the turn finishes, so the system is
only kept awake while there is work in progress.  The display is still
allowed to blank.

This relies on the `system-sleep' library introduced in Emacs 31.1 and
has no effect on earlier versions.  It does not prevent \"hard\" sleep
such as closing a laptop lid."
  :type 'boolean
  :group 'agent-shell)

(defcustom agent-shell-screenshot-command
  (if (eq system-type 'darwin)
      '("/usr/sbin/screencapture" "-i")
    ;; ImageMagick is common on Linux and many other *nix systems.
    '("/usr/bin/import"))
  "The program to use for capturing screenshots.

Assume screenshot file path will be appended to this list."
  :type '(repeat string)
  :group 'agent-shell)

(defcustom agent-shell-clipboard-image-handlers
  (list
   (list (cons :available-p (lambda ()
                              (when-let* ((targets (ignore-errors
                                                     (gui-get-selection 'CLIPBOARD 'TARGETS)))
                                          ((vectorp targets)))
                                (seq-contains-p targets 'image/png))))
         (cons :save (lambda (file-path)
                       (let ((coding-system-for-write 'no-conversion))
                         (write-region (or (gui-get-selection 'CLIPBOARD 'image/png)
                                           (error "No image/png in clipboard"))
                                       nil file-path nil 'silent)))))
   (list (cons :command "wl-paste")
         (cons :save (lambda (file-path)
                       (with-temp-buffer
                         (let* ((coding-system-for-read 'binary)
                                (exit-code (call-process "wl-paste" nil (list t nil) nil "--type" "image/png")))
                           (if (zerop exit-code)
                               (write-region nil nil file-path)
                             (error "Command wl-paste failed with exit code %d" exit-code)))))))
   (list (cons :command "pngpaste")
         (cons :save (lambda (file-path)
                       (let ((exit-code (call-process "pngpaste" nil nil nil file-path)))
                         (unless (zerop exit-code)
                           (error "Command pngpaste failed with exit code %d" exit-code))))))
   (list (cons :command "xclip")
         (cons :save (lambda (file-path)
                       (when-let* ((targets (and (eq (window-system) 'x)
                                                 (gui-get-selection 'CLIPBOARD 'TARGETS)))
                                   ((vectorp targets))
                                   ((not (seq-contains-p targets 'image/png))))
                         (error "No image/png in clipboard"))
                       (with-temp-buffer
                         (set-buffer-multibyte nil)
                         (let ((exit-code (call-process "xclip" nil t nil
                                                        "-selection" "clipboard"
                                                        "-t" "image/png" "-o")))
                           (unless (zerop exit-code)
                             (error "Command xclip failed with exit code %d" exit-code))
                           (write-region (point-min) (point-max) file-path nil 'silent))))))
   (list (cons :command "powershell")
         (cons :save (lambda (file-path)
                       (let ((exit-code (call-process "powershell" nil nil nil
                                                      "-Command"
                                                      (format "& {(Get-Clipboard -Format image).Save(%s)}"
                                                              (shell-quote-argument file-path)))))
                         (unless (zerop exit-code)
                           (error "Command powershell failed with exit code %d" exit-code)))))))
  "Handlers for saving clipboard images to a file.

Each handler is an alist with the following keys:

  :command      The executable name to look up via `executable-find'.
  :available-p  A function taking no arguments, returning non-nil if
                the handler can be used.  Takes precedence over :command.
  :save         A function taking FILE-PATH that saves the clipboard
                image there, signaling an error on failure.

Each handler needs either :command or :available-p.  The first
available handler is used.

By default, Emacs reads the image itself if it can get a PNG off the
clipboard, falling back to external utilities otherwise.

For example, to always use pngpaste on macOS:

  (add-to-list \='agent-shell-clipboard-image-handlers
               (list (cons :available-p
                           (lambda ()
                             (eq system-type \='darwin)))
                     (cons :save
                           (lambda (file-path)
                             (unless (zerop (call-process \"pngpaste\" nil nil nil
                                                          file-path))
                               (error \"Command pngpaste failed\"))))))"
  :type '(repeat (alist :key-type symbol :value-type sexp))
  :group 'agent-shell)

(defcustom agent-shell-buffer-name-format #'agent-shell-buffer-name-with-title
  "Format to use when generating agent shell buffer names.

Each element can be:
- With session title (the default): For example
  \\='Claude @ My Project: Fix flaky tests\\=' (see
  `agent-shell-buffer-name-with-title')
- Agent @ project: For example \\='Claude Agent @ My Project\\='
- Kebab case: For example \\='claude-agent @ my-project\\='
- A function: Called with agent name and project name.  It runs again
  with the shell buffer current whenever the session title or status
  changes, renaming the shell, so it may include
  `agent-shell-session-title' and `agent-shell-status'.  At creation it
  runs in a temporary buffer, before the shell exists.

For example, to name shells after their project, status and title:

  (setq agent-shell-buffer-name-format
        (lambda (_agent-name project-name)
          (if (derived-mode-p \\='agent-shell-mode)
              (string-trim
               (format \"%s [%s] %s\" project-name
                       (agent-shell-status)
                       (or (agent-shell-session-title) \"\")))
            project-name)))

A shell renamed by other means (for example, `rename-buffer') sets
this to `fixed' buffer-locally, so its name sticks."
  :type '(choice (const :tag "With session title" agent-shell-buffer-name-with-title)
                 (const :tag "Agent @ project" default)
                 (const :tag "Kebab case" kebab-case)
                 (function :tag "Custom format"))
  :group 'agent-shell)

;;;###autoload
(cl-defun agent-shell-make-agent-config (&key identifier
                                              mode-line-name welcome-function
                                              buffer-name shell-prompt shell-prompt-regexp
                                              client-maker
                                              launch-cookie-maker
                                              needs-authentication
                                              authenticate-request-maker
                                              default-model-id
                                              default-session-mode-id
                                              default-config-options
                                              session-meta
                                              system-prompt
                                              initialize-meta
                                              client-capabilities
                                              mcp-servers
                                              notification-adapter
                                              notification-handler
                                              icon-name
                                              install-instructions
                                              update-command)
  "Create an agent configuration alist.

Keyword arguments:
- IDENTIFIER: Symbol identifying agent type (e.g., \\='claude-code)
- MODE-LINE-NAME: Name to display in the mode line
- WELCOME-FUNCTION: Function to call for welcome message
- BUFFER-NAME: Name of the agent buffer
- SHELL-PROMPT: The shell prompt string
- SHELL-PROMPT-REGEXP: Regexp to match the shell prompt
- CLIENT-MAKER: Function to create the client
- LAUNCH-COOKIE-MAKER: Optional function called with no arguments in
  the buffer a shell is launched from.  It returns the shell's launch
  cookie: an opaque value that is stored and handed back (see
  `agent-shell-launch-cookie') but never interpreted.  Not a web cookie:
  it only reaches the agent if CLIENT-MAKER passes it on, and the shell
  never saves it.  Restarts and forks carry it over, as do shells launched
  from a shell of the same IDENTIFIER.  Existing shells are only reused
  from buffers whose value is `equal' to theirs, so it must be cheap and
  non-interactive.
- NEEDS-AUTHENTICATION: Non-nil authentication is required
- AUTHENTICATE-REQUEST-MAKER: Function to create authentication requests
- DEFAULT-MODEL-ID: Default model ID (function returning value).
- DEFAULT-SESSION-MODE-ID: Default session mode ID (function returning value).
- DEFAULT-CONFIG-OPTIONS: Default ACP session config options (function
  returning an alist of (OPTION . VALUE), both strings).  OPTION is
  matched against the ids the agent advertises, falling back to ACP
  categories (\"model\", \"mode\", \"thought_level\").  The categories
  \"model\" and \"mode\" additionally reach agents advertising no config
  options, via the same legacy requests DEFAULT-MODEL-ID and
  DEFAULT-SESSION-MODE-ID use.  Applied in the order listed, after
  DEFAULT-MODEL-ID and DEFAULT-SESSION-MODE-ID, so an entry here wins
  over either.  Order matters: options an agent scopes to the active
  model (thought level, for example) must follow the option selecting
  that model.
- SESSION-META: Optional alist of agent-specific metadata sent as `_meta'
  with session-creating requests (`session/new', `session/load',
  `session/resume', and `session/fork').
- SYSTEM-PROMPT: Optional string appended to the agent's default system
  prompt, taking precedence over the global `agent-shell-system-prompt'.
- INITIALIZE-META: Optional alist of agent-specific metadata sent as `_meta'
  with the `initialize' request.  This is where a vendor extension is
  advertised, so the shared handshake does not accrete a union of every
  vendor's keys and send them to every agent.
- CLIENT-CAPABILITIES: Optional alist added to the `initialize' request's
  `clientCapabilities', for capabilities only some agents answer in a
  form this client renders.  For example, \\='((subagents . ())) asks
  for the subagents RFD, whose nested sessions have to be rendered.
- MCP-SERVERS: Optional list of MCP servers for this agent, taking
  precedence over the global `agent-shell-mcp-servers'.  Same shape as
  that variable.
- NOTIFICATION-ADAPTER: Optional function called with `:acp-notification'.
  Return the original or a normalized notification for further handling.
- NOTIFICATION-HANDLER: Optional function called after adaptation with an
  alist of `:state' and `:acp-notification'.  Return non-nil if handled,
  skipping core handling, or nil to let core handle it.
- ICON-NAME: Name of the icon to use
- INSTALL-INSTRUCTIONS: Instructions to show when executable is not found
- UPDATE-COMMAND: Optional function returning the command (a list of
  program and arguments) that `agent-shell-update-agent' runs, for
  example (\"npm\" \"install\" \"-g\" \"some-acp-package@latest\").
  Signals a `user-error' when there is none to run.

Returns an alist with all specified values."
  `((:identifier . ,identifier)
    (:mode-line-name . ,mode-line-name)
    (:welcome-function . ,welcome-function)                     ;; function
    (:buffer-name . ,buffer-name)
    (:shell-prompt . ,shell-prompt)
    (:shell-prompt-regexp . ,shell-prompt-regexp)
    (:client-maker . ,client-maker)                             ;; function
    (:launch-cookie-maker . ,launch-cookie-maker)             ;; function
    (:needs-authentication . ,needs-authentication)
    (:authenticate-request-maker . ,authenticate-request-maker) ;; function
    (:default-model-id . ,default-model-id)                     ;; function
    (:default-session-mode-id . ,default-session-mode-id)       ;; function
    (:default-config-options . ,default-config-options)         ;; function
    (:session-meta . ,session-meta)
    (:system-prompt . ,system-prompt)
    (:initialize-meta . ,initialize-meta)
    (:client-capabilities . ,client-capabilities)
    (:mcp-servers . ,mcp-servers)
    (:notification-adapter . ,notification-adapter)            ;; function
    (:notification-handler . ,notification-handler)            ;; function
    (:icon-name . ,icon-name)
    (:install-instructions . ,install-instructions)
    (:update-command . ,update-command)))                       ;; function

(defun agent-shell-default-agent-config-makers ()
  "Return the list of default agent config maker functions.

Each element is a function that returns a configuration alist when
called.  Keeping makers (rather than pre-built configurations) means
configurations are rebuilt on access and stay current across code
reloads.

This is the default value of `agent-shell-agent-configs'.  It is exposed
so a function value for that variable can build on the defaults, for
example filtering them.  See `agent-shell-agent-configs'."
  (list #'agent-shell-antigravity-make-agent-config
        #'agent-shell-auggie-make-agent-config
        #'agent-shell-anthropic-make-claude-code-config
        #'agent-shell-codebuddy-make-agent-config
        #'agent-shell-cline-make-agent-config
        #'agent-shell-command-code-make-agent-config
        #'agent-shell-openai-make-codex-config
        #'agent-shell-cursor-make-agent-config
        #'agent-shell-deepseek-make-agent-config
        #'agent-shell-devin-make-agent-config
        #'agent-shell-droid-make-agent-config
        #'agent-shell-github-make-copilot-config
        #'agent-shell-google-make-gemini-config
        #'agent-shell-goose-make-agent-config
        #'agent-shell-hermes-make-agent-config
        #'agent-shell-junie-make-agent-config
        #'agent-shell-kimi-make-config
        #'agent-shell-kiro-make-config
        #'agent-shell-maki-make-agent-config
        #'agent-shell-mistral-make-config
        #'agent-shell-omp-make-agent-config
        #'agent-shell-openclaw-make-agent-config
        #'agent-shell-opencode-make-agent-config
        #'agent-shell-pi-make-agent-config
        #'agent-shell-qoder-make-agent-config
        #'agent-shell-qwen-make-agent-config
        #'agent-shell-xai-make-grok-config))

(defcustom agent-shell-agent-configs
  (agent-shell-default-agent-config-makers)
  "The known agent configurations.

Either a list of entries, or a function of no arguments returning such a
list.  A function is called on every access, so it can compute the known
agents dynamically, for example keeping only the agents from
`agent-shell-default-agent-config-makers' whose executable is installed:

  (setq agent-shell-agent-configs
        (lambda ()
          (seq-filter
           (lambda (maker)
             (when-let* ((config (funcall maker))
                         (client-maker (map-elt config :client-maker))
                         (client (ignore-errors
                                   (funcall client-maker (current-buffer))))
                         (command (map-elt client :command)))
               (executable-find command)))
           (agent-shell-default-agent-config-makers))))

Each list entry is either a function that returns a configuration alist,
or a configuration alist itself.  Functions are preferred and used by
default: they are called on every access, so agent definitions stay
current across code reloads.  Concrete alists are accepted for
backwards compatibility.

See `agent-shell-*-make-*-config' for details."
  :type '(choice (function :tag "Function returning configs")
                 (repeat :tag "List of configs"
                         (choice function
                                 (alist :key-type symbol :value-type sexp))))
  :group 'agent-shell)

(defun agent-shell--resolved-agent-configs ()
  "Return `agent-shell-agent-configs' with maker entries realized.

`agent-shell-agent-configs' is a list of entries, or a function
returning such a list, in which case it is called first.  Each entry is
a configuration alist or a function (a symbol or lambda) returning one.
Functions are called on every access, so edits to the underlying makers
take effect without rebuilding the list."
  (mapcar (lambda (entry)
            (if (functionp entry)
                (funcall entry)
              entry))
          (if (functionp agent-shell-agent-configs)
              (funcall agent-shell-agent-configs)
            agent-shell-agent-configs)))

(defcustom agent-shell-preferred-agent-config nil
  "Default agent to use for all new shells.

If this is set to an agent identifier (e.g., `claude-code'),
`agent-shell' will unconditionally use that agent and not prompt you
to select one.  A full configuration alist is also accepted for
backwards compatibility.

To keep the picker but have an agent preselected as the default,
wrap the identifier in a cons cell:

  (setq agent-shell-preferred-agent-config \\='(preselect . claude-code))

The equivalent `(auto . claude-code)' spells out the unconditional
behavior explicitly."
  :type '(choice (const :tag "None (prompt each time)" nil)
                 (const :tag "Antigravity" antigravity)
                 (const :tag "Auggie" auggie)
                 (const :tag "Claude Code" claude-code)
                 (const :tag "CodeBuddy" codebuddy)
                 (const :tag "Cline" cline)
                 (const :tag "Codex" codex)
                 (const :tag "Copilot" copilot)
                 (const :tag "Cursor" cursor)
                 (const :tag "DeepSeek" deepseek)
                 (const :tag "Devin" devin)
                 (const :tag "Droid" droid)
                 (const :tag "Gemini CLI" gemini-cli)
                 (const :tag "Goose" goose)
                 (const :tag "Grok Build" grok-build)
                 (const :tag "Hermes" hermes)
                 (const :tag "Kimi" kimi)
                 (const :tag "Kiro" kiro)
                 (const :tag "Maki" maki)
                 (const :tag "Mistral" le-chat)
                 (const :tag "OpenClaw" openclaw)
                 (const :tag "OpenCode" opencode)
                 (const :tag "Pi" pi)
                 (const :tag "Qoder" qoder)
                 (const :tag "Qwen Code" qwen-code)
                 (symbol :tag "Custom identifier")
                 (cons :tag "Preselect in picker (still prompt)"
                       (const preselect) (symbol :tag "Agent identifier"))
                 (cons :tag "Use unconditionally (explicit)"
                       (const auto) (symbol :tag "Agent identifier"))
                 (alist :tag "Full configuration (legacy)"
                        :key-type symbol :value-type sexp))
  :group 'agent-shell)

(defcustom agent-shell-session-restore-verbosity 'first-last
  "How much prior context to show when restoring a session.

  `minimal': Show only the session title.  Uses
             `session/resume' when supported (no message replay),
             so restore is fast and quiet.
  `last':    Use `session/load' and render only the last prompt
             turn (one user prompt and the agent's response).
             When earlier turns exist, a `truncated history'
             separator is shown above the rendered turn.
  `first-last': Use `session/load' and render only the first and
             last prompt turns (default).  When more than two
             turns exist, a `truncated history' separator is
             shown between them.
  `full':    Use `session/load' and replay the entire conversation.

`last', `first-last', and `full' all require the agent to
advertise `session/load' support.  When unavailable, restore
falls back to `minimal' behavior.

`minimal' uses `session/resume' when available.  When the agent
doesn't support `session/resume' but does support
`session/load', restore falls forward to `first-last' so some
context is shown rather than nothing."
  :type '(choice (const :tag "Title only (minimal)" minimal)
                 (const :tag "Last response (last)" last)
                 (const :tag "First prompt + last response (first-last)" first-last)
                 (const :tag "Full replay" full))
  :group 'agent-shell)

(defcustom agent-shell-session-fork-restore-history nil
  "Whether to restore history when forking a session.

When non-nil, load the forked session via `session/load' so its
history is shown as `agent-shell-session-restore-verbosity'
dictates.  Only applies when that verbosity results in
`session/load'.

When nil, forking sends `session/fork' alone and the new shell
starts without history.

Requires agents to support loading a session right after forking
it (e.g. claude-agent-acp 0.90.0 or newer)."
  :type 'boolean
  :group 'agent-shell)

(defvar agent-shell-session-restore-strategy nil
  "Obsolete.  Use `agent-shell-session-restore-verbosity' instead.

Kept bound so init files that `setq' the old name don't get a
`void-variable' error.  `agent-shell--start' detects a non-nil
value and signals a migration error.")

(make-obsolete-variable 'agent-shell-session-restore-strategy
                        'agent-shell-session-restore-verbosity
                        "agent-shell 0.54")

(defun agent-shell--validate-session-strategy (value)
  "Signal an error if VALUE is not a supported `agent-shell-session-strategy'.

`new-deferred' was removed in `agent-shell' 0.54.  Use `new' for a fresh
session without prompting, or `prompt' to choose."
  (unless (or (memq value '(new latest prompt))
              (functionp value))
    (user-error
     (concat
      "agent-shell-session-strategy value `%s' is no longer supported.\n"
      "Use `new' for a fresh session, `latest' to load the most recent,\n"
      "`prompt' to choose, or a function to decide.")
     value)))

(defcustom agent-shell-session-strategy 'prompt
  "How to handle sessions when starting a new shell.

Available values:

  `new': Always start a new session.
  `latest': Always load/resume the latest session.
  `prompt': Always prompt to choose a session (or start a new one).

A function: Called with a context alist holding:

  `:sessions': Resumable sessions, most recent first, each an alist
  with `sessionId', `title', etc.

The function must return one of:

  `new', `latest' or `prompt': Behave as that value would.
  (session-id . ID): Load/resume session ID, which need not be listed.

Any other return value signals an error.

For example, to resume the most recent session matching your own
`my-preferred-session-p', or fall back to the latest one:

  (setq agent-shell-session-strategy
        (lambda (context)
          (if-let* ((session (seq-find #\\='my-preferred-session-p
                                       (map-elt context :sessions))))
              (cons \\='session-id (map-elt session \\='sessionId))
            \\='latest)))"
  :type '(choice (const :tag "Always start new session" new)
                 (const :tag "Load latest session" latest)
                 (const :tag "Prompt for session" prompt)
                 (function :tag "Decide via function"))
  :set (lambda (sym value)
         (agent-shell--validate-session-strategy value)
         (set-default sym value))
  :group 'agent-shell)

(defun agent-shell--validate-session-list-page-limit (value)
  "Signal a user error unless VALUE is nil or a positive integer."
  (unless (or (null value)
              (and (integerp value) (> value 0)))
    (user-error
     "`agent-shell-session-list-page-limit' must be nil or a positive integer, got: %S"
     value)))

(defcustom agent-shell-session-list-page-limit nil
  "Maximum number of pages to request when listing sessions.

When nil, retrieve all pages by following continuation cursors until the
agent returns no next cursor.

When a positive integer, retrieve at most that many pages, including the
initial page.  If the final retrieved page contains a continuation cursor,
remaining sessions are silently omitted.  Empty pages count toward the
limit.

A finite value may cause session selection and the `latest' session
strategy to operate on only a subset of the agent's sessions."
  :type '(choice (const :tag "Retrieve all pages" nil)
                 (integer :tag "Maximum pages"))
  :set (lambda (symbol value)
         (agent-shell--validate-session-list-page-limit value)
         (set-default symbol value))
  :group 'agent-shell)

(defcustom agent-shell-session-list-include-worktrees nil
  "Non-nil to also list sessions from the repository's other worktrees.

When non-nil, listing sessions for a directory also returns the sessions
of the same subdirectory in every other existing worktree of its
repository.

Applies only to agents that advertise the AIR session index
\(claude-agent-acp); other agents always list the directory alone."
  :type 'boolean
  :group 'agent-shell)

(defcustom agent-shell-session-choices-function nil
  "Function to transform the choices offered when starting a shell.

When nil, all choices are offered unchanged.

Otherwise called with the list of candidate choices and must return the
choices to actually offer.  Each candidate is a cons cell (LABEL . TOKEN)
where LABEL is the displayed string and TOKEN identifies the choice:

  `:new-shell': Start a new shell.
  `:downloads-shell': Start a new shell in ~/Downloads.
  `:temp-shell': Start a new shell in a temporary directory.
  `:other-shell': Switch to an existing shell buffer.
  `:delete-session': Choose a session to delete, then choose again.

Resumable session candidates use their session alist as TOKEN.

The function may filter, reorder, or relabel the choices.  Labels are
display-only, so renaming them is fine, but it must not introduce a
choice whose TOKEN was not offered.  Returning a non-list, an empty list,
or a choice with an unknown token signals an error.

For example, to hide the Downloads and temp choices:

  (setq agent-shell-session-choices-function
        (lambda (choices)
          (seq-remove (lambda (choice)
                        (memq (cdr choice) \\='(:downloads-shell :temp-shell)))
                      choices)))"
  :type '(choice (const :tag "Offer all choices" nil)
                 (function :tag "Transform function"))
  :group 'agent-shell)

(defun agent-shell--apply-session-choices (choices)
  "Apply `agent-shell-session-choices-function' to CHOICES.

CHOICES is a list of (LABEL . TOKEN) candidate conses.  Returns the
transformed list.  Signals a `user-error' when the configured function
returns something invalid, so a broken configuration is reported against
the setting rather than failing obscurely downstream.

For example, with the default nil value choices pass through unchanged:

  (agent-shell--apply-session-choices \\='((\"New shell\" . :new-shell)))
  => \\='((\"New shell\" . :new-shell))"
  (if agent-shell-session-choices-function
      (let ((result (funcall agent-shell-session-choices-function choices)))
        (unless (listp result)
          (user-error "`agent-shell-session-choices-function' must return a list, got: %S"
                      result))
        (unless result
          (user-error "`agent-shell-session-choices-function' returned no choices"))
        (let ((tokens (mapcar #'cdr choices)))
          (dolist (choice result)
            (unless (member (cdr choice) tokens)
              (user-error "`agent-shell-session-choices-function' returned a choice with an unknown token: %S"
                          (cdr choice)))))
        result)
    choices))

(defvar agent-shell-idle-timeout 30
  "Seconds before an `idle' event is emitted.

When the agent is waiting for user input (after `permission-request'
or `turn-complete'), an `idle' event is emitted after this many
seconds of inactivity.  Activity events (`permission-response',
`tool-call-update', `input-submitted', `clean-up') cancel the timer.

Can be a number (same timeout for all events) or an alist mapping
event symbols to timeouts:

  (setq agent-shell-idle-timeout
        \\='((permission-request . 10)
          (turn-complete . 60)))

Defaults to 30 seconds when nil or when an event has no entry.")

(cl-defun agent-shell-idle-timeout (&key event)
  "Resolve idle timeout in seconds.
When EVENT is non-nil, look it up in variable `agent-shell-idle-timeout'
if it is an alist.  Falls back to 30 seconds."
  (or (if (listp agent-shell-idle-timeout)
          (map-elt agent-shell-idle-timeout event)
        agent-shell-idle-timeout)
      30))

(defcustom agent-shell-outgoing-request-decorator nil
  "Function to decorate outgoing ACP requests before they are sent.

When non-nil, this function is called with each outgoing request alist
and must return the (possibly modified) request.  This is useful for
injecting agent-specific metadata (e.g. system prompt extensions) into
requests.

The function receives the full request alist (with :method, :params, etc.)
and should return the decorated request.  Returning nil leaves the
request unchanged.

This runs after `agent-shell-outgoing-request-decorator-functions', so
it gets the last word over decorators packages add there.  The keyword
argument to `agent-shell-start' takes precedence over this variable
when both are set."
  :type '(choice (const :tag "None" nil)
                 function)
  :group 'agent-shell)

(defun agent-shell--resolve-config-designator (designator)
  "Resolve DESIGNATOR to a full configuration.

If DESIGNATOR is a symbol, look it up in `agent-shell-agent-configs'.
If it's already an alist (legacy format), return it as-is.
Returns nil if no matching configuration is found."
  (cond
   ((null designator) nil)
   ((symbolp designator)
    (seq-find (lambda (config)
                (eq (map-elt config :identifier) designator))
              (agent-shell--resolved-agent-configs)))
   ((listp designator) designator)))

(defun agent-shell--preferred-config-and-mode ()
  "Return (CONFIG . PRESELECT) for `agent-shell-preferred-agent-config'.

CONFIG is the resolved configuration alist, or nil when none is set.
PRESELECT is non-nil when the picker should still be shown with CONFIG
offered as the default, instead of selecting CONFIG unconditionally."
  (pcase agent-shell-preferred-agent-config
    ('nil nil)
    (`(preselect . ,designator)
     (cons (agent-shell--resolve-config-designator designator) t))
    (`(auto . ,designator)
     (cons (agent-shell--resolve-config-designator designator) nil))
    (designator
     (cons (agent-shell--resolve-config-designator designator) nil))))

(defun agent-shell--resolve-preferred-config ()
  "Resolve `agent-shell-preferred-agent-config' to a full configuration.

Returns the configuration whether it is used automatically or only
preselected in the picker.  Returns nil if none is configured."
  (car (agent-shell--preferred-config-and-mode)))

(defun agent-shell--auto-preferred-config ()
  "Return the preferred configuration only when it should bypass the picker.

Returns nil when no preference is set, or when the preference is
configured to merely preselect (see `agent-shell-preferred-agent-config')."
  (pcase (agent-shell--preferred-config-and-mode)
    (`(,config . nil) config)))

(defvar agent-shell-builtin-system-prompt
  "Also put paths to files worth opening (images, PDFs, documents,
files you changed) alone on their own line, absolute or ~/, with no
backticks, bullets or punctuation. The client renders them as
previews or links."
  "Instructions agent-shell appends to the agent's system prompt.

Asks the agent to put file paths on their own line, so agent-shell can
render them as previews or links.  Sent ahead of
`agent-shell-system-prompt' to agents advertising the `systemPrompt'
session capability.  It adds to every session's token usage, so set it
to nil to leave it out:

  (setq agent-shell-builtin-system-prompt nil)")

(defcustom agent-shell-system-prompt nil
  "Instructions appended to the agent's default system prompt.

Sent when a session is created, loaded, resumed or forked, to agents
advertising the `systemPrompt' session capability.  For example:

  (setq agent-shell-system-prompt \"Keep answers short.\")

Added after `agent-shell-builtin-system-prompt'.
An agent config's `:system-prompt' takes precedence over this value."
  :type '(choice (const :tag "None" nil)
                 string)
  :group 'agent-shell)

(defcustom agent-shell-additional-directories nil
  "Directories the agent may work in besides `agent-shell-cwd'.

Either a list of directories, or a function called without arguments in
the shell buffer that returns one.  Relative directories are resolved
against `agent-shell-cwd'.  Sent whenever a session is created, loaded,
resumed or forked, to agents advertising the `additionalDirectories'
session capability, so \\[agent-shell-reload] applies a change to a
running session.

For example, to give one project access to a sibling checkout:

  (setq agent-shell-additional-directories
        (lambda ()
          (when (string-suffix-p \"/frontend/\"
                                 (file-name-as-directory (agent-shell-cwd)))
            \\='(\"../backend\"))))"
  :type '(choice (repeat directory) function)
  :group 'agent-shell)

(defcustom agent-shell-mcp-servers nil
  "List of MCP servers to initialize when creating a new session.

Each element should be an alist representing an MCP server configuration
following the ACP schema for McpServer as defined at:

https://agentclientprotocol.com/protocol/schema#mcpserver

The schema supports three transport variants:

1. Stdio Transport (universally supported):
   ((name . \"server-name\")
    (command . \"/path/to/executable\")
    (args . (\"arg1\" \"arg2\"))
    (env . (((name . \"ENV_VAR\") (value . \"value\")))))

2. HTTP Transport (requires mcpCapabilities.http):
   ((name . \"server-name\")
    (type . \"http\")
    (url . \"https://example.com/mcp\")
    (headers . (((name . \"Authorization\") (value . \"Bearer token\")))))

3. SSE Transport (requires mcpCapabilities.sse):
   ((name . \"server-name\")
    (type . \"sse\")
    (url . \"https://example.com/mcp\")
    (headers . (((name . \"Authorization\") (value . \"Bearer token\")))))

Example configuration with multiple servers:

  (setq agent-shell-mcp-servers
        \\='(((name . \"notion\")
           (type . \"http\")
           (url . \"https://mcp.notion.com/mcp\")
           (headers . ()))
          ((name . \"filesystem\")
           (command . \"npx\")
           (args . (\"-y\"
                    \"@modelcontextprotocol/server-filesystem\" \"/tmp\"))
           (env . ()))))

Lambdas can be used anywhere in the configuration hierarchy for dynamic
evaluation at session startup time.  This is useful for values that
depend on runtime context like the current working directory
\(`agent-shell-cwd').  Note: only lambdas are evaluated, not named
functions, to avoid accidentally calling external symbols.

For example, using the `claude-code-ide' package (see its documentation
for more details), you can embed a lambda for the URL that registers
the session and returns the appropriate endpoint:

  (setq agent-shell-mcp-servers
        \\='(((name . \"emacs\")
           (type . \"http\")
           (headers . ())
           (url . (lambda ()
                    (require \\='claude-code-ide-mcp-server)
                    (let* ((project-dir (agent-shell-cwd))
                           (session-id (format \"agent-shell-%s-%s\"
                                         (file-name-nondirectory
                                           (directory-file-name project-dir))
                                         (format-time-string \"%Y%m%d-%H%M%S\"))))
                      (puthash session-id \\=`(:project-dir ,project-dir)
                               claude-code-ide-mcp-server--sessions)
                      (format \"http://localhost:%d/mcp/%s\"
                              (claude-code-ide-mcp-server-ensure-server)
                              session-id)))))))"
  :type '(repeat (choice (alist :key-type symbol :value-type sexp) function))
  :group 'agent-shell)

(cl-defun agent-shell--make-state (&key agent-config buffer client-maker launch-cookie needs-authentication authenticate-request-maker heartbeat outgoing-request-decorator)
  "Construct shell agent state with AGENT-CONFIG and BUFFER.

Shell state is provider-dependent and needs CLIENT-MAKER, NEEDS-AUTHENTICATION,
HEARTBEAT, AUTHENTICATE-REQUEST-MAKER, and optionally LAUNCH-COOKIE (see
`agent-shell-launch-cookie') and OUTGOING-REQUEST-DECORATOR (passed
through to `acp-make-client')."
  (list (cons :agent-config agent-config)
        (cons :buffer buffer)
        (cons :client nil)
        (cons :client-maker client-maker)
        (cons :launch-cookie launch-cookie)
        (cons :outgoing-request-decorator outgoing-request-decorator)
        (cons :heartbeat heartbeat)
        (cons :initialized nil)
        (cons :needs-authentication needs-authentication)
        (cons :authenticate-request-maker authenticate-request-maker)
        (cons :authenticated nil)
        (cons :auth-status nil)
        (cons :set-model nil)
        (cons :set-session-mode nil)
        (cons :set-config-options nil)
        (cons :init-finished nil)
        (cons :session (list (cons :id nil)
                             (cons :config-options nil)
                             (cons :model-id nil)
                             (cons :models nil)
                             (cons :mode-id nil)
                             (cons :modes nil)
                             (cons :title nil)))
        (cons :config-options nil)
        (cons :last-entry-type nil)
        (cons :last-agent-message-ids nil)
        (cons :last-agent-message-block-ids nil)
        (cons :chunked-group-count 0)
        (cons :notice-count 0)
        (cons :activity-group-count 0)
        (cons :activity-group-latest-id nil)
        ;; Keep the root entry record from the start.  A root message may be
        ;; the first rendered item, before any activity group exists; falling
        ;; back to the shared transcript entry type there would mistake a
        ;; preceding subagent message for the root's own continuation.
        (cons :activity-group-sessions
              '((:root (:group-count . 0)
                       (:last-entry-type . nil)
                       (:activity-entry-type . nil))))
        (cons :activity-thoughts nil)
        (cons :expanded-activity-group nil)
        (cons :request-count 0)
        (cons :last-activity-time nil)
        (cons :tool-calls nil)
        (cons :compaction-summaries nil)
        (cons :elicitations nil)
        (cons :available-commands nil)
        (cons :available-modes nil)
        (cons :supports-session-list nil)
        (cons :supports-session-load nil)
        (cons :supports-session-resume nil)
        (cons :supports-session-fork nil)
        (cons :supports-session-set-title nil)
        (cons :supports-system-prompt nil)
        (cons :supports-session-delete nil)
        (cons :supports-fork-point nil)
        (cons :supports-session-rewind nil)
        (cons :supports-session-index nil)
        (cons :supports-session-batch-get nil)
        (cons :supports-steering nil)
        (cons :supports-additional-directories nil)
        (cons :supports-file-change-report nil)
        (cons :file-change-request-id nil)
        (cons :supports-auto-review nil)
        (cons :resume-session-id nil)
        (cons :failure nil)
        (cons :status nil)
        (cons :base-buffer-name nil)
        (cons :fork-session-id nil)
        (cons :fork-cursor-id nil)
        (cons :session-cursors nil)
        (cons :fork-message-id nil)
        (cons :cursors nil)
        (cons :pending-restore nil)
        (cons :prompt-capabilities nil)
        (cons :event-subscriptions nil)
        (cons :idle-timer nil)
        (cons :stream-render-pending nil)
        (cons :stream-render-timer nil)
        (cons :sleep-token nil)
        (cons :out-of-turn-timer nil)
        (cons :agent-state nil)
        (cons :active-requests nil)
        (cons :prompt-queue-paused nil)
        (cons :steers-in-flight 0)
        (cons :steer-settles-to nil)
        (cons :pending-prompts nil)
        (cons :native-subagents nil)
        (cons :unknown-sessions nil)
        (cons :async-tasks nil)
        (cons :session-archived nil)
        (cons :goal nil)
        (cons :goal-capability nil)
        (cons :prompt-suggestion nil)
        (cons :prompt-suggestions nil)
        (cons :plan-signals nil)
        (cons :usage (list (cons :total-tokens 0)
                           (cons :input-tokens 0)
                           (cons :output-tokens 0)
                           (cons :thought-tokens 0)
                           (cons :cached-read-tokens 0)
                           (cons :cached-write-tokens 0)
                           (cons :context-used 0)
                           (cons :context-size 0)
                           (cons :cost-amount 0.0)
                           (cons :cost-currency nil)
                           (cons :rate-limits nil)
                           (cons :model-usage nil)))
        (cons :quota nil)
        (cons :usage-fragment-request-count nil)))

(defun agent-shell--ensure-state-key (state key)
  "Make sure STATE carries KEY, adding it with a nil value when it does not.

`map-put!' refuses to add a key an alist does not already have, so a
shell built before KEY existed -- a live session across a package
upgrade -- would fail on the first write to it.  `nconc' extends the
alist in place, which keeps every reference to STATE seeing the addition.

Return STATE."
  (unless (assq key state)
    (nconc state (list (cons key nil))))
  state)

(defvar-local agent-shell--state
    (agent-shell--make-state))

(defun agent-shell-launch-cookie (&optional shell-buffer)
  "Return SHELL-BUFFER's launch cookie, or the current shell's.

The current shell is the current buffer's, also from a viewport.  Return
nil outside shells.

The launch cookie is the value the agent config's
`:launch-cookie-maker' returned in the buffer the shell was launched
from.  It is opaque: it is only stored, handed back and compared with
`equal' to decide which shells to reuse.  Its shape is up to the agent
package that made it.

Not a web cookie: it only reaches the agent if a client maker passes
it on (for example, as command arguments), and the shell never saves
it.  Client makers receive the shell buffer, so they can read it with:

  (agent-shell-launch-cookie buffer)"
  (when-let* ((shell-buffer (or shell-buffer (agent-shell--current-shell))))
    (map-elt (buffer-local-value 'agent-shell--state shell-buffer)
             :launch-cookie)))

(defvar-local agent-shell--transcript-file nil
  "Path to the shell's transcript file.")

(defvar-local agent-shell--pending-directory-cleanup nil
  "Directory to delete when the shell is cleaned up.

Set by shells that created a directory of their own and must dispose of
it, for example the \"/tmp/temp-a1B2c3\" that `agent-shell-new-temp-shell'
makes.  Nil in shells whose working directory belongs to the user.

Recorded on creation rather than read from `default-directory' at cleanup
time, which project detection can resolve to a directory we don't own
\(e.g. \"/tmp\" when \"/tmp/.git\" exists).")

(defvar agent-shell--shell-maker-config nil)

;;;###autoload
(defun agent-shell (&optional arg)
  "Start or reuse an existing agent shell.

`agent-shell' carries some DWIM (do what I mean) behaviour.

If no shell is open but some were when Emacs last exited, offer to
restore them (see `agent-shell-restore-all-sessions').

If in a project without a shell, offer to create one.

If already in a shell, invoke `agent-shell-toggle'.

If a region is active or point is on relevant context (ie.
`dired' files or image buffers), carry them over to the
shell input.

See `agent-shell-context-sources' on how to control DWIM
behaviour.

With \\[universal-argument] prefix ARG, force start a new shell.

With \\[universal-argument] \\[universal-argument] prefix ARG, prompt to pick an existing shell."
  (interactive "P")
  (cond
   ((equal arg '(16))
    (agent-shell--dwim :switch-to-shell t))
   ((equal arg '(4))
    (agent-shell--dwim :new-shell t))
   ((agent-shell--offer-saved-sessions))
   (t
    (agent-shell--dwim))))

(defun agent-shell-submit (&optional arg)
  "Submit the current input to the agent, or queue it while the agent is busy.

The prompt is shown early (before the ACP session is ready) so users
can type while the agent initializes.  Gate the actual send on the
session being ready: when it is not, error with `Starting agent, please wait'
before the input is committed, so the typed text stays editable
instead of being echoed into the transcript and rejected later.

Submitting mid-turn hands the text to
`agent-shell-busy-submit-default-function' and clears the input, which
steers by default, so a turn going the wrong way can be corrected
without waiting for it.  \"Mid-turn\" is
`agent-shell--prompt-submittable-p' rather than `shell-maker-busy': a
paused queue means an untracked turn is still running while the shell
looks idle, and submitting then would fire a prompt at a working agent.
Whether there is a prompt to submit from mid-turn is up to
`agent-shell-persistent-prompt-enabled', but the routing does not depend
on it: the same setting governs the viewport's compose buffer, which is
there either way.

With \\[universal-argument] prefix ARG, submit through
`agent-shell-busy-submit-override-function' instead, which queues by
default.  \\[agent-shell-submit-override] is bound to the same thing.

With ARG at an empty prompt mid-turn, call
`agent-shell-busy-submit-reroute-function' instead, which by default
offers to steer the most recently queued prompt when
`agent-shell-busy-submit-default-function' queues.

This owns the `agent-shell-submit' name because shell-maker's
per-start aliasing is disabled (see the `:alias-commands nil' call in
`agent-shell--start')."
  (declare (modes agent-shell-mode))
  (interactive "P")
  (unless (derived-mode-p 'agent-shell-mode)
    (user-error "Not in an agent shell"))
  (agent-shell--user-error-if-failed)
  (unless (or (map-nested-elt agent-shell--state '(:session :id))
              (eq agent-shell-session-strategy 'new-deferred))
    (user-error "Starting agent, please wait"))
  (agent-shell--ensure-session-not-archived)
  (if (agent-shell--prompt-submittable-p)
      (shell-maker-submit)
    (if-let* ((prompt (agent-shell--prompt-input)))
        (progn
          (agent-shell--busy-submit :prompt prompt :override arg)
          (agent-shell--clear-prompt-input)
          ;; Leave history as `comint-send-input' does on an idle submit, so
          ;; the next M-p starts from the newest entry and M-n reaches the
          ;; suggested prompt.
          (setq comint-input-ring-index nil))
      (when (and arg agent-shell-busy-submit-reroute-function)
        (funcall agent-shell-busy-submit-reroute-function)))))

(defun agent-shell-submit-override ()
  "Submit the current input through the override route.

Submits through `agent-shell-busy-submit-override-function' rather than
`agent-shell-busy-submit-default-function', so whichever of queueing and
steering is not the default is one keystroke away.

Only differs from \\[agent-shell-submit] while the agent is working:
with no turn to queue behind or steer into, both simply submit.

At an empty prompt mid-turn, calls
`agent-shell-busy-submit-reroute-function' instead, so a prompt queued
by mistake can still be sent another way (steered by default)."
  (declare (modes agent-shell-mode))
  (interactive)
  (agent-shell-submit '(4)))

(defun agent-shell--display-and-insert-context (shell-buffer text)
  "Display SHELL-BUFFER and insert TEXT into it."
  (if (and (eq (buffer-local-value 'agent-shell-session-strategy shell-buffer) 'prompt)
           (not (map-nested-elt (buffer-local-value 'agent-shell--state shell-buffer)
                                '(:session :id))))
      (progn
        (when text
          (agent-shell--insert-to-shell-buffer :text text
                                               :shell-buffer shell-buffer
                                               :no-focus t))
        (agent-shell-subscribe-to
         :shell-buffer shell-buffer
         :event 'session-selected
         :on-event (agent-shell--preserving-display-override
                    (lambda (_event)
                      (agent-shell--display-buffer shell-buffer)))))
    (agent-shell--display-buffer shell-buffer)
    (when text
      (agent-shell--insert-to-shell-buffer :text text
                                           :shell-buffer shell-buffer))))

(cl-defun agent-shell--display-viewport-when-ready (&key shell-buffer append context override edit disposition)
  "Show the viewport for SHELL-BUFFER, deferring until its session is ready.

When SHELL-BUFFER uses the `prompt' session strategy and has no session id
yet, wait for the `session-selected' event before showing the viewport.
Otherwise the session picker `completing-read' races a visible compose
buffer, which is confusing.  APPEND, CONTEXT, OVERRIDE, EDIT and
DISPOSITION are forwarded to `agent-shell-viewport--show-buffer'."
  (if (and (eq (buffer-local-value 'agent-shell-session-strategy shell-buffer) 'prompt)
           (not (map-nested-elt (buffer-local-value 'agent-shell--state shell-buffer)
                                '(:session :id))))
      (agent-shell-subscribe-to
       :shell-buffer shell-buffer
       :event 'session-selected
       :on-event (agent-shell--preserving-display-override
                  (lambda (_event)
                    (agent-shell-viewport--show-buffer
                     :append append :context context :override override :edit edit
                     :disposition disposition :shell-buffer shell-buffer))))
    (agent-shell-viewport--show-buffer
     :append append :context context :override override :edit edit
     :disposition disposition :shell-buffer shell-buffer)))

(cl-defun agent-shell--dwim (&key config new-shell switch-to-shell)
  "Start or reuse an agent shell with DWIM behavior.

CONFIG is the agent configuration to use.
NEW-SHELL when non-nil forces starting a new shell.
SWITCH-TO-SHELL when non-nil prompts to pick an existing shell.

NEW-SHELL and SWITCH-TO-SHELL are mutually exclusive.

This function respects `agent-shell-prefer-viewport-interaction' and
handles viewport mode detection, existing shell reuse, and project context.

Landing in another buffer pushes where it was invoked onto xref's
marker stack, so \\[xref-go-back] comes back, as from any other jump."
  (when (and new-shell switch-to-shell)
    (error ":new-shell and :switch-to-shell are mutually exclusive"))
  (let ((origin (point-marker)))
    (if agent-shell-prefer-viewport-interaction
        (if (and (not new-shell)
                 (not project-current-directory-override)
                 (or (derived-mode-p 'agent-shell-viewport-view-mode)
                     (derived-mode-p 'agent-shell-viewport-edit-mode)))
            (agent-shell-toggle)
          (let* ((shell-buffer
                  (cond (switch-to-shell
                         (agent-shell--read-shell-buffer :prompt "Switch to shell: "))
                        (new-shell
                         (agent-shell--start :config (or config
                                                         (agent-shell--auto-preferred-config)
                                                         (agent-shell-select-config
                                                          :prompt "Start new agent: ")
                                                         (error "No agent config found"))
                                             :no-focus t
                                             :new-session t))
                        (t
                         (agent-shell--shell-buffer))))
                 (text (agent-shell--context :shell-buffer shell-buffer)))
            (agent-shell--display-viewport-when-ready
             :shell-buffer shell-buffer
             :context text)))
      (cond (switch-to-shell
             (let* ((shell-buffer (agent-shell--read-shell-buffer
                                   :prompt "Switch to shell: "))
                    (text (agent-shell--context :shell-buffer shell-buffer)))
               (agent-shell--display-buffer shell-buffer)
               (when text
                 (agent-shell--insert-to-shell-buffer :text text
                                                      :shell-buffer shell-buffer))))
            (new-shell
             (let* ((shell-buffer (agent-shell--start
                                   :config (or config
                                               (agent-shell--auto-preferred-config)
                                               (agent-shell-select-config
                                                :prompt "Start new agent: ")
                                               (error "No agent config found"))
                                   :no-focus t
                                   :new-session t))
                    (text (agent-shell--context :shell-buffer shell-buffer)))
               (agent-shell--display-and-insert-context shell-buffer text)))
            (t
             (if (and (derived-mode-p 'agent-shell-mode)
                      ;; A project chosen with `project-switch-project'
                      ;; outranks the shell it was chosen from.
                      (not project-current-directory-override))
                 (let* ((shell-buffer (agent-shell--shell-buffer :no-create t))
                        (text (agent-shell--context :shell-buffer shell-buffer)))
                   (agent-shell-toggle)
                   (when text
                     (agent-shell--insert-to-shell-buffer :text text
                                                          :shell-buffer shell-buffer)))
               (let* ((shell-buffer (agent-shell--shell-buffer))
                      (text (agent-shell--context :shell-buffer shell-buffer)))
                 (agent-shell--display-and-insert-context shell-buffer text))))))
    (agent-shell--push-origin origin)))

;;;###autoload
(defun agent-shell-toggle ()
  "Toggle agent shell display."
  (interactive)
  (let ((shell-buffer (if agent-shell-prefer-viewport-interaction
                          (agent-shell-viewport--buffer)
                        (or (agent-shell--current-shell)
                            (seq-first (agent-shell-project-buffers))
                            (seq-first (agent-shell-buffers))))))
    (unless shell-buffer
      (user-error "No agent shell buffers available for current project"))
    (if-let* ((window (get-buffer-window shell-buffer)))
        (quit-restore-window window 'bury)
      (agent-shell--display-buffer shell-buffer))))

;;;###autoload
(defun agent-shell-new-shell (&optional arg)
  "Start a new agent shell, even if others are already open.

Skips the agent prompt when `agent-shell-preferred-agent-config' is set,
unless invoked with \\[universal-argument] prefix ARG."
  (interactive "P")
  (if arg
      (agent-shell--dwim :new-shell t
                         :config (agent-shell-select-config
                                  :prompt "Start new agent: "))
    (agent-shell '(4))))

;;;###autoload
(cl-defun agent-shell-new-temp-shell (&key config no-display)
  "Start a new agent shell in a temporary directory.

The directory is created on the host of `default-directory', so a temp
shell started from a remote directory runs the agent on that host.

The directory is trashed when the shell buffer is killed.
When CONFIG is non-nil, use it instead of prompting for an agent.
When NO-DISPLAY is non-nil, don't display the shell buffer."
  (interactive)
  (let* ((location (make-nearby-temp-file "temp-" t))
         (shell-buffer (agent-shell--new-shell :location location
                                               :config config
                                               :no-display no-display)))
    (with-current-buffer shell-buffer
      (setq-local agent-shell--pending-directory-cleanup location))
    shell-buffer))

(defun agent-shell--nearby-home-subdirectory (name)
  "Return NAME under the home directory of `default-directory's host.

A leading \"~\" makes a file name absolute, so `expand-file-name'
ignores the directory it's given and always resolves the home directory
locally.  Carrying the remote part over keeps the name on the same host.

For example, with a local `default-directory':

  (agent-shell--nearby-home-subdirectory \"Downloads\")
  => \"/home/user/Downloads\"

and with `default-directory' at \"/ssh:host:/tmp/\":

  (agent-shell--nearby-home-subdirectory \"Downloads\")
  => \"/ssh:host:/home/user/Downloads\""
  (expand-file-name (concat (or (file-remote-p default-directory) "")
                            "~/" name)))

;;;###autoload
(cl-defun agent-shell-new-downloads-shell (&key config no-display)
  "Start a new agent shell in ~/Downloads.

The home directory is resolved on the host of `default-directory', so a
Downloads shell started from a remote directory runs the agent on that
host.

When CONFIG is non-nil, use it instead of prompting for an agent.
When NO-DISPLAY is non-nil, don't display the shell buffer."
  (interactive)
  (agent-shell--new-shell :location (agent-shell--nearby-home-subdirectory "Downloads")
                          :config config
                          :no-display no-display))

;; Inherit yank's `delete-selection' property so
;; `delete-selection-mode' replaces the active region on paste.
(put 'agent-shell-quick-prompt-yank 'delete-selection 'yank)
(defun agent-shell-quick-prompt-yank (&optional arg)
  "Yank text or a clipboard image into `agent-shell-quick-prompt' input.

If the clipboard contains an image, save it to the screenshots
directory of the shell about to start and append it as file context
after a blank line, as `agent-shell-yank-dwim' does in the shell.
Point stays where it is.  For example:

  |

  @.agent-shell/screenshots/clipboard-20261214-101512.png

Otherwise, invoke `yank' with ARG as usual."
  (interactive "*P")
  (if-let* (((window-system))
            (image-path (agent-shell--save-clipboard-image
                         :destination-dir (agent-shell--dot-subdir "screenshots")
                         :no-error t)))
      (save-excursion
        (goto-char (point-max))
        (insert "\n\n"
                (agent-shell--get-files-context
                 :files (list image-path)
                 :agent-cwd (agent-shell--new-shell-cwd))))
    (yank arg)))

(defvar-keymap agent-shell-quick-prompt-map
  :doc "Keymap for reading `agent-shell-quick-prompt' input."
  :parent minibuffer-local-map
  "<remap> <yank>" #'agent-shell-quick-prompt-yank)

;;;###autoload
(cl-defun agent-shell-quick-prompt (&key prompt)
  "Start a new shell with the preferred agent and submit PROMPT to it.

PROMPT is read from the minibuffer and goes straight to the shell
buffer, bypassing the viewport.  The shell starts in the project root,
or `default-directory' outside a project.

An active region is copied into the minibuffer, formatted as with
`agent-shell-send-region'.  For example, with lines 10 to 12 of foo.el
selected, the minibuffer starts with point on an empty line, followed
by a blank line and the region:

  |

  foo.el:10-12

  <numbered lines 10 to 12>

Yanking a clipboard image attaches it, as in the shell (see
`agent-shell-quick-prompt-yank').

Errors unless `agent-shell-preferred-agent-config' is set."
  (interactive
   (progn
     (unless (agent-shell--resolve-preferred-config)
       (user-error "Set `agent-shell-preferred-agent-config' first"))
     ;; Keep image previews and file links for the shell.
     (let ((minibuffer-allow-text-properties t))
       (list :prompt (read-from-minibuffer
                      "Quick prompt: "
                      (when-let* ((region (agent-shell--get-region-context
                                           :deactivate t :no-error t
                                           :agent-cwd (agent-shell--new-shell-cwd))))
                        (cons (concat "\n\n" region) 1))
                      agent-shell-quick-prompt-map)))))
  (when (string-empty-p (string-trim (or prompt "")))
    (user-error "Nothing to send"))
  (agent-shell--insert-to-shell-buffer
   :text prompt
   :submit t
   :no-focus t
   :shell-buffer (agent-shell--new-shell
                  :location (agent-shell--new-shell-cwd)
                  :config (or (agent-shell--resolve-preferred-config)
                              (user-error "Set `agent-shell-preferred-agent-config' first")))))

(cl-defun agent-shell--new-shell (&key location config no-display)
  "Start a new agent shell at LOCATION.

LOCATION is a directory path to use as the shell's working directory.
When CONFIG is non-nil, use it instead of resolving or prompting.
When NO-DISPLAY is non-nil, don't display the shell buffer."
  (let* ((default-directory location)
         (shell-buffer (agent-shell--start
                        :config (or config
                                    (agent-shell--auto-preferred-config)
                                    (agent-shell-select-config
                                     :prompt "Start new agent: ")
                                    (error "No agent config found"))
                        :session-strategy 'new
                        :new-session t
                        :no-focus t)))
    (unless no-display
      (if agent-shell-prefer-viewport-interaction
          (agent-shell-viewport--show-buffer
           :shell-buffer shell-buffer)
        (agent-shell--display-buffer shell-buffer)))
    shell-buffer))

;;;###autoload
(cl-defun agent-shell-restart (&key session-id)
  "Clear conversation by restarting the agent shell in the same project.

Kills the current shell buffer (shutting down the ACP client) and
starts a fresh shell with the same agent configuration.

When SESSION-ID is provided, resume that session instead of starting new.

Works from both shell and viewport buffers.  Returns the new shell buffer."
  (declare (modes agent-shell-mode
                  agent-shell-viewport-view-mode
                  agent-shell-viewport-edit-mode))
  (interactive)
  (let* ((from-viewport (or (derived-mode-p 'agent-shell-viewport-view-mode)
                            (derived-mode-p 'agent-shell-viewport-edit-mode)))
         (shell-buffer (or (agent-shell--current-shell)
                           (user-error "Not in a shell or viewport buffer")))
         (fixed-name (eq (buffer-local-value 'agent-shell-buffer-name-format shell-buffer)
                         'fixed))
         ;; Generated names come back from their base, fixed ones as they are.
         (shell-buffer-name (or (unless fixed-name
                                  (map-elt (buffer-local-value 'agent-shell--state shell-buffer)
                                           :base-buffer-name))
                                (buffer-name shell-buffer)))
         (strategy (if (eq (buffer-local-value 'agent-shell-session-strategy shell-buffer)
                           'new-deferred)
                       'new-deferred
                     'new))
         (config (map-elt (buffer-local-value 'agent-shell--state shell-buffer)
                          :agent-config))
         (launch-cookie (agent-shell-launch-cookie shell-buffer))
         (shell-dir (buffer-local-value 'default-directory shell-buffer))
         (pending-directory-cleanup
          (buffer-local-value 'agent-shell--pending-directory-cleanup shell-buffer))
         ;; Remember where the shell is currently displayed
         (windows (get-buffer-window-list shell-buffer nil t)))
    (with-current-buffer shell-buffer
      (when (and (agent-shell--active-requests-p (agent-shell--state))
                 (not (y-or-n-p "Agent is busy.  Restart anyway?")))
        (user-error "Cancelled"))
      ;; The restarted shell inherits the directory, so unschedule it here to
      ;; keep this buffer's cleanup from deleting it.
      (setq-local agent-shell--pending-directory-cleanup nil))
    ;; Killing may be declined (e.g. queued prompts), so leave the shell
    ;; as it was, cleanup included, rather than start a second one.
    (unless (kill-buffer shell-buffer)
      (with-current-buffer shell-buffer
        (setq-local agent-shell--pending-directory-cleanup
                    pending-directory-cleanup))
      (user-error "Cancelled"))
    (let* ((default-directory shell-dir)
           (new-shell-buffer (agent-shell--start
                              :config config
                              :launch-cookie launch-cookie
                              :session-strategy strategy
                              :session-id session-id
                              :buffer-name shell-buffer-name
                              :fixed-buffer-name fixed-name
                              :new-session t
                              :no-focus t)))
      (when pending-directory-cleanup
        (with-current-buffer new-shell-buffer
          (setq-local agent-shell--pending-directory-cleanup
                      pending-directory-cleanup)))
      (if (or from-viewport agent-shell-prefer-viewport-interaction)
          (agent-shell-viewport--show-buffer
           :shell-buffer new-shell-buffer)
        ;; Reuse the original window(s) when still live
        (if-let* ((live-windows (seq-filter #'window-live-p windows)))
            (progn
              (dolist (window live-windows)
                (set-window-buffer window new-shell-buffer))
              (select-window (car live-windows)))
          (agent-shell--display-buffer new-shell-buffer)))
      new-shell-buffer)))

;;;###autoload
(defun agent-shell-reload ()
  "Reload the current session by restarting with the same session ID.

In a shell whose session couldn't be resumed, retries resuming it.

Works from both shell and viewport buffers."
  (declare (modes agent-shell-mode
                  agent-shell-viewport-view-mode
                  agent-shell-viewport-edit-mode))
  (interactive)
  (let* ((shell-buffer (or (agent-shell--current-shell)
                           (user-error "Not in a shell or viewport buffer")))
         (state (buffer-local-value 'agent-shell--state shell-buffer))
         (session-id (or (map-nested-elt state '(:session :id))
                         (and (eq (agent-shell-status :shell-buffer shell-buffer) 'failed)
                              (map-elt state :resume-session-id)))))
    (unless session-id
      (user-error "No active session to reload"))
    (agent-shell-restart :session-id session-id)))

(cl-defun agent-shell--fork-shell-buffer (&key shell-buffer message-id cursor-id from-viewport)
  "Start a new shell forking SHELL-BUFFER's session.
MESSAGE-ID, when given, forks up to that message instead of the
session's latest turn (see `agent-shell--fork-message-meta').
CURSOR-ID, when given instead, forks the history before that session
cursor (see `agent-shell--make-session-fork-request').
FROM-VIEWPORT controls whether the new buffer is shown via the
viewport or as a plain shell buffer.  Returns the new shell buffer."
  (let ((session-id (map-nested-elt (buffer-local-value 'agent-shell--state shell-buffer)
                                    '(:session :id)))
        (supports-fork (map-elt (buffer-local-value 'agent-shell--state shell-buffer)
                                :supports-session-fork))
        (config (map-elt (buffer-local-value 'agent-shell--state shell-buffer)
                         :agent-config)))
    (unless session-id
      (user-error "No active session to fork"))
    (unless supports-fork
      (user-error "Agent does not support session forking"))
    (let ((new-shell-buffer (agent-shell--start
                             :config config
                             :launch-cookie (agent-shell-launch-cookie shell-buffer)
                             :session-strategy 'new
                             :fork-session-id session-id
                             :fork-message-id message-id
                             :fork-cursor-id cursor-id
                             :new-session t
                             :no-focus t)))
      (if (or from-viewport agent-shell-prefer-viewport-interaction)
          (agent-shell-viewport--show-buffer
           :shell-buffer new-shell-buffer)
        (agent-shell--display-buffer new-shell-buffer))
      new-shell-buffer)))

;;;###autoload
(defun agent-shell-fork (&optional pick)
  "Fork the current session into a new shell.

Creates a new shell that forks the current session's conversation,
leaving the original shell intact.  The new shell shares conversation
history with the original but diverges from this point forward.

With point at an earlier interaction, offer to fork there instead,
leaving out the interactions after it.  Needs an agent announcing
session cursors.  Files aren't forked, so they keep any changes made by
the interactions left out.

With prefix argument PICK, choose which earlier interaction to fork at,
wherever point is.

Works from both shell and viewport buffers.  To fork up to a specific
past message rather than an interaction, use `agent-shell-fork-at-point'."
  (declare (modes agent-shell-mode
                  agent-shell-viewport-view-mode
                  agent-shell-viewport-edit-mode))
  (interactive "P")
  (let* ((from-viewport (or (derived-mode-p 'agent-shell-viewport-view-mode)
                            (derived-mode-p 'agent-shell-viewport-edit-mode)))
         (shell-buffer (or (agent-shell--current-shell)
                           (user-error "Not in a shell or viewport buffer")))
         (state (buffer-local-value 'agent-shell--state shell-buffer)))
    (agent-shell--fork-shell-buffer
     :shell-buffer shell-buffer
     ;; Ask where to fork only when the session can be forked at all.
     :cursor-id (when (and (map-nested-elt state '(:session :id))
                           (map-elt state :supports-session-fork))
                  (with-current-buffer shell-buffer
                    (if pick
                        (agent-shell-fork--read-cursor-id)
                      (agent-shell-fork--confirm-cursor-id))))
     :from-viewport from-viewport)))

(defun agent-shell--stamp-message-id (block-start block-end message-id)
  "Mark BLOCK-START to BLOCK-END as belonging to MESSAGE-ID.

Only the part not carrying it yet.  A streamed message re-renders its
block on every chunk and the block grows by a chunk each time, so
stamping the whole of it re-walks every text-property interval accrued so
far -- the per-chunk O(chunks so far) cost `agent-shell-ui.el' keeps a
block cache to avoid (issue #757).  The stamped run always reached the
previous block end, so searching back from the new one finds the boundary
within the tail instead of crossing the block.

A body only ever grows at the end, but a label rewrite (a subagent tag
arriving, say) replaces text at the head, which that search would walk
straight past.  An unstamped first char is what says so, and costs one
property read to check.

Rendered output carries `read-only t' from
`agent-shell-ui--insert-fragment', so writing over it needs
`inhibit-read-only' the same way the render calls do; without it this
signals `text-read-only' and aborts the notification mid-way."
  (let* ((stamped-head (equal (get-text-property block-start
                                                 'agent-shell-message-id)
                              message-id))
         (from (if stamped-head
                   (or (previous-single-property-change
                        block-end 'agent-shell-message-id nil block-start)
                       block-start)
                 block-start))
         (inhibit-read-only t))
    (when (< from block-end)
      (put-text-property from block-end 'agent-shell-message-id message-id))))

(defun agent-shell--message-id-at-point ()
  "Return the ACP `messageId' of the agent message fragment at point, or nil.
Set by `agent-shell--update-fragment' via its MESSAGE-ID keyword; nil
when point isn't on or after a rendered agent message, or the agent
omitted the optional `messageId' on it.

Falls back to the nearest preceding stamped message when point itself
carries no stamp -- end of buffer and the blank-line padding
`agent-shell-ui.el' inserts after a block both land here, the same gap
`agent-shell-ui--previous-visible-navigatable' walks back across."
  (or (get-text-property (point) 'agent-shell-message-id)
      (save-excursion
        (when-let* ((match (text-property-search-backward
                            'agent-shell-message-id nil
                            (lambda (_old new) new))))
          (prop-match-value match)))))

;;;###autoload
(defun agent-shell-fork-at-point ()
  "Fork the current session up to the agent message at point.

Like `agent-shell-fork', but the new session's history stops right
after the message at point instead of the session's latest turn.

Signals a `user-error' when the agent never advertised claude-agent-acp's
AIR extension, which is what carries the fork point.  Such an agent would
ignore it and fork the latest turn, handing back a session that still
remembers everything you meant to leave behind -- and saying so only
turns up turns later.  Use `agent-shell-fork' when the latest turn is
what you want.

Point must be on a rendered agent message.  Works from both shell and
viewport buffers: `agent-shell--update-fragment' stamps the ACP
`messageId' on both copies of a message it renders."
  (declare (modes agent-shell-mode
                  agent-shell-viewport-view-mode))
  (interactive)
  (let* ((from-viewport (derived-mode-p 'agent-shell-viewport-view-mode))
         (shell-buffer (or (agent-shell--current-shell)
                           (user-error "Not in a shell or viewport buffer"))))
    ;; Checked before point: an agent that never advertised the extension
    ;; fails here regardless of point, and that is the more useful thing to
    ;; tell the user -- "cannot fork from a specific message" over "no
    ;; message at point" says why, not just what.
    (unless (map-elt (buffer-local-value 'agent-shell--state shell-buffer)
                     :supports-fork-point)
      (user-error "This agent cannot fork from a specific message"))
    (let ((message-id (or (agent-shell--message-id-at-point)
                          (user-error "No agent message at point to fork from"))))
      (agent-shell--fork-shell-buffer
       :shell-buffer shell-buffer
       :message-id message-id
       :from-viewport from-viewport))))

(defun agent-shell-rename-session ()
  "Rename the current session, prompting for its new title.

The agent stores the title with the session, so it shows up wherever
the session is listed.  Requires an agent advertising the
`sessionCapabilities.title' capability.

Works from both shell and viewport buffers."
  (declare (modes agent-shell-mode
                  agent-shell-viewport-view-mode
                  agent-shell-viewport-edit-mode))
  (interactive)
  (with-current-buffer (or (agent-shell--current-shell)
                           (user-error "Not in a shell or viewport buffer"))
    (unless (map-nested-elt agent-shell--state '(:session :id))
      (user-error "No active session to rename"))
    (unless (map-elt agent-shell--state :supports-session-set-title)
      (user-error "Agent does not support renaming sessions"))
    (let ((title (read-string "Rename session: "
                              (map-nested-elt agent-shell--state '(:session :title)))))
      (when (string-blank-p title)
        (user-error "Session title must not be empty"))
      (agent-shell--send-request
       :state agent-shell--state
       :client (map-elt agent-shell--state :client)
       :request (acp-make-session-set-title-request
                 :session-id (map-nested-elt agent-shell--state '(:session :id))
                 :title title)
       :on-success (lambda (acp-response)
                     (agent-shell--set-session-title
                      (or (map-elt acp-response 'title) title))
                     (message "Renamed session: %s"
                              (map-nested-elt agent-shell--state '(:session :title))))
       :on-failure (lambda (acp-error _raw-message)
                     (message "Could not rename session: %s"
                              (or (map-elt acp-error 'message) acp-error)))))))

;;;###autoload
(defun agent-shell-resume-session (session-id)
  "Resume an existing agent session by SESSION-ID.

Prompts for agent selection and starts a new shell that resumes
the session identified by SESSION-ID."
  (interactive "sSession ID: ")
  (when (string-empty-p (string-trim session-id))
    (user-error "Session ID cannot be empty"))
  (agent-shell--start :config (or (agent-shell--auto-preferred-config)
                                  (agent-shell-select-config
                                   :prompt "Resume with agent: ")
                                  (error "No agent config found"))
                      :session-id session-id
                      :new-session t))

;;;###autoload
(defun agent-shell-prompt-compose ()
  "Compose an `agent-shell' prompt in a dedicated buffer.

If currently visiting an `agent-shell', transfer latest input."
  (interactive)
  (let ((shell-buffer (agent-shell--shell-buffer)))
    ;; Without viewport interaction, compose is a fire-and-forget pop-up:
    ;; sending should dismiss back to the previous layout rather than kill
    ;; the compose buffer and pull focus into the shell.  Scope this to the
    ;; resolved viewport buffer so the global default is left untouched.
    (unless agent-shell-prefer-viewport-interaction
      (when-let* ((viewport-buffer (agent-shell-viewport--buffer
                                    :shell-buffer shell-buffer)))
        (with-current-buffer viewport-buffer
          (setq-local agent-shell-viewport-dismiss-on-send t))))
    (if-let* (((derived-mode-p 'agent-shell-mode))
              ((shell-maker-point-at-last-prompt-p))
              (input (agent-shell--input)))
        (progn
          ;; Clear shell prompt as it's now
          ;; transferred to the compose buffer.
          ;; Use delete-region to point-max rather than comint-kill-input
          ;; which only deletes to point.  Text appended after point
          ;; (e.g. attachments inserted via save-excursion) would otherwise
          ;; survive and get duplicated on viewport submission.
          (delete-region
           (or (marker-position comint-accum-marker)
               (process-mark (get-buffer-process (current-buffer))))
           (point-max))
          ;; Already in a shell, so its session is established.  Show now.
          (agent-shell-viewport--show-buffer :override input
                                             :edit t
                                             :shell-buffer shell-buffer))
      ;; May create a fresh shell.  Defer the viewport so the session picker
      ;; isn't racing a visible compose buffer.
      (agent-shell--display-viewport-when-ready
       :shell-buffer shell-buffer
       :edit t))))

(cl-defun agent-shell-start (&key config session-id outgoing-request-decorator)
  "Programmatically start shell with CONFIG.

See `agent-shell-make-agent-config' for config format.

SESSION-ID resumes an existing session by its id string.
OUTGOING-REQUEST-DECORATOR is an optional function passed through to
`acp-make-client'.  See its docstring for details."
  (agent-shell--start :config config
                      :no-focus nil
                      :new-session t
                      :session-id session-id
                      :outgoing-request-decorator outgoing-request-decorator))

(cl-defun agent-shell--config-icon (&key config)
  "Create icon string for CONFIG if available and icons are enabled.
Returns nil if no icon should be displayed."
  (and-let* (((display-images-p))
             (icon-filename (if (map-elt config :icon-name)
                                (agent-shell--fetch-agent-icon
                                 (map-elt config :icon-name))
                              (agent-shell--make-agent-fallback-icon
                               (map-elt config :buffer-name) 100)))
             ;; Skip the icon when Emacs can't display this image type
             ;; (e.g. SVG fallback icons on a build without SVG support).
             ((image-supported-file-p icon-filename))
             (image (create-image icon-filename nil nil
                                  :ascent 'center
                                  :height (frame-char-height)
                                  :scale 1)))
    (with-temp-buffer
      (insert-image image)
      (buffer-string))))

(cl-defun agent-shell-select-config (&key prompt)
  "Display PROMPT to select an agent config from `agent-shell-agent-configs'.

When `agent-shell-preferred-agent-config' is set, its configuration is
listed first and offered as the default selection."
  (let* ((configs (agent-shell--resolved-agent-configs))
         (preferred (agent-shell--resolve-preferred-config))
         (configs (if preferred
                      (cons preferred
                            (seq-remove (lambda (config)
                                          (eq (map-elt config :identifier)
                                              (map-elt preferred :identifier)))
                                        configs))
                    configs))
         (choices (mapcar
                   (lambda (config)
                     (cons (propertize
                            (or (map-elt config :mode-line-name)
                                (map-elt config :buffer-name)
                                "Unknown Agent")
                            'agent-shell--icon
                            (when agent-shell-show-config-icons
                              (agent-shell--config-icon :config config)))
                           config))
                   configs))
         (default-name (when preferred (caar choices)))
         (completion-extra-properties '(:category agent-shell-config))
         (completion-styles (cons 'substring completion-styles))
         (selected-name (completing-read
                         (if default-name
                             (format-prompt
                              (string-remove-suffix ": " (or prompt "Select agent"))
                              default-name)
                           (or prompt "Select agent: "))
                         (lambda (string pred action)
                           (if (eq action 'metadata)
                               '(metadata
                                 (category . agent-shell-config)
                                 (display-sort-function . identity)
                                 (cycle-sort-function . identity)
                                 (affixation-function
                                  . agent-shell--icon-affixation))
                             (complete-with-action action (mapcar #'car choices)
                                                   string pred)))
                         nil t nil nil default-name)))
    (map-elt choices selected-name)))

(defun agent-shell-buffers ()
  "Return all shell buffers ordered by recent access.
Includes shells accessed via viewport buffers, preserving visited order."
  (let (shell-buffers seen)
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when-let* ((shell-buffer
                     (cond ((derived-mode-p 'agent-shell-mode)
                            buffer)
                           ((or (derived-mode-p 'agent-shell-viewport-view-mode)
                                (derived-mode-p 'agent-shell-viewport-edit-mode))
                            (agent-shell-viewport--shell-buffer buffer))))
                    ((buffer-local-value 'shell-maker--config shell-buffer)))
          (unless (memq shell-buffer seen)
            (push shell-buffer seen)
            (push shell-buffer shell-buffers)))))
    (nreverse shell-buffers)))

(defun agent-shell-other-buffer ()
  "Switch to other associated buffer (viewport vs shell).

When switching between a viewport view and its shell, point is carried to
the equivalent location: the same interaction and the same offset within
its prompt or response.  From the shell's live prompt, switch to the
viewport's compose buffer instead (carrying an unsent draft, or empty)."
  (declare (modes agent-shell-mode
                  agent-shell-viewport-view-mode
                  agent-shell-viewport-edit-mode))
  (interactive)
  (cond
   ;; Viewport view -> shell.  The shell buffer's point already tracks the
   ;; shown interaction; capture it and point's response offset before
   ;; switching, since switching restores the shell window's own point.
   ((derived-mode-p 'agent-shell-viewport-view-mode)
    (let* ((shell-buffer (or (agent-shell--shell-buffer
                              :viewport-buffer (current-buffer)
                              :no-create t)
                             (user-error "No shell available")))
           (location (agent-shell--point-location
                      (agent-shell-viewport--prompt-start)
                      (agent-shell-viewport--response-start)))
           (pos (with-current-buffer shell-buffer (point))))
      (switch-to-buffer shell-buffer)
      (goto-char pos)
      (when-let* ((location)
                  (start (if (eq (map-elt location :region) :response)
                             (agent-shell--shell-response-start)
                           (shell-maker--prompt-end-position))))
        (goto-char (min (+ start (map-elt location :offset)) (point-max))))))
   ;; Viewport edit -> shell.  No corresponding interaction, just switch.
   ((derived-mode-p 'agent-shell-viewport-edit-mode)
    (switch-to-buffer (or (agent-shell--shell-buffer
                           :viewport-buffer (current-buffer)
                           :no-create t)
                          (user-error "No shell available"))))
   ;; Shell -> viewport.  A nil response start means point is on the live
   ;; prompt (no completed interaction under it), so compose: carry an unsent
   ;; draft into the edit buffer, or start an empty one.  Otherwise show the
   ;; interaction under point, mapping the response offset 1:1 into the
   ;; viewport.
   ((derived-mode-p 'agent-shell-mode)
    (if-let* ((response-start (agent-shell--shell-response-start)))
        (let ((location (agent-shell--point-location
                         (shell-maker--prompt-end-position)
                         response-start))
              (viewport-buffer (agent-shell-viewport--buffer :shell-buffer (current-buffer))))
          (with-current-buffer viewport-buffer
            ;; Show the interaction unless an in-progress compose draft would
            ;; be lost; an empty edit buffer is switched to view.
            (unless (and (derived-mode-p 'agent-shell-viewport-edit-mode)
                         (> (buffer-size) 0))
              (unless (derived-mode-p 'agent-shell-viewport-view-mode)
                (agent-shell-viewport-view-mode))
              (agent-shell-viewport-refresh)))
          (switch-to-buffer viewport-buffer)
          (when (derived-mode-p 'agent-shell-viewport-view-mode)
            (goto-char (or (when-let* ((location)
                                       (start (if (eq (map-elt location :region) :response)
                                                  (agent-shell-viewport--response-start)
                                                (agent-shell-viewport--prompt-start))))
                             (min (+ start (map-elt location :offset)) (point-max)))
                           (point-min))))
          (agent-shell-viewport--recenter))
      (agent-shell-prompt-compose)))
   (t
    (user-error "Not in an agent-shell buffer"))))

(cl-defun agent-shell--shell-buffer-rows (&key buffers force-short-names)
  "Return an alist per shell in BUFFERS, with the columns shell lists show.

Each alist has the shell's :buffer, :icon, :name, :status, :title,
:last-activity-time (see `agent-shell-last-activity-time') and
:location (its abbreviated `default-directory', without a trailing slash).

The agent-name prefix each buffer name carries (for example
\"Claude @ \") is stripped from :name to reduce clutter when every
shell belongs to the same agent type, or when FORCE-SHORT-NAMES is
non-nil (which strips each shell's own prefix regardless of whether the
shells share an agent type).

For example, two Claude shells in project \"proj\":

  (((:buffer . #<buffer Claude @ proj: Fix flaky tests>) (:icon . nil)
    (:name . \"proj\") (:status . \"ready\") (:title . \"Fix flaky tests\")
    (:last-activity-time . (26935 12345 0 0)) (:location . \"~/src/proj\"))
   ((:buffer . #<buffer Claude @ proj<2>>) (:icon . nil)
    (:name . \"proj<2>\") (:status . \"busy\") (:title . \"\")
    (:last-activity-time . nil) (:location . \"~/src/proj\")))"
  (let* ((entries (mapcar
                   (lambda (buffer)
                     (with-current-buffer buffer
                       (let ((base-buffer-name
                              (when (eq agent-shell-buffer-name-format
                                        'agent-shell-buffer-name-with-title)
                                (map-elt agent-shell--state :base-buffer-name))))
                         (list (cons :buffer buffer)
                               (cons :icon (when agent-shell-show-config-icons
                                             (agent-shell--config-icon
                                              :config (map-elt agent-shell--state
                                                               :agent-config))))
                               (cons :name (if base-buffer-name
                                               (replace-regexp-in-string "<[0-9]+>\\'" ""
                                                                         base-buffer-name)
                                             (buffer-name buffer)))
                               (cons :unique-name (or base-buffer-name
                                                      (buffer-name buffer)))
                               (cons :agent-identifier
                                     (map-nested-elt agent-shell--state
                                                     '(:agent-config :identifier)))
                               ;; The config's `:buffer-name' is the agent's
                               ;; display name (e.g. "Claude"), the same value
                               ;; `agent-shell--format-buffer-name' builds from.
                               (cons :buffer-name-prefix
                                     (agent-shell--buffer-name-prefix
                                      (map-nested-elt agent-shell--state
                                                      '(:agent-config :buffer-name))))
                               (cons :status (symbol-name (agent-shell-status)))
                               (cons :title (or (agent-shell--short-session-title
                                                 (map-nested-elt agent-shell--state
                                                                 '(:session :title)))
                                                ""))
                               (cons :last-activity-time (agent-shell-last-activity-time))
                               (cons :location (directory-file-name
                                                 (abbreviate-file-name default-directory)))))))
                   buffers))
         (agent-identifiers (mapcar (lambda (e)
                                      (map-elt e :agent-identifier))
                                    entries))
         (homogeneous (seq-every-p (lambda (id)
                                     (eq id (seq-first agent-identifiers)))
                                   agent-identifiers)))
    (mapcar
     (lambda (e)
       ;; Names keep their <N> only when another shell shares both
       ;; name and title, so the two can still be told apart.
       (let ((name (if (seq-some (lambda (other)
                                   (and (not (eq other e))
                                        (equal (map-elt other :name)
                                               (map-elt e :name))
                                        (equal (map-elt other :title)
                                               (map-elt e :title))))
                                 entries)
                       (map-elt e :unique-name)
                     (map-elt e :name))))
         (list (cons :buffer (map-elt e :buffer))
               (cons :icon (map-elt e :icon))
               (cons :name (if (and (or force-short-names homogeneous)
                                    (map-elt e :buffer-name-prefix))
                               (string-remove-prefix (map-elt e :buffer-name-prefix) name)
                             name))
               (cons :status (map-elt e :status))
               (cons :title (map-elt e :title))
               (cons :last-activity-time (map-elt e :last-activity-time))
               (cons :location (map-elt e :location)))))
     entries)))

(cl-defun agent-shell--truncate-location (&key location max-width)
  "Return LOCATION cut to MAX-WIDTH by dropping its start.

The end of a location is what tells shells apart, so it is kept, as in
agent-shell-marginalia.

For example:

  (agent-shell--truncate-location
   :location \"~/src/worktrees/fix-flaky-tests\" :max-width 20)
    => \"…ees/fix-flaky-tests\""
  (if (> (string-width location) max-width)
      (concat "…" (substring location (- (length location) (1- max-width))))
    location))

(defun agent-shell--format-relative-time (time)
  "Return how long ago TIME was, in its largest whole unit, or nil if TIME is.

Under a minute is \"now\".  Months are 30 days and years 365.

For example, with TIME 3 minutes ago:

  (agent-shell--format-relative-time time)
    => \"3m\"

and with TIME 2 hours and 50 minutes ago => \"2h\"."
  (when time
    (let ((seconds (float-time (time-subtract nil time))))
      (seq-some (lambda (unit)
                  (when (< seconds (nth 1 unit))
                    (if (nth 2 unit)
                        (format "%d%s" (/ seconds (nth 2 unit)) (nth 0 unit))
                      (nth 0 unit))))
                `(("now" 60 nil)
                  ("m" 3600 60)
                  ("h" 86400 3600)
                  ("d" 604800 86400)
                  ("w" 2592000 604800)
                  ("mo" 31536000 2592000)
                  ("y" ,1.0e+INF 31536000))))))

(defun agent-shell--status-face (status)
  "Return the face shell lists show STATUS in.

For example:

  (agent-shell--status-face \"busy\")
    => agent-shell-warning"
  (pcase status
    ("busy" 'agent-shell-warning)
    ("blocked" 'agent-shell-error)
    ("failed" 'agent-shell-error)
    (_ 'agent-shell-success)))

(cl-defun agent-shell--read-shell-buffer (&key prompt buffers force-short-names)
  "Read an `agent-shell-mode' buffer via `completing-read'.
Each candidate shows the agent icon, buffer name, status, time since
last activity, session title and location in aligned columns (see
`agent-shell--shell-buffer-rows', which FORCE-SHORT-NAMES is passed
to).  All but the icon can be matched.
Locations sit flush with the window's right edge, cut to a third of its
width (see `agent-shell--truncate-location').

PROMPT is the prompt string (defaults to \"Agent shell buffer: \").
BUFFERS is the list of buffers to choose from, defaulting to
`agent-shell-buffers'.

Returns the chosen shell buffer.  Signals a `user-error' when no
buffers are available or nothing was selected."
  (let* ((rows (agent-shell--shell-buffer-rows
                :buffers (or buffers
                             (agent-shell-buffers)
                             (user-error "No agent-shell buffers"))
                :force-short-names force-short-names))
         (name-width (apply #'max (mapcar (lambda (row)
                                            (length (map-elt row :name)))
                                          rows)))
         (status-width (apply #'max (mapcar (lambda (row)
                                              (length (map-elt row :status)))
                                            rows)))
         (actives (mapcar (lambda (row)
                            (or (agent-shell--format-relative-time
                                 (map-elt row :last-activity-time))
                                ""))
                          rows))
         (active-width (apply #'max (mapcar #'length actives)))
         ;; Stash the icon as a text property so it can be supplied as an
         ;; affixation prefix later; this keeps the icon out of the candidate
         ;; text so `completing-read' matching doesn't see the leading space.
         (choices (seq-mapn
                   (lambda (row active)
                     (cons (propertize
                            (concat
                             (string-pad (propertize (map-elt row :name)
                                                     'face 'agent-shell-buffer-name)
                                         (1+ name-width))
                             (string-pad (propertize (map-elt row :status)
                                                     'face (agent-shell--status-face
                                                            (map-elt row :status)))
                                         (1+ status-width))
                             (when (> active-width 0)
                               (concat (propertize (string-pad active active-width nil t)
                                                   'face 'agent-shell-session-date)
                                       " "))
                             (propertize (map-elt row :title)
                                         'face 'agent-shell-session-title)
                             " "
                             (let ((location (agent-shell--truncate-location
                                              :location (map-elt row :location)
                                              :max-width (/ (window-width (minibuffer-window)) 3))))
                               ;; Flush with the window's right edge.
                               (concat (propertize " " 'display
                                                   `(space :align-to
                                                           (- right ,(1+ (string-width location)))))
                                       (propertize location
                                                   'face 'agent-shell-session-directory))))
                            'agent-shell--icon (map-elt row :icon))
                           (map-elt row :buffer)))
                   rows actives))
         ;; Bind `this-command' so completion frameworks don't append
         ;; "(nil)" to each candidate (see `agent-shell--prompt-select-session').
         (this-command 'agent-shell--read-shell-buffer)
         (completion-styles (cons 'substring completion-styles))
         (selection (completing-read
                     (or prompt "Agent shell buffer: ")
                     (lambda (string pred action)
                       (if (eq action 'metadata)
                           '(metadata
                             (display-sort-function . identity)
                             (cycle-sort-function . identity)
                             (affixation-function
                              . agent-shell--icon-affixation))
                         (complete-with-action action (mapcar #'car choices)
                                               string pred)))
                     nil t)))
    (or (map-elt choices selection)
        (user-error "Nothing selected"))))

(defun agent-shell--icon-affixation (candidates)
  "Return CANDIDATES annotated with the agent icon as a display-only prefix.
Reads the icon from the `agent-shell--icon' text property so leading
icon characters do not participate in `completing-read' matching."
  (mapcar (lambda (candidate)
            (let ((icon (get-text-property 0 'agent-shell--icon candidate)))
              (list candidate
                    (if icon (concat icon " ") "")
                    "")))
          candidates))

(defun agent-shell-switch-buffer ()
  "Switch to another `agent-shell-mode' buffer via `completing-read'.
When `agent-shell-prefer-viewport-interaction' is non-nil and an
associated viewport buffer exists, switch to that instead."
  (interactive)
  (let ((shell-buffer (agent-shell--read-shell-buffer
                       :prompt "Switch to agent-shell buffer: ")))
    (switch-to-buffer (or (when agent-shell-prefer-viewport-interaction
                            (agent-shell-viewport--buffer
                             :shell-buffer shell-buffer
                             :existing-only t))
                          shell-buffer))))

(defun agent-shell-version ()
  "Show `agent-shell' mode version."
  (interactive)
  (message "agent-shell v%s" agent-shell--version))

(cl-defun agent-shell-session-id (&key shell-buffer)
  "Return the ACP session ID, or nil when no session is active.

When SHELL-BUFFER is non-nil, read that buffer instead of the current one.

A stable public API for packages that integrate with `agent-shell'
programmatically.  Resolve a shell buffer from a viewport (or the
surrounding project) with `agent-shell-shell-buffer'.

Example:
  (agent-shell-session-id)
  (agent-shell-session-id
   :shell-buffer (agent-shell-shell-buffer :no-error t :no-create t))"
  (with-current-buffer (or shell-buffer (current-buffer))
    (map-nested-elt agent-shell--state '(:session :id))))

(cl-defun agent-shell-session-title (&key shell-buffer)
  "Return the session title, or nil when the agent hasn't provided one.

When SHELL-BUFFER is non-nil, read that buffer instead of the current one.

A stable public API for packages that integrate with `agent-shell'
programmatically.  Resolve a shell buffer from a viewport (or the
surrounding project) with `agent-shell-shell-buffer'.  Subscribe to
`session-title-changed' (see `agent-shell-subscribe-to') to follow it.

Example:
  (agent-shell-session-title)
    => \"Fix flaky viewport tests\""
  (with-current-buffer (or shell-buffer (current-buffer))
    (map-nested-elt agent-shell--state '(:session :title))))

(cl-defun agent-shell-last-activity-time (&key shell-buffer)
  "Return the time of the latest shell activity, or nil if none yet.

Activity is either a submitted prompt or an incoming agent notification.
The time is a Lisp timestamp, as returned by `current-time'.

Until its first prompt, a shell returns the time it started or, if
restored from a saved session, the time saved with it.  For example, a
session last active yesterday and restored just now returns yesterday's
time.

When SHELL-BUFFER is non-nil, read that buffer instead of the current one.

A stable public API for packages that integrate with `agent-shell'
programmatically.  Resolve a shell buffer from a viewport (or the
surrounding project) with `agent-shell-shell-buffer'.

Example:
  (agent-shell-last-activity-time)
  (agent-shell-last-activity-time
   :shell-buffer (agent-shell-shell-buffer :no-error t :no-create t))"
  (with-current-buffer (or shell-buffer (current-buffer))
    (map-elt agent-shell--state :last-activity-time)))

(cl-defun agent-shell-initialized-p (&key shell-buffer)
  "Return non-nil once the shell has finished initializing.

Initializing covers the ACP handshake, authentication, the session and
any default model, session mode and config options.  Until then, wait
for the `init-finished' event (see `agent-shell-subscribe-to').

When SHELL-BUFFER is non-nil, read that buffer instead of the current one.
Signal an error if the buffer read is not a shell.

A stable public API for packages that integrate with `agent-shell'
programmatically.  Resolve a shell buffer from a viewport (or the
surrounding project) with `agent-shell-shell-buffer'.

Example:
  (agent-shell-initialized-p)
  => t"
  (with-current-buffer (or shell-buffer (current-buffer))
    (unless (derived-mode-p 'agent-shell-mode)
      (error "Not an agent-shell buffer: %s" (buffer-name)))
    ;; TODO: Remove after 2026-12-07.
    ;; State made before `:init-finished' existed: a session means
    ;; initialization already finished.
    (if (assq :init-finished agent-shell--state)
        (map-elt agent-shell--state :init-finished)
      (map-nested-elt agent-shell--state '(:session :id)))))

(cl-defun agent-shell-config-options (&key shell-buffer)
  "Return the config options the agent advertises, or nil if none.

Each option is an alist holding :id, :name, :description, :category,
:type, :current-value and :options, where :options lists the values
the option accepts, each with :value, :name and :description.
Returns a copy, so modifying it leaves the shell's state untouched.

When SHELL-BUFFER is non-nil, read that buffer instead of the current one.
Signal an error if the buffer read is not a shell, or not yet
`agent-shell-initialized-p'.

A stable public API for packages that integrate with `agent-shell'
programmatically.  Resolve a shell buffer from a viewport (or the
surrounding project) with `agent-shell-shell-buffer'.

Example:
  (agent-shell-config-options)
  => \\='(((:id . \"model\")
        (:category . \"model\")
        (:current-value . \"opus\")
        (:options . (((:value . \"opus\")
                      (:name . \"Opus\"))
                     ...)))
       ((:id . \"effort\")
        (:category . \"thought_level\")
        ...))"
  (with-current-buffer (or shell-buffer (current-buffer))
    (unless (agent-shell-initialized-p)
      (error "Shell not initialized yet: %s" (buffer-name)))
    (copy-tree (agent-shell--config-options agent-shell--state))))

(cl-defun agent-shell-config-option (&key shell-buffer id category)
  "Return the config option with ID or in CATEGORY, or nil if none.

Pass exactly one of ID or CATEGORY.  CATEGORY is an ACP category such
as \"thought_level\".  Agents may omit categories, so an option without
one is only found by ID.  Signal an error when several options share
CATEGORY, naming their ids so one can be passed as ID instead.

Returns a copy, shaped like the entries of `agent-shell-config-options'.

When SHELL-BUFFER is non-nil, read that buffer instead of the current one.
Signal an error if the buffer read is not a shell, or not yet
`agent-shell-initialized-p'.

A stable public API for packages that integrate with `agent-shell'
programmatically.  Resolve a shell buffer from a viewport (or the
surrounding project) with `agent-shell-shell-buffer'.

Example:
  (agent-shell-config-option :category \"thought_level\")
  => \\='((:id . \"effort\")
       (:category . \"thought_level\")
       (:current-value . \"low\")
       (:options . (((:value . \"low\")
                     (:name . \"Low\"))
                    ...)))"
  (with-current-buffer (or shell-buffer (current-buffer))
    (unless (agent-shell-initialized-p)
      (error "Shell not initialized yet: %s" (buffer-name)))
    (copy-tree (agent-shell--config-option-find
                :state agent-shell--state
                :id id
                :category category))))

(cl-defun agent-shell-config-option-value (&key shell-buffer id category)
  "Return the current value of the config option, or nil if none.

ID and CATEGORY find the option as in `agent-shell-config-option'.

When SHELL-BUFFER is non-nil, read that buffer instead of the current one.
Signal an error if the buffer read is not a shell, or not yet
`agent-shell-initialized-p'.

A stable public API for packages that integrate with `agent-shell'
programmatically.  Resolve a shell buffer from a viewport (or the
surrounding project) with `agent-shell-shell-buffer'.

Example:
  (agent-shell-config-option-value :category \"thought_level\")
  => \"low\""
  (map-elt (agent-shell-config-option :shell-buffer shell-buffer
                                      :id id
                                      :category category)
           :current-value))

(cl-defun agent-shell-set-config-option-value (&key shell-buffer id category
                                                    value on-success on-failure)
  "Ask the agent to set the config option to VALUE.

ID and CATEGORY find the option as in `agent-shell-config-option'.

ON-SUCCESS is called with an alist holding :config-option, the option
as the agent reports it after the change.  ON-FAILURE is called with
an alist holding :acp-error.  Signal an error when the buffer used is
not a shell, is not yet `agent-shell-initialized-p', or its agent
advertises no such option.

When SHELL-BUFFER is non-nil, use that buffer instead of the current one.

A stable public API for packages that integrate with `agent-shell'
programmatically.  Resolve a shell buffer from a viewport (or the
surrounding project) with `agent-shell-shell-buffer'.

Example:
  (agent-shell-set-config-option-value
   :category \"thought_level\"
   :value \"high\"
   :on-success (lambda (result)
                 (map-nested-elt result \\='(:config-option :current-value))))
  ;; ON-SUCCESS returns \"high\""
  (with-current-buffer (or shell-buffer (current-buffer))
    (unless (agent-shell-initialized-p)
      (error "Shell not initialized yet: %s" (buffer-name)))
    (if-let* ((config-option (agent-shell--config-option-find
                              :state (agent-shell--state)
                              :id id
                              :category category)))
        (agent-shell--set-session-config-option
         :config-id (map-elt config-option :id)
         :value value
         :on-success (lambda ()
                       (when on-success
                         (funcall on-success
                                  `((:config-option . ,(agent-shell--config-option-get
                                                        :state (agent-shell--state)
                                                        :id (map-elt config-option :id)))))))
         :on-failure (when on-failure
                       (lambda (acp-error _raw-message)
                         (funcall on-failure `((:acp-error . ,acp-error))))))
      (error "Agent advertises no %s option" (or id category)))))

(defun agent-shell-copy-session-id ()
  "Copy the current session ID to the kill ring."
  (declare (modes agent-shell-mode))
  (interactive)
  (unless (derived-mode-p 'agent-shell-mode)
    (user-error "Not in a shell"))
  (if-let* ((session-id (agent-shell-session-id)))
      (progn
        (kill-new session-id)
        (message "Copied session ID: %s" session-id))
    (user-error "No active session")))

(defun agent-shell-copy-session-name ()
  "Copy the name other agent sessions use to message this one.

It is the name the agent's `/list-agents' shows for \"This session\",
such as \"agent-shell-74 [5223af]\".  The agent reports it, and again
whenever it changes; only the forks of claude-agent-acp and omp do.

Works from both shell and viewport buffers."
  (declare (modes agent-shell-mode
                  agent-shell-viewport-view-mode
                  agent-shell-viewport-edit-mode))
  (interactive)
  (let* ((shell (or (agent-shell--current-shell)
                    (user-error "Not in a shell or viewport buffer")))
         (name (or (map-nested-elt (buffer-local-value 'agent-shell--state shell)
                                   '(:session :messaging-name))
                   (user-error "The agent has not reported a session name"))))
    (kill-new name)
    (message "Copied session name: %s" name)))

(defun agent-shell-copy-last-output ()
  "Copy the last agent output to the kill ring.

Copies the most recent output wherever point is, so the latest response
can be grabbed without leaving an earlier one being read.

Copies the rendered text, exactly what `kill-ring-save' over the same
region yields, including the body of any collapsed section.  Use
`agent-shell-copy-as-markdown' to recover the agent's original markdown
instead."
  (declare (modes agent-shell-mode))
  (interactive)
  (unless (derived-mode-p 'agent-shell-mode)
    (user-error "Not in a shell"))
  (if-let* ((process (get-buffer-process (current-buffer))))
      (save-mark-and-excursion
        ;; `shell-maker-mark-output' marks the output at point, and only
        ;; falls back to the last one when point is at the latest prompt.
        ;; Go there first so scrolled-back point never picks an older one.
        (goto-char (process-mark process))
        (shell-maker-mark-output)
        (copy-region-as-kill (region-beginning) (region-end)))
    (user-error "No agent running"))
  (message "Copied last output"))

(defun agent-shell--buffer-markdown-substring (beg end)
  "Return the text between BEG and END as markdown, structure included.

The shell shows structure the reconstructed markdown has no way to
express: whose turn a passage belongs to, and which tool call a body
sits under.  Both are drawn as chrome (a covered prompt, a fold
triangle), so a plain reconstruction pastes them as terminal glyphs or
loses them.  This renders them as headings instead: a turn opens `#', a
group of tool calls `##', and a tool call `###'.  A group owns the
fragments below it rather than a body of its own, so its children sit
one level under it.

The agent's own headings are pushed down to sit under those, by as many
levels as still fit inside the six markdown allows.  A response already
reaching `######' is left where it is rather than flattened, so nothing
is ever silently merged into a level it did not have.

A fragment whose body falls outside the region still gets its heading,
with `...' standing in for the body, so a partial copy keeps the shape
of what it came from.

For example, a copied tool call renders as:

  # Claude

  ### Read README.org

  file contents"
  (let ((deepen (if-let* ((deepest (agent-shell-markdown-deepest-header beg end)))
                    (min 3 (max 0 (- 6 deepest)))
                  3))
        (parts nil)
        (headed nil)
        (pos beg))
    (while (< pos end)
      (let ((section (get-text-property pos 'agent-shell-ui-section))
            (turn (agent-shell-chat--turn-label-at pos))
            (hidden (agent-shell-chat--hidden-range-at pos))
            ;; Break wherever any of the three kinds of structure starts or
            ;; stops.  They do not line up with each other, so sampling only
            ;; one kind's boundaries steps straight over the others.
            (next (min end
                       (or (next-single-property-change
                            pos 'agent-shell-ui-section nil end)
                           end)
                       (or (next-single-property-change
                            pos 'shell-maker--marker nil end)
                           end)
                       (next-overlay-change pos))))
        (when turn
          (push (format "\n\n# %s\n\n" turn) parts))
        (cond
         ;; The fold triangle says "collapsed" about a body the copy
         ;; carries anyway, and means nothing in a document.
         ((eq section 'indicator))
         ((get-text-property pos 'shell-maker--marker))
         ((eq section 'label-left)
          (when headed
            (push "...\n\n" parts))
          (let ((group (eq (map-elt (get-text-property pos 'agent-shell-ui-state) :kind)
                           'group)))
            (push (format "%s %s\n\n"
                          (if group "##" "###")
                          (string-trim (agent-shell-markdown-reconstruct pos next)))
                  parts)
            ;; A group heads the fragments below it, so it is not itself left
            ;; wanting a body.
            (setq headed (not group))))
         ;; Chat mode covers the shell prompt with an overlay `display', so
         ;; the buffer text under it is chrome the heading above replaces.
         (hidden
          (setq next (min end (map-elt hidden :end))))
         (t
          (let ((text (agent-shell-markdown-reconstruct pos next deepen)))
            (unless (string-blank-p text)
              (setq headed nil))
            (push text parts))))
        (setq pos next)))
    (when headed
      (push "..." parts))
    ;; Headings bring their own blank line and so does the buffer text they
    ;; sit above, which would otherwise stack up as gaps in the paste.
    (string-trim (replace-regexp-in-string
                  (rx "\n" (>= 2 "\n")) "\n\n"
                  (apply #'concat (nreverse parts))))))

(defun agent-shell-copy-as-markdown (beg end)
  "Copy the region between BEG and END to the kill ring as markdown.

A plain copy yields exactly the visible (rendered) text, with no
markup, handy for pasting a command straight into a terminal.
This command instead reconstructs the agent's original markdown for
every rendered construct fully contained in the region: `**bold**'
\(including nested `**bold _and italic_**'), `## headings', links,
fenced code blocks with their ```language fences, and tables.  A
construct only partially selected (for example a single line of a
code block) is copied verbatim as shown.

Structure the shell draws as chrome becomes headings: a turn opens
`#' and a tool call `##', with the agent's own headings pushed
underneath.  See `agent-shell--buffer-markdown-substring'.

Interactively, operates on the active region."
  (declare (modes agent-shell-mode))
  (interactive "r")
  (kill-new (agent-shell--buffer-markdown-substring beg end))
  (setq deactivate-mark t)
  (message "Copied as markdown"))

(defun agent-shell-copy-link-url-at-point (&optional pos)
  "Copy the rendered Markdown link URL at POS (or point) to the kill ring.

Rendered links show only their title; this recovers the target URL
from the `agent-shell-markdown-url' text property the renderer leaves
behind.  Signals a `user-error' when point is not on a link."
  (declare (modes agent-shell-mode
                  agent-shell-viewport-view-mode))
  (interactive)
  (if-let* ((url (agent-shell-markdown-link-url-at-point pos)))
      (progn
        (kill-new url)
        (message "Link copied: %s" url))
    (user-error "No link at point")))

(define-obsolete-function-alias 'agent-shell-copy-source-block-at-point
  #'agent-shell-markdown-copy-source-block-at-point "1.0.10")

(defun agent-shell-copy-dwim ()
  "Copy the region, or the rendered markdown element at point.

With an active region, runs `kill-ring-save'.  Otherwise copies the
innermost element at point, checked in this order:

  - Link: see `agent-shell-copy-link-url-at-point'.
  - Table cell: see `agent-shell-markdown-copy-table-cell-at-point'.
  - Code block body: see `agent-shell-markdown-copy-source-block-at-point'.
  - Blockquote: see `agent-shell-markdown-copy-blockquote-at-point'.

Falls back to `kill-ring-save' when point is on none of them.

For example, with point on \"docs\" in a table cell rendered from
\"[docs](https://example.com)\", copies \"https://example.com\"."
  (declare (modes agent-shell-mode
                  agent-shell-viewport-view-mode))
  (interactive)
  (cond
   ((region-active-p)
    (call-interactively #'kill-ring-save))
   ((agent-shell-markdown-link-url-at-point)
    (agent-shell-copy-link-url-at-point))
   ((agent-shell-markdown-table-cell-at-point)
    (agent-shell-markdown-copy-table-cell-at-point))
   ((agent-shell-markdown-source-block-at-point)
    (agent-shell-markdown-copy-source-block-at-point))
   ((agent-shell-markdown-blockquote-at-point)
    (agent-shell-markdown-copy-blockquote-at-point))
   (t
    (call-interactively #'kill-ring-save))))

(cl-defun agent-shell--permission-pending-p (&key shell-buffer tool-call-id)
  "Return non-nil if a permission request is pending.
When SHELL-BUFFER is non-nil, check that buffer instead of the current one.
When TOOL-CALL-ID is non-nil, check only that specific tool call.
When nil, check if any permission request is pending."
  (with-current-buffer (or shell-buffer (current-buffer))
    (if tool-call-id
        (map-nested-elt (map-elt (agent-shell--state) :tool-calls)
                        (list tool-call-id :permission-request-id))
      (seq-some (lambda (entry)
                  (map-elt (cdr entry) :permission-request-id))
                (map-elt (agent-shell--state) :tool-calls)))))

(cl-defun agent-shell-status (&key shell-buffer)
  "Return the status of the agent shell as a symbol.
When SHELL-BUFFER is non-nil, check that buffer instead of the current one.

Returns one of:
  `failed'  - Shell can't be used, for example its session couldn't
              be resumed (see `:failure' in `agent-shell--state').
  `busy'    - Agent is actively processing.
  `blocked' - Agent is waiting for a permission response.
  `ready'   - Agent is idle and ready for input."
  (with-current-buffer (or shell-buffer (current-buffer))
    (cond
     ((map-elt agent-shell--state :failure) 'failed)
     ((and (shell-maker-busy)
           (or (agent-shell--permission-pending-p)
               (agent-shell-elicitation--pending-p))) 'blocked)
     (t
      (if (shell-maker-busy)
          'busy
        'ready)))))

(defun agent-shell--sync-status ()
  "Emit `status-changed' if `agent-shell-status' moved since last emitted.

Runs on heartbeat ticks (see `agent-shell--make-heartbeat-handler'),
which cover turns starting and permission requests blocking or
unblocking them, and on `shell-maker-finish-output-hook', which covers
turns ending.

For example, submitting a prompt emits `status-changed' with :status
`busy', and the turn ending emits it again with `ready'."
  (when-let* ((status (ignore-errors (agent-shell-status)))
              ((not (eq status (map-elt (agent-shell--state) :status)))))
    (map-put! (agent-shell--state) :status status)
    (agent-shell--emit-event :event 'status-changed
                             :data (list (cons :status status)))))

(cl-defun agent-shell-steering-supported-p (&key shell-buffer)
  "Return non-nil when the agent accepts a prompt steered into a running turn.
When SHELL-BUFFER is non-nil, check that buffer instead of the current one.

Steering is an ACP extension rather than part of the spec, so the agent
advertises it in the `initialize' response's top-level `_meta' as
`steering.supported'.  See `agent-shell-experimental--send-steering'."
  (with-current-buffer (or shell-buffer (current-buffer))
    (map-elt agent-shell--state :supports-steering)))

(defun agent-shell-interrupt (&optional force)
  "Interrupt in-progress request and reject all pending permissions.
When FORCE is non-nil, skip confirmation prompt.

A subagent's permissions and forms stay open: it can keep running, and
the agent reports or withdraws those of one that stopped.
See also `agent-shell-confirm-interrupt'."
  (declare (modes agent-shell-mode))
  (interactive)
  (unless (derived-mode-p 'agent-shell-mode)
    (error "Not in a shell"))
  (cond ((map-nested-elt (agent-shell--state) '(:session :id))
         (when (or force (agent-shell-interrupt-confirmed-p))
           ;; First cancel all pending permission requests
           (map-do
            (lambda (tool-call-id tool-call-data)
              (when (and (map-elt tool-call-data :permission-request-id)
                         (not (map-elt tool-call-data :subagent-session-id)))
                (agent-shell--send-permission-response
                 :client (map-elt (agent-shell--state) :client)
                 :request-id (map-elt tool-call-data :permission-request-id)
                 :cancelled t
                 :state (agent-shell--state)
                 :tool-call-id tool-call-id)))
            (map-elt (agent-shell--state) :tool-calls))
           ;; Then cancel any form still waiting on an answer, or the
           ;; agent keeps waiting for one that is never coming.
           (agent-shell-elicitation--cancel-pending :state (agent-shell--state))
           ;; Then send the cancel notification
           (acp-send-notification
            :client (map-elt (agent-shell--state) :client)
            :notification (acp-make-session-cancel-notification
                           :session-id (map-nested-elt (agent-shell--state) '(:session :id))
                           :reason "User cancelled"))
           ;; The cancel stops a turn a steer started too, so the queue no
           ;; longer has a detached turn to wait on.  A steer still in
           ;; flight settles the pause itself.
           (when (eq (map-elt (agent-shell--state) :prompt-queue-paused) 'detached-turn)
             (map-put! (agent-shell--state) :prompt-queue-paused nil))))
        (t
         ;; No session id means the agent is still bootstrapping, so there
         ;; is no turn to cancel.  Refuse exactly as `agent-shell-submit'
         ;; does while the session is coming up: the shell is not ready,
         ;; and waiting is the answer to both.
         ;;
         ;; Shutting the client down here instead left the shell with
         ;; neither a client nor a session, and nothing re-bootstraps one,
         ;; so the buffer could only be killed.  That was worse than doing
         ;; nothing: it wedged the very prompt the user was typing into.
         ;; `agent-shell-restart' (or killing the buffer) is how to abandon
         ;; a bootstrap that never finishes.
         (agent-shell--user-error-if-failed)
         (user-error "Starting agent, please wait"))))

(cl-defun agent-shell--make-shell-maker-config (&key prompt prompt-regexp)
  "Create `shell-maker' configuration with PROMPT and PROMPT-REGEXP."
  (make-shell-maker-config
   :name "agent"
   ;; Alongside `agent-shell--global-file' files.
   :files-dir-name "agent-shell"
   :omit-history t
   :prompt prompt
   :prompt-regexp prompt-regexp
   :execute-command
   (lambda (command shell)
     ;; shell-maker has just committed the input and is about to hand the
     ;; turn over.  Bring the prompt back before anything renders, so there
     ;; is somewhere to type for the whole turn and every write has a prompt
     ;; to land above (see `agent-shell-persistent-prompt-enabled').
     (when agent-shell-persistent-prompt-enabled
       (agent-shell--print-prompt))
     (agent-shell--handle
      :command command
      :shell-buffer (map-elt shell :buffer)))))

(defun agent-shell--filter-buffer-substring (start end &optional delete)
  "Return the text between START and END, adjusted for copying.
If DELETE is non-nil, delete the text between START and END.

What the buffer shows is what gets copied: chat mode's labels come along
and the prompt and marker they cover do not, since it draws them with
overlays rather than text (see `agent-shell-chat--displayed-substring').

A paste elsewhere should give plain characters rather than agent-shell's
implementation, so every text property is dropped: our faces, keymaps,
cursor sensors, display overrides and internal markers all go.  One
\"> \" per line goes too, from text `agent-shell--block-quote' marked,
so a quoted reply copies as the plain text it shows.

Deciding this at copy time rather than on insertion keeps one copy
meaning one thing: a `yank-handler' would rewrite for `yank' while the
system clipboard and isearch kept the raw \"> \".

`agent-shell-markdown-replace-markup' renders by rewriting markup in
place, so the buffer already holds rendered text and there is nothing
here to strip beyond those properties.

shell-maker's structural markers go as well.  They are invisible on
screen, so a copy spanning a prompt would otherwise carry
\"<shell-maker-end-of-prompt>\" and friends into the kill ring, text the
user never saw.

A collapsed fold indicator is also pointed down, since the body it hides
is copied along with it.

For example, copying a collapsed thought:

  \"▶ Thought\\nSo the user wants...\"
  => \"▼ Thought\\nSo the user wants...\"

or copying across a prompt boundary:

  \"ask<shell-maker-end-of-prompt>\\nanswer\"
  => \"ask\\nanswer\"

START and END may be given in either order, like the stock
`buffer-substring': a reversed range (START > END, e.g. a right-to-left
mouse selection or a kill where mark > point) is normalized."
  (let* ((beg (min start end))
         (fin (max start end))
         ;; Chat mode hides the prompt and shell-maker's marker behind
         ;; overlay `display' and draws its labels with `before-string', so
         ;; buffer text and screen disagree.  Follow the screen.
         (text (agent-shell-chat--displayed-substring beg fin)))
    (when delete
      (delete-region beg fin))
    ;; Point collapsed indicators down before the properties go, since this
    ;; keys on the UI's own property, leaving a `▶' the agent wrote in its
    ;; response alone.  Skipped when the text holds none, as every kill in the
    ;; buffer lands here, prompt edits included.  Indicators carry `read-only',
    ;; which travels with the text into the temp buffer and would otherwise
    ;; block `replace-match'.
    (when (string-search "▶" text)
      (setq text
            (with-temp-buffer
              (let ((inhibit-read-only t))
                (insert text)
                (goto-char (point-min))
                (while (search-forward "▶" nil t)
                  (when (eq (get-text-property (match-beginning 0)
                                               'agent-shell-ui-section)
                            'indicator)
                    (replace-match "▼" t t)))
                (buffer-string)))))
    ;; Drop shell-maker's markers, keyed on the property it tags them with
    ;; rather than on their text, so a response that merely mentions
    ;; "<shell-maker-end-of-prompt>" keeps its own words.  This is the same
    ;; discriminator `shell-maker--find-marker' uses.
    (when (string-search "<shell-maker-" text)
      (setq text (replace-regexp-in-string
                  (rx "<shell-maker-" (+ (any "a-z-")) ">")
                  (lambda (match)
                    (if (get-text-property 0 'shell-maker--marker match) "" match))
                  text nil t)))
    ;; One "> " per line, matching what the block quote inserted, so
    ;; quoting already-quoted text keeps the inner level.
    (substring-no-properties
     (replace-regexp-in-string
      (rx line-start "> ")
      (lambda (match)
        (if (get-text-property 0 'agent-shell-block-quote match) "" match))
      text nil t))))

(defvar-keymap agent-shell-mode-map
  :parent shell-maker-mode-map
  :doc "Keymap for `agent-shell-mode'."
  "TAB" #'agent-shell-next-item
  "<backtab>" #'agent-shell-previous-item
  "n" #'agent-shell-next-item
  "p" #'agent-shell-previous-item
  "C-M-u" #'agent-shell-backward-up-item
  "r" #'agent-shell-quote-region
  "+" #'agent-shell-image-scale-increase
  "-" #'agent-shell-image-scale-decrease
  "0" #'agent-shell-image-scale-reset
  "C-<tab>" #'agent-shell-cycle-session-mode
  "C-c C-c" #'agent-shell-interrupt
  "C-c C-m" #'agent-shell-set-session-mode
  "C-c C-v" #'agent-shell-set-session-model
  "C-c C-t" #'agent-shell-set-session-thought-level
  "C-c C-o" #'agent-shell-other-buffer
  "C-c C-s" #'agent-shell-set-session-config-option
  "<remap> <yank>" #'agent-shell-yank-dwim
  "<remap> <kill-ring-save>" #'agent-shell-copy-dwim
  "<remap> <comint-send-input>" #'agent-shell-submit
  "<remap> <comint-previous-input>" #'agent-shell-previous-input
  "<remap> <comint-next-input>" #'agent-shell-next-input
  ;; No equivalent in comint, bind explicitly.
  "M-RET" #'agent-shell-submit-override
  "M-<return>" #'agent-shell-submit-override)

(shell-maker-define-major-mode (agent-shell--make-shell-maker-config) agent-shell-mode-map)

(cl-defun agent-shell--handle (&key command shell-buffer)
  "Handle SHELL-BUFFER COMMAND (and lazy initialize the ACP stack).

SHELL-BUFFER is the shell buffer.

Flow:

  Before a shell COMMAND can be sent as a prompt to the agent, a
  handful of ACP initialization steps must take place (some asynchronously).
  Once all initialization steps are cleared, only then the COMMAND
  can be sent to the agent as a prompt (thus recursive nature of this function).

  -> Initialize ACP client
      |-> Subscribe to ACP events
           |-> Initiate handshake (ie.  initialize RPC)
                |-> Authenticate (optional)
                     |-> Start prompt session
                          |-> Send COMMAND/prompt (finally!)"
  (with-current-buffer shell-buffer
    (unless (derived-mode-p 'agent-shell-mode)
      (error "Not in a shell"))
    (when command
      (agent-shell--user-error-if-failed))
    (when (and command
               (not (eq agent-shell-session-strategy 'new-deferred))
               (not (map-nested-elt (agent-shell--state) '(:session :id))))
      (user-error "Starting agent, please wait"))
    ;; A new turn starts here.  Streamed text still batched belongs to the
    ;; turn before it: render it before the request count moves on and
    ;; before the prompt, out-of-turn text included, renders anything else.
    (agent-shell--flush-stream-render (agent-shell--state))
    (map-put! (agent-shell--state) :request-count
              ;; TODO: Make public in shell-maker.
              (shell-maker--current-request-id))
    ;; A prompted session becomes restorable.
    (agent-shell--schedule-save-sessions)
    ;; Starting a restored shell keeps the time saved with its session.
    (when (or command
              (not (map-elt (agent-shell--state) :last-activity-time)))
      (map-put! (agent-shell--state) :last-activity-time (current-time)))
    (cond ((not (map-elt (agent-shell--state) :client))
           ;; Needs a client
           (agent-shell--emit-event :event 'init-started)
           (when (and agent-shell-show-busy-indicator
                      (not command))
             (agent-shell-heartbeat-start
              :heartbeat (map-elt agent-shell--state :heartbeat)))
           (when-let* ((viewport-buffer (agent-shell-viewport--buffer
                                         :shell-buffer shell-buffer
                                         :existing-only t)))
             (with-current-buffer viewport-buffer
               (agent-shell-viewport-view-mode)
               (agent-shell-viewport--initialize
                :prompt  command
                :response (agent-shell-viewport--response))))
           (when (agent-shell--initialize-client)
             (agent-shell--handle :command command :shell-buffer shell-buffer)))
          ;; Needs ACP subscriptions
          ((or (not (map-nested-elt (agent-shell--state) '(:client :request-handlers)))
               (not (map-nested-elt (agent-shell--state) '(:client :notification-handlers)))
               (not (map-nested-elt (agent-shell--state) '(:client :error-handlers))))
           (when (agent-shell--initialize-subscriptions)
             (agent-shell--handle :command command :shell-buffer shell-buffer)))
          ;; Needs to send ACP initialize request
          ((not (map-elt (agent-shell--state) :initialized))
           (agent-shell--initiate-handshake
            :shell-buffer shell-buffer
            :on-initiated (lambda ()
                            (map-put! (agent-shell--state) :initialized t)
                            (agent-shell--handle :command command :shell-buffer shell-buffer))))
          ;; Needs to send ACP authenticate request (optional)
          ((and (map-elt (agent-shell--state) :needs-authentication)
                (not (map-elt (agent-shell--state) :authenticated)))
           (agent-shell--authenticate
            :shell-buffer shell-buffer
            :on-authenticated (lambda ()
                                (map-put! (agent-shell--state) :authenticated t)
                                (agent-shell--handle :command command :shell-buffer shell-buffer))))
          ;; Needs to send ACP new session request
          ((not (map-nested-elt (agent-shell--state) '(:session :id)))
           (agent-shell--initiate-session
            :shell-buffer shell-buffer
            :on-session-init (lambda ()
                               ;; Session is now initiated.
                               ;; Consider bootstrapping/handshake complete.
                               ;; Show shell prompt.
                               (unless command
                                 (agent-shell-heartbeat-stop
                                  :heartbeat (map-elt agent-shell--state :heartbeat))
                                 ;; Place these before `shell-maker-finish-output' so
                                 ;; that late-arriving notifications/responses update
                                 ;; them in place instead of inserting past the prompt.
                                 (agent-shell--create-bootstrapping-placeholders (agent-shell--state))
                                 ;; The prompt is normally shown early (at shell
                                 ;; creation) to enable typing ASAP.
                                 ;;
                                 ;; If there's no prompt already, add one now
                                 ;; that initialization is complete.
                                 (unless comint-last-prompt
                                   (agent-shell--finish-output :config shell-maker--config
                                                              :success nil)
                                   (goto-char (point-max)))
                                 (agent-shell--emit-event :event 'prompt-ready))
                               (agent-shell--handle :command command :shell-buffer shell-buffer))))
          ;; Send ACP request to set default model (optional)
          ((and (map-nested-elt (agent-shell--state) '(:agent-config :default-model-id))
                (funcall (map-nested-elt (agent-shell--state)
                                         '(:agent-config :default-model-id)))
                (not (map-elt (agent-shell--state) :set-model)))
           (agent-shell--set-default-model
            :model-id (funcall (map-nested-elt (agent-shell--state)
                                               '(:agent-config :default-model-id)))
            :on-model-changed (lambda ()
                                (map-put! (agent-shell--state) :set-model t)
                                (agent-shell--handle :command command :shell-buffer shell-buffer))))
          ;; Send ACP request to set default session mode (optional)
          ((and (map-nested-elt (agent-shell--state) '(:agent-config :default-session-mode-id))
                (funcall (map-nested-elt (agent-shell--state) '(:agent-config :default-session-mode-id)))
                (not (map-elt (agent-shell--state) :set-session-mode)))
           (agent-shell--set-default-session-mode
            :mode-id (funcall (map-nested-elt (agent-shell--state) '(:agent-config :default-session-mode-id)))
            :on-mode-changed (lambda ()
                               (map-put! (agent-shell--state) :set-session-mode t)
                               (agent-shell--handle :command command :shell-buffer shell-buffer))))
          ;; Send ACP requests to set default config options (optional)
          ((and (map-nested-elt (agent-shell--state) '(:agent-config :default-config-options))
                (funcall (map-nested-elt (agent-shell--state) '(:agent-config :default-config-options)))
                (not (map-elt (agent-shell--state) :set-config-options)))
           (agent-shell--set-default-config-options
            :config-options (funcall (map-nested-elt (agent-shell--state) '(:agent-config :default-config-options)))
            :on-options-set (lambda ()
                              (map-put! (agent-shell--state) :set-config-options t)
                              (agent-shell--handle :command command :shell-buffer shell-buffer))))
          ;; Initialization complete
          (t
           (unless (map-elt (agent-shell--state) :init-finished)
             ;; TODO: Use `map-put!' after 2026-12-07.
             ;; `setf' inserts the key into state made before it existed.
             (setf (map-elt agent-shell--state :init-finished) t)
             (agent-shell--emit-event :event 'init-finished))
           ;; Send ACP prompt request
           (when (and command (not (string-empty-p (string-trim command))))
             (agent-shell--send-command :prompt command :shell-buffer shell-buffer))))))

(cl-defun agent-shell--on-error (&key state acp-error)
  "Handle ACP-ERROR with SHELL an STATE."
  (agent-shell--update-fragment
   :state state
   :block-id "Error"
   :body (or (map-elt acp-error 'message) "Some error ¯\\_ (ツ)_/¯")
   :create-new t
   :navigation 'never))

(defun agent-shell-get-config (buffer)
  "Get the agent configuration for BUFFER.

Returns the agent configuration alist for the given buffer, or nil
if the buffer has no agent configuration."
  (with-current-buffer buffer
    (map-elt agent-shell--state :agent-config)))

(defun agent-shell--build-command-for-execution (command)
  "Build COMMAND for the current buffer's configured execution environment.

COMMAND should be a list of command parts (executable and arguments).

Applies `agent-shell-command-prefix', if set."
  (pcase agent-shell-command-prefix
    ((pred functionp)
     (append (funcall agent-shell-command-prefix (current-buffer)) command))
    ((pred listp)
     (append agent-shell-command-prefix command))
    (_ command)))

(defun agent-shell--tool-call-command-to-string (command)
  "Normalize tool call COMMAND to a display string.

COMMAND, when present, may be a shell command string or an argv vector."
  (cond ((stringp command) command)
        ((vectorp command)
         (combine-and-quote-strings (append command nil)))
        ((null command) nil)
        (t (error "Unexpected tool-call command type: %S" (type-of command)))))

(defun agent-shell--tool-call-content-items (content)
  "Return tool call CONTENT as a list of items.

CONTENT may arrive as a vector, list, or nil."
  (cond ((vectorp content) (append content nil))
        ((listp content) content)
        (t nil)))

(defun agent-shell--display-terminal-tool-call-p (&optional content meta)
  "Return non-nil when CONTENT/META describes a display-only terminal.

Some ACP agents render execute calls as display-only terminals: the full
command lives in `title', `content' contains a terminal item, and streamed
output arrives through `_meta.terminal_output' rather than `rawInput.command'."
  (or (seq-some (lambda (item)
                  (equal (map-elt item 'type) "terminal"))
                (agent-shell--tool-call-content-items content))
      (map-elt meta 'terminal_info)
      (map-elt meta 'terminal_output)
      (map-elt meta 'terminal_exit)))

(defun agent-shell--terminal-tool-call-status
    (status exit-code exit-signal &optional fallback)
  "Return effective tool-call status from terminal exit data.

A nonzero EXIT-CODE or EXIT-SIGNAL always means failure, even when STATUS
reports completion.  Otherwise return STATUS, or FALLBACK when STATUS is nil."
  (if (or exit-signal
          (and exit-code (not (equal exit-code 0))))
      "failed"
    (or status fallback)))

(defun agent-shell--tool-call-content-text (content)
  "Render user-visible markdown from tool call CONTENT items.

Each item's inner content block is rendered via
`agent-shell--content-block-to-markdown', so image, resource_link, and
embedded resource blocks render richly rather than being dropped when
they carry no `text'."
  (mapconcat #'identity
             (seq-filter #'identity
                         (mapcar (lambda (item)
                                   (pcase (map-elt item 'type)
                                     ("content" (when-let* ((block (map-elt item 'content)))
                                                  (agent-shell--content-block-to-markdown block)))
                                     ("text" (map-elt item 'text))
                                     (_ nil)))
                                 (agent-shell--tool-call-content-items content)))
             "\n\n"))

(defun agent-shell--tool-call-session-links (content)
  "Return links opening the subagents named in tool call CONTENT, or nil.

claude-agent-acp appends a `session' item naming the child a TaskStop
or SendMessage acted on, to the call's report and to every update that
replaces its content.  Each link names the child as the current shell's
state knows it, falling back to its session id.  Kept apart from the
call's output so a link alone doesn't count as output."
  (when-let* ((state agent-shell--state)
              (session-ids (delete-dups
                            (delq nil
                                  (mapcar (lambda (item)
                                            (when (equal (map-elt item 'type) "session")
                                              (map-elt item 'sessionId)))
                                          (agent-shell--tool-call-content-items content))))))
    (mapconcat
     (lambda (session-id)
       (agent-shell--make-button
        :text (format "→ %s"
                      (or (map-elt (agent-shell--native-subagent state session-id) :name)
                          session-id))
        :help "Open this subagent's buffer"
        :boxed nil
        :properties (list 'font-lock-face 'agent-shell-link 'face 'agent-shell-link)
        :action (lambda ()
                  (interactive)
                  (agent-shell-subagents-display state session-id))))
     session-ids
     "\n")))

(defun agent-shell--format-console-block (text &optional lang)
  "Return TEXT fenced as a code block tagged LANG, or nil when TEXT is empty.

LANG defaults to \"console\".  The fence is made longer than any backtick
run in TEXT so content that contains its own ``` fences (eg. command output
or a file read that includes fenced code) cannot close the block early and
leak literal fences."
  (when (and (stringp text)
             (not (string-empty-p text)))
    (let ((fence (make-string (max 3 (1+ (agent-shell--longest-backtick-run text))) ?`)))
      (concat fence (or lang "console") "\n"
              text
              (unless (string-suffix-p "\n" text)
                "\n")
              fence))))

(defun agent-shell--join-non-empty-sections (&rest sections)
  "Join non-empty SECTIONS with blank lines.

Whitespace-only sections are discarded."
  (mapconcat #'identity
             (seq-filter (lambda (section)
                           (and (stringp section)
                                (not (string-empty-p (string-trim section)))))
                         sections)
             "\n\n"))

(defun agent-shell--tool-call-command-for-body (tool-call)
  "Return the command to display in TOOL-CALL's body, if any.

Prefer the canonical `:command' value sourced from `rawInput.command'.  For
display-only terminals, fall back to the full `:title' when no command was
sent separately."
  (or (map-elt tool-call :command)
      (when (and (equal (map-elt tool-call :kind) "execute")
                 (map-elt tool-call :display-terminal-p))
        (when-let* ((title (map-elt tool-call :title))
                    ((not (string-empty-p title))))
          title))))

(defun agent-shell--tool-call-body (tool-call)
  "Build the rendered body for TOOL-CALL from saved state."
  (let* ((saved-command (agent-shell--tool-call-command-for-body tool-call))
         (command-block (agent-shell--format-console-block saved-command))
         (tool-call-kind (map-elt tool-call :kind))
         (saved-input (map-elt tool-call :raw-input))
         ;; A questionnaire's input is the questions themselves, which
         ;; the tool call's own `content' already spells out in prose,
         ;; so dumping it as JSON only repeats it.
         (input-block (when (and (member tool-call-kind '(nil "other"))
                                 saved-input
                                 (not saved-command)
                                 (not (agent-shell-elicitation--questionnaire-p saved-input)))
                        (agent-shell--format-tool-call-input saved-input)))
         (content-text (agent-shell--tool-call-content-text (map-elt tool-call :content)))
         ;; Agents like pi-acp normalize `_meta.terminal_output' into
         ;; `:content' via their notification adapter before this ever
         ;; runs, so :terminal-output only fills a gap when content is
         ;; still empty; otherwise it would repeat the same output.
         (terminal-output-block
          (when (string-empty-p content-text)
            (agent-shell--format-console-block (map-elt tool-call :terminal-output))))
         ;; Codex carries some tool output in `rawOutput.formatted_output'
         ;; instead of ACP content blocks.  Keep that upstream-compatible
         ;; fallback in the centralized renderer.
         (raw-output-text
          (when-let* ((raw-output (map-elt tool-call :raw-output)))
            (agent-shell--tool-call-update-output-markdown
             `((rawOutput . ,raw-output)))))
         (output-text (or (and (not (string-empty-p content-text)) content-text)
                          raw-output-text
                          (map-elt tool-call :elicitation-body)
                          (when (member (map-elt tool-call :status) '("completed" "failed"))
                            (agent-shell-elicitation--format-questionnaire saved-input))
                          ""))
         (diff-text (agent-shell--format-diffs-as-text (map-elt tool-call :diffs)))
         (body-text (cond
                     (diff-text
                      (agent-shell--join-non-empty-sections
                       output-text
                       diff-text))
                     ;; Read returns verbatim file content; fence it so
                     ;; markdown-significant syntax in the file (#, ```, *)
                     ;; renders literally instead of as headers/code/bold.
                     ((and (equal tool-call-kind "read")
                           (not (string-empty-p output-text)))
                      (agent-shell--format-console-block
                       output-text
                       (file-name-extension (or (agent-shell--tool-call-path tool-call) ""))))
                     (t output-text)))
         (body (agent-shell--truncate-tool-lines
                (agent-shell--join-non-empty-sections
                 (or command-block input-block)
                 terminal-output-block
                 body-text
                 (agent-shell--tool-call-session-links (map-elt tool-call :content))))))
    (unless (string-empty-p body)
      body)))

(defun agent-shell--active-requests-p (state)
  "Return non-nil if STATE has in-flight requests awaiting responses."
  (map-elt state :active-requests))

(defvar agent-shell--render-above-prompt nil
  "When non-nil, render fragments above the active prompt.
Bound by `agent-shell--on-notification' while dispatching a
`session/update' that arrived out of turn (after `end_turn') so
`agent-shell--update-fragment' lands its content above the fresh
prompt instead of inside the user's input region.")

(defvar agent-shell--subagent-group nil
  "The native subagent session being dispatched, or nil for the root.
The value is (SUBAGENT-SESSION-ID . ENTRY), ENTRY being what
`agent-shell--native-subagent' returns.

Bound by `agent-shell--on-notification' when a `session/update'
notification's `sessionId' names a registered native subagent rather
than the root session, and by `agent-shell--on-request' for that
subagent's permission requests.  `agent-shell--update-fragment' then
renders into the subagent's own buffer instead of the shell.  A
subagent's tool calls and messages carry no other marker of which
session they belong to (see native-subagents.ts's `route' in
claude-agent-acp).")

(defconst agent-shell--native-subagent-terminal-states
  '("completed" "failed" "cancelled" "disconnected")
  "Subagent states after which no further content arrives.
Reaching one records the subagent's end in its row and transcripts and
releases its tool calls (see `agent-shell--retire-subagent').  Mirrors
claude-agent-acp's `SubagentState'.")

(defun agent-shell--session-bound-notification-p (acp-notification)
  "Return non-nil if ACP-NOTIFICATION reports session request progress.

These typically arrive while an agent request is in
flight (`session/prompt', `session/load', or `session/push'), but
may also arrive out of turn (e.g. background tasks streaming after
`end_turn'); see `agent-shell--on-notification'."
  (and (equal (map-elt acp-notification 'method) "session/update")
       (member (map-nested-elt acp-notification '(params update sessionUpdate))
               '("tool_call" "tool_call_update"
                 "agent_thought_chunk" "agent_message_chunk"
                 "user_message_chunk" "plan"
                 "subagent_update" "session_message"
                 "async_task_spawned" "async_task_progress" "async_task_state_update"
                 ;; claude-agent-acp also compacts an idle session on its
                 ;; own, with no request in flight.
                 "compaction_update" "compaction_summary_chunk"))))

(defvar agent-shell--out-of-turn-idle-seconds 2.0
  "Quiet period, in seconds, before the out-of-turn activity indicator clears.
Out-of-turn updates arrive after `end_turn' with no request in flight and carry
no turn-completion signal, so the indicator is debounced off after this much
silence rather than stopped on a terminal event.")

(defun agent-shell--clear-out-of-turn-activity (state)
  "Stop STATE's out-of-turn busy indicator unless a real turn is in flight.
Runs on the debounce timer armed by `agent-shell--note-out-of-turn-activity'.
A prompt submitted during the debounce window restarts the heartbeat and drops
the timer, so the in-flight guard keeps that live turn's indicator running.

The burst arrived after the turn's end already rendered its held-back
markup, so a message ending in a list item (or table row, image, ...)
would stay raw.  The quiet period is the burst's only end signal, so
render that markup now, in the shell and its viewport."
  (map-put! state :out-of-turn-timer nil)
  (unless (agent-shell--active-requests-p state)
    (agent-shell-heartbeat-stop :heartbeat (map-elt state :heartbeat))
    (when-let* ((shell-buffer (map-elt state :buffer))
                ((buffer-live-p shell-buffer)))
      (with-current-buffer shell-buffer
        ;; The burst's last chunks may still be batched; render them so
        ;; the pass below sees them.
        (agent-shell--flush-stream-render state)
        (agent-shell--render-deferred-markup))
      (when-let* ((viewport-buffer (agent-shell-viewport--buffer
                                    :shell-buffer shell-buffer
                                    :existing-only t)))
        (with-current-buffer viewport-buffer
          (when (derived-mode-p 'agent-shell-viewport-view-mode)
            (agent-shell--render-deferred-markup)))))))

(defun agent-shell--note-out-of-turn-activity (state)
  "Raise STATE's busy indicator for an out-of-turn update and debounce it off.
Background tasks (e.g. subagents) stream `session/update' notifications after
`end_turn', when the normal heartbeat has already stopped.  Restart the
heartbeat so the activity stays visible, and (re)arm a timer to clear it after
`agent-shell--out-of-turn-idle-seconds' of silence; each further update pushes
the timer back.  The timer runs with the busy indicator off too, since the
quiet period is also when the burst's held-back markup renders."
  (when-let* ((heartbeat (map-elt state :heartbeat)))
    (when agent-shell-show-busy-indicator
      (agent-shell-heartbeat-start :heartbeat heartbeat))
    (when-let* ((timer (map-elt state :out-of-turn-timer))
                ((timerp timer)))
      (cancel-timer timer))
    (map-put! state :out-of-turn-timer
              (run-at-time agent-shell--out-of-turn-idle-seconds nil
                           #'agent-shell--clear-out-of-turn-activity state))))

(defun agent-shell--make-out-of-session-turn-notification-body (state acp-notification)
  "Build a fragment body for ACP-NOTIFICATION arriving out of turn using STATE."
  (let ((agent-name (or (map-nested-elt state '(:agent-config :mode-line-name))
                        (map-nested-elt state '(:agent-config :buffer-name))
                        "the ACP server")))
    (format "This `session/update` arrived after the turn ended, with no
request in flight to attach it to.  Per-turn updates are expected
while a `session/prompt', `session/load', or `session/push' is
active.

This is unexpected and likely a bug in %s.  Please report it to the
maintainer with the payload below:

```json
%s
```

"
            agent-name
            (agent-shell-with-work-buffer
              (insert (json-serialize acp-notification))
              (json-pretty-print (point-min) (point-max))
              (buffer-string)))))

(defun agent-shell--make-unhandled-notification-body (acp-notification)
  "Build a fragment body for an ACP-NOTIFICATION we have no handler for.
Includes pretty-printed JSON and a `file a feature request' link.

The body is rendered as markdown, so the link is written as one
rather than propertized by hand."
  (format "Unhandled notification (%s) and include:

```json
%s
```

"
          "[please file a feature request](https://github.com/xenodium/agent-shell/issues/new/choose)"
          (agent-shell-with-work-buffer
            (insert (json-serialize acp-notification))
            (json-pretty-print (point-min) (point-max))
            (buffer-string))))

(cl-defun agent-shell--adapt-notification (&key state acp-notification)
  "Return ACP-NOTIFICATION after optional agent-specific adaptation.

When STATE's agent config defines `:notification-adapter', invoke it
with `:acp-notification' and return the result.  Otherwise return
original ACP-NOTIFICATION."
  (if-let* ((adapter (map-nested-elt state '(:agent-config :notification-adapter)))
            ((functionp adapter)))
      (funcall adapter :acp-notification acp-notification)
    acp-notification))

(defun agent-shell--format-tool-call-input (acp-raw-input)
  "Format ACP-RAW-INPUT from a tool call as a fenced code block.

ACP-RAW-INPUT is the alist parsed from an ACP tool call's `rawInput' field.
If it has exactly one key whose value is a non-empty string, that value
is rendered inside a bare fence.  Otherwise ACP-RAW-INPUT is rendered as
pretty-printed JSON inside a json fence."
  (if-let* (((= (length acp-raw-input) 1))
            (value (cdar acp-raw-input))
            ((and (stringp value) (not (string-empty-p value)))))
      (format "```\n%s\n```" value)
    (format "```json\n%s\n```"
            (agent-shell-with-work-buffer
              (insert (json-encode acp-raw-input))
              (json-pretty-print-buffer)
              (buffer-string)))))

(defconst agent-shell--activity-group-label "Activity"
  "Neutral placeholder heading for an activity group before it is refreshed.
Shown until `agent-shell--refresh-activity-group-header' relabels the
group from its members (e.g. \"✓ Activity 2/2\"), and kept while the
active label function still has nothing to summarize (an empty group).")

(defconst agent-shell--activity-group-run-entry-types
  '("tool_call" "tool_call_update" "session/request_permission"
    "agent_thought_chunk")
  "Entry types that keep the current activity run open.
Consecutive tool calls and thoughts share one activity group; any other
rendered entry between them (e.g. a streamed message) starts a fresh one.
A permission request is part of a tool call's own flow (its dialog is
transient, deleted on completion), so it must not break the run.")

(defun agent-shell--activity-group-session-key ()
  "Return the key for the session currently dispatching activity.

The root session uses the `:root' sentinel.  Native subagent notifications
bind `agent-shell--subagent-group' around dispatch, so their ACP session ID
becomes the key used to namespace their activity groups."
  (or (car-safe agent-shell--subagent-group) :root))

(defun agent-shell--activity-group-session-state (state)
  "Return the activity run state for the currently dispatching session.
Return nil when STATE has no record for that session yet."
  (alist-get (agent-shell--activity-group-session-key)
             (map-elt state :activity-group-sessions)
             nil nil #'equal))

(defun agent-shell--activity-group-session-entry-type (state)
  "Return the last rendered entry type for STATE's current session.

Legacy states and direct helper tests may have no per-session record or may
have a record without an entry type.  The root falls back to STATE's old
shared value in those cases; a new subagent starts with no preceding entry."
  (let ((session-state (agent-shell--activity-group-session-state state)))
    (if (assq :last-entry-type session-state)
        (map-elt session-state :last-entry-type)
      (when (eq (agent-shell--activity-group-session-key) :root)
        (map-elt state :last-entry-type)))))

(defun agent-shell--activity-group-set-session-fields (state &rest fields)
  "Set activity FIELDS for STATE's currently dispatching session.

FIELDS is a list of alist pairs.  The session record is copied before its
fields change, then replaced in STATE's `:activity-group-sessions' alist so
old live states can be extended in place."
  (agent-shell--ensure-state-key state :activity-group-sessions)
  (let* ((session-key (agent-shell--activity-group-session-key))
         (sessions (map-elt state :activity-group-sessions))
         (entry (assoc session-key sessions))
         (session-state (copy-alist (cdr entry))))
    (dolist (field fields)
      (if (assq (car field) session-state)
          (map-put! session-state (car field) (cdr field))
        (push field session-state)))
    (map-put! state :activity-group-sessions
              (cons (cons session-key session-state)
                    (assoc-delete-all session-key sessions))))
  state)

(defun agent-shell--activity-group-note-entry-type (state entry-type &optional whitespace-message)
  "Record ENTRY-TYPE as STATE's latest rendered entry.

The shared `:last-entry-type' remains available to transcript logic.  The
parallel session record drives activity grouping, so interleaved root and
subagent notifications do not change one another's run boundary.
WHITESPACE-MESSAGE preserves the activity boundary while still recording
an empty or whitespace-only message for streamed message continuation."
  (let* ((session-state (agent-shell--activity-group-session-state state))
         (activity-entry-type
          (if whitespace-message
              (if (assq :activity-entry-type session-state)
                  (map-elt session-state :activity-entry-type)
                (agent-shell--activity-group-session-entry-type state))
            entry-type)))
    (map-put! state :last-entry-type entry-type)
    (agent-shell--activity-group-set-session-fields
     state (cons :last-entry-type entry-type)
     (cons :activity-entry-type activity-entry-type))
    ;; The session moved on from its message.  Entries that may interleave
    ;; with a message still streaming (a subagent's update, a late tool call
    ;; update) don't count.
    (when (member entry-type '("agent_thought_chunk" "tool_call" "plan"))
      (agent-shell--settle-open-message state))))

(defun agent-shell--activity-group-current-id (state)
  "Return the current activity group id for STATE, advancing on a new run.

Advances the current session's group count and records a new current group
unless its last entry keeps the run open (see
`agent-shell--activity-group-run-entry-types').  Root IDs retain their
short `activity-N' form.  The latest id is tracked separately for
folding, while the legacy root `:activity-group-count' mirrors the root
sequence.  Shared by tool-call and thought rendering so both land in the
same group.

A native subagent has no runs of its own: everything it does is filed
under its row, which is its group for as long as it lives (see
`agent-shell--subagent-row').  Its buffer holds nothing but its own
work, so runs there would only repeat what the row summarizes."
  (if-let* ((row (agent-shell--subagent-row state)))
      (map-elt row :block-id)
    (agent-shell--activity-group-advance state)))

(defun agent-shell--activity-group-advance (state)
  "Return the root session's current activity group id in STATE.

Advances the run counter at a turn boundary or when the last entry no longer
keeps the run open.  Only the root reaches here: a subagent's content is
claimed by its row before this is called (see
`agent-shell--activity-group-current-id').  The
per-session record is still read and written, because the root's run
boundary must not move when a subagent renders between two of its
entries."
  (let* ((session-state (agent-shell--activity-group-session-state state))
         (last-entry-type (if (assq :activity-entry-type session-state)
                              (map-elt session-state :activity-entry-type)
                            (agent-shell--activity-group-session-entry-type state)))
         (group-id (map-elt session-state :group-id))
         (turn-key (list (map-elt state :request-count)
                         (and (agent-shell--active-requests-p state) t)))
         (group-count (or (map-elt session-state :group-count)
                          (map-elt state :activity-group-count)
                          0)))
    (if (and group-id
             (equal turn-key (map-elt session-state :turn-key))
             (member last-entry-type agent-shell--activity-group-run-entry-types))
        group-id
      (let* ((new-group-count (1+ group-count))
             (new-group-id (format "activity-%s" new-group-count)))
        (agent-shell--ensure-state-key state :activity-group-latest-id)
        (map-put! state :activity-group-latest-id new-group-id)
        (map-put! state :activity-group-count new-group-count)
        (agent-shell--activity-group-set-session-fields
         state (cons :group-count new-group-count)
         (cons :turn-key turn-key)
         (cons :group-id new-group-id))
        new-group-id))))

(defun agent-shell--activity-group-latest-id (state)
  "Return the id of the most recently started activity group in STATE.

Unlike `agent-shell--activity-group-current-id', never advances the run
counter, so callers can tell whether the group they are rendering into is
the agent's current run or an earlier one taking a late update.

  (agent-shell--activity-group-latest-id \\='((:activity-group-count . 2)))
  ;; => \"activity-2\""
  (or (map-elt state :activity-group-latest-id)
      (format "activity-%s" (map-elt state :activity-group-count))))

(defun agent-shell--activity-group-id (state tool-call-id)
  "Return TOOL-CALL-ID's activity group-id in STATE, assigning it on first sight.

The assignment is stored on the tool call and reused by later updates, so
a completion arriving after an interleaving message keeps its original
group.  The run counter is shared with thoughts via
`agent-shell--activity-group-current-id'.  The current group and sequence
are kept per dispatching session, while root IDs retain their old shape."
  (or (map-nested-elt state `(:tool-calls ,tool-call-id :group-id))
      (let ((group-id (agent-shell--activity-group-current-id state)))
        (agent-shell--save-tool-call state tool-call-id (list (cons :group-id group-id)))
        group-id)))

(defun agent-shell--tool-call-display-status (tool-call)
  "Return the status to show for TOOL-CALL.

A tool call that failed without running shows why: claude-agent-acp
sends `_meta.claudeCode.nonExecutionKind' with such a failure.
\"interrupted\" and \"cancelled\" (its run was stopped) show as
\"interrupted\"; any other kind, such as \"user-rejected\" or
\"permission-rule\", means the call was refused and shows as
\"rejected\".  Every other tool call shows its own `:status'.

  (agent-shell--tool-call-display-status
   \='((:status . \"failed\") (:non-execution-kind . \"user-rejected\")))
  ;; => \"rejected\""
  (let ((status (map-elt tool-call :status))
        (kind (map-elt tool-call :non-execution-kind)))
    (cond ((not (and kind (equal status "failed"))) status)
          ((member kind '("interrupted" "cancelled")) "interrupted")
          (t "rejected"))))

(defconst agent-shell--tool-call-status-precedence
  '("failed" "rejected" "interrupted" "in_progress" "pending" "completed")
  "Tool-call statuses from most to least severe, for group aggregation.
A group header shows `completed' only when every member completed;
otherwise the worst present status surfaces (one failure shows `failed').")

(defun agent-shell--group-tool-statuses (state group-id)
  "Return the statuses of all tool calls in STATE assigned to GROUP-ID.

  (agent-shell--group-tool-statuses
   \\='((:tool-calls . ((\"t1\" . ((:group-id . \"g\") (:status . \"completed\")))
                      (\"t2\" . ((:group-id . \"g\") (:status . \"failed\"))))))
   \"g\")
  ;; => (\"completed\" \"failed\")"
  (seq-keep (lambda (pair)
              (when (equal (map-elt (cdr pair) :group-id) group-id)
                (agent-shell--tool-call-display-status (cdr pair))))
            (map-elt state :tool-calls)))

(defun agent-shell--activity-group-status-glyph (status)
  "Return a propertized status icon for a group header, or nil for no STATUS."
  (when-let* ((config (and status (agent-shell--status-config status))))
    (propertize (map-elt config :icon)
                'font-lock-face (map-elt config :face))))

(defun agent-shell--activity-group-header-label (statuses)
  "Return the header label for an activity group with member STATUSES.

Formats as `<glyph> Activity completed/total': the glyph is the dominant
status (the first of `agent-shell--tool-call-status-precedence' present,
so `completed' shows only when every member completed), and the count is
how many members completed out of the total, so a non-completed member
counts toward the total but not the numerator.

  (agent-shell--activity-group-header-label \\='(\"completed\" \"completed\"))
  ;; => \"✓ Activity 2/2\"
  (agent-shell--activity-group-header-label \\='(\"completed\" \"failed\"))
  ;; => \"✗ Activity 1/2\""
  (let ((glyph (agent-shell--activity-group-status-glyph
                (seq-find (lambda (status) (member status statuses))
                          agent-shell--tool-call-status-precedence)))
        (heading (propertize "Activity"
                             'font-lock-face 'agent-shell-section-heading))
        (count (propertize
                (format "%d/%d"
                        (seq-count (lambda (status) (equal status "completed")) statuses)
                        (length statuses))
                'font-lock-face 'agent-shell-section-annotation)))
    (string-join (delq nil (list glyph heading count)) " ")))

(cl-defun agent-shell--group-tool-calls (&key state group-id)
  "Return (ID . TOOL-CALL) pairs in STATE assigned to GROUP-ID, in call order.

STATE's `:tool-calls' alist stores the most recent call first, so the
result is reversed to reflect the order the calls were made."
  (nreverse
   (seq-keep (lambda (pair)
               (when (equal (map-elt (cdr pair) :group-id) group-id)
                 pair))
             (map-elt state :tool-calls))))

(defun agent-shell--count-group-thought (state group-id)
  "Record one more thought for the activity group GROUP-ID in STATE.

Thoughts are not stored in `:tool-calls', so the header label functions
cannot see them from the tool-call members alone.  `:activity-thoughts'
keeps a per-group thought count (an alist of group-id to count) so labels
can report how many thoughts a group holds.  Call once per thought, not
per streamed chunk.

  ;; STATE `:activity-thoughts' = ((\"g\" . 1))
  (agent-shell--count-group-thought state \"g\")
  ;; STATE `:activity-thoughts' = ((\"g\" . 2))"
  (let ((counts (map-elt state :activity-thoughts)))
    (setf (map-elt counts group-id) (1+ (map-elt counts group-id 0)))
    (map-put! state :activity-thoughts counts)))

(defun agent-shell--group-thought-count (state group-id)
  "Return the number of thoughts recorded for GROUP-ID in STATE.

  (agent-shell--group-thought-count
   \\='((:activity-thoughts . ((\"g\" . 2)))) \"g\")
  ;; => 2"
  (map-nested-elt state (list :activity-thoughts group-id) 0))

(defun agent-shell--group-has-thought-p (state group-id)
  "Return non-nil when the activity group GROUP-ID in STATE holds a thought.

  (agent-shell--group-has-thought-p
   \\='((:activity-thoughts . ((\"g\" . 1)))) \"g\")
  ;; => t"
  (> (agent-shell--group-thought-count state group-id) 0))

(defconst agent-shell--tool-call-kind-phrases
  '(("execute" . ((:past . "ran") (:present . "run")
                  (:singular . "command") (:plural . "commands")))
    ("read" . ((:past . "read") (:present . "read")
               (:singular . "file") (:plural . "files")))
    ("edit" . ((:past . "edited") (:present . "edit")
               (:singular . "file") (:plural . "files")))
    ("delete" . ((:past . "deleted") (:present . "delete")
                 (:singular . "file") (:plural . "files")))
    ("move" . ((:past . "moved") (:present . "move")
               (:singular . "file") (:plural . "files")))
    ("search" . ((:past . "ran") (:present . "run")
                 (:singular . "search") (:plural . "searches")))
    ("fetch" . ((:past . "fetched") (:present . "fetch")
                (:singular . "resource") (:plural . "resources"))))
  "Per-kind phrasing for descriptive group headers.
Each entry maps a tool-call kind to an alist with `:past'/`:present'
verbs and `:singular'/`:plural' nouns.  The present verb is used while
any member of that kind is still pending or in progress, the past once
all have finished.  Kinds absent here (including nil and \"other\") fall
back to `agent-shell--tool-call-kind-phrase-default'.  Verbs are
lowercase; the assembled summary capitalizes its first word.  See URL
`https://agentclientprotocol.com/protocol/tool-calls'.")

(defconst agent-shell--tool-call-kind-phrase-default
  '((:past . "ran") (:present . "run")
    (:singular . "tool call") (:plural . "tool calls"))
  "Phrasing for kinds absent from `agent-shell--tool-call-kind-phrases'.")

(cl-defun agent-shell--tool-call-kind-phrase (&key kind count unfinished)
  "Return a lowercase phrase for KIND repeated COUNT times.
When UNFINISHED is non-nil the present-tense verb is used, so an
action still under way reads \"run a command\" rather than \"ran a
command\".  Callers capitalize as needed.

  (agent-shell--tool-call-kind-phrase :kind \"execute\" :count 2)
  ;; => \"ran 2 commands\"
  (agent-shell--tool-call-kind-phrase :kind \"execute\" :count 1 :unfinished t)
  ;; => \"run a command\""
  (let ((phrase (or (assoc-default kind agent-shell--tool-call-kind-phrases)
                    agent-shell--tool-call-kind-phrase-default)))
    (format "%s %s %s"
            (map-elt phrase (if unfinished :present :past))
            (if (= count 1) "a" (number-to-string count))
            (map-elt phrase (if (= count 1) :singular :plural)))))

(defun agent-shell--raw-input-file-path (raw-input)
  "Return the first non-empty file path in RAW-INPUT, or nil.
For example, ((file_path . \"a.el\")) returns \"a.el\"."
  ;; Some tools put a non-string under `path' (e.g. an HTTP API's
  ;; path params), so pick the first string.
  (seq-find (lambda (path) (and (stringp path) (not (string-empty-p path))))
            (seq-map (lambda (key) (map-elt raw-input key))
                     '(filepath fileName path file_path))))

(defun agent-shell--raw-input-command (acp-raw-input)
  "Return the command display string in ACP-RAW-INPUT, or nil.
For example, ((command_line . \"ls -la\")) returns \"ls -la\"."
  ;; Antigravity sends `command_line' or `CommandLine' rather than `command'.
  ;; See https://github.com/xenodium/agent-shell/issues/903
  (agent-shell--tool-call-command-to-string
   (or (map-elt acp-raw-input 'command)
       (map-elt acp-raw-input 'command_line)
       (map-elt acp-raw-input 'CommandLine))))

(defun agent-shell--tool-call-file-paths (tool-call)
  "Return file paths reported by TOOL-CALL, or nil if unavailable.
For example, two diffs for \"a.el\" return (\"a.el\" \"a.el\")."
  (let ((valid-path (lambda (path)
                      (and (stringp path) (not (string-empty-p path))))))
    (or (seq-filter valid-path
                    (seq-map (lambda (diff) (map-elt diff :file))
                             (map-elt tool-call :diffs)))
        (seq-filter valid-path
                    (seq-map (lambda (location) (map-elt location 'path))
                             (map-elt tool-call :locations)))
        (when-let* ((path (agent-shell--raw-input-file-path
                          (map-elt tool-call :raw-input))))
          (list path)))))

(cl-defun agent-shell--activity-group-descriptive-text (&key members thought)
  "Return a Claude Code style summary phrase for MEMBERS.

MEMBERS is a list of (ID . TOOL-CALL) pairs in call order.  Kinds are
collapsed into counted phrases joined by commas, e.g. \"Ran 3 commands,
read a file\", in first-seen order.  Only the first word is capitalized.
Reads, edits, and deletes count distinct reported file paths when all
calls of that kind report paths; otherwise they retain the call count.
A kind reads in the present tense (\"Run a command\") while any of its
members is still pending or in progress, past tense once all have
finished.

When THOUGHT is non-nil, or any member is a `think'-kind call, the group
also contains a thought, summarized as a leading \"Thought\" phrase
\(e.g. \"Thought, ran 2 commands\", or just \"Thought\" when there are no
other tool calls).  A `think'-kind call is an act of thinking rather than
a tool action, so it folds into that phrase instead of being counted.
Thoughts are not counted."
  (let* ((member-kind (lambda (member) (or (map-elt (cdr member) :kind) "other")))
         (think-p (lambda (member) (equal (funcall member-kind member) "think")))
         (thought (or thought (seq-some think-p members)))
         (tool-members (seq-remove think-p members))
         (tool-phrases
          (seq-map
           (lambda (kind)
             (let* ((of-kind (seq-filter (lambda (member)
                                           (equal (funcall member-kind member) kind))
                                         tool-members))
                    (unfinished (seq-some (lambda (member)
                                            (member (map-elt (cdr member) :status)
                                                    '("pending" "in_progress")))
                                          of-kind))
                    (paths (when (member kind '("read" "edit" "delete"))
                             (seq-map (lambda (member)
                                        (agent-shell--tool-call-file-paths (cdr member)))
                                      of-kind))))
               (agent-shell--tool-call-kind-phrase
                :kind kind
                :count (if (and paths (not (memq nil paths)))
                           (length (seq-uniq (apply #'append paths)))
                         (length of-kind))
                :unfinished unfinished)))
           (seq-uniq (seq-map member-kind tool-members))))
         (summary (string-join (if thought (cons "thought" tool-phrases) tool-phrases)
                               ", ")))
    (if (string-empty-p summary)
        summary
      (concat (upcase (substring summary 0 1)) (substring summary 1)))))

(defun agent-shell-activity-group-descriptive-label (group)
  "Return a Claude Code style header label for GROUP.

GROUP is an alist with :state and :group-id.  A group with a single tool
call whose title is a description (a task or MCP tool) shows that title
\(like \"Backend modularity and dispatch structure\"); larger groups show
a counted summary such as \"Ran 3 commands, read a file\", prefixed with
\"Thought\" when the group also contains a thought.  A group holding only
thoughts reads \"Thought\".  No status glyph is shown, matching Claude
Code's plain-text grouping.  Returns nil with nothing to summarize yet.
See `agent-shell-activity-group-header-label-function'."
  (let* ((state (map-elt group :state))
         (group-id (map-elt group :group-id))
         (members (agent-shell--group-tool-calls :state state :group-id group-id))
         (thought (agent-shell--group-has-thought-p state group-id)))
    (cond
     ;; A lone call whose title is a genuine description (a task or MCP
     ;; tool, of kind nil/"other") stands in for the summary, as Claude
     ;; Code does.  Standard kinds (execute, read, ...) have titles that
     ;; are just a command or path already shown on the member row below,
     ;; so they use the counted summary instead.
     ((and (= (length members) 1) (not thought)
           (member (map-elt (cdar members) :kind) '(nil "other")))
      (map-elt (agent-shell-make-tool-call-label state (caar members)) :title))
     ((or members thought)
      (propertize (agent-shell--activity-group-descriptive-text
                   :members members :thought thought)
                  'font-lock-face 'agent-shell-secondary)))))

(defun agent-shell-activity-group-count-label (group)
  "Return the count-style header label for GROUP.
GROUP is an alist with :state and :group-id.  Formats as
\"✓ Activity 2/2\", counting each tool call and thought as one item (a
thought is always done), so a group of 2 tool calls and a thought reads
\"✓ Activity 3/3\" and a thought-only group reads \"✓ Activity 1/1\".
Returns nil with nothing in the group yet.
See `agent-shell-activity-group-header-label-function'."
  (let* ((state (map-elt group :state))
         (group-id (map-elt group :group-id))
         (statuses (append (agent-shell--group-tool-statuses state group-id)
                           (make-list (agent-shell--group-thought-count state group-id)
                                      "completed"))))
    (when statuses
      (agent-shell--activity-group-header-label statuses))))

(defun agent-shell-activity-group-tally-label (group)
  "Return a per-category tally header for GROUP.

GROUP is an alist with :state and :group-id.  Counts the group's tool
calls by category (one per ACP tool kind, with untyped/MCP calls under
\"Other\") plus a \"Thinking\" count of its thoughts and any `think'-kind
calls.  Shows only non-zero categories in order, e.g. \"Commands: 1
Reads: 3 Edits: 2 Thinking: 3\".  Each label uses the section-heading
face and its count the default face.  Returns nil with nothing to count
yet.
See `agent-shell-activity-group-header-label-function'."
  (let* ((state (map-elt group :state))
         (group-id (map-elt group :group-id))
         ;; Ordered categories, one per ACP tool kind.  A `think'-kind call
         ;; folds into "Thinking" below instead of getting its own category.
         (categories '(((:label . "Commands") (:kind . "execute"))
                       ((:label . "Reads") (:kind . "read"))
                       ((:label . "Edits") (:kind . "edit"))
                       ((:label . "Moves") (:kind . "move"))
                       ((:label . "Deletes") (:kind . "delete"))
                       ((:label . "Searches") (:kind . "search"))
                       ((:label . "Fetches") (:kind . "fetch"))
                       ((:label . "Other") (:kind . "other"))))
         ;; Normalize untyped/MCP calls (nil kind) to "other" so they land
         ;; under the "Other" category.
         (kinds (seq-map (lambda (member) (or (map-elt (cdr member) :kind) "other"))
                         (agent-shell--group-tool-calls :state state :group-id group-id)))
         (tally (append
                 (seq-map (lambda (category)
                            (list (cons :label (map-elt category :label))
                                  (cons :count (seq-count
                                                (lambda (kind)
                                                  (equal kind (map-elt category :kind)))
                                                kinds))))
                          categories)
                 ;; Thoughts plus any `think'-kind calls fold into "Thinking".
                 (list (list (cons :label "Thinking")
                             (cons :count (+ (agent-shell--group-thought-count state group-id)
                                             (seq-count (lambda (kind) (equal kind "think"))
                                                        kinds)))))))
         (parts (seq-keep (lambda (entry)
                            (when (> (map-elt entry :count 0) 0)
                              (concat (propertize (format "%s: " (map-elt entry :label))
                                                  'font-lock-face 'agent-shell-section-heading)
                                      (propertize (number-to-string (map-elt entry :count))
                                                  'font-lock-face 'default))))
                          tally)))
    (when parts
      (string-join parts " "))))

(defvar agent-shell-activity-group-header-label-function
  #'agent-shell-activity-group-descriptive-label
  "Function that renders an activity group's collapsible header label.

Called with an alist containing:

  :state    - the shell state
  :group-id - the activity group id

Returns the propertized header string, or nil when the group is empty (no
tool calls or thoughts yet).

Built-in options:
- `agent-shell-activity-group-count-label' -- count style,
  e.g. \"✓ Activity 2/2\".
- `agent-shell-activity-group-descriptive-label' (default) -- Claude Code
  style, e.g. \"Ran 3 commands, read a file\".
- `agent-shell-activity-group-tally-label' -- per-category counts,
  e.g. \"Commands: 1 Reads: 3 Edits: 2 Thinking: 3\".

This is a plain variable rather than a `defcustom' while the header
style settles; promote it once the rendering choice is worth exposing.")

(defun agent-shell--refresh-activity-group-header (state group-id)
  "Relabel GROUP-ID's header in STATE from its tool calls and thoughts.
Delegates to `agent-shell-activity-group-header-label-function'.
No-op while that function has nothing to summarize (an empty group)."
  (when-let* ((label (funcall agent-shell-activity-group-header-label-function
                              (list (cons :state state)
                                    (cons :group-id group-id)))))
    (agent-shell--update-fragment
     :state state
     :block-id group-id
     :label-left label)))

(cl-defun agent-shell--sync-activity-group-fold (&key state group-id namespace-id)
  "Leave GROUP-ID the only expanded activity group in STATE.

No-op unless `agent-shell-activity-group-expand-by-default' is
`latest', where the group the agent is working in stays expanded and
earlier ones fold away.  GROUP-ID is ignored unless it is STATE's latest
run, so a late update to an earlier group neither re-expands that group
nor collapses the one the agent is currently in.

NAMESPACE-ID is the fragment namespace GROUP-ID's header was rendered
under (nil for STATE's request count), recorded alongside the group so it
can still be found once the turn ends."
  (when-let* (((eq agent-shell-activity-group-expand-by-default 'latest))
              ((equal group-id (agent-shell--activity-group-latest-id state)))
              ((not (equal group-id (map-nested-elt state '(:expanded-activity-group :group-id))))))
    (agent-shell--collapse-expanded-activity-group state)
    (map-put! state :expanded-activity-group
              (list (cons :namespace-id (or namespace-id (map-elt state :request-count)))
                    (cons :group-id group-id)))))

(defun agent-shell--collapse-expanded-activity-group (state)
  "Collapse the activity group STATE last left expanded, if any.

Called both when the agent moves on to a new group and when the turn ends,
so a `latest' session is left with every activity group folded.
Clears STATE's `:expanded-activity-group'."
  (when-let* ((group (map-elt state :expanded-activity-group)))
    (agent-shell--collapse-fragment-group
     :state state
     :namespace-id (map-elt group :namespace-id)
     :block-id (map-elt group :group-id))
    (map-put! state :expanded-activity-group nil)))

(cl-defun agent-shell--render-tool-call-fragment (&key state tool-call-id)
  "Render tool call TOOL-CALL-ID from STATE using the saved tool-call data."
  (let* ((tool-call-labels (agent-shell--backgrounded-tool-call-labels
                            state tool-call-id
                            (agent-shell-make-tool-call-label state tool-call-id)))
         (tool-call (map-nested-elt state `(:tool-calls ,tool-call-id)))
         (row (agent-shell--subagent-row state))
         ;; Read before `agent-shell--activity-group-id' files it.
         (new-p (not (map-elt tool-call :group-id)))
         (group-id (agent-shell--activity-group-id state tool-call-id)))
    ;; A newly started tool call is what the subagent is doing now.  An
    ;; earlier one completing is not, so it takes nothing back.  Its row
    ;; is relabelled below either way.
    (when (and row new-p)
      (agent-shell--note-subagent-activity
       state `((:kind . tool) (:id . ,tool-call-id) (:block-id . ,tool-call-id))))
    ;; A subagent's tool calls are filed under its row, but render flat in
    ;; its own buffer, which holds nothing else.
    (agent-shell--update-fragment
     :state state
     ;; Pinned for a call whose command went to the background: its
     ;; task's end can redraw it from a later turn.
     :namespace-id (map-elt tool-call :namespace-id)
     :block-id tool-call-id
     :label-left (map-elt tool-call-labels :status)
     :label-right (map-elt tool-call-labels :title)
     :group-id (unless row group-id)
     :group-label agent-shell--activity-group-label
     :group-expanded (agent-shell--activity-group-initial-expanded-p)
     ;; A form is showing these questions interactively just below, so
     ;; repeating them here would ask twice.
     :body (if (agent-shell-elicitation--pending-for-tool-call-p
                :state state :tool-call-id tool-call-id)
               ""
             (agent-shell--tool-call-body tool-call))
     :expanded agent-shell-tool-use-expand-by-default)
    (cond
     (row (agent-shell--refresh-subagent-row state row))
     ;; A backgrounded call redrawn from a later turn: the rest of its
     ;; group was forgotten when that turn ended, so a header rebuilt
     ;; now would count this call alone.
     ((and (map-elt tool-call :namespace-id)
           (not (equal (map-elt tool-call :namespace-id)
                       (map-elt state :request-count)))))
     (t
      (agent-shell--refresh-activity-group-header state group-id)
      (agent-shell--sync-activity-group-fold :state state :group-id group-id)))))

(cl-defun agent-shell--on-notification (&key state acp-notification)
  "Handle incoming ACP-NOTIFICATION using STATE."
  ;; A turn-bound update arriving with no request in flight is an
  ;; out-of-turn update: Claude has background tasks (e.g. subagents)
  ;; that stream content after `end_turn'.  Bind
  ;; `agent-shell--render-above-prompt' so the content lands above the
  ;; fresh prompt instead of inside the user's input region; the
  ;; `agent_message_chunk' branch also labels it.  Session-level
  ;; updates (usage_update, session_info_update, etc.) are legitimate
  ;; any time and unaffected.
  (let* ((agent-shell--render-above-prompt
          (and (not (agent-shell--active-requests-p state))
               (agent-shell--session-bound-notification-p acp-notification)))
         (agent-shell--subagent-group
          (agent-shell--notification-subagent-group state acp-notification))
         ;; A subagent's content goes to its own transcript, so every
         ;; writer below lands there without knowing which session it
         ;; serves.
         (agent-shell--transcript-file
          (if agent-shell--subagent-group
              (map-elt (cdr agent-shell--subagent-group) :transcript-file)
            agent-shell--transcript-file)))
    (when agent-shell--render-above-prompt
      (agent-shell--note-out-of-turn-activity state))
    (unless agent-shell--subagent-group
      (agent-shell--note-unknown-session state acp-notification))
    (agent-shell--dispatch-notification :state state :acp-notification acp-notification)))

(defun agent-shell--render-notice (state notice)
  "Render NOTICE, a `notice' session update, in STATE's shell.

Session notices (https://agentclientprotocol.com/rfds/session-notices)
carry advisory text that is not part of the conversation: omp's idle
recap, retries, model fallbacks, config warnings.  The title is the
label, colored by severity; the description is the body.  Each notice
gets its own block, above the prompt when no request is in flight."
  (let* ((count (1+ (or (map-elt state :notice-count) 0)))
         (face (pcase (map-elt notice 'severity)
                 ("error" 'agent-shell-error)
                 ("warning" 'agent-shell-warning)
                 (_ 'agent-shell-section-heading)))
         (description (map-elt notice 'description)))
    (map-put! state :notice-count count)
    (agent-shell--update-fragment
     :state state
     :block-id (format "notice-%d" count)
     :label-left (propertize (or (map-elt notice 'title) "Notice") 'font-lock-face face)
     :body (and (stringp description) (not (string-empty-p description)) description)
     :expanded t
     :above-last-prompt (not (agent-shell--active-requests-p state)))))

(defun agent-shell--session-failure (meta)
  "Return the AIR `sessionFailure' record in META, a `_meta' alist, or nil.

claude-agent-acp sends it in a `session_info_update' and in the
`session/prompt' response of a turn that failed."
  (let ((failure (and (listp meta)
                      (map-nested-elt meta '(jetbrains air sessionFailure)))))
    (and (listp failure) failure)))

(defun agent-shell--render-session-failure (state failure)
  "Render FAILURE, an AIR `sessionFailure' record, in STATE's shell.

claude-agent-acp reports retries, lost connections, usage limits and
provider errors this way to a client that names the capability (see
`agent-shell--air-client-capabilities-meta').  The title is the label,
colored by severity; `details' (a retry's cause and wait) is the body.
Each record has a stable `id' whose later revisions (the next retry
attempt, then the turn's error) replace the same block."
  (agent-shell--update-fragment
   :state state
   :block-id (format "session-failure-%s" (or (map-elt failure 'id) "?"))
   :label-left (propertize (or (map-elt failure 'title) "Claude failure")
                           'font-lock-face
                           (if (equal (map-elt failure 'severity) "warning")
                               'agent-shell-warning
                             'agent-shell-error))
   :body (let ((details (map-elt failure 'details)))
           (and (stringp details) (not (string-empty-p details)) details))
   :expanded t
   :above-last-prompt (not (agent-shell--active-requests-p state))))

(defun agent-shell--prompt-response-success-p (acp-response)
  "Return non-nil when ACP-RESPONSE, a `session/prompt' result, ended well.

A turn claude-agent-acp failed still stops with `end_turn', carrying
its error as an AIR `sessionFailure' record in the response's `_meta'."
  (and (equal (map-elt acp-response 'stopReason) "end_turn")
       (not (equal (map-elt (agent-shell--session-failure
                             (map-elt acp-response '_meta))
                            'severity)
                   "error"))))

(defun agent-shell--notification-subagent-group (state acp-notification)
  "Return ACP-NOTIFICATION's subagent group for `agent-shell--subagent-group'.

Non-nil only when the notification's `sessionId' differs from STATE's
own session and names a subagent `subagent_update' already registered
in STATE (see `agent-shell--save-native-subagent') -- i.e. content
attributed to a subagent.  A subagent's lifecycle notifications arrive
on the session that spawned it, so they bind that session instead: the
root's, or the spawning subagent's for a nested one."
  (when (map-nested-elt state '(:session :id))
    (agent-shell--session-subagent-group
     state (map-nested-elt acp-notification '(params sessionId)))))

(defconst agent-shell--agent-states '("running" "requires_action" "idle")
  "Run states an agent can declare, as ACP v2's `state_update' names them.")

(defun agent-shell--note-agent-state (state acp-notification agent-state
                                            &optional stop-reason)
  "Record AGENT-STATE, declared by ACP-NOTIFICATION, as STATE's run state.

The state is the agent's word for whether it is working, which a client
otherwise has to guess from output arriving with no request in flight.
Emit `state-changed' when it changes, with STOP-REASON for an idle
state.  Only the root session's state counts, and only a state in
`agent-shell--agent-states': ACP reserves the rest for extensions."
  (when (and (member agent-state agent-shell--agent-states)
             (not agent-shell--subagent-group)
             (let ((session-id (map-nested-elt acp-notification '(params sessionId))))
               (or (null session-id)
                   (equal session-id (map-nested-elt state '(:session :id)))))
             (not (equal agent-state (map-elt state :agent-state))))
    (agent-shell--ensure-state-key state :agent-state)
    (map-put! state :agent-state agent-state)
    (agent-shell--emit-event
     :event 'state-changed
     :data (list (cons :id nil)
                 (cons :state agent-state)
                 (cons :stop-reason stop-reason)))))

(defun agent-shell--child-states (state)
  "Return the run state of each of STATE's subagents and async tasks.

Each element is (ID RUN-STATE STOP-REASON), in the terms of
`agent-shell--note-agent-state'.  ID is \"subagent/\" or \"task/\" and
the child's own id: a path under the root, as the Program Status
Protocol (OSC 7501) names records.  A subagent runs until its record
gains `:ended-at', waiting while its last update said
\"requires_action\"; an async task until its `:state' is terminal."
  (append
   (mapcar (lambda (entry)
             (let ((subagent (cdr entry)))
               (cons (concat "subagent/" (car entry))
                     (if (map-elt subagent :ended-at)
                         (list "idle" (pcase (map-elt subagent :state)
                                        ("completed" "end_turn")
                                        ("failed" "error")
                                        ("cancelled" "cancelled")))
                       (list (if (equal (map-elt subagent :work-state)
                                        "requires_action")
                                 "requires_action"
                               "running")
                             nil)))))
           (map-elt state :native-subagents))
   (mapcar (lambda (entry)
             (cons (concat "task/" (car entry))
                   (pcase (plist-get (cdr entry) :state)
                     ("completed" (list "idle" "end_turn"))
                     ("failed" (list "idle" "error"))
                     ("stopped" (list "idle" "cancelled"))
                     (_ (list "running" nil)))))
           (map-elt state :async-tasks))))

(defun agent-shell--sync-child-states (state)
  "Emit `state-changed' for each of STATE's children whose run state changed.
Compares `agent-shell--child-states' with what was last reported, so
every subagent and async task change can call it.  Each event carries
the child's `:id'."
  (when-let* ((buffer (map-elt state :buffer))
              ((buffer-live-p buffer)))
    (let ((reported (map-elt state :child-states))
          (current (agent-shell--child-states state)))
      (agent-shell--ensure-state-key state :child-states)
      (map-put! state :child-states current)
      (with-current-buffer buffer
        (dolist (child current)
          (unless (equal (cdr child) (cdr (assoc (car child) reported)))
            (agent-shell--emit-event
             :event 'state-changed
             :data (list (cons :id (car child))
                         (cons :state (nth 1 child))
                         (cons :stop-reason (nth 2 child))))))))))

(defun agent-shell--note-unknown-session (state acp-notification)
  "Warn once that ACP-NOTIFICATION comes from a session STATE does not know.

Content tagged with a session id that is neither STATE's own nor a
subagent the agent announced still renders in the shell, as the root's
would, since there is nowhere better for it.  A notice above it says
where it really came from, so it does not read as the root's own work.
Notified once per such session."
  (when-let* ((session-id (map-nested-elt acp-notification '(params sessionId)))
              (root-session-id (map-nested-elt state '(:session :id)))
              ((not (equal session-id root-session-id)))
              ((not (map-elt state :pending-restore)))
              ((agent-shell--session-bound-notification-p acp-notification))
              ((not (agent-shell--empty-session-message-p
                     (map-nested-elt acp-notification '(params update)))))
              ((not (member session-id (map-elt state :unknown-sessions)))))
    (agent-shell--ensure-state-key state :unknown-sessions)
    (map-put! state :unknown-sessions
              (cons session-id (map-elt state :unknown-sessions)))
    (agent-shell--update-fragment
     :state state
     :block-id (format "unknown-session-%s" session-id)
     :label-left (propertize "Notice" 'font-lock-face 'agent-shell-section-heading)
     :body (format "Updates from session `%s` follow.  The agent never
announced it as a subagent of this session, so they render here as if
this session sent them."
                   session-id)
     :expanded t)))

(cl-defun agent-shell--dispatch-notification (&key state acp-notification)
  "Render ACP-NOTIFICATION into STATE's shell buffer.

`agent-shell--on-notification' binds `agent-shell--render-above-prompt'
around this call to reflect whether the update arrived out of turn."
  (cond ((equal (map-elt acp-notification 'method) "session/update")
         ;; Replayed user_message_chunks aren't followed by
         ;; shell-maker's end-of-prompt marker (no real
         ;; `comint-send-input').  Insert it on the first
         ;; non-user_message_chunk after a user prompt so
         ;; `shell-maker--extract-history' can pair the command with
         ;; its response.  Skipped while pending-restore is buffering
         ;; (nothing is being rendered yet).
         ;; A replayed `cursor_update' follows its user message and renders
         ;; nothing, so the update after it closes the prompt instead.
         (when (and (not (map-elt state :pending-restore))
                    (equal (map-elt state :last-entry-type) "user_message_chunk")
                    (not (member (map-nested-elt acp-notification '(params update sessionUpdate))
                                 '("user_message_chunk" "cursor_update"))))
           ;; User prompts may be replayed in multiple chunks.  Keep chunk
           ;; text contiguous and add the live-path trailing separator only
           ;; when the prompt is complete.
           (agent-shell--append-transcript
            :text "\n\n"
            :file-path agent-shell--transcript-file)
           (with-current-buffer (map-elt state :buffer)
             ;; The marker appends at `point-max', which with a prompt held
             ;; at the buffer end is below it.  Narrow so it closes the
             ;; replayed prompt it belongs to instead.
             (agent-shell--with-buffer-narrowed-to (agent-shell--live-prompt-start)
               (shell-maker-insert-end-of-prompt-marker))))
         (cond
          ;; Pending-restore: accumulate notifications during
          ;; session/load and suppress normal rendering.  Once the
          ;; load completes, the first and last prompt turns are
          ;; replayed through the normal dispatch path.
          ((map-elt state :pending-restore)
           (when (equal (map-nested-elt acp-notification '(params update sessionUpdate))
                        "cursor_update")
             ;; Saved as it arrives, so turns the restore leaves out don't
             ;; take their neighbours' cursors along.
             (agent-shell-fork--save-cursor
              :state state
              :acp-update (map-nested-elt acp-notification '(params update))))
           (agent-shell--append-restore-notification state acp-notification))
          ((member (map-nested-elt acp-notification '(params update sessionUpdate))
                   '("compaction_update" "compaction_summary_chunk"))
           (agent-shell--dispatch-notification
            :state state
            :acp-notification (agent-shell--compaction-as-tool-call
                               state (map-nested-elt acp-notification '(params update)))))
          ((equal (map-nested-elt acp-notification '(params update sessionUpdate)) "agent_message_chunk")
           ;; Decide message boundaries by ACP's `messageId' when present:
           ;; distinct messages must never coalesce, even if an interleaved
           ;; entry (e.g. a tool call) failed to advance `:last-entry-type'
           ;; and left it looking like a continuation.  `messageId' is
           ;; optional (older agents omit it), so fall back to the turn
           ;; boundary heuristic: a new run whenever the previous rendered
           ;; entry was not itself a message chunk.
           (let* ((message-id (map-nested-elt acp-notification '(params update messageId)))
                  ;; Compared within the session the message belongs to: a
                  ;; subagent's messages render here too, and the sessions
                  ;; interleave.
                  (message-session-id (or (map-nested-elt acp-notification '(params sessionId))
                                          (map-nested-elt state '(:session :id))))
                  (new-message (if message-id
                                   (not (equal message-id
                                               (agent-shell--last-agent-message-id
                                                state message-session-id)))
                                 (not (equal (agent-shell--activity-group-session-entry-type state)
                                             "agent_message_chunk"))))
                  ;; ACP's `messageId' is optional.  Keep a separate
                  ;; per-session fallback block when it is absent, because
                  ;; the global chunk counter can advance while another
                  ;; session streams a message between two of this session's
                  ;; chunks.
                  (message-block-id
                   (or message-id
                       (and (not new-message)
                            (agent-shell--last-agent-message-block-id
                             state message-session-id))))
                  (content (agent-shell--content-block-to-markdown
                            (map-nested-elt acp-notification '(params update content))))
                  (whitespace-message (not (string-match-p "[^ \t\r\n]" content))))
             (unless (or whitespace-message (agent-shell--subagent-row state))
               (agent-shell--collapse-expanded-activity-group state))
             (when new-message
               (map-put! state :chunked-group-count (1+ (map-elt state :chunked-group-count)))
               (unless message-id
                 (setq message-block-id
                       (if (eq (agent-shell--activity-group-session-key) :root)
                           (number-to-string (map-elt state :chunked-group-count))
                         (format "%s-%s"
                                 message-session-id
                                 (map-elt state :chunked-group-count))))
                 (agent-shell--set-last-agent-message-block-id
                  state message-session-id message-block-id))
               (agent-shell--append-transcript
                :text (format "\n## Agent (%s)\n\n" (format-time-string "%F %T"))
                :file-path agent-shell--transcript-file))
             ;; Indent markdown headers in LLM output so they nest
             ;; below the transcript's ## section headers.  Applied
             ;; per-chunk: if a header is split across chunks it may
             ;; not be indented (graceful degradation).
             (agent-shell--append-transcript
              :text (agent-shell--indent-markdown-headers content)
              :file-path agent-shell--transcript-file)
             (agent-shell--emit-event
              :event 'agent-message-chunk
              :data (list (cons :text-chunk (map-nested-elt acp-notification '(params update content text)))
                          (cons :meta (map-nested-elt acp-notification '(params update _meta)))))
             (let (;; Out of turn, key under a dedicated namespace so the
                   ;; message forms its own fragment rather than coalescing
                   ;; into the previous turn's final message.  A subagent's
                   ;; message resolves to its row's namespace instead, and
                   ;; keeps it across the turn boundary its message may well
                   ;; straddle.
                   (namespace-id (agent-shell--fragment-namespace-id state))
                   ;; Key on `messageId' when present so distinct messages
                   ;; stay distinct; otherwise fall back to the per-run
                   ;; group count.
                   (block-id (format "%s-agent_message_chunk"
                                     (or message-block-id
                                         (map-elt state :chunked-group-count)))))
               (agent-shell--update-streamed-fragment
                :state state
                :namespace-id namespace-id
                :block-id block-id
                :body content
                :create-new new-message
                :message-id message-id)
               ;; A new message ends the previous one.
               (when new-message
                 (agent-shell--settle-open-message state block-id)
                 (agent-shell--activity-group-set-session-fields
                  state (cons :open-message
                              (list (cons :namespace-id
                                          (or namespace-id (map-elt state :request-count)))
                                    (cons :block-id block-id))))))
             (when-let* ((row (agent-shell--subagent-row state))
                         ((agent-shell--note-subagent-activity
                           state `((:kind . message)
                                   (:block-id . ,(format "%s-agent_message_chunk"
                                                         (or message-block-id
                                                             (map-elt state :chunked-group-count))))))))
               (agent-shell--refresh-subagent-row state row))
             (agent-shell--set-last-agent-message-id state message-session-id message-id)
             (agent-shell--activity-group-note-entry-type
              state "agent_message_chunk" whitespace-message)))
          ((equal (map-nested-elt acp-notification '(params update sessionUpdate)) "tool_call")
           (let* ((tool-call-id (map-nested-elt acp-notification '(params update toolCallId)))
                  (content (map-nested-elt acp-notification '(params update content)))
                  (meta (map-nested-elt acp-notification '(params update _meta)))
                  (auto-review (agent-shell-antigravity--extract-auto-review
                                (list (map-nested-elt acp-notification '(params _meta)) meta)))
                  (display-terminal-p (agent-shell--display-terminal-tool-call-p content meta))
                  (terminal-output (map-nested-elt acp-notification '(params update _meta terminal_output data)))
                  (terminal-exit-code (or (map-nested-elt acp-notification '(params update _meta terminal_exit exit_code))
                                          (map-nested-elt acp-notification '(params update _meta terminal_exit exitCode))))
                  (terminal-exit-signal (map-nested-elt acp-notification '(params update _meta terminal_exit signal)))
                  (status
                   (agent-shell--terminal-tool-call-status
                    (map-nested-elt acp-notification '(params update status))
                    terminal-exit-code
                    terminal-exit-signal)))
             (agent-shell--save-tool-call
              state
              tool-call-id
              (append (list (cons :title (cond
                                          ((and (string= (map-nested-elt acp-notification '(params update title)) "Skill")
                                                (map-nested-elt acp-notification '(params update rawInput command)))
                                           (format "Skill: %s"
                                                   (agent-shell--tool-call-command-to-string
                                                    (map-nested-elt acp-notification '(params update rawInput command)))))
                                          (t
                                           (map-nested-elt acp-notification '(params update title)))))
                            (cons :status status)
                            (cons :kind (map-nested-elt acp-notification '(params update kind)))
                            (cons :command (agent-shell--raw-input-command
                                            (map-nested-elt acp-notification '(params update rawInput))))
                            (cons :description (map-nested-elt acp-notification '(params update rawInput description)))
                            (cons :content content)
                            (cons :locations (map-nested-elt acp-notification '(params update locations)))
                            (cons :raw-input (map-nested-elt acp-notification '(params update rawInput))))
                      (when auto-review
                        (list (cons :auto-review
                                    (agent-shell-antigravity--merge-auto-review
                                     (map-nested-elt state (list :tool-calls tool-call-id :auto-review))
                                     auto-review))))
                      (when display-terminal-p
                        (list (cons :display-terminal-p t)))
                      (when terminal-output
                        (list (cons :terminal-output terminal-output)))
                      (when (or terminal-exit-code terminal-exit-signal)
                        (append (when terminal-exit-code
                                  (list (cons :terminal-exit-code terminal-exit-code)))
                                (when terminal-exit-signal
                                  (list (cons :terminal-exit-signal terminal-exit-signal)))))
                      (when-let* ((diffs (agent-shell--make-diff-infos
                                          :acp-tool-call (map-nested-elt acp-notification '(params update)))))
                        (list (cons :diffs diffs)))))
           (agent-shell--cancel-idle-timer)
           (agent-shell--emit-event
            :event 'tool-call-update
            :data (list (cons :tool-call-id tool-call-id)
                        (cons :tool-call (map-nested-elt state (list :tool-calls tool-call-id)))
                        (cons :meta (map-nested-elt acp-notification '(params update _meta)))))
           (agent-shell--render-tool-call-fragment :state state :tool-call-id tool-call-id)
           ;; Display plan as markdown block if present
           (when-let* ((raw-plan (map-nested-elt acp-notification '(params update rawInput plan)))
                       (block-id (concat tool-call-id "-plan"))
                       (text (agent-shell--plan-content-text raw-plan))
                       ((agent-shell--plan-signal-new-p state block-id text)))
             (agent-shell--update-fragment
              :state state
              :block-id block-id
              :label-left (propertize "Proposed plan" 'font-lock-face 'agent-shell-section-heading)
              :body (agent-shell--format-plan raw-plan)
              :expanded t)))
           (agent-shell--activity-group-note-entry-type state "tool_call"))
          ((equal (map-nested-elt acp-notification '(params update sessionUpdate)) "agent_thought_chunk")
           (let* ((group-id (agent-shell--activity-group-current-id state))
                  (new-thought-p
                   (or (not (equal (agent-shell--activity-group-session-entry-type state)
                                   "agent_thought_chunk"))
                       (not (agent-shell--group-has-thought-p state group-id))))
                  (content (agent-shell--content-block-to-markdown
                            (map-nested-elt acp-notification '(params update content))))
                  (row (agent-shell--subagent-row state))
                  ;; Thoughts in one group (a subagent's row, or a root run
                  ;; a tool call kept open) are told apart by how many came
                  ;; before.
                  (thought-index (max 0 (- (agent-shell--group-thought-count state group-id)
                                           (if new-thought-p 0 1)))))
             (when new-thought-p
               (map-put! state :chunked-group-count (1+ (map-elt state :chunked-group-count)))
               (agent-shell--append-transcript
                :text (format "## Agent's Thoughts (%s)\n\n" (format-time-string "%F %T"))
                :file-path agent-shell--transcript-file))
             (agent-shell--append-transcript
              :text (agent-shell--indent-markdown-headers content)
              :file-path agent-shell--transcript-file)
             (let* ((namespace-id (map-elt row :namespace-id))
                    (block-id (if (or row (> thought-index 0))
                                  (format "%s-agent_thought_chunk-%s" group-id thought-index)
                                (format "%s-agent_thought_chunk" group-id)))
                    ;; Base face for the body.  The markdown styling rendered
                    ;; on top layers its own faces ahead of it, so bold, links
                    ;; and code spans in a thought keep their faces.  Set on
                    ;; both properties for the reason
                    ;; `agent-shell-markdown--mirror-face-to-font-lock-face'
                    ;; gives: fontification clears a plain `face' (it covers a
                    ;; collapsed body long before the renderer, and its
                    ;; mirror, ever sees it), while `font-lock-face' only
                    ;; renders while `font-lock-mode' is on.
                    (body (agent-shell--add-text-properties
                           content
                           'face 'agent-shell-thought-body
                           'font-lock-face 'agent-shell-thought-body))
                    (above-last-prompt (not (agent-shell--active-requests-p state)))
                    (fragment-args
                     (list
                      :label-left (concat
                                   (when-let* ((icon (agent-shell--thought-process-icon)))
                                     (concat icon " "))
                                   (propertize "Thinking" 'font-lock-face 'agent-shell-section-heading))
                      :expanded agent-shell-thought-process-expand-by-default
                      :group-id (unless row group-id)
                      :group-label agent-shell--activity-group-label
                      :group-expanded (agent-shell--activity-group-initial-expanded-p)
                      :navigation nil)))
               (if new-thought-p
                   ;; Open the thought, and with it its group, at once: the
                   ;; header refresh and fold sync below find it in the buffer.
                   (apply #'agent-shell--update-fragment
                          :state state
                          ;; Thoughts share their activity group's namespace
                          ;; with tools.  A turn boundary starts a new run, not
                          ;; a second namespace for the same group.  Subagents
                          ;; keep their pinned row namespace.
                          :namespace-id namespace-id
                          ;; The activity group is globally unique and remains
                          ;; stable across a thought's streamed chunks,
                          ;; including when another session starts a thought
                          ;; between them.
                          :block-id block-id
                          :body body
                          :render-body-images t
                          :above-last-prompt above-last-prompt
                          fragment-args)
                 ;; Continuations batch like message chunks: each render
                 ;; reflows the thought's body, so one per chunk costs a
                 ;; long thought dearly.
                 (agent-shell--update-streamed-fragment
                  :state state
                  :namespace-id namespace-id
                  :block-id block-id
                  :body body
                  :above-last-prompt above-last-prompt
                  :fragment-args fragment-args)))
             ;; Count this thought and relabel the header so a thought-only
             ;; group reads "Thinking"/"Thought" instead of the neutral
             ;; placeholder, and a mixed group can mention it.  Both run once
             ;; per thought run, not per streamed chunk: the header label
             ;; depends only on the thought count (advanced here on
             ;; `new-thought-p') and the group's tool statuses (unchanged
             ;; while a pure thought run streams), so relabeling on every
             ;; chunk repeats an identical update and its buffer scan.
             (when new-thought-p
               (agent-shell--count-group-thought state group-id)
               (when row
                 (agent-shell--note-subagent-activity
                  state `((:kind . thought)
                          (:block-id . ,(format "%s-agent_thought_chunk-%s"
                                                group-id thought-index)))))
               (if row
                   (agent-shell--refresh-subagent-row state row)
                 (agent-shell--refresh-activity-group-header state group-id)
                 (agent-shell--sync-activity-group-fold
                  :state state :group-id group-id))))
           (agent-shell--activity-group-note-entry-type state "agent_thought_chunk"))
          ((and (equal (map-nested-elt acp-notification '(params update sessionUpdate)) "user_message_chunk")
                (agent-shell--subagent-row state))
           ;; A subagent's prompt is what its parent told it, replayed when
           ;; a session loads.  It is no user submission, so it neither
           ;; opens a page nor reaches the shell's prompt history: it
           ;; renders in the subagent's buffer like the rest of its work.
           (let ((new-prompt-p (not (equal (agent-shell--activity-group-session-entry-type state)
                                           "user_message_chunk"))))
             (when new-prompt-p
               (map-put! state :chunked-group-count (1+ (map-elt state :chunked-group-count))))
             (agent-shell--update-fragment
              :state state
              :block-id (format "%s-user_message_chunk" (map-elt state :chunked-group-count))
              :label-left (propertize "Prompt" 'font-lock-face 'agent-shell-section-heading)
              :body (or (map-nested-elt acp-notification '(params update content text)) "")
              :create-new new-prompt-p
              :append (not new-prompt-p)
              :expanded t))
           ;; Its own record only.  The shared `:last-entry-type' reading
           ;; "user_message_chunk" is what closes a replayed root prompt on
           ;; the next update, and this prompt opened none in the shell.
           (agent-shell--activity-group-set-session-fields
            state (cons :last-entry-type "user_message_chunk")))
          ((equal (map-nested-elt acp-notification '(params update sessionUpdate)) "user_message_chunk")
           ;; A user_message_chunk replays a user submission.  Render it
           ;; while a `session/load' or `session/push' is active; with no
           ;; request in flight at all it has nothing to attach to, so
           ;; flag it as anomalous; during a live `session/prompt' it is
           ;; a suppressed no-op.
           (cond
            ((seq-find (lambda (r)
                         (member (map-elt r :method)
                                 (append '("session/load")
                                         (agent-shell-experimental--methods))))
                       (map-elt state :active-requests))
             (let ((new-prompt-p (not (equal (map-elt state :last-entry-type)
                                             "user_message_chunk")))
                   (content-text (or (map-nested-elt acp-notification '(params update content text))
                                     (format "[%s]" (or (map-nested-elt acp-notification '(params update content type))
                                                        "unknown")))))
               (when new-prompt-p
                 ;; A replayed prompt follows the previous turn's agent
                 ;; message, whose `agent_message_chunk' body ends
                 ;; without a trailing newline.  Separate it so the
                 ;; `## User' header lands on its own line instead of
                 ;; gluing onto the agent's last words.
                 (agent-shell--separate-transcript-after-agent-message
                  :last-entry-type (map-elt state :last-entry-type)
                  :file-path agent-shell--transcript-file)
                 (map-put! state :chunked-group-count (1+ (map-elt state :chunked-group-count)))
                 ;; Every replayed turn shares one `:request-count', so its
                 ;; prompt is what starts a fresh turn of plan dedupe (see
                 ;; `agent-shell--plan-signal-new-p').
                 (map-put! (agent-shell--ensure-state-key state :plan-signals)
                           :plan-signals nil)
                 (agent-shell--append-transcript
                  :text (format "## User (%s)\n\n" (format-time-string "%F %T"))
                  :file-path agent-shell--transcript-file))
               ;; Write the prompt raw, matching the live submit path
               ;; (see the "## User" write at turn start), so a restored
               ;; transcript renders identically to a live one rather
               ;; than wrapping the prompt in a `> ' blockquote.
               (agent-shell--append-transcript
                :text (agent-shell--indent-markdown-headers content-text)
                :file-path agent-shell--transcript-file)
               (agent-shell--update-text
                :state state
                :block-id (format "%s-user_message_chunk"
                                  (map-elt state :chunked-group-count))
                :text (if new-prompt-p
                          ;; Match the field/face shape comint emits for
                          ;; a live prompt: prefix is `field=output' (so
                          ;; comint-next-prompt treats it as a prompt
                          ;; boundary), user text has no `field' (sits
                          ;; in the input region just like one the user
                          ;; just typed).
                          (concat (propertize
                                   (map-nested-elt
                                    state '(:agent-config :shell-prompt))
                                   'font-lock-face '(agent-shell-prompt comint-highlight-prompt)
                                   'field 'output)
                                  (propertize content-text
                                              'font-lock-face 'agent-shell-input))
                        (propertize content-text
                                    'font-lock-face 'agent-shell-input))
                :create-new new-prompt-p
                :append t))
             (agent-shell--activity-group-note-entry-type state "user_message_chunk"))
            ((not (agent-shell--active-requests-p state))
             ;; No session/load or session/push to attach this echo to,
             ;; and unlike tool calls or message chunks from a background
             ;; subagent, nothing to render.  Surface it above the fresh
             ;; prompt for reporting.
             (agent-shell--update-fragment
              :state state
              :block-id "out-of-turn-user-message-chunk"
              :label-left (propertize "Out of turn user_message_chunk - ACP server bug"
                                      'font-lock-face 'agent-shell-section-heading)
              :body (agent-shell--make-out-of-session-turn-notification-body state acp-notification)
              :append t
              :above-last-prompt t))))
          ((equal (map-nested-elt acp-notification '(params update sessionUpdate)) "plan")
           (let* ((entries (map-nested-elt acp-notification '(params update entries)))
                  (text (agent-shell--plan-content-text entries)))
             (when (agent-shell--plan-signal-new-p state "plan" text)
               (agent-shell--update-fragment
                :state state
                :block-id "plan"
                :label-left (propertize "Plan" 'font-lock-face 'agent-shell-section-heading)
                :body (agent-shell--format-plan entries)
                :expanded t)
               (when-let* ((row (agent-shell--subagent-row state))
                           ((agent-shell--note-subagent-activity
                             state `((:kind . plan) (:block-id . "plan")
                                     (:text . ,(agent-shell--plan-progress-text entries))))))
                 (agent-shell--refresh-subagent-row state row))))
           (agent-shell--activity-group-note-entry-type state "plan"))
          ((equal (map-nested-elt acp-notification '(params update sessionUpdate))
                  "subagent_update")
           ;; The subagents RFD's upsert: it arrives on the parent and
           ;; names the child `sessionId'.  Its first sighting is the
           ;; spawn.
           (agent-shell--on-subagent-update
            :state state
            :subagent-session-id (map-nested-elt acp-notification '(params update sessionId))
            :update (map-nested-elt acp-notification '(params update)))
           (agent-shell--activity-group-note-entry-type state "subagent_update"))
          ((equal (map-nested-elt acp-notification '(params update sessionUpdate))
                  "session_message")
           ;; Usually to an announced child, so it renders in the child's
           ;; buffer.  To a session nobody announced (a restore that
           ;; replays only the last turn can drop the announcement), it
           ;; renders in the shell after `agent-shell--note-unknown-session'.
           (unless (agent-shell--empty-session-message-p
                    (map-nested-elt acp-notification '(params update)))
             (agent-shell--on-session-message
              :state state
              :session-id (map-nested-elt acp-notification '(params sessionId))
              :update (map-nested-elt acp-notification '(params update)))
             (agent-shell--activity-group-note-entry-type state "session_message")))
          ((equal (map-nested-elt acp-notification '(params update sessionUpdate)) "async_task_spawned")
           (let* ((async-task-id (map-nested-elt acp-notification '(params update asyncTaskId)))
                  (name (map-nested-elt acp-notification '(params update name)))
                  (task-type (map-nested-elt acp-notification '(params update taskType)))
                  (description (map-nested-elt acp-notification '(params update description)))
                  (can-stop (map-nested-elt acp-notification '(params update canStop)))
                  ;; False for tasks already represented by their own card
                  ;; (e.g. a backgrounded Bash tool call): a second card here
                  ;; would just duplicate that one.  It says nothing about
                  ;; whether the task exists or can be stopped, so it gates
                  ;; the rendering below and nothing else.
                  (show-in-transcript (map-nested-elt acp-notification
                                                      '(params update showInTranscript))))
             ;; Registered either way.  `canStop' is the agent's own,
             ;; separate claim, and `agent-shell-stop-async-task' can only
             ;; offer what the registry holds.  Later `async_task_progress'
             ;; and `async_task_state_update' notifications look themselves
             ;; up here too.
             (agent-shell--save-async-task state async-task-id name task-type description
                                           can-stop show-in-transcript)
             (agent-shell--note-async-task-links
              state async-task-id (map-nested-elt acp-notification '(params update)))
             (agent-shell-subagents--changed state)
             (when show-in-transcript
               (agent-shell--render-tracked-work
                :state state
                :block-id (agent-shell--async-task-block-id async-task-id)
                :status "running"
                :name (or name task-type "Background task")
                :body (agent-shell--format-async-task-body description nil nil nil)
                :expanded agent-shell-tool-use-expand-by-default)
               ;; Only when something was drawn: advancing this with nothing
               ;; on screen splits a streaming agent message in two.
               (agent-shell--activity-group-note-entry-type state "async_task_spawned"))))
          ((and (equal (map-nested-elt acp-notification '(params update sessionUpdate)) "async_task_progress")
                (agent-shell--async-task state (map-nested-elt acp-notification '(params update asyncTaskId))))
           (let ((async-task-id (map-nested-elt acp-notification '(params update asyncTaskId))))
             ;; Deliberately not a state write: `async_task_progress' carries
             ;; no `state' of its own and the agent sends one for any
             ;; non-terminal task, paused included, so treating it as
             ;; "running" resumes a paused task in the registry the stop
             ;; command reads.  `async_task_state_update' owns the state.
             ;; A task that draws no card of its own is tracked but not
             ;; drawn, the same as when it spawned.
             (agent-shell--update-async-task
              state async-task-id
              (list :summary (map-nested-elt acp-notification '(params update summary))
                    :last-tool-name (map-nested-elt acp-notification '(params update lastToolName))
                    :usage (map-nested-elt acp-notification '(params update usage))
                    :description (map-nested-elt acp-notification '(params update description))))
             (agent-shell--note-async-task-links
              state async-task-id (map-nested-elt acp-notification '(params update)))
             (agent-shell-subagents--changed state)
             (when-let* ((registered (agent-shell--async-task state async-task-id))
                         ((map-elt registered :show-in-transcript)))
               (agent-shell--render-tracked-work
                :state state
                :block-id (agent-shell--async-task-block-id async-task-id)
                :status (or (map-elt registered :state) "running")
                :name (or (map-elt registered :name)
                          (map-elt registered :task-type)
                          "Background task")
                :body (agent-shell--format-async-task-body
                       (map-elt registered :description)
                       (map-elt registered :summary)
                       (map-elt registered :last-tool-name)
                       (map-elt registered :usage)))
               (agent-shell--activity-group-note-entry-type state "async_task_progress"))))
          ((and (equal (map-nested-elt acp-notification '(params update sessionUpdate)) "async_task_state_update")
                (agent-shell--async-task state (map-nested-elt acp-notification '(params update asyncTaskId))))
           (let* ((async-task-id (map-nested-elt acp-notification '(params update asyncTaskId)))
                  (task-state (map-nested-elt acp-notification '(params update state))))
             (agent-shell--set-async-task-state state async-task-id task-state)
             (agent-shell--update-async-task
              state async-task-id
              (list :summary (map-nested-elt acp-notification '(params update summary))))
             (agent-shell--note-async-task-links
              state async-task-id (map-nested-elt acp-notification '(params update)))
             (agent-shell-subagents--changed state)
             (when-let* ((registered (agent-shell--async-task state async-task-id))
                         ((map-elt registered :show-in-transcript)))
               (agent-shell--render-tracked-work
                :state state
                :block-id (agent-shell--async-task-block-id async-task-id)
                :status task-state
                :name (or (map-elt registered :name)
                          (map-elt registered :task-type)
                          "Background task")
                :body (agent-shell--format-async-task-body
                       (map-elt registered :description)
                       (map-elt registered :summary)
                       (map-elt registered :last-tool-name)
                       (map-elt registered :usage)))
               (agent-shell--activity-group-note-entry-type state "async_task_state_update"))))
          ((equal (map-nested-elt acp-notification '(params update sessionUpdate)) "tool_call_update")
           (let* ((tool-call-id (map-nested-elt acp-notification '(params update toolCallId)))
                  (old-tool-call (map-nested-elt state `(:tool-calls ,tool-call-id)))
                  (content (map-nested-elt acp-notification '(params update content)))
                  (meta (map-nested-elt acp-notification '(params update _meta)))
                  (auto-review (agent-shell-antigravity--extract-auto-review
                                (list (map-nested-elt acp-notification '(params _meta)) meta)))
                  (display-terminal-p (agent-shell--display-terminal-tool-call-p content meta))
                  (new-terminal-output (map-nested-elt acp-notification '(params update _meta terminal_output data)))
                  (terminal-output (when new-terminal-output
                                     (concat (or (map-elt old-tool-call :terminal-output) "")
                                             new-terminal-output)))
                  (terminal-exit-code
                   (or (map-nested-elt acp-notification
                                       '(params update _meta terminal_exit exit_code))
                       (map-nested-elt acp-notification
                                       '(params update _meta terminal_exit exitCode))
                       (map-elt old-tool-call :terminal-exit-code)))
                  (terminal-exit-signal
                   (or (map-nested-elt acp-notification
                                       '(params update _meta terminal_exit signal))
                       (map-elt old-tool-call :terminal-exit-signal)))
                  (status
                   (agent-shell--terminal-tool-call-status
                    (map-nested-elt acp-notification '(params update status))
                    terminal-exit-code
                    terminal-exit-signal
                    (map-elt old-tool-call :status))))
             ;; Update stored tool call data with new status and content.
             (agent-shell--save-tool-call
              state
              tool-call-id
              (append (list (cons :status status)
                            (cons :content content))
                      ;; The initial tool_call notification often has a
                      ;; generic title (eg. "grep", "bash", "Read").
                      ;; The tool_call_update may have a more descriptive
                      ;; title (eg. 'grep -i -n "tool" /path/to/file').
                      ;; Upgrade to the more descriptive title when available.
                      ;; See https://github.com/xenodium/agent-shell/issues/182
                      ;; See https://github.com/xenodium/agent-shell/issues/309
                      (when-let* ((new-title (map-nested-elt acp-notification '(params update title)))
                                  ((not (string-empty-p new-title))))
                        (list (cons :title new-title)))
                      (when-let* ((description (agent-shell--tool-call-command-to-string
                                                (map-nested-elt acp-notification '(params update rawInput description)))))
                        (list (cons :description description)))
                      (when-let* ((command (agent-shell--raw-input-command
                                            (map-nested-elt acp-notification '(params update rawInput)))))
                        (list (cons :command command)))
                      (when-let* ((raw-input (map-nested-elt acp-notification '(params update rawInput))))
                        (list (cons :raw-input raw-input)))
                      (when-let* ((raw-output (map-nested-elt acp-notification '(params update rawOutput))))
                        (list (cons :raw-output raw-output)))
                      (when-let* ((locations (map-nested-elt acp-notification '(params update locations))))
                        (list (cons :locations locations)))
                      ;; Why a failed call never ran (claude-agent-acp).
                      (when-let* ((kind (map-elt (map-elt meta 'claudeCode) 'nonExecutionKind)))
                        (list (cons :non-execution-kind kind)))
                      (when auto-review
                        (list (cons :auto-review
                                    (agent-shell-antigravity--merge-auto-review
                                     (map-elt old-tool-call :auto-review)
                                     auto-review))))
                      (when display-terminal-p
                        (list (cons :display-terminal-p t)))
                      ;; claude-agent-acp's AIR `asyncTasks' marker: the
                      ;; command went on in the background.  Its card
                      ;; follows the command's task from here, possibly
                      ;; turns later, so it keeps the page it is on.
                      (when (eq (map-nested-elt meta '(jetbrains air asyncTasks backgrounded)) t)
                        (append (list (cons :backgrounded t))
                                (unless (or agent-shell--subagent-group
                                            (map-elt old-tool-call :namespace-id))
                                  (list (cons :namespace-id (map-elt state :request-count))))))
                      (when terminal-output
                        (list (cons :terminal-output terminal-output)))
                      (when (or terminal-exit-code terminal-exit-signal)
                        (append (when terminal-exit-code
                                  (list (cons :terminal-exit-code terminal-exit-code)))
                                (when terminal-exit-signal
                                  (list (cons :terminal-exit-signal terminal-exit-signal)))))
                      (when-let* ((diffs (agent-shell--make-diff-infos
                                          :acp-tool-call (map-nested-elt acp-notification '(params update)))))
                        (list (cons :diffs diffs)))))
           ;; OpenCode sends tool_call_update with the populated rawInput
           ;; after session/request_permission, so an open permission
           ;; dialog needs a re-render to surface the arguments.
           ;; See https://github.com/xenodium/agent-shell/issues/617
           (when-let* ((tool-call (map-nested-elt state (list :tool-calls tool-call-id)))
                       ((map-elt tool-call :permission-request-id)))
             (let ((buffers-on-button
                    (seq-filter (lambda (buffer)
                                  (and buffer
                                       (with-current-buffer buffer
                                         (get-text-property (point) 'agent-shell-permission-button))))
                                (list (map-elt state :buffer)
                                      (agent-shell-viewport--buffer
                                       :shell-buffer (map-elt state :buffer)
                                       :existing-only t)))))
               (agent-shell--render-permission-fragment state tool-call-id)
               ;; The buttons were replaced, along with where point was.
               (dolist (buffer buffers-on-button)
                 (with-current-buffer buffer
                   (agent-shell-jump-to-latest-permission-button-row)))))
           (agent-shell--cancel-idle-timer)
           (agent-shell--emit-event
            :event 'tool-call-update
            :data (list (cons :tool-call-id tool-call-id)
                        (cons :tool-call (map-nested-elt state `(:tool-calls ,tool-call-id)))
                        (cons :meta (map-nested-elt acp-notification '(params update _meta)))))
           (let* ((tool-call (map-nested-elt state `(:tool-calls ,tool-call-id)))
                  (body-text (or (agent-shell--tool-call-body tool-call) ""))
                  ;; Whether this update introduces a new tool call rather than
                  ;; editing an earlier one in place.  Captured before the
                  ;; renderer assigns a group, so an in-place update does not
                  ;; look new.
                  (tool-newly-grouped (not (map-elt tool-call :group-id))))
             ;; Log the first terminal status, including failures inferred
             ;; from terminal exit metadata when ACP omits a status.
             (when (and (member status '("completed" "failed"))
                        (not (map-elt tool-call :transcript-logged-p)))
               (agent-shell--append-transcript
                :text (agent-shell--make-transcript-tool-call-entry
                       :status (agent-shell--tool-call-display-status tool-call)
                       :title (map-elt tool-call :title)
                       :kind (map-elt tool-call :kind)
                       :description (map-elt tool-call :description)
                       :command (map-elt tool-call :command)
                       :parameters (agent-shell--extract-tool-parameters
                                    (map-elt tool-call :raw-input))
                       :output body-text)
                :file-path agent-shell--transcript-file)
               (agent-shell--save-tool-call
                state tool-call-id '((:transcript-logged-p . t))))
             ;; Hide permission after sending response.
             ;; Status is completed or failed so the user
             ;; likely selected one of: accepted/rejected/always.
             ;; Remove stale permission dialog.
             (when (member status '("completed" "failed"))
               (when-let* ((subagent-session-id (car-safe agent-shell--subagent-group)))
                 (agent-shell--cancel-subagent-requests
                  state subagent-session-id :tool-call-id tool-call-id :keep-point t))
               (agent-shell--delete-permission-fragment state tool-call-id))
             (agent-shell--render-tool-call-fragment :state state :tool-call-id tool-call-id)
             ;; Only advance the run boundary when this update introduced a new
             ;; tool call (appended at the end).  An in-place update of an
             ;; earlier tool must not erase an intervening entry's boundary.
             (when tool-newly-grouped
               (agent-shell--activity-group-note-entry-type state "tool_call_update")))))
          ((equal (map-nested-elt acp-notification '(params update sessionUpdate)) "available_commands_update")
           (map-put! state :available-commands (map-nested-elt acp-notification '(params update availableCommands)))
           (agent-shell--update-bootstrapping-fragment
            :state state
            :block-id "available_commands_update"
            :label-left (propertize "Available /commands" 'font-lock-face 'agent-shell-section-heading)
            :body (agent-shell--format-available-commands (map-nested-elt acp-notification '(params update availableCommands))))
           (agent-shell--activity-group-note-entry-type state "available_commands_update"))
          ((equal (map-nested-elt acp-notification '(params update sessionUpdate)) "current_mode_update")
           (let ((updated-session (map-elt state :session))
                 (new-mode-id (map-nested-elt acp-notification '(params update currentModeId))))
             (map-put! updated-session :mode-id new-mode-id)
             (map-put! state :session updated-session)
             (message "Session mode: %s"
                      (agent-shell--resolve-session-mode-name
                       new-mode-id
                       (agent-shell--get-available-modes state)))
             ;; Note: No need to set :last-entry-type as no text was inserted.
             (agent-shell--update-header-and-mode-line)))
          ((equal (map-nested-elt acp-notification '(params update sessionUpdate)) "state_update")
           ;; ACP v2's run state, which omp also sends over v1 when the
           ;; client asks (`stateUpdate' in `clientCapabilities._meta').
           (agent-shell--note-agent-state
            state acp-notification
            (map-nested-elt acp-notification '(params update state))
            (map-nested-elt acp-notification '(params update stopReason))))
          ((equal (map-nested-elt acp-notification '(params update sessionUpdate)) "session_info_update")
           (with-current-buffer (map-elt state :buffer)
             (agent-shell--set-session-title
              (map-nested-elt acp-notification '(params update title))))
           ;; AIR sessionIndex: archiving closes the session.  The agent
           ;; reports it only to the connection that has the session
           ;; loaded, which is this shell's own.  acp.el decodes JSON
           ;; false as nil, so only a present flag changes the state.
           (let ((air (map-nested-elt acp-notification
                                      '(params update _meta jetbrains air))))
             (when (and (listp air) (assq 'archived air))
               (agent-shell--set-session-archived
                state (eq (map-elt air 'archived) t)))
             ;; AIR goal: a snapshot, or null once cleared.  Updates
             ;; that only carry a title have no `goal' key.
             (when (and (listp air) (assq 'goal air))
               (agent-shell--set-goal state (map-elt air 'goal)))
             ;; AIR agentFileChangeReport: sent just before the turn's
             ;; response.
             (when-let* ((report (and (listp air) (map-elt air 'agentFileChangeReport))))
               (agent-shell--note-file-changes state report))
             ;; AIR sessionFailure: a retry warning, or an error that
             ;; outlives its turn (a lost connection, a replayed limit).
             (when-let* ((failure (and (listp air) (map-elt air 'sessionFailure))))
               (agent-shell--render-session-failure state failure)))
           ;; The prompt the agent predicts comes next, outside the AIR
           ;; namespace.  An empty list clears it; updates that only carry
           ;; a title have no `promptSuggestions' key.
           (let ((meta (map-nested-elt acp-notification '(params update _meta))))
             (when (and (listp meta) (assq 'promptSuggestions meta))
               (agent-shell--set-prompt-suggestions
                state (agent-shell--prompt-suggestions-from-acp
                       (map-elt meta 'promptSuggestions))))
             ;; The forks of claude-agent-acp and omp send the name other
             ;; sessions use to message this one (see
             ;; `agent-shell-copy-session-name').
             (when-let* ((address (and (listp meta)
                                       (map-nested-elt meta '(claudeCode messagingName address))))
                         ((stringp address)))
               ;; Absent from the session's initial keys, so not `map-put!'.
               (setf (alist-get :messaging-name (map-elt state :session)) address)))
           ;; Note: No need to set :last-entry-type as no text was inserted.
           nil)
          ((equal (map-nested-elt acp-notification '(params update sessionUpdate)) "notice")
           (agent-shell--render-notice state (map-nested-elt acp-notification '(params update)))
           ;; Note: No need to set :last-entry-type: the notice is its own
           ;; block, and a streamed agent message continues past it.
           nil)
          ((equal (map-nested-elt acp-notification '(params update sessionUpdate)) "config_option_update")
           ;; claude-agent-acp also reports each native subagent's model
           ;; and effort on the subagent's session.  Those describe the
           ;; subagent and must not replace the root's options.  Match on
           ;; the session id rather than `agent-shell--subagent-group': a
           ;; `last' or `first-last' restore drops the `subagent_update'
           ;; that registers a child, yet replays its config options.
           (when (let ((session-id (map-nested-elt acp-notification '(params sessionId)))
                       (root-id (map-nested-elt state '(:session :id))))
                   (or (null session-id) (null root-id) (equal session-id root-id)))
             (agent-shell--save-config-options
              :state state
              :acp-config-options (map-nested-elt acp-notification '(params update configOptions)))
             (agent-shell--update-header-and-mode-line)
             (agent-shell--emit-event
              :event 'config-option-update
              :data (list (cons :config-options (agent-shell--config-options state))
                          (cons :meta (map-nested-elt acp-notification '(params update _meta))))))
           ;; Note: No need to set :last-entry-type as no text was inserted.
           nil)
          ((equal (map-nested-elt acp-notification '(params update sessionUpdate)) "usage_update")
           ;; Extract context window and cost information
           (agent-shell--update-usage-from-notification
            :state state
            :acp-update (map-nested-elt acp-notification '(params update)))
           ;; Update header to reflect new context usage indicator
           (agent-shell--update-header-and-mode-line)
           (agent-shell--refresh-usage-fragment :state state)
           (agent-shell--emit-event
            :event 'usage-update
            :data (list (cons :usage (map-elt state :usage))
                        (cons :meta (map-nested-elt acp-notification '(params update _meta)))))
           ;; Note: This is session-level state, no need to set :last-entry-type
           nil)
          ((equal (map-nested-elt acp-notification '(params update sessionUpdate)) "cursor_update")
           ;; Session cursors: where `agent-shell-edit-prompt-at-point' can
           ;; rewind or fork, and where `agent-shell-fork' can start.
           ;; Nothing renders, so `:last-entry-type' stays.  One replayed by
           ;; the restore was saved for forking when it arrived.
           (let ((update (map-nested-elt acp-notification '(params update))))
             (unless (seq-find (lambda (cursor)
                                 (equal (map-elt cursor :id) (map-elt update 'cursorId)))
                               (map-elt state :session-cursors))
               (agent-shell-fork--save-cursor :state state :acp-update update))
             (agent-shell--handle-cursor-update state update)))
          ((equal (map-nested-elt acp-notification '(params update sessionUpdate)) "session_push_end")
           ;; Before the turn ends, or a queued prompt dispatched by
           ;; `on-finished' takes over the pending chunk's namespace.
           (agent-shell--flush-stream-render state)
           (agent-shell-experimental--on-session-push-end
            :state state
            :on-finished (lambda ()
                           (agent-shell--finish-output :config shell-maker--config
                                                      :success t)
                           (agent-shell--prompt-queue-process-next))))
          (acp-logging-enabled
           (agent-shell--update-fragment
            :state state
            :block-id "unhandled-notification"
            :label-left (propertize "Unhandled"
                                    'font-lock-face 'agent-shell-section-heading)
            :body (agent-shell--make-unhandled-notification-body acp-notification)
            :append t
            :above-last-prompt (not (shell-maker-busy)))
           (agent-shell--activity-group-note-entry-type state nil))))
        ((equal (map-elt acp-notification 'method) "elicitation/complete")
         (agent-shell-elicitation--complete
          :state state
          :elicitation-id (map-nested-elt acp-notification '(params elicitationId))))
        ((equal (map-elt acp-notification 'method) "$/cancel_request")
         ;; The agent gave up waiting, for example on a sign-in that took
         ;; too long, or on a permission for work that stopped.
         (let ((request-id (map-nested-elt acp-notification '(params requestId))))
           (agent-shell-elicitation--withdraw :state state :id request-id)
           (when-let* ((request-id)
                       (tool-call-id
                        (car (seq-find (lambda (entry)
                                         (equal (map-elt (cdr entry) :permission-request-id)
                                                request-id))
                                       (map-elt state :tool-calls)))))
             (agent-shell--send-permission-response
              :client (map-elt state :client)
              :request-id request-id
              :cancelled t
              :state state
              :tool-call-id tool-call-id
              :keep-point t))))
        ((equal (map-elt acp-notification 'method) "auth/status_update")
         (map-put! state :auth-status
                   (agent-shell--make-auth-status (map-elt acp-notification 'params)))
         (agent-shell--update-bootstrapping-fragment
          :state state
          :block-id "auth_status_update"
          :label-left (propertize "Account" 'font-lock-face 'agent-shell-section-heading)
          :body (agent-shell--format-auth-status (map-elt state :auth-status)))
         (agent-shell--emit-event
          :event 'auth-status-update
          :data (list (cons :auth-status (map-elt state :auth-status))
                      (cons :meta (map-nested-elt acp-notification '(params _meta))))))
        ((equal (map-elt acp-notification 'method) "quota/status_update")
         (map-put! state :quota (agent-shell--make-quota (map-elt acp-notification 'params)))
         (agent-shell--refresh-usage-fragment :state state))
        ((and (equal (map-elt acp-notification 'method) "_claude/sdkMessage")
              (equal (map-nested-elt acp-notification '(params message subtype))
                     "vcs_state_changed"))
         ;; claude-agent-acp forwards the raw SDK messages a session's
         ;; `emitRawSDKMessages' filter names.  The CLI sends this one
         ;; after a shell command it sees commit, push, merge or rebase.
         ;; Nothing renders: subscribers act on it.
         (let ((message (map-nested-elt acp-notification '(params message))))
           (agent-shell--emit-event
            :event 'vcs-state-changed
            :data (list (cons :kind (map-elt message 'kind))
                        (cons :branch (map-elt message 'branch))
                        (cons :cwd (map-elt message 'cwd))))))
        ((and (equal (map-elt acp-notification 'method) "_claude/sdkMessage")
              (equal (map-nested-elt acp-notification '(params message subtype))
                     "session_state_changed"))
         ;; The CLI's own run state, in ACP v2's `state_update' vocabulary.
         ;; It also covers the turns the CLI starts on its own, such as the
         ;; follow-up to a finished background task.
         (agent-shell--note-agent-state
          state acp-notification
          (map-nested-elt acp-notification '(params message state))))
        (acp-logging-enabled
         (agent-shell--update-fragment
          :state state
          :block-id "unhandled-notification"
          :label-left (propertize "Unhandled"
                                  'font-lock-face 'agent-shell-section-heading)
          :body (agent-shell--make-unhandled-notification-body acp-notification)
          :append t
          :above-last-prompt (not (shell-maker-busy)))
         (agent-shell--activity-group-note-entry-type state nil))))

(defun agent-shell--render-permission-fragment (state tool-call-id)
  "Render TOOL-CALL-ID's permission dialog in STATE.

A dialog a native subagent asks for renders twice: in the shell, headed
with the subagent's name, since that is where the user is, and in the
subagent's own buffer beside the tool call it is about.  Either copy
answers the request, and answering removes both (see
`agent-shell--delete-permission-fragment').  The shell's copy carries
the name because nothing else says whose request it is, and a button
opening the subagent's buffer.  It stays in the turn that raised it,
which a subagent can outlive."
  (let* ((tool-call (map-nested-elt state (list :tool-calls tool-call-id)))
         (subagent (cdr-safe agent-shell--subagent-group))
         (make-body (lambda (source-session-id)
                      (with-current-buffer (map-elt state :buffer)
                        (agent-shell--make-tool-call-permission-text
                         :tool-call tool-call
                         :tool-call-id tool-call-id
                         :client (map-elt state :client)
                         :state state
                         :source-session-id source-session-id))))
         (body (funcall make-body (car-safe agent-shell--subagent-group)))
         (block-id (format "permission-%s" tool-call-id)))
    (let ((agent-shell--subagent-group nil))
      (agent-shell--update-fragment
       :state state
       :namespace-id (map-elt tool-call :permission-namespace-id)
       :block-id block-id
       :label-left (when subagent
                     (concat (or (agent-shell--subagent-name-label subagent) "Subagent")
                             " "
                             (propertize "needs approval"
                                         'font-lock-face 'agent-shell-section-heading)))
       :body body
       :expanded t
       :navigation 'never
       :above-last-prompt (not (agent-shell--active-requests-p state))))
    (when subagent
      (agent-shell--update-fragment
       :state state
       :block-id block-id
       :body (funcall make-body nil)
       :expanded t
       :navigation 'never))))

(defun agent-shell--delete-permission-fragment (state tool-call-id)
  "Remove TOOL-CALL-ID's permission dialog from wherever STATE rendered it.
That is the shell and, for a native subagent's tool call, the
subagent's buffer too (see `agent-shell--render-permission-fragment')."
  (let ((block-id (format "permission-%s" tool-call-id)))
    (let ((agent-shell--subagent-group nil))
      (agent-shell--delete-fragment
       :state state
       :namespace-id (map-nested-elt state (list :tool-calls tool-call-id
                                                 :permission-namespace-id))
       :block-id block-id))
    (when-let* ((group (agent-shell--session-subagent-group
                        state (map-nested-elt state (list :tool-calls tool-call-id
                                                          :subagent-session-id)))))
      (let ((agent-shell--subagent-group group))
        (agent-shell--delete-fragment :state state :block-id block-id)))))

(cl-defun agent-shell--on-request (&key state acp-request)
  "Handle incoming ACP-REQUEST using STATE.

A permission request from a native subagent binds that subagent as the
dispatching session (see `agent-shell--subagent-group'), the way its
notifications do."
  (let ((agent-shell--subagent-group
         (when (equal (map-elt acp-request 'method) "session/request_permission")
           (agent-shell--session-subagent-group
            state (map-nested-elt acp-request '(params sessionId))))))
    (agent-shell--dispatch-request :state state :acp-request acp-request)))

(defun agent-shell--permission-default-to-no-p (acp-request)
  "Return non-nil if permission ACP-REQUEST must not default to approving.

claude-agent-acp sets `_meta.jetbrains.air.permission.defaultToNo' when
Claude Code asks that a stray keystroke not approve the request."
  (eq (map-nested-elt acp-request
                      '(params _meta jetbrains air permission defaultToNo))
      t))

(cl-defun agent-shell--dispatch-request (&key state acp-request)
  "Handle ACP-REQUEST using STATE, as `agent-shell--on-request' bound it."
  (cond ((equal (map-elt acp-request 'method) "session/request_permission")
         (let* ((tool-call-id (map-nested-elt acp-request '(params toolCall toolCallId)))
                (old-tool-call (map-nested-elt state (list :tool-calls tool-call-id)))
                (auto-review (agent-shell-antigravity--extract-auto-review
                              (list (map-nested-elt acp-request '(params toolCall _meta))
                                    (map-nested-elt acp-request '(params _meta))))))
           (agent-shell--save-tool-call
            state tool-call-id
            (append (list (cons :title (map-nested-elt acp-request '(params toolCall title)))
                          (cons :status (map-nested-elt acp-request '(params toolCall status)))
                          (cons :kind (map-nested-elt acp-request '(params toolCall kind)))
                          (cons :permission-request-id (map-elt acp-request 'id))
                          (cons :permission-namespace-id (map-elt state :request-count))
                          (cons :permission-actions (agent-shell--make-permission-actions
                                                     (map-nested-elt acp-request '(params options))
                                                     (agent-shell--permission-default-to-no-p acp-request))))
                    ;; claude-agent-acp marks a request that a stray keystroke
                    ;; must not approve, and gives its reason, in the AIR
                    ;; permission record.
                    (when (agent-shell--permission-default-to-no-p acp-request)
                      (list (cons :permission-default-to-no t)))
                    (when-let* ((description (map-nested-elt
                                              acp-request
                                              '(params _meta jetbrains air permission description)))
                                ((stringp description))
                                ((not (string-empty-p description))))
                      (list (cons :permission-description description)))
                    (when auto-review
                      (list (cons :auto-review
                                  (agent-shell-antigravity--merge-auto-review
                                   (map-elt old-tool-call :auto-review)
                                   auto-review))))
                    (when-let* ((raw-input (map-nested-elt acp-request '(params toolCall rawInput))))
                      (list (cons :raw-input raw-input)))
                    (when-let* ((content (map-nested-elt acp-request '(params toolCall content))))
                      (list (cons :content content)))
                    (when-let* ((locations (map-nested-elt acp-request '(params toolCall locations))))
                      (list (cons :locations locations)))
                    (when-let* ((diffs (agent-shell--make-diff-infos
                                        :acp-tool-call (map-nested-elt acp-request '(params toolCall)))))
                      (list (cons :diffs diffs)))))
           (when (and auto-review (map-elt old-tool-call :group-id))
             (agent-shell--render-tool-call-fragment :state state :tool-call-id tool-call-id))
           (let ((permission-handled
                  (and (functionp agent-shell-permission-responder-function)
                       (funcall agent-shell-permission-responder-function
                                (list (cons :tool-call (map-nested-elt state (list :tool-calls tool-call-id)))
                                      (cons :options (agent-shell--make-permission-actions
                                                      (map-nested-elt acp-request '(params options))
                                                      (agent-shell--permission-default-to-no-p acp-request)))
                                      (cons :respond (lambda (option-id)
                                                       (agent-shell--send-permission-response
                                                        :client (map-elt state :client)
                                                        :request-id (map-elt acp-request 'id)
                                                        :option-id option-id
                                                        :state state
                                                        :tool-call-id tool-call-id)
                                                       t)))))))
             (unless permission-handled
               (when-let* ((raw-plan (map-nested-elt acp-request '(params toolCall rawInput plan)))
                           (block-id (concat tool-call-id "-plan"))
                           (text (agent-shell--plan-content-text raw-plan))
                           ((agent-shell--plan-signal-new-p state block-id text)))
                 (agent-shell--update-fragment
                  :state state
                  :block-id block-id
                  :label-left (propertize "Proposed plan" 'font-lock-face 'agent-shell-section-heading)
                  :body (agent-shell--format-plan raw-plan)
                  :expanded t
                  :above-last-prompt (not (agent-shell--active-requests-p state))))
               (agent-shell--render-permission-fragment state tool-call-id)
               (when-let* ((row (agent-shell--subagent-row state))
                           ((agent-shell--note-subagent-activity
                             state `((:kind . permission) (:id . ,tool-call-id)
                                     (:block-id . ,(format "permission-%s" tool-call-id))))))
                 (agent-shell--refresh-subagent-row state row))
               (agent-shell-jump-to-latest-permission-button-row)
               (when-let* (((map-elt state :buffer))
                           (viewport-buffer (agent-shell-viewport--buffer
                                             :shell-buffer (map-elt state :buffer)
                                             :existing-only t)))
                 (with-current-buffer viewport-buffer
                   (agent-shell-jump-to-latest-permission-button-row)))
               (let ((data (list (cons :request-id (map-elt acp-request 'id))
                                 (cons :tool-call-id tool-call-id)
                                 (cons :tool-call (map-nested-elt state (list :tool-calls tool-call-id)))
                                 (cons :meta (map-nested-elt acp-request '(params _meta))))))
                 (agent-shell--emit-event
                  :event 'permission-request
                  :data data)
                 (agent-shell--start-idle-timer :event 'permission-request :data data))
               (agent-shell--activity-group-note-entry-type state "session/request_permission")))))
        ((equal (map-elt acp-request 'method) "fs/read_text_file")
         (agent-shell--on-fs-read-text-file-request
          :state state
          :acp-request acp-request))
        ((equal (map-elt acp-request 'method) "fs/write_text_file")
         (agent-shell--on-fs-write-text-file-request
          :state state
          :acp-request acp-request))
        ((equal (map-elt acp-request 'method) "session/push")
         (agent-shell-experimental--on-session-push-request
          :state state
          :acp-request acp-request))
        ((equal (map-elt acp-request 'method) "elicitation/create")
         (agent-shell-elicitation--on-create-request
          :state state
          :acp-request acp-request))
        (t
         (let ((method (map-elt acp-request 'method)))
           (agent-shell--update-fragment
            :state state
            :block-id "Unhandled Incoming Request"
            :body (format "⚠ Unhandled incoming request: \"%s\"" method)
            :create-new t
            :navigation 'never
            :above-last-prompt (not (agent-shell--active-requests-p state)))
           ;; Send error response to prevent client from hanging.
           (acp-send-response
            :client (map-elt state :client)
            :response `((:request-id . ,(map-elt acp-request 'id))
                        (:error . ,(acp-make-error
                                    :code -32601
                                    :message (format "Method not found: %s" method)))))
           (agent-shell--activity-group-note-entry-type state nil)))))

(cl-defun agent-shell--extract-buffer-text (&key buffer line limit)
  "Extract text from BUFFER starting from LINE with optional LIMIT.
If the buffer's file has changed, prompt the user to reload it."
  (with-current-buffer buffer
    (when (and (buffer-file-name)
               (not (verify-visited-file-modtime))
               (y-or-n-p (format "%s has changed on file.  Reload? "
                                 (buffer-name))))
      (revert-buffer t nil nil))
    (save-restriction
      (widen)
      (save-excursion
        (goto-char (point-min))
        (when (and line (> line 1))
          ;; Seems odd to use forward-line but
          ;; that's what `goto-line' recommends.
          (forward-line (1- line)))
        (let ((start (point)))
          (if limit
              ;; Seems odd to use forward-line but
              ;; that's what `goto-line' recommends.
              (forward-line limit)
            (goto-char (point-max)))
          (buffer-substring-no-properties start (point)))))))

(cl-defun agent-shell--on-fs-read-text-file-request (&key state acp-request)
  "Handle fs/read_text_file ACP-REQUEST with STATE."
  (condition-case err
      (let* ((path (agent-shell--resolve-path (map-nested-elt acp-request '(params path))))
             (line (or (map-nested-elt acp-request '(params line)) 1))
             (limit (map-nested-elt acp-request '(params limit)))
             (existing-buffer (find-buffer-visiting path))
             (content (if existing-buffer
                          ;; Read from open buffer (includes unsaved changes)
                          (agent-shell--extract-buffer-text :buffer existing-buffer :line line :limit limit)
                        ;; No open buffer, read from file
                        (with-temp-buffer
                          (insert-file-contents path)
                          (agent-shell--extract-buffer-text :buffer (current-buffer) :line line :limit limit)))))
        (acp-send-response
         :client (map-elt state :client)
         :response (acp-make-fs-read-text-file-response
                    :request-id (map-elt acp-request 'id)
                    :content content)))
    (quit
     ;; Handle C-g interrupts during file read prompts
     (acp-send-response
      :client (map-elt state :client)
      :response (acp-make-fs-read-text-file-response
                 :request-id (map-elt acp-request 'id)
                 :error (acp-make-error
                         :code -32603
                         :message "Operation cancelled by user"))))
    (file-missing
     ;; File doesn't exist - return RESOURCE_NOT_FOUND (-32002).
     ;; This allows agents to distinguish "file not found" from actual errors.
     (acp-send-response
      :client (map-elt state :client)
      :response (acp-make-fs-read-text-file-response
                 :request-id (map-elt acp-request 'id)
                 :error (acp-make-error
                         :code -32002
                         :message "Resource not found"
                         :data `((path . ,(nth 3 err)))))))
    (error
     (acp-send-response
      :client (map-elt state :client)
      :response (acp-make-fs-read-text-file-response
                 :request-id (map-elt acp-request 'id)
                 :error (acp-make-error
                         :code -32603
                         :message (error-message-string err)))))))

(defun agent-shell--call-with-inhibited-minor-modes (modes thunk)
  "Call THUNK with MODES temporarily disabled in the current buffer.

Disable each mode in MODES that is enabled in the current buffer and has
a buffer-local mode variable.  Re-enable any modes disabled by this
function before returning."
  (let (disabled)
    (unwind-protect
        (progn
          (dolist (mode modes)
            (when (and (symbolp mode)
                       (fboundp mode)
                       (boundp mode)
                       (symbol-value mode)
                       (local-variable-p mode))
              (funcall mode -1)
              (push mode disabled)))
          (funcall thunk))
      (dolist (mode disabled)
        (funcall mode 1)))))

(cl-defun agent-shell--unchanged-lengths (&key destination-buffer replacement-buffer)
  "Return lengths of the text shared at the start and end of both buffers.

Return an alist with :prefix and :suffix lengths, or nil when the
accessible text of DESTINATION-BUFFER and REPLACEMENT-BUFFER is
identical.  The suffix never overlaps the prefix.

For example, \"say hello world\" and \"say hi world\" return

  ((:prefix . 5) (:suffix . 6))"
  (let* ((case-fold-search nil)
         (destination-start (with-current-buffer destination-buffer (point-min)))
         (destination-end (with-current-buffer destination-buffer (point-max)))
         (replacement-start (with-current-buffer replacement-buffer (point-min)))
         (replacement-end (with-current-buffer replacement-buffer (point-max)))
         (comparison (compare-buffer-substrings
                      destination-buffer destination-start destination-end
                      replacement-buffer replacement-start replacement-end)))
    (unless (zerop comparison)
      (let* ((prefix (1- (abs comparison)))
             (suffix 0)
             (upper (- (min (- destination-end destination-start)
                            (- replacement-end replacement-start))
                       prefix)))
        ;; Binary search: if a suffix matches, every shorter one does too.
        (while (< suffix upper)
          (let ((candidate (/ (+ suffix upper 1) 2)))
            (if (zerop (compare-buffer-substrings
                        destination-buffer (- destination-end candidate) (- destination-end suffix)
                        replacement-buffer (- replacement-end candidate) (- replacement-end suffix)))
                (setq suffix candidate)
              (setq upper (1- candidate)))))
        (list (cons :prefix prefix)
              (cons :suffix suffix))))))

(cl-defun agent-shell--replace-file-buffer-contents (&key replacement-buffer max-secs)
  "Replace the current buffer's text with that of REPLACEMENT-BUFFER.

Stop diffing after MAX-SECS and replace the changed text wholesale.

On Emacs 31 and later, only the text between the unchanged start and
end of both buffers is replaced, so change hooks see the edited region
rather than the whole buffer.  Earlier versions replace the whole
buffer."
  (if (< emacs-major-version 31)
      (with-suppressed-warnings ((obsolete replace-buffer-contents))
        (replace-buffer-contents replacement-buffer max-secs))
    (when-let* ((destination-buffer (current-buffer))
                (unchanged (agent-shell--unchanged-lengths
                            :destination-buffer destination-buffer
                            :replacement-buffer replacement-buffer)))
      ;; On timeout Emacs 31 uses the replacement buffer's accessible text.
      (with-current-buffer replacement-buffer
        (save-restriction
          (narrow-to-region (+ (point-min) (map-elt unchanged :prefix))
                            (- (point-max) (map-elt unchanged :suffix)))
          (with-current-buffer destination-buffer
            (replace-region-contents (+ (point-min) (map-elt unchanged :prefix))
                                     (- (point-max) (map-elt unchanged :suffix))
                                     replacement-buffer max-secs)))))))

(cl-defun agent-shell--on-fs-write-text-file-request (&key state acp-request)
  "Handle fs/write_text_file ACP-REQUEST with STATE."
  (condition-case err
      (let* ((path (agent-shell--resolve-path (map-nested-elt acp-request '(params path))))
             (content (map-nested-elt acp-request '(params content)))
             (dir (file-name-directory path))
             (buffer (or (find-buffer-visiting path)
                         ;; Prevent auto-insert-mode
                         ;; See issue #170
                         (let ((auto-insert nil))
                           (find-file-noselect path)))))
        (when (and dir (not (file-exists-p dir)))
          (make-directory dir t))
        (with-temp-buffer
          (insert content)
          (let ((content-buffer (current-buffer))
                (inhibit-read-only t))
            (with-current-buffer buffer
              (save-restriction
                (widen)
                ;; Set a time-out to prevent locking up on large files
                ;; https://github.com/xenodium/agent-shell/issues/168
                (agent-shell--call-with-inhibited-minor-modes
                 agent-shell-write-inhibit-minor-modes
                 (lambda ()
                   (agent-shell--replace-file-buffer-contents
                    :replacement-buffer content-buffer
                    :max-secs 1.0)))
                (basic-save-buffer)))))
        (agent-shell--emit-event
         :event 'file-write
         :data (list (cons :path path)
                     (cons :content content)
                     (cons :meta (map-nested-elt acp-request '(params _meta)))))
        (acp-send-response
         :client (map-elt state :client)
         :response (acp-make-fs-write-text-file-response
                    :request-id (map-elt acp-request 'id))))
    (quit
     ;; Handle C-g interrupts during file save prompts
     (acp-send-response
      :client (map-elt state :client)
      :response (acp-make-fs-write-text-file-response
                 :request-id (map-elt acp-request 'id)
                 :error (acp-make-error
                         :code -32603
                         :message "Operation cancelled by user"))))
    (error
     (acp-send-response
      :client (map-elt state :client)
      :response (acp-make-fs-write-text-file-response
                 :request-id (map-elt acp-request 'id)
                 :error (acp-make-error
                         :code -32603
                         :message (error-message-string err)))))))

(defun agent-shell--resolve-path (path)
  "Resolve PATH using `agent-shell-path-resolver-function'."
  (funcall (or agent-shell-path-resolver-function #'identity) path))

(defun agent-shell-cache-dir (&rest components)
  "Return the `agent-shell' cache directory, creating it if needed.

The base location is system-dependent and honors `XDG_CACHE_HOME'
when set, falling back to `shell-maker-root-path' on systems without
a known cache location.  COMPONENTS, if given, name a subdirectory beneath the
cache directory, which is created as well.  Return the absolute
path of the resulting directory."
  (let* ((base (or (getenv "XDG_CACHE_HOME")
                   (pcase system-type
                     ('darwin (expand-file-name "Library/Caches" "~"))
                     ('windows-nt (or (getenv "LOCALAPPDATA") (getenv "APPDATA")))
                     ;; Emacs write getCacheDir() into this environment variable
                     ('android (getenv "TMPDIR"))
                     ((or 'ms-dos 'cygwin 'haiku) nil)
                     (_ (expand-file-name ".cache" "~")))
                   (expand-file-name "cache" shell-maker-root-path)))
         (cache-dir (apply #'file-name-concat base "agent-shell" components)))
    (make-directory cache-dir t)
    cache-dir))

(defun agent-shell--global-file (&rest components)
  "Return path to the global file named by COMPONENTS.

Global files are shared across projects and live under
`shell-maker-root-path'.  See `agent-shell--dot-subdir' for per-project
data.

For example:

  (agent-shell--global-file \"sessions.eld\")
  => \"/home/user/.emacs.d/agent-shell/sessions.eld\"

  (agent-shell--global-file \"links\" \"opened.eld\")
  => \"/home/user/.emacs.d/agent-shell/links/opened.eld\""
  (expand-file-name (apply #'file-name-concat "agent-shell" components)
                    shell-maker-root-path))

;; TODO: Remove after 2027-06-30, with its call in `agent-shell--start'.
(defun agent-shell--migrate-history ()
  "Move input history to where shells now look for it.

An existing history is never overwritten.  Skipped in batch mode.

For example, moves \"/home/user/.emacs.d/agent/history\"
to \"/home/user/.emacs.d/agent-shell/history\"."
  (when-let* (((not noninteractive))
              (old (expand-file-name "agent/history" shell-maker-root-path))
              (new (agent-shell--global-file "history"))
              ((file-exists-p old))
              ((not (file-exists-p new))))
    (with-demoted-errors "agent-shell: Could not move input history: %S"
      (make-directory (file-name-directory new) t)
      (rename-file old new))))

(defun agent-shell--stop-reason-description (stop-reason)
  "Return a human-readable text description for STOP-REASON.

https://agentclientprotocol.com/protocol/schema#param-stop-reason"
  (pcase stop-reason
    ("end_turn" "Finished")
    ("max_tokens" "Max token limit reached")
    ("max_turn_requests" "Exceeded request limit")
    ("refusal" "Refused")
    ("cancelled" "Cancelled")
    (_ (format "Stop for unknown reason: %s" stop-reason))))

(defun agent-shell--format-available-commands (commands)
  "Format COMMANDS for shell rendering."
  (string-join
   (seq-map
    (lambda (cmd)
      (concat
       (propertize (concat "/" (map-elt cmd 'name))
                   'font-lock-face 'agent-shell-list-name)
       "\n"
       (propertize (map-elt cmd 'description)
                   'font-lock-face 'agent-shell-secondary)))
    commands)
   "\n\n"))

(defun agent-shell--format-agent-capabilities (capabilities)
  "Format agent CAPABILITIES for shell rendering.

CAPABILITIES is as per ACP spec:

  https://agentclientprotocol.com/protocol/schema#agentcapabilities

Groups capabilities by category and displays them as comma-separated values.

Example output:

  prompt        image, and embedded context
  mcp           http, and sse"
  (let* ((case-fold-search nil)
         (categories (delq nil
                           (mapcar
                            (lambda (pair)
                              (let* ((key (if (symbolp (car pair))
                                              (symbol-name (car pair))
                                            (car pair)))
                                     (value (cdr pair))
                                     ;; "prompt Capabilities" -> "prompt"
                                     (group-name (replace-regexp-in-string
                                                  " Capabilities$" ""
                                                  ;; "promptCapabilities" -> "prompt Capabilities"
                                                  (replace-regexp-in-string "\\([a-z]\\)\\([A-Z]\\)" "\\1 \\2" key))))
                                (cond
                                 ;; Nested capability groups (promptCapabilities, mcpCapabilities)
                                 ((and (listp value)
                                       (not (vectorp value))
                                       (consp (car value)))
                                  (when-let* ((enabled-items (delq nil (mapcar
                                                                        (lambda (cap-pair)
                                                                          ;; Match (key . t) and (key) forms.
                                                                          ;; eg. promptCapabilities uses (image . t)
                                                                          ;; but sessionCapabilities uses (fork).
                                                                          (when (or (eq (cdr cap-pair) t)
                                                                                    (null (cdr cap-pair)))
                                                                            (let* ((cap-key (car cap-pair))
                                                                                   (cap-name (if (symbolp cap-key)
                                                                                                 (symbol-name cap-key)
                                                                                               cap-key)))
                                                                              (downcase
                                                                               (replace-regexp-in-string
                                                                                "\\([a-z]\\)\\([A-Z]\\)" "\\1 \\2"
                                                                                cap-name)))))
                                                                        value))))
                                    (cons (downcase group-name)
                                          (if (= (length enabled-items) 1)
                                              (car enabled-items)
                                            (concat (string-join (butlast enabled-items) ", ")
                                                    " and "
                                                    (car (last enabled-items)))))))
                                 ;; Top-level capabilities (loadSession)
                                 (t
                                  (cons (downcase group-name) nil)))))
                            capabilities))))
    (agent-shell--align-alist
     :data categories
     :columns (list
               (lambda (pair)
                 (propertize (car pair)
                             'font-lock-face 'agent-shell-list-name))
               (lambda (pair)
                 (when (cdr pair)
                   (propertize (cdr pair)
                               'font-lock-face 'agent-shell-secondary))))
     :joiner "\n")))

(cl-defun agent-shell--make-diff-infos (&key acp-tool-call)
  "Make a list of diff infos from ACP-TOOL-CALL.

A single tool call may carry more than one diff (eg.  Codex editing
several files in one turn), so this returns a list with one entry per
diff.  See https://github.com/xenodium/agent-shell/issues/580

Diff items are extracted by `agent-shell--diff-items' and converted by
`agent-shell--make-diff-info', which documents each entry's schema."
  (let ((locations (map-elt acp-tool-call 'locations)))
    (seq-keep (lambda (diff-item)
                (agent-shell--make-diff-info
                 :acp-diff-item diff-item
                 :locations locations))
              (agent-shell--diff-items acp-tool-call))))

(defun agent-shell--diff-items (acp-tool-call)
  "Return the raw diff items in ACP-TOOL-CALL.

Diffs may arrive as standard ACP content with type \"diff\" containing
oldText/newText/path fields:

  https://agentclientprotocol.com/protocol/schema#toolcallcontent

or, for some agents, in rawInput (eg.  Copilot sends old_str/new_str/path;
see https://github.com/xenodium/agent-shell/issues/217, while goose sends
before/after/path; see https://github.com/xenodium/agent-shell/issues/569).

Returns a list of alists with oldText/newText/path keys, normalizing
rawInput variants to that shape.  Items parsed from a unified diff also
carry a line key with their hunk's starting line, and new-line with its
line in the new file.  An item carrying an AIR Git patch is replaced by
the patch's hunks (see `agent-shell--diff-patch-items')."
  (let ((content (map-elt acp-tool-call 'content))
        (raw-input (map-elt acp-tool-call 'rawInput)))
    (cond
     ;; Single diff object
     ((and content (equal (map-elt content 'type) "diff"))
      (agent-shell--diff-patch-items content))
     ;; Vector/array content - collect all diff items
     ((vectorp content)
      (seq-mapcat #'agent-shell--diff-patch-items
                  (seq-filter (lambda (item)
                                (equal (map-elt item 'type) "diff"))
                              content)))
     ;; List content - collect all diff items
     ((and content (listp content))
      (seq-mapcat #'agent-shell--diff-patch-items
                  (seq-filter (lambda (item)
                                (equal (map-elt item 'type) "diff"))
                              content)))
     ;; Attempt to get from rawInput.
     ((and raw-input (map-elt raw-input 'new_str))
      (list `((oldText . ,(or (map-elt raw-input 'old_str) ""))
              (newText . ,(map-elt raw-input 'new_str))
              (path . ,(map-elt raw-input 'path)))))
     ;; Attempt diff from rawInput (eg. Copilot).  One item per hunk,
     ;; so distant hunks aren't rendered as adjacent.  See
     ;; https://github.com/xenodium/agent-shell/issues/931
     ((and raw-input (map-elt raw-input 'diff))
      (mapcar (lambda (hunk)
                `((oldText . ,(map-elt hunk :old))
                  (newText . ,(map-elt hunk :new))
                  (path . ,(or (map-elt raw-input 'fileName)
                               (map-elt raw-input 'path)))
                  (line . ,(map-elt hunk :line))
                  (new-line . ,(map-elt hunk :new-line))))
              (agent-shell--parse-unified-diff
               (map-elt raw-input 'diff))))
     ;; Attempt diff from rawInput (eg. goose).
     ((and raw-input (map-elt raw-input 'before))
      (list `((oldText . ,(or (map-elt raw-input 'before) ""))
              (newText . ,(map-elt raw-input 'after))
              (path . ,(map-elt raw-input 'path))))))))

(defun agent-shell--diff-patch-items (item)
  "Return ITEM, an ACP diff content block, as a list of diff items.

claude-agent-acp sends a Git patch at `_meta.jetbrains.air.diffPatch' to
a client naming \"diffPatch\".  Its oldText and newText are then
placeholders, so the patch's hunks are returned instead, one item each.
A patch this cannot read yields nil, since showing the placeholders
would read as an emptied file.  Any other ITEM is returned on its own."
  (if-let* ((patch (map-nested-elt item '(_meta jetbrains air diffPatch))))
      (when (and (equal (map-elt patch 'version) 1)
                 (equal (map-elt patch 'format) "git_patch")
                 (stringp (map-elt patch 'text)))
        (mapcar (lambda (hunk)
                  `((oldText . ,(map-elt hunk :old))
                    (newText . ,(map-elt hunk :new))
                    (path . ,(map-elt item 'path))
                    (line . ,(map-elt hunk :line))
                    (new-line . ,(map-elt hunk :new-line))))
                (agent-shell--parse-unified-diff (map-elt patch 'text))))
    (list item)))

(cl-defun agent-shell--make-diff-info (&key acp-diff-item locations)
  "Convert a single ACP-DIFF-ITEM to a diff info alist.

ACP-DIFF-ITEM is an alist with oldText/newText/path keys, as produced by
`agent-shell--diff-items'.  Its optional line key (a hunk's starting
line) is carried as a hint for locating the change.

LOCATIONS is the ACP tool call `locations' array.  When ACP-DIFF-ITEM has
no line and an entry's path matches the diff, the entry's line is
carried as the hint instead.  It is optional (and often absent).

Returns an alist of the form:

  ((:old . old-text)
   (:new . new-text)
   (:file . file-path)
   (:line . hint-line)
   (:new-line . new-line))

The :line entry is omitted when no line is available.  :new-line is
present only for a hunk of a unified diff, whose :line is then exact
rather than a hint: both are the lines :old and :new start at.
Returns nil when the item has no newText or path."
  (when-let* ((new-text (map-elt acp-diff-item 'newText))
              (file-path (map-elt acp-diff-item 'path)))
    (append
     ;; oldText can be nil for Write tools creating new files, default to "".
     ;; TODO: Currently don't have a way to capture overwrites
     (list (cons :old (or (map-elt acp-diff-item 'oldText) ""))
           (cons :new new-text)
           (cons :file file-path))
     (when-let* ((line (or (map-elt acp-diff-item 'line)
                           (map-elt (seq-find (lambda (location)
                                                (equal (map-elt location 'path) file-path))
                                              locations)
                                    'line))))
       (list (cons :line line)))
     (when-let* ((new-line (map-elt acp-diff-item 'new-line)))
       (list (cons :new-line new-line))))))

;; Based on https://github.com/editor-code-assistant/eca-emacs/blob/298849d1aae3241bf8828b6558c6deb45d75a3c8/eca-diff.el#L22
(defun agent-shell--parse-unified-diff (diff-string)
  "Return the hunks in unified DIFF-STRING as a list of alists.

Hunks are kept separate so that changes far apart in the file are not
rendered as adjacent.  For example:

  @@ -29,2 +29,1 @@
   a
  -b
  @@ -179,2 +178,2 @@
   c
  +d

returns:

  (((:old . \"a\\nb\\n\") (:new . \"a\\n\") (:line . 29) (:new-line . 29))
   ((:old . \"c\\n\") (:new . \"c\\nd\\n\") (:line . 179) (:new-line . 178)))

where :line is the hunk's starting line in the old file and :new-line
the one in the new file."
  (let (hunks)
    (dolist (diff-line (split-string diff-string "\n"))
      (cond
       ((string-match "^@@ -\\([0-9]+\\)\\(?:,[0-9]+\\)?\\(?: \\+\\([0-9]+\\)\\)?" diff-line)
        (push (append (list (cons :old "")
                            (cons :new "")
                            (cons :line (string-to-number (match-string 1 diff-line))))
                      (when-let* ((new-line (match-string 2 diff-line)))
                        (list (cons :new-line (string-to-number new-line)))))
              hunks))
       ((and hunks (string-match "^\\([ +-]\\)\\(.*\\)" diff-line))
        (let ((prefix (match-string 1 diff-line))
              (text (concat (match-string 2 diff-line) "\n")))
          (unless (equal prefix "+")
            (setf (map-elt (car hunks) :old)
                  (concat (map-elt (car hunks) :old) text)))
          (unless (equal prefix "-")
            (setf (map-elt (car hunks) :new)
                  (concat (map-elt (car hunks) :new) text)))))))
    (nreverse hunks)))

(defun agent-shell--shift-hunk-headers (old-line new-line)
  "Renumber the current buffer's hunk headers to a file's own lines.

The buffer diffs two fragments, which start at OLD-LINE and NEW-LINE of
the old and new file.  For example, with 120 and 118:

  @@ -1,4 +1,5 @@  =>  @@ -120,4 +118,5 @@"
  (goto-char (point-min))
  (while (re-search-forward "^@@ -\\([0-9]+\\)\\(?:,[0-9]+\\)? \\+\\([0-9]+\\)" nil t)
    ;; The later group first, so replacing it leaves the other in place.
    (dolist (group (list (cons 2 new-line) (cons 1 old-line)))
      (replace-match (number-to-string
                      (+ (string-to-number (match-string (car group)))
                         (max 0 (1- (cdr group)))))
                     t t nil (car group)))
    (end-of-line)))

(defun agent-shell--format-diff-as-text (diff)
  "Format DIFF info as text suitable for display in tool call body.

DIFF should be a single entry as returned by `agent-shell--make-diff-infos':
  ((:old . old-text) (:new . new-text) (:file . file-path))"
  (when-let* (diff
              (old-file (make-temp-file "old"))
              (new-file (make-temp-file "new")))
    (unwind-protect
        (progn
          (with-temp-file old-file (insert (map-elt diff :old)))
          (with-temp-file new-file (insert (map-elt diff :new)))
          (agent-shell-with-work-buffer
            (call-process diff-command nil t nil "-U3" old-file new-file)
            ;; Remove file header lines with timestamps
            (goto-char (point-min))
            (when (looking-at "^---")
              (delete-region (point) (progn (forward-line 1) (point))))
            (when (looking-at "^\\+\\+\\+")
              (delete-region (point) (progn (forward-line 1) (point))))
            (when (map-elt diff :new-line)
              (agent-shell--shift-hunk-headers
               (map-elt diff :line) (map-elt diff :new-line)))
            ;; Apply diff syntax highlighting
            (goto-char (point-min))
            (while (not (eobp))
              (let ((line-start (point))
                    (line-end (line-end-position)))
                (cond
                 ;; Removed lines (start with -)
                 ((looking-at "^-")
                  (add-text-properties line-start line-end
                                       '(font-lock-face diff-removed)))
                 ;; Added lines (start with +)
                 ((looking-at "^\\+")
                  (add-text-properties line-start line-end
                                       '(font-lock-face diff-added)))
                 ;; Hunk headers (@@)
                 ((looking-at "^@@")
                  (add-text-properties line-start line-end
                                       '(font-lock-face diff-hunk-header))))
                (forward-line 1)))
            ;; Tag the whole diff as already-rendered output so the
            ;; markdown renderer's avoid-ranges include it — context
            ;; lines like ` # Foo' or ` > Bar' must display verbatim,
            ;; not as a header / blockquote.  See PR #597.
            (add-text-properties (point-min) (point-max)
                                 '(agent-shell-markdown-frozen t
                                                               rear-nonsticky (agent-shell-markdown-frozen)))
            (buffer-string)))
      (delete-file old-file)
      (delete-file new-file))))

(defun agent-shell--diff-box (label)
  "Return a boxed LABEL header string like the tool call changes header.

For example, LABEL \"changes\" returns:

  ╭─────────╮
  │ changes │
  ╰─────────╯"
  (let* ((text (concat " " label " "))
         (line (make-string (length text) ?─)))
    (concat "╭" line "╮\n"
            "│" text "│\n"
            "╰" line "╯")))

(defun agent-shell--format-diffs-as-text (diffs)
  "Format DIFFS as text suitable for display in the tool call body.

DIFFS is a list of diff infos as returned by
`agent-shell--make-diff-infos'.  Each diff is rendered beneath a boxed
header naming its file (or \"changes\" when the file is unknown).
Consecutive hunks of one file share a header."
  (let ((previous nil))
    (when-let* ((sections
                 (seq-keep
                  (lambda (diff)
                    (when-let* ((text (agent-shell--format-diff-as-text diff))
                                (text (funcall agent-shell-diff-text-function text diff)))
                      (let ((same-file (and (map-elt diff :new-line)
                                            (map-elt previous :new-line)
                                            (equal (map-elt diff :file)
                                                   (map-elt previous :file)))))
                        (setq previous diff)
                        (if same-file
                            text
                          (concat (agent-shell--diff-box
                                   (if-let* ((file (map-elt diff :file)))
                                       (agent-shell--shorten-paths file)
                                     "changes"))
                                  "\n\n" text)))))
                  diffs)))
      (string-join sections "\n\n"))))

(defun agent-shell--diff-line-stats (diff)
  "Return added/removed line counts for DIFF, or nil.

DIFF is a single entry as returned by `agent-shell--make-diff-infos'.
Counts come from a unified diff between the old and new text, so
they reflect actual added and removed lines rather than net
line-count change.

For example, replacing 5 old lines with 23 new lines:

  ((:old . \"...5 lines...\") (:new . \"...23 lines...\"))

returns:

  ((:added . 23) (:removed . 5))"
  (when-let* (diff
              (old-file (make-temp-file "agent-shell-old"))
              (new-file (make-temp-file "agent-shell-new")))
    (unwind-protect
        (progn
          (with-temp-file old-file (insert (or (map-elt diff :old) "")))
          (with-temp-file new-file (insert (or (map-elt diff :new) "")))
          (agent-shell-with-work-buffer
            (call-process diff-command nil t nil "-U0" old-file new-file)
            (goto-char (point-min))
            (let ((added 0) (removed 0))
              (while (not (eobp))
                (cond ((looking-at "^\\+\\+\\+"))
                      ((looking-at "^---"))
                      ((looking-at "^\\+") (setq added (1+ added)))
                      ((looking-at "^-") (setq removed (1+ removed))))
                (forward-line 1))
              (list (cons :added added)
                    (cons :removed removed)))))
      (delete-file old-file)
      (delete-file new-file))))

(defun agent-shell--diffs-line-stats (diffs)
  "Return added/removed line counts aggregated across DIFFS, or nil.

DIFFS is a list of diff infos as returned by
`agent-shell--make-diff-infos'.  Counts are summed across every diff.

Returns nil when DIFFS is empty, otherwise:

  ((:added . total-added) (:removed . total-removed))"
  (when diffs
    (let ((added 0) (removed 0))
      (dolist (diff diffs)
        (when-let* ((stats (agent-shell--diff-line-stats diff)))
          (setq added (+ added (map-elt stats :added)))
          (setq removed (+ removed (map-elt stats :removed)))))
      (list (cons :added added)
            (cons :removed removed)))))

(defun agent-shell--format-line-stats (stats)
  "Return a propertized \"+N -M\" summary for STATS, or nil.

STATS is in the form ((:added . N) (:removed . M)).  The added
count is faced with `diff-added' and the removed count with
`diff-removed'.  Returns nil when there are no added or removed
lines.

For example, STATS adding 23 lines and removing 5 returns the
string \"+23 -5\"."
  (when-let* ((added (map-elt stats :added))
              (removed (map-elt stats :removed))
              ((or (> added 0) (> removed 0))))
    (string-join
     (delq nil
           (list (when (> added 0)
                   (propertize (format "+%d" added) 'font-lock-face 'diff-added))
                 (when (> removed 0)
                   (propertize (format "-%d" removed) 'font-lock-face 'diff-removed))))
     " ")))

(defun agent-shell--format-diff-line-stats (diff)
  "Return a propertized \"+N -M\" summary for DIFF, or nil.

DIFF is in the form returned by `agent-shell--make-diff-infos'."
  (agent-shell--format-line-stats (agent-shell--diff-line-stats diff)))

(defun agent-shell--format-diffs-line-stats (diffs)
  "Return a propertized \"+N -M\" summary aggregated across DIFFS, or nil.

DIFFS is a list of diff infos as returned by
`agent-shell--make-diff-infos'."
  (agent-shell--format-line-stats (agent-shell--diffs-line-stats diffs)))

(cl-defun agent-shell--make-error-handler (&key state shell-buffer)
  "Create ACP error handler with SHELL-BUFFER STATE."
  (lambda (acp-error raw-message)
    (agent-shell-heartbeat-stop
     :heartbeat (map-elt state :heartbeat))
    (with-current-buffer (map-elt state :buffer)
      (agent-shell--update-fragment
       :state (agent-shell--state)
       :block-id (format "failed-%s-id:%s-code:%s"
                         (map-elt state :request-count)
                         (or (map-elt acp-error 'id) "?")
                         (or (map-elt acp-error 'code) "?"))
       :body (agent-shell--make-error-dialog-text
              :code (map-elt acp-error 'code)
              :message (if (agent-shell--session-held-p acp-error)
                           ;; The agent let go of the session, so another
                           ;; prompt needs a reload first.
                           (concat (map-elt acp-error 'message)
                                   "\n\n  To continue here, close it there, then"
                                   " M-x agent-shell-reload and send the prompt again.")
                         (map-elt acp-error 'message))
              :raw-message raw-message)
       :create-new t
       :above-last-prompt (not (agent-shell--active-requests-p (agent-shell--state)))))
    ;; TODO: Mark buffer command with shell failure.
    (with-current-buffer shell-buffer
      (agent-shell--emit-event :event 'error
                               :data (list (cons :code (map-elt acp-error 'code))
                                           (cons :message (map-elt acp-error 'message))))
      ;; The shell shows a prompt from creation onward, so an error
      ;; arriving with no turn in flight (bootstrapping failed, or an
      ;; out of turn error) already has a live prompt to type into.
      ;; Printing another would stack a second prompt below any
      ;; unsubmitted input, and comint would strip the highlight off
      ;; the first one.
      (unless (and (not (shell-maker-busy))
                   comint-last-prompt
                   (agent-shell--live-input-prompt-p comint-last-prompt))
        (agent-shell--finish-output :config shell-maker--config
                                   :success t)))))

(cl-defun agent-shell--make-bootstrap-failure-handler (&key state shell-buffer failure)
  "Return an ACP failure handler for a step starting SHELL-BUFFER's session.

Reports the error as `agent-shell--make-error-handler' does with STATE,
then marks the shell failed with FAILURE and the agent's reason (see
`agent-shell--fail-shell'), as it has no session to carry on with.

For example, with FAILURE \"Couldn't initialize agent\" and the agent
answering \"Unsupported protocol version\", the shell's failure reads:

  Couldn't initialize agent: Unsupported protocol version"
  (lambda (acp-error raw-message)
    (funcall (agent-shell--make-error-handler :state state :shell-buffer shell-buffer)
             acp-error raw-message)
    (when (buffer-live-p shell-buffer)
      (with-current-buffer shell-buffer
        (agent-shell--fail-shell
         (if-let* ((reason (map-elt acp-error 'message)))
             (format "%s: %s" failure reason)
           failure))))))

(defun agent-shell--compaction-facts (compaction)
  "Return COMPACTION's trigger, token counts and duration as text, or nil.

COMPACTION is claude-agent-acp's `_meta.jetbrains.air.contextCompaction'.
Any of its fields may be missing.

For example:

  (agent-shell--compaction-facts
   \\='((trigger . \"automatic\") (preTokens . 180000)
     (postTokens . 42000) (durationMs . 5300)))
  => \"automatic, 180k → 42k tokens, 5s\""
  (let ((before (map-elt compaction 'preTokens))
        (after (map-elt compaction 'postTokens))
        (duration (map-elt compaction 'durationMs)))
    (when-let* ((facts (delq nil
                             (list (map-elt compaction 'trigger)
                                   (cond ((and before after)
                                          (format "%s → %s tokens"
                                                  (agent-shell--format-number-compact before)
                                                  (agent-shell--format-number-compact after)))
                                         (before
                                          (format "from %s tokens"
                                                  (agent-shell--format-number-compact before)))
                                         (after
                                          (format "to %s tokens"
                                                  (agent-shell--format-number-compact after))))
                                   (when duration
                                     (format "%ds" (max 1 (round duration 1000.0))))))))
      (string-join facts ", "))))

(defun agent-shell--compaction-as-tool-call (state update)
  "Return the tool-call notification that renders compaction UPDATE in STATE.

UPDATE is a `compaction_update' or `compaction_summary_chunk' from the
ACP session-compaction contract.  It is drawn as the \"Compact
conversation\" tool call agents send to clients without that
capability, so live and replayed compactions look the same as before;
the difference is that the summary arrives as the tool call's content
rather than as a user prompt.  Summary chunks accumulate in STATE's
`:compaction-summaries'; a terminal update with its own summary
replaces them.  A cancelled compaction reads as interrupted, the
closest tool-call status.  The title carries what the agent tells about
it (see `agent-shell--compaction-facts')."
  (let* ((compaction-id (map-elt update 'compactionId))
         (kind (map-elt update 'sessionUpdate))
         (summaries (map-elt state :compaction-summaries))
         (summary (cond
                   ((equal kind "compaction_summary_chunk")
                    (concat (or (map-elt summaries compaction-id) "")
                            (or (map-nested-elt update '(content text)) "")))
                   ((map-elt update 'summary)
                    (mapconcat (lambda (block) (or (map-elt block 'text) ""))
                               (map-elt update 'summary) ""))
                   (t (map-elt summaries compaction-id))))
         (status (pcase (map-elt update 'status)
                   ('nil "in_progress")
                   ("cancelled" "interrupted")
                   (other other)))
         (text (if (and (equal status "failed") (map-elt update 'error))
                   (format "Compaction failed: %s" (map-elt update 'error))
                 summary)))
    ;; A state built before this key existed (a session alive across a
    ;; package reload) has no slot to accumulate into; it still renders.
    (when (and summary (assq :compaction-summaries state))
      (setf (map-elt summaries compaction-id nil #'equal) summary)
      (map-put! state :compaction-summaries summaries))
    `((method . "session/update")
      (params
       . ((update
           . ((sessionUpdate . ,(if (map-nested-elt state `(:tool-calls ,compaction-id))
                                    "tool_call_update"
                                  "tool_call"))
              (toolCallId . ,compaction-id)
              (title . ,(string-join
                         (delq nil (list "Compact conversation"
                                         (agent-shell--compaction-facts
                                          (map-nested-elt
                                           update '(_meta jetbrains air contextCompaction)))))
                         ": "))
              (kind . "think")
              (status . ,status)
              ,@(when (and text (not (string-empty-p text)))
                  `((content . [((type . "content")
                                 (content . ((type . "text")
                                             (text . ,text))))]))))))))))

(defun agent-shell--save-tool-call (state tool-call-id tool-call)
  "Store TOOL-CALL with TOOL-CALL-ID in STATE's :tool-calls alist.

A tool call first seen while a native subagent dispatches is stamped
with that subagent's `:subagent-session-id', which is how a permission
dialog answered from the shell finds its copy in the subagent's buffer,
see `agent-shell--delete-permission-fragment'."
  (let* ((tool-calls (map-elt state :tool-calls))
         (old-tool-call (map-elt tool-calls tool-call-id))
         (updated-tools (copy-alist tool-calls))
         (tool-call-overrides (seq-filter (lambda (pair)
                                            (cdr pair))
                                          (if (and (not old-tool-call)
                                                   agent-shell--subagent-group)
                                              (cons (cons :subagent-session-id
                                                          (car agent-shell--subagent-group))
                                                    tool-call)
                                            tool-call))))
    (setf (map-elt updated-tools tool-call-id)
          (if old-tool-call
              (map-merge 'alist old-tool-call tool-call-overrides)
            tool-call-overrides))
    (map-put! state :tool-calls updated-tools)))

(cl-defun agent-shell--unfinished-tool-calls (&key tool-calls)
  "Return TOOL-CALLS whose activity group still has an unfinished member.

A turn can end with tool calls still running (subagents carry on past
it), and their tool_call_update notifications arrive out of turn.  Keep
those calls, so an update still finds the title and kind it was rendered
with, along with their group siblings, so the group header still counts
every member.  Everything else is no longer needed.

  (agent-shell--unfinished-tool-calls
   :tool-calls \\='((\"t1\" . ((:group-id . \"g1\") (:status . \"completed\")))
                 (\"t2\" . ((:group-id . \"g2\") (:status . \"completed\")))
                 (\"t3\" . ((:group-id . \"g2\") (:status . \"pending\")))))
  ;; => ((\"t2\" . ((:group-id . \"g2\") (:status . \"completed\")))
  ;;     (\"t3\" . ((:group-id . \"g2\") (:status . \"pending\"))))"
  (let ((unfinished (seq-filter (lambda (pair)
                                  (member (map-elt (cdr pair) :status)
                                          '("pending" "in_progress")))
                                tool-calls)))
    (seq-filter (lambda (pair)
                  (or (memq pair unfinished)
                      (when-let* ((group-id (map-elt (cdr pair) :group-id)))
                        (seq-find (lambda (other)
                                    (equal (map-elt (cdr other) :group-id) group-id))
                                  unfinished))))
                tool-calls)))

(cl-defun agent-shell--make-boxed-message (&key text width)
  "Return TEXT framed in a rounded Unicode box.
When WIDTH is nil, the box auto-sizes to fit TEXT (respecting any
existing newlines).  Otherwise the box is WIDTH columns wide and TEXT
is word-wrapped to fit — the usable text area is WIDTH - 4 columns
\(two for the `│' borders and two for the one-column padding on each
side)."
  (let* ((lines (if width
                    (agent-shell-with-work-buffer
                      (insert text)
                      (let ((fill-column (max 1 (- width 4))))
                        (fill-region (point-min) (point-max)))
                      (split-string (buffer-string) "\n"))
                  (split-string text "\n")))
         (text-width (apply #'max 1 (mapcar #'string-width lines)))
         (inner-width (+ text-width 2))
         (middle (mapconcat
                  (lambda (line)
                    (concat "│ " line
                            (make-string
                             (- text-width (string-width line)) ?\s)
                            " │"))
                  lines "\n")))
    (concat "╭" (make-string inner-width ?─) "╮\n"
            middle "\n"
            "╰" (make-string inner-width ?─) "╯")))

(cl-defun agent-shell--make-error-dialog-text (&key code message raw-message)
  "Create formatted error dialog text with CODE, MESSAGE, and RAW-MESSAGE."
  (format "╭─

  %s Error (%s) %s

  %s

  %s

╰─"
          (propertize "⚠" 'font-lock-face 'agent-shell-error)
          (or code "?")
          (propertize "⚠" 'font-lock-face 'agent-shell-error)
          (or message "¯\\_ (ツ)_/¯")
          (agent-shell--make-button
           :text "Details" :help "Details"
           :action (lambda ()
                     (interactive)
                     (agent-shell--view-as-error
                      (agent-shell-with-work-buffer
                        (let ((print-circle t))
                          (pp raw-message (current-buffer))
                          (buffer-string))))))))

(defun agent-shell--view-as-error (text)
  "Display TEXT in a `read-only' error buffer."
  (let ((buf (get-buffer-create "*acp error*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert text))
      (read-only-mode 1))
    (display-buffer buf)))

(defun agent-shell--clean-up ()
  "Clean up resources.

For example, shut down ACP client."
  (when (derived-mode-p 'agent-shell-mode)
    ;; Killing a viewport or subagent buffer shown in a selected, dedicated
    ;; window makes another window's buffer current.  Restore the shell so
    ;; the hooks run after this one act on it, not on that buffer.
    (save-current-buffer
      (let ((state (agent-shell--state))
            (pending-directory-cleanup agent-shell--pending-directory-cleanup))
        (agent-shell--cancel-idle-timer)
        (agent-shell--cancel-stream-render-timer state)
        (agent-shell--emit-event :event 'clean-up)
        (agent-shell--shutdown)
        ;; Kill any open diff buffers associated with tool calls.
        (map-do (lambda (_tool-call-id tool-call-data)
                  (when-let* ((diff-buf (map-elt tool-call-data :diff-buffer)))
                    (agent-shell-diff-kill-buffer diff-buf)))
                (map-elt state :tool-calls))
        (when-let* ((shell-buffer (map-elt state :buffer))
                    (viewport-buffer (agent-shell-viewport--buffer
                                      :shell-buffer shell-buffer
                                      :existing-only t))
                    ((buffer-live-p viewport-buffer)))
          (kill-buffer viewport-buffer))
        (agent-shell-subagents--kill-buffers state)
        ;; Last, so the agent is gone before its working directory can be.
        ;;
        ;; Errors are caught because this runs from `kill-buffer-hook', where
        ;; an error aborts the kill.  A shell whose directory lives on a host
        ;; that went away would leave a buffer that can't be killed.
        (condition-case err
            (when (and pending-directory-cleanup
                       (file-directory-p pending-directory-cleanup))
              (delete-directory pending-directory-cleanup t t))
          (error
           (message "Failed to delete shell directory: %S" err)))))))

(defun agent-shell--shutdown ()
  "Shut down shell activity."
  (unless (derived-mode-p 'agent-shell-mode)
    (error "Not in a shell"))
  (when (map-elt (agent-shell--state) :client)
    (acp-shutdown :client (map-elt (agent-shell--state) :client))
    (map-put! (agent-shell--state) :client nil)
    (map-put! (agent-shell--state) :initialized nil)
    (map-put! (agent-shell--state) :authenticated nil)
    (map-put! (agent-shell--state) :set-model nil)
    (map-put! (agent-shell--state) :set-session-mode nil)
    (map-put! (agent-shell--state) :set-config-options nil)
    ;; TODO: Use `map-put!' after 2026-12-07 (see `agent-shell--handle').
    (setf (map-elt agent-shell--state :init-finished) nil))
  (when-let* ((timer (map-elt (agent-shell--state) :out-of-turn-timer))
              ((timerp timer)))
    (cancel-timer timer)
    (map-put! (agent-shell--state) :out-of-turn-timer nil))
  ;; Batched text is dropped with its timer: the shell is going away.
  (when (map-elt (agent-shell--state) :stream-render-timer)
    (agent-shell--cancel-stream-render-timer (agent-shell--state))
    (map-put! (agent-shell--state) :stream-render-pending nil))
  (agent-shell-heartbeat-stop
   :heartbeat (map-elt (agent-shell--state) :heartbeat)))

(defcustom agent-shell-dot-subdir-function #'agent-shell--dot-subdir-in-repo
  "Function used by `agent-shell--dot-subdir' to resolve subdirectory paths.
Called with one argument, SUBDIR (a string such as \"screenshots\" or
\"transcripts\"), and must return the absolute path to that subdirectory.
Directory creation is handled by `agent-shell--dot-subdir', not by this
function."
  :type '(choice (const :tag "In repo (.agent-shell/)" agent-shell--dot-subdir-in-repo)
                 (function :tag "Custom function"))
  :group 'agent-shell)

(defun agent-shell--dot-subdir-in-repo (subdir)
  "Return path to .agent-shell/SUBDIR under the project root.

For example:

  (agent-shell--dot-subdir-in-repo \"screenshots\")
  => \"/path/to/project/.agent-shell/screenshots\""
  (expand-file-name (file-name-concat ".agent-shell" subdir)
                    (agent-shell-cwd)))

(defun agent-shell--remote-data-key (directory)
  "Return a single file name naming DIRECTORY's host and path.

Flattens a remote directory into one path component, so data kept for
two hosts, or for two projects on one host, can't land in the same
place.  The flattened name is for reading only, since flattening can map
two directories to one name (\"a-b\" and \"a/b\"); a hash of the whole
directory name keeps them apart.

For example:

  (agent-shell--remote-data-key \"/ssh:me@host:/srv/proj/\")
  => \"ssh-me@host-srv-proj-9add514e\""
  (let ((directory (file-name-as-directory directory)))
    (format "%s-%s"
            (string-trim (replace-regexp-in-string "[/:]+" "-" directory) "-+" "-+")
            (substring (md5 directory) 0 8))))

(cl-defun agent-shell--dot-subdir-path (subdir &key local)
  "Return path to SUBDIR for `agent-shell' data, without creating it.
See `agent-shell--dot-subdir' for SUBDIR and LOCAL."
  (unless (functionp agent-shell-dot-subdir-function)
    (error "Set agent-shell-dot-subdir-function to a function"))
  (let ((dir (funcall agent-shell-dot-subdir-function subdir)))
    (unless (and (stringp dir) (not (string-empty-p (string-trim dir))))
      (error "Failed to resolve agent-shell data directory (subdir: %s).  Resulting directory is not a non-empty string (dir: %s)" subdir dir))
    (if (and local (file-remote-p dir))
        (agent-shell-cache-dir
         "remote"
         (agent-shell--remote-data-key (agent-shell-cwd))
         subdir)
      dir)))

(cl-defun agent-shell--dot-subdir (subdir &key local)
  "Return path to SUBDIR for `agent-shell' data, creating it if needed.
Calls `agent-shell-dot-subdir-function' to resolve the path.
When the directory is first created under the project .agent-shell/ directory
inside a git repo and .agent-shell/ is not yet ignored, automatically add it
to .gitignore.  This gitignore update is a one-time operation: if the entry is
later removed from .gitignore it will not be re-added.

When LOCAL is non-nil and the resolved path is on a remote host, return
a directory on this machine instead, named after the remote project.
Use it for data `agent-shell' keeps for itself: transcripts are appended
once per streamed chunk and read by Emacs, so writing them next to a
remote project would cost a round trip per chunk for data that host
never reads.  Set `agent-shell-transcript-file-path-function' to choose
the location yourself."
  (let ((dir (agent-shell--dot-subdir-path subdir :local local)))
    (unless (file-directory-p dir)
      (make-directory dir t)
      (when (agent-shell--dot-subdir-in-repo-p dir)
        (agent-shell--ensure-gitignore (agent-shell-cwd))))
    dir))

(defun agent-shell--dot-subdir-in-repo-p (dir)
  "Return non-nil when DIR is under project's `agent-shell' dot directory.

For example:

  (agent-shell--dot-subdir-in-repo-p
    \"/path/to/project/.agent-shell/screenshots\") => t

  (agent-shell--dot-subdir-in-repo-p
   \"/home/user/.emacs.d/agent-shell/project/screenshots\") => nil"
  (file-in-directory-p dir
                       (file-name-as-directory
                        (expand-file-name ".agent-shell" (agent-shell-cwd)))))

(defun agent-shell--ensure-gitignore (project-root)
  "If .agent-shell/ is not ignored under PROJECT-ROOT, add it to .git/info/exclude."
  (condition-case nil
      (when-let* (((eq 'Git (vc-responsible-backend project-root t)))
                  (default-directory project-root)
                  ((not (zerop (process-file "git" nil nil nil
                                             "check-ignore" "-q" ".agent-shell"))))
                  (git-dir (with-temp-buffer
                              (when (zerop (process-file "git" nil t nil
                                                         "rev-parse" "--git-dir"))
                                (string-trim (buffer-string)))))
                  (exclude-file (expand-file-name "info/exclude" git-dir)))
        (make-directory (file-name-directory exclude-file) t)
        (with-temp-buffer
          (when (file-exists-p exclude-file)
            (insert-file-contents exclude-file))
          (goto-char (point-max))
          (unless (bolp)
            (insert "\n"))
          (insert "/.agent-shell/\n")
          (write-region nil nil exclude-file)))
    (error nil)))

(cl-defun agent-shell--capture-nearby-file (&key file-path capture)
  "Return FILE-PATH after CAPTURE has written it.

CAPTURE is called with the path to write to and must signal on failure.

The screen and the clipboard belong to this machine, so the tools that
read them run here and can't write to a remote FILE-PATH.  When
FILE-PATH is remote, CAPTURE writes to a local staging file which is
then copied across, so CAPTURE's own errors are reported before any
copy is attempted."
  (if (file-remote-p file-path)
      (let ((staging-dir (make-temp-file "agent-shell-capture-" t)))
        (unwind-protect
            (let ((staging-path (expand-file-name
                                 (file-name-nondirectory file-path) staging-dir)))
              (funcall capture staging-path)
              (copy-file staging-path file-path t)
              file-path)
          (delete-directory staging-dir t)))
    (funcall capture file-path)
    file-path))

(cl-defun agent-shell--capture-screenshot (&key destination-dir)
  "Capture a screenshot and save it to DESTINATION-DIR.

Returns the full path to the captured screenshot file on success.
Signals an error on failure.

DESTINATION-DIR is required and must be provided."
  (unless destination-dir
    (error "Destination-dir is required"))
  (agent-shell--capture-nearby-file
   :file-path (expand-file-name
               (format "screenshot-%s.png"
                       (format-time-string "%Y%m%d-%H%M%S"))
               destination-dir)
   :capture
   (lambda (path)
     (let ((command (car agent-shell-screenshot-command))
           (args (append (cdr agent-shell-screenshot-command)
                         (list path))))
       (redisplay) ;; Give redisplay a chance before blocking call-process
       (let ((exit-code (apply #'call-process command nil nil nil args)))
         (cond
          ((not (zerop exit-code))
           (error "Screenshot command failed with exit code %d" exit-code))
          ((not (file-exists-p path))
           (error "Screenshot file was not created"))
          ((zerop (nth 7 (file-attributes path)))
           (error "Screenshot file is empty"))))))))

(cl-defun agent-shell--save-clipboard-image (&key destination-dir no-error)
  "Save clipboard image to DESTINATION-DIR.
Returns the full path to the saved image file on success.
When NO-ERROR is non-nil, return nil instead of signaling errors.

May need external utilities.  See
`agent-shell-clipboard-image-handlers' for details."
  (unless destination-dir
    (error "Destination-dir is required"))
  (let* ((file-path (expand-file-name
                     (format "clipboard-%s.png"
                             (format-time-string "%Y%m%d-%H%M%S"))
                     destination-dir))
         (handler (seq-find
                   (lambda (h)
                     (if (map-elt h :available-p)
                         (funcall (map-elt h :available-p))
                       (executable-find (map-elt h :command))))
                   agent-shell-clipboard-image-handlers)))
    (cond
     ((not handler)
      (unless no-error
        (error "No clipboard image utility found (tried: %s)"
               (string-join (seq-keep (lambda (h) (map-elt h :command))
                                      agent-shell-clipboard-image-handlers)
                            ", "))))
     (t
      (condition-case err
          (agent-shell--capture-nearby-file
           :file-path file-path
           :capture
           (lambda (path)
             (funcall (map-elt handler :save) path)
             (cond
              ((not (file-exists-p path))
               (error "Clipboard image file was not created"))
              ((zerop (nth 7 (file-attributes path)))
               (delete-file path)
               (error "No image found in clipboard")))))
        (error
         (unless no-error
           (signal (car err) (cdr err)))))))))

(defcustom agent-shell-status-kind-label-function
  #'agent-shell--icon-and-kind-status-kind-label
  "Function to render status and kind labels.

Called with two arguments: STATUS (string or nil) and KIND (string or nil).
Should return a propertized string or nil.

STATUS is one of: \"pending\", \"in_progress\", \"completed\", \"failed\".
See URL `https://agentclientprotocol.com/protocol/schema#toolcallstatus'.
A failed tool call that never ran is passed as \"interrupted\" or
\"rejected\" instead, see `agent-shell--tool-call-display-status'.

KIND is the tool call kind string (e.g. \"read\", \"edit\", \"execute\") or nil.
See URL `https://agentclientprotocol.com/protocol/tool-calls'.

KIND is not limited to the kinds ACP defines.  A tool call carrying a
questionnaire is passed as \"question\" whatever kind the agent gave it,
so handle an unrecognised KIND rather than assuming the enum."
  :type 'function
  :group 'agent-shell)

(cl-defun agent-shell--make-status-kind-label (&key status kind)
  "Render STATUS and KIND using `agent-shell-status-kind-label-function'."
  (funcall agent-shell-status-kind-label-function status kind))

(defun agent-shell--shorten-paths (text &optional include-project)
  "Shorten file paths in TEXT relative to project root.

\"/path/to/project/file.txt\" -> \"file.txt\"

With INCLUDE-PROJECT

\"/path/to/project/file.txt\" -> \"project/file.txt\""
  (when text
    (let ((cwd (string-remove-suffix "/" (agent-shell-cwd))))
      (replace-regexp-in-string (concat (regexp-quote
                                         (if include-project
                                             (string-remove-suffix
                                              "/"
                                              (file-name-directory
                                               (directory-file-name cwd)))
                                           cwd)) "/")
                                ""
                                (or text "")))))

(defun agent-shell--first-line (text)
  "Return TEXT's first line, ellipsized when more lines follow.

\"cd /tmp\" -> \"cd /tmp\"
\"cd /tmp\\n\" -> \"cd /tmp\"
\"cd /tmp\\ngrep -n foo bar.el\" -> \"cd /tmp…\""
  (when-let* ((text (string-trim-right (or text "")))
              ((not (string-empty-p text))))
    (concat (seq-first (split-string text "\n"))
            (when (string-search "\n" text)
              "…"))))

(defun agent-shell--tool-call-path (tool-call)
  "Return the file path TOOL-CALL operates on, if any.

Prefers `rawInput.path'; falls back to the first `locations' entry.  Used
to label tool calls whose `title' is just the generic kind name, as pi-acp
does when it sends `title' \"read\" with the path only in
`rawInput.path'/`locations'."
  (or (map-nested-elt tool-call '(:raw-input path))
      (map-elt (seq-first (map-elt tool-call :locations)) 'path)))

(defun agent-shell--label-extends-p (short long)
  "Return non-nil if LONG repeats SHORT, possibly with more words after it.

Both are compared trimmed of whitespace and enclosing backticks.  SHORT
must end at a word boundary in LONG, so \"Read\" does not match
\"Readme update\".

\"Fix bug\" and \"Fix bug (medium effort)\" -> t"
  (let ((short (string-remove-prefix "`" (string-remove-suffix "`" (string-trim short))))
        (long (string-remove-prefix "`" (string-remove-suffix "`" (string-trim long)))))
    (and (string-prefix-p short long)
         (or (= (length short) (length long))
             (not (eq (char-syntax (aref long (length short))) ?w))))))

(defvar-local agent-shell--display-width nil
  "Body width of the window this shell's text was last read in.

Recorded by `agent-shell--display-width' while the shell or its
viewport is on screen, and used while neither is.")

(defun agent-shell--display-width (buffer)
  "Return the body width of the window BUFFER's rendered text is read in.

Prefers a window showing BUFFER itself, then one showing BUFFER's
viewport, whose page mirrors BUFFER's rendered text
\(see `agent-shell-viewport--initialize'), and records that width.
With neither showing -- say, both sit in another workspace -- returns
the width last recorded, else 80.

Never measures some other window: the selected or first window on the
frame is unrelated to where the text is read, and can be far narrower
or wider.  Measuring by it would cut the text to that width -- not just
for display, but for good, since the text is rendered once and copied
around after."
  (if-let* (((buffer-live-p buffer))
            (window (or (get-buffer-window buffer t)
                        (when-let* ((viewport (agent-shell-viewport--buffer
                                               :shell-buffer buffer :existing-only t)))
                          (get-buffer-window viewport t)))))
      (setf (buffer-local-value 'agent-shell--display-width buffer)
            (window-body-width window))
    (or (and (buffer-live-p buffer)
             (buffer-local-value 'agent-shell--display-width buffer))
        80)))

(cl-defun agent-shell--fit-to-window-line (&key text buffer reserved)
  "Return TEXT ellipsized to fit on one line of BUFFER's window.

RESERVED is the number of columns already taken on that line.  BUFFER
displayed in no window is measured where its text is read instead (see
`agent-shell--display-width').

\"cd /tmp && make test\" with 10 columns to spare -> \"cd /tmp &…\""
  (when-let* ((text)
              (available (- (agent-shell--display-width buffer)
                            (or reserved 0))))
    (if (> (string-width text) available)
        (truncate-string-to-width text (max available 1) nil nil "…")
      text)))

(cl-defun agent-shell--propertize-tool-call-title (&key title kind)
  "Return TITLE faced as `default', with a read's line range dimmed.

KIND is the tool call kind.  When KIND is \"read\" and TITLE ends in a
line range, the range is faced with `agent-shell-section-annotation'.

For example, the \"(10 - 20)\" in \"file.el (10 - 20)\" is dimmed."
  (let ((title (propertize title 'font-lock-face 'default)))
    (when (and (equal kind "read")
               (string-match "([0-9]+ *- *[0-9]+)\\s-*\\'" title))
      (put-text-property (match-beginning 0) (match-end 0)
                         'font-lock-face 'agent-shell-section-annotation
                         title))
    title))

(defun agent-shell-make-tool-call-label (state tool-call-id)
  "Create tool call label from STATE using TOOL-CALL-ID.

Returns propertized labels in :status and :title propertized."
  (when-let* ((tool-call (map-nested-elt state `(:tool-calls ,tool-call-id))))
    (let* ((status (agent-shell--make-status-kind-label
                    :status (agent-shell--tool-call-display-status tool-call)
                    ;; A call carrying a questionnaire is a question,
                    ;; whatever kind the agent gave it: those bridged from
                    ;; an ask-the-user tool arrive as the catch-all "other".
                    :kind (if (agent-shell-elicitation--questionnaire-p
                               (map-elt tool-call :raw-input))
                              "question"
                            (map-elt tool-call :kind))))
           (title (when-let* ((raw-title (if (and (agent-shell-elicitation--questionnaire-p
                                                   (map-elt tool-call :raw-input))
                                                  (agent-shell-elicitation--generic-title-p
                                                   (map-elt tool-call :title)))
                                             (agent-shell-elicitation--questionnaire-title
                                              (map-elt tool-call :raw-input))
                                           (map-elt tool-call :title)))
                              (text (agent-shell--abbreviate-home
                                     (agent-shell--shorten-paths raw-title)))
                              ;; Execute commands go to body instead; use description as title.
                              ((not (equal (map-elt tool-call :kind) "execute"))))
                    ;; Strip kind prefix from title to avoid
                    ;; redundancy "[read] Read file.el" becomes
                    ;; "[read] file.el"
                    (let ((stripped (if (and (map-elt tool-call :kind)
                                             (string-match-p (concat "\\`" (regexp-quote
                                                                            (map-elt tool-call :kind)) " ")
                                                             (downcase text)))
                                        (string-trim-left (substring text (length (map-elt tool-call :kind))))
                                      text)))
                      ;; A title that merely repeats the kind (eg. "read" for
                      ;; kind "read") carries no information beyond the status
                      ;; label.  Use the file path instead when one is known.
                      (if (equal (downcase (string-trim stripped))
                                 (downcase (or (map-elt tool-call :kind) "")))
                          (or (agent-shell--shorten-paths (agent-shell--tool-call-path tool-call))
                              stripped)
                        stripped))))
           (auto-review-badge (agent-shell-antigravity--format-auto-review-badge
                               (map-elt tool-call :auto-review)))
           (description (or (agent-shell--abbreviate-home
                             (agent-shell--shorten-paths
                              (map-elt tool-call :description)))
                            ;; Fall back to the first line of the command when
                            ;; description is missing for execute tool calls.
                            ;; Claude Code streams the command ahead of its
                            ;; description, so keep the stand-in to one line
                            ;; rather than flash a wrapped command block.
                            (when (equal (map-elt tool-call :kind) "execute")
                              (agent-shell--fit-to-window-line
                               :text (agent-shell--abbreviate-home
                                      (agent-shell--first-line (map-elt tool-call :title)))
                               :buffer (map-elt state :buffer)
                               ;; Indicator, separator, group indent and
                               ;; continuation marker when fringes are absent.
                               :reserved (+ (string-width (or status ""))
                                            (if auto-review-badge
                                                (1+ (string-width auto-review-badge))
                                              0)
                                            6)))))
           ;; Append a "+N -M" diff summary to edit titles.
           (stats (agent-shell--format-diffs-line-stats (map-elt tool-call :diffs)))
           (label (cond ((and title description
                              (agent-shell--label-extends-p description title))
                         (agent-shell--propertize-tool-call-title
                          :title title :kind (map-elt tool-call :kind)))
                        ((and title description
                              (agent-shell--label-extends-p title description))
                         (agent-shell--propertize-tool-call-title
                          :title description :kind (map-elt tool-call :kind)))
                        ((and title description)
                         (concat
                          (agent-shell--propertize-tool-call-title
                           :title title :kind (map-elt tool-call :kind))
                          " "
                          (propertize description 'font-lock-face 'agent-shell-section-annotation)))
                        (title
                         (agent-shell--propertize-tool-call-title
                          :title title :kind (map-elt tool-call :kind)))
                        (description
                         (propertize description 'font-lock-face 'default))))
           (title-parts (delq nil (list label stats auto-review-badge))))
      `((:status . ,status)
        (:title . ,(when title-parts
                     (agent-shell--elide-paths (string-join title-parts " "))))))))

(defun agent-shell--format-plan (entries)
  "Format plan ENTRIES for shell rendering.

ENTRIES may be a string or a sequence of alists, for example:

  \\='(((status . \"completed\")
       (content . \"Set up environment\"))
      ((status . \"pending\")
       (content . \"Run tests\")))

Strings are returned as-is.  Each alist entry is expected to have
a `status' key and a `content' or `step' key."
  (cond
   ((stringp entries) entries)
   ((or (vectorp entries) (listp entries))
    (agent-shell--align-alist
     :data entries
     :columns (list
               (lambda (entry)
                 (agent-shell--make-status-kind-label :status (map-elt entry 'status)))
               (lambda (entry)
                 (or (map-elt entry 'content)
                     ;; codex-acp uses non-standard 'step
                     ;; instead of standard 'content.
                     (map-elt entry 'step))))
     :separator " "
     :joiner "\n"))))

(defun agent-shell--plan-content-text (source)
  "Return SOURCE's plan text stripped of status decoration.

SOURCE has the shape `agent-shell--format-plan' accepts: a string, or a
sequence of alists with a `content' or `step' key.  Used to compare a
tool call's raw markdown plan against a native `plan' sessionUpdate's
step entries for equivalence, independent of how each is formatted for
display."
  (cond
   ((stringp source) (string-trim source))
   ((or (vectorp source) (listp source))
    (string-trim
     (mapconcat (lambda (entry)
                  (or (map-elt entry 'content) (map-elt entry 'step) ""))
                source "\n")))
   (t "")))

(defun agent-shell--subagent-block-id (subagent-session-id)
  "Return the fragment block id for SUBAGENT-SESSION-ID."
  (format "subagent-%s" subagent-session-id))

(defun agent-shell--async-task-block-id (async-task-id)
  "Return the fragment block id for ASYNC-TASK-ID."
  (format "async-task-%s" async-task-id))

(cl-defun agent-shell--render-tracked-work (&key state block-id status name body expanded)
  "Render tracked work as a fragment keyed by BLOCK-ID in STATE's shell.

STATUS picks the status icon, NAME is the heading beside it, and BODY the
text under it.  EXPANDED is the initial fold state.

Background tasks report a spawn and then a stream of updates, and every
one of those redraws the same card: keying on BLOCK-ID is what makes an
update replace the previous draw rather than stack another card.  The
notification branches that do this differ only in the four values above,
so the shape lives here rather than in each of them.

Native subagents used to render this way too.  They now get a row and
a buffer of their own instead (see `agent-shell--render-subagent-row'),
because unlike a background task, a subagent produces content of its own
that has to live somewhere.  This is now async tasks only, so the kind
tag is hardcoded to \"background\" -- what tells this apart from an
ordinary tool call's `✓ Read foo.el' at a glance -- and NAME gets its
own `agent-shell-async-task-name' face rather than sharing the generic
section-heading one."
  (agent-shell--update-fragment
   :state state
   :block-id block-id
   :label-left (format "%s %s"
                       (agent-shell--make-status-kind-label :status status :kind "background")
                       (propertize name 'font-lock-face 'agent-shell-async-task-name))
   :body body
   :expanded expanded))

(defun agent-shell--plan-signal-new-p (state block-id text)
  "Return non-nil the first time TEXT is recorded for BLOCK-ID this turn.

Return nil (and record nothing) when some *other* block already recorded
the same TEXT in STATE's current turn (keyed by `:request-count'),
meaning it is an equivalent plan already visible to the user under a
different heading -- see `agent-shell--plan-content-text'.  Recording
under BLOCK-ID, not just TEXT, lets the same signal keep updating its own
block across a turn (e.g. native step-status progress, where BLOCK-ID is
always \"plan\") without ever comparing itself against its own prior
value.  A blank TEXT is never recorded or treated as a duplicate."
  (agent-shell--ensure-state-key state :plan-signals)
  (let* ((turn-key (map-elt state :request-count))
         (turn-entries (map-elt (map-elt state :plan-signals) turn-key))
         (duplicate (seq-some (lambda (entry)
                                 (and (not (equal (car entry) block-id))
                                      (equal (cdr entry) text)))
                               turn-entries)))
    (unless (or duplicate (string-empty-p text))
      (map-put! state :plan-signals
                (cons (cons turn-key (cons (cons block-id text)
                                            (assoc-delete-all block-id turn-entries)))
                      (assoc-delete-all turn-key (map-elt state :plan-signals)))))
    (not duplicate)))

(defun agent-shell--save-native-subagent (state subagent-session-id name task)
  "Record SUBAGENT-SESSION-ID's NAME and TASK in STATE's registry.
Called on a subagent's first lifecycle notification (see
`agent-shell--on-subagent-update'); later ones look it up by
SUBAGENT-SESSION-ID.

`:namespace-id' pins the fragment namespace the subagent's row and
everything in its buffer live in, and `:parent' records the session
that spawned it (see `agent-shell--subagent-row-at').  Both are settled
here, at spawn, because a subagent outlives the turn that started it:
deriving either from the root's turn state at render time moves the
row's address mid-flight, and the next update then draws a second row
beside the first instead of updating it."
  (agent-shell--ensure-state-key state :native-subagents)
  (map-put! state :native-subagents
            (cons (cons subagent-session-id
                        (list (cons :name name)
                              (cons :task task)
                              (cons :parent (agent-shell--activity-group-session-key))
                              (cons :namespace-id (or (agent-shell--fragment-namespace-id state)
                                                      (map-elt state :request-count)))
                              (cons :spawned-at (current-time))))
                  (map-elt state :native-subagents))))

(defun agent-shell--native-subagent (state subagent-session-id)
  "Return the alist STATE records for SUBAGENT-SESSION-ID, or nil.
Carries `:name', `:task', `:parent', `:namespace-id', `:spawned-at' and,
once they are known, `:state' and `:transcript-file'."
  (map-elt (map-elt state :native-subagents) subagent-session-id))

(defun agent-shell--update-native-subagent (state subagent-session-id fields)
  "Merge FIELDS, an alist, into SUBAGENT-SESSION-ID's record in STATE.

No-op for a subagent no `subagent_update' registered in STATE.  The record is
replaced rather than edited, so a caller holding the previous one keeps
seeing what it read.

  (agent-shell--update-native-subagent state \"child\" \='((:state . \"completed\")))"
  (when-let* ((subagent (agent-shell--native-subagent state subagent-session-id)))
    (setf (map-elt (map-elt state :native-subagents) subagent-session-id)
          (map-merge 'alist subagent fields))))

(defun agent-shell--start-subagent-transcript (state subagent-session-id)
  "Give SUBAGENT-SESSION-ID in STATE a transcript of its own and log its spawn.

The file sits beside its parent's (see
`agent-shell-subagents--transcript-file-path'), and the parent's
transcript gets an entry naming the subagent, its task and a link to
the file.  The parent is whichever session is dispatching, whose file
`agent-shell--on-notification' has bound `agent-shell--transcript-file'
to, so a nested subagent's spawn is logged in the subagent that spawned
it.

No-op when transcripts are off."
  (when-let* ((parent-file agent-shell--transcript-file)
              (subagent (agent-shell--native-subagent state subagent-session-id)))
    (let* ((parent (map-elt subagent :parent))
           (task (agent-shell--indent-markdown-headers (or (map-elt subagent :task) "")))
           (file (agent-shell-subagents--transcript-file-path
                  :parent-file parent-file
                  :parent-is-subagent (stringp parent)
                  :name (map-elt subagent :name)
                  :session-id subagent-session-id)))
      (condition-case err
          (progn
            (make-directory (file-name-directory file) t)
            (unless (file-exists-p file)
              (write-region (agent-shell-subagents--transcript-header
                             :name (map-elt subagent :name)
                             :task task
                             :session-id subagent-session-id
                             :parent-session-id (if (stringp parent)
                                                    parent
                                                  (map-nested-elt state '(:session :id)))
                             :parent-file parent-file
                             :file file)
                            nil file nil 'no-message))
            (agent-shell--update-native-subagent
             state subagent-session-id (list (cons :transcript-file file))))
        (error
         (message "Failed to initialize subagent transcript: %S" err)
         (setq file nil)))
      (agent-shell--append-transcript
       :text (agent-shell-subagents--transcript-spawn-entry
              :name (map-elt subagent :name)
              :task task
              :file file
              :parent-file parent-file)
       :file-path parent-file))))

(defun agent-shell--log-subagent-state (state subagent-session-id subagent-state)
  "Log SUBAGENT-SESSION-ID reaching SUBAGENT-STATE in both transcripts.

The subagent is looked up in STATE.  The parent's transcript (the
dispatching session's, see `agent-shell--start-subagent-transcript')
says the subagent it spawned is done, and the subagent's own file ends
with the same entry."
  (when-let* ((subagent (agent-shell--native-subagent state subagent-session-id))
              (entry (agent-shell-subagents--transcript-state-entry
                      :name (map-elt subagent :name)
                      :state subagent-state)))
    (agent-shell--append-transcript :text entry :file-path agent-shell--transcript-file)
    (agent-shell--append-transcript :text entry
                                    :file-path (map-elt subagent :transcript-file))))

(defun agent-shell--log-subagent-error (state subagent-session-id message)
  "Log the failure MESSAGE of STATE's SUBAGENT-SESSION-ID in both transcripts.
Written apart from the state entry, as the message can arrive after the
subagent already ended (see `agent-shell--on-subagent-update')."
  (when-let* ((subagent (agent-shell--native-subagent state subagent-session-id))
              (entry (agent-shell-subagents--transcript-error-entry
                      :name (map-elt subagent :name)
                      :message message)))
    (agent-shell--append-transcript :text entry :file-path agent-shell--transcript-file)
    (agent-shell--append-transcript :text entry
                                    :file-path (map-elt subagent :transcript-file))))

(defun agent-shell--subagent-rfd-state (work-state)
  "Return the subagent state string that WORK-STATE stands for, or nil.

WORK-STATE is the `state' of a subagents RFD `subagent_update', an
object such as ((state . \"idle\") (stopReason . \"end_turn\")).  Rows
and transcripts render state strings, so map onto them:
\"running\" and \"requires_action\" are \"running\" (a pending
permission request already shows in the row), and \"idle\" is
\"cancelled\", \"failed\" or \"completed\" by its `stopReason'.  An
idle without one is \"disconnected\": claude-agent-acp saw the work
end, but neither a cancel nor a failure.  So is \"unknown\", which it
sends for a child it can no longer observe (`rfdEndState').  Nil when
WORK-STATE is nil, as for an ancestor announced after a reload.

  (agent-shell--subagent-rfd-state \='((state . \"idle\") (stopReason . \"error\")))
  ;; => \"failed\""
  (pcase (map-elt work-state 'state)
    ((or "running" "requires_action") "running")
    ("unknown" "disconnected")
    ("idle" (pcase (map-elt work-state 'stopReason)
              ("cancelled" "cancelled")
              ("error" "failed")
              ('nil "disconnected")
              (_ "completed")))))

(defun agent-shell--session-message-text (update)
  "Return the text of UPDATE, a subagents RFD `session_message'.
A block without text is named by its type.

  (agent-shell--session-message-text
   \='((content . [((type . \"text\") (text . \"See \")) ((type . \"image\"))])))
  ;; => \"See [image]\""
  (mapconcat (lambda (block)
               (or (map-elt block 'text)
                   (format "[%s]" (or (map-elt block 'type) "unknown"))))
             (append (map-elt update 'content) nil)
             ""))

(defun agent-shell--empty-session-message-p (update)
  "Return non-nil when UPDATE is a `session_message' with nothing to show.

codex-acp sends one without content for a prompt Codex keeps hidden, and
one carrying only ids to link the parent's copy of a message to the
child's."
  (and (equal (map-elt update 'sessionUpdate) "session_message")
       (string-empty-p (agent-shell--session-message-text update))))

(cl-defun agent-shell--on-session-message (&key state session-id update)
  "Render UPDATE, a subagents RFD `session_message' on SESSION-ID, in STATE.

claude-agent-acp sends a child's prompt and each SendMessage message to
it as a `session_message' on the child's session, which
`agent-shell--on-notification' has bound as the dispatching subagent.
It renders in the child's buffer like a replayed prompt, and goes to
the child's transcript.  For a session nobody announced, both are the
shell's.  Its `messageId' keys the fragment, so a message
sent again updates the one already shown.

Two more arrive on the parent, in place of the Agent call that launched
the child: the prompt as the parent sent it, and the child's answer or
hand-back, sent by one of this session's children.  The prompt carries
`recipientMessageId' or, as codex-acp sends it before the child has it,
names SESSION-ID as its sender.  Both go under the child's row, which
stands for the Agent call (see `agent-shell--render-subagent-row').  A
prompt to a child with no row renders on its own as \"To NAME\", folded
like the tool call it replaces, and an answer from one as \"Reply from
NAME\"."
  (let* ((text (agent-shell--session-message-text update))
         (sender (map-elt update 'senderSessionId))
         (sending-child (agent-shell--native-subagent state sender))
         (recipient (map-elt update 'recipientSessionId))
         (outgoing (or (map-elt update 'recipientMessageId)
                       (and sender (equal sender session-id))))
         (reply (and (not outgoing)
                     sending-child
                     (equal (map-elt sending-child :parent)
                            (agent-shell--activity-group-session-key))))
         (label (cond
                 (outgoing
                  (format "To %s" (or (map-elt (agent-shell--native-subagent
                                                state recipient)
                                               :name)
                                      recipient)))
                 ((or reply
                      ;; A child a partial restore never announced.
                      (and sender
                           (equal session-id (map-nested-elt state '(:session :id)))))
                  (format "Reply from %s" (or (map-elt sending-child :name) sender)))
                 (t "Prompt")))
         (child (cond (reply sender)
                      ((and outgoing (agent-shell--subagent-row-at state recipient))
                       recipient))))
    (agent-shell--append-transcript
     :text (format "\n\n## %s (%s)\n\n%s\n\n"
                   label
                   (format-time-string "%F %T")
                   (agent-shell--indent-markdown-headers text))
     :file-path agent-shell--transcript-file)
    (cond
     (child
      (agent-shell--update-native-subagent
       state child
       (if reply
           (list (cons :replies
                       (append (assoc-delete-all
                                (map-elt update 'messageId)
                                (copy-sequence
                                 (map-elt (agent-shell--native-subagent state child)
                                          :replies)))
                               (list (cons (map-elt update 'messageId) text)))))
         (list (cons :prompt text))))
      (agent-shell--render-subagent-row state child))
     (t
      (agent-shell--update-fragment
       :state state
       :block-id (format "session-message-%s" (map-elt update 'messageId))
       :label-left (propertize label 'font-lock-face 'agent-shell-section-heading)
       :body text
       :expanded (or (not outgoing) agent-shell-tool-use-expand-by-default))))))

(defun agent-shell--replayed-unannounced-subagent-end-p (state subagent-session-id update)
  "Return non-nil when UPDATE replays the end of a subagent STATE never saw.

claude-agent-acp's `session/load' replay sends every child's end state
after the last turn, and after the load response each child's current
state once more.  A restore that replays only some turns (see
`agent-shell-session-restore-verbosity') can drop the turn that
announced SUBAGENT-SESSION-ID, and its end is then no spawn: it carries
neither name nor task and would draw a nameless row.  The post-load
update arrives with no request in flight, so this keys on the update
itself rather than on an active load: a live spawn announces itself
running first."
  (and (not (agent-shell--native-subagent state subagent-session-id))
       (member (agent-shell--subagent-rfd-state (map-elt update 'state))
               agent-shell--native-subagent-terminal-states)
       (or (seq-find (lambda (request)
                       (equal (map-elt request :method) "session/load"))
                     (map-elt state :active-requests))
           (not (or (map-elt update 'title) (map-elt update 'description))))))

(cl-defun agent-shell--on-subagent-update (&key state subagent-session-id update)
  "Apply UPDATE, a subagent lifecycle `session/update', to STATE.

UPDATE is the notification's `update' object for SUBAGENT-SESSION-ID, a
subagents RFD `subagent_update'.  Its `title' and `description' become
the subagent's name and task, and its `state' object a state string (see
`agent-shell--subagent-rfd-state').  Every field is optional, an omitted
one leaving what is known alone.

Two more are recorded: a `capabilities' naming `cancel' lets the user
stop this one subagent (see `agent-shell--send-subagent-cancel');
claude-agent-acp sends it on the announce only.  An update that carries
`capabilities' replaces it, so a `null' one, as claude-agent-acp sends
with an `unknown' state for a child it forgot at a reset, takes the
stop away; one that omits the field keeps it.  A failed state's
`error.message' is the failure's text, shown in the row; it can come in
a later update than the failure itself.

An `unknown' state for a child that already ended leaves its outcome
alone: codex-acp sends it when Codex closes a finished child.  A child
announced without a title is named by its number, such as \"#2\", until
one arrives.

The first sighting of a subagent registers it, gives it a transcript
and a buffer, and draws its row.  Later ones update the row in place.
A terminal state retires it.  A child that went idle can run again: a
later non-terminal state makes it running once more.

  (agent-shell--on-subagent-update
   :state state :subagent-session-id \"child\"
   :update \='((sessionUpdate . \"subagent_update\")
             (sessionId . \"child\")
             (state (state . \"idle\") (stopReason . \"end_turn\"))))"
  (when (and subagent-session-id
             (not (agent-shell--replayed-unannounced-subagent-end-p
                   state subagent-session-id update)))
    (agent-shell--watch-agent-process state)
    (let* ((work-state (unless (and (equal (map-nested-elt update '(state state)) "unknown")
                                    (map-elt (agent-shell--native-subagent
                                              state subagent-session-id)
                                             :ended-at))
                         (map-elt update 'state)))
           (subagent-state (agent-shell--subagent-rfd-state work-state))
           (name (map-elt update 'title))
           (task (map-elt update 'description))
           ;; `{cancel: {}}': acp.el decodes the empty object as nil.
           (can-cancel (and (assq 'cancel (map-elt update 'capabilities)) t))
           (error-message (map-nested-elt update '(state error message)))
           (new-error (and error-message
                           (not (equal error-message
                                       (map-elt (agent-shell--native-subagent
                                                 state subagent-session-id)
                                                :error))))))
      (unless (agent-shell--native-subagent state subagent-session-id)
        (agent-shell--save-native-subagent
         state subagent-session-id
         (or name (format "#%d" (1+ (length (map-elt state :native-subagents)))))
         task)
        (agent-shell--start-subagent-transcript state subagent-session-id)
        (agent-shell--start-subagent-buffer state subagent-session-id)
        ;; A subagent spawning one of its own is what it is doing now.
        ;; Its row is relabelled along with the new one's, below.
        (agent-shell--note-subagent-activity
         state `((:kind . subagent) (:id . ,subagent-session-id)
                 (:block-id . ,(agent-shell--subagent-block-id subagent-session-id)))))
      (agent-shell--update-native-subagent
       state subagent-session-id
       (seq-filter #'cdr
                   (list (cons :name name)
                         (cons :task task)
                         (cons :state subagent-state)
                         ;; The RFD state itself, which tells waiting
                         ;; from running (see `agent-shell--child-states').
                         (cons :work-state (map-elt work-state 'state))
                         (cons :can-cancel can-cancel)
                         (cons :error error-message))))
      ;; A `capabilities' that names no `cancel' (null or `{}', both
      ;; decoded as nil) clears the stop, which the filter above keeps.
      (when (and (assq 'capabilities update) (not can-cancel))
        (agent-shell--update-native-subagent
         state subagent-session-id (list (cons :can-cancel nil))))
      ;; A SendMessage ran an idle child again.  The summary kept at
      ;; retirement would otherwise stand in for its new work.
      (when (and subagent-state
                 (not (member subagent-state agent-shell--native-subagent-terminal-states))
                 (map-elt (agent-shell--native-subagent state subagent-session-id)
                          :ended-at))
        (agent-shell--update-native-subagent
         state subagent-session-id
         (list (cons :ended-at nil) (cons :summary nil) (cons :tool-count nil)
               (cons :error nil)))
        ;; One a restore replayed was registered with no transcript file.
        (unless (map-elt (agent-shell--native-subagent state subagent-session-id)
                         :transcript-file)
          (agent-shell--start-subagent-transcript state subagent-session-id)))
      (when (and (member subagent-state agent-shell--native-subagent-terminal-states)
                 (not (map-elt (agent-shell--native-subagent state subagent-session-id)
                               :ended-at)))
        (agent-shell--update-native-subagent
         state subagent-session-id (list (cons :ended-at (current-time))))
        (agent-shell--log-subagent-state state subagent-session-id subagent-state)
        ;; Any other end leaves its requests open: work it left running
        ;; can still need them (the RFD's "Pending requests").
        (when (equal subagent-state "cancelled")
          (agent-shell--cancel-subagent-requests
           state subagent-session-id :keep-point t))
        (agent-shell--retire-subagent state subagent-session-id)
        ;; Nothing more streams into its buffer, so markup held back for
        ;; a following chunk (a trailing image or list item) can render
        ;; now.  The root's turn ending only does this for its own buffer.
        ;; Its last chunks may still be batched; render them first.
        (agent-shell--flush-stream-render state)
        (when-let* ((buffer (agent-shell-subagents--buffer
                             :state state :session-id subagent-session-id)))
          (with-current-buffer buffer
            (agent-shell--render-deferred-markup))))
      ;; After the state entry it explains, whether it came with the
      ;; failure or late (claude-agent-acp's `supplyError').
      (when new-error
        (agent-shell--log-subagent-error state subagent-session-id error-message))
      (agent-shell--render-subagent-row state subagent-session-id)
      ;; A nested subagent may be what its spawner did last, which its
      ;; spawner's row reads with this one's state.
      (when-let* ((parent (map-elt (agent-shell--native-subagent state subagent-session-id)
                                   :parent))
                  ((stringp parent))
                  ((equal (map-nested-elt (agent-shell--native-subagent state parent)
                                          '(:activity :id))
                          subagent-session-id))
                  (parent-row (agent-shell--subagent-row-at state parent)))
        (agent-shell--refresh-subagent-row state parent-row)))))

(defun agent-shell--subagent-row-at (state subagent-session-id)
  "Return the row that stands for SUBAGENT-SESSION-ID in STATE.

A subagent is drawn in two places.  Its own content goes to a buffer of
its own (see `agent-shell-subagents--buffer'), and the session that
spawned it shows a one-line row where the spawn happened, updating as
the subagent works and recording how it ended.  The row is an alist of
`:block-id', `:namespace-id', `:name', `:state', `:parent' and
`:session-id'.  Nil for a session no `subagent_update' registered.

`:block-id' doubles as the group every tool call of the subagent is
filed under, which is what the row's summary counts and what keeps
those tool calls alive past the root's turn (see
`agent-shell--forget-turn-tool-calls').

  (agent-shell--subagent-row-at state \"child\")
  ;; => ((:block-id . \"subagent-child\") (:namespace-id . 1)
  ;;     (:name . \"Researcher\") (:state) (:parent . :root)
  ;;     (:session-id . \"child\"))"
  (when-let* ((subagent (agent-shell--native-subagent state subagent-session-id)))
    (list (cons :block-id (agent-shell--subagent-block-id subagent-session-id))
          (cons :namespace-id (map-elt subagent :namespace-id))
          (cons :name (map-elt subagent :name))
          (cons :state (map-elt subagent :state))
          (cons :parent (map-elt subagent :parent))
          (cons :session-id subagent-session-id))))

(defun agent-shell--subagent-row (state)
  "Return STATE's row for the currently dispatching subagent, or nil.
Nil while the root session is dispatching.  See
`agent-shell--subagent-group' for what binds the dispatching session and
`agent-shell--subagent-row-at' for the row's shape."
  (when-let* ((session-id (car-safe agent-shell--subagent-group)))
    (agent-shell--subagent-row-at state session-id)))

(defun agent-shell--subagent-target-buffer (state)
  "Return the buffer the dispatching subagent's fragments go to in STATE.
Nil while the root session is dispatching, whose fragments go to the
shell.  Makes the subagent's buffer again if the user killed it."
  (when-let* ((session-id (car-safe agent-shell--subagent-group)))
    (agent-shell-subagents--buffer :state state :session-id session-id :create t)))

(defun agent-shell--session-subagent-group (state session-id)
  "Return the `agent-shell--subagent-group' value for SESSION-ID in STATE.
Nil for the root session and for a session no `subagent_update'
registered.

  (agent-shell--session-subagent-group state \"child\")
  ;; => (\"child\" (:name . \"Researcher\") ...)"
  (when-let* ((session-id)
              ((not (equal session-id (map-nested-elt state '(:session :id)))))
              (subagent (agent-shell--native-subagent state session-id)))
    (cons session-id subagent)))

(defun agent-shell--fragment-namespace-id (state)
  "Return the fragment namespace the dispatching session renders into.

For streamed messages, which must not coalesce with the previous turn's
answer.  Activity fragments instead share their group's request namespace
and start a new run at a turn boundary.  Nil means the default applies,
which is STATE's `:request-count'.

A native subagent's content goes to the namespace pinned on its row at
spawn, so its fragments keep one address for as long as it runs: across
the `end_turn' of the turn that spawned it, and across any turn the user
starts while it is still working.  Root content keeps the turn-scoped
rule -- the current request's namespace, or a dedicated `out-of-turn'
one when no request is in flight, so a late update forms its own
fragment instead of coalescing into the previous turn's last one."
  (or (map-elt (agent-shell--subagent-row state) :namespace-id)
      (unless (agent-shell--active-requests-p state)
        "out-of-turn")))

(defun agent-shell--latest-page-namespace-p (state namespace-id)
  "Return non-nil when NAMESPACE-ID's fragments belong to STATE's latest page.

The viewport mirrors live fragments into itself only while it shows the
latest interaction, so a fragment addressed to an earlier turn must not
be mirrored there.  A subagent's row updating after the user has moved
past the turn that spawned it is what makes this reachable: the row
stays pinned to that turn (see `agent-shell--fragment-namespace-id')
while the viewport has moved on.  Nothing is lost by skipping the
mirror -- paging back to that interaction re-reads it from the shell
buffer."
  (or (equal namespace-id "out-of-turn")
      (equal namespace-id (map-elt state :request-count))))

(defun agent-shell--subagent-summary (state row)
  "Return what ROW's subagent has done so far in STATE, or nil.

The same summary an activity group header carries (see
`agent-shell--activity-group-descriptive-text'), e.g. \"Read 2 files\",
since a subagent's tool calls form one group.  Once the subagent is done
its tool calls are released (see `agent-shell--retire-subagent'), so
the summary taken then is kept on its registry entry and read back."
  (let ((block-id (map-elt row :block-id)))
    (or (map-elt (agent-shell--native-subagent state (map-elt row :session-id))
                 :summary)
        (agent-shell--activity-group-descriptive-text
         :members (agent-shell--group-tool-calls :state state :group-id block-id)
         :thought (agent-shell--group-has-thought-p state block-id)))))

(defun agent-shell--subagent-activity-pending-p (state activity)
  "Return non-nil when ACTIVITY in STATE is a permission request not yet answered."
  (and (eq (map-elt activity :kind) 'permission)
       (map-nested-elt state (list :tool-calls (map-elt activity :id)
                                   :permission-request-id))))

(defun agent-shell--note-subagent-activity (state activity)
  "Record ACTIVITY as what STATE's dispatching subagent did last.

ACTIVITY is an alist of `:kind' -- `tool', `permission', `thought',
`message', `plan' or `subagent' --, the `:block-id' of the fragment
showing it in the subagent's buffer, an `:id' for a tool call
\(`tool' and `permission') or a nested subagent's session, and a
`:text' for a plan.  `agent-shell--subagent-activity-label' reads it.

A permission request not yet answered stays the latest activity: the
subagent is stalled on it, which matters more than anything else it
streams in the meantime.  A finished subagent records nothing, its
summary saying what it did.

Return non-nil when the activity changed, so the row's label needs
redrawing.  A message or thought streaming in chunks records the same
activity on every chunk, which costs no redraw."
  (when-let* ((row (agent-shell--subagent-row state))
              (session-id (map-elt row :session-id))
              (subagent (agent-shell--native-subagent state session-id))
              ((not (map-elt subagent :ended-at)))
              (current (or (map-elt subagent :activity) '((:kind))))
              ((not (equal current activity)))
              ((or (eq (map-elt activity :kind) 'permission)
                   (not (agent-shell--subagent-activity-pending-p state current)))))
    (agent-shell--update-native-subagent
     state session-id (list (cons :activity activity)))
    t))

(defun agent-shell--subagent-activity-label (state activity)
  "Return a short label for a subagent's latest ACTIVITY in STATE, or nil.

See `agent-shell--note-subagent-activity' for ACTIVITY's shape.  Read at
render time, so a tool call's title, which a later update may make more
descriptive, stays current.  A tool call's title is cut to its first
line; where it shows decides how much more to cut.  It carries no
status icon: the row it sits in already starts
with the subagent's own.  So it is shown only while it runs, the way a
nested subagent is: once done, the summary beside it counts it.

  (agent-shell--subagent-activity-label state \\='((:kind . thought)))
  ;; => \"Thinking\""
  (pcase (map-elt activity :kind)
    ((or 'tool 'permission)
     (when-let* ((tool-call (map-nested-elt state (list :tool-calls (map-elt activity :id))))
                 (title (agent-shell--first-line
                         (agent-shell--shorten-paths (map-elt tool-call :title)))))
       (cond ((agent-shell--subagent-activity-pending-p state activity)
              (concat (propertize "Needs approval:" 'font-lock-face 'agent-shell-warning)
                      " " title))
             ((not (member (map-elt tool-call :status) '("completed" "failed")))
              title))))
    ('thought (propertize "Thinking" 'font-lock-face 'agent-shell-secondary))
    ('message (propertize "Writing" 'font-lock-face 'agent-shell-secondary))
    ('plan (propertize (map-elt activity :text) 'font-lock-face 'agent-shell-secondary))
    ('subagent
     (when-let* ((nested (agent-shell--subagent-row-at state (map-elt activity :id)))
                 ((not (map-elt (agent-shell--native-subagent state (map-elt activity :id))
                                :ended-at))))
       (string-join (delq nil (list (propertize "Subagent" 'font-lock-face
                                                'agent-shell-secondary)
                                    (agent-shell--subagent-name-label nested)))
                    " ")))))

(defun agent-shell--subagent-latest-activity-label (state session-id)
  "Return SESSION-ID's latest activity label in STATE, or nil once it is done."
  (when-let* ((subagent (agent-shell--native-subagent state session-id))
              ((not (map-elt subagent :ended-at)))
              (activity (map-elt subagent :activity)))
    (agent-shell--subagent-activity-label state activity)))

(defun agent-shell--plan-progress-text (entries)
  "Return how far plan ENTRIES have got, e.g. \"Plan 1/2\".
Just \"Plan\" for a plan given as text, which has no steps to count."
  (if (or (vectorp entries) (consp entries))
      (format "Plan %d/%d"
              (seq-count (lambda (entry) (equal (map-elt entry 'status) "completed"))
                         entries)
              (length entries))
    "Plan"))

(defun agent-shell--subagent-row-width (state row)
  "Return the columns ROW has in STATE's narrowest window showing it, or nil.

ROW renders where its subagent was spawned: the shell, mirrored in its
viewport, or the spawning subagent's buffer.  Nil when no window shows
any of them."
  (let* ((parent (map-elt row :parent))
         (buffers (if (stringp parent)
                      (list (map-elt (agent-shell--native-subagent state parent) :buffer))
                    (list (map-elt state :buffer)
                          (when (buffer-live-p (map-elt state :buffer))
                            (agent-shell-viewport--buffer
                             :shell-buffer (map-elt state :buffer) :existing-only t)))))
         (windows (seq-mapcat (lambda (buffer)
                                (when (buffer-live-p buffer)
                                  (get-buffer-window-list buffer nil t)))
                              buffers)))
    (when windows
      (apply #'min (mapcar #'window-body-width windows)))))

(defun agent-shell--subagent-row-label (state row)
  "Return ROW's label in STATE.

Reads as the subagent's status, a \"Subagent\" kind tag, and name
followed by what it has done so far and, while it runs, what it did
last, e.g. `◔ Subagent Researcher Read 2 files · Grep bar'.  The
name opens the subagent's buffer; the rest of the label folds the row.
The kind tag is what tells this apart from an ordinary tool call's `◔ Read
foo.el' at a glance -- both otherwise share the same status icon.

The latest activity is cut to keep the row on one line in the narrowest
window showing it (see `agent-shell--subagent-row-width'), or 80
columns when none does, and left out when too little room is left.  It
changes on every tool call, and a row wrapping with it would change
height each time, reflowing everything below.  A window narrowed later
wraps the row until its next update."
  (let* ((base (string-join
                (seq-remove #'null
                            (list (agent-shell--make-status-kind-label
                                   :status (or (map-elt row :state) "running")
                                   :kind "subagent")
                                  (agent-shell--subagent-name-link state row)
                                  (when-let* ((summary (agent-shell--subagent-summary state row)))
                                    (propertize summary 'font-lock-face
                                                'agent-shell-secondary))))
                " "))
         (separator (propertize " · " 'font-lock-face 'agent-shell-secondary))
         ;; The fold indicator in front, and a column to spare, as a
         ;; terminal continues a line that fills its last one.
         (room (- (or (agent-shell--subagent-row-width state row) 80)
                  3 (string-width base) (string-width separator)))
         (activity (when (>= room 10)
                     (when-let* ((activity (agent-shell--subagent-latest-activity-label
                                            state (map-elt row :session-id))))
                       (truncate-string-to-width activity room nil nil "…")))))
    (if activity
        (concat base separator activity)
      base)))

(defun agent-shell--call-in-subagent-parent (state row function)
  "Call FUNCTION as the session in STATE that spawned ROW's subagent.

The row lives where its spawn notification rendered: in the shell for a
subagent the root spawned, or in the spawning subagent's own buffer for
a nested one (see `agent-shell--update-fragment').  Binding
`agent-shell--subagent-group' to that session sends every write FUNCTION
makes to the row's own buffer, whichever session triggered it."
  (let ((agent-shell--subagent-group
         (when (stringp (map-elt row :parent))
           (agent-shell--session-subagent-group state (map-elt row :parent)))))
    (funcall function)))

(defun agent-shell--render-subagent-row (state subagent-session-id)
  "Render SUBAGENT-SESSION-ID's row in STATE, task and all.

Every `subagent_update' renders through here, so a lifecycle report
updates the row already drawn rather than drawing a second one beside
it.  That is what the pinned namespace buys: these notifications arrive
on the parent's session, which may be several turns past the one the
row lives in.

The row stands for the Agent call that launched the subagent, so it
folds like one (see `agent-shell-tool-use-expand-by-default').  Its
label says who and how far along, and its body holds the task, the
prompt the subagent was sent and its replies.  The name in the label
opens the subagent's buffer."
  (when-let* ((row (agent-shell--subagent-row-at state subagent-session-id)))
    (agent-shell--call-in-subagent-parent
     state row
     (lambda ()
       (agent-shell--update-fragment
        :state state
        :namespace-id (map-elt row :namespace-id)
        :block-id (map-elt row :block-id)
        :label-left (agent-shell--subagent-row-label state row)
        :body (agent-shell--subagent-row-body
               (agent-shell--native-subagent state subagent-session-id))
        :expanded agent-shell-tool-use-expand-by-default)))
    (agent-shell-subagents--changed state)))

(defun agent-shell--subagent-row-body (subagent)
  "Return the body of SUBAGENT's row: its task, prompt, replies, error.

The prompt and replies are the `session_message's that replace the
Agent call (see `agent-shell--on-session-message').  The subagent list
shows only the task and error (see `agent-shell-subagents--body').

  (agent-shell--subagent-row-body
   \='((:task . \"Find prior art\") (:prompt . \"Look for papers\")
     (:replies (\"toolu_1:reply\" . \"Found two\"))))
  ;; => \"Find prior art\\n\\nPrompt\\n\\nLook for papers\\n\\nReply\\n\\nFound two\""
  (let ((section (lambda (heading text)
                   (concat (propertize heading 'font-lock-face
                                       'agent-shell-section-heading)
                           "\n\n" (string-trim text)))))
    (string-join
     (seq-remove
      (lambda (part) (or (null part) (string-empty-p part)))
      `(,(agent-shell-subagents--body (list (assq :task subagent)))
        ,(when-let* ((prompt (map-elt subagent :prompt)))
           (funcall section "Prompt" prompt))
        ,@(mapcar (lambda (reply) (funcall section "Reply" (cdr reply)))
                  (map-elt subagent :replies))
        ,(agent-shell-subagents--body (list (assq :error subagent)))))
     "\n\n")))

(defun agent-shell--refresh-subagent-row (state row)
  "Relabel ROW in STATE from the work its subagent has done so far.
Leaves the row's body alone, so a subagent's tool calls streaming in
cost a label rewrite each rather than a re-render of its task."
  (agent-shell--call-in-subagent-parent
   state row
   (lambda ()
     (agent-shell--update-fragment
      :state state
      :namespace-id (map-elt row :namespace-id)
      :block-id (map-elt row :block-id)
      :label-left (agent-shell--subagent-row-label state row))))
  (agent-shell-subagents--changed state))

(defun agent-shell--start-subagent-buffer (state subagent-session-id)
  "Make SUBAGENT-SESSION-ID's buffer in STATE and head it with its task, if any.

Made at spawn rather than when first shown, so nothing the subagent
streams before the user looks is lost.  The buffer stays out of sight
until opened from the subagent's row."
  (when-let* ((group (agent-shell--session-subagent-group state subagent-session-id)))
    (let ((agent-shell--subagent-group group))
      (if-let* ((task (map-elt (cdr group) :task)))
          (agent-shell--update-fragment
           :state state
           :block-id (format "%s-task" (agent-shell--subagent-block-id subagent-session-id))
           :label-left (propertize "Task" 'font-lock-face 'agent-shell-section-heading)
           :body task
           :expanded t)
        (agent-shell--subagent-target-buffer state)))))

(defun agent-shell--subagent-row-block-ids (state)
  "Return the block ids of every subagent row registered in STATE."
  (seq-keep (lambda (entry)
              (map-elt (agent-shell--subagent-row-at state (car entry)) :block-id))
            (map-elt state :native-subagents)))

(defun agent-shell--forget-turn-tool-calls (state)
  "Drop the tool calls STATE no longer needs now that its turn has ended.

Keep unfinished calls and their group siblings for out-of-turn updates.
A native subagent's calls are also kept, because a subagent outlives
the turn that spawned it -- drop
them and the completion arriving minutes later finds no title, no kind
and no group to rejoin, so it lands as an unlabelled row while the
original row stays pending forever.  They are released when the
subagent reports a terminal state (see `agent-shell--retire-subagent').
So is a call whose command still runs in the background (see
`agent-shell--tool-call-awaits-task-p'), whose card shows how it ends."
  (let* ((tool-calls (map-elt state :tool-calls))
         (unfinished (agent-shell--unfinished-tool-calls :tool-calls tool-calls)))
    (map-put! state :tool-calls
              (seq-filter (lambda (pair)
                            (or (memq pair unfinished)
                                (agent-shell--tool-call-outlives-turn-p state (car pair))))
                          tool-calls))))

(defun agent-shell--tool-call-outlives-turn-p (state tool-call-id)
  "Return non-nil if STATE keeps TOOL-CALL-ID past the end of its turn.
See `agent-shell--forget-turn-tool-calls' for which calls those are."
  (or (member (map-nested-elt state (list :tool-calls tool-call-id :group-id))
              (agent-shell--subagent-row-block-ids state))
      (agent-shell--tool-call-awaits-task-p state tool-call-id)))

(defun agent-shell--forget-failed-turn (state)
  "Drop what STATE's failed turn left waiting on an answer.

A `session/prompt' that fails, because the agent answered with an error
or its process died, ends the turn as surely as a response does, so
this drops what the end of a turn drops (see
`agent-shell--forget-turn-tool-calls' and
`agent-shell-elicitation--clear').  A turn that ends normally has
answered its permission requests, but a failed one can leave some
open: without this they read as pending, making the shell `blocked' on
every later turn.  Their dialogs go too, since their buttons answer a
request directly and nothing is waiting on it any more, and so does a
diff opened from one, whose accept and exit answer it as well.  A native
subagent's are kept with the rest of its tool calls, as they are when a
turn ends normally, and so is its form.  Any other pending form stays on
screen, settled as cancelled, as an interrupted one does.

Nothing is sent to the agent, which may no longer be running."
  ;; Before the tool calls go: a questionnaire's form is removed in
  ;; favour of its tool call, found among them.
  (agent-shell-elicitation--abandon-pending :state state)
  (map-do (lambda (tool-call-id tool-call)
            (when (and (map-elt tool-call :permission-request-id)
                       (not (map-elt tool-call :subagent-session-id))
                       (not (agent-shell--tool-call-outlives-turn-p
                             state tool-call-id)))
              (when-let* ((diff-buffer (map-elt tool-call :diff-buffer)))
                (agent-shell-diff-kill-buffer diff-buffer))
              (agent-shell--delete-permission-fragment state tool-call-id)
              (map-put! (map-elt state :tool-calls) tool-call-id
                        (map-delete tool-call :permission-request-id))))
          (map-elt state :tool-calls))
  (agent-shell--forget-turn-tool-calls state)
  (agent-shell-elicitation--clear :state state))

(defun agent-shell--retire-subagent (state subagent-session-id)
  "Release SUBAGENT-SESSION-ID's tool calls in STATE now that it is done.

Called once the subagent reports a terminal state, after which nothing
more arrives for them.  The summary they add up to is kept on the
subagent's registry entry first, so its row reads the same once they
are gone.  One whose permission is still open stays, to be answered."
  (when-let* ((row (agent-shell--subagent-row-at state subagent-session-id))
              (block-id (map-elt row :block-id)))
    (agent-shell--update-native-subagent
     state subagent-session-id
     (list (cons :summary (agent-shell--subagent-summary state row))
           (cons :tool-count (length (agent-shell--group-tool-calls
                                      :state state :group-id block-id)))
           (cons :activity nil)))
    (map-put! state :tool-calls
              (seq-remove (lambda (pair)
                            (and (equal (map-elt (cdr pair) :group-id) block-id)
                                 (not (map-elt (cdr pair) :permission-request-id))
                                 (not (agent-shell--tool-call-awaits-task-p
                                       state (car pair)))))
                          (map-elt state :tool-calls)))))

(defun agent-shell--watch-agent-process (state)
  "Have STATE's running subagents read as disconnected once its agent ends.
Called on every subagent update, but watches a process only once."
  (when-let* ((process (map-nested-elt state '(:client :process)))
              ((processp process))
              ((not (process-get process 'agent-shell-subagents-watched))))
    (process-put process 'agent-shell-subagents-watched t)
    (add-function :after (process-sentinel process)
                  (lambda (process _event)
                    (unless (process-live-p process)
                      (agent-shell--disconnect-subagents state))))))

(defun agent-shell--disconnect-subagents (state)
  "Mark STATE's running subagents disconnected, as the agent process ended.

Nothing reports how they ended any more, and nothing can stop them or
read an answer, so their open requests are withdrawn without one.  A
subagent that already ended keeps its outcome."
  (when (buffer-live-p (map-elt state :buffer))
    (with-current-buffer (map-elt state :buffer)
      (dolist (entry (copy-sequence (map-elt state :native-subagents)))
        (agent-shell--cancel-subagent-requests
         state (car entry) :keep-point t :unanswered t)
        (unless (map-elt (cdr entry) :ended-at)
          (agent-shell--on-subagent-update
           :state state
           :subagent-session-id (car entry)
           :update '((capabilities) (state (state . "unknown")))))))))

(defun agent-shell--subagent-name-link (state row)
  "Return ROW's name label in STATE as a link opening its buffer, or nil."
  (when-let* ((label (agent-shell--subagent-name-label row)))
    (agent-shell--make-button
     :text label
     :help "Open this subagent"
     :boxed nil
     :action (lambda ()
               (interactive)
               (agent-shell-subagents-display state (map-elt row :session-id))))))

(defun agent-shell--subagent-name-label (subagent)
  "Return a styled label for SUBAGENT's name, or nil.

The underlying text stays as the plain name so copying a fragment does not
include terminal-only brackets.  A display-time replacement adds brackets
on terminal frames, where the name face alone may not distinguish the label
from surrounding text."
  (when-let* ((name (map-elt subagent :name)))
    (let ((terminal-label
           (propertize (format "[%s]" name) 'face 'agent-shell-subagent-name)))
      (propertize name
                  'font-lock-face 'agent-shell-subagent-name
                  'agent-shell-subagent-label t
                  'display `(when (not window-system) . ,terminal-label)))))

(defun agent-shell--last-agent-message-id (state session-id)
  "Return the last agent `messageId' STATE rendered for SESSION-ID, or nil.

Kept per session rather than one slot for the shell: a native subagent's
messages render into this same shell, so a shared slot makes a message
interrupted by another session's message look like a new one, and
`agent-shell-ui-update-fragment' then opens a second block for it instead
of continuing the first."
  (alist-get session-id (map-elt state :last-agent-message-ids) nil nil #'equal))

(defun agent-shell--set-last-agent-message-id (state session-id message-id)
  "Record MESSAGE-ID as the last one rendered for SESSION-ID in STATE."
  (agent-shell--ensure-state-key state :last-agent-message-ids)
  (map-put! state :last-agent-message-ids
            (cons (cons session-id message-id)
                  (assoc-delete-all session-id
                                    (map-elt state :last-agent-message-ids)))))

(defun agent-shell--last-agent-message-block-id (state session-id)
  "Return the fallback message block ID for SESSION-ID in STATE, or nil.

ACP agents may omit `messageId'.  This per-session ID keeps a streamed
message attached to its original fragment when another session advances the
shared `:chunked-group-count'."
  (alist-get session-id (map-elt state :last-agent-message-block-ids)
             nil nil #'equal))

(defun agent-shell--set-last-agent-message-block-id (state session-id block-id)
  "Record fallback message BLOCK-ID for SESSION-ID in STATE."
  (agent-shell--ensure-state-key state :last-agent-message-block-ids)
  (map-put! state :last-agent-message-block-ids
            (cons (cons session-id block-id)
                  (assoc-delete-all session-id
                                    (map-elt state :last-agent-message-block-ids)))))

(defun agent-shell--save-async-task (state async-task-id name task-type description
                                          can-stop show-in-transcript)
  "Record ASYNC-TASK-ID's NAME, TASK-TYPE, DESCRIPTION, and CAN-STOP in
STATE's registry, with an initial `:state' of \"running\".
Only `async_task_spawned' calls this; later `async_task_progress' and
`async_task_state_update' notifications carry no name/type/canStop of
their own and look this up by ASYNC-TASK-ID instead.

SHOW-IN-TRANSCRIPT records whether this task draws its own transcript
card, so those later notifications can keep a hidden task hidden while
still tracking its state.  Every task is registered regardless: the flag
is about display, and `agent-shell-stop-async-task' can only offer what
the registry holds."
  (agent-shell--ensure-state-key state :async-tasks)
  (map-put! state :async-tasks
            (cons (cons async-task-id (list :name name :task-type task-type
                                            :description description
                                            :can-stop can-stop
                                            :show-in-transcript show-in-transcript
                                            :state "running"))
                  (map-elt state :async-tasks))))

(defun agent-shell--async-task (state async-task-id)
  "Return the plist recorded for ASYNC-TASK-ID, or nil."
  (map-elt (map-elt state :async-tasks) async-task-id))

(defun agent-shell--set-async-task-state (state async-task-id task-state)
  "Update ASYNC-TASK-ID's recorded `:state' to TASK-STATE in STATE's registry.
No-op if ASYNC-TASK-ID was never registered by `agent-shell--save-async-task'."
  (when-let* ((entry (assoc async-task-id (map-elt state :async-tasks))))
    (setcdr entry (plist-put (cdr entry) :state task-state))))

(defun agent-shell--update-async-task (state async-task-id fields)
  "Merge plist FIELDS into ASYNC-TASK-ID's entry in STATE's registry.
A nil value leaves the stored value alone.  No-op if ASYNC-TASK-ID was
never registered by `agent-shell--save-async-task'."
  (when-let* ((entry (assoc async-task-id (map-elt state :async-tasks))))
    (cl-loop for (key value) on fields by #'cddr
             when value
             do (setcdr entry (plist-put (cdr entry) key value)))))

(defun agent-shell--note-async-task-links (state async-task-id update)
  "Record what UPDATE ties ASYNC-TASK-ID to in STATE, and redraw its tool call.

UPDATE is claude-agent-acp's `async_task_spawned', `async_task_progress'
or `async_task_state_update'.  Any of them may carry `outputFilePath',
the task's log on the agent's host, and `toolCallId', the tool call that
started the task; either can first arrive in a later update than the
spawn (acp-subagents.ts).  A backgrounded Bash call's card shows its
task's state (see `agent-shell--backgrounded-tool-call-status'), so it
is drawn again here."
  (agent-shell--update-async-task
   state async-task-id
   (list :output-file-path (map-elt update 'outputFilePath)
         :tool-call-id (map-elt update 'toolCallId)))
  (when-let* ((tool-call-id (map-elt (agent-shell--async-task state async-task-id)
                                     :tool-call-id))
              ((map-nested-elt state `(:tool-calls ,tool-call-id :backgrounded))))
    (agent-shell--render-tool-call-fragment :state state :tool-call-id tool-call-id)))

(defun agent-shell--async-task-of-tool-call (state tool-call-id)
  "Return STATE's async task started by TOOL-CALL-ID, as (ID . PLIST), or nil."
  (seq-find (lambda (entry) (equal (map-elt (cdr entry) :tool-call-id) tool-call-id))
            (map-elt state :async-tasks)))

(defun agent-shell--backgrounded-tool-call-status (state tool-call-id)
  "Return the status STATE shows for TOOL-CALL-ID if it went to the background.

claude-agent-acp marks the Bash call of a command that went to the
background (`backgroundedBashToolCall'), on the update reporting the
call `completed': the call returned, the command did not.  The card
shows the command's own state instead, which is that of the async task
whose `toolCallId' names the call, or \"running\" until that task is
known.  Nil for a call that did not go to the background."
  (when (map-nested-elt state `(:tool-calls ,tool-call-id :backgrounded))
    (or (map-elt (cdr (agent-shell--async-task-of-tool-call state tool-call-id)) :state)
        "running")))

(defun agent-shell--backgrounded-tool-call-labels (state tool-call-id labels)
  "Return LABELS for TOOL-CALL-ID's card in STATE, if it went to the background.

LABELS is what `agent-shell-make-tool-call-label' returns.  For a call
whose command went on in the background, the status shows the
command's state (see `agent-shell--backgrounded-tool-call-status')
rather than the call's own `completed', and the title says where it
runs.  Any other call's LABELS come back as they are."
  (if-let* ((status (agent-shell--backgrounded-tool-call-status state tool-call-id)))
      `((:status . ,(agent-shell--make-status-kind-label
                     :status status
                     :kind (map-nested-elt state `(:tool-calls ,tool-call-id :kind))))
        (:title . ,(string-join
                    (delq nil (list (map-elt labels :title)
                                    (propertize "in background"
                                                'font-lock-face 'agent-shell-secondary)))
                    " ")))
    labels))

(defun agent-shell--tool-call-awaits-task-p (state tool-call-id)
  "Return non-nil if TOOL-CALL-ID's card in STATE still waits on its task.
Such a call outlives its turn, and its subagent, until the command it
sent to the background ends, so that end can still be drawn on it."
  (not (member (agent-shell--backgrounded-tool-call-status state tool-call-id)
               '(nil "completed" "failed" "stopped"))))

(defun agent-shell--stoppable-async-tasks (state)
  "Return STATE's async tasks that are still running and stoppable.
Each element is (ASYNC-TASK-ID . PLIST), newest first."
  (seq-filter (lambda (entry)
                (let ((task (cdr entry)))
                  (and (map-elt task :can-stop)
                       (not (member (map-elt task :state)
                                    '("completed" "failed" "stopped"))))))
              (map-elt state :async-tasks)))

(defun agent-shell--async-task-candidate-label (entry)
  "Return a `completing-read' candidate label for async task ENTRY.
ENTRY is (ASYNC-TASK-ID . PLIST), as returned by
`agent-shell--stoppable-async-tasks'."
  (format "%s (%s)"
         (or (map-elt (cdr entry) :name) (map-elt (cdr entry) :task-type) (car entry))
         (car entry)))

(cl-defun agent-shell--async-task-stop-request (&key session-id async-task-id)
  "Return a `_session/async_task/stop' request for SESSION-ID's ASYNC-TASK-ID.
This is claude-agent-acp's extension for stopping a background async
task from the client -- there is no canonical ACP method for it."
  (unless session-id
    (error ":session-id is required"))
  (unless async-task-id
    (error ":async-task-id is required"))
  `((:method . "_session/async_task/stop")
    (:params . ((sessionId . ,session-id)
                (asyncTaskId . ,async-task-id)))))

(defun agent-shell-stop-async-task ()
  "Stop a running, stoppable background async task in this session.
With more than one candidate, prompt among the currently running,
stoppable tasks; the agent's own `async_task_state_update' notification
updates the fragment once the task actually stops.

Works from both shell and viewport buffers."
  (declare (modes agent-shell-mode
                  agent-shell-viewport-view-mode
                  agent-shell-viewport-edit-mode))
  (interactive)
  (let* ((state (with-current-buffer
                    (or (agent-shell--current-shell)
                        (user-error "Not in a shell or viewport buffer"))
                  (agent-shell--state)))
         (candidates (agent-shell--stoppable-async-tasks state)))
    (unless candidates
      (user-error "No stoppable background tasks in this session"))
    (let* ((chosen (if (= (length candidates) 1)
                       (car candidates)
                     ;; Chosen by label through an alist, as every other
                     ;; keyed pick in the package does (see
                     ;; `agent-shell-prompt-queue-edit'), rather than
                     ;; rebuilding every label to search for the one picked.
                     (let ((choices (mapcar
                                     (lambda (entry)
                                       (cons (agent-shell--async-task-candidate-label entry)
                                             entry))
                                     candidates)))
                       (cdr (assoc (completing-read "Stop background task: "
                                                    choices nil t)
                                   choices)))))
           (async-task-id (car chosen)))
      (agent-shell--send-async-task-stop state async-task-id))))

(cl-defun agent-shell--cancel-subagent-requests (state subagent-session-id
                                                       &key tool-call-id keep-point unanswered)
  "Cancel what SUBAGENT-SESSION-ID still waits on the user for in STATE.

That is its permission requests and forms, or only TOOL-CALL-ID's when
given.
KEEP-POINT and UNANSWERED are as for `agent-shell--send-permission-response'."
  (map-do (lambda (id tool-call)
            (when (and (equal (map-elt tool-call :subagent-session-id) subagent-session-id)
                       (map-elt tool-call :permission-request-id)
                       (or (not tool-call-id) (equal id tool-call-id)))
              (agent-shell--send-permission-response
               :client (map-elt state :client)
               :request-id (map-elt tool-call :permission-request-id)
               :cancelled t
               :state state
               :tool-call-id id
               :keep-point keep-point
               :unanswered unanswered)))
          (map-elt state :tool-calls))
  (let ((agent-shell-elicitation--stay keep-point))
    (agent-shell-elicitation--cancel-subagent-pending
     :state state
     :subagent-session-id subagent-session-id
     :tool-call-id tool-call-id
     :unanswered unanswered)))

(defun agent-shell--send-subagent-cancel (state subagent-session-id)
  "Ask the agent to stop STATE's subagent SUBAGENT-SESSION-ID, and only it.

claude-agent-acp announces a subagent clients may stop with
`capabilities.cancel', and stops just that child on a `session/cancel'
naming its session (`cancelChildSession'); the parent's turn runs on.
It also keeps interrupting the shell from stopping background
subagents (`perTaskStopAffordance'), so this is the way to stop one.
The child's own `subagent_update' retires its row once it stopped.

The child's open permission requests are answered cancelled first, as
`agent-shell-interrupt' does for the root's: the agent drops them as it
stops the child, but has no way to tell the client so."
  (agent-shell--cancel-subagent-requests state subagent-session-id)
  (acp-send-notification
   :client (map-elt state :client)
   :notification (acp-make-session-cancel-notification
                  :session-id subagent-session-id
                  :reason "User cancelled")))

(defun agent-shell--send-async-task-stop (state async-task-id)
  "Ask the agent to stop STATE's background task ASYNC-TASK-ID.
The agent's own `async_task_state_update' updates the task once it
actually stops."
  (agent-shell--send-request
   :state state
   :client (map-elt state :client)
   :request (agent-shell--async-task-stop-request
             :session-id (map-nested-elt state '(:session :id))
             :async-task-id async-task-id)
   :buffer (map-elt state :buffer)
   :on-success (lambda (acp-response)
                 (unless (eq (map-elt acp-response 'stopped) t)
                   (message "Background task %s could not be stopped (already finished?)"
                            async-task-id)))
   :on-failure (lambda (acp-error _raw-message)
                 (message "Failed to stop background task: %s" acp-error))))

(cl-defun agent-shell--make-session-archive-request (&key session-id)
  "Return a `_session/archive' request for SESSION-ID.
This is claude-agent-acp's AIR sessionIndex extension."
  (unless session-id
    (error ":session-id is required"))
  `((:method . "_session/archive")
    (:params . ((sessionId . ,session-id)))))

(cl-defun agent-shell--make-session-unarchive-request (&key session-id)
  "Return a `_session/unarchive' request for SESSION-ID.
This is claude-agent-acp's AIR sessionIndex extension."
  (unless session-id
    (error ":session-id is required"))
  `((:method . "_session/unarchive")
    (:params . ((sessionId . ,session-id)))))

(defun agent-shell--session-index-state ()
  "Return the current shell's state for a sessionIndex command.
Works from the shell and its viewport buffers.  Signal a `user-error'
outside them, when the agent did not advertise sessionIndex, or when
there is no session yet."
  (let ((state (buffer-local-value
                'agent-shell--state
                (or (agent-shell--current-shell)
                    (user-error "Not in a shell or viewport buffer")))))
    (unless (map-elt state :supports-session-index)
      (user-error "Agent does not support archiving sessions"))
    (unless (map-nested-elt state '(:session :id))
      (user-error "No active session"))
    state))

(defun agent-shell--acp-error-text (acp-error)
  "Return ACP-ERROR's message, with its code when it has one."
  (let ((text (or (map-elt acp-error 'message) (format "%s" acp-error)))
        (code (map-elt acp-error 'code)))
    (if code (format "%s (%s)" text code) text)))

(defun agent-shell--session-archived-p (&optional state)
  "Return non-nil if STATE's session is archived, and therefore closed.
STATE defaults to the current shell's."
  (map-elt (or state (agent-shell--state)) :session-archived))

(defun agent-shell--set-session-archived (state archived)
  "Record in STATE whether its session is ARCHIVED.
Writes `:session-archived' in place, adding it to STATE when missing,
so every holder of STATE sees the change."
  (if-let* ((cell (assq :session-archived state)))
      (setcdr cell archived)
    (nconc state (list (cons :session-archived archived)))))

(defun agent-shell--ensure-session-not-archived ()
  "Signal a `user-error' if the current shell's session is archived."
  (when (agent-shell--session-archived-p)
    (user-error "Session archived and closed; M-x agent-shell-unarchive-session, then reload")))

(defun agent-shell-archive-session ()
  "Archive the current shell's session, which stops and closes it.

Needs an agent with claude-agent-acp's sessionIndex extension.  The
agent cancels any running turn and closes the session, so the shell
can't prompt it again until `agent-shell-unarchive-session' and
`agent-shell-reload'.

The closed state is the shell state's `:session-archived', t while
archived.  This command sets it on success, as does the agent's
`session_info_update'.  Archiving from another client does not close
this shell: each shell runs its own agent, which reports archiving only
to the connection that has the session loaded."
  (declare (modes agent-shell-mode
                  agent-shell-viewport-view-mode
                  agent-shell-viewport-edit-mode))
  (interactive)
  (let* ((state (agent-shell--session-index-state))
         (session-id (map-nested-elt state '(:session :id))))
    (when (yes-or-no-p "Archive this session, stopping it and ending any running turn? ")
      (agent-shell--send-request
       :state state
       :client (map-elt state :client)
       :request (agent-shell--make-session-archive-request
                 :session-id session-id)
       :buffer (map-elt state :buffer)
       :on-success (lambda (_acp-response)
                     (agent-shell--set-session-archived state t)
                     (message "Session archived and closed"))
       :on-failure (lambda (acp-error _raw-message)
                     (message "Failed to archive session: %s"
                              (agent-shell--acp-error-text acp-error)))))))

(defun agent-shell-unarchive-session ()
  "Unarchive the current shell's session.

Needs an agent with claude-agent-acp's sessionIndex extension.  This
clears the shell state's `:session-archived', but the agent doesn't
load the session again, so it offers `agent-shell-reload' to resume it."
  (declare (modes agent-shell-mode
                  agent-shell-viewport-view-mode
                  agent-shell-viewport-edit-mode))
  (interactive)
  (let* ((state (agent-shell--session-index-state))
         (session-id (map-nested-elt state '(:session :id))))
    (agent-shell--send-request
     :state state
     :client (map-elt state :client)
     :request (agent-shell--make-session-unarchive-request
               :session-id session-id)
     :buffer (map-elt state :buffer)
     :on-success (lambda (_acp-response)
                   (agent-shell--set-session-archived state nil)
                   (with-current-buffer (map-elt state :buffer)
                     (if (y-or-n-p "Session unarchived but not loaded.  Reload it now? ")
                         (agent-shell-reload)
                       (message "Session unarchived; M-x agent-shell-reload to resume it"))))
     :on-failure (lambda (acp-error _raw-message)
                   (message "Failed to unarchive session: %s"
                            (agent-shell--acp-error-text acp-error))))))

(defcustom agent-shell-session-deleted-functions nil
  "Abnormal hook run after an agent has deleted a session.
Each function is called with the deleted session's id, once its
transcripts here are gone too, and before a shell that held it is
killed.  Runs for every delete `agent-shell' makes, whether from
`agent-shell-delete-session' or the session picker.  A function that
signals is reported and the rest still run.

For packages keeping records of sessions of their own, so they can
forget a deleted one."
  :type 'hook
  :group 'agent-shell)

(defun agent-shell--delete-session-prompt (title session-id)
  "Return the prompt confirming the deletion of SESSION-ID titled TITLE."
  (format "Delete session \"%s\" and its transcripts?  This cannot be undone. "
          (or (agent-shell--transcript-title-line title) session-id)))

(cl-defun agent-shell--delete-session (&key state session-id on-deleted on-failed)
  "Delete SESSION-ID through STATE's agent, then its transcripts here.

Sends ACP's `session/delete'.  Only once the agent has deleted the
session are the transcripts of it deleted, found where STATE's shell
keeps transcripts (see `agent-shell--transcript-search-directories' and
`agent-shell--session-transcript-files'), then
`agent-shell-session-deleted-functions' are run, and then ON-DELETED is
called with no arguments.  On failure, nothing is deleted
and ON-FAILED is called with the agent's error text."
  (let ((directories (agent-shell--transcript-search-directories
                      (map-elt state :buffer))))
    (agent-shell--send-request
     :state state
     :client (map-elt state :client)
     :request (acp-make-session-delete-request :session-id session-id)
     :buffer (map-elt state :buffer)
     :on-success
     (lambda (_acp-response)
       (condition-case err
           (let ((files (agent-shell--session-transcript-files directories session-id)))
             (agent-shell--delete-transcripts files directories)
             (message "Session deleted, with %d transcript%s"
                      (length files) (if (length= files 1) "" "s")))
         (error
          (message "Session deleted, but not all its transcripts: %s"
                   (error-message-string err))))
       (run-hook-wrapped 'agent-shell-session-deleted-functions
                         (lambda (function)
                           (condition-case err
                               (funcall function session-id)
                             (error
                              (message "agent-shell-session-deleted-functions: %S" err)))
                           nil))
       (when on-deleted
         (funcall on-deleted)))
     :on-failure
     (lambda (acp-error _raw-message)
       (let ((text (agent-shell--acp-error-text acp-error)))
         (message "Failed to delete session: %s" text)
         (when on-failed
           (funcall on-failed text)))))))

(defun agent-shell-delete-session ()
  "Delete the current shell's session for good, then kill the shell.

Needs an agent that advertises ACP's session delete capability.  After
the agent deletes the session, its transcripts in this shell's
transcript directory go too: every transcript whose header names the
session, with its subagents' transcripts.  When the agent fails, nothing
is deleted.

To delete a session that isn't open, choose \"Delete a session\" when
starting a shell (see `agent-shell-session-strategy').

Works from both shell and viewport buffers."
  (declare (modes agent-shell-mode
                  agent-shell-viewport-view-mode
                  agent-shell-viewport-edit-mode))
  (interactive)
  (with-current-buffer (or (agent-shell--current-shell)
                           (user-error "Not in a shell or viewport buffer"))
    (unless (map-elt (agent-shell--state) :supports-session-delete)
      (user-error "Agent does not support deleting sessions"))
    (let* ((state (agent-shell--state))
           (buffer (current-buffer))
           (session-id (or (map-nested-elt state '(:session :id))
                           (user-error "No active session"))))
      (when (yes-or-no-p (agent-shell--delete-session-prompt
                          (map-nested-elt state '(:session :title))
                          session-id))
        (agent-shell--delete-session
         :state state
         :session-id session-id
         :on-deleted (lambda ()
                       (when (buffer-live-p buffer)
                         (with-current-buffer buffer
                           ;; Nothing may write a transcript back now.
                           (setq-local agent-shell--transcript-file nil)
                           ;; Queued prompts have no session to go to, so
                           ;; don't ask about them.
                           (let ((kill-buffer-query-functions nil))
                             (kill-buffer buffer))))))))))

(cl-defun agent-shell--delete-session-from-picker (&key acp-sessions on-done)
  "Ask which of ACP-SESSIONS to delete and delete it, then call ON-DONE.

For the session picker, in the bootstrapping shell, whose agent deletes
the session (see `agent-shell--delete-session').  Refuses a session
another shell has open, since that shell's agent would keep writing it.
ON-DONE is called with no arguments whether or not a session was
deleted, so the picker can list sessions again."
  (let* ((acp-session (agent-shell--read-session "Delete session: " acp-sessions))
         (session-id (map-elt acp-session 'sessionId))
         (open-in (seq-find (lambda (buffer)
                              (equal (map-nested-elt
                                      (buffer-local-value 'agent-shell--state buffer)
                                      '(:session :id))
                                     session-id))
                            (agent-shell-buffers)))
         (notify (lambda (text)
                   (agent-shell--update-bootstrapping-fragment
                    :state (agent-shell--state)
                    :block-id "delete_session"
                    :body (agent-shell--make-boxed-message :text text)))))
    (cond
     (open-in
      (funcall notify (format "Session is open in %s; delete it from there"
                              (buffer-name open-in)))
      (funcall on-done))
     ((not (yes-or-no-p (agent-shell--delete-session-prompt
                         (map-elt acp-session 'title) session-id)))
      (funcall on-done))
     (t
      (agent-shell--delete-session
       :state (agent-shell--state)
       :session-id session-id
       :on-deleted on-done
       :on-failed (lambda (text)
                    (funcall notify (format "Failed to delete session: %s" text))
                    (funcall on-done)))))))

(defun agent-shell--format-async-task-body (description summary last-tool-name usage)
  "Format an async task fragment body from DESCRIPTION, SUMMARY,
LAST-TOOL-NAME, and USAGE (an alist with `totalTokens', `toolUses',
and `durationMs')."
  (string-join
   (delq nil
         (list
          (or summary description)
          (when last-tool-name (format "Last tool: %s" last-tool-name))
          (when usage
            (format "%s tokens · %s tool uses"
                    (agent-shell--format-number-compact
                     (or (map-elt usage 'totalTokens) 0))
                    (or (map-elt usage 'toolUses) 0)))))
   "\n"))

(cl-defun agent-shell--make-button (&key text help action keymap properties (boxed t))
  "Make button with TEXT, HELP text, KEYMAP, ACTION, and PROPERTIES.
PROPERTIES is an optional plist of additional text properties to apply.

BOXED draws TEXT as a button and defaults to t.  Pass nil for text
that acts but shouldn't look like a button, such as an inline file
link: TEXT is then used verbatim, with no padding, brackets or box.
Verbatim matters where the text is also content, as in the prompt,
whose buffer text is what gets sent to the agent."
  ;; TODO: Bind a shared keymap to a named command reading text
  ;; properties, rather than a per-call keymap over ACTION.  Anonymous
  ;; closures can't be rebound, which is what issue #759 is about.  See
  ;; `agent-shell-ui-fragment-map' for the shape to follow.
  (let ((button (apply
                 #'agent-shell--add-text-properties
                 (cond ((not boxed) text)
                       ;; Use [ ] brackets in TUI which cannot render the box border.
                       ((display-graphic-p) (format " %s " text))
                       (t (format "[ %s ]" text)))
                 (append
                  ;; Skipped rather than set to nil when unboxed: a nil
                  ;; face would merge into the caller's own face as an
                  ;; invalid spec.
                  (when boxed
                    (list 'font-lock-face '(:box t)
                          'face '(:box t)))
                  (list 'help-echo help
                        'pointer 'hand
                        'keymap (let ((map (make-sparse-keymap)))
                                  (define-key map [mouse-1] action)
                                  (define-key map (kbd "RET") action)
                                  (define-key map [remap self-insert-command] 'ignore)
                                  (when keymap
                                    (set-keymap-parent map keymap))
                                  map)
                        'rear-nonsticky t)
                  (agent-shell--make-button-properties action)))))
    (if properties
        (apply #'agent-shell--add-text-properties button properties)
      button)))

(cl-defun agent-shell--make-file-link (&key label file line-start line-end (face 'agent-shell-link) hint)
  "Return LABEL as text opening FILE when invoked.

LINE-START and LINE-END, when given, select those lines as the region
on open, reusing a window already showing FILE.  Without them the file
is simply visited.

FACE defaults to `agent-shell-link'.  Pass nil to leave LABEL's own
face alone, as an image preview does.

HINT is echoed when the cursor enters LABEL, for example \"open file\".

These links go into the prompt, whose buffer text is sent to the agent,
so LABEL is used verbatim (see the BOXED argument of
`agent-shell--make-button')."
  (agent-shell--make-button
   :text label
   :boxed nil
   :action (lambda ()
             (interactive)
             (agent-shell-markdown-visit-file :file file
                                              :line-start line-start
                                              :line-end line-end))
   :properties (append
                (when face
                  (list 'font-lock-face face 'face face))
                (when hint
                  (list 'cursor-sensor-functions
                        (list (lambda (_window _old-pos action)
                                (when (eq action 'entered)
                                  (agent-shell--echo "Press RET to %s" hint)))))))))

(defun agent-shell--buffer-name-prefix (agent-name)
  "Return the prefix a buffer name for AGENT-NAME places before the project.
Returns nil when `agent-shell-buffer-name-format' is `fixed' or a
custom function, whose output cannot be decomposed into a prefix and a
project name.  For `agent-shell-buffer-name-with-title', the prefix is
that of the shell's base name.

For example, with the default format:

  (agent-shell--buffer-name-prefix \"Claude\") => \"Claude @ \""
  (pcase agent-shell-buffer-name-format
    ('kebab-case
     (format "%s-agent @ "
             (downcase (replace-regexp-in-string " " "-" agent-name))))
    ('default
     (format "%s Agent @ " agent-name))
    ('agent-shell-buffer-name-with-title
     (format "%s @ " agent-name))))

(defun agent-shell--format-buffer-name (agent-name project-name &optional shell-buffer)
  "Return the buffer name for AGENT-NAME's shell in PROJECT-NAME.

A custom `agent-shell-buffer-name-format' function runs with
SHELL-BUFFER current, so it can read the shell's title and status.
Without SHELL-BUFFER (the shell doesn't exist yet), it runs in a
temporary buffer, so it can't read another shell's.

For example, with the `default' format:

  (agent-shell--format-buffer-name \"Claude\" \"agent-shell\")
    => \"Claude Agent @ agent-shell\""
  (cond
   ;; A new shell has no name to keep yet.
   ((eq agent-shell-buffer-name-format 'fixed)
    (let ((agent-shell-buffer-name-format 'default))
      (agent-shell--format-buffer-name agent-name project-name)))
   ((not (functionp agent-shell-buffer-name-format))
    (concat (agent-shell--buffer-name-prefix agent-name) project-name))
   (shell-buffer
    (with-current-buffer shell-buffer
      (funcall agent-shell-buffer-name-format agent-name project-name)))
   (t
    (with-temp-buffer
      (funcall agent-shell-buffer-name-format agent-name project-name)))))

(cl-defun agent-shell--apply (&key function alist)
  "Apply keyword ALIST to FUNCTION.

ALIST should be a list of keyword-value pairs like (:foo 1 :bar 2).
FUNCTION should be a function accepting keyword arguments (&key ...)."
  (unless function
    (error "Missing required argument: :function"))
  (unless alist
    (error "Missing required argument: :alist"))
  (apply function
         (mapcan (lambda (pair)
                   (list (car pair) (cdr pair)))
                 alist)))

(defun agent-shell-welcome-message (_config)
  "Return welcome text shared by all agents.

Shows how to get help, the latest news and how to support the
project.  Agents' `:welcome-function' typically place it below their
own banner, passing along their shell-maker config."
  (concat
   "       WELCOME\n\n"
   "       Type " (propertize "help" 'font-lock-face 'italic) " and press "
   (mapconcat (lambda (keys)
                (propertize (key-description keys)
                            'font-lock-face 'font-lock-string-face))
              (where-is-internal #'agent-shell-submit agent-shell-mode-map)
              " or ")
   " for details.\n\n"
   "       NEWS\n\n"
   ;; Align bullets with the welcome text.
   (let ((agent-shell-markdown-list-line-prefix (make-string 7 ?\s)))
     (agent-shell-markdown-convert
      "- `2026-12-19` [agent-shell 1.0](https://xenodium.com/agent-shell-1-0){tracking-label=\"(new)\"}
- `2026-11-19` [agent-shell 0.98 updates](https://xenodium.com/agent-shell-0-98-updates){tracking-label=\"(new)\"}
- `2026-10-13` [agent-shell 0.87 updates](https://xenodium.com/agent-shell-0-87-updates){tracking-label=\"(new)\"}"
      :tracking-file (agent-shell--global-file "markdown-links.eld")))
   "\n\n"
   "       FUNDING\n\n"
   "       Tokens keep your agents running. Sponsors keep agent-shell running.\n\n"
   "       Consider ✨"
   (shell-maker-make-button-text "sponsoring"
                                 (lambda ()
                                   (browse-url "https://github.com/sponsors/xenodium")
                                   (message "Thank you!")))
   "✨ (or ask your employer to).\n\n"))

(cl-defun agent-shell--start (&key config no-focus new-session session-strategy session-id
                                   fork-session-id fork-message-id fork-cursor-id
                                   outgoing-request-decorator cwd buffer-name fixed-buffer-name
                                   last-activity-time (launch-cookie nil launch-cookie-p))
  "Programmatically start shell with CONFIG.

See `agent-shell-make-agent-config' for config format.

CWD is the shell's working directory, defaulting to `agent-shell-cwd'.
Callers that have already computed it should pass it, since
`agent-shell-cwd-function' may be expensive or interactive.  Signal an
error if it is not an existing directory.

BUFFER-NAME names the shell's buffer, defaulting to CONFIG's
`:buffer-name' and the project's name, for example
\"Claude Code @ proj\".  If taken, by a buffer or as another
shell's base name (see `agent-shell--unique-base-buffer-name'), it's
made unique, for example \"Claude Code @ proj<2>\".
With FIXED-BUFFER-NAME, BUFFER-NAME is never generated again (see
`agent-shell-buffer-name-format').

Set NO-FOCUS to start in background.
Set NEW-SESSION to start a separate new session.
SESSION-STRATEGY overrides `agent-shell-session-strategy' buffer-locally.
SESSION-ID resumes an existing session by its id string.
FORK-SESSION-ID forks an existing session by its id string.
FORK-MESSAGE-ID, only meaningful alongside FORK-SESSION-ID, forks up to
that message instead of the session's latest turn; ignored by agents
that don't advertise claude-agent-acp's AIR fork-point extension (see
`agent-shell--initiate-session-fork-by-id').
FORK-CURSOR-ID, also only alongside FORK-SESSION-ID, forks the history
before that session cursor instead.
LAST-ACTIVITY-TIME is when a restored session was last active (see
`agent-shell-last-activity-time').
OUTGOING-REQUEST-DECORATOR is passed through to `acp-make-client'.
LAUNCH-COOKIE, when given (even nil), is used as the shell's launch
cookie instead of calling CONFIG's `:launch-cookie-maker', so a
restarted shell keeps its own."
  (unless (version<= agent-shell--shell-maker-minimum-version shell-maker-version)
    (error "Please update shell-maker to version %s or newer"
           agent-shell--shell-maker-minimum-version))
  (unless (version<= agent-shell--acp-minimum-version acp-package-version)
    (error "Please update acp.el to version %s or newer"
           agent-shell--acp-minimum-version))
  (when (boundp 'agent-shell--transcript-file-path-function)
    (user-error "'agent-shell--transcript-file-path-function is retired.

Please use 'agent-shell-transcript-file-path-function and unbind old
variable (see makunbound)"))
  (when agent-shell-session-restore-strategy
    (user-error "Please migrate agent-shell-session-restore-strategy to agent-shell-session-restore-verbosity"))
  ;; TODO: Remove after 2026-11-29.
  ;; Retired default was ["|" "/" "-" "\\"], so only a customized value
  ;; needs migrating.
  (when (and (boundp 'agent-shell-chat-busy-frames)
             (not (equal (symbol-value 'agent-shell-chat-busy-frames)
                         ["|" "/" "-" "\\"])))
    (user-error "'agent-shell-chat-busy-frames is retired.

Please use 'agent-shell-prompt-busy-frames and unbind old
variable (see makunbound)"))
  (agent-shell--validate-session-strategy
   (or session-strategy agent-shell-session-strategy))
  ;; Before this shell's session is saved over them.  Restored shells
  ;; are left in the background, this shell being the one asked for.
  (save-current-buffer
    (save-window-excursion
      (agent-shell--offer-saved-sessions)))
  (agent-shell--migrate-history)
  (let* ((shell-maker-config (agent-shell--make-shell-maker-config
                              :prompt (map-elt config :shell-prompt)
                              :prompt-regexp (map-elt config :shell-prompt-regexp)))
         (agent-shell--shell-maker-config shell-maker-config)
         ;; Captured in the launching buffer, before `default-directory'
         ;; is rebound below and the shell buffer is created.
         (launch-cookie (cond (launch-cookie-p
                                launch-cookie)
                               ((not (map-elt config :launch-cookie-maker))
                                nil)
                               ;; Launched from a shell (or its viewport) of
                               ;; the same agent, whose buffer the maker can't
                               ;; read its cookie from.  A project chosen with
                               ;; `project-switch-project' outranks that shell.
                               ((when-let* (((not project-current-directory-override))
                                            (identifier (map-elt config :identifier))
                                            (shell-buffer (agent-shell--current-shell)))
                                  (eq identifier
                                      (map-elt (agent-shell-get-config shell-buffer)
                                               :identifier)))
                                (agent-shell-launch-cookie))
                               (t
                                (funcall (map-elt config :launch-cookie-maker)))))
         (default-directory (let ((cwd (or cwd
                                          ;; A project chosen with
                                          ;; `project-switch-project' outranks
                                          ;; the shell it was chosen from.
                                          (if project-current-directory-override
                                              (agent-shell--new-shell-cwd)
                                            (agent-shell-cwd)))))
                              ;; `shell-maker-start-v2' would otherwise quietly
                              ;; fall back to "~/" and use that value forever.
                              (unless (file-directory-p cwd)
                                (error "Not an existing directory: %s" cwd))
                              cwd))
         (shell-buffer
          ;; Suppress mode hook during shell-maker-start since
          ;; agent-shell state isn't ready yet.
          ;;
          ;; Fire it below once state is fully initialised.
          (let ((agent-shell-mode-hook nil))
            (shell-maker-start-v2
             :config agent-shell--shell-maker-config
             :no-focus t  ;; Always use no-focus, handle display below
             :welcome-function nil ;; Defer showing welcome text
             :new-session new-session
             :buffer-name (agent-shell--unique-base-buffer-name
                           (or buffer-name
                               (agent-shell--format-buffer-name (map-elt config :buffer-name) (agent-shell--project-name))))
             :mode-line-name (map-elt config :mode-line-name)
             ;; Skip shell-maker's per-start command aliasing so it does not
             ;; alias `agent-shell-submit' internally.  We alias
             ;; agent-shell.el defines its own `agent-shell-submit'.
             :alias-commands nil))))
    ;; While sending the first prompt request would already validate
    ;; finding the ACP agent executable, users have to wait until they
    ;; type a prompt and send it, only to find out that they are missing
    ;; the agent executable. This leaves them with an unsuable shell.
    ;; Better to check on shell creation and bail early (leaving no
    ;; shell behind).
    (with-current-buffer shell-buffer
      ;; Apply dir-local variables in agent-shell buffer
      (hack-dir-local-variables-non-file-buffer)
      ;; Set minimal buffer-local state initialization so `agent-shell-get-config' is available.
      (setq-local agent-shell--state (agent-shell--make-state :agent-config config
                                                              :launch-cookie launch-cookie))
      (unless (and (map-elt config :client-maker)
                   (funcall (map-elt config :client-maker) (current-buffer)))
        (kill-buffer shell-buffer)
        (error "No way to create a new client"))
      (let ((command (map-elt (funcall (map-elt config :client-maker) (current-buffer)) :command)))
        (unless (executable-find command t)
          (kill-buffer shell-buffer)
          (error "%s" (agent-shell--make-missing-executable-error
                       :executable command
                       :install-instructions (map-elt config :install-instructions)))))
      ;; Initialize full buffer-local state (replaces the minimal one above).
      (setq-local agent-shell--state (agent-shell--make-state
                                      :buffer shell-buffer
                                      :heartbeat (agent-shell-heartbeat-make
                                                  :on-heartbeat
                                                  (agent-shell--make-heartbeat-handler shell-buffer))
                                      :client-maker (map-elt config :client-maker)
                                      :needs-authentication (map-elt config :needs-authentication)
                                      :authenticate-request-maker (map-elt config :authenticate-request-maker)
                                      :outgoing-request-decorator (or outgoing-request-decorator
                                                                      agent-shell-outgoing-request-decorator)
                                      :launch-cookie launch-cookie
                                      :agent-config config))
      (map-put! agent-shell--state :base-buffer-name (buffer-name shell-buffer))
      ;; Set before anything can rename the shell.
      (when fixed-buffer-name
        (setq-local agent-shell-buffer-name-format 'fixed))
      ;; Initialize buffer-local shell-maker-config
      (setq-local agent-shell--shell-maker-config shell-maker-config)
      (setq-local filter-buffer-substring-function #'agent-shell--filter-buffer-substring)
      (setq-local beginning-of-defun-function #'agent-shell--beginning-of-block)
      (setq-local end-of-defun-function #'agent-shell--end-of-block)
      ;; Scroll just enough to keep point visible, never recentering, so
      ;; the prompt stays at the bottom.  Leaves a value set from
      ;; `agent-shell-mode-hook' alone.
      (unless (local-variable-p 'scroll-conservatively)
        (setq-local scroll-conservatively 101))
      (add-hook 'xref-backend-functions #'agent-shell-markdown-xref-backend nil t)
      ;; Rendered code blocks carry their language's syntax table as a
      ;; `syntax-table' text property, so sexp commands read a block's
      ;; body with the block's syntax rather than this buffer's prose
      ;; syntax.  See `agent-shell-markdown--apply-syntax-from'.
      (setq-local parse-sexp-lookup-properties t)
      (agent-shell--update-header-and-mode-line)
      (add-hook 'kill-buffer-hook #'agent-shell--clean-up nil t)
      (add-hook 'kill-buffer-hook #'agent-shell--schedule-save-sessions nil t)
      (add-hook 'kill-buffer-query-functions
                #'agent-shell--prompt-queue-confirm-kill-buffer nil t)
      (add-hook 'kill-emacs-query-functions
                #'agent-shell--prompt-queue-confirm-kill-emacs)
      ;; Run early, before other hooks may kill shell buffers.
      (add-hook 'kill-emacs-hook #'agent-shell--save-sessions-on-exit -50)
      (add-hook 'change-major-mode-hook #'agent-shell--clean-up nil t)
      (add-hook 'window-configuration-change-hook #'agent-shell--resize-header nil t)
      (add-hook 'window-buffer-change-functions
                #'agent-shell--usage-countdown-on-display nil t)
      (add-hook 'buffer-list-update-hook
                (agent-shell--make-rename-handler shell-buffer) nil t)
      (add-hook 'shell-maker-finish-output-hook #'agent-shell--sync-status nil t)
      (agent-shell-ui-mode +1)
      (add-hook 'agent-shell-ui-post-expand-fragment-at-point-hook
                #'agent-shell--render-markdown-body nil t)
      (agent-shell-completion--setup)
      (add-hook 'post-self-insert-hook #'agent-shell--continue-list-item nil t)
      (add-hook 'post-command-hook
                #'agent-shell-markdown--handle-point-in-table nil t)
      (add-hook 'post-command-hook #'agent-shell--reveal-elided-paths nil t)
      (agent-shell--enable-dnd)
      (yank-media-handler "image/.*" #'agent-shell--yank-media-image)
      (agent-shell--setup-modeline)
      (setq-local agent-shell--transcript-file (agent-shell--transcript-file-path))
      ;; We disabled aliasing comint/shell-maker commands
      ;; See `shell-maker-start-v2' above with :alias-commands nil
      ;; Manually alias as needed.
      (defalias 'agent-shell-clear-buffer #'shell-maker-clear-buffer)
      (defalias 'agent-shell-search-history #'shell-maker-search-history)
      (defalias 'agent-shell-newline #'newline)
      (defalias 'agent-shell-rename-buffer #'shell-maker-rename-buffer)
      (defalias 'agent-shell-delete-interaction-at-point #'shell-maker-delete-interaction-at-point)
      (if agent-shell--transcript-file
          ;; Prefer agent-shell--transcript-file over shell-maker's own
          ;; transcript capability, so don't prompt to save on kill.
          (setq-local shell-maker-prompt-before-killing-buffer nil)
        ;; Fall back to shell-maker's transcript.
        (defalias 'agent-shell-save-session-transcript #'shell-maker-save-session-transcript))
      (when session-id
        (map-put! agent-shell--state :resume-session-id session-id))
      (when fork-session-id
        (map-put! agent-shell--state :fork-session-id fork-session-id))
      (when last-activity-time
        (map-put! agent-shell--state :last-activity-time last-activity-time))
      (when fork-message-id
        (map-put! agent-shell--state :fork-message-id fork-message-id))
      (when fork-cursor-id
        (map-put! agent-shell--state :fork-cursor-id fork-cursor-id))
      ;; Snapshot the strategy also in case it was dynamically re-bound
      (setq-local agent-shell-session-strategy
                  (or session-strategy agent-shell-session-strategy))
      ;; Show deferred welcome text,
      ;; but first wipe buffer content.
      (let ((inhibit-read-only t))
        (erase-buffer))
      (set-marker (process-mark (shell-maker--process)) (point-max))
      (when (and agent-shell-show-welcome-message
                 (map-elt config :welcome-function))
        (shell-maker-write-output
         :config shell-maker--config
         :output (funcall (map-elt config :welcome-function)
                          shell-maker--config)))
      ;; TODO: Remove all `new-deferred' code paths.
      ;; The value was removed from `agent-shell-session-strategy' in 0.55.1
      ;; (see `agent-shell--validate-session-strategy'), but the branches
      ;; were left behind temporarily.  Sites to clean up: this branch,
      ;; the `restart' branch (`strategy' let-binding),
      ;; the prompt-readiness guards in `agent-shell--handle' and
      ;; `agent-shell-viewport-compose-send', `agent-shell--shell-buffer'
      ;; (the deferred picker), `agent-shell--initiate-session-list-and-load',
      ;; the `session-strategy' check in `agent-shell--start-acp-session',
      ;; the `prompt'/`new'/`latest' subscriptions below, and
      ;; `agent-shell--insert-to-shell-buffer'.
      ;; Show the prompt immediately, before bootstrapping, so shell
      ;; always has a prompt to type into regardless of strategy.  It then
      ;; stays for the rest of the session, not just until the first
      ;; submission (see `agent-shell-persistent-prompt-enabled').
      (agent-shell--finish-output :config shell-maker--config :success nil)
      ;; Land point on the freshly shown prompt (see #668).  Later context
      ;; insertion / user edits move it from here; bootstrapping does not.
      (goto-char (point-max))
      (agent-shell-subscribe-to
       :shell-buffer shell-buffer
       :event 'session-title-changed
       :on-event #'agent-shell--refresh-buffer-name)
      (agent-shell-subscribe-to
       :shell-buffer shell-buffer
       :event 'session-title-changed
       :on-event #'agent-shell--refresh-headers)
      (agent-shell-subscribe-to
       :shell-buffer shell-buffer
       :event 'status-changed
       :on-event #'agent-shell--refresh-buffer-name)
      ;; Kick off ACP session bootstrapping.  `new-deferred' (deprecated)
      ;; defers this until the first prompt is sent.
      (unless (eq agent-shell-session-strategy 'new-deferred)
        (agent-shell--handle :shell-buffer shell-buffer))
      (when (and agent-shell-chat-mode-enabled (not agent-shell-chat-mode))
        (agent-shell-chat-mode 1))
      ;; State should be available after kicking off
      ;; `agent-shell--handle'.  Fire mode hook so initial
      ;; state is available to agent-shell-mode-hook(s).
      (run-hooks 'agent-shell-mode-hook)
      ;; Refresh the session title from the agent. `init-finished' fires
      ;; once the session is established (covers resumed sessions whose
      ;; title is already known) and `turn-complete' covers ongoing
      ;; refinement for agents that summarize as the conversation grows.
      ;; `session-selected' is too early -- it fires synchronously inside
      ;; `agent-shell--handle' before this subscription can register.
      (agent-shell-subscribe-to
       :shell-buffer shell-buffer
       :event 'init-finished
       :on-event #'agent-shell--refresh-session-title)
      (agent-shell-subscribe-to
       :shell-buffer shell-buffer
       :event 'turn-complete
       :on-event #'agent-shell--refresh-session-title)
      ;; Subscribe to session selection events (needed regardless of focus).
      ;; Function strategies may prompt too.
      (when (or (eq agent-shell-session-strategy 'prompt)
                (functionp agent-shell-session-strategy))
        (agent-shell-subscribe-to
         :shell-buffer shell-buffer
         :event 'session-selection-cancelled
         :on-event (lambda (_event)
                     (kill-buffer shell-buffer))))
      (when (eq agent-shell-session-strategy 'prompt)
        (let ((active-message (agent-shell-active-message-show :text "Loading...")))
          (agent-shell-subscribe-to
           :shell-buffer shell-buffer
           :event 'session-prompt
           :on-event (lambda (_event)
                       (agent-shell-active-message-hide :active-message active-message)))
          (agent-shell-subscribe-to
           :shell-buffer shell-buffer
           :event 'session-selected
           :on-event (lambda (_event)
                       (agent-shell-active-message-hide :active-message active-message)))
          (agent-shell-subscribe-to
           :shell-buffer shell-buffer
           :event 'session-selection-cancelled
           :on-event (lambda (_event)
                       (agent-shell-active-message-hide :active-message active-message)))
          (agent-shell-subscribe-to
           :shell-buffer shell-buffer
           :event 'error
           :on-event (lambda (_event)
                       (agent-shell-active-message-hide :active-message active-message)))
          (agent-shell-subscribe-to
           :shell-buffer shell-buffer
           :event 'clean-up
           :on-event (lambda (_event)
                       (agent-shell-active-message-hide :active-message active-message)))))
      ;; Display buffer if no-focus was nil, respecting agent-shell-display-action
      (unless no-focus
        (if (eq agent-shell-session-strategy 'prompt)
            ;; Defer display until user selects a session.
            ;; Why? The experience is janky to display a buffer
            ;; and soon after that prompt the user for input.
            ;; Better to prompt the user for input and then
            ;; display the buffer.
            (agent-shell-subscribe-to
             :shell-buffer shell-buffer
             :event 'session-selected
             :on-event (agent-shell--preserving-display-override
                        (lambda (_event)
                          (agent-shell--display-buffer shell-buffer))))
          (agent-shell--display-buffer shell-buffer))))
    shell-buffer))

(cl-defun agent-shell--delete-fragment (&key state namespace-id block-id)
  "Delete fragment with STATE, NAMESPACE-ID and BLOCK-ID.
NAMESPACE-ID defaults to STATE's current request count.

While a native subagent is dispatching, the fragment is looked for in
that subagent's buffer instead, where `agent-shell--update-fragment'
rendered it."
  (when-let* ((subagent-buffer (agent-shell--subagent-target-buffer state)))
    (with-current-buffer subagent-buffer
      (agent-shell-ui-delete-fragment
       :namespace-id (map-elt (agent-shell--subagent-row state) :namespace-id)
       :block-id block-id :no-undo t))
    (cl-return-from agent-shell--delete-fragment))
  (when-let* (((map-elt state :buffer))
              (viewport-buffer (agent-shell-viewport--buffer
                                :shell-buffer (map-elt state :buffer)
                                :existing-only t))
              ;; Fragment deletion only makes sense when viewport is
              ;; displaying conversation, never while it's an active compose buffer.
              ((with-current-buffer viewport-buffer
                 (and (derived-mode-p 'agent-shell-viewport-view-mode)
                      (agent-shell-viewport--showing-latest-p)))))
    (with-current-buffer viewport-buffer
      (agent-shell-ui-delete-fragment :namespace-id (or namespace-id (map-elt state :request-count)) :block-id block-id :no-undo t)))
  (with-current-buffer (map-elt state :buffer)
    (unless (and (derived-mode-p 'agent-shell-mode)
                 (equal (current-buffer)
                        (map-elt state :buffer)))
      (error "Editing the wrong buffer: %s" (current-buffer)))
    (let ((input-start (agent-shell--prompt-input-start)))
      (agent-shell-ui-delete-fragment :namespace-id (or namespace-id (map-elt state :request-count)) :block-id block-id :no-undo t)
      ;; A deletion above the prompt pulled any unsubmitted input up, so the
      ;; undo entries recorded for it point at the shifted text.
      (unless (equal input-start (agent-shell--prompt-input-start))
        (agent-shell--reset-undo-history)))))

(cl-defun agent-shell--collapse-fragment-group (&key state namespace-id block-id)
  "Collapse group header BLOCK-ID under NAMESPACE-ID in STATE's buffers.

Mirrors `agent-shell--delete-fragment', applying to both the shell buffer
and, when it is displaying the conversation, its viewport buffer.  Does
nothing when BLOCK-ID names no rendered group header."
  (when-let* (((map-elt state :buffer))
              (viewport-buffer (agent-shell-viewport--buffer
                                :shell-buffer (map-elt state :buffer)
                                :existing-only t))
              ;; Folding only makes sense when viewport is displaying
              ;; conversation, never while it's an active compose buffer.
              ((with-current-buffer viewport-buffer
                 (derived-mode-p 'agent-shell-viewport-view-mode))))
    (with-current-buffer viewport-buffer
      (agent-shell-ui-set-group-collapsed-by-id
       :namespace-id namespace-id :block-id block-id :collapsed t :no-undo t)))
  (when-let* ((shell-buffer (map-elt state :buffer))
              ((buffer-live-p shell-buffer)))
    (with-current-buffer shell-buffer
      (agent-shell-ui-set-group-collapsed-by-id
       :namespace-id namespace-id :block-id block-id :collapsed t :no-undo t))))

(defun agent-shell--reset-undo-history ()
  "Reset `buffer-undo-list' to undo the active prompt's input only.

Undo entries hold absolute buffer positions, which Emacs does not adjust
when text lands elsewhere in the buffer.  Rendering above the active
prompt (a replayed session or a notification arriving out of turn)
pushes unsubmitted input down, leaving every entry recorded for it
pointing at the wrong text: undoing would delete a stretch of agent
output instead of what was typed.

Everything but the active prompt is either agent output or input frozen
on submission, so drop the history and re-record the input area as a
single insertion.  With `Claude> hello' ending the buffer and `hello'
spanning 30 to 35, leaves `buffer-undo-list' as ((30 . 35)).  Leaves it
empty when no input is pending.

No-op where undo is disabled, either by the buffer (`buffer-disable-undo')
or by a caller rendering under a `buffer-undo-list' bound to t."
  (unless (eq buffer-undo-list t)
    (setq buffer-undo-list
          (when-let* ((prompt comint-last-prompt)
                      ((agent-shell--live-input-prompt-p prompt))
                      (input-start (marker-position (cdr prompt)))
                      ((< input-start (point-max))))
            (list (cons input-start (point-max)))))))

(cl-defun agent-shell--update-bootstrapping-fragment (&rest args)
  "Update a `bootstrapping'-namespace fragment above the shell prompt.

Forwards ARGS to `agent-shell--update-fragment', pinning the fragment
to the `bootstrapping' namespace and landing it above the live prompt.
Keeps session-initialization status above the prompt so it does not
disturb any type-ahead the user entered while the shell bootstraps."
  (apply #'agent-shell--update-fragment
         :namespace-id "bootstrapping"
         :above-last-prompt t
         args))

(cl-defun agent-shell--update-usage-fragment (&key state)
  "Show STATE's usage after the turn in :usage-fragment-request-count.

Shown when `agent-shell-show-usage-at-turn-end' is non-nil and
`agent-shell-usage-format-function' returns something to show.
Collapsed, it reads as `agent-shell--usage-headline', or \"Usage\" when
that has nothing to show.  The body is left out when it would only
repeat the headline (see `agent-shell--usage-needs-body-p').

For example:

  ▶ Context: 27.4% ██░░░░░░ Weekly limit: 16% █░░░░░░░"
  (when-let* ((agent-shell-show-usage-at-turn-end)
              (usage (agent-shell--usage-with-quota state))
              (body (funcall agent-shell-usage-format-function usage))
              ((not (string-empty-p body))))
    (agent-shell--update-fragment
     :state state
     :block-id (format "%s-usage" (map-elt state :usage-fragment-request-count))
     :label-left (or (agent-shell--usage-headline usage)
                     (propertize "Usage" 'font-lock-face 'agent-shell-section-heading))
     :body (when (agent-shell--usage-needs-body-p usage)
             body)
     :expanded agent-shell-usage-expand-by-default
     :above-last-prompt (not (shell-maker-busy)))
    (when-let* ((buffer (map-elt state :buffer))
                ((buffer-live-p buffer)))
      (agent-shell--usage-countdown-refresh buffer))))

(cl-defun agent-shell--refresh-usage-fragment (&key state)
  "Update the last turn's usage fragment from STATE until the next turn starts.

Usage and quota updates often land just after a turn ends."
  (when-let* ((request-count (map-elt state :usage-fragment-request-count))
              ((equal request-count (map-elt state :request-count))))
    (agent-shell--update-usage-fragment :state state)))

(defun agent-shell--tag-untagged-output (start end)
  "Mark chars in [START, END) as `field' `output', skipping tagged ones.

Equivalent to `add-text-properties' with `(field output)' over the whole
range, but starts at the first char that isn't tagged yet.  A streamed
block is re-tagged on every chunk, and `add-text-properties' signals a
buffer modification spanning the entire range it was handed as soon as a
single char in it needs the property.  With the whole block as the range,
that means `jit-lock-after-change' marks the whole (by then multi-megabyte)
block unfontified once per chunk, and redisplay refontifies it, the top
entry in the profiles on issue #757.  Tagging only the untagged tail keeps
the reported range down to the newly inserted chars."
  (when-let* ((untagged (text-property-not-all start end 'field 'output)))
    (add-text-properties untagged end '(field output))))

(defun agent-shell--text-change-unsafe-p ()
  "Return non-nil if a timer must not change buffer text right now.

Redisplay binds `inhibit-redisplay' around the Lisp it runs, and
`with-silent-modifications' binds `inhibit-modification-hooks'.  A
fontification function that calls `sit-for' (as emojify does) runs due
timers in there, and text inserted from them leaves the display iterator
on stale positions, aborting Emacs (issue #953).

For example, returns t when called from a timer that emojify's
`sit-for' ran during fontification, and nil from an ordinary timer."
  (or inhibit-redisplay inhibit-modification-hooks))

(cl-defun agent-shell--render-view-fragment (&key model navigation append create-new
                                                    expanded message-id render-body-images)
  "Render fragment MODEL into the current view buffer.

For buffers that show fragments without being a shell: the viewport
mirroring one, and a native subagent's own buffer.  NAVIGATION, APPEND,
CREATE-NEW and EXPANDED are as in `agent-shell-ui-update-fragment', and
MESSAGE-ID and RENDER-BODY-IMAGES as in `agent-shell--update-fragment'."
  (let* ((buffer-undo-list t)
         (inhibit-read-only t)
         (auto-scroll (shell-maker--should-auto-scroll-p))
         (window-positions (agent-shell--window-positions)))
    (when-let* ((range (agent-shell-ui-update-fragment
                        model
                        :navigation navigation
                        :append append
                        :create-new create-new
                        :expanded expanded
                        :no-undo t))
                (padding-start (map-nested-elt range '(:padding :start)))
                (padding-end (map-nested-elt range '(:padding :end)))
                (block-start (map-nested-elt range '(:block :start)))
                (block-end (map-nested-elt range '(:block :end))))
      ;; `agent-shell-ui-update-fragment' already kept a scrolled-back
      ;; reader on their text; restore that start, not the stale one.
      ;; A marker, so the markdown rendering below can't leave it stale.
      (agent-shell--track-window-start window-positions)
      ;; Rendered output carries `read-only t' from
      ;; `agent-shell-ui--insert-fragment', so stamping a property over
      ;; it needs `inhibit-read-only' as the render calls below do.
      ;; Without it this signals `text-read-only' and aborts the
      ;; notification before `:last-agent-message-ids' and
      ;; `:last-entry-type' advance, splitting one streamed message
      ;; into one message per chunk.
      (when message-id
        (agent-shell--stamp-message-id block-start block-end message-id))
      ;; Restore point after narrowing to prevent scrolling
      (save-excursion
        ;; Apply markdown to body.
        (save-restriction
          (when-let* ((body-start (map-nested-elt range '(:body :start)))
                      (body-end (map-nested-elt range '(:body :end))))
            (narrow-to-region body-start body-end)
            ;; Skip rendering when body is collapsed; it will be
            ;; rendered on expand via
            ;; `agent-shell-ui-post-expand-fragment-at-point-hook'.
            (unless (agent-shell-ui--body-invisible-p (point-min) (point-max))
              (agent-shell--render-markdown-body :render-images render-body-images))))
        ;; Note: For now, we're skipping applying markdown
        ;; on left labels as they currently carry propertized text
        ;; for statuses (ie. boxed).
        ;;
        ;; Apply markdown to right label.
        (save-restriction
          (when-let* ((label-right-start (map-nested-elt range '(:label-right :start)))
                      (label-right-end (map-nested-elt range '(:label-right :end))))
            (narrow-to-region label-right-start label-right-end)
            ;; Labels are replaced whole, never appended to, so
            ;; nothing more is coming.
            (agent-shell--render-markdown :render-images nil
                                          :external-renderers nil
                                          :complete t))))
      (when auto-scroll
        (goto-char (point-max))))
    ;; Rerendering displaces the window's start marker, so restore it
    ;; for a reader scrolled back.  While following, output growing
    ;; above it legitimately moves it, and restoring would make the
    ;; window jump.
    (agent-shell--restore-window-positions window-positions)
    (agent-shell--release-window-starts window-positions)))

(defun agent-shell--arm-stream-render-timer (state)
  "Schedule STATE's pending batch without postponing an existing timer.

When the timer fires mid-redisplay (see
`agent-shell--text-change-unsafe-p'), the batch stays pending and the
timer is rearmed.  The timer renders nothing once STATE's buffer is
gone or holds another state (the shell was started over), so a batch
never outlives its session."
  (agent-shell--ensure-state-key state :stream-render-timer)
  (unless (map-elt state :stream-render-timer)
    (map-put! state :stream-render-timer
              (run-at-time agent-shell--stream-render-interval nil
                           (lambda ()
                             (map-put! state :stream-render-timer nil)
                             (if (agent-shell--text-change-unsafe-p)
                                 (agent-shell--arm-stream-render-timer state)
                               (when-let* ((buffer (map-elt state :buffer))
                                           ((buffer-live-p buffer))
                                           ((eq (buffer-local-value 'agent-shell--state buffer)
                                                state)))
                                 (with-current-buffer buffer
                                   (agent-shell--flush-stream-render state)))))))))

(defun agent-shell--cancel-stream-render-timer (state)
  "Cancel STATE's pending stream render timer, if any."
  (when-let* ((timer (map-elt state :stream-render-timer)))
    (cancel-timer timer)
    (map-put! state :stream-render-timer nil)))

(defun agent-shell--render-streamed-chunk (state chunk)
  "Append CHUNK to its streamed fragment in STATE.

CHUNK is an alist like:

  ((:namespace-id . \"1\")
   (:block-id . \"1-agent_message_chunk\")
   (:body . \"Hello world\")
   (:create-new . t)
   (:above-last-prompt . nil)
   (:message-id . \"msg_1\")
   (:subagent-group . nil)
   (:render-above-prompt . nil)
   (:fragment-args . nil))

Renders under the session the chunk arrived for: a native subagent's
text goes to its own buffer and an out-of-turn message above the
prompt, whichever session is dispatching when the render runs (the
timer, or another session's update landing in between).

`:fragment-args' holds further `agent-shell--update-fragment' arguments,
which take precedence over the defaults below."
  (let ((agent-shell--subagent-group (map-elt chunk :subagent-group))
        (agent-shell--render-above-prompt (map-elt chunk :render-above-prompt)))
    (apply
     #'agent-shell--update-fragment
     (append
      (map-elt chunk :fragment-args)
      (list
     :state state
     :namespace-id (map-elt chunk :namespace-id)
     :block-id (map-elt chunk :block-id)
     :body (map-elt chunk :body)
     :append t
     :create-new (map-elt chunk :create-new)
     :navigation 'never
     :render-body-images t
     :above-last-prompt (map-elt chunk :above-last-prompt)
     :message-id (map-elt chunk :message-id))))))

(defun agent-shell--flush-stream-render (state)
  "Render STATE's pending streamed text, if any."
  (when-let* ((pending (map-elt state :stream-render-pending)))
    ;; Clear before rendering, which re-enters this flush.
    (map-put! state :stream-render-pending nil)
    (agent-shell--cancel-stream-render-timer state)
    (agent-shell--render-streamed-chunk state pending)))

(cl-defun agent-shell--update-streamed-fragment (&key state namespace-id block-id body
                                                      create-new above-last-prompt message-id
                                                      fragment-args)
  "Append BODY to streamed fragment BLOCK-ID in STATE.

NAMESPACE-ID, CREATE-NEW, ABOVE-LAST-PROMPT and MESSAGE-ID follow
`agent-shell--update-fragment'.  FRAGMENT-ARGS is a plist of further
arguments to it, such as a thought's labels and group; only chunks
with equal FRAGMENT-ARGS batch together.  Chunks for the same fragment are
batched while `agent-shell--stream-render-interval' is non-nil.  A
different fragment or CREATE-NEW flushes the previous batch first.

A batch keeps the dispatching session (`agent-shell--subagent-group')
and prompt placement (`agent-shell--render-above-prompt') its chunks
arrived under, for `agent-shell--render-streamed-chunk' to restore.
It is keyed by that session as well as the fragment, so a subagent's
chunks never merge with the root's (see
`agent-shell--activity-group-session-key')."
  (agent-shell--ensure-state-key state :stream-render-pending)
  (let ((chunk (list (cons :namespace-id namespace-id)
                     (cons :block-id block-id)
                     (cons :body body)
                     (cons :create-new create-new)
                     (cons :above-last-prompt above-last-prompt)
                     (cons :message-id message-id)
                     (cons :session-key (agent-shell--activity-group-session-key))
                     (cons :subagent-group agent-shell--subagent-group)
                     (cons :render-above-prompt agent-shell--render-above-prompt)
                     (cons :fragment-args fragment-args)))
        (pending (map-elt state :stream-render-pending)))
    (cond
     ((not agent-shell--stream-render-interval)
      (agent-shell--render-streamed-chunk state chunk))
     ((and pending
           (not create-new)
           (equal (map-elt pending :session-key) (map-elt chunk :session-key))
           (equal (map-elt pending :namespace-id) namespace-id)
           (equal (map-elt pending :block-id) block-id)
           (equal (map-elt pending :fragment-args) fragment-args))
      (map-put! pending :body (concat (map-elt pending :body) body)))
     (t
      (agent-shell--flush-stream-render state)
      (map-put! state :stream-render-pending chunk)
      (agent-shell--arm-stream-render-timer state)))))

;; Upstream's `hold' restores the start as a number, which goes stale when
;; text above it changes length.
(defun agent-shell--track-window-start (window-positions)
  "Make WINDOW-POSITIONS restore the current start of the buffer's window.

`agent-shell-ui-update-fragment' already kept a reader in that window on
their text, so that start is the one to restore, not the one it had
before the update.  Saves it as a marker, so markdown rendered after
this can't leave it stale.  Release it with
`agent-shell--release-window-starts'."
  (when-let* ((window (get-buffer-window (current-buffer)))
              (position (seq-find (lambda (position)
                                    (eq (map-elt position :window) window))
                                  window-positions)))
    (setf (alist-get :start position) (copy-marker (window-start window)))))

(defun agent-shell--release-window-starts (window-positions)
  "Release the markers `agent-shell--track-window-start' left in WINDOW-POSITIONS."
  (dolist (position window-positions)
    (when (markerp (map-elt position :start))
      (set-marker (map-elt position :start) nil))))

(defun agent-shell--restored-position (saved tracker block)
  "Return where a position saved around a fragment update now is.

SAVED is the position as `agent-shell--position-for-restore' kept it,
TRACKER a marker made at the same position, and BLOCK the updated
block's (START . END) markers, or nil when nothing was updated.

SAVED comes back when it is a marker, as it is in typed input, where
it already follows text rendered above it.  A number comes back for a
position inside the block too: re-rendering deletes and reinserts the
block's text, which collapses TRACKER to the block's start.  A position
outside the block comes back as TRACKER, which followed any change in
the block's length; the number did not.

For example, with point 40 characters below a block that grew by 500,
SAVED is still the old position while TRACKER is 500 further on, on the
text point was on."
  (if (and block
           (not (markerp saved))
           (or (< tracker (car block))
               (>= tracker (cdr block))))
      (marker-position tracker)
    saved))

(cl-defun agent-shell--update-fragment (&key state namespace-id block-id label-left label-right
                                             body append create-new navigation expanded
                                             render-body-images above-last-prompt
                                             group-id group-label (group-expanded t) message-id)
  "Update fragment in the shell buffer.

Creates or updates existing dialog using STATE's request count as namespace
unless NAMESPACE-ID (rarely needed), or unless the fragment belongs to a
native subagent, which pins its own (see `agent-shell--fragment-namespace-id').

BLOCK-ID uniquely identifies the block.

Dialog can have LABEL-LEFT, LABEL-RIGHT, and BODY.

Optional flags: APPEND text to existing content, CREATE-NEW block,
NAVIGATION for navigation style, EXPANDED to show block expanded
by default, RENDER-BODY-IMAGES to enable inline image rendering in
body, ABOVE-LAST-PROMPT to land content above the active prompt
instead of after it (typical for notifications arriving out of
turn).  Ignored while `agent-shell-persistent-prompt-enabled' is on, where a
prompt is live for the whole turn and everything renders above it.
Programmatic fragment updates do not enter undo history.

GROUP-ID nests this block under a collapsible group header, materialized
from GROUP-LABEL on first use (see `agent-shell-ui-make-fragment-model'),
with GROUP-EXPANDED as the group's initial fold state.

MESSAGE-ID, when given, is stamped across the block as the
`agent-shell-message-id' text property, so `agent-shell--message-id-at-point'
can recover the ACP `messageId' a rendered message came from (used by
`agent-shell-fork-at-point')."
  ;; Streamed text lands before this fragment, never after it.
  (agent-shell--flush-stream-render state)
  ;; A persistent prompt is live for the whole turn, so there is always one
  ;; to render above and every write goes there.  Callers decide
  ;; ABOVE-LAST-PROMPT from whether the shell is busy, which only tells
  ;; them about the out-of-turn case.
  (when agent-shell-persistent-prompt-enabled
    (setq above-last-prompt t))
  (when label-right
    (setq label-right (string-trim label-right)))
  ;; Settle the namespace once, so both renders below agree on where this
  ;; fragment lives.  A native subagent's content goes to the namespace
  ;; pinned on its row whatever the root's turn is doing, and it is
  ;; resolved here rather than at each call site so every writer lands in
  ;; the same place.
  (setq namespace-id (or namespace-id
                         (map-elt (agent-shell--subagent-row state) :namespace-id)
                         (map-elt state :request-count)))
  ;; Convert non-standard multiline single-backtick code spans to fenced
  ;; code blocks so the markdown renderer can recognize them as source
  ;; blocks, but only for labels that start with `.
  (when (and label-right
             (not (string-match-p (rx "```") label-right))
             (string-match-p
              (rx "`" (zero-or-more (not (any "\n`")))
                  "\n")
              label-right))
    (setq label-right
          (replace-regexp-in-string
           (rx "`"
               (group (zero-or-more (not (any "\n`"))) "\n"
                      (*? (seq (zero-or-more (not (any "\n"))) "\n"))
                      (zero-or-more (not (any "\n`"))))
               "`")
           "Snippet\n\n```\n\\1\n```\n"
           label-right)))
  ;; A native subagent's content renders in its own buffer, and nowhere
  ;; else: not in the shell, whose pages are the user's own turns, nor in
  ;; the viewport mirroring them.
  (when-let* ((subagent-buffer (agent-shell--subagent-target-buffer state)))
    (with-current-buffer subagent-buffer
      (agent-shell--render-view-fragment
       :model (agent-shell-ui-make-fragment-model
               :namespace-id namespace-id
               :block-id block-id
               :label-left label-left
               :label-right label-right
               :body body)
       :navigation navigation :append append :create-new create-new
       :expanded expanded :message-id message-id
       :render-body-images render-body-images))
    (cl-return-from agent-shell--update-fragment))
  (when-let* (((map-elt state :buffer))
              ((agent-shell--latest-page-namespace-p state namespace-id))
              (viewport-buffer (agent-shell-viewport--buffer
                                :shell-buffer (map-elt state :buffer)
                                :existing-only t))
              ((with-current-buffer viewport-buffer
                 (and (derived-mode-p 'agent-shell-viewport-view-mode)
                      (agent-shell-viewport--showing-latest-p)))))
    (with-current-buffer viewport-buffer
      (agent-shell--render-view-fragment
       :model (agent-shell-ui-make-fragment-model
               :namespace-id namespace-id
               :block-id block-id
               :label-left label-left
               :label-right label-right
               :body body
               :group-id group-id
               :group-label group-label
               :group-expanded group-expanded)
       :navigation navigation :append append :create-new create-new
       :expanded expanded :message-id message-id
       :render-body-images render-body-images)))
  (with-current-buffer (map-elt state :buffer)
    (unless (and (derived-mode-p 'agent-shell-mode)
                 (equal (current-buffer)
                        (map-elt state :buffer)))
      (error "Editing the wrong buffer: %s" (current-buffer)))
    (let* ((buffer-undo-list t)
           (auto-scroll (eobp))
           (window-positions (agent-shell--window-positions))
           ;; Land the content above the active prompt, either because the
           ;; caller asked (typical for notifications arriving after
           ;; `end_turn') or via the dynamically bound
           ;; `agent-shell--render-above-prompt'.  Falls back to the
           ;; normal in-line path when no live prompt sits at the buffer
           ;; end, which only happens with the persistent prompt off: with
           ;; it on, `agent-shell--live-prompt-start' signals instead.
           (late-prompt-start (and (or above-last-prompt
                                       agent-shell--render-above-prompt)
                                   (agent-shell--live-prompt-start)))
           (saved-point (agent-shell--position-for-restore
                         :position (point)
                         :prompt-start late-prompt-start))
           (saved-mark (and (mark t)
                            (agent-shell--position-for-restore
                             :position (mark t)
                             :prompt-start late-prompt-start)))
           ;; A number goes stale when text changes above it, as when a
           ;; late update rewrites the bootstrapping block at the top of the
           ;; shell.  Markers too, so a position outside the updated block
           ;; follows such edits (see `agent-shell--restored-position').
           (point-tracker (copy-marker (point)))
           (mark-tracker (and (mark t) (copy-marker (mark t))))
           (updated-block nil)
           (saved-mark-active mark-active))
      (agent-shell--with-buffer-narrowed-to late-prompt-start
        (shell-maker-with-auto-scroll-edit
         (when-let* ((range (agent-shell-ui-update-fragment
                             (agent-shell-ui-make-fragment-model
                              :namespace-id namespace-id
                              :block-id block-id
                              :label-left label-left
                              :label-right label-right
                              :body body
                              :group-id group-id
                              :group-label group-label
                              :group-expanded group-expanded)
                             :navigation navigation
                             :append append
                             :create-new create-new
                             :expanded expanded
                             :no-undo t))
                   (padding-start (map-nested-elt range '(:padding :start)))
                   (padding-end (map-nested-elt range '(:padding :end)))
                   (block-start (map-nested-elt range '(:block :start)))
                   (block-end (map-nested-elt range '(:block :end))))
         ;; Markers, so markdown rendered into the block below keeps them
         ;; on its edges.
         (setq updated-block (cons (copy-marker (or padding-start block-start))
                                   (copy-marker (max block-end (or padding-end block-end)) t)))
         ;; `agent-shell-ui-update-fragment' already kept a scrolled-back
         ;; reader on their text; restore that start, not the stale one.
         ;; A marker, so the markdown rendering below can't leave it stale.
         (agent-shell--track-window-start window-positions)
         ;; Markdown can change section lengths after `range' is
         ;; returned.  Track the positions used after rendering.
         (let ((tracked-ranges
                (when agent-shell-section-functions
                  (seq-keep (lambda (part)
                              (when-let* ((start (map-nested-elt range (list part :start)))
                                          (end (map-nested-elt range (list part :end))))
                                (list part (copy-marker start) (copy-marker end t))))
                            '(:padding :group-header :block :body
                              :label-left :label-right)))))
           ;; See the sibling branch above: this needs `inhibit-read-only'
           ;; for the same reason the render calls below do.
           (when message-id
             (agent-shell--stamp-message-id block-start block-end message-id))
           (save-restriction
             ;; TODO: Move this to shell-maker?
             (let ((inhibit-read-only t))
               ;; comint relies on field property to
               ;; derive `comint-next-prompt'.
               ;; Marking as field output to avoid false positives in
               ;; `agent-shell-next-item' and `agent-shell-previous-item'.
               (agent-shell--tag-untagged-output (or padding-start block-start)
                                                 (or padding-end block-end))
               ;; Same for group header (mark as field output).
               (when (map-elt range :group-header)
                 (agent-shell--tag-untagged-output
                  (map-nested-elt range '(:group-header :start))
                  (map-nested-elt range '(:group-header :end))))
               ;; Apply markdown to body.  `inhibit-read-only' must
               ;; wrap the render call too — chars in the body carry
               ;; `read-only t' from `agent-shell-ui--insert-fragment',
               ;; and `agent-shell-markdown' modifies buffer chars
               ;; (unlike the overlay renderer which only adds overlays).
               (when-let* ((body-start (map-nested-elt range '(:body :start)))
                           (body-end (map-nested-elt range '(:body :end))))
                 (narrow-to-region body-start body-end)
                 ;; Skip rendering when body is collapsed; it will be
                 ;; rendered on expand via
                 ;; `agent-shell-ui-post-expand-fragment-at-point-hook'.
                 (unless (agent-shell-ui--body-invisible-p (point-min) (point-max))
                   (agent-shell--render-markdown-body))
                 (widen))
               ;;
               ;; Note: For now, we're skipping applying markdown
               ;; on left labels as they currently carry propertized text
               ;; for statuses (ie. boxed).
               ;;
               ;; Apply markdown to right label.
               (when-let* ((label-right-start (map-nested-elt range '(:label-right :start)))
                           (label-right-end (map-nested-elt range '(:label-right :end))))
                 (narrow-to-region label-right-start label-right-end)
                 ;; Labels are replaced whole, never appended to, so
                 ;; nothing more is coming.
                 (agent-shell--render-markdown :render-images nil
                                               :external-renderers nil
                                               :complete t)
                 (widen))
               (dolist (tracked tracked-ranges)
                 (let ((part (car tracked))
                       (start (marker-position (cadr tracked)))
                       (end (marker-position (caddr tracked))))
                   (map-put! range part (list (cons :start start) (cons :end end)))))))
           (dolist (tracked tracked-ranges)
             (set-marker (cadr tracked) nil)
             (set-marker (caddr tracked) nil))
           (run-hook-with-args 'agent-shell-section-functions range)))))
      ;; Late-arrival inserts run under a narrow that ends at
      ;; `comint-last-prompt'.  The auto-scroll branch of
      ;; `shell-maker-with-auto-scroll-edit' goes to the narrowed
      ;; `point-max' (= prompt-start position), leaving point stranded
      ;; on the prompt's first char after the narrowing is dropped.
      ;; When the user was at absolute eob (i.e. in the input area),
      ;; restore them there instead.
      (when (and late-prompt-start auto-scroll)
        (goto-char (point-max)))
      (unless auto-scroll
        (goto-char (agent-shell--restored-position
                    saved-point point-tracker updated-block))
        (when saved-mark
          (set-marker (mark-marker)
                      (agent-shell--restored-position
                       saved-mark mark-tracker updated-block)))
        (setq mark-active saved-mark-active))
      ;; Same as the viewport above: restore for a reader scrolled
      ;; back, never while following (see #964).
      (agent-shell--restore-window-positions window-positions)
      (agent-shell--release-window-starts window-positions)
      (when (markerp saved-point)
        (set-marker saved-point nil))
      (when (markerp saved-mark)
        (set-marker saved-mark nil))
      (set-marker point-tracker nil)
      (when mark-tracker
        (set-marker mark-tracker nil))
      (when updated-block
        (set-marker (car updated-block) nil)
        (set-marker (cdr updated-block) nil)))
    ;; Rendering above the prompt pushed any unsubmitted input down, so the
    ;; undo entries recorded for it now point at the shifted-down text.
    ;; Runs outside the `buffer-undo-list' binding above, which would
    ;; otherwise swallow the reset.  Same test as `late-prompt-start'.
    (when (and (or above-last-prompt agent-shell--render-above-prompt)
               (agent-shell--live-prompt-start))
      (agent-shell--reset-undo-history))))

(cl-defun agent-shell--update-text (&key state namespace-id block-id text append create-new)
  "Update plain text entry in the shell buffer.

Uses STATE's request count as namespace unless NAMESPACE-ID is given.
BLOCK-ID uniquely identifies the entry.
TEXT is the string to insert or append.
APPEND and CREATE-NEW control update behavior.

Lands above the live prompt while
`agent-shell-persistent-prompt-enabled' is on, the same as
`agent-shell--update-fragment'.  Without it this appends at `point-max',
which mid-turn is past whatever the user is typing."
  (agent-shell--flush-stream-render state)
  (let ((ns (or namespace-id (map-elt state :request-count))))
    (when-let* (((map-elt state :buffer))
                (viewport-buffer (agent-shell-viewport--buffer
                                  :shell-buffer (map-elt state :buffer)
                                  :existing-only t))
                ((with-current-buffer viewport-buffer
                   (and (derived-mode-p 'agent-shell-viewport-view-mode)
                        (agent-shell-viewport--showing-latest-p)))))
      (with-current-buffer viewport-buffer
        (let ((inhibit-read-only t))
          (agent-shell-ui-update-text
           :namespace-id ns
           :block-id block-id
           :text text
           :append append
           :create-new create-new
           :no-undo t))))
    (with-current-buffer (map-elt state :buffer)
      (let ((auto-scroll (eobp))
            (window-positions (agent-shell--window-positions))
            (late-prompt-start (and agent-shell-persistent-prompt-enabled
                                    (agent-shell--live-prompt-start))))
        (agent-shell--with-buffer-narrowed-to late-prompt-start
      (shell-maker-with-auto-scroll-edit
       (agent-shell-ui-update-text
        :namespace-id ns
        :block-id block-id
        :text text
        :append append
        :create-new create-new
            :no-undo t)))
        ;; The auto-scroll branch above goes to the narrowed `point-max'
        ;; (the prompt's first char), leaving point stranded there once the
        ;; narrowing is dropped.  Put it back at the real end, where the
        ;; user was.
        (when (and late-prompt-start auto-scroll)
          (goto-char (point-max)))
        (agent-shell--restore-window-positions window-positions)
        ;; Rendering above the prompt pushed any unsubmitted input down, so
        ;; the undo entries recorded for it point at the shifted text.
        (when late-prompt-start
          (agent-shell--reset-undo-history))))))

(defun agent-shell-toggle-logging ()
  "Toggle logging."
  (declare (modes agent-shell-mode))
  (interactive)
  (setq acp-logging-enabled (not acp-logging-enabled))
  (message "Logging: %s" (if acp-logging-enabled "ON" "OFF")))

(defun agent-shell-reset-logs ()
  "Reset all log buffers."
  (declare (modes agent-shell-mode))
  (interactive)
  (acp-reset-logs :client (map-elt (agent-shell--state) :client))
  (message "Logs reset"))

(defun agent-shell-next-item (&optional leave-table)
  "Go to next item.

Could be a prompt, an expandable item, a displayed image, a rendered
link, a source block, a blockquote, or a rendered markdown table.  A
table is entered at its first cell, then walked one cell (and one link
inside a cell) at a time, moving on to the item after it once past its
last one.

With prefix LEAVE-TABLE, carry on from the end of the table point is
in, landing on the item after it rather than on its next cell.  A wide
table is many items to walk, and outside one there's nothing to leave,
so the prefix does nothing there: a table is always entered
deliberately, on its first cell.

If TAB is pressed on a list item in the input prompt, indent it
instead (see `agent-shell-list-edit-indent-line').  If point is
otherwise at the input prompt and a character key was pressed, insert
the character instead."
  (declare (modes agent-shell-mode))
  (interactive "P")
  (unless (derived-mode-p 'agent-shell-mode)
    (error "Not in a shell"))
  (cond
   ((and (agent-shell--editing-list-at-prompt-p)
         (agent-shell--with-live-input-narrowed
           (agent-shell-list-edit--at-item)))
    (agent-shell--with-live-input-narrowed
      (agent-shell-list-edit-indent-line)))
   ;; Check if at prompt and inserting a character
   ;; (Ignore special keys like TAB/Shift-TAB).
   ((agent-shell--typing-at-prompt-p)
    ;; At prompt, insert character.
    (self-insert-command 1))
   (t
    ;; Otherwise navigate, from the end of the table point is leaving
    ;; when there's a prefix: its own cells and the links in them are
    ;; behind the search from there, so it lands past the table.
    (when-let* ((leave-table)
                (table (agent-shell-markdown-table-at (point))))
      (goto-char (map-elt table :end)))
    (let* ((current-pos (point))
           (prompt-pos (save-mark-and-excursion
                         (when (comint-next-prompt 1)
                           (point))))
           (block-pos (save-mark-and-excursion
                        (agent-shell-ui-forward-block)))
           (button-pos (save-mark-and-excursion
                         (agent-shell-next-permission-button)))
           (field-pos (save-mark-and-excursion
                        (agent-shell-elicitation-next-field)))
           (image-pos (save-mark-and-excursion
                        (agent-shell-markdown--next-visible-image)))
           (link-pos (save-mark-and-excursion
                       (agent-shell-markdown--next-visible-link)))
           (source-block-pos (save-mark-and-excursion
                               (agent-shell-markdown--next-visible-source-block)))
           (blockquote-pos (save-mark-and-excursion
                            (agent-shell-markdown--next-visible-blockquote)))
           (table-pos (save-mark-and-excursion
                        (agent-shell-markdown--search-visible
                         :property 'agent-shell-markdown-table-cell-start)))
           (positions (seq-filter (lambda (position)
                                    (> position current-pos))
                                  (seq-map (lambda (position)
                                             (agent-shell-markdown-table--entry-position
                                              :position position :from current-pos))
                                           (delq nil (list prompt-pos
                                                           block-pos
                                                           button-pos
                                                           field-pos
                                                           image-pos
                                                           link-pos
                                                           source-block-pos
                                                           blockquote-pos
                                                           table-pos)))))
           (next-pos (when positions
                       (seq-min positions))))
      (when next-pos
        (deactivate-mark)
        (goto-char next-pos)
        (when (eq next-pos prompt-pos)
          (comint-skip-prompt)))))))

(defun agent-shell-previous-item (&optional leave-table)
  "Go to previous item.

Could be a prompt, an expandable item, a displayed image, a rendered
link, a source block, a blockquote, or a rendered markdown table.  A
table above is entered at its first cell, so navigating again from
there leaves it for the item above it.

With prefix LEAVE-TABLE, carry on from the start of the table point is
in, as `agent-shell-next-item' does from its end.

If S-TAB is pressed on an indented list item in the input prompt,
de-indent it instead (see `agent-shell-list-edit-dedent-line').  If
point is otherwise at the input prompt and a character key was
pressed, insert the character instead."
  (declare (modes agent-shell-mode))
  (interactive "P")
  (unless (derived-mode-p 'agent-shell-mode)
    (error "Not in a shell"))
  (cond
   ((and (agent-shell--editing-list-at-prompt-p)
         (not (string-empty-p
               (map-elt (agent-shell--with-live-input-narrowed
                          (agent-shell-list-edit--at-item))
                        :indent ""))))
    (agent-shell--with-live-input-narrowed
      (agent-shell-list-edit-dedent-line)))
   ;; Check if at prompt and inserting a character
   ;; (Ignore special keys like TAB/Shift-TAB).
   ((agent-shell--typing-at-prompt-p)
    ;; At prompt, insert character.
    (self-insert-command 1))
   (t
    ;; Otherwise navigate, from the start of the table point is leaving
    ;; when there's a prefix, as `agent-shell-next-item' does from its
    ;; end.
    (when-let* ((leave-table)
                (table (agent-shell-markdown-table-at (point))))
      (goto-char (map-elt table :start)))
    (let* ((current-pos (point))
           (prompt-pos (save-mark-and-excursion
                         (when (comint-next-prompt (- 1))
                           (point))))
           (block-pos (save-mark-and-excursion
                        (agent-shell-ui-backward-block)))
           (button-pos (save-mark-and-excursion
                         (agent-shell-previous-permission-button)))
           (field-pos (save-mark-and-excursion
                        (agent-shell-elicitation-previous-field)))
           (image-pos (save-mark-and-excursion
                        (agent-shell-markdown--previous-visible-image)))
           (link-pos (save-mark-and-excursion
                       (agent-shell-markdown--previous-visible-link)))
           (source-block-pos
            (save-mark-and-excursion
              (agent-shell-markdown--previous-visible-source-block)))
           (blockquote-pos (save-mark-and-excursion
                            (agent-shell-markdown--previous-visible-blockquote)))
           (table-pos (save-mark-and-excursion
                        (agent-shell-markdown--search-visible
                         :property 'agent-shell-markdown-table-cell-start
                         :backwards t)))
           (positions (seq-filter (lambda (position)
                                    (< position current-pos))
                                  (seq-map (lambda (position)
                                             (agent-shell-markdown-table--entry-position
                                              :position position :from current-pos))
                                           (delq nil (list prompt-pos
                                                           block-pos
                                                           button-pos
                                                           field-pos
                                                           image-pos
                                                           link-pos
                                                           source-block-pos
                                                           blockquote-pos
                                                           table-pos)))))
           (next-pos (when positions
                       (seq-max positions))))
      (when next-pos
        (deactivate-mark)
        (goto-char next-pos)
        (when (eq next-pos prompt-pos)
          (comint-skip-prompt)))))))

(defun agent-shell-backward-up-item ()
  "Go to the start of the item point navigated into.

In a rendered markdown table that's its first cell, whichever cell
`agent-shell-next-item' walked point into, so it is to a table what
`backward-up-list' is to a list.  Anywhere else it runs
`backward-up-list' itself, leaving the key its usual meaning while
composing a prompt."
  (declare (modes agent-shell-mode
                  agent-shell-viewport-view-mode))
  (interactive)
  (if-let* ((position (agent-shell-markdown-table--first-cell (point))))
      (goto-char position)
    (call-interactively #'backward-up-list)))

(cl-defun agent-shell-make-environment-variables (&rest vars &key inherit-env load-env &allow-other-keys)
  "Return VARS in the form expected by `process-environment'.

With `:INHERIT-ENV' t, also inherit system environment (as per `setenv')
With `:LOAD-ENV' PATH-OR-PATHS, load .env files from given path(s).

A value may also be a function taking no arguments.  It is called when
the agent starts rather than now, which suits secrets that aren't
available yet (for example, a password store still locked at init).
Such a value is kept as a (NAME . FUNCTION) element until
`agent-shell--resolve-environment-variables' calls it.

For example:

  (agent-shell-make-environment-variables
    \"PATH\" \"/usr/bin\"
    \"HOME\" \"/home/user\"
    \"SECRET\" (lambda ()
                 (auth-source-pick-first-password :host \"example.org\"))
    :load-env \"~/.env\")

Returns:

   (\"PATH=/usr/bin\"
    \"HOME=/home/user\"
    (\"SECRET\" . (lambda () ...)))."
  (unless (zerop (mod (length vars) 2))
    (error "`agent-shell-make-environment' must receive complete pairs"))
  (append (mapcan (lambda (pair)
                    (unless (keywordp (car pair))
                      (list (if (functionp (cadr pair))
                                (cons (car pair) (cadr pair))
                              (format "%s=%s" (car pair) (cadr pair))))))
                  (seq-partition vars 2))
          (when load-env
            (let ((paths (if (listp load-env) load-env (list load-env))))
              (mapcan (lambda (path)
                        (unless (file-exists-p path)
                          (error "File not found: %s" path))
                        (with-temp-buffer
                          (insert-file-contents path)
                          (let (result)
                            (dolist (line (mapcar #'string-trim (split-string (buffer-string) "\n" t)))
                              (unless (or (string-empty-p line)
                                          (string-prefix-p "#" line))
                                (if (string-match "^\\([^=]+\\)=\\(.*\\)$" line)
                                    (push line result)
                                  (error "Malformed line in %s: %s" path line))))
                            (nreverse result))))
                      paths)))
          (when inherit-env
            process-environment)))

(cl-defun agent-shell--resolve-environment-variables (&key environment-variables on-failure)
  "Return ENVIRONMENT-VARIABLES with deferred values resolved.

Strings are kept as is.  Each (NAME . FUNCTION) element, as made by
`agent-shell-make-environment-variables', becomes \"NAME=VALUE\" with
VALUE from calling FUNCTION.  An element whose FUNCTION signals or
returns nil is omitted, and ON-FAILURE is called with an alist holding
its :name and the error :message.

For example:

  (agent-shell--resolve-environment-variables
   :environment-variables (list \"A=1\" (cons \"B\" (lambda () \"2\"))))
  ;; => (\"A=1\" \"B=2\")"
  (seq-mapcat (lambda (variable)
                (if (stringp variable)
                    (list variable)
                  (condition-case err
                      (list (format "%s=%s"
                                    (car variable)
                                    (or (funcall (cdr variable))
                                        (error "Function returned nil"))))
                    (error
                     (when on-failure
                       (funcall on-failure
                                `((:name . ,(car variable))
                                  (:message . ,(error-message-string err)))))
                     nil))))
              environment-variables))

(defvar-local agent-shell--header-cache nil
  "Cache for graphical headers (no need for regenerating regularly).

A buffer-local hash table mapping cache keys to header strings.")

(defvar-local agent-shell--header-last-model nil
  "Header model from the last full header update.

Reused by heartbeat ticks, refreshing only the animated frame, so the
model (project lookup, context usage, model/mode names, menu keys,
frame metrics, ...) is not rebuilt on every beat.")


(defun agent-shell--session-id-indicator ()
  "Return a propertized session ID string, or nil if unavailable or disabled."
  (when-let* ((agent-shell-show-session-id)
              (session-id (map-nested-elt (agent-shell--state) '(:session :id)))
              ((not (string-empty-p session-id))))
    (propertize session-id 'font-lock-face 'agent-shell-session-id)))

(defun agent-shell--session-title-indicator (state)
  "Return a propertized, single-line session title from STATE.
Truncate titles wider than 50 display columns.

  (agent-shell--session-title-indicator
   \\='((:session . ((:title . \" Fix\\n headers \")))))
  ;; => \"Fix headers\""
  (when-let* ((title (map-nested-elt state '(:session :title)))
              ((stringp title))
              (normalized-title
               (string-trim
                (replace-regexp-in-string "[[:space:]]+" " " title)))
              ((not (string-empty-p normalized-title))))
    (propertize (truncate-string-to-width
                 normalized-title 50 nil nil "...")
                'font-lock-face 'agent-shell-session-title)))

(defun agent-shell--face-foreground (face)
  "Return the foreground color for FACE, walking `:inherit' chains.
FACE may be a face name symbol, an anonymous face plist (e.g. \\='(:foreground
\"red\")), or a list of either.  Returns the color string or nil when
unspecified."
  (cond
   ((null face) nil)
   ((and (listp face) (keywordp (car face)))
    (let ((val (plist-get face :foreground)))
      (if (and (stringp val) (not (string= val "unspecified")))
          val
        (agent-shell--face-foreground (plist-get face :inherit)))))
   ((listp face)
    (seq-some #'agent-shell--face-foreground face))
   ((symbolp face)
    (let ((val (face-attribute face :foreground nil t)))
      (when (stringp val) val)))))

(defun agent-shell--svg-fill-color (face)
  "Return foreground color for FACE as an `#rrggbb' hex string for SVG.
Resolves FACE's `:inherit' chain and falls back to the `default' face
so the result is always specified, then converts to hex.  The hex
form is important because Emacs face foregrounds are often X11 color
names (e.g., `Green3' for the standard `success' face) that SVG does
not recognize — passing them through unconverted causes the renderer
to fall back to black."
  (let* ((name (or (agent-shell--face-foreground face)
                   (face-attribute 'default :foreground)))
         (rgb (and (stringp name) (color-name-to-rgb name))))
    (if rgb
        (apply #'color-rgb-to-hex (append rgb '(2)))
      "#ffffff")))

(defun agent-shell--header-width (buffer)
  "Return the pixel width the header should be rendered at for BUFFER.

The header image is sized to the widest window showing BUFFER rather than
to the frame.  Nothing is drawn in the padding to the right of the header
text (the image has no background), so a narrower image looks identical
while rasterizing fewer pixels every time the busy indicator animates.  A
window narrower than the header text clips it exactly as the frame-wide
image already did.

Falls back to the frame width when BUFFER is not displayed, which is also
the safe upper bound.

For a buffer shown in two side-by-side windows of 740 and 742 pixels,
returns 742.  For the same buffer in no window, on a 1482 pixel frame,
returns 1482."
  (if-let* ((windows (get-buffer-window-list buffer nil t)))
      (seq-max (seq-map #'window-pixel-width windows))
    (frame-pixel-width)))

(defun agent-shell--svg-text-width (node)
  "Return the pixel width of header `text' NODE's tspans.

Sums each tspan's text width and the `dx' gap preceding it.

An estimate: the header SVG names the same font family and pixel size
Emacs is using, but glyphs missing from that font (like \"➤\") fall back
to whichever font each of Emacs and librsvg picks, and those can differ
in width.  See `agent-shell--svg-content-width' for the slack added.

For example, with \"Claude\" measuring 60 pixels and \"➤\" 15:

  (agent-shell--svg-text-width
   (dom-node \\='text \\='((x . \"79\"))
             (dom-node \\='tspan nil \"Claude\")
             (dom-node \\='tspan \\='((dx . \"8\")) \"➤\")))
  => 83"
  (seq-reduce (lambda (total child)
                (if (and (consp child) (eq (dom-tag child) 'tspan))
                    (+ total
                       (string-to-number (format "%s" (or (dom-attr child 'dx) 0)))
                       (string-pixel-width (or (car (dom-children child)) "")))
                  total))
              (dom-children node)
              0))

(defun agent-shell--svg-content-width (svg)
  "Return the pixel width SVG's text rows reach.

The widest row wins, each measured from its own `x' offset, so the result
is where the rightmost drawn text ends, plus slack.

Each tspan adds a `frame-char-width' of slack, since librsvg may render
fallback glyphs wider than `string-pixel-width' measured them, and that
error builds up along a row.

For example, with a 10 pixel `frame-char-width', an SVG whose top row
starts at x 79, measures 634 and has 7 tspans, and whose bottom row
starts at x 79, measures 168 and has 3 tspans, returns 783."
  (seq-reduce (lambda (widest node)
                (max widest (+ (string-to-number (format "%s" (dom-attr node 'x)))
                               (agent-shell--svg-text-width node)
                               (* (frame-char-width)
                                  (length (dom-by-tag node 'tspan))))))
              (dom-by-tag svg 'text)
              0))

(defun agent-shell--resize-header ()
  "Re-render the header when the width it was rendered at no longer applies.

The header image is sized to the window (see `agent-shell--header-width'),
so text too long for the window is clipped by the image itself.  Widening
the window, typically by deleting the one beside it, has to rebuild the
image or that clipping would persist in the wider window.

On `window-configuration-change-hook', so keep the common case, where the
width is unchanged, down to a comparison."
  (when (and (derived-mode-p 'agent-shell-mode)
             agent-shell--header-last-model
             (/= (map-elt agent-shell--header-last-model :width)
                 (agent-shell--header-width (current-buffer))))
    (agent-shell--update-header-and-mode-line)))

(cl-defun agent-shell--make-header-model (state &key position status key-hints menu-keys width)
  "Create a header model alist from STATE and the given header fields.
The model contains all inputs needed to render the header.  POSITION,
STATUS, KEY-HINTS and MENU-KEYS are as documented in
`agent-shell--make-header'.  WIDTH is the pixel width to render at,
defaulting to the frame width."
  `((:buffer-name . ,(map-nested-elt state '(:agent-config :buffer-name)))
    (:icon-name . ,(map-nested-elt state '(:agent-config :icon-name)))
    (:model-id . ,(map-nested-elt state '(:session :model-id)))
    (:model-name . ,(agent-shell-get-model-name state))
    (:thought-level-id . ,(agent-shell--current-thought-level-id state))
    (:thought-level-name . ,(agent-shell-get-thought-level-name state))
    (:mode-id . ,(map-nested-elt state '(:session :mode-id)))
    (:mode-name . ,(agent-shell-get-mode-name state))
    (:more-config-option-count . ,(length (agent-shell--more-config-options state)))
    (:project-name . ,(agent-shell--project-name))
    (:session-title . ,(agent-shell--session-title-indicator state))
    (:session-id . ,(agent-shell--session-id-indicator))
    (:width . ,(or width (frame-pixel-width)))
    (:font-height . ,(frame-char-height))
    (:font-family . ,(face-attribute 'default :family))
    (:font-size . ,(if-let* (((display-graphic-p))
                             (font (face-attribute 'default :font))
                             ((fontp font))
                             (size (font-get font :size))
                             ((> size 0)))
                       size
                     (frame-char-height)))
    (:background-mode . ,(frame-parameter nil 'background-mode))
    (:context-indicator . ,(agent-shell--context-usage-indicator))
    (:cost-indicator . ,(agent-shell--cost-indicator))
    (:goal-indicator . ,(agent-shell--goal-indicator (map-elt state :goal)))
    (:subagents-indicator . ,(agent-shell-subagents--header-indicator state))
    (:busy-indicator-frame . ,(agent-shell--busy-indicator-frame))
    (:position . ,position)
    (:status . ,status)
    (:key-hints . ,key-hints)
    (:menu-keys . ,menu-keys)))

(defun agent-shell--header-cache-key (model)
  "Generate a cache key from header MODEL.
Joins all values from the model alist."
  (mapconcat (lambda (pair) (format "%s" (cdr pair)))
             model "|"))

(cl-defun agent-shell--make-header (state &key position status key-hints menu-keys)
  "Return header text for current STATE.

STATE should contain :agent-config with :icon-name, :buffer-name, and
:session with :mode-id and :modes for displaying the current session mode.

POSITION: Optional string rendered before the project on the bottom line
\(e.g. \"1/3\").  Honors text-property face for foreground color.

STATUS: Optional string rendered at the end of the bottom line (e.g.
propertize \"Edit\" with `success' face).  Honors text-property face for
foreground color.

KEY-HINTS is a list of alists defining the key hint row to display, each with:
  :key         - Key string (e.g., \"n\")
  :description - Description to display (e.g., \"next hunk\")

MENU-KEYS is an alist mapping each clickable label to the key description
string shown in its help-echo tooltip, each with:
  :model         - Key that opens the model menu
  :mode          - Key that opens the session mode menu
  :thought-level - Key that opens the thought level menu"
  (unless state
    (error "STATE is required"))
  (agent-shell--render-header-model
   (agent-shell--make-header-model state :position position :status status
                                   :key-hints key-hints :menu-keys menu-keys)))

(defun agent-shell--svg-header-geometry (header-model)
  "Return pixel geometry for HEADER-MODEL's SVG header as an alist.

Layout is:

  +------+
  | icon | Top text line
  |      | Bottom text line
  +------+
  Key hints row (optional, last row)

For a 21px char height and 16px font, with no key hints:

  ((:char-height . 21)
   (:font-size . 16)
   (:image-height . 63)
   (:image-width . 63)
   (:text-height . 21)
   (:total-height . 79)
   (:icon-x . 6)
   (:icon-y . 8)
   (:icon-text-x . 79)
   (:icon-text-y . 31)
   (:key-hints-x . 6)
   (:key-hints-y . 79))"
  (let* ((char-height (map-elt header-model :font-height))
         (font-size (map-elt header-model :font-size))
         (has-key-hints (and (map-elt header-model :key-hints) t))
         (image-height (* 3 char-height))
         (text-height char-height)
         (top-padding-height (/ font-size 2))
         (bottom-padding-height (if has-key-hints
                                    (+ text-height top-padding-height)
                                  top-padding-height))
         ;; Match the natural inter-line stride between top and bottom
         ;; text rows so the key hints row sits the same vertical
         ;; distance below the bottom row.
         (row-spacing (if has-key-hints (- char-height font-size) 0))
         (icon-x 6))
    `((:char-height . ,char-height)
      (:font-size . ,font-size)
      (:image-height . ,image-height)
      (:image-width . ,image-height)
      (:text-height . ,text-height)
      (:total-height . ,(+ image-height row-spacing top-padding-height bottom-padding-height))
      (:icon-x . ,icon-x)
      (:icon-y . ,top-padding-height)
      (:icon-text-x . ,(+ icon-x image-height 10))
      (:icon-text-y . ,(+ top-padding-height char-height (/ (- char-height font-size) 2)))
      (:key-hints-x . ,icon-x)
      (:key-hints-y . ,(+ image-height font-size row-spacing)))))

(defun agent-shell--render-header-model (header-model)
  "Render HEADER-MODEL to a header string, caching the result.

HEADER-MODEL is an alist produced by `agent-shell--make-header-model',
holding every input needed to render, including the menu keys.

Rendering builds the whole propertized header string, including its
clickable menu keymaps, so it is expensive relative to a heartbeat tick.
The result is cached in `agent-shell--header-cache' keyed on the model.
During busy animation only the frame glyph varies, so ticks cycle through
a small fixed set of keys and become cache hits after the first animation
cycle.  The cache is cleared on every full header update (see
`agent-shell--update-header-and-mode-line'), which bounds its size and
keeps entries fresh."
  (unless (memq agent-shell-header-style '(none nil))
    (unless agent-shell--header-cache
      (setq agent-shell--header-cache (make-hash-table :test #'equal)))
    (let ((cache-key (agent-shell--header-cache-key header-model)))
      (or (map-elt agent-shell--header-cache cache-key)
          (let ((header (if (functionp agent-shell-header-style)
                            ;; A copy, so the function can't alter the
                            ;; cached last model.
                            (funcall agent-shell-header-style
                                     (copy-alist header-model))
                          (agent-shell--render-header-model-uncached header-model))))
            (map-put! agent-shell--header-cache cache-key header)
            header)))))

(defun agent-shell--header-menu-chunk (label face help binding menu)
  "Return LABEL propertized with FACE as a clickable header chunk.

HELP is the help-echo text, followed by BINDING's key description when
non-nil.  MENU is the keymap bound to `mouse-1'."
  (propertize label
              'font-lock-face face
              'help-echo (concat help (when binding
                                        (propertize binding 'face 'agent-shell-key-binding)))
              'mouse-face 'mode-line-highlight
              'local-map (let ((map (make-sparse-keymap)))
                           (define-key map [header-line down-mouse-1] #'ignore)
                           (define-key map [header-line mouse-1] menu)
                           map)))

(defun agent-shell--header-join (parts separator)
  "Join non-nil PARTS with SEPARATOR, or nil when no part is present.

  (agent-shell--header-join \\='(\"Sonnet 5\" nil \"29k/200k (15%)\") \" · \")
  ;; => \"Sonnet 5 · 29k/200k (15%)\""
  (when-let* ((present (delq nil parts)))
    (string-join present separator)))

(defun agent-shell--text-header (header-model)
  "Render HEADER-MODEL as a one-line text header.

Text headers are cut off at the window's right edge, so segments run from
the most to the least telling: position and status, agent, model, session
mode, project, session ID and finally the session title.  Reasoning
effort and context usage ride along with the model name, since all three
describe how the agent is thinking.  The busy indicator trails
everything, as it animates and must not shift the segments before it.

The session goal follows the model group, early enough to survive the
cut.

  (agent-shell--text-header
   \\='((:position . \"1/3\") (:status . \"Edit\")
     (:buffer-name . \"Claude Code\") (:model-name . \"Sonnet 5\")
     (:thought-level-name . \"think\") (:project-name . \"agent-shell\")
     (:session-title . \"Fix headers\")))
  ;; => \" 1/3 Edit ➤ Claude Code ➤ Sonnet 5 · think ➤ agent-shell ➤ Fix headers\""
  (concat " "
          (agent-shell--header-join
           (list
            (agent-shell--header-join (list (map-elt header-model :position)
                                            (map-elt header-model :status))
                                      " ")
            (when (map-elt header-model :buffer-name)
              (propertize (map-elt header-model :buffer-name)
                          'font-lock-face 'agent-shell-buffer-name))
            (agent-shell--header-join
             (list (when (map-elt header-model :model-name)
                     (agent-shell--header-menu-chunk
                      (map-elt header-model :model-name)
                      'agent-shell-model
                      "Open LLM model menu "
                      (map-nested-elt header-model '(:menu-keys :model))
                      (agent-shell--mode-line-model-menu)))
                   (when (map-elt header-model :thought-level-name)
                     (agent-shell--header-menu-chunk
                      (map-elt header-model :thought-level-name)
                      'agent-shell-thought-level
                      "Open thought level menu "
                      (map-nested-elt header-model '(:menu-keys :thought-level))
                      (agent-shell--mode-line-thought-level-menu)))
                   (map-elt header-model :context-indicator))
             " · ")
            (map-elt header-model :goal-indicator)
            (agent-shell--header-join
             (list (when (map-elt header-model :mode-name)
                     (agent-shell--header-menu-chunk
                      (map-elt header-model :mode-name)
                      'agent-shell-session-mode
                      "Open session mode menu "
                      (map-nested-elt header-model '(:menu-keys :mode))
                      (agent-shell--mode-line-mode-menu)))
                   (when (> (map-elt header-model :more-config-option-count 0) 0)
                     (agent-shell--header-menu-chunk
                      (format "(+%d)" (map-elt header-model :more-config-option-count))
                      'shadow
                      "Open more session options"
                      nil
                      (agent-shell--mode-line-more-menu))))
             " ")
            (when (map-elt header-model :project-name)
              (propertize (map-elt header-model :project-name)
                          'font-lock-face 'agent-shell-session-directory))
            (map-elt header-model :session-id)
            (map-elt header-model :cost-indicator)
            (map-elt header-model :subagents-indicator)
            (map-elt header-model :session-title))
           " ➤ ")
          (map-elt header-model :busy-indicator-frame)))

(defun agent-shell--render-header-model-uncached (header-model)
  "Render HEADER-MODEL to a header string without caching."
  (let ((key-hints (map-elt header-model :key-hints))
        (text-header (agent-shell--text-header header-model)))
    (pcase agent-shell-header-style
      ((or 'none (pred null)) nil)
      ('text text-header)
      ('graphical
       (if (and (display-images-p)
                (image-type-available-p 'svg))
           ;; +------+
           ;; | icon | Top text line
           ;; |      | Bottom text line
           ;; +------+
           ;; Key hints row (optional, last row)
           ;; Caching is handled by `agent-shell--render-header-model'.
           (let* ((geometry (agent-shell--svg-header-geometry header-model))
                  (char-height (map-elt geometry :char-height))
                  (font-size (map-elt geometry :font-size))
                  (font-family (map-elt header-model :font-family))
                  (image-height (map-elt geometry :image-height))
                  (image-width (map-elt geometry :image-width))
                  (text-height (map-elt geometry :text-height))
                  (total-height (map-elt geometry :total-height))
                  (icon-x (map-elt geometry :icon-x))
                  (icon-y (map-elt geometry :icon-y))
                  (icon-text-x (map-elt geometry :icon-text-x))
                  (icon-text-y (map-elt geometry :icon-text-y))
                  (key-hints-x (map-elt geometry :key-hints-x))
                  (key-hints-y (map-elt geometry :key-hints-y))
                  (svg (svg-create (map-elt header-model :width) total-height))
                  (icon-filename
                   (if (map-elt header-model :icon-name)
                       (agent-shell--fetch-agent-icon (map-elt header-model :icon-name))
                     (agent-shell--make-agent-fallback-icon (map-elt header-model :buffer-name) 100)))
                  (image-type (or (agent-shell--image-type-to-mime icon-filename)
                                  "image/png")))
             ;; Icon
             (when (and icon-filename image-type)
               (svg-embed svg icon-filename
                          image-type nil
                          :x icon-x :y icon-y :width image-width :height image-height))
             ;; Top text line
             (svg--append svg (let ((text-node (dom-node 'text
                                                         `((x . ,icon-text-x)
                                                           (y . ,icon-text-y)
                                                           (font-size . ,font-size)
                                                           (font-family . ,font-family)))))
                                ;; Agent name
                                (dom-append-child text-node
                                                  (dom-node 'tspan
                                                            `((fill . ,(agent-shell--svg-fill-color 'agent-shell-buffer-name)))
                                                            (map-elt header-model :buffer-name)))
                                ;; Model name (optional)
                                (when (map-elt header-model :model-name)
                                  ;; Add separator arrow
                                  (dom-append-child text-node
                                                    (dom-node 'tspan
                                                              `((fill . ,(agent-shell--svg-fill-color 'default))
                                                                (dx . "8"))
                                                              "➤"))
                                  ;; Add model name
                                  (dom-append-child text-node
                                                    (dom-node 'tspan
                                                              `((fill . ,(agent-shell--svg-fill-color 'agent-shell-model))
                                                                (dx . "8"))
                                                              (map-elt header-model :model-name))))
                                ;; Thought level (optional)
                                (when (map-elt header-model :thought-level-id)
                                  (dom-append-child text-node
                                                    (dom-node 'tspan
                                                              `((fill . ,(agent-shell--svg-fill-color 'default))
                                                                (dx . "8"))
                                                              "➤"))
                                  (dom-append-child text-node
                                                    (dom-node 'tspan
                                                              `((fill . ,(agent-shell--svg-fill-color 'agent-shell-thought-level))
                                                                (dx . "8"))
                                                              (map-elt header-model :thought-level-name))))
                                ;; Session mode (optional)
                                (when (map-elt header-model :mode-name)
                                  ;; Add separator arrow
                                  (dom-append-child text-node
                                                    (dom-node 'tspan
                                                              `((fill . ,(agent-shell--svg-fill-color 'default))
                                                                (dx . "8"))
                                                              "➤"))
                                  ;; Add session mode text
                                  (dom-append-child text-node
                                                    (dom-node 'tspan
                                                              `((fill . ,(agent-shell--svg-fill-color 'agent-shell-session-mode))
                                                                (dx . "8"))
                                                              (map-elt header-model :mode-name))))
                                (when (map-elt header-model :context-indicator)
                                  (when (> (length (map-elt header-model :context-indicator)) 1)
                                    ;; Add separator arrow
                                    (dom-append-child text-node
                                                      (dom-node 'tspan
                                                                `((fill . ,(agent-shell--svg-fill-color 'default))
                                                                  (dx . "8"))
                                                                "➤")))
                                  ;; Add context indicator
                                  (dom-append-child text-node
                                                    (dom-node 'tspan
                                                              `((fill . ,(agent-shell--svg-fill-color
                                                                          (or (get-text-property 0 'face (map-elt header-model :context-indicator))
                                                                              'default)))
                                                                (dx . "8"))
                                                              (format-mode-line (map-elt header-model :context-indicator)))))
                                ;; Session goal (optional)
                                (when (map-elt header-model :goal-indicator)
                                  (dom-append-child text-node
                                                    (dom-node 'tspan
                                                              `((fill . ,(agent-shell--svg-fill-color 'default))
                                                                (dx . "8"))
                                                              "➤"))
                                  (dom-append-child text-node
                                                    (dom-node 'tspan
                                                              `((fill . ,(agent-shell--svg-fill-color
                                                                          (or (get-text-property 0 'face (map-elt header-model :goal-indicator))
                                                                              'default)))
                                                                (dx . "8"))
                                                              ;; Only `%%' needs undoing, and unlike
                                                              ;; `format-mode-line' this works without a
                                                              ;; frame (it returns "" in batch).
                                                              (string-replace "%%" "%"
                                                                              (substring-no-properties
                                                                               (map-elt header-model :goal-indicator))))))
                                ;; Cost (optional)
                                (when (map-elt header-model :cost-indicator)
                                  (dom-append-child text-node
                                                    (dom-node 'tspan
                                                              `((fill . ,(agent-shell--svg-fill-color 'default))
                                                                (dx . "8"))
                                                              "➤"))
                                  (dom-append-child text-node
                                                    (dom-node 'tspan
                                                              `((fill . ,(agent-shell--svg-fill-color
                                                                          (or (get-text-property 0 'face (map-elt header-model :cost-indicator))
                                                                              'default)))
                                                                (dx . "8"))
                                                              (substring-no-properties (map-elt header-model :cost-indicator)))))
                                ;; Running subagents (optional)
                                (when (map-elt header-model :subagents-indicator)
                                  (dom-append-child text-node
                                                    (dom-node 'tspan
                                                              `((fill . ,(agent-shell--svg-fill-color 'default))
                                                                (dx . "8"))
                                                              "➤"))
                                  (dom-append-child text-node
                                                    (dom-node 'tspan
                                                              `((fill . ,(agent-shell--svg-fill-color
                                                                          'agent-shell-subagent-name))
                                                                (dx . "8"))
                                                              (substring-no-properties
                                                               (map-elt header-model :subagents-indicator)))))
                                text-node))
             ;; Bottom text line
             (svg--append svg (let ((text-node (dom-node 'text
                                                         `((x . ,icon-text-x)
                                                           (y . ,(+ icon-text-y text-height (- char-height font-size)))
                                                           (font-size . ,font-size)
                                                           (font-family . ,font-family)))))
                                ;; Position (optional, before project)
                                (when (map-elt header-model :position)
                                  (dom-append-child text-node
                                                    (dom-node 'tspan
                                                              `((fill . ,(agent-shell--svg-fill-color
                                                                          (or (get-text-property 0 'face (map-elt header-model :position))
                                                                              'default))))
                                                              (substring-no-properties (map-elt header-model :position))))
                                  (dom-append-child text-node
                                                    (dom-node 'tspan
                                                              `((fill . ,(agent-shell--svg-fill-color 'default))
                                                                (dx . "8"))
                                                              "➤")))
                                ;; Directory path
                                (dom-append-child text-node
                                                  (dom-node 'tspan
                                                            `((fill . ,(agent-shell--svg-fill-color 'agent-shell-session-directory))
                                                              ,@(when (map-elt header-model :position) '((dx . "8"))))
                                                            (map-elt header-model :project-name)))
                                ;; Session ID (optional)
                                (when (map-elt header-model :session-id)
                                  ;; Separator arrow (default foreground)
                                  (dom-append-child text-node
                                                    (dom-node 'tspan
                                                              `((fill . ,(agent-shell--svg-fill-color 'default))
                                                                (dx . "8"))
                                                              "➤"))
                                  ;; Session ID text
                                  (dom-append-child text-node
                                                    (dom-node 'tspan
                                                              `((fill . ,(agent-shell--svg-fill-color 'agent-shell-session-id))
                                                                (dx . "8"))
                                                              (substring-no-properties (map-elt header-model :session-id)))))
                                ;; Status (optional)
                                (when (map-elt header-model :status)
                                  (dom-append-child text-node
                                                    (dom-node 'tspan
                                                              `((fill . ,(agent-shell--svg-fill-color 'default))
                                                                (dx . "8"))
                                                              "➤"))
                                  (dom-append-child text-node
                                                    (dom-node 'tspan
                                                              `((fill . ,(agent-shell--svg-fill-color
                                                                          (or (get-text-property 0 'face (map-elt header-model :status))
                                                                              'default)))
                                                                (dx . "8"))
                                                              (substring-no-properties (map-elt header-model :status)))))
                                (when (map-elt header-model :busy-indicator-frame)
                                  (dom-append-child text-node
                                                    (dom-node 'tspan
                                                              `((fill . ,(agent-shell--svg-fill-color 'default))
                                                                (dx . "8"))
                                                              (map-elt header-model :busy-indicator-frame))))
                                text-node))
             ;; Key hints row (last row if key hints present)
             (when key-hints
               (svg--append svg (let ((text-node (dom-node 'text
                                                           `((x . ,key-hints-x)
                                                             (y . ,key-hints-y)
                                                             (font-size . ,font-size)
                                                           (font-family . ,font-family))))
                                      (first t))
                                  (dolist (hint key-hints)
                                    (when (map-elt hint :description)
                                      ;; Add key (XML-escape angle brackets)
                                      (dom-append-child text-node
                                                        (dom-node 'tspan
                                                                  `((fill . ,(agent-shell--svg-fill-color 'agent-shell-key-binding))
                                                                    ,@(unless first '((dx . "8"))))
                                                                  (replace-regexp-in-string
                                                                   "<" "&lt;"
                                                                   (replace-regexp-in-string
                                                                    ">" "&gt;"
                                                                    (map-elt hint :key)))))
                                      (setq first nil)
                                      ;; Add space and description
                                      (dom-append-child text-node
                                                        (dom-node 'tspan
                                                                  `((fill . ,(agent-shell--svg-fill-color 'font-lock-comment-face))
                                                                    (dx . "8"))
                                                                  (map-elt hint :description)))))
                                  text-node)))
             ;; Shrink the canvas to what was actually drawn.  Every
             ;; pixel of this image is redrawn on each beat of the busy
             ;; animation, so a frame-wide canvas pays to blit padding
             ;; nothing is drawn on.  Overshooting is harmless (the
             ;; padding is transparent); undershooting would clip text,
             ;; so the margin is generous.
             (dom-set-attribute svg 'width
                                (min (dom-attr svg 'width)
                                     (max (+ icon-x image-width 16)
                                          (+ (agent-shell--svg-content-width svg) 16))))
             (let ((result (propertize
                            (format " %s" (with-temp-buffer
                                            (insert-image (svg-image svg :scale 1))
                                            (buffer-string)))
                            'help-echo "Open settings menu"
                            'mouse-face 'mode-line-highlight
                            'local-map (let ((map (make-sparse-keymap)))
                                         (define-key map [header-line down-mouse-1] #'ignore)
                                         (define-key map [header-line mouse-1]
                                                     (agent-shell--mode-line-combined-menu))
                                         map))))
               result))
         text-header))
      (_ text-header))))

(defun agent-shell--image-type-to-mime (filename)
  "Convert image type from FILENAME to MIME type string.
Returns a MIME type like \"image/png\" or \"image/jpeg\"."
  (when-let* ((type (and (stringp filename)
                         (image-supported-file-p filename))))
    (pcase type
      ('svg "image/svg+xml")
      (_ (format "image/%s" type)))))

(cl-defun agent-shell--update-header-and-mode-line (&key cache-enabled)
  "Update header and mode line based on `agent-shell-header-style'.

With CACHE-ENABLED non-nil (used by heartbeat ticks), reuse the model
from the last full update and refresh only the animated busy frame,
avoiding a full rebuild.  With CACHE-ENABLED nil (a full update), rebuild
everything and clear the render cache."
  (unless (derived-mode-p 'agent-shell-mode)
    (error "Not in a shell"))
  ;; A full update means some non-animation input changed, so drop the
  ;; render cache.  This bounds its size to the animation's frame count
  ;; and keeps entries fresh.  Cached (busy tick) updates keep it.
  (unless cache-enabled
    (setq agent-shell--header-cache nil))
  (setq header-line-format
        (agent-shell--render-header-model
         (if (and cache-enabled agent-shell--header-last-model)
             (agent-shell--header-model-refresh-frame agent-shell--header-last-model)
           (setq agent-shell--header-last-model
                 (agent-shell--make-header-model
                  (agent-shell--state)
                  :width (agent-shell--header-width (current-buffer))
                  :menu-keys `((:model . ,(key-description (where-is-internal
                                                            'agent-shell-set-session-model
                                                            agent-shell-mode-map t)))
                               (:mode . ,(key-description (where-is-internal
                                                           'agent-shell-set-session-mode
                                                           agent-shell-mode-map t)))
                               (:thought-level . ,(key-description (where-is-internal
                                                                    'agent-shell-set-session-thought-level
                                                                    agent-shell-mode-map t)))))))))
  (unless (eq agent-shell-header-style 'graphical)
    (force-mode-line-update)))

(defun agent-shell--refresh-headers (&optional _event)
  "Rebuild the headers of the current shell and its viewport, if any.

Runs on `session-title-changed', so a custom `agent-shell-header-style'
function showing :session-title follows renames."
  (agent-shell--update-header-and-mode-line)
  (when-let* ((viewport-buffer (agent-shell-viewport--buffer
                                :shell-buffer (current-buffer)
                                :existing-only t)))
    (with-current-buffer viewport-buffer
      (agent-shell-viewport--update-header))))

(defun agent-shell--header-model-refresh-frame (model)
  "Return a copy of MODEL with its busy-indicator frame refreshed.
Copies so the cached MODEL is left untouched."
  (let ((copy (copy-alist model)))
    (map-put! copy :busy-indicator-frame (agent-shell--busy-indicator-frame))
    copy))

(defun agent-shell--image-extension-from-content-type ()
  "Return an image file extension for the response `Content-Type', or nil.

Point should be within the HTTP response headers of the current buffer.
Used to name a cached icon whose URL carries no file extension (e.g. a
GitHub avatar), so `image-supported-file-p' can recognize it later."
  (save-excursion
    (goto-char (point-min))
    (when (re-search-forward "^Content-Type:[ \t]*\\([^ \t\r\n;]+\\)" nil t)
      (pcase (downcase (match-string 1))
        ("image/png" "png")
        ("image/jpeg" "jpg")
        ("image/gif" "gif")
        ("image/svg+xml" "svg")
        ("image/webp" "webp")
        ((or "image/x-icon" "image/vnd.microsoft.icon") "ico")))))

(defun agent-shell--fetch-agent-icon (icon-name)
  "Download icon with ICON-NAME from LobeHub's static PNG package, if available.

Names can be found at https://www.npmjs.com/package/@lobehub/icons-static-png.

Icon names starting with https:// are downloaded directly from that location."
  (when icon-name
    (let* ((mode (if (eq (frame-parameter nil 'background-mode) 'dark) "dark" "light"))
           (is-url (string-prefix-p "https://" (downcase icon-name)))
           (url (if is-url
                    icon-name
                  (concat "https://unpkg.com/@lobehub/icons-static-png@latest/"
                          mode "/" icon-name)))
           (filename (if is-url
                         ;; For URLs, sanitize to create readable filename
                         ;; e.g., "https://opencode.ai/favicon.svg" -> "opencode.ai-favicon.svg"
                         (replace-regexp-in-string
                          "[/:]" "-"
                          (replace-regexp-in-string
                           "^https?://" ""
                           url))
                       ;; For lobe-icons names, use the original filename
                       (file-name-nondirectory url)))
           (cache-dir (agent-shell-cache-dir mode))
           ;; A URL without a recognizable image extension (e.g. a GitHub
           ;; avatar) is cached under a Content-Type-derived extension so
           ;; that `image-supported-file-p' can recognize it. Reuse such a
           ;; copy across calls by globbing for the extension we appended.
           (has-extension (seq-contains-p image-file-name-extensions
                                          (downcase (or (file-name-extension filename) ""))))
           (cache-path (if has-extension
                           (expand-file-name filename cache-dir)
                         (car (file-expand-wildcards
                               (expand-file-name (concat filename ".*")
                                                 cache-dir))))))
      (unless (and cache-path (file-exists-p cache-path))
        (let ((buffer (url-retrieve-synchronously url t t 5.0)))
          (when buffer
            (with-current-buffer buffer
              (goto-char (point-min))
              (if (re-search-forward "^HTTP/[0-9.]+ 200" nil t)
                  (progn
                    (setq cache-path
                          (expand-file-name
                           (if has-extension
                               filename
                             (concat filename
                                     (when-let* ((ext (agent-shell--image-extension-from-content-type)))
                                       (concat "." ext))))
                           cache-dir))
                    (re-search-forward "\r?\n\r?\n")
                    (let ((coding-system-for-write 'no-conversion))
                      (write-region (point) (point-max) cache-path)))
                (message "Icon fetch failed: %s" url)))
            (kill-buffer buffer))))
      (when (and cache-path (file-exists-p cache-path))
        cache-path))))

(defun agent-shell--make-agent-fallback-icon (icon-name width)
  "Create SVG icon with first character of ICON-NAME and WIDTH.
Return file path of the generated SVG."
  (when (and icon-name (not (string-empty-p icon-name)))
    (let* ((icon-text (char-to-string (string-to-char icon-name)))
           (mode (if (eq (frame-parameter nil 'background-mode) 'dark) "dark" "light"))
           (filename (format "%s-%s.svg" icon-name width))
           (cache-path (expand-file-name filename (agent-shell-cache-dir mode)))
           (font-size (* 0.7 width))
           (x (/ width 2))
           (y (/ width 2)))
      (unless (file-exists-p cache-path)
        (let ((svg (svg-create width width :stroke "white" :fill "black")))
          (svg-text svg icon-text
                    :x x :y y
                    :text-anchor "middle"
                    :dominant-baseline "central"
                    :font-weight "bold"
                    :font-size font-size
                    ;; :font-family "Monaco, Courier New, Courier, monospace"
                    :font-family (face-attribute 'default :family)
                    :fill (face-attribute 'default :foreground))
          (with-temp-buffer
            (let ((standard-output (current-buffer)))
              (svg-print svg))
            (write-region (point-min) (point-max) cache-path))))
      cache-path)))

(defun agent-shell-view-traffic ()
  "View agent shell traffic buffer."
  (declare (modes agent-shell-mode))
  (interactive)
  (unless (derived-mode-p 'agent-shell-mode)
    (error "Not in a shell"))
  (let ((traffic-buffer (acp-traffic-buffer :client (map-elt (agent-shell--state) :client))))
    (when (with-current-buffer traffic-buffer
            (= (buffer-size) 0))
      (error "No traffic logs available.  Try M-x agent-shell-toggle-logging?"))
    (pop-to-buffer traffic-buffer)))

(defun agent-shell-save-traffic ()
  "Save agent shell traffic to a .traffic file and reveal it in `dired'."
  (declare (modes agent-shell-mode))
  (interactive)
  (unless (derived-mode-p 'agent-shell-mode)
    (error "Not in a shell"))
  (when-let* ((shell-directory default-directory)
              (traffic-file
               (with-current-buffer (acp-traffic-buffer :client (map-elt (agent-shell--state) :client))
                 (when (= (buffer-size) 0)
                   (error "No traffic logs available.  Try M-x agent-shell-toggle-logging?"))
                 (let ((default-directory shell-directory))
                   (call-interactively #'acp-traffic-save-to))))
              ((file-exists-p traffic-file)))
    (dired-jump t traffic-file)))

(defun agent-shell-view-acp-logs ()
  "View agent shell ACP logs buffer."
  (declare (modes agent-shell-mode))
  (interactive)
  (unless (derived-mode-p 'agent-shell-mode)
    (error "Not in a shell"))
  (let ((logs-buffer (acp-logs-buffer :client (map-elt (agent-shell--state) :client))))
    (when (with-current-buffer logs-buffer
            (= (buffer-size) 0))
      (error "No traffic logs available.  Try M-x agent-shell-toggle-logging?"))
    (pop-to-buffer logs-buffer)))

(defun agent-shell--indent-string (n str)
  "Indent STR lines by N spaces."
  (mapconcat (lambda (line)
               (concat (make-string n ?\s) line))
             (split-string str "\n")
             "\n"))

(defun agent-shell--interpolate-gradient (colors progress)
  "Interpolate between gradient COLORS based on PROGRESS (0.0 to 1.0)."
  (let* ((segments (1- (length colors)))
         (segment-size (/ 1.0 segments))
         (segment (min (floor (/ progress segment-size)) (1- segments)))
         (local-progress (/ (- progress (* segment segment-size)) segment-size))
         (from-color (nth segment colors))
         (to-color (nth (1+ segment) colors)))
    (agent-shell--mix-colors from-color to-color local-progress)))

(defun agent-shell--mix-colors (color1 color2 ratio)
  "Mix two hex colors by RATIO (0.0 = COLOR1, 1.0 = COLOR2)."
  (let* ((r1 (string-to-number (substring color1 1 3) 16))
         (g1 (string-to-number (substring color1 3 5) 16))
         (b1 (string-to-number (substring color1 5 7) 16))
         (r2 (string-to-number (substring color2 1 3) 16))
         (g2 (string-to-number (substring color2 3 5) 16))
         (b2 (string-to-number (substring color2 5 7) 16))
         (r (round (+ (* r1 (- 1 ratio)) (* r2 ratio))))
         (g (round (+ (* g1 (- 1 ratio)) (* g2 ratio))))
         (b (round (+ (* b1 (- 1 ratio)) (* b2 ratio)))))
    (format "#%02x%02x%02x" r g b)))

(cl-defun agent-shell--make-missing-executable-error (&key executable install-instructions)
  "Return error message for missing EXECUTABLE.

INSTALL-INSTRUCTIONS is optional installation guidance.

When `default-directory' is remote, suggest `tramp-remote-path'
instead of `exec-path'.  For example, with `default-directory'
set to \"/ssh:host:/project/\" and EXECUTABLE \"agent\":

  Executable \"agent\" not found on host.  Do you need
  (add-to-list \\='tramp-remote-path \"/remote/path/to/consider/\")
  followed by M-x tramp-cleanup-connection?"
  (concat (if-let* ((host (file-remote-p default-directory 'host)))
              (format "Executable \"%s\" not found on %s.  Do you need (add-to-list 'tramp-remote-path \"/remote/path/to/consider/\") followed by M-x tramp-cleanup-connection?" executable host)
            (format "Executable \"%s\" not found.  Do you need (add-to-list 'exec-path \"another/path/to/consider/\")?" executable))
          (when install-instructions
            (concat "  " install-instructions))))

(defun agent-shell--preserving-display-override (function)
  "Return FUNCTION wrapped to display buffers as the current command would.

Displaying a shell is sometimes deferred to an event subscriber that
runs after the command that started the shell has finished.  By then
`display-buffer-override-next-command' (behind `other-window-prefix',
`same-window-prefix', etc.) has already removed its override from
`display-buffer-overriding-action', so the deferred display would
ignore the prefix.  Capture the override now and reinstate it around
FUNCTION."
  ;; Copy rather than capture the value: `display-buffer-override-next-command'
  ;; clears its override by mutating the same cons cell in place with `setcar'
  ;; (and `delq' on the list of actions), so a captured reference would be
  ;; emptied along with the global.
  (let ((overriding-action (copy-tree display-buffer-overriding-action)))
    (lambda (&rest args)
      (let ((display-buffer-overriding-action overriding-action))
        (apply function args)))))

(defun agent-shell--display-buffer (shell-buffer)
  "Toggle agent SHELL-BUFFER display."
  (if (get-buffer-window shell-buffer)
      (select-window (get-buffer-window shell-buffer))
    (select-window (display-buffer shell-buffer agent-shell-display-action))))

(defun agent-shell--state ()
  "Get shell state or fail in an incompatible buffer."
  (unless (derived-mode-p 'agent-shell-mode)
    (error "Processed outside shell: %s" major-mode))
  (unless agent-shell--state
    (error "No shell state available"))
  agent-shell--state)

;;; Events

(defvar agent-shell--subscription-counter 0
  "Counter for generating unique subscription tokens.")

(cl-defun agent-shell-subscribe-to (&key shell-buffer event on-event)
  "Subscribe to events in SHELL-BUFFER.

ON-EVENT is a function called with an event alist containing:
  :event - A symbol identifying the event

When EVENT is non-nil, only events matching that symbol are
dispatched.
When EVENT is nil, all events are dispatched.

Initialization events (emitted in order):
  `init-started'        - Initialization pipeline started
  `init-client'         - ACP client created
  `init-subscriptions'  - ACP event subscriptions registered
  `init-handshake'      - ACP initialize/handshake RPC completed
  `init-authenticate'   - ACP authentication completed (optional)
  `init-session'        - ACP session created
  `init-model'          - Default model set (optional)
  `init-session-mode'   - Default session mode set (optional)
  `init-config-options' - Default config options applied (optional)
  `session-list'        - Session list fetch initiated
  `session-prompt'      - About to prompt user for session selection
  `session-selected'    - Session chosen (new or existing)
    :data contains :session-id (nil when starting new)
  `session-selection-cancelled' - User cancelled session selection
  `init-finished'       - Initialization pipeline completed (once per
                          initialization, see `agent-shell-initialized-p')
  `prompt-ready'        - Shell prompt displayed and ready for input

Session events emitted for an ACP message also carry :meta in :data:
that message's `_meta' as received, or nil.  It is agent-specific and
not interpreted by the shell.  Like the rest of :data, it belongs to the
triggering message only (for `tool-call-update', the latest update
rather than the whole tool call).

Session events:
  `tool-call-update'      - Tool call started or updated
    :data contains :tool-call-id, :tool-call and :meta
  `config-option-update'  - ACP config option(s) changed
    :data contains :config-options (normalized list) and :meta
  `usage-update'          - Agent reported context window or cost usage
    :data contains :usage and :meta
  `auth-status-update'    - Agent reported its authentication state
    :data contains :auth-status (see `agent-shell--make-auth-status')
    and :meta
  `file-write'            - File written via fs/write_text_file
    :data contains :path, :content and :meta
  `permission-request'    - Permission prompt displayed to user
    :data contains :request-id, :tool-call-id, :tool-call and :meta
  `permission-response'   - Permission response sent
    :data contains :request-id, :tool-call-id, :option-id, :cancelled
  `agent-message-chunk'   - Agent streamed a chunk of message text
    :data contains :text-chunk (the raw text the agent emitted, nil for a
    non-text block such as an image) and :meta.  Emitted once per streamed
    chunk, so it may fire many times per turn; the shell neither renders
    nor accumulates the text.
  `turn-complete'         - Agent turn finished and prompt ready for input
    :data contains :stop-reason, :usage and :meta
  `session-title-changed' - Session title updated
    :data contains :title
  `status-changed'        - `agent-shell-status' changed
    :data contains :status


  `state-changed'         - The session or one of its children changed
    run state
    :data contains :id, :state (\"running\", \"requires_action\" or
    \"idle\", as ACP v2's `state_update' names them) and :stop-reason
    (for example \"end_turn\", nil when not reported).  :id is nil for
    the session itself, whose state only agents that declare one
    report (Claude Code and omp), and covers the turns it starts on
    its own too.  For a child it is \"subagent/ID\" or \"task/ID\",
    reported for every agent with subagents or async tasks.
  `vcs-state-changed'     - The agent's shell command changed git state
    :data contains :kind (\"commit\", \"push\", \"merge\", \"rebase\"
    or a newer kind), :branch (may be nil) and :cwd (the directory the
    command ran in).  Only agents that report it: Claude Code.
  `files-changed'         - The agent's file tools changed files this turn
    :data contains :paths (absolute, resolved with
    `agent-shell-path-resolver-function'), :complete and :truncated.
    Emitted once, just before `turn-complete'.  :complete is nil when
    other files may have changed too: Claude Code never counts its
    shell commands' changes, nor most of its subagents'.  Not emitted
    when no file changed or the agent could not tell.  Only agents
    that report it: Claude Code.
  `rate-limit-rejected'   - A subscription usage limit was reached
    :data contains :type (for example \"five_hour\", nil when not
    reported), :status, :utilization (0 to 1) and :resets-at (epoch
    seconds).  Emitted once per limit until it is allowed again.  Only
    agents that report it: Claude Code.
  `goal-changed'          - The session goal was set, cleared or changed
    status (for example to \"complete\" or \"blocked\")
    :data contains :goal and :previous-goal, each nil or an alist with
    :objective and :status, and maybe :iterations, :last-reason and
    :created-at (epoch milliseconds).  Not emitted for progress alone.
    Only agents that report it: Claude Code.
  `session-restored'      - Reloaded session fully replayed and settled
  `input-submitted'       - User submitted input to the agent
    :data contains :prompt (the text sent to the agent, with any
    truncated regions expanded).  Emitted for a prompt steered input also.
  `idle'                  - Agent idle for variable `agent-shell-idle-timeout'
    seconds :data contains :idle-event and :buffer

General events:
  `error'               - ACP request failed
    :data contains :code and :message
  `clean-up'            - Buffer being killed, resources cleaned up

Returns a subscription token for use with `agent-shell-unsubscribe'.

Example usage:

  ;; Subscribe to all events
  (agent-shell-subscribe-to
   :shell-buffer shell-buffer
   :on-event (lambda (event)
               (message \"event: %s\" (map-elt event :event))))

  ;; Subscribe to file writes
  (agent-shell-subscribe-to
   :shell-buffer shell-buffer
   :event \\='file-write
   :on-event (lambda (event)
               (let ((data (map-elt event :data)))
                 (message \"wrote: %s\" (map-elt data :path)))))

  ;; Read usage and agent-specific `_meta' (Claude's rate limit)
  (agent-shell-subscribe-to
   :shell-buffer shell-buffer
   :event \\='usage-update
   :on-event
     (lambda (event)
       (message \"context: %s/%s rate limit: %S\"
                (map-nested-elt event \\='(:data :usage :context-used))
                (map-nested-elt event \\='(:data :usage :context-size))
                (map-nested-elt event \\='(:data :meta _claude/rateLimit)))))

  ;; Unsubscribe
  (let ((token (agent-shell-subscribe-to
                :shell-buffer shell-buffer
                :on-event #\\='my-handler)))
    (agent-shell-unsubscribe :subscription token))

  ;; Get notified when agent is idle (skip if buffer is visible)
  (agent-shell-subscribe-to
   :shell-buffer shell-buffer
   :event \\='idle
   :on-event
     (lambda (event)
       (unless (get-buffer-window (map-nested-elt event \\='(:data :buffer)))
         (start-process \"notify\" nil \"notify-send\"
                        \"Agent Shell\" \"Agent waiting for input\"))))"
  (unless on-event
    (error "Missing required argument: :on-event"))
  (unless shell-buffer
    (error "Missing required argument: :shell-buffer"))
  (let ((token (cl-incf agent-shell--subscription-counter)))
    (with-current-buffer shell-buffer
      (let ((subscriptions (map-elt (agent-shell--state) :event-subscriptions)))
        (map-put! (agent-shell--state)
                  :event-subscriptions
                  (cons (list (cons :token token)
                              (cons :event event)
                              (cons :on-event on-event))
                        subscriptions))))
    token))

(cl-defun agent-shell-unsubscribe (&key subscription)
  "Remove event SUBSCRIPTION by token.

SUBSCRIPTION is a token returned by `agent-shell-subscribe-to'."
  (unless subscription
    (error "Missing required argument: :subscription"))
  (map-put! (agent-shell--state)
            :event-subscriptions
            (seq-remove (lambda (sub)
                          (equal (map-elt sub :token) subscription))
                        (map-elt (agent-shell--state) :event-subscriptions))))

(defvar agent-shell--system-sleep-load-attempted nil
  "Non-nil after attempting to load the optional `system-sleep' library.")

(defun agent-shell--system-sleep-available-p ()
  "Return non-nil when the optional `system-sleep' API is available.
Attempt to load the library at most once when its API is not already defined."
  (or (fboundp 'system-sleep-block-sleep)
      (unless agent-shell--system-sleep-load-attempted
        (setq agent-shell--system-sleep-load-attempted t)
        (require 'system-sleep nil t)
        (fboundp 'system-sleep-block-sleep))))

(defun agent-shell--inhibit-sleep (state)
  "Block system idle sleep for STATE's shell if so configured.

No-op unless `agent-shell-inhibit-system-sleep' is non-nil and the
`system-sleep' library (Emacs 31.1+) is available.  The block is
recorded in STATE and released by `agent-shell--uninhibit-sleep'."
  ;; Block system idle sleep but allow the display to blank.
  (when-let* ((agent-shell-inhibit-system-sleep)
              ((not (map-elt state :sleep-token)))
              ((agent-shell--system-sleep-available-p)))
    ;; `system-sleep-block-sleep' talks to logind over D-Bus, which can fail
    ;; (e.g. "Permission denied" under WSL where no logind session exists).
    ;; Degrade gracefully instead of letting the error break event dispatch.
    ;; Report the failure so the user can set `agent-shell-inhibit-system-sleep'
    ;; to nil to opt out.
    (condition-case err
        (let ((token (system-sleep-block-sleep "agent-shell (agent busy)" t)))
          (cond
           ((consp token)
            (map-put! state :sleep-token token))
           ;; Some failures (e.g. logind requiring interactive polkit
           ;; authorization) don't signal.  `system-sleep' warns instead
           ;; and returns `warn''s t, which isn't a token to release later.
           (token
            (message "Sleep inhibit unavailable.  Set `agent-shell-inhibit-system-sleep' to nil to disable."))))
      (error
       (message "Sleep inhibit unavailable (%s).  Set `agent-shell-inhibit-system-sleep' to nil to disable."
                (error-message-string err))))))

(defun agent-shell--uninhibit-sleep (state)
  "Release any system sleep block held by STATE's shell."
  (when-let* ((token (map-elt state :sleep-token))
              ((fboundp 'system-sleep-unblock-sleep)))
    (system-sleep-unblock-sleep token)
    (map-put! state :sleep-token nil)))

(defun agent-shell--sync-system-sleep (state)
  "Block or release system sleep to match STATE's shell status.
Blocks only while `agent-shell-status' is `busy' (the agent is actively
processing).  Releases otherwise, including when `blocked' (waiting on a
permission response), since that is waiting on user input rather than
work in progress."
  (when-let* ((buffer (map-elt state :buffer))
              ((buffer-live-p buffer)))
    ;; `agent-shell-status' errors when BUFFER is not a live shell (e.g. a
    ;; killed buffer during teardown).  Treat that as no work in progress
    ;; and release rather than propagating out of event dispatch.
    (if (eq (ignore-errors (agent-shell-status :shell-buffer buffer)) 'busy)
        (agent-shell--inhibit-sleep state)
      (agent-shell--uninhibit-sleep state))))

(cl-defun agent-shell--emit-event (&key event data)
  "Emit an EVENT to matching subscribers.
EVENT is a symbol identifying the event.
DATA is an optional alist of event-specific data."
  (let ((state (agent-shell--state))
        (event-alist (list (cons :event event))))
    (when data
      (push (cons :data data) event-alist))
    ;; Keep the system awake while the agent is working.  `error' and
    ;; `clean-up' are emitted before the shell clears its busy state, so
    ;; release explicitly rather than reading a stale status.
    (pcase event
      ((or 'error 'clean-up) (agent-shell--uninhibit-sleep state))
      (_ (agent-shell--sync-system-sleep state)))
    (dolist (sub (map-elt state :event-subscriptions))
      (when (and (buffer-live-p (map-elt state :buffer))
                 (or (not (map-elt sub :event))
                     (eq (map-elt sub :event) event)))
        (with-current-buffer (map-elt state :buffer)
          (condition-case err
              (funcall (map-elt sub :on-event) event-alist)
            (error
             (message "agent-shell: subscriber for %s errored: %S" event err))))))))

(cl-defun agent-shell--start-idle-timer (&key event data)
  "Start the idle timer for EVENT with DATA.
Cancels any existing idle timer first.  After
variable `agent-shell-idle-timeout' seconds, emits an `idle' event with
the original EVENT as :idle-event."
  (agent-shell--cancel-idle-timer)
  (when-let* ((buffer (map-elt (agent-shell--state) :buffer)))
    (map-put! (agent-shell--state) :idle-timer
              (run-at-time (agent-shell-idle-timeout :event event) nil
                           (lambda ()
                             (when (buffer-live-p buffer)
                               (with-current-buffer buffer
                                 (map-put! (agent-shell--state) :idle-timer nil)
                                 (agent-shell--emit-event
                                  :event 'idle
                                  :data (append (list (cons :idle-event event)
                                                      (cons :buffer buffer))
                                                data)))))))))

(defun agent-shell--cancel-idle-timer ()
  "Cancel any pending idle timer."
  (when-let* ((timer (map-elt (agent-shell--state) :idle-timer))
              ((timerp timer)))
    (cancel-timer timer))
  (map-put! (agent-shell--state) :idle-timer nil))

;;; Initialization

(defun agent-shell--resolve-client-environment-variables ()
  "Resolve the deferred environment variables of the shell's client.

Resolving here, rather than in the client maker, calls each deferred
value once per agent start.  `agent-shell--start' also calls the client
maker to validate the agent's executable, and secrets must not be
looked up (or prompted for) on those calls.

Values that fail to resolve are left out of the agent's environment and
reported in a warning above the prompt."
  (when-let* ((client (map-elt (agent-shell--state) :client))
              ((map-contains-key client :environment-variables)))
    (let* ((failures nil)
           (resolved (agent-shell--resolve-environment-variables
                      :environment-variables (map-elt client :environment-variables)
                      :on-failure (lambda (failure)
                                    (push (format "%s: %s"
                                                  (map-elt failure :name)
                                                  (map-elt failure :message))
                                          failures)))))
      (map-put! client :environment-variables resolved)
      (when failures
        (agent-shell--update-bootstrapping-fragment
         :state (agent-shell--state)
         :block-id "environment-unresolved"
         :body (agent-shell--make-boxed-message
                :text (format "Warning: Could not resolve environment variables (omitted):

%s" (string-join (nreverse failures) "\n"))))))))

(defun agent-shell--air-capabilities-meta (&rest capabilities)
  "Build the AIR `_meta' payload for the initialize request's `clientCapabilities'.

CAPABILITIES is a list of capability name strings (e.g. \"asyncTasks\").
This is claude-agent-acp's JetBrains AIR extension format
(`_meta.jetbrains.air.capabilities'), for capabilities that have no
canonical ACP `clientCapabilities' field yet.  Nest the result inside
`clientCapabilities': that is where agents read it (claude-agent-acp,
codex-acp), while a request-level `_meta' goes unnoticed.  Agents that
don't implement the extension ignore the unrecognized `_meta' key."
  (list (cons 'jetbrains
              (list (cons 'air
                          (list (cons 'version 1)
                                (cons 'capabilities (vconcat capabilities))))))))

(defun agent-shell--air-client-capabilities-meta ()
  "Return the AIR `_meta' naming every extension feature this client renders.

The agent gates each feature on the client naming it here: background
tasks on \"asyncTasks\", the ordered, bounded `session/list' on
\"sessionIndex\", and retry warnings and typed turn failures on
\"sessionFailure\" (see `agent-shell--render-session-failure'), edits as
Git patches with real line numbers on \"diffPatch\" (see
`agent-shell--diff-patch-items'), named model and effort
recommendations on \"recommendedValue\", the files a turn changed on
\"agentFileChangeReport\" (see `agent-shell--with-file-change-request')
and refusing a session another process writes on \"sessionWriterGuard\"
(see `agent-shell--session-held-p').  A feature rendered but not named
is dead code, since the agent never sends its notifications; a feature
named but not rendered leaves its notifications unhandled.  Keep this list and what
`agent-shell--dispatch-notification' handles in step.

Leave out \"nativeSubagentSessions\": naming it makes claude-agent-acp
send AIR's older subagent draft, which this client does not render,
instead of the subagents RFD.

Unlike the others, the agent answers \"sessionIndex\" by advertising it
back (see `agent-shell--air-capability-advertised-p'), and only then
accepts the list options of `agent-shell--make-session-list-request'.
\"sessionRewind\" is answered the same way, and enables
`_session/rewind' and the `rewind' capability of the session cursors
`agent-shell-edit-prompt-at-point' acts at."
  (agent-shell--air-capabilities-meta
   "asyncTasks" "sessionIndex" "sessionFailure" "sessionRewind"
   "diffPatch" "recommendedValue" "agentFileChangeReport" "sessionWriterGuard"))

(defun agent-shell--air-extension-supported-p (acp-response)
  "Return non-nil when ACP-RESPONSE's agent implements the AIR extension.

ACP-RESPONSE is an `initialize' response.  The agent advertises the
extension as a version and capability list under the response's
top-level `_meta.jetbrains.air', a sibling of `agentCapabilities'.

Read rather than assumed, because the extension is one vendor's: an
agent that never advertised it ignores AIR `_meta' on the requests we
send, which turns a feature riding one into a silent no-op."
  (and (map-nested-elt acp-response '(_meta jetbrains air version)) t))

(defun agent-shell--air-capability-advertised-p (acp-response capability)
  "Return t when ACP-RESPONSE's agent advertises AIR CAPABILITY, else nil.

ACP-RESPONSE is an `initialize' response; CAPABILITY is a capability
name string.  The agent lists its capabilities as an array under the
response's top-level `_meta.jetbrains.air.capabilities'.

  (agent-shell--air-capability-advertised-p
   \='((_meta (jetbrains (air (version . 1)
                             (capabilities . [\"sessionIndex\"])))))
   \"sessionIndex\")
  ;; => t"
  (and (seq-contains-p (map-nested-elt acp-response
                                       '(_meta jetbrains air capabilities))
                       capability)
       t))

(cl-defun agent-shell--initialize-client ()
  "Initialize ACP client."
  (agent-shell--update-bootstrapping-fragment
   :state (agent-shell--state)
   :block-id "starting"
   :label-left (format "%s %s"
                       (agent-shell--make-status-kind-label :status "in_progress")
                       (propertize "Starting agent" 'font-lock-face 'agent-shell-section-heading))
   :body "Creating client..."
   :create-new t)
  (if (map-elt (agent-shell--state) :client-maker)
      (progn
        (map-put! (agent-shell--state)
                  :client (funcall (map-elt agent-shell--state :client-maker)
                                   (map-elt agent-shell--state :buffer)))
        (agent-shell--resolve-client-environment-variables)
        (agent-shell--emit-event :event 'init-client)
        t)
    (agent-shell--update-fragment
     :state (agent-shell--state)
     :block-id "bootstrap-misconfigured"
     :label-left (propertize "Cannot start agent"
                             'font-lock-face 'agent-shell-section-heading)
     :body "No :client-maker found"
     :create-new t)
    (agent-shell--finish-output :config shell-maker--config
                               :success nil)
    nil))

(cl-defun agent-shell--initialize-subscriptions ()
  "Initialize ACP client subscriptions."
  (agent-shell--update-bootstrapping-fragment
   :state agent-shell--state
   :block-id "starting"
   :label-left (format "%s %s"
                       (agent-shell--make-status-kind-label :status "in_progress")
                       (propertize "Starting agent" 'font-lock-face 'agent-shell-section-heading))
   :body "\n\nSubscribing..."
   :append t)
  (if (map-elt agent-shell--state :client)
      (progn
        (agent-shell--subscribe-to-client-events :state agent-shell--state)
        (agent-shell--emit-event :event 'init-subscriptions)
        t)
    (agent-shell--update-fragment
     :state (agent-shell--state)
     :block-id "bootstrap-misconfigured"
     :label-left (propertize "Cannot start agent"
                             'font-lock-face 'agent-shell-section-heading)
     :body "No :client found"
     :create-new t)
    (agent-shell--finish-output :config shell-maker--config
                               :success nil)
    nil))

(cl-defun agent-shell--send-request (&key state client request buffer on-success on-failure sync)
  "Send ACP REQUEST, tracking it in STATE via :active-requests.

Wraps `acp-send-request' so that REQUEST is pushed to
:active-requests while in-flight and removed on success or failure.

CLIENT, REQUEST, BUFFER, ON-SUCCESS, ON-FAILURE, and SYNC are passed
through to `acp-send-request'."
  (agent-shell--ensure-state-key state :active-requests)
  (let ((remove-request
         (lambda ()
           (map-put! state :active-requests
                     (seq-remove (lambda (r)
                                   (equal r request))
                                 (map-elt state :active-requests))))))
    (map-put! state :active-requests
              (cons request (map-elt state :active-requests)))
    ;; A request that never went out must not stay listed as in flight, or
    ;; the shell reads as busy for the rest of the session.
    (condition-case err
        (acp-send-request
         :client client
         :request request
         :buffer buffer
         :on-success (lambda (acp-response)
                       (funcall remove-request)
                       (when on-success
                         (funcall on-success acp-response)))
         :on-failure (lambda (acp-error raw-message)
                       (funcall remove-request)
                       (when on-failure
                         (funcall on-failure acp-error raw-message)))
         :sync sync)
      (error
       (funcall remove-request)
       (signal (car err) (cdr err))))))

(defun agent-shell--session-capability-advertised-p (acp-response capability)
  "Return t if ACP-RESPONSE to `initialize' advertises session CAPABILITY.

CAPABILITY is a key of `sessionCapabilities', such as `list' or
`delete'.  Agents put `sessionCapabilities' at the top of the response
or under `agentCapabilities'.

  (agent-shell--session-capability-advertised-p
   \='((agentCapabilities (sessionCapabilities (delete)))) \='delete)
  ;; => t"
  (let ((acp-session-capabilities (or (map-elt acp-response 'sessionCapabilities)
                                      (map-nested-elt acp-response '(agentCapabilities sessionCapabilities)))))
    (and (listp acp-session-capabilities)
         (assq capability acp-session-capabilities)
         t)))

(cl-defun agent-shell--initiate-handshake (&key shell-buffer on-initiated)
  "Initiate ACP handshake with SHELL-BUFFER.

Must provide ON-INITIATED (lambda ())."
  (unless on-initiated
    (error "Missing required argument: :on-initiated"))
  (with-current-buffer (map-elt agent-shell--state :buffer)
    (agent-shell--update-bootstrapping-fragment
     :state agent-shell--state
     :block-id "starting"
     :body "\n\nInitializing..."
     :append t))
  (agent-shell--send-request
   :state agent-shell--state
   :client (map-elt agent-shell--state :client)
   :request (acp-make-initialize-request
             :protocol-version 1
             :client-info `((name . "agent-shell")
                            (title . "Emacs Agent Shell")
                            (version . ,agent-shell--version))
             :read-text-file-capability agent-shell-text-file-capabilities
             :write-text-file-capability agent-shell-text-file-capabilities
             :elicitation-form-capability t
             :session-cursors-capability t
             :elicitation-url-capability t
             ;; Vendor extensions are advertised per agent rather than from
             ;; here: the `jetbrains.air' namespace is one vendor's, and a
             ;; shared handshake would send every vendor's keys to every
             ;; agent with no way for one config to opt out.  The payload
             ;; rides inside `clientCapabilities' because that is where
             ;; agents read it (claude-agent-acp, codex-acp): a request-level
             ;; `_meta' goes unnoticed and every gated feature silently
             ;; falls back.  `subagents' is the subagents RFD's client
             ;; capability (agent-client-protocol#1992), also per agent:
             ;; claude-agent-acp answers it with `subagent_update' and
             ;; `session_message' unless the AIR `_meta' names
             ;; "nativeSubagentSessions", and so does codex-acp from 2.4.0
             ;; on, unless the AIR `_meta' is there at all: that gets its
             ;; older `subagent_spawned' draft, which this client does not
             ;; render.  Unknown capabilities and `_meta' keys are
             ;; ignored per the ACP spec.
             :client-capabilities (append (map-nested-elt
                                           agent-shell--state
                                           '(:agent-config :client-capabilities))
                                         (when-let* ((air-meta (map-nested-elt
                                                                agent-shell--state
                                                                '(:agent-config :initialize-meta))))
                                           `((_meta . ,air-meta)))))
   :on-success (lambda (acp-response)
                 (with-current-buffer shell-buffer
                   (map-put! agent-shell--state :supports-session-list
                             (agent-shell--session-capability-advertised-p acp-response 'list))
                   (map-put! agent-shell--state :supports-session-resume
                             (agent-shell--session-capability-advertised-p acp-response 'resume))
                   (map-put! agent-shell--state :supports-session-fork
                             (agent-shell--session-capability-advertised-p acp-response 'fork))
                   (map-put! agent-shell--state :supports-session-set-title
                             (agent-shell--session-capability-advertised-p acp-response 'title))
                   (map-put! agent-shell--state :supports-session-delete
                             (agent-shell--session-capability-advertised-p acp-response 'delete))
                   (map-put! agent-shell--state :supports-system-prompt
                             (agent-shell--session-capability-advertised-p acp-response 'systemPrompt))
                   (when-let* ((warning (agent-shell--ignored-system-prompt-warning)))
                     (message "%s" warning))
                   ;; TODO: Use `map-put!' after 2027-06-23 (state made
                   ;; before these keys existed lacks them).
                   (setf (map-elt agent-shell--state :supports-additional-directories)
                         (agent-shell--session-capability-advertised-p
                          acp-response 'additionalDirectories))
                   (setf (map-elt agent-shell--state :supports-file-change-report)
                         (agent-shell--air-capability-advertised-p
                          acp-response "agentFileChangeReport"))
                   (when (and agent-shell-additional-directories
                              (not (map-elt agent-shell--state :supports-additional-directories)))
                     (message "%s does not support additional directories, ignoring `agent-shell-additional-directories'"
                              (map-nested-elt agent-shell--state '(:agent-config :mode-line-name))))
                   ;; Save prompt capabilities from agent, converting to internal symbols
                   (when-let* ((prompt-capabilities
                                (map-nested-elt acp-response '(agentCapabilities promptCapabilities))))
                     (map-put! agent-shell--state :prompt-capabilities
                               (list (cons :image (map-elt prompt-capabilities 'image))
                                     (cons :embedded-context (map-elt prompt-capabilities 'embeddedContext)))))
                   ;; Save available modes from agent, converting to internal symbols
                   (when-let* ((modes (map-elt acp-response 'modes)))
                     (map-put! agent-shell--state :available-modes
                               (list (cons :current-mode-id (map-elt modes 'currentModeId))
                                     (cons :modes (mapcar (lambda (mode)
                                                            `((:id . ,(map-elt mode 'id))
                                                              (:name . ,(map-elt mode 'name))
                                                              (:description . ,(map-elt mode 'description))))
                                                          (map-elt modes 'availableModes))))))
                   ;; Steering is an extension, so it is advertised in the
                   ;; response's top-level `_meta' rather than in
                   ;; `agentCapabilities'.  See `agent-shell-steering-supported-p'.
                   (map-put! agent-shell--state :supports-steering
                             (eq (map-nested-elt acp-response '(_meta steering supported)) t))
                   (map-put! agent-shell--state :supports-auto-review
                             (agent-shell-antigravity--auto-review-advertised-p acp-response))
                   ;; A fork point rides the AIR extension's `_meta', so an
                   ;; agent that never advertised the extension ignores it and
                   ;; forks the latest turn instead.  See
                   ;; `agent-shell--air-extension-supported-p'.  The advert
                   ;; only counts when this client sent AIR `_meta' too: an
                   ;; agent can advertise AIR to every client yet honor a fork
                   ;; point only for one that named the extension, as current
                   ;; omp does.  Older omp builds advertised AIR but ignored
                   ;; fork points even then, which this cannot tell apart.
                   (map-put! agent-shell--state :supports-fork-point
                             (and (map-nested-elt agent-shell--state
                                                  '(:agent-config :initialize-meta))
                                  (agent-shell--air-extension-supported-p acp-response)))
                   ;; Advertised only to a client that named it in
                   ;; `agent-shell--air-client-capabilities-meta'.
                   (map-put! agent-shell--state :supports-session-index
                             (agent-shell--air-capability-advertised-p
                              acp-response "sessionIndex"))
                   (map-put! agent-shell--state :supports-session-batch-get
                             (agent-shell--air-capability-advertised-p
                              acp-response "sessionBatchGet"))
                   (map-put! agent-shell--state :supports-session-rewind
                             (agent-shell--air-capability-advertised-p
                              acp-response "sessionRewind"))
                   ;; Advertised to any client that sent AIR `_meta'.
                   (map-put! agent-shell--state :goal-capability
                             (agent-shell--goal-capability acp-response))
                   (when-let* ((agent-capabilities (map-elt acp-response 'agentCapabilities)))
                     (map-put! agent-shell--state :supports-session-load
                               (eq (map-elt agent-capabilities 'loadSession) t))
                     (agent-shell--update-bootstrapping-fragment
                      :state agent-shell--state
                      :block-id "agent_capabilities"
                      :label-left (propertize "Agent capabilities" 'font-lock-face 'agent-shell-section-heading)
                      ;; Listed alongside the spec capabilities because that is
                      ;; what it is to a reader of this block, even though the
                      ;; wire carries it elsewhere.
                      :body (agent-shell--format-agent-capabilities
                             (append agent-capabilities
                                     (when (map-elt agent-shell--state :supports-steering)
                                       '((steering . t)))
                                     (when (map-elt agent-shell--state :supports-auto-review)
                                       '((autoReview . t)))))))
                   (agent-shell--emit-event :event 'init-handshake))
                 (funcall on-initiated))
   :on-failure (agent-shell--make-bootstrap-failure-handler
                :state agent-shell--state
                :shell-buffer shell-buffer
                :failure "Couldn't initialize agent")))

(cl-defun agent-shell--authenticate (&key shell-buffer on-authenticated)
  "Initiate ACP authentication with SHELL-BUFFER.

Must provide ON-AUTHENTICATED (lambda ())."
  (with-current-buffer (map-elt agent-shell--state :buffer)
    (agent-shell--update-bootstrapping-fragment
     :state (agent-shell--state)
     :block-id "starting"
     :body "\n\nAuthenticating..."
     :append t))
  (if (map-elt (agent-shell--state) :authenticate-request-maker)
      (agent-shell--send-request
       :state (agent-shell--state)
       :client (map-elt (agent-shell--state) :client)
       :request (funcall (map-elt agent-shell--state :authenticate-request-maker))
       :on-success (lambda (_acp-response)
                     ;; TODO: More to be handled?
                     (with-current-buffer shell-buffer
                       (agent-shell--emit-event :event 'init-authenticate))
                     (funcall on-authenticated))
       :on-failure (agent-shell--make-bootstrap-failure-handler
                    :state (agent-shell--state)
                    :shell-buffer shell-buffer
                    :failure "Couldn't authenticate"))
    (agent-shell--update-fragment
     :state (agent-shell--state)
     :block-id "bootstrap-misconfigured"
     :label-left (propertize "Cannot start agent"
                             'font-lock-face 'agent-shell-section-heading)
     :body "No :authenticate-request-maker"
     :create-new t)
    (agent-shell--finish-output :config shell-maker--config
                               :success nil)))

(cl-defun agent-shell--set-session-config-option (&key config-id value on-success on-failure)
  "Set session config option CONFIG-ID to VALUE.
Call ON-SUCCESS after state is updated from the response, or ON-FAILURE
on error."
  (agent-shell--send-request
   :state (agent-shell--state)
   :client (map-elt (agent-shell--state) :client)
   :request (acp-make-session-set-config-option-request
             :session-id (map-nested-elt (agent-shell--state) '(:session :id))
             :config-id config-id
             :value value)
   :buffer (current-buffer)
   :on-success (lambda (acp-response)
                 (if (map-elt acp-response 'configOptions)
                     (agent-shell--save-config-options
                      :state (agent-shell--state)
                      :acp-config-options (map-elt acp-response 'configOptions))
                   (agent-shell--config-option-set-value
                    :state (agent-shell--state)
                    :config-id config-id
                    :value value))
                 (agent-shell--update-header-and-mode-line)
                 (agent-shell--emit-event
                  :event 'config-option-update
                  :data (list (cons :config-options
                                    (agent-shell--config-options (agent-shell--state)))
                              (cons :meta (map-elt acp-response '_meta))))
                 (when on-success
                   (funcall on-success)))
   :on-failure (or on-failure
                   (lambda (acp-error _raw-message)
                     (message "Failed to change config option: %s" acp-error)))))

(cl-defun agent-shell--config-option-set-model-id (&key model-id on-success on-failure)
  "Set current model to MODEL-ID.
Call ON-SUCCESS on success, or ON-FAILURE on error."
  (if-let* ((model-option (agent-shell--config-option-by-category (agent-shell--state) "model")))
      (agent-shell--set-session-config-option
       :config-id (map-elt model-option :id)
       :value model-id
       :on-success (lambda ()
                     (message "Model: %s"
                              (agent-shell--config-option-value-name model-option model-id))
                     (when on-success
                       (funcall on-success)))
       :on-failure on-failure)
    (agent-shell--send-request
     :state (agent-shell--state)
     :client (map-elt (agent-shell--state) :client)
     :request (acp-make-session-set-model-request
               :session-id (map-nested-elt (agent-shell--state) '(:session :id))
               :model-id model-id)
     :buffer (current-buffer)
     :on-success (lambda (_acp-response)
                   (let ((updated-session (map-elt (agent-shell--state) :session)))
                     (map-put! updated-session :model-id model-id)
                     (map-put! (agent-shell--state) :session updated-session))
                   (message "Model: %s"
                            (or (map-elt (seq-find (lambda (model)
                                                     (string= (map-elt model :model-id) model-id))
                                                   (map-nested-elt (agent-shell--state) '(:session :models)))
                                         :name)
                                model-id))
                   (agent-shell--update-header-and-mode-line)
                   (when on-success
                     (funcall on-success)))
     :on-failure (or on-failure
                     (lambda (acp-error _raw-message)
                       (message "Failed to change model: %s" acp-error))))))

(cl-defun agent-shell--config-option-set-mode-id (&key mode-id on-success on-failure)
  "Set current session mode to MODE-ID.
Call ON-SUCCESS on success, or ON-FAILURE on error."
  (if-let* ((mode-option (agent-shell--config-option-by-category (agent-shell--state) "mode")))
      (agent-shell--set-session-config-option
       :config-id (map-elt mode-option :id)
       :value mode-id
       :on-success (lambda ()
                     (message "Session mode: %s"
                              (agent-shell--config-option-value-name mode-option mode-id))
                     (when on-success
                       (funcall on-success)))
       :on-failure on-failure)
    (agent-shell--send-request
     :state (agent-shell--state)
     :client (map-elt (agent-shell--state) :client)
     :request (acp-make-session-set-mode-request
               :session-id (map-nested-elt (agent-shell--state) '(:session :id))
               :mode-id mode-id)
     :buffer (current-buffer)
     :on-success (lambda (_acp-response)
                   (let ((updated-session (map-elt (agent-shell--state) :session)))
                     (map-put! updated-session :mode-id mode-id)
                     (map-put! (agent-shell--state) :session updated-session))
                   (message "Session mode: %s"
                            (or (agent-shell--resolve-session-mode-name
                                 mode-id
                                 (agent-shell--get-available-modes (agent-shell--state)))
                                mode-id))
                   (agent-shell--update-header-and-mode-line)
                   (when on-success
                     (funcall on-success)))
     :on-failure (or on-failure
                     (lambda (acp-error _raw-message)
                       (message "Failed to change session mode: %s" acp-error))))))

(cl-defun agent-shell--config-option-set-thought-level-id (&key thought-level-id on-success on-failure)
  "Set current thought level to THOUGHT-LEVEL-ID.
Call ON-SUCCESS on success, or ON-FAILURE on error."
  (if-let* ((option (agent-shell--config-option-by-category (agent-shell--state) "thought_level")))
      (agent-shell--set-session-config-option
       :config-id (map-elt option :id)
       :value thought-level-id
       :on-success (lambda ()
                     (message "Thought level: %s"
                              (agent-shell--config-option-value-name option thought-level-id))
                     (when on-success
                       (funcall on-success)))
       :on-failure on-failure)
    ;; In contrast to model and mode, there is no dedicated request type to change the
    ;; thought level, so it is not a config option, it cannot be changed
    (user-error "Agent does not advertise a thought level option for this session")))

(cl-defun agent-shell--set-default-model (&key model-id on-model-changed)
  "Set default model to MODEL-ID.

Call ON-MODEL-CHANGED once the request settles, whether the agent
applied the model or refused it.  Setting a default model is optional,
so a refusal is reported and initialization continues.  Stopping here
would wedge the shell: every later prompt re-enters initialization,
retries the same request, and never gets sent."
  (unless (map-nested-elt (agent-shell--state) '(:session :id))
    (error "No session to set default model"))
  (with-current-buffer (map-elt agent-shell--state :buffer)
    (agent-shell--update-bootstrapping-fragment
     :state (agent-shell--state)
     :block-id "set-model"
     :label-left (propertize "Setting model" 'font-lock-face 'agent-shell-section-heading)
     :body (format "Requesting %s..." model-id)))
  (agent-shell--config-option-set-model-id
   :model-id model-id
   :on-success (lambda ()
                 (agent-shell--update-bootstrapping-fragment
                  :state (agent-shell--state)
                  :block-id "set-model"
                  :body "\n\nDone"
                  :append t)
                 (agent-shell--emit-event :event 'init-model)
                 (when on-model-changed
                   (funcall on-model-changed)))
   :on-failure (lambda (acp-error _raw-message)
                 ;; Its own block: the step's block carries a label, so it
                 ;; folds shut and this would go unread inside it.
                 (agent-shell--update-bootstrapping-fragment
                  :state (agent-shell--state)
                  :block-id "set-model-unapplied"
                  :body (agent-shell--make-boxed-message
                         :text (format "Warning: Could not set model to %s: %s"
                                       model-id
                                       (or (map-elt acp-error 'message)
                                           "agent gave no reason"))))
                 (when on-model-changed
                   (funcall on-model-changed)))))

(cl-defun agent-shell--set-default-session-mode (&key mode-id on-mode-changed)
  "Set default session mode to MODE-ID.

Call ON-MODE-CHANGED once the request settles, whether the agent
applied the mode or refused it.  Setting a default mode is optional, so
a refusal is reported and initialization continues.  Stopping here
would wedge the shell: every later prompt re-enters initialization,
retries the same request, and never gets sent."
  (unless (map-nested-elt (agent-shell--state) '(:session :id))
    (error "No session to set default session mode"))
  (with-current-buffer (map-elt agent-shell--state :buffer)
    (agent-shell--update-bootstrapping-fragment
     :state (agent-shell--state)
     :block-id "set-session-mode"
     :label-left (propertize "Setting session mode" 'font-lock-face 'agent-shell-section-heading)
     :body (format "Requesting %s..." mode-id)))
  (agent-shell--config-option-set-mode-id
   :mode-id mode-id
   :on-success (lambda ()
                 (agent-shell--update-bootstrapping-fragment
                  :state (agent-shell--state)
                  :block-id "set-session-mode"
                  :body "\n\nDone"
                  :append t)
                 (agent-shell--emit-event :event 'init-session-mode)
                 (when on-mode-changed
                   (funcall on-mode-changed)))
   :on-failure (lambda (acp-error _raw-message)
                 (agent-shell--update-bootstrapping-fragment
                  :state (agent-shell--state)
                  :block-id "set-session-mode-unapplied"
                  :body (agent-shell--make-boxed-message
                         :text (format "Warning: Could not set session mode to %s: %s"
                                       mode-id
                                       (or (map-elt acp-error 'message)
                                           "agent gave no reason"))))
                 (when on-mode-changed
                   (funcall on-mode-changed)))))

(defun agent-shell--default-config-option-values (state option)
  "Return the value ids STATE advertises for OPTION.

The ACP categories \"model\" and \"mode\" read through the accessors
that unify config options with the legacy `models'/`modes' session
fields, so they cover agents advertising no config options at all.
Returns nil when OPTION is unknown to STATE, or constrains nothing.

For example:

  (agent-shell--default-config-option-values state \"thought_level\")
  => \\='(\"low\" \"high\" \"max\")"
  (pcase option
    ("model" (seq-map (lambda (model)
                        (map-elt model :model-id))
                      (agent-shell--get-available-models state)))
    ("mode" (seq-map (lambda (mode)
                       (map-elt mode :id))
                     (agent-shell--get-available-modes state)))
    (_ (seq-map (lambda (value)
                  (map-elt value :value))
                (map-elt (agent-shell--resolve-config-option state option) :options)))))

(defun agent-shell--default-config-option-addressable-p (state option)
  "Return non-nil when STATE can be asked to set OPTION.

\"model\" and \"mode\" are always addressable: agents advertising no
config options still answer the legacy `session/set_model' and
`session/set_mode' requests.  Any other OPTION has to resolve to an
advertised config option."
  (or (member option '("model" "mode"))
      (agent-shell--resolve-config-option state option)))

(defun agent-shell--default-config-option-settable-p (state option value)
  "Return non-nil when STATE can be asked to set OPTION to VALUE.

An option enumerating no values (a free-form string option, or one an
agent only exposes over the legacy requests) accepts any VALUE."
  (and (agent-shell--default-config-option-addressable-p state option)
       (if-let* ((values (agent-shell--default-config-option-values state option)))
           (member value values)
         t)))

(defun agent-shell--default-config-option-skip-reason (state option)
  "Explain why OPTION could not be set in STATE.

Names the ids the agent does offer, since agents advertise options
conditionally and scope their values to the active model.

For example:

  (agent-shell--default-config-option-skip-reason state \"effort\")
  => \"agent offers low, high, max\"

  (agent-shell--default-config-option-skip-reason state \"fast\")
  => \"agent advertises no fast option\""
  (if-let* (((agent-shell--default-config-option-addressable-p state option))
            (values (agent-shell--default-config-option-values state option)))
      (format "agent offers %s" (string-join values ", "))
    (format "agent advertises no %s option" option)))

(cl-defun agent-shell--set-default-config-options (&key config-options (first t) on-options-set)
  "Apply CONFIG-OPTIONS one at a time, in order.

CONFIG-OPTIONS is an alist of (OPTION . VALUE), as described in
`agent-shell-make-agent-config'.  Applying them in sequence (rather
than concurrently) lets an earlier entry determine what a later one can
choose from, since agents re-advertise their options on every change.

An entry that is not an (OPTION . VALUE) pair is reported and skipped
like any other entry the agent cannot satisfy.

FIRST tracks whether the next entry opens the progress report, and is
managed by the recursion.

Call ON-OPTIONS-SET once the list is exhausted."
  (if-let* ((entry (car config-options)))
      (agent-shell--set-default-config-option
       ;; An entry that is not a pair is a typo in the user's alist
       ;; ("effort" for ("effort" . "high")).  Read it as an option
       ;; naming no value, so it is reported like any other entry the
       ;; agent cannot satisfy.  Destructuring it blindly would throw
       ;; here, and initialization would never reach the prompt.
       :option (if (consp entry) (car entry) entry)
       :value (when (consp entry) (cdr entry))
       :first first
       :on-option-set (lambda ()
                        (agent-shell--set-default-config-options
                         :config-options (cdr config-options)
                         :first nil
                         :on-options-set on-options-set)))
    (agent-shell--emit-event :event 'init-config-options)
    (when on-options-set
      (funcall on-options-set))))

(cl-defun agent-shell--set-default-config-option (&key option value first on-option-set)
  "Set config OPTION to VALUE, then call ON-OPTION-SET.

Agents advertise options conditionally (thought levels only for models
supporting them, for example) and scope values to the active model, so
an option or value the agent does not offer is reported and skipped
rather than aborting initialization.  A request the agent refuses is
reported the same way, since an agent may reject a value it
advertised.

Every outcome calls ON-OPTION-SET.  Stopping on one entry would wedge
the shell: every later prompt re-enters initialization, retries the
same entry, and never gets sent.

FIRST reports this as the opening line of the shared progress block,
which later entries append their own line to."
  (unless (map-nested-elt (agent-shell--state) '(:session :id))
    (error "No session to set default config option"))
  (with-current-buffer (map-elt agent-shell--state :buffer)
    (agent-shell--update-bootstrapping-fragment
     :state (agent-shell--state)
     :block-id "set-config-options"
     :label-left (propertize "Setting config options" 'font-lock-face 'agent-shell-section-heading)
     :body (format "%s%s: requesting %s..." (if first "" "\n") option value)
     :append t))
  (if (agent-shell--default-config-option-settable-p (agent-shell--state) option value)
      (agent-shell--request-default-config-option
       :option option
       :value value
       :on-success (lambda ()
                     (agent-shell--update-bootstrapping-fragment
                      :state (agent-shell--state)
                      :block-id "set-config-options"
                      :body " done"
                      :append t)
                     (when on-option-set
                       (funcall on-option-set)))
       :on-failure (lambda (acp-error _raw-message)
                     (agent-shell--update-bootstrapping-fragment
                      :state (agent-shell--state)
                      :block-id "set-config-options"
                      :body " failed"
                      :append t)
                     (agent-shell--update-bootstrapping-fragment
                      :state (agent-shell--state)
                      :block-id (format "set-config-option-unapplied-%s" option)
                      :body (agent-shell--make-boxed-message
                             :text (format "Warning: Could not set %s to %s: %s"
                                           option value
                                           (or (map-elt acp-error 'message)
                                               "agent gave no reason"))))
                     (when on-option-set
                       (funcall on-option-set))))
    (agent-shell--update-bootstrapping-fragment
     :state (agent-shell--state)
     :block-id "set-config-options"
     :body " skipped"
     :append t)
    (agent-shell--update-bootstrapping-fragment
     :state (agent-shell--state)
     :block-id (format "set-config-option-unapplied-%s" option)
     :body (agent-shell--make-boxed-message
            :text (format "Warning: Skipped %s: %s"
                          option
                          (agent-shell--default-config-option-skip-reason (agent-shell--state) option))))
    (when on-option-set
      (funcall on-option-set))))

(cl-defun agent-shell--request-default-config-option (&key option value on-success on-failure)
  "Ask the agent to set OPTION to VALUE.

Call ON-SUCCESS on success, or ON-FAILURE on error.

The ACP categories \"model\" and \"mode\" route through the setters
owning their legacy fallbacks, so an agent advertising no config
options is still reachable over `session/set_model' and
`session/set_mode'.  Any other OPTION resolves to an advertised
config option and goes out as `session/set_config_option'.

ON-FAILURE takes (acp-error raw-message), as the setters this routes
to do."
  (pcase option
    ("model" (agent-shell--config-option-set-model-id
              :model-id value
              :on-success on-success
              :on-failure on-failure))
    ("mode" (agent-shell--config-option-set-mode-id
             :mode-id value
             :on-success on-success
             :on-failure on-failure))
    (_ (agent-shell--set-session-config-option
        :config-id (map-elt (agent-shell--resolve-config-option (agent-shell--state) option) :id)
        :value value
        :on-success on-success
        :on-failure on-failure))))

(cl-defun agent-shell--initiate-session (&key shell-buffer on-session-init)
  "Initiate ACP session creation with SHELL-BUFFER.

Must provide ON-SESSION-INIT (lambda ())."
  (unless on-session-init
    (error "Missing required argument: :on-session-init"))
  (with-current-buffer (map-elt (agent-shell--state) :buffer)
    (agent-shell--update-bootstrapping-fragment
     :state (agent-shell--state)
     :block-id "starting"
     :body "\n\nCreating session..."
     :append t))
  ;; User requested forking session with explicit session ID.
  (if-let* ((fork-session-id (map-elt (agent-shell--state) :fork-session-id)))
      (if (map-elt (agent-shell--state) :supports-session-fork)
          (agent-shell--initiate-session-fork-by-id
           :session-id fork-session-id
           :message-id (map-elt (agent-shell--state) :fork-message-id)
           :cursor-id (map-elt (agent-shell--state) :fork-cursor-id)
           :shell-buffer shell-buffer
           :on-session-init on-session-init)
        ;; Forking not supported. Start a new session.
        (message "Forking unsupported by agent. Starting new session.")
        (agent-shell--emit-event :event 'session-selected)
        (agent-shell--initiate-new-session
         :shell-buffer shell-buffer
         :on-session-init on-session-init))
    ;; User requested resuming session with explicit session ID.
    (if-let* ((resume-session-id (map-elt (agent-shell--state) :resume-session-id)))
        (if (or (map-elt (agent-shell--state) :supports-session-load)
                (map-elt (agent-shell--state) :supports-session-resume))
            ;; Agent supports some form of resuming.
            (progn
              (agent-shell--emit-event
               :event 'session-selected
               :data (list (cons :session-id resume-session-id)))
              (agent-shell--initiate-session-resume-by-id
               :session-id resume-session-id
               :on-session-init on-session-init))
          ;; Resuming not supported. Start a new session.
          (message "Resuming unsupported by agent. Starting new session.")
          (agent-shell--emit-event :event 'session-selected)
          (agent-shell--initiate-new-session
           :shell-buffer shell-buffer
           :on-session-init on-session-init))
      ;; Resuming, but must request session list first.
      (if (and (map-elt (agent-shell--state) :supports-session-list)
               (or (map-elt (agent-shell--state) :supports-session-load)
                   (map-elt (agent-shell--state) :supports-session-resume))
               (not (memq agent-shell-session-strategy '(new-deferred new))))
          (agent-shell--initiate-session-list-and-load
           :shell-buffer shell-buffer
           :on-session-init on-session-init)
        (progn
          (agent-shell--emit-event :event 'session-selected)
          (agent-shell--initiate-new-session
           :shell-buffer shell-buffer
           :on-session-init on-session-init))))))

(defun agent-shell--sort-sessions-by-recency (acp-sessions)
  "Return ACP-SESSIONS sorted by recency, newest first.

Sorts by `updatedAt' when present, falling back to `createdAt'.
ISO-8601 timestamps sort lexically the same as chronologically,
so `string>' yields descending time order.

  (agent-shell--sort-sessions-by-recency
   \\='(((sessionId . \"a\") (updatedAt . \"2024-01-01T00:00:00Z\"))
     ((sessionId . \"b\") (updatedAt . \"2024-02-01T00:00:00Z\"))))
  ;; => (((sessionId . \"b\") (updatedAt . \"2024-02-01T00:00:00Z\"))
  ;;     ((sessionId . \"a\") (updatedAt . \"2024-01-01T00:00:00Z\")))"
  (seq-sort (lambda (a b)
              (string> (or (map-elt a 'updatedAt)
                           (map-elt a 'createdAt) "")
                       (or (map-elt b 'updatedAt)
                           (map-elt b 'createdAt) "")))
            acp-sessions))

(defun agent-shell--format-session-date (iso-timestamp)
  "Format ISO-TIMESTAMP as a human-friendly date string.

Returns \"Today, HH:MM\", \"Yesterday, HH:MM\", \"Mon DD, HH:MM\"
for the current year, or \"Mon DD, YYYY\" for other years."
  (condition-case nil
      (let* ((time (date-to-time iso-timestamp))
             (now (current-time))
             (decoded-now (decode-time now))
             (today-start (encode-time 0 0 0
                                       (decoded-time-day decoded-now)
                                       (decoded-time-month decoded-now)
                                       (decoded-time-year decoded-now)))
             (yesterday-start (time-subtract today-start (seconds-to-time (* 24 60 60))))
             (current-year (decoded-time-year (decode-time now)))
             (timestamp-year (decoded-time-year (decode-time time))))
        (cond
         ((not (time-less-p time today-start))
          (format-time-string "Today, %H:%M" time))
         ((not (time-less-p time yesterday-start))
          (format-time-string "Yesterday, %H:%M" time))
         ((= timestamp-year current-year)
          (format-time-string "%b %d, %H:%M" time))
         (t
          (format-time-string "%b %d, %Y" time))))
    (error iso-timestamp)))

(defun agent-shell--session-dir-name (acp-session)
  "Return directory name for ACP-SESSION."
  (file-name-nondirectory
   (directory-file-name (or (map-elt acp-session 'cwd) ""))))

(defun agent-shell--air-session-field (acp-session field)
  "Return FIELD from ACP-SESSION's AIR session index metadata.

claude-agent-acp's session index adds fields under
`_meta.jetbrains.air' to each `session/list' row.

  (agent-shell--air-session-field
   \\='((sessionId . \"s1\")
     (_meta . ((jetbrains . ((air . ((state . \"running\"))))))))
   \\='state)
  ;; => \"running\""
  (map-nested-elt acp-session (list '_meta 'jetbrains 'air field)))

(defun agent-shell--session-title (acp-session)
  "Return display title for ACP-SESSION, truncated to 50 chars.

Forked sessions get a \"↳ \" prefix and archived ones an
\" [archived]\" suffix.

  (agent-shell--session-title
   \\='((title . \"Fix tests\")
     (_meta . ((jetbrains . ((air . ((forkedFrom . \"s0\"))))))))
  ;; => \"↳ Fix tests\""
  (let ((title (or (map-elt acp-session 'title) "Untitled")))
    (concat (when (agent-shell--air-session-field acp-session 'forkedFrom)
              "↳ ")
            (if (> (length title) 50)
                (concat (substring title 0 47) "...")
              title)
            (when (agent-shell--air-session-field acp-session 'archived)
              " [archived]"))))

(defun agent-shell--session-state-label (acp-session)
  "Return ACP-SESSION's AIR state as a selection label.

Idle and unknown states yield an empty string.

  (agent-shell--session-state-label
   \\='((_meta . ((jetbrains . ((air . ((state . \"requires_action\")))))))))
  ;; => \"needs input\""
  (pcase (agent-shell--air-session-field acp-session 'state)
    ("running" "running")
    ("requires_action" "needs input")
    ("error" "error")
    (_ "")))

(defun agent-shell--session-column-value (column acp-session)
  "Return the string value for COLUMN from ACP-SESSION.

COLUMN is a symbol: `directory', `title', `date', `state', `model',
or `session-id'.

  (agent-shell--session-column-value
   \\='directory
   \\='((cwd . \"/home/user/project\")))
  ;; => \"project\""
  (pcase column
    ('directory (agent-shell--session-dir-name acp-session))
    ('title (agent-shell--session-title acp-session))
    ('date (agent-shell--format-session-date
            (or (agent-shell--air-session-field acp-session 'lastPromptAt)
                (map-elt acp-session 'updatedAt)
                (map-elt acp-session 'createdAt)
                "unknown-time")))
    ('state (agent-shell--session-state-label acp-session))
    ('model (or (agent-shell--air-session-field acp-session 'model) ""))
    ('session-id (or (map-elt acp-session 'sessionId) ""))
    (_ "")))

(defun agent-shell--session-column-face (column &optional acp-session)
  "Return the face for COLUMN in the session selection prompt.

The `state' column's face depends on ACP-SESSION's state.

  (agent-shell--session-column-face \\='directory)
  ;; => `agent-shell-session-directory'"
  (pcase column
    ('directory 'agent-shell-session-directory)
    ('title 'agent-shell-session-title)
    ('date 'agent-shell-session-date)
    ('state (pcase (agent-shell--air-session-field acp-session 'state)
              ("running" 'agent-shell-session-state-running)
              ("requires_action" 'agent-shell-session-state-needs-input)
              ("error" 'agent-shell-session-state-error)))
    ('model 'agent-shell-session-model)
    ('session-id 'agent-shell-session-id)
    (_ nil)))

(defun agent-shell--session-selection-columns (&optional acp-sessions)
  "Return the list of columns for selecting one of ACP-SESSIONS.

Always includes directory, title, and date.  Adds state when any
session reports one, model when `agent-shell-show-session-model' is
non-nil and any session reports one, and session-id when
`agent-shell-show-session-id' is non-nil.

  (agent-shell--session-selection-columns
   \\='(((sessionId . \"s1\")
      (_meta . ((jetbrains . ((air . ((state . \"idle\"))))))))))
  ;; => (directory title date state)"
  (seq-filter
   #'identity
   (list 'directory 'title 'date
         (when (seq-some (lambda (acp-session)
                           (agent-shell--air-session-field acp-session 'state))
                         acp-sessions)
           'state)
         (when (and agent-shell-show-session-model
                    (seq-some (lambda (acp-session)
                                (agent-shell--air-session-field acp-session 'model))
                              acp-sessions))
           'model)
         (when agent-shell-show-session-id
           'session-id))))

(cl-defun agent-shell--session-choice-label (&key acp-session max-widths columns)
  "Return completion label for ACP-SESSION.
MAX-WIDTHS is an alist mapping column symbols to their max widths.
COLUMNS defaults to `agent-shell--session-selection-columns'."
  (let* ((columns (or columns (agent-shell--session-selection-columns)))
         parts
         (last-col (car (last columns))))
    (dolist (col columns)
      (let* ((value (agent-shell--session-column-value col acp-session))
             (face (agent-shell--session-column-face col acp-session))
             (max-width (or (map-elt max-widths col) (length value)))
             (padded (if (eq col last-col)
                         value
                       (let ((padding (make-string
                                       (max 0 (- (+ max-width 1) (length value)))
                                       ?\s)))
                         (concat value padding)))))
        (push (if face (propertize padded 'face face) padded) parts)))
    (apply #'concat (nreverse parts))))

(defun agent-shell--session-label-choices (acp-sessions)
  "Return ACP-SESSIONS as completion choices, each (LABEL . ACP-SESSION).
Labels are column-aligned (see `agent-shell--session-choice-label')."
  (let* ((columns (agent-shell--session-selection-columns acp-sessions))
         (max-widths (when acp-sessions
                       (mapcar (lambda (col)
                                 (cons col (apply #'max
                                                  (mapcar (lambda (s)
                                                            (length (agent-shell--session-column-value col s)))
                                                          acp-sessions))))
                               columns))))
    (mapcar (lambda (acp-session)
              (cons (agent-shell--session-choice-label
                     :acp-session acp-session
                     :max-widths max-widths
                     :columns columns)
                    acp-session))
            acp-sessions)))

(defun agent-shell--read-session (prompt acp-sessions)
  "Read one of ACP-SESSIONS with PROMPT and return it, in their order."
  (let* ((choices (agent-shell--session-label-choices acp-sessions))
         ;; See `agent-shell--prompt-select-session' on binding this.
         (this-command 'agent-shell))
    (map-elt choices
             (completing-read
              prompt
              (lambda (string pred action)
                (if (eq action 'metadata)
                    '(metadata (display-sort-function . identity))
                  (complete-with-action action choices string pred)))
              nil t))))

(defun agent-shell--prompt-select-session (acp-sessions &optional offer-archived)
  "Prompt to choose one from ACP-SESSIONS.

Return selected session alist, nil to start a new session,
`:other-shell' when the user chose an existing shell (already
displayed and bootstrapping shell killed), `:show-archived' when
OFFER-ARCHIVED is non-nil and the user asked to list archived sessions
too, or `:delete-session' when the user asked to delete one of
ACP-SESSIONS, which is only offered when the agent can.
Falls back to latest session in batch mode (e.g. tests)."
  (when (or acp-sessions (agent-shell-buffers))
    (if noninteractive
        (car acp-sessions)
      (let* ((other-shells (seq-remove (lambda (b) (eq b (current-buffer)))
                                       (agent-shell-buffers)))
             (new-session-choice "New shell")
             ;; TODO: Consolidate choices with `agent-shell--shell-buffer'.
             (session-choices (agent-shell--apply-session-choices
                               (append (list (cons new-session-choice :new-shell)
                                             (cons "New Downloads shell" :downloads-shell)
                                             (cons "New temp shell" :temp-shell))
                                       (when other-shells
                                         (list (cons "Switch to shell buffer" :other-shell)))
                                       (when offer-archived
                                         (list (cons "Show archived sessions" :show-archived)))
                                       (when (and acp-sessions
                                                  (map-elt agent-shell--state
                                                           :supports-session-delete))
                                         (list (cons "Delete a session" :delete-session)))
                                       (agent-shell--session-label-choices acp-sessions))))
             ;; Some completion frameworks yielded appended (nil) to each line
             ;; unless this-command was bound.
             ;;
             ;; For example:
             ;;
             ;; Let's build something                 Today, 16:25 (nil)
             ;; Let's optimize the rocket engine      Feb 12, 21:02 (nil)
             (this-command 'agent-shell))
        (agent-shell--emit-event :event 'session-prompt)
        ;; Default to the first surviving choice, since a transform may have
        ;; reordered or dropped new-shell.  Sessions get a generic label
        ;; (their real label is a long column-padded string).
        (let* ((default-choice (caar session-choices))
               (selection (if (length= session-choices 1)
                              ;; Only one choice available; follow it without prompting.
                              default-choice
                            (completing-read
                             (format "Start shell (default: %s): "
                                     (if (keywordp (cdar session-choices))
                                         default-choice
                                       "Resume session"))
                             (lambda (string pred action)
                               (if (eq action 'metadata)
                                   '(metadata
                                     (display-sort-function . identity)
                                     (cycle-sort-function . identity)
                                     (eager-display . t)
                                     (eager-update . t))
                                 (complete-with-action action session-choices string pred)))
                             nil t nil nil
                             default-choice))))
          (pcase (map-elt session-choices selection)
            (:new-shell nil)
            (:show-archived :show-archived)
            (:delete-session :delete-session)
            (:other-shell
             (let ((other-shell (agent-shell--read-shell-buffer
                                 :prompt "Switch to shell buffer: "
                                 :buffers other-shells))
                   (bootstrapping-shell (map-elt (agent-shell--state) :buffer)))
               (agent-shell--display-buffer other-shell)
               (kill-buffer bootstrapping-shell)
               :other-shell))
            (:downloads-shell
             ;; Read the directory before the kill: afterwards
             ;; `default-directory' belongs to whatever buffer Emacs falls
             ;; back to, which would start the shell on another host.
             (let ((config (map-elt (agent-shell--state) :agent-config))
                   (shell-directory default-directory))
               (kill-buffer (map-elt (agent-shell--state) :buffer))
               (let ((default-directory shell-directory))
                 (agent-shell-new-downloads-shell :config config)))
             :other-shell)
            (:temp-shell
             (let ((config (map-elt (agent-shell--state) :agent-config))
                   (shell-directory default-directory))
               (kill-buffer (map-elt (agent-shell--state) :buffer))
               (let ((default-directory shell-directory))
                 (agent-shell-new-temp-shell :config config)))
             :other-shell)
            (choice choice)))))))


(cl-defun agent-shell--session-from-response (&key acp-response acp-session-id)
  "Return internal session state from ACP-RESPONSE and ACP-SESSION-ID."
  (list (cons :id acp-session-id)
        (cons :config-options (agent-shell--normalize-config-options
                               (map-elt acp-response 'configOptions)))
        (cons :mode-id (map-nested-elt acp-response '(modes currentModeId)))
        (cons :modes (mapcar (lambda (mode)
                               `((:id . ,(map-elt mode 'id))
                                 (:name . ,(map-elt mode 'name))
                                 (:description . ,(map-elt mode 'description))))
                             (map-nested-elt acp-response '(modes availableModes))))
        (cons :model-id (map-nested-elt acp-response '(models currentModelId)))
        (cons :models (mapcar (lambda (model)
                                `((:model-id . ,(map-elt model 'modelId))
                                  (:name . ,(map-elt model 'name))
                                  (:description . ,(map-elt model 'description))))
                              (map-nested-elt acp-response '(models availableModels))))
        (cons :title (map-nested-elt agent-shell--state '(:session :title)))))

(cl-defun agent-shell--set-session-from-response (&key acp-response acp-session-id)
  "Set active session state from ACP-RESPONSE and ACP-SESSION-ID."
  (map-put! agent-shell--state
            :session (agent-shell--session-from-response
                      :acp-response acp-response
                      :acp-session-id acp-session-id))
  (agent-shell--save-config-options
   :state agent-shell--state
   :acp-config-options (map-elt acp-response 'configOptions))
  ;; A resumed or loaded session becomes restorable.
  (agent-shell--schedule-save-sessions))

(defun agent-shell--create-bootstrapping-placeholders (state)
  "Create placeholder fragments in STATE's `bootstrapping' namespace.

Ensures fragments exist for notifications and responses arriving
after bootstrapping, so they update existing fragments in place
rather than inserting new ones at point-max.

Idempotent: re-calling with the same STATE either skips or
overwrites an existing fragment with equivalent content."
  (when (seq-empty-p (map-elt state :available-commands))
    (agent-shell--update-bootstrapping-fragment
     :state state
     :block-id "available_commands_update"
     :label-left (propertize "Available /commands"
                             'font-lock-face 'agent-shell-section-heading)))
  (when-let* ((id-fn (map-nested-elt state '(:agent-config :default-model-id)))
              (model-id (funcall id-fn))
              ((not (map-elt state :set-model))))
    (agent-shell--update-bootstrapping-fragment
     :state state
     :block-id "set-model"
     :label-left (propertize "Setting model"
                             'font-lock-face 'agent-shell-section-heading)
     :body (format "Requesting %s..." model-id)))
  (when-let* ((id-fn (map-nested-elt state '(:agent-config :default-session-mode-id)))
              (mode-id (funcall id-fn))
              ((not (map-elt state :set-session-mode))))
    (agent-shell--update-bootstrapping-fragment
     :state state
     :block-id "set-session-mode"
     :label-left (propertize "Setting session mode"
                             'font-lock-face 'agent-shell-section-heading)
     :body (format "Requesting %s..." mode-id)))
  (when-let* ((options-fn (map-nested-elt state '(:agent-config :default-config-options)))
              ((funcall options-fn))
              ((not (map-elt state :set-config-options))))
    (agent-shell--update-bootstrapping-fragment
     :state state
     :block-id "set-config-options"
     :label-left (propertize "Setting config options"
                             'font-lock-face 'agent-shell-section-heading))))

(defun agent-shell--display-session-options ()
  "Display available session options during bootstrapping."
  (when (agent-shell--config-options agent-shell--state)
    (agent-shell--update-bootstrapping-fragment
     :state agent-shell--state
     :block-id "available_config_options"
     :label-left (propertize "Available config options" 'font-lock-face 'agent-shell-section-heading)
     :body (agent-shell--format-available-config-options
            (agent-shell--config-options agent-shell--state))))
  (when (agent-shell--get-available-models agent-shell--state)
    (agent-shell--update-bootstrapping-fragment
     :state agent-shell--state
     :block-id "available_models"
     :label-left (propertize "Available models" 'font-lock-face 'agent-shell-section-heading)
     :body (agent-shell--format-available-models
            (agent-shell--get-available-models agent-shell--state))))
  (when (agent-shell--get-available-modes agent-shell--state)
    (agent-shell--update-bootstrapping-fragment
     :state agent-shell--state
     :block-id "available_modes"
     :label-left (propertize "Available modes" 'font-lock-face 'agent-shell-section-heading)
     :body (agent-shell--format-available-modes
            (agent-shell--get-available-modes agent-shell--state)))))

(cl-defun agent-shell--finalize-session-init (&key on-session-init)
  "Finalize session initialization and invoke ON-SESSION-INIT."
  (agent-shell--update-bootstrapping-fragment
   :state agent-shell--state
   :block-id "starting"
   :label-left (format "%s %s"
                       (agent-shell--make-status-kind-label :status "completed")
                       (propertize "Starting agent" 'font-lock-face 'agent-shell-section-heading))
   :body "\n\nReady"
   :append t)
  (agent-shell--update-header-and-mode-line)
  (agent-shell--display-session-options)
  (agent-shell--update-header-and-mode-line)
  (agent-shell--emit-event :event 'init-session)
  (funcall on-session-init))

(cl-defun agent-shell--initiate-new-session (&key shell-buffer on-session-init)
  "Initiate ACP session/new with SHELL-BUFFER and ON-SESSION-INIT."
  (agent-shell--send-request
   :state (agent-shell--state)
   :client (map-elt (agent-shell--state) :client)
   :request (agent-shell--with-additional-directories
             (acp-make-session-new-request
              :cwd (agent-shell--resolve-path (agent-shell-cwd))
              :mcp-servers (agent-shell--mcp-servers)
              :meta (map-nested-elt (agent-shell--state) '(:agent-config :session-meta))
              :system-prompt (agent-shell--system-prompt)))
   :buffer (current-buffer)
   :on-success (lambda (acp-response)
                 (map-put! agent-shell--state
                           :session (agent-shell--session-from-response
                                     :acp-response acp-response
                                     :acp-session-id (map-elt acp-response 'sessionId)))
                 (agent-shell--save-config-options
                  :state agent-shell--state
                  :acp-config-options (map-elt acp-response 'configOptions))
                 (agent-shell--update-bootstrapping-fragment
                  :state agent-shell--state
                  :block-id "starting"
                  :label-left (format "%s %s"
                                      (agent-shell--make-status-kind-label :status "completed")
                                      (propertize "Starting agent" 'font-lock-face 'agent-shell-section-heading))
                  :body "\n\nReady"
                  :append t)
                 (agent-shell--update-header-and-mode-line)
                 (agent-shell--display-session-options)
                 (agent-shell--update-header-and-mode-line)
                 (agent-shell--emit-event :event 'init-session)
                 (funcall on-session-init))
   :on-failure (agent-shell--make-bootstrap-failure-handler
                :state agent-shell--state
                :shell-buffer shell-buffer
                :failure "Couldn't create session")))

(defun agent-shell--use-session-load-p (state)
  "Return non-nil when STATE should restore via `session/load'.

`agent-shell-session-restore-verbosity' decides the protocol:

  `last', `first-last', and `full' force `session/load' when the
  agent advertises it (so a replay is available to read from);
  they fall back to `session/resume' otherwise.

  `minimal' uses `session/resume' when available, falling back
  to `session/load' only if the agent doesn't support resume."
  (cond
   ((and (memq agent-shell-session-restore-verbosity '(last first-last full))
         (map-elt state :supports-session-load))
    t)
   ((map-elt state :supports-session-resume)
    nil)
   (t
    (map-elt state :supports-session-load))))

(defun agent-shell--effective-restore-verbosity (state)
  "Return the verbosity in effect for STATE's restore.

Falls back from `agent-shell-session-restore-verbosity' when the
agent's protocol support requires it:

  `minimal' without `session/resume' (but with `session/load') →
  `first-last' (replay via load).

  `last', `first-last', or `full' without `session/load' →
  `minimal' (replay unavailable).

  Otherwise returns the configured value."
  (cond
   ((and (eq agent-shell-session-restore-verbosity 'minimal)
         (not (map-elt state :supports-session-resume))
         (map-elt state :supports-session-load))
    'first-last)
   ((and (memq agent-shell-session-restore-verbosity '(last first-last full))
         (not (map-elt state :supports-session-load)))
    'minimal)
   (t agent-shell-session-restore-verbosity)))

(defun agent-shell--has-pending-restore-p (state)
  "Return non-nil when STATE should buffer notifications during restore.

Only true when the effective verbosity (see
`agent-shell--effective-restore-verbosity') is `last', `first-last',
or `full' and the agent supports `session/load' (so the buffered
prompt turns can be replayed after the load completes).  Buffering
matters because a live shell prompt is shown early: rendering the
replay inline would land it on top of that prompt instead of above
it."
  (and (memq (agent-shell--effective-restore-verbosity state) '(last first-last full))
       (map-elt state :supports-session-load)))

(defun agent-shell--make-pending-restore (&optional session-id)
  "Return a fresh pending-restore accumulator for loading SESSION-ID.

Buffers `session/update' notifications grouped by prompt turn so
the turns selected by `agent-shell-session-restore-verbosity' can
be replayed once `session/load' completes.  SESSION-ID tells the
root's updates from a replayed subagent's."
  (list (cons :prompt-turns (list nil))
        (cons :in-agent-response nil)
        (cons :session-id session-id)))

(defun agent-shell--append-restore-notification (state acp-notification)
  "Append ACP-NOTIFICATION into STATE's pending-restore accumulator.

Groups notifications by prompt turn.  A new turn begins when a
`user_message_chunk' arrives after agent activity (agent
message, thought, tool call, or plan) — i.e. the user sending a
fresh prompt in reply to the agent.  Notifications without a
boundary effect are appended to the current turn.  So is a replayed
subagent's every update: its prompt is what its parent told it
mid-turn, no user's.

Example.  After appending notifications of these `sessionUpdate'
kinds in order (each NAME below stands for the full notification):

  user_message_chunk, agent_message_chunk, user_message_chunk

STATE's `:pending-restore' `:prompt-turns' holds (newest turn
first, newest notification within first):

  ((user_message_chunk)
   (agent_message_chunk user_message_chunk))"
  (let* ((pending (map-elt state :pending-restore))
         (prompt-turns (map-elt pending :prompt-turns))
         (in-agent-response (map-elt pending :in-agent-response))
         (update-type (map-nested-elt acp-notification '(params update sessionUpdate)))
         (session-id (map-nested-elt acp-notification '(params sessionId)))
         (root-session-id (map-elt pending :session-id)))
    (cond
     ;; A replayed subagent's update moves no turn boundary.
     ((and root-session-id session-id
           (not (equal session-id root-session-id))))
     ((equal update-type "user_message_chunk")
      (when in-agent-response
        (push nil prompt-turns)
        (setq in-agent-response nil)))
     ((member update-type '("agent_message_chunk" "agent_thought_chunk"
                            "tool_call" "tool_call_update" "plan"))
      (setq in-agent-response t)))
    (push acp-notification (car prompt-turns))
    (map-put! pending :prompt-turns prompt-turns)
    (map-put! pending :in-agent-response in-agent-response)))

(defun agent-shell--pop-pending-restore (state)
  "Clear STATE's pending-restore and return its prompt turns.

Returns turns in chronological order (oldest first), with each
turn's notifications in arrival order and empty turns filtered
out.  Returns nil when nothing was buffered."
  (prog1 (seq-filter
          #'identity
          (nreverse
           (mapcar #'nreverse
                   (map-nested-elt state '(:pending-restore :prompt-turns)))))
    (map-put! state :pending-restore nil)))

(defun agent-shell--replay-turn (state turn)
  "Dispatch each notification in TURN through STATE's notification handler.

A turn whose agent activity precedes any user prompt opens on an empty
prompt.  A compacted session replays from its compaction, and the
agent's continuation after it has no prompt of its own; without one the
turn gets no end-of-prompt marker, so it is no page the viewport can
show (see `agent-shell--turns')."
  (when (eq (seq-some (lambda (notification)
                        (pcase (map-nested-elt notification '(params update sessionUpdate))
                          ("user_message_chunk" 'prompt)
                          ((or "agent_message_chunk" "agent_thought_chunk"
                               "tool_call" "tool_call_update" "plan"
                               "compaction_update" "compaction_summary_chunk")
                           'activity)))
                      turn)
            'activity)
    (agent-shell--on-notification
     :state state
     :acp-notification '((method . "session/update")
                         (params . ((update . ((sessionUpdate . "user_message_chunk")
                                               (content . ((type . "text")
                                                           (text . ""))))))))))
  (dolist (notification turn)
    (agent-shell--on-notification :state state :acp-notification notification)))

(defun agent-shell--session-turns-keep (turns update-types)
  "Return TURNS' notifications whose `sessionUpdate' is in UPDATE-TYPES.

Notifications come back as one list, in arrival order.  For TURNS
holding notifications of these `sessionUpdate' kinds (each NAME below
stands for the full notification):

  ((user_message_chunk available_commands_update)
   (agent_message_chunk usage_update))

and UPDATE-TYPES \='(\"available_commands_update\" \"usage_update\"),
returns:

  (available_commands_update usage_update)"
  (seq-filter (lambda (notification)
                (member (map-nested-elt notification '(params update sessionUpdate))
                        update-types))
              ;; Flatten TURNS
              ;;   ((n1 n2) (n3) (n4 n5)) -> (n1 n2 n3 n4 n5)
              (apply #'append turns)))

(defun agent-shell--render-pending-restore (state)
  "Replay buffered prompt turns in STATE's pending-restore.

Honors `agent-shell-session-restore-verbosity':

  `last': renders the last prompt turn, preceded by a
          `truncated history' separator when earlier turns exist.

  `first-last': renders the first turn, then a separator when
          more than two turns exist, then the last turn (when
          distinct from the first).

  `full': replays every buffered turn in chronological order.

Turns `last' and `first-last' leave out still apply their session
state (commands, mode, config options, usage and title).

Notifications are dispatched through `agent-shell--on-notification'
so they render as they would during a live turn, but aren't written
to the transcript.  Clears the pending-restore state once replay
completes."
  (when-let* ((prompt-turns (agent-shell--pop-pending-restore state)))
    (condition-case-unless-debug err
        (progn
          ;; Pre-create bootstrapping placeholders so replayed notifications
          ;; (e.g. `available_commands_update') update them in place instead of
          ;; inserting at point-max — which would land past the restored
          ;; conversation.
          (agent-shell--create-bootstrapping-placeholders state)
          ;; Temporarily restore the session/load request so handlers
          ;; that gate on `:active-requests' (out-of-turn check,
          ;; `user_message_chunk' rendering, etc.) treat the replayed
          ;; notifications as if they arrived during the live load.
          (let ((saved-active-requests (map-elt state :active-requests))
                (count (length prompt-turns)))
            (map-put! state :active-requests
                      (cons (list (cons :method "session/load")) saved-active-requests))
            (unwind-protect
                ;; A replay renders history the user never typed, so keep all of
                ;; it out of undo history (see `agent-shell--reset-undo-history').
                ;; It's already in the session's transcript too, so don't
                ;; write it again, stamped with the time of the replay.
                (let ((buffer-undo-list t)
                      (agent-shell--transcript-file nil)
                      (shell-maker-inhibit-auto-scroll t)
                      (prompt-start (and comint-last-prompt
                                         (marker-position (car comint-last-prompt))
                                         (agent-shell--live-input-prompt-p comint-last-prompt)
                                         (car comint-last-prompt))))
                  (when prompt-start
                    (set-marker-insertion-type prompt-start t))
                  (save-restriction
                    (when prompt-start
                      ;; Narrowing to exclude early prompt so all replayed
                      ;; history is rendered above/before the live prompt.
                      (narrow-to-region (point-min) (marker-position prompt-start)))
                    (pcase (agent-shell--effective-restore-verbosity state)
                      ('last
                       (when (> count 1)
                         (agent-shell--update-bootstrapping-fragment
                          :state state
                          :block-id "restore_truncated_history"
                          :body (agent-shell--make-boxed-message
                                 :text "Note: truncated history (last only)")))
                       ;; Turns left out may still carry session state (say the
                       ;; slash commands of an `available_commands_update').
                       ;; Apply only those known state updates, so nothing with
                       ;; wider side effects runs for a turn left out.
                       (agent-shell--replay-turn
                        state (agent-shell--session-turns-keep
                               (butlast prompt-turns)
                               '("available_commands_update" "current_mode_update"
                                 "config_option_update" "usage_update" "session_info_update")))
                       (agent-shell--replay-turn state (car (last prompt-turns))))
                      ('first-last
                       (agent-shell--replay-turn state (car prompt-turns))
                       ;; As with `last', apply the middle turns' session state.
                       (agent-shell--replay-turn
                        state (agent-shell--session-turns-keep
                               (butlast (cdr prompt-turns))
                               '("available_commands_update" "current_mode_update"
                                 "config_option_update" "usage_update" "session_info_update")))
                       (when (> count 2)
                         (agent-shell--update-bootstrapping-fragment
                          :state state
                          :block-id "restore_truncated_history"
                          :body (agent-shell--make-boxed-message
                                 :text "Note: truncated history (first and last only)")))
                       (when (> count 1)
                         (agent-shell--replay-turn state (car (last prompt-turns)))))
                      ('full
                       (dolist (turn prompt-turns)
                         (agent-shell--replay-turn state turn))))
                    ;; Flush while history is still narrowed above the live prompt.
                    (agent-shell--flush-stream-render state)
                    ;; Close a replay that ended on a user prompt.
                    ;; `agent-shell--on-notification' terminates a replayed
                    ;; `user_message_chunk' only when the next notification
                    ;; arrives, emitting shell-maker's end-of-prompt marker so
                    ;; `shell-maker--extract-history' can pair the command with
                    ;; its response.  A session whose last turn is a user
                    ;; message (an interrupted request, whose final entry is the
                    ;; interruption notice) has no next notification, leaving
                    ;; the turn open: the live prompt renders on the same line
                    ;; as the restored user text, and the next unrelated
                    ;; notification (say `available_commands_update') emits the
                    ;; marker unnarrowed, landing it after the live prompt.
                    (when (equal (map-elt state :last-entry-type) "user_message_chunk")
                      (agent-shell--with-buffer-narrowed-to (agent-shell--live-prompt-start)
                        (shell-maker-insert-end-of-prompt-marker)
                        (let ((inhibit-read-only t))
                          (goto-char (point-max))
                          (insert (propertize "\n\n"
                                              'field 'output
                                              'read-only t
                                              'front-sticky '(read-only)
                                              'rear-nonsticky '(field read-only)))))
                      (agent-shell--activity-group-note-entry-type state nil))))
              (map-put! state :active-requests saved-active-requests))
            ;; Replay renders history as a live turn would, so the last replayed
            ;; group is left expanded under `latest'.  Nothing is actually
            ;; running, so fold it like a completed turn.
            (agent-shell--collapse-expanded-activity-group state)
            ;; Replayed history renders through the streaming path, which holds
            ;; back an image or list item ending a message in case more of it
            ;; follows.  No further notification is coming for it, so render it
            ;; now, as at the end of a live turn.
            (agent-shell--render-deferred-markup)))
      (error (agent-shell--report-restore-error :state state :err err)))
    ;; Point followed the narrowed history insertions up above the live prompt.
    ;; Return it to the input area so the cursor lands where the user types
    ;; (matching pre-early-prompt restore behavior).
    (goto-char (point-max))
    ;; The restored history landed above the early prompt, shifting any
    ;; type-ahead down along with the undo entries recorded for it.
    (agent-shell--reset-undo-history)
    ;; The replayed conversation, including the live prompt, is now fully laid
    ;; down; notify observers that the shell has settled.
    (agent-shell--emit-event :event 'session-restored)))

(cl-defun agent-shell--report-restore-error (&key state err)
  "Report ERR, signaled rendering STATE's restored history.

Shows ERR in the echo area and in a warning above the prompt.  The
history rendered before ERR was signaled stays in the shell."
  (let ((text (format "Couldn't render restored history: %s"
                      (error-message-string err))))
    (message "%s" text)
    (agent-shell--update-bootstrapping-fragment
     :state state
     :block-id "restore_failed"
     :body (agent-shell--make-boxed-message
            :text (concat "Warning: " text)))))

(cl-defun agent-shell--resume-failure-message (&key session-id reason)
  "Return the message reporting SESSION-ID couldn't be resumed.

REASON, when non-nil, is the agent's error message.  For example:

  (agent-shell--resume-failure-message :session-id \"abc\"
                                       :reason \"Session not found\")
  ;; => \"Couldn't resume session abc: Session not found\""
  (if reason
      (format "Couldn't resume session %s: %s" session-id reason)
    (format "Couldn't resume session %s" session-id)))

(defun agent-shell--user-error-if-failed (&optional shell-buffer)
  "Signal a `user-error' when SHELL-BUFFER's `agent-shell-status' is `failed'.

SHELL-BUFFER defaults to the current buffer.  Called before sending to
or inserting into a shell.  The error carries the shell's `:failure', and
offers \\[agent-shell-reload] when there's a session to retry, for
example:

  Couldn't resume session abc: Session not found.  Try
  \\[agent-shell-reload], or \\[agent-shell-restart] for a new session

or otherwise:

  Couldn't initialize agent: Unsupported protocol version.  Try
  \\[agent-shell-restart] for a new session"
  (let ((state (buffer-local-value 'agent-shell--state
                                   (or shell-buffer (current-buffer)))))
    (when-let* ((failure (map-elt state :failure)))
      (user-error "%s" (format "%s.  Try %sM-x agent-shell-restart for a new session"
                               failure
                               (if (map-elt state :resume-session-id)
                                   "M-x agent-shell-reload, or "
                                 ""))))))

(defun agent-shell--fail-shell (failure)
  "Mark the current shell failed with FAILURE, a message, leaving no prompt.

For a shell left without a session, say when resuming one or starting
the agent fails.  Shows FAILURE in the shell, shuts down the agent,
removes the live prompt (copying anything typed at it to the kill ring)
and makes the buffer read-only.  `agent-shell-status' then returns
`failed'.

For example, ends a shell resuming session abc with a box reading:

  Couldn't resume session abc: Session not found

  \\[agent-shell-reload] retries.
  \\[agent-shell-restart] starts a new session.

\\[agent-shell-reload] is only offered when there's a session to retry."
  (map-put! (agent-shell--state) :failure failure)
  (agent-shell--update-bootstrapping-fragment
   :state (agent-shell--state)
   :block-id "failed"
   :body (agent-shell--make-boxed-message
          :text (format "%s

%sM-x agent-shell-restart starts a new session."
                        failure
                        (if (map-elt (agent-shell--state) :resume-session-id)
                            "M-x agent-shell-reload retries.\n"
                          ""))))
  (agent-shell--shutdown)
  (if-let* ((input (agent-shell--prompt-input)))
      (progn
        (kill-new input)
        (message "%s (unsent input copied to the kill ring)" failure))
    (message "%s" failure))
  (when (agent-shell--live-input-prompt-p comint-last-prompt)
    (let ((inhibit-read-only t))
      (delete-region (car comint-last-prompt) (point-max))))
  (setq buffer-read-only t))

(defun agent-shell--additional-directories ()
  "Return `agent-shell-additional-directories' as a vector of paths, or nil.

Paths are absolute and as the agent's host names them.  Returns nil
when the agent does not advertise the `additionalDirectories' session
capability.

For example, in /src/frontend/ with (\"../backend\"), returns
[\"/src/backend\"]."
  (when-let* (((map-elt agent-shell--state :supports-additional-directories))
              (directories (if (functionp agent-shell-additional-directories)
                               (funcall agent-shell-additional-directories)
                             agent-shell-additional-directories))
              (cwd (agent-shell-cwd)))
    (vconcat (mapcar (lambda (directory)
                       (directory-file-name
                        (agent-shell--resolve-path (expand-file-name directory cwd))))
                     directories))))

(defun agent-shell--with-additional-directories (request)
  "Return session REQUEST with `agent-shell--additional-directories' added.

  ((:method . \"session/new\") (:params (cwd . \"/a\")))

becomes, with \"/b\" configured:

  ((:method . \"session/new\")
   (:params (cwd . \"/a\") (additionalDirectories . [\"/b\"])))"
  (if-let* ((directories (agent-shell--additional-directories)))
      (list (assq :method request)
            (cons :params (append (map-elt request :params)
                                  (list (cons 'additionalDirectories directories)))))
    request))

(cl-defun agent-shell--make-session-restore-request (&key session-id use-load)
  "Return the request restoring SESSION-ID in the current shell.
It is `session/load' when USE-LOAD is non-nil, else `session/resume'."
  (agent-shell--with-additional-directories
   (funcall (if use-load
                #'acp-make-session-load-request
              #'acp-make-session-resume-request)
            :session-id session-id
            :cwd (agent-shell--resolve-path (agent-shell-cwd))
            :mcp-servers (agent-shell--mcp-servers)
            :meta (map-nested-elt (agent-shell--state) '(:agent-config :session-meta))
            :system-prompt (agent-shell--system-prompt))))

(defun agent-shell--session-held-p (acp-error)
  "Return non-nil when ACP-ERROR says another process writes the session.

claude-agent-acp refuses `session/load', `session/resume' and
`session/prompt' this way to a client naming \"sessionWriterGuard\",
since two processes writing one transcript damage it.  For example:

  ((code . -32600)
   (message . \"This Claude session is in use by another ...\")
   (data (reason . \"thread_active_writer\")
         (held (entrypoint . \"cli\") (status . \"busy\"))))"
  (let ((data (map-elt acp-error 'data)))
    (and (listp data)
         (equal (map-elt data 'reason) "thread_active_writer"))))

(defvar agent-shell--session-held-retry-seconds 8.0
  "Seconds to keep retrying the restore of a session another process holds.

Reloading a shell starts the new agent while the old one still exits,
which can take until `acp--shutdown-grace-period' has passed.")

(cl-defun agent-shell--send-restore-request (&key request on-success on-failure deadline)
  "Send REQUEST, restoring a session in the current shell.

ON-SUCCESS and ON-FAILURE are as in `agent-shell--send-request'.  While
another process still holds the session (see
`agent-shell--session-held-p'), retry until DEADLINE, a `float-time'
defaulting to `agent-shell--session-held-retry-seconds' from now."
  (let ((shell-buffer (current-buffer))
        (client (map-elt (agent-shell--state) :client))
        (deadline (or deadline
                      (+ (float-time) agent-shell--session-held-retry-seconds))))
    (agent-shell--send-request
     :state (agent-shell--state)
     :client client
     :request request
     :buffer shell-buffer
     :on-success on-success
     :on-failure
     (lambda (acp-error raw-message)
       (if (and (agent-shell--session-held-p acp-error)
                (< (float-time) deadline))
           (run-at-time 0.5 nil
                        (lambda ()
                          (when (buffer-live-p shell-buffer)
                            (with-current-buffer shell-buffer
                              ;; Shut down or restarted meanwhile.
                              (when (eq client (map-elt (agent-shell--state) :client))
                                (agent-shell--send-restore-request
                                 :request request
                                 :on-success on-success
                                 :on-failure on-failure
                                 :deadline deadline))))))
         (funcall on-failure acp-error raw-message))))))

(cl-defun agent-shell--initiate-session-resume-by-id (&key session-id session-title on-session-init on-failure)
  "Resume or load session SESSION-ID, then call ON-SESSION-INIT.

SESSION-TITLE is an optional display title for the resumed session.

ON-FAILURE (lambda ()), when non-nil, replaces the default of failing
the shell (see `agent-shell--fail-shell')."
  (agent-shell--update-bootstrapping-fragment
   :state (agent-shell--state)
   :block-id "starting"
   :body (format "\n\nLoading session %s..." session-id)
   :append t)
  (unless (eq (agent-shell--effective-restore-verbosity (agent-shell--state))
              agent-shell-session-restore-verbosity)
    (agent-shell--update-bootstrapping-fragment
     :state (agent-shell--state)
     :block-id "restore_fallback"
     :body (agent-shell--make-boxed-message
            :text (format "Warning: %s unsupported. Using %s loading"
                          agent-shell-session-restore-verbosity
                          (agent-shell--effective-restore-verbosity (agent-shell--state))))))
  (let ((use-load (agent-shell--use-session-load-p (agent-shell--state))))
    (when (and use-load (agent-shell--has-pending-restore-p (agent-shell--state)))
      (map-put! (agent-shell--state) :pending-restore
                (agent-shell--make-pending-restore session-id)))
    (agent-shell--send-restore-request
     :request (agent-shell--make-session-restore-request
               :session-id session-id :use-load use-load)
     :on-success (lambda (acp-load-response)
                   (agent-shell--set-session-from-response
                    :acp-response acp-load-response
                    :acp-session-id session-id)
                   (agent-shell--use-session-transcript session-id)
                   (agent-shell--update-bootstrapping-fragment
                    :state (agent-shell--state)
                    :block-id "resumed_session"
                    :label-left (format "%s %s"
                                        (agent-shell--make-status-kind-label :status "completed")
                                        (propertize "Resuming session" 'font-lock-face 'agent-shell-section-heading))
                    :expanded t
                    :body (or session-title session-id ""))
                   ;; Replay after bootstrapping fragments (e.g. `Available
                   ;; models') so they sit above the restored conversation.
                   (agent-shell--finalize-session-init
                    :on-session-init (lambda ()
                                       (agent-shell--render-pending-restore (agent-shell--state))
                                       (funcall on-session-init))))
     :on-failure (lambda (acp-error _raw-message)
                   (map-put! (agent-shell--state) :pending-restore nil)
                   (if on-failure
                       (funcall on-failure)
                     (agent-shell--fail-shell
                      (agent-shell--resume-failure-message
                       :session-id session-id
                       :reason (map-elt acp-error 'message))))))))

(defun agent-shell--fork-message-meta (message-id)
  "Return an AIR `_meta' fragment forking up to MESSAGE-ID.

This is claude-agent-acp's fork-point extension: without it, `session/fork'
always forks from the session's latest turn.  Ignored by agents that
don't implement it, which fork from the latest turn as usual.  The wire
shape is `_meta.jetbrains.air.fork = {version: 1, messageId: MESSAGE-ID}'."
  (list (cons 'jetbrains
              (list (cons 'air
                          (list (cons 'fork
                                      (list (cons 'version 1)
                                            (cons 'messageId message-id)))))))))

(defun agent-shell--fork-request-meta (session-meta message-id)
  "Return the `_meta' for a `session/fork' request.

SESSION-META is the agent config's `:session-meta'.  MESSAGE-ID, when
non-nil, adds the fork point; see `agent-shell--fork-message-meta'.

Also asks the agent to title the fork after its own turns once it has
taken one: left alone, claude-agent-acp names a fork after its parent,
which says where it came from rather than what it went on to be about.
The key is only sent when SESSION-META lacks it, so a config that already
sets it is not repeated.  Agents that do not know it ignore it."
  (append session-meta
          (unless (assq 'generateSessionTitle session-meta)
            (list (cons 'generateSessionTitle t)))
          (when message-id (agent-shell--fork-message-meta message-id))))

(cl-defun agent-shell--make-session-fork-request (&key session-id cwd mcp-servers meta
                                                      system-prompt cursor-id)
  "Return a `session/fork' request, forking before CURSOR-ID when given.

SESSION-ID, CWD, MCP-SERVERS, META and SYSTEM-PROMPT are as in
`acp-make-session-fork-request'.  CURSOR-ID is a session cursor the
agent announced with the `fork' capability (the session cursors RFD):
the fork copies the history before it.

  (agent-shell--make-session-fork-request
   :session-id \"s1\" :cwd \"/tmp\" :cursor-id \"before:u2\")
  ;; => ((:method . \"session/fork\")
  ;;     (:params . ((sessionId . \"s1\") (cwd . \"/tmp\")
  ;;                 (mcpServers . []) (cursorId . \"before:u2\"))))"
  (acp-make-session-fork-request
   :session-id session-id
   :cursor-id cursor-id
   :cwd cwd
   :mcp-servers mcp-servers
   :meta meta
   :system-prompt system-prompt))

(cl-defun agent-shell--initiate-session-fork-by-id (&key session-id message-id cursor-id
                                                         shell-buffer on-session-init)
  "Fork session SESSION-ID with SHELL-BUFFER and ON-SESSION-INIT.
MESSAGE-ID, when given, forks up to that message rather than the
session's latest turn; see `agent-shell--fork-message-meta'.  CURSOR-ID,
when given, forks before that session cursor instead."
  (agent-shell--update-bootstrapping-fragment
   :state (agent-shell--state)
   :block-id "starting"
   :body (format "\n\nForking session %s..." session-id)
   :append t)
  (agent-shell--send-request
   :state (agent-shell--state)
   :client (map-elt (agent-shell--state) :client)
   :request (agent-shell--with-additional-directories
             (agent-shell--make-session-fork-request
              :session-id session-id
              :cwd (agent-shell--resolve-path (agent-shell-cwd))
              :mcp-servers (agent-shell--mcp-servers)
              :meta (agent-shell--fork-request-meta
                     (map-nested-elt (agent-shell--state) '(:agent-config :session-meta))
                     (unless cursor-id message-id))
              :system-prompt (agent-shell--system-prompt)
              :cursor-id cursor-id))
   :buffer (current-buffer)
   :on-success (lambda (acp-fork-response)
                 (let ((new-session-id (map-elt acp-fork-response 'sessionId)))
                   (unless new-session-id
                     (error "Fork response missing sessionId"))
                   (agent-shell--emit-event
                    :event 'session-selected
                    :data (list (cons :session-id new-session-id)))
                   (agent-shell--set-session-from-response
                    :acp-response acp-fork-response
                    :acp-session-id new-session-id)
                   (agent-shell--fork-transcript :session-id session-id
                                                 :cursor-id cursor-id)
                   (agent-shell--update-bootstrapping-fragment
                    :state (agent-shell--state)
                    :block-id "forked_session"
                    :label-left (format "%s %s"
                                        (agent-shell--make-status-kind-label :status "completed")
                                        (propertize "Forked session" 'font-lock-face 'agent-shell-section-heading))
                    :expanded t
                    :body (or new-session-id ""))
                   ;; The fork is already active, so only load it when that
                   ;; replays history.  Resuming would add nothing.
                   (if (and agent-shell-session-fork-restore-history
                            (agent-shell--use-session-load-p (agent-shell--state)))
                       (agent-shell--initiate-session-resume-by-id
                        :session-id new-session-id
                        :on-session-init on-session-init
                        ;; The fork itself succeeded, so stay on it rather
                        ;; than failing the shell.
                        :on-failure (lambda ()
                                      (let ((text "Couldn't restore forked session history."))
                                        (message "%s" text)
                                        (agent-shell--update-bootstrapping-fragment
                                         :state (agent-shell--state)
                                         :block-id "fork_load_failed"
                                         :body (agent-shell--make-boxed-message
                                                :text (concat "Warning: " text))))
                                      (agent-shell--finalize-session-init
                                       :on-session-init on-session-init)))
                     (agent-shell--finalize-session-init :on-session-init on-session-init))))
   :on-failure (agent-shell--make-bootstrap-failure-handler
                :state (agent-shell--state)
                :shell-buffer shell-buffer
                :failure (format "Couldn't fork session %s" session-id))))

;;;; AIR session index

;; The AIR session index (claude-agent-acp's `sessionIndex') carries
;; `session/list' options in the request's `_meta.jetbrains.air'.  These
;; are expected to become standard ACP fields; keep them together here.

(defun agent-shell--session-index-list-options (archived)
  "Return the AIR `session/list' options listing ARCHIVED sessions.

ARCHIVED is nil (the agent's default, unarchived only), \"unarchived\",
\"archived\" or \"all\".  `includeWorktrees' follows
`agent-shell-session-list-include-worktrees' and is omitted when nil,
since nil would serialize as {} rather than false, which the agent
rejects.

  (let ((agent-shell-session-list-include-worktrees t))
    (agent-shell--session-index-list-options \"all\"))
  ;; => ((limit . 200) (includeWorktrees . t) (archived . \"all\"))"
  `((limit . 200)
    ,@(when agent-shell-session-list-include-worktrees
        '((includeWorktrees . t)))
    ,@(when archived `((archived . ,archived)))))

(cl-defun agent-shell--make-session-list-request (&key cwd cursor index-options)
  "Return a `session/list' request for CWD, starting at CURSOR.

Produces the same request as `acp-make-session-list-request', plus the
AIR session index's list options when INDEX-OPTIONS is non-nil (see
`agent-shell--session-index-list-options').  Built here rather than in
acp.el so that agent-shell need not wait on an acp.el release.  The
agent binds a cursor to the options it was issued for, so every page
must carry the same INDEX-OPTIONS.

  (agent-shell--make-session-list-request :cwd \"/tmp/\")
  ;; => ((:method . \"session/list\")
  ;;     (:params (cwd . \"/tmp\")))

  (agent-shell--make-session-list-request
   :cwd \"/tmp/\" :cursor \"c\" :index-options \='((limit . 200)))
  ;; => ((:method . \"session/list\")
  ;;     (:params (cwd . \"/tmp\") (cursor . \"c\")
  ;;              (_meta (jetbrains (air (version . 1)
  ;;                                     (list (limit . 200)))))))"
  (unless cwd
    (error ":cwd is required"))
  `((:method . "session/list")
    ;; directory-file-name removes any trailing /
    (:params . ((cwd . ,(directory-file-name (expand-file-name cwd)))
                ,@(when cursor `((cursor . ,cursor)))
                ,@(when index-options
                    `((_meta . ((jetbrains . ((air . ((version . 1)
                                                      (list . ,index-options)))))))))))))

(cl-defun agent-shell--list-sessions (&key state cwd buffer cursor seen-cursors
                                           sessions archived index-options
                                           (page-limit agent-shell-session-list-page-limit)
                                           on-success on-failure)
  "Fetch all session/list pages for CWD using STATE and BUFFER.

When STATE has `:supports-session-index', the request asks the agent for
pages of up to 200 sessions, ordered by last prompt, filtered by
ARCHIVED (nil, \"unarchived\", \"archived\" or \"all\"; see
`agent-shell--session-index-list-options').  Otherwise ARCHIVED is
ignored and the agent lists its default sessions.

CURSOR, SEEN-CURSORS, SESSIONS and INDEX-OPTIONS carry pagination state
between requests; INDEX-OPTIONS is computed on the first page and resent
unchanged, since the agent rejects a cursor with other options.
SEEN-CURSORS also counts the pages fetched so far: every page past the
first is reached through exactly one cursor, so this request is for
page (1+ (length SEEN-CURSORS)).  PAGE-LIMIT is nil to fetch all
pages, or a positive integer limiting the number of requests.  Call
ON-SUCCESS with the fetched sessions when the agent omits `nextCursor'
or PAGE-LIMIT is reached.  Call ON-FAILURE with the ACP error and raw
message when a request fails or the agent repeats a cursor."
  (agent-shell--validate-session-list-page-limit page-limit)
  (when (and (not cursor) (map-elt state :supports-session-index))
    (setq index-options (agent-shell--session-index-list-options archived)))
  (agent-shell--send-request
   :state state
   :client (map-elt state :client)
   :request (agent-shell--make-session-list-request
             :cwd cwd :cursor cursor :index-options index-options)
   :buffer buffer
   :on-success
   (lambda (acp-response)
     (let ((all-sessions (append sessions
                                 (append (or (map-elt acp-response 'sessions) '()) nil)))
           (next-cursor (map-elt acp-response 'nextCursor)))
       (cond
        ((or (not next-cursor)
             (and page-limit (>= (1+ (length seen-cursors)) page-limit)))
         (funcall on-success all-sessions))
        ((seq-contains-p seen-cursors next-cursor #'equal)
         (funcall on-failure
                  '((message . "Agent repeated a session/list cursor"))
                  nil))
        (t
         (agent-shell--list-sessions
          :state state
          :cwd cwd
          :buffer buffer
          :cursor next-cursor
          :seen-cursors (cons next-cursor seen-cursors)
          :sessions all-sessions
          :archived archived
          :index-options index-options
          :page-limit page-limit
          :on-success on-success
          :on-failure on-failure)))))
   :on-failure on-failure))

(cl-defun agent-shell--select-session-via-function (&key acp-sessions offer-archived)
  "Return the session `agent-shell-session-strategy' picks from ACP-SESSIONS.

The strategy must be a function.  Returns a session alist to load, nil
to start a new session, or a picker keyword such as `:other-shell' (see
`agent-shell--prompt-select-session').  A session ID not found in
ACP-SESSIONS yields a minimal alist holding just its `sessionId'.
OFFER-ARCHIVED is passed to `agent-shell--prompt-select-session' when
the function returns `prompt'.

For example, with a function returning (session-id . \"abc\"):

  (agent-shell--select-session-via-function :acp-sessions nil)
  => \\='((sessionId . \"abc\"))"
  (pcase (funcall agent-shell-session-strategy
                  (list (cons :sessions acp-sessions)))
    ('new nil)
    ('latest (seq-first acp-sessions))
    ('prompt (agent-shell--prompt-select-session acp-sessions offer-archived))
    (`(session-id . ,(and id (pred stringp)))
     (or (seq-find (lambda (acp-session)
                     (equal (map-elt acp-session 'sessionId) id))
                   acp-sessions)
         (list (cons 'sessionId id))))
    (result
     (user-error "`agent-shell-session-strategy' function returned an unsupported value: %S"
                 result))))

(cl-defun agent-shell--initiate-session-list-and-load (&key shell-buffer on-session-init archived)
  "Try loading latest existing session with SHELL-BUFFER and ON-SESSION-INIT.

ARCHIVED is passed to `agent-shell--list-sessions'.  With the session
index, the picker offers to list archived sessions too, which calls this
again with ARCHIVED \"all\"."
  (with-current-buffer (map-elt (agent-shell--state) :buffer)
    (agent-shell--update-bootstrapping-fragment
     :state (agent-shell--state)
     :block-id "starting"
     :body (if archived
               "\n\nLooking for archived sessions too..."
             "\n\nLooking for existing sessions...")
     :append t))
  (agent-shell--emit-event :event 'session-list)
  (agent-shell--list-sessions
   :state (agent-shell--state)
   :cwd (agent-shell--resolve-path (agent-shell-cwd))
   :buffer (current-buffer)
   :archived archived
   :on-success (lambda (acp-sessions)
                 ;; The session index already orders by last prompt, which
                 ;; re-sorting by `updatedAt' would undo.
                 (let ((acp-sessions (if (map-elt (agent-shell--state) :supports-session-index)
                                         acp-sessions
                                       (agent-shell--sort-sessions-by-recency acp-sessions))))
                   (condition-case nil
                       (let* ((acp-session
                               (pcase agent-shell-session-strategy
                                 ('new-deferred nil)
                                 ('new nil)
                                 ('latest (seq-first acp-sessions))
                                 ('prompt (agent-shell--prompt-select-session
                                           acp-sessions
                                           (and (map-elt (agent-shell--state) :supports-session-index)
                                                (not archived))))
                                 ((pred functionp)
                                  (agent-shell--select-session-via-function
                                   :acp-sessions acp-sessions
                                   :offer-archived (and (map-elt (agent-shell--state) :supports-session-index)
                                                        (not archived))))
                                 (_ (message "Unknown session strategy '%s', starting a new session"
                                             agent-shell-session-strategy)
                                    nil))))
                         (when (eq acp-session :show-archived)
                           (agent-shell--initiate-session-list-and-load
                            :shell-buffer shell-buffer
                            :on-session-init on-session-init
                            :archived "all"))
                         (when (eq acp-session :delete-session)
                           (agent-shell--delete-session-from-picker
                            :acp-sessions acp-sessions
                            :on-done (lambda ()
                                       (agent-shell--initiate-session-list-and-load
                                        :shell-buffer shell-buffer
                                        :on-session-init on-session-init
                                        :archived archived))))
                         (unless (memq acp-session '(:other-shell :show-archived :delete-session))
                           (let ((acp-session-id (and acp-session
                                                      (map-elt acp-session 'sessionId))))
                             (agent-shell--emit-event
                              :event 'session-selected
                              :data (list (cons :session-id acp-session-id)))
                             (if acp-session-id
                                 (let ((use-load (agent-shell--use-session-load-p (agent-shell--state))))
                                   (agent-shell--update-bootstrapping-fragment
                                    :state (agent-shell--state)
                                    :block-id "starting"
                                    :body (format "\n\nLoading session %s..." acp-session-id)
                                    :append t)
                                   (unless (eq (agent-shell--effective-restore-verbosity (agent-shell--state))
                                               agent-shell-session-restore-verbosity)
                                     (agent-shell--update-bootstrapping-fragment
                                      :state (agent-shell--state)
                                      :block-id "restore_fallback"
                                      :body (agent-shell--make-boxed-message
                                             :text (format "Warning: %s unsupported. Using %s loading"
                                                           agent-shell-session-restore-verbosity
                                                           (agent-shell--effective-restore-verbosity (agent-shell--state))))))
                                   (when (and use-load
                                              (agent-shell--has-pending-restore-p (agent-shell--state)))
                                     (map-put! (agent-shell--state) :pending-restore
                                               (agent-shell--make-pending-restore acp-session-id)))
                                   (agent-shell--send-restore-request
                                    :request (agent-shell--make-session-restore-request
                                              :session-id acp-session-id :use-load use-load)
                                    :on-success (lambda (acp-load-response)
                                                  (agent-shell--set-session-from-response
                                                   :acp-response acp-load-response
                                                   :acp-session-id acp-session-id)
                                                  (agent-shell--use-session-transcript acp-session-id)
                                                  (agent-shell--update-bootstrapping-fragment
                                                   :state (agent-shell--state)
                                                   :block-id "resumed_session"
                                                   :label-left (format "%s %s"
                                                                       (agent-shell--make-status-kind-label :status "completed")
                                                                       (propertize "Resuming session" 'font-lock-face 'agent-shell-section-heading))
                                                   :expanded t
                                                   :body (or (map-elt acp-session 'title) ""))
                                                  ;; Replay after bootstrapping fragments (e.g.
                                                  ;; `Available models') so they sit above the
                                                  ;; restored conversation.
                                                  (agent-shell--finalize-session-init
                                                   :on-session-init (lambda ()
                                                                      (agent-shell--render-pending-restore (agent-shell--state))
                                                                      (funcall on-session-init))))
                                    :on-failure (lambda (acp-error _raw-message)
                                                  (map-put! (agent-shell--state) :pending-restore nil)
                                                  ;; So `agent-shell-reload' can retry it.
                                                  (map-put! (agent-shell--state) :resume-session-id acp-session-id)
                                                  (agent-shell--fail-shell
                                                   (agent-shell--resume-failure-message
                                                    :session-id acp-session-id
                                                    :reason (map-elt acp-error 'message))))))
                               (agent-shell--initiate-new-session
                                :shell-buffer shell-buffer
                                :on-session-init on-session-init)))))
                     (quit
                      (agent-shell--emit-event :event 'session-selection-cancelled)))))
   :on-failure (lambda (_acp-error _raw-message)
                 (agent-shell--update-bootstrapping-fragment
                  :state (agent-shell--state)
                  :block-id "restore_fallback"
                  :body (agent-shell--make-boxed-message
                         :text "Warning: Could not list existing sessions. Starting new"))
                 (agent-shell--initiate-new-session
                  :shell-buffer shell-buffer
                  :on-session-init on-session-init))))

(defun agent-shell--eval-dynamic-values (obj)
  "Recursively evaluate any lambda values in OBJ.
Named functions (symbols) are not evaluated to avoid accidentally
calling external symbols."
  (cond
   ((and (functionp obj) (not (symbolp obj))) (agent-shell--eval-dynamic-values (funcall obj)))
   ((consp obj)
    (cons (agent-shell--eval-dynamic-values (car obj))
          (agent-shell--eval-dynamic-values (cdr obj))))
   (t obj)))

(cl-defun agent-shell--make-mcp-server (&key overrides)
  "Construct a normalized MCP server alist for JSON serialization.

OVERRIDES is a user-supplied server alist whose values replace
the schema defaults.  The transport type is inferred from the
`type' key in OVERRIDES: \"http\" or \"sse\" selects the HTTP/SSE
schema (name, type, url, headers); any other value selects the
default stdio schema (name, command, args, env).

Collection fields default to empty vectors so JSON serialization
produces arrays.  List values in OVERRIDES are converted to
vectors; keys not in the schema are appended to preserve any
user-provided fields.

Example:

  (agent-shell--make-mcp-server
   :overrides \\='((name . \"fs\") (command . \"npx\")))
  => ((name . \"fs\") (command . \"npx\") (args . []) (env . []))"
  (let ((normalized (if (member (map-elt overrides 'type) '("http" "sse"))
                        (list (cons 'name nil)
                              (cons 'type nil)
                              (cons 'url nil)
                              (cons 'headers []))
                      (list (cons 'name nil)
                            (cons 'command nil)
                            (cons 'args [])
                            (cons 'env [])))))
    (map-do (lambda (key value)
              (when (listp value)
                (setq value (vconcat value)))
              (if (map-contains-key normalized key)
                  (map-put! normalized key value)
                (setq normalized (append normalized (list (cons key value))))))
            overrides)
    normalized))

(defun agent-shell--mcp-servers ()
  "Return normalized MCP servers configuration for JSON serialization.

The agent config's `:mcp-servers' take precedence over the global
`agent-shell-mcp-servers'.  Each entry is normalized via
`agent-shell--make-mcp-server'."
  (when-let* ((servers (or (map-nested-elt agent-shell--state '(:agent-config :mcp-servers))
                           agent-shell-mcp-servers)))
    (apply #'vector
           (mapcar (lambda (server)
                     (agent-shell--make-mcp-server
                      :overrides (agent-shell--eval-dynamic-values server)))
                   servers))))

(defun agent-shell--system-prompt ()
  "Return the system prompt string to send with session requests, or nil.

That is `agent-shell-builtin-system-prompt', followed by the agent
config's `:system-prompt' or else the global `agent-shell-system-prompt'.
Return nil if the agent does not advertise the `systemPrompt' session
capability, or if all of these are nil.

For example, with the built-in prompt \"A\" and
`agent-shell-system-prompt' \"B\", this returns \"A\\n\\nB\"."
  (when-let* (((map-elt agent-shell--state :supports-system-prompt))
              (prompts (seq-remove #'null
                                   (list agent-shell-builtin-system-prompt
                                         (or (map-nested-elt agent-shell--state '(:agent-config :system-prompt))
                                             agent-shell-system-prompt)))))
    (string-join prompts "\n\n")))

(defun agent-shell--ignored-system-prompt-warning ()
  "Return a warning naming the user's system prompt the agent ignores, or nil.

Only prompts the user configured count, not
`agent-shell-builtin-system-prompt'.  Return nil if the agent
advertises the `systemPrompt' session capability or no prompt is
configured.

For example, for an agent named \"Gemini\" lacking the capability, with
`agent-shell-system-prompt' set, this returns \"Gemini does not support
system prompts, ignoring `agent-shell-system-prompt'\"."
  (when-let* (((not (map-elt agent-shell--state :supports-system-prompt)))
              (ignored (cond
                        ((map-nested-elt agent-shell--state '(:agent-config :system-prompt))
                         "its agent config's :system-prompt")
                        (agent-shell-system-prompt
                         "`agent-shell-system-prompt'"))))
    (format "%s does not support system prompts, ignoring %s"
            (map-nested-elt agent-shell--state '(:agent-config :mode-line-name))
            ignored)))

(cl-defun agent-shell--filter-notice (&key text)
  "Return notice TEXT as `agent-shell-notice-filter-function' displays it.

Return nil if the notice should be dropped.  The filter sees TEXT
without its trailing newline, and the returned text always ends in one.

A filter that signals or returns a non-string is reported via `message'
and TEXT is displayed unfiltered, so a broken filter never loses
notices.

For example, with `agent-shell-notice-filter-function' set to upcase
the text:

  (agent-shell--filter-notice :text \"rate limited\\n\")
  ;; => \"RATE LIMITED\\n\""
  (let* ((text (string-remove-suffix "\n" text))
         (filtered (condition-case-unless-debug err
                       (if agent-shell-notice-filter-function
                           (funcall agent-shell-notice-filter-function
                                    `((:text . ,text)))
                         text)
                     (error
                      (message "`agent-shell-notice-filter-function' failed: %S" err)
                      text))))
    (cond
     ((null filtered)
      nil)
     ((stringp filtered)
      (concat filtered "\n"))
     (t
      (message "`agent-shell-notice-filter-function' must return a string or nil, got: %S"
               filtered)
      (concat text "\n")))))

(cl-defun agent-shell--subscribe-to-client-events (&key state)
  "Subscribe SHELL and STATE to ACP events."
  (acp-subscribe-to-errors
   :client (map-elt state :client)
   :on-error (lambda (acp-error)
               (when-let* ((text (agent-shell--filter-notice
                                  :text (or (map-elt acp-error 'message)
                                            (map-elt acp-error 'data)
                                            "Something is up ¯\\_ (ツ)_/¯"))))
                 (agent-shell--update-fragment
                  :state state
                  :block-id (format "%s-notices"
                                    (map-elt state :request-count))
                  :label-left (propertize "Notices" 'font-lock-face 'agent-shell-section-heading)
                  :body text
                  :append t
                  :above-last-prompt (not (shell-maker-busy))))))
  (acp-subscribe-to-notifications
   :client (map-elt state :client)
   :on-notification (lambda (acp-notification)
                      (let* ((adapted-notification
                              (agent-shell--adapt-notification
                               :state state
                               :acp-notification acp-notification))
                             (args `((:state . ,state)
                                     (:acp-notification . ,adapted-notification))))
                        ;; Before the first prompt, notifications come from
                        ;; starting the agent or loading a session.
                        (when (> (map-elt state :request-count) 0)
                          (map-put! state :last-activity-time (current-time)))
                        (unless (or (run-hook-with-args-until-success
                                     'agent-shell-incoming-notification-functions args)
                                    (when-let* ((handler (map-nested-elt state '(:agent-config :notification-handler)))
                                                ((functionp handler)))
                                      (funcall handler args)))
                          (agent-shell--on-notification
                           :state state
                           :acp-notification adapted-notification)))))
  (acp-subscribe-to-requests
   :client (map-elt state :client)
   :on-request (lambda (acp-request)
                 (unless (run-hook-with-args-until-success
                          'agent-shell-incoming-request-functions
                          `((:state . ,state)
                            (:acp-request . ,acp-request)))
                   (agent-shell--on-request :state state :acp-request acp-request)))))

(defun agent-shell--parse-file-mentions (prompt)
  "Parse @ file mentions from PROMPT string.
Returns list of alists with :start, :end, and :path for each mention."
  (let ((mentions '())
        (pos 0))
    (while (string-match (rx (or line-start (not word))
                             "@"
                             (or (seq "\"" (group (+ (not "\""))) "\"")
                                 (group (+ (not space)))))
                         prompt pos)
      (push `((:start . ,(match-beginning 0))
              (:end . ,(match-end 0))
              (:path . ,(when-let* ((path (or (match-string 1 prompt) (match-string 2 prompt))))
                          (substring-no-properties path))))
            mentions)
      (setq pos (match-end 0)))
    (nreverse mentions)))

(cl-defun agent-shell--build-content-blocks (prompt)
  "Build content blocks from the PROMPT."
  (let* ((supports-embedded-context (map-nested-elt agent-shell--state '(:prompt-capabilities :embedded-context)))
         (supports-image (map-nested-elt agent-shell--state '(:prompt-capabilities :image)))
         (mentions (agent-shell--parse-file-mentions prompt))
         (content-blocks '())
         (pos 0))
    (dolist (mention mentions)
      (let* ((start (map-elt mention :start))
             (end (map-elt mention :end))
             (relative-path (map-elt mention :path))
             (expanded-path (expand-file-name relative-path (agent-shell-cwd)))
             (resolved-path (agent-shell--resolve-path expanded-path)))
        ;; Add text before mention
        (when (> start pos)
          (push `((type . "text")
                  (text . ,(substring-no-properties prompt pos start)))
                content-blocks))

        ;; Try to embed or link file
        (condition-case nil
            (let ((file (and (file-readable-p expanded-path)
                             (agent-shell--read-file-content :file-path expanded-path))))
              (cond
               ;; File not readable - keep mention as text
               ((not file)
                (push `((type . "text")
                        (text . ,(substring-no-properties prompt start end)))
                      content-blocks))
               ;; Binary image and image capability supported
               ;; Use ContentBlock::Image
               ((and supports-image (map-elt file :base64-p)
                     (string-prefix-p "image/" (map-elt file :mime-type)))
                (push `((type . "image")
                        (data . ,(map-elt file :content))
                        (mimeType . ,(map-elt file :mime-type))
                        (uri . ,(concat "file://" resolved-path)))
                      content-blocks))
               ;; Small enough, text file capabilities granted and embeddedContext supported
               ;; Use ContentBlock::Resource
               ((and agent-shell-text-file-capabilities supports-embedded-context (map-elt file :size)
                     (< (map-elt file :size) agent-shell-embed-file-size-limit))
                (push `((type . "resource")
                        (resource . ((uri . ,(concat "file://" resolved-path))
                                     (,(if (map-elt file :base64-p) 'blob 'text) . ,(map-elt file :content))
                                     (mimeType . ,(map-elt file :mime-type)))))
                      content-blocks))
               ;; File too large, no text file capabilities granted or embeddedContext not supported
               ;; Use resource link
               (t
                (push `((type . "resource_link")
                        (uri . ,(concat "file://" resolved-path))
                        (name . ,relative-path)
                        (mimeType . ,(map-elt file :mime-type))
                        (size . ,(map-elt file :size)))
                      content-blocks))))
          (error
           ;; On error, just keep the mention as text
           (push `((type . "text")
                   (text . ,(substring-no-properties prompt start end)))
                 content-blocks)))

        (setq pos end)))

    ;; Add remaining text
    (when (< pos (length prompt))
      (push `((type . "text")
              (text . ,(substring-no-properties prompt pos)))
            content-blocks))

    (nreverse content-blocks)))

(cl-defun agent-shell--read-file-content (&key file-path shallow)
  "Read FILE-PATH and return metadata and content as an alist.

When SHALLOW is non-nil, only metadata is returned without loading file content.

Returns an alist with:
  :size - file size in bytes
  :extension - file extension (lowercase)
  :mime-type - MIME type based on extension
  :base64-p - t if content is base64-encoded (binary file), nil otherwise
  :content - file content (omitted when SHALLOW is non-nil)"
  (let* ((ext (downcase (or (file-name-extension file-path) "")))
         (file-size (file-attribute-size (file-attributes file-path)))
         (mime-type (or (agent-shell--image-type-to-mime file-path)
                        (mailcap-extension-to-mime ext)))
         (content-fields
          (unless shallow
            (let* ((raw-content (with-temp-buffer
                                  (set-buffer-multibyte nil)
                                  (insert-file-contents-literally file-path)
                                  (buffer-string)))
                   ;; Same heuristic that git uses
                   (is-binary (string-search "\0" raw-content))
                   (content (if is-binary
                                (base64-encode-string raw-content t)
                              (decode-coding-string raw-content 'undecided t))))
              ;; Set a better default MIME type for unknown extensions
              ;; based on the content
              (unless mime-type
                (setq mime-type (if is-binary "application/octet-stream" "text/plain")))
              `((:base64-p . ,is-binary)
                (:content . ,content))))))
    `((:size . ,file-size)
      (:extension . ,ext)
      (:mime-type . ,(or mime-type "text/plain"))
      ,@content-fields)))

(cl-defun agent-shell--load-image (&key file-path (max-width 200))
  "Load image from FILE-PATH and return the image object.

MAX-WIDTH specifies the maximum width in pixels for the image (default 200).
If FILE-PATH is not an image, returns nil.

An image on another host is displayed from a copy in the cache
directory, `create-image' being unable to read a remote name."
  (when-let* (((display-graphic-p))
              (metadata (agent-shell--read-file-content :file-path file-path :shallow t))
              (mime-type (map-elt metadata :mime-type))
              ;; Check if it's an image type
              (is-image (string-prefix-p "image/" mime-type))
              (type-supported (image-supported-file-p file-path))
              (display-path (agent-shell-markdown--local-image-path
                             :path file-path
                             :image-cache-directory (agent-shell-cache-dir "content"))))
    (create-image display-path nil nil :max-width max-width)))

(defun agent-shell--data-to-cache-file (data extension)
  "Decode base64 DATA to a cache file named by its md5 with EXTENSION.

Returns the file path, or nil when DATA isn't a string or EXTENSION isn't a
plain alphanumeric extension (so an agent-supplied value can't inject a path
or stray characters into the file name).  The md5 name means identical
payloads reuse the same file."
  (when-let* (((stringp data))
              ((stringp extension))
              ((string-match-p "\\`[a-z0-9]+\\'" extension))
              (file (expand-file-name
                     (format "%s.%s" (md5 data) extension)
                     (agent-shell-cache-dir "content"))))
    (unless (file-exists-p file)
      (let ((coding-system-for-write 'binary))
        (write-region (base64-decode-string data) nil file nil 'silent)))
    file))

(defun agent-shell--content-extension (mime-type)
  "Return a plain file extension for MIME-TYPE, or nil.

The extension is the segment after the last `/', lowercased, accepted only
when it is plain alphanumeric -- so vendor/compound types (e.g.
`application/octet-stream' or `image/svg+xml') return nil rather than an
unusable extension.

Examples:

  (agent-shell--content-extension \"audio/wav\")            => \"wav\"
  (agent-shell--content-extension \"application/pdf\")      => \"pdf\"
  (agent-shell--content-extension \"application/octet-stream\") => nil"
  (when (stringp mime-type)
    (let ((tail (downcase (replace-regexp-in-string "\\`.*/" "" mime-type))))
      (and (string-match-p "\\`[a-z0-9]+\\'" tail) tail))))

(defun agent-shell--image-data-to-file (data mime-type)
  "Write base64-encoded image DATA of MIME-TYPE to a cache file.

Returns the file path, or nil when DATA is missing or MIME-TYPE doesn't map
to a known image extension.  The extension is validated against
`image-file-name-extensions'.  The file is written regardless of whether
 Emacs can inline-render the type, so the link remains openable.

Example:

  (agent-shell--image-data-to-file \"iVBORw0KGgo...\" \"image/png\")
  => \"/home/user/.cache/agent-shell/content/<md5>.png\""
  (when-let* (((stringp mime-type))
              (extension (pcase mime-type
                           ("image/svg+xml" "svg")
                           (_ (string-remove-prefix "image/" mime-type))))
              ((seq-contains-p image-file-name-extensions extension)))
    (agent-shell--data-to-cache-file data extension)))

(defconst agent-shell--tool-max-line-length 32768
  "Maximum number of characters in a displayed tool call line.

Longer lines make redisplay and vertical motion crawl (see
https://github.com/xenodium/agent-shell/issues/839).")

(defconst agent-shell--tool-truncation-context-length 200
  "Number of characters kept at each end of a truncated tool call line.")

(defun agent-shell--truncate-tool-lines (text)
  "Shorten long lines in tool call TEXT while preserving line breaks.

Lines longer than `agent-shell--tool-max-line-length' keep
`agent-shell--tool-truncation-context-length' characters at each
end, with an omitted-character count between them.  For example, a
33000-character line reports that 32600 characters were omitted."
  (if (<= (length text) agent-shell--tool-max-line-length)
      text
    (mapconcat (lambda (line)
                 (if (<= (length line) agent-shell--tool-max-line-length)
                     line
                   (format "%s ... [%d characters omitted] ... %s"
                           (substring line 0 agent-shell--tool-truncation-context-length)
                           (- (length line) (* 2 agent-shell--tool-truncation-context-length))
                           (substring line (- agent-shell--tool-truncation-context-length)))))
               (split-string text "\n")
               "\n")))

(defun agent-shell--tool-call-update-output-markdown (acp-update)
  "Return markdown output for ACP-UPDATE, a `tool_call_update' update.

Renders the update's `content' blocks (where the ACP spec carries tool
output) via `agent-shell--content-block-to-markdown'.  Falls back to
`rawOutput.formatted_output' when there are no content blocks.

Returns an empty string when neither carries output.

Examples:

  (agent-shell--tool-call-update-output-markdown
   \\='((content . [((type . \"content\")
                  (content . ((type . \"text\") (text . \"hello\"))))])))
  => \"hello\"

  (agent-shell--tool-call-update-output-markdown
   \\='((rawOutput . ((formatted_output . \"total 0\\n\")))))
  => \"total 0\\n\""
  (let ((content (mapconcat #'agent-shell--content-block-to-markdown
                            (seq-keep (lambda (item) (map-elt item 'content))
                                      (map-elt acp-update 'content))
                            "\n\n"))
        ;; Codex reports terminal output via rawOutput.formatted_output
        ;; and leaves content empty, so completed shell command blocks
        ;; render blank without this fallback.
        ;; See https://github.com/xenodium/agent-shell/pull/763
        (raw-output (map-nested-elt acp-update '(rawOutput formatted_output))))
    (cond ((not (string-empty-p content)) content)
          ;; `rawOutput' is agent-defined free-form JSON, so only
          ;; render formatted_output when it's actually a string.
          ((stringp raw-output) raw-output)
          (t ""))))

(defun agent-shell--content-block-to-markdown (acp-content-block)
  "Return markdown for a `session/update' ACP-CONTENT-BLOCK.

Text blocks return their text.  Image blocks (a content block whose `type'
is \"image\", e.g. an agent returning a screenshot) return a markdown image
so the existing image-rendering path (`agent-shell--render-markdown' with
:render-images t) displays them inline rather than dropping them.

An image block may carry its payload as a `uri' or as base64 `data' (the
spec-required field).  A `uri' (local or remote) is emitted verbatim and
resolved by the renderer, which downloads remote uris on demand (see
`agent-shell-markdown--resolve-image-url').  Base64 `data' is decoded to a
local cache file and emitted as a bare path (not a `file://' URI) so the
renderer resolves it without URI parsing.  An image block with no renderable
payload returns an empty string.

A `resource_link' block returns a markdown link (`name' as the label, `uri'
as the target) so the renderer's link machinery makes it clickable.  An
embedded `resource' block carrying text returns that text as a blockquote.

Binary payloads -- `audio', and an embedded `resource' carrying a `blob' --
are decoded to a cache file and returned as a markdown link.  The cache file
is binary, so the renderer opens it externally (with confirmation) when the
link is followed.

A future block type we don't render yet returns a \"[unsupported content:
TYPE]\" placeholder, so unhandled content stays visible rather than being
silently dropped.

Examples:

  (agent-shell--content-block-to-markdown
   \\='((type . \"text\") (text . \"hello\")))
  => \"hello\"

  (agent-shell--content-block-to-markdown
   \\='((type . \"image\") (uri . \"file:///tmp/shot.png\")))
  => \"\\n\\n![image](file:///tmp/shot.png)\\n\\n\""
  (pcase (map-elt acp-content-block 'type)
    ("text" (or (map-elt acp-content-block 'text) ""))
    ("image"
     (if-let* ((source (or (map-elt acp-content-block 'uri)
                           (agent-shell--image-data-to-file
                            (map-elt acp-content-block 'data)
                            (map-elt acp-content-block 'mimeType)))))
         (format "\n\n![%s](%s)\n\n"
                 (or (map-elt acp-content-block 'name) "image")
                 source)
       ""))
    ("resource_link"
     (if-let* ((uri (map-elt acp-content-block 'uri)))
         (format "\n\n[%s](%s)\n\n" (or (map-elt acp-content-block 'name) uri) uri)
       (or (map-elt acp-content-block 'name) "")))
    ("audio"
     ;; Audio carries only base64 `data' (no uri) -> decode to a cache file
     ;; and link it (labelled \"audio (EXT)\"); the link opens externally
     ;; (binary) when clicked.
     (if-let* ((extension (or (agent-shell--content-extension
                               (map-elt acp-content-block 'mimeType))
                              "bin"))
               (file (agent-shell--data-to-cache-file
                      (map-elt acp-content-block 'data) extension)))
         (format "\n\n[audio (%s)](%s)\n\n" extension file)
       ""))
    ("resource"
     (if-let* ((text (map-nested-elt acp-content-block '(resource text))))
         ;; Embedded text resource -> a blockquote so the content is set apart
         ;; from the agent's prose rather than dropped.
         (concat "\n\n"
                 (mapconcat (lambda (line) (concat "> " line))
                            (split-string text "\n")
                            "\n")
                 "\n\n")
       ;; Embedded binary (blob) resource -> a link to a decoded cache file
       ;; (opens externally when clicked); otherwise a placeholder.
       (if-let* ((file (agent-shell--data-to-cache-file
                        (map-nested-elt acp-content-block '(resource blob))
                        (or (agent-shell--content-extension
                             (map-nested-elt acp-content-block '(resource mimeType)))
                            "bin"))))
           (format "\n\n[%s](%s)\n\n"
                   (if-let* ((uri (map-nested-elt acp-content-block '(resource uri))))
                       (file-name-nondirectory uri)
                     "resource")
                   file)
         (format "[unsupported content: %s]"
                 (or (map-elt acp-content-block 'type) "resource")))))
    (type (format "[unsupported content: %s]" (or type "unknown")))))

(cl-defun agent-shell--collect-attached-files (content-blocks)
  "Collect attached resource uris from CONTENT-BLOCKS."
  (mapcan
   (lambda (content-block)
     (let ((type (map-elt content-block 'type)))
       (cond
        ((equal type "resource") (list (map-nested-elt content-block '(resource uri))))
        ((equal type "resource_link") (list (map-elt content-block 'uri)))
        ((equal type "image") (list (map-elt content-block 'uri)))
        (t nil))))
   content-blocks))

(cl-defun agent-shell--display-attached-files (uris)
  "Display the attached URIS in the buffer."
  (with-current-buffer (map-elt agent-shell--state :buffer)
    (let ((follow (eobp)))
      (agent-shell--update-fragment
       :state agent-shell--state
       :block-id "attached-files"
       :label-left (format "%d file%s attached"
                           (length uris)
                           (if (= (length uris) 1) "" "s"))
       :body (mapconcat (lambda (f) (format "• %s" f))
                        (nreverse uris)
                        "\n")
       :create-new t)
      (when follow
        (goto-char (point-max))))))

(defun agent-shell--set-session-title (title)
  "Set the current session's title to TITLE and emit `session-title-changed'.
Does nothing if TITLE is empty or matches the current value."
  (when (and (stringp title)
             (not (string-empty-p title))
             (not (equal (map-nested-elt agent-shell--state '(:session :title)) title)))
    (map-put! (map-elt agent-shell--state :session) :title title)
    (agent-shell--update-transcript-title title)
    (when (derived-mode-p 'agent-shell-mode)
      (agent-shell--update-header-and-mode-line))
    (when-let* ((viewport-buffer
                 (agent-shell-viewport--buffer
                  :shell-buffer (current-buffer)
                  :existing-only t)))
      (with-current-buffer viewport-buffer
        (agent-shell-viewport--update-header)))
    (agent-shell--emit-event :event 'session-title-changed
                             :data (list (cons :title title)))))

(defun agent-shell--refresh-session-title (&optional _event)
  "Refresh `(:session :title)' by fetching from agent.

Use `_session/batch_get' when advertised, otherwise `session/list'.
Write a non-empty title on the matching session via
`agent-shell--set-session-title'.  If no matching title is returned,
leave the existing title in place."
  (when-let* ((_ (or (map-elt agent-shell--state :supports-session-batch-get)
                      (map-elt agent-shell--state :supports-session-list)))
              (client (map-elt agent-shell--state :client))
              (session-id (map-nested-elt agent-shell--state '(:session :id))))
    (acp-send-request
     :client client
     :request (if (map-elt agent-shell--state :supports-session-batch-get)
                  `((:method . "_session/batch_get")
                    (:params . ((sessionIds . [,session-id]))))
                (agent-shell--make-session-list-request
                 :cwd (agent-shell--resolve-path default-directory)
                 :index-options (when (map-elt agent-shell--state :supports-session-index)
                                  (agent-shell--session-index-list-options nil))))
     :buffer (current-buffer)
     :on-success
     (lambda (acp-response)
       (when-let* ((acp-session (seq-find
                                 (lambda (acp-session)
                                   (equal (map-elt acp-session 'sessionId) session-id))
                                 (append (or (map-elt acp-response 'sessions) '()) nil))))
         (agent-shell--set-session-title (map-elt acp-session 'title)))))))

(defun agent-shell--expand-truncated-regions (prompt)
  "Expand truncated regions in PROMPT marked with `agent-shell-region-id'.
Each marked span is replaced by its `agent-shell-region-text' value."
  (agent-shell-with-work-buffer
    (insert prompt)
    (goto-char (point-min))
    (let (match)
      (while (setq match (text-property-search-forward
                          'agent-shell-region-id nil
                          (lambda (_ val) val)))
        (when-let* ((full-text (get-text-property
                                (prop-match-beginning match)
                                'agent-shell-region-text))
                    (beg (prop-match-beginning match)))
          (delete-region beg (prop-match-end match))
          (goto-char beg)
          (insert full-text))))
    (buffer-string)))

(cl-defun agent-shell--prompt-content-blocks (prompt)
  "Return PROMPT as content blocks, showing whatever files it attaches.

Falls back to a lone text block when PROMPT cannot be parsed, so a
malformed mention costs the mention rather than the whole prompt.

Must be called from the shell buffer: `agent-shell--build-content-blocks'
reads the buffer's prompt capabilities."
  (let ((content-blocks (condition-case nil
                            (agent-shell--build-content-blocks prompt)
                          (error `[((type . "text")
                                    (text . ,(substring-no-properties prompt)))]))))
    (when-let* ((attached-files (agent-shell--collect-attached-files content-blocks)))
      (agent-shell--display-attached-files attached-files))
    content-blocks))

(defun agent-shell--with-file-change-request (state request)
  "Return prompt REQUEST asking which files its turn changes.

Records the request id in STATE for `agent-shell--note-file-changes' to
match.  Returns REQUEST as is when STATE's agent does not advertise the
AIR `agentFileChangeReport' extension."
  (if (map-elt state :supports-file-change-report)
      (let ((request-id (format "agent-shell-%s-%d"
                                (format-time-string "%s-%N")
                                (or (map-elt state :request-count) 0))))
        (setf (map-elt state :file-change-request-id) request-id)
        (list (assq :method request)
              (cons :params
                    (append (map-elt request :params)
                            `((_meta (jetbrains
                                      (air (agentFileChangeReportRequest
                                            (version . 1)
                                            (requestId . ,request-id))))))))))
    request))

(defun agent-shell--note-file-changes (state report)
  "Emit `files-changed' for REPORT, an AIR `agentFileChangeReport'.

Only a report answering STATE's latest request counts, once, and only
when it names files: an unavailable report (a cancelled turn, say)
tells nothing."
  (when (and (map-elt report 'requestId)
             (equal (map-elt report 'requestId)
                    (map-elt state :file-change-request-id)))
    (setf (map-elt state :file-change-request-id) nil)
    (when-let* (((equal (map-elt report 'status) "reported"))
                (paths (append (map-elt report 'paths) nil)))
      (with-current-buffer (map-elt state :buffer)
        (agent-shell--emit-event
         :event 'files-changed
         :data (list (cons :paths (mapcar #'agent-shell--resolve-path paths))
                     (cons :complete (eq (map-elt report 'declaredComplete) t))
                     (cons :truncated (eq (map-elt report 'truncated) t))))))))

(cl-defun agent-shell--send-command (&key prompt shell-buffer)
  "Send PROMPT to agent using SHELL-BUFFER."
  (let* ((expanded-prompt (agent-shell--expand-truncated-regions prompt))
         (content-blocks (agent-shell--prompt-content-blocks expanded-prompt)))
    (when agent-shell-show-busy-indicator
      (agent-shell-heartbeat-start
       :heartbeat (map-elt agent-shell--state :heartbeat)))

    ;; A real turn is starting; drop any out-of-turn debounce so it can't
    ;; stop this turn's indicator mid-flight.
    (when-let* ((timer (map-elt agent-shell--state :out-of-turn-timer))
                ((timerp timer)))
      (cancel-timer timer)
      (map-put! agent-shell--state :out-of-turn-timer nil))

    (agent-shell--cancel-idle-timer)
    (agent-shell--prompt-suggestion-spend agent-shell--state)
    (agent-shell--emit-event :event 'input-submitted
                             :data (list (cons :prompt (substring-no-properties expanded-prompt))))

    (agent-shell--activity-group-note-entry-type agent-shell--state nil)

    ;; Seed the session title with the first user prompt so consumers
    ;; (e.g. agent-shell-manager) have something to display before any
    ;; agent-supplied title arrives.
    (unless (map-nested-elt agent-shell--state '(:session :title))
      (agent-shell--set-session-title (substring-no-properties prompt)))

    (agent-shell--append-transcript
     :text (format "## User (%s)\n\n%s\n\n"
                   (format-time-string "%F %T")
                   (agent-shell--indent-markdown-headers expanded-prompt))
     :file-path agent-shell--transcript-file)

    (when-let* ((viewport-buffer (agent-shell-viewport--buffer
                                  :shell-buffer shell-buffer
                                  :existing-only t)))
      (with-current-buffer viewport-buffer
        ;; Refresh the viewport to show the just-sent prompt, but only
        ;; when it's displaying the latest conversation. Don't interrupt
        ;; prompt crafting (ie. edit mode) or replace history.
        (when (and (derived-mode-p 'agent-shell-viewport-view-mode)
                   (agent-shell-viewport--showing-latest-p))
          (agent-shell-viewport--initialize
           :prompt prompt))))

    (agent-shell--send-request
     :state agent-shell--state
     :client (map-elt agent-shell--state :client)
     :request (agent-shell--with-file-change-request
               agent-shell--state
               (acp-make-session-prompt-request
                :session-id (map-nested-elt agent-shell--state '(:session :id))
                :prompt content-blocks))
     :buffer (current-buffer)
     :on-success (lambda (acp-response)
                   ;; Before the turn-end footer scans the fragment bodies.
                   (agent-shell--flush-stream-render (agent-shell--state))
                   (agent-shell--separate-transcript-after-agent-message
                    :last-entry-type (map-elt (agent-shell--state) :last-entry-type)
                    :file-path agent-shell--transcript-file)
                   ;; Tool call details are no longer needed after
                   ;; a session prompt request is finished, unless
                   ;; their updates are still arriving out of turn.
                   ;; Avoid accumulating them unnecessarily.
                   (agent-shell--forget-turn-tool-calls (agent-shell--state))
                   (agent-shell-elicitation--clear :state (agent-shell--state))
                   ;; The turn is over, so nothing is active any more: fold
                   ;; the last activity group `latest' left expanded.
                   (agent-shell--collapse-expanded-activity-group (agent-shell--state))
                   ;; Extract usage information from response
                   (when (map-elt acp-response 'usage)
                     (agent-shell--save-usage :state (agent-shell--state)
                                               :acp-usage (map-elt acp-response 'usage)
                                               :acp-meta (map-elt acp-response '_meta)))
                   (let ((success (agent-shell--prompt-response-success-p acp-response))
                         (failure (agent-shell--session-failure
                                   (map-elt acp-response '_meta))))
                     (when success
                       (map-put! (agent-shell--state) :usage-fragment-request-count
                                 (map-elt (agent-shell--state) :request-count))
                       (agent-shell--update-usage-fragment :state (agent-shell--state)))
                     (cond
                      (failure
                       (agent-shell--render-session-failure (agent-shell--state) failure))
                      ((not success)
                       (agent-shell--update-fragment
                        :state (agent-shell--state)
                        :block-id (format "%s-stop-reason"
                                          (map-elt (agent-shell--state) :request-count))
                        :body (agent-shell--stop-reason-description
                               (map-elt acp-response 'stopReason))
                        :create-new t)))
                     (agent-shell-heartbeat-stop
                      :heartbeat (map-elt agent-shell--state :heartbeat))
                     ;; No more chunks are coming, so markup the streaming
                     ;; passes held back for one (a trailing image or
                     ;; list item) can render now.  Runs whatever the
                     ;; stop reason: an interrupted turn leaves the same
                     ;; markup raw.
                     (agent-shell--render-deferred-markup)
                     (agent-shell--finish-output :config shell-maker--config
                                                :success t)
                     (let ((data (list (cons :stop-reason (map-elt acp-response 'stopReason))
                                       (cons :usage (map-elt (agent-shell--state) :usage))
                                       (cons :meta (map-elt acp-response '_meta)))))
                       (agent-shell--emit-event
                        :event 'turn-complete
                        :data data)
                       (agent-shell--start-idle-timer :event 'turn-complete :data data))
                     ;; Update viewport header (longer busy)
                     (when-let* ((viewport-buffer (agent-shell-viewport--buffer
                                                   :shell-buffer shell-buffer
                                                   :existing-only t)))
                       (with-current-buffer viewport-buffer
                         ;; Streaming renders into the viewport too, so it
                         ;; holds back the same trailing markup.
                         (when (derived-mode-p 'agent-shell-viewport-view-mode)
                           (agent-shell--render-deferred-markup))
                         (agent-shell-viewport--update-header)))
                     (cond
                      (success
                       (agent-shell--prompt-queue-process-next))
                      ((not (equal (map-elt acp-response 'stopReason) "cancelled"))
                       (agent-shell--prompt-queue-display))
                      ;; Cancelled with nothing queued: nothing to ask.
                      ((not (map-elt (agent-shell--state) :pending-prompts)))
                      ;; A paused queue sends nothing, so a yes would be
                      ;; ignored.  Show how to resume it instead.
                      ((agent-shell--prompt-queue-paused-p)
                       (agent-shell--prompt-queue-display))
                      ((y-or-n-p (format "%s

Continue?" (agent-shell--prompt-queue-summary)))
                       (agent-shell--prompt-queue-process-next))
                      (t
                       (agent-shell--prompt-queue-display :skip-summary t)))))
     :on-failure (lambda (acp-error raw-message)
                   ;; A failed/interrupted turn may have stopped mid
                   ;; agent_message_chunk, leaving the transcript body
                   ;; without a trailing newline.  Separate it so the
                   ;; next section header lands on its own line.
                   (agent-shell--separate-transcript-after-agent-message
                    :last-entry-type (map-elt agent-shell--state :last-entry-type)
                    :file-path agent-shell--transcript-file)
                   (agent-shell--forget-failed-turn agent-shell--state)
                   ;; A permission or form request armed the idle timer,
                   ;; and nothing waits on either any more.
                   (agent-shell--cancel-idle-timer)
                   ;; An interrupted turn leaves no group active either.
                   (agent-shell--collapse-expanded-activity-group agent-shell--state)
                   ;; Display pending requests on failure.
                   (agent-shell--prompt-queue-display)
                   (funcall (agent-shell--make-error-handler :state agent-shell--state :shell-buffer shell-buffer)
                            acp-error raw-message)
                   (agent-shell-heartbeat-stop
                    :heartbeat (map-elt agent-shell--state :heartbeat))
                   ;; Update viewport header (longer busy)
                   (when-let* ((viewport-buffer (agent-shell-viewport--buffer
                                                 :shell-buffer shell-buffer
                                                 :existing-only t)))
                     (with-current-buffer viewport-buffer
                       (agent-shell-viewport--update-header)))))))

;;; Projects

(defun agent-shell-project-buffers (&optional cwd)
  "Return all shell buffers in the same project as current buffer.

CWD is the current buffer's `agent-shell-cwd', which is computed if nil.

A shell whose agent config has a `:launch-cookie-maker' must also have
the launch cookie that maker yields for the current buffer, so shells
sharing a directory but launched with different cookies stay apart."
  (let ((project-root (or cwd (agent-shell-cwd))))
    (seq-filter (lambda (buffer)
                  (and (equal project-root
                              (with-current-buffer buffer
                                (agent-shell-cwd)))
                       (if-let* ((maker (map-nested-elt (buffer-local-value 'agent-shell--state buffer)
                                                        '(:agent-config :launch-cookie-maker))))
                           (equal (agent-shell-launch-cookie buffer)
                                  (funcall maker))
                         t)))
                (agent-shell-buffers))))

(cl-defun agent-shell--shell-buffer (&key viewport-buffer no-error no-create)
  "Get an `agent-shell' buffer for the current project.

Resolution order:
1. If VIEWPORT-BUFFER is provided, derive shell buffer from its name.
2. If inside of a viewport buffer, derive shell buffer from its name.
3. If currently in an `agent-shell-mode' buffer, return it.
4. If there are shells in current project, return the first one found.
5. Otherwise, ask user to pick one.

While `project-switch-project' runs the command for a project, steps 2
and 3 are skipped and step 4 looks in that project.

When NO-CREATE is nil (default), prompt to create a new shell if none exists.
When NO-CREATE is non-nil, return existing shell or nil/error if none exists.
When NO-ERROR is non-nil, return nil instead of raising an error.

Returns a buffer object or nil."
  (let* (;; Computed only when looking for a shell in the current project,
         ;; and reused when creating one (which only happens after that), since
         ;; `agent-shell-cwd-function' may be expensive or interactive.
         (cwd nil)
         ;; A project chosen with `project-switch-project' outranks the
         ;; shell or viewport it was chosen from.
         (shell-buffer (or (when (or viewport-buffer
                                     (not project-current-directory-override))
                             (agent-shell-viewport--shell-buffer
                              (or viewport-buffer (current-buffer))))
                           (if (and (not project-current-directory-override)
                                    (derived-mode-p 'agent-shell-mode))
                               (current-buffer)
                             (seq-first (agent-shell-project-buffers
                                         (setq cwd (if project-current-directory-override
                                                       (agent-shell--new-shell-cwd)
                                                     (agent-shell-cwd)))))))))
    (if shell-buffer
        shell-buffer
      (if no-create
          (unless no-error
            (user-error "No agent shell buffers available for current project"))
        (if (and (eq agent-shell-session-strategy 'new-deferred)
                 (agent-shell-buffers))
            ;; TODO: Consolidate choices with `agent-shell--prompt-select-session'.
            (let* ((choices (agent-shell--apply-session-choices
                             (list (cons "New shell" :new-shell)
                                   (cons "New Downloads shell" :downloads-shell)
                                   (cons "New temp shell" :temp-shell)
                                   (cons "Switch to shell buffer" :other-shell))))
                   (selection (if (length= choices 1)
                                  ;; Only one choice available; follow it without prompting.
                                  (caar choices)
                                (completing-read "Start shell (default: new): " choices nil t))))
              (pcase (map-elt choices selection)
                (:other-shell
                 (agent-shell--read-shell-buffer :prompt "Switch to shell buffer: "))
                (:downloads-shell
                 (agent-shell-new-downloads-shell :no-display t))
                (:temp-shell
                 (agent-shell-new-temp-shell :no-display t))
                (_
                 (agent-shell--start :config (or (agent-shell--auto-preferred-config)
                                                 (agent-shell-select-config
                                                  :prompt "Start new agent: ")
                                                 (error "No agent config found"))
                                     :no-focus t
                                     :new-session t
                                     :cwd cwd))))
          (agent-shell--start :config (or (agent-shell--auto-preferred-config)
                                          (agent-shell-select-config
                                           :prompt "Start new agent: ")
                                          (error "No agent config found"))
                              :no-focus t
                              :new-session t
                              :session-strategy agent-shell-session-strategy
                              :cwd cwd))))))

(defun agent-shell-goto-last-interaction ()
  "Move point to the last interaction in the shell buffer."
  (when-let* ((shell-buffer (agent-shell--shell-buffer)))
    (with-current-buffer shell-buffer
      ;; The last turn's submitted prompt (see `agent-shell--turns'), not
      ;; the last prompt: a steer's prompt starts an exchange but not a
      ;; turn.  `comint-last-input-start' is the fallback for a shell with
      ;; no readable history.
      (goto-char (or (map-elt (car (last (agent-shell--turn-spans))) :position)
                     comint-last-input-start)))))

(defun agent-shell--prompt-begin-position ()
  "Return where the prompt of the interaction at point begins, or nil.

Like `shell-maker--prompt-begin-position', but skips prompt-looking text
inside a response.  `comint-prompt-regexp' is the agent's prompt string
unanchored (for example \"Claude> \"), so a tool result echoing that
string matches it and reports a prompt in the middle of a response.  Only
prompts the shell rendered carry `comint-highlight-prompt', which is what
`shell-maker--re-search-forward-prompt' keys off too."
  (save-excursion
    (let ((begin (ignore-errors (shell-maker--prompt-begin-position))))
      (while (and begin
                  (not (agent-shell--prompt-face-p
                        (get-text-property begin 'font-lock-face))))
        (goto-char begin)
        ;; Strictly backwards, or not at all.  `comint-prompt-regexp' can
        ;; match the empty string -- comint's own default is "^" -- and
        ;; `re-search-backward' then answers with the position it started
        ;; from, so without this the walk repeats that position forever.
        (setq begin (when (and (re-search-backward comint-prompt-regexp nil t)
                               (< (point) begin))
                      (point))))
      begin)))

(defun agent-shell--steered-prompt-p (position)
  "Return non-nil when the prompt beginning at POSITION was steered into a turn.
`agent-shell-experimental--render-steered-prompt' marks the prompts it renders."
  (get-text-property position 'agent-shell-steered-prompt))

(defun agent-shell--turn-spans ()
  "Return the shell's history as turns, oldest first, without their text.

Like `agent-shell--turns', but each turn records only where it lies, so
counting turns or finding one does not copy the whole history: on a
long shell, copying every prompt and response with its properties takes
over a second.  `agent-shell--turn-text' adds a span's text.

A turn is a prompt the user submitted plus every prompt steered into the
turn it started, up to the next submitted prompt.  The shell renders a
steer as a prompt of its own, so `shell-maker--extract-history' and
`shell-maker-history-position' count it as an exchange; the viewport shows
the turn as one page, with each steer's line and answer reading on under
the prompt that started it -- the shape the live mirror already gives it.

Walks the buffer the way `shell-maker-history-position' does, counting an
exchange wherever a prompt's chunk carries an end-of-prompt marker, so a
turn's `:exchanges' index into that count.

Each span is an alist:

  ((:position . POSITION)          ; where the submitted prompt begins
   (:exchanges . (FIRST . LAST))   ; one-based exchange indices it spans
   (:bounds . BOUNDS))             ; per exchange, oldest first:
                                   ; (PROMPT-START COMMAND-START
                                   ;  MARKER-START MARKER-END NEXT-PROMPT)"
  (let ((prompt-regexp (if shell-maker--config
                           (shell-maker-prompt-regexp shell-maker--config)
                         comint-prompt-regexp))
        (index 0)
        spans)
    (save-excursion
      (goto-char (point-min))
      ;; `comint-prompt-regexp' can match the empty string -- comint's own
      ;; default is "^" -- and a search that matches without moving would
      ;; loop here forever, so such a regexp reads as no prompts at all.
      (while (and (not (string-match-p prompt-regexp ""))
                  (shell-maker--re-search-forward-prompt prompt-regexp)
                  (> (point) (match-beginning 0)))
        (let* ((prompt-start (match-beginning 0))
               (command-start (point))
               (next-prompt (save-excursion
                              (if (shell-maker--re-search-forward-prompt prompt-regexp)
                                  (match-beginning 0)
                                (point-max))))
               (end-marker (shell-maker--find-marker
                            "<shell-maker-end-of-prompt>" next-prompt)))
          (when end-marker
            (setq index (1+ index))
            (let ((bounds (list prompt-start command-start
                                (car end-marker) (cdr end-marker) next-prompt)))
              (if (and spans (agent-shell--steered-prompt-p prompt-start))
                  (let ((span (car spans)))
                    (setf (alist-get :bounds span)
                          (append (alist-get :bounds span) (list bounds)))
                    (setcdr (alist-get :exchanges span) index))
                (push (list (cons :position prompt-start)
                            (cons :exchanges (cons index index))
                            (cons :bounds (list bounds)))
                      spans))))
          ;; Always forward: NEXT-PROMPT is at or past point.
          (goto-char (max next-prompt (point))))))
    (nreverse spans)))

(defun agent-shell--turn-text (span)
  "Return SPAN (see `agent-shell--turn-spans') with its text added.

The result is a turn as `agent-shell--turns' describes it.  Prompts and
responses are raw: the viewport's own trimming keeps display padding."
  (pcase-let* ((`(,first . ,steers) (map-elt span :bounds))
               (`(,_ ,command-start ,marker-start ,marker-end ,next-prompt) first)
               (command (buffer-substring command-start marker-start))
               (response (apply #'concat
                                (buffer-substring marker-end next-prompt)
                                (mapcar (pcase-lambda (`(,prompt-start ,_ ,marker-start
                                                                       ,marker-end ,next-prompt))
                                          ;; The steer's prompt string and line as
                                          ;; rendered, then its answer, so the page
                                          ;; reads as the live mirror did.
                                          (concat (buffer-substring prompt-start marker-start)
                                                  (buffer-substring marker-end next-prompt)))
                                        steers))))
    (append (list (cons :prompt (unless (string-empty-p command) command))
                  (cons :response (unless (string-empty-p response) response)))
            span)))

(defun agent-shell--turns ()
  "Return the shell's history as turns, oldest first.

See `agent-shell--turn-spans' for what a turn is.  This copies every
turn's text; callers that need one turn, or only positions, should use
`agent-shell--turn-spans' and `agent-shell--turn-text' instead.

Each turn is an alist:

  ((:prompt . PROMPT)              ; the submitted prompt, or nil if empty
   (:response . RESPONSE)          ; its response, then each steer's prompt
                                   ; line and response, or nil if empty
   (:position . POSITION)          ; where the submitted prompt begins
   (:exchanges . (FIRST . LAST))   ; one-based exchange indices it spans
   (:bounds . BOUNDS))             ; see `agent-shell--turn-spans'"
  (mapcar #'agent-shell--turn-text (agent-shell--turn-spans)))

(defun agent-shell--turn-at-index (index)
  "Return the turn at one-based INDEX (see `agent-shell--turns'), or nil."
  (when-let* (((> index 0))
              (span (nth (1- index) (agent-shell--turn-spans))))
    (agent-shell--turn-text span)))

(defun agent-shell--turn-position ()
  "Return the shell's position in history as turns.

Like `shell-maker-history-position', an alist with `:current' and
`:total', but counting turns (see `agent-shell--turns'): point anywhere in
a steer's exchange is in the turn the steer joined.  Nil with no history."
  (when-let* ((position (shell-maker-history-position))
              (turns (agent-shell--turn-spans)))
    (let* ((exchange (map-elt position :current))
           (current (or (seq-position
                         turns exchange
                         (lambda (turn exchange)
                           (let ((span (map-elt turn :exchanges)))
                             (<= (car span) exchange (cdr span)))))
                        (1- (length turns)))))
      (list (cons :current (1+ current))
            (cons :total (length turns))))))

(defun agent-shell--turn-begin-position ()
  "Return where the turn at point begins, or nil.

The prompt the user submitted, not a steer's: with point in a steer's
exchange, `agent-shell--prompt-begin-position' answers with the steer's
prompt, so walk back to the prompt that started the turn."
  (save-excursion
    (let ((begin (agent-shell--prompt-begin-position)))
      (while (and begin
                  (> begin (point-min))
                  (agent-shell--steered-prompt-p begin))
        (goto-char (1- begin))
        ;; Strictly backwards, or not at all, so a search that answers
        ;; with the same prompt cannot loop.
        (setq begin (let ((earlier (agent-shell--prompt-begin-position)))
                      (and earlier (< earlier begin) earlier))))
      begin)))

(defun agent-shell--shell-response-start ()
  "Return where the response of the turn at point begins.
Return nil when point is not on a turn with a response.  The position
sits right after the first `<shell-maker-end-of-prompt>' delimiter of the
turn, so it aligns with the start of the response text copied into the
viewport.  Past a steer, the shell holds the steer's own delimiter text
and the viewport does not, so offsets from here into the viewport are
exact up to the first steer and a little long after it."
  (save-excursion
    ;; No real prompt at or before point means point sits above the first
    ;; interaction, in the welcome message, where searching forward from
    ;; point still reaches the first response.
    (when-let* ((begin (or (agent-shell--turn-begin-position) (point)))
                ;; Located by property rather than by text: an agent quoting
                ;; the delimiter back writes the same characters without it,
                ;; and the response would then appear to start mid-sentence.
                (marker (text-property-any begin (point-max)
                                           'shell-maker--marker t)))
      (next-single-property-change marker 'shell-maker--marker nil (point-max)))))

(defun agent-shell--point-location (prompt-start response-start)
  "Return point's location as an alist, or nil.
The alist has :region (:prompt or :response) and :offset (point's distance
from that region's start).  :region is :response when point is at or past
RESPONSE-START, else :prompt when at or past PROMPT-START.  PROMPT-START and
RESPONSE-START are buffer positions or nil.

The prompt and response text is shared between a shell and its viewport, so
a location captured in one maps 1:1 into the other.  For example, point 5
characters into the response returns:

  ((:region . :response) (:offset . 5))"
  (cond ((and response-start (>= (point) response-start))
         `((:region . :response) (:offset . ,(- (point) response-start))))
        ((and prompt-start (>= (point) prompt-start))
         `((:region . :prompt) (:offset . ,(- (point) prompt-start))))))

(defun agent-shell-interaction-at-point ()
  "Return the interaction at point in the shell buffer.

In the form:

  ((:prompt . PROMPT)
   (:response . RESPONSE))."
  (when-let* ((shell-buffer (agent-shell--shell-buffer))
              (interaction (with-current-buffer shell-buffer
                             (let* ((on-live-prompt (and comint-last-input-start
                                                         (>= (point) comint-last-input-start)))
                                    ;; The turn point is in: the last one
                                    ;; starting at or before point, or the
                                    ;; first when point sits above it in the
                                    ;; welcome message.  A steer's exchange
                                    ;; is part of the turn it joined.
                                    (spans (agent-shell--turn-spans))
                                    (span (and spans
                                               (or (seq-find (lambda (span)
                                                               (<= (map-elt span :position) (point)))
                                                             (reverse spans))
                                                   (car spans))))
                                    (turn (and span (agent-shell--turn-text span)))
                                    (result (cond
                                             (turn
                                              (cons (map-elt turn :prompt) (map-elt turn :response)))
                                             ;; No prompt this shell can read (a bare
                                             ;; buffer), so the exchange is the turn.
                                             ((shell-maker--command-and-response-at-point :trimmed nil))
                                             ;; Nothing is under point on the live prompt, and
                                             ;; `shell-maker-next-command-and-response' going
                                             ;; backwards from there skips the last response
                                             ;; when it equals the last output, landing one
                                             ;; interaction early.
                                             (on-live-prompt
                                              (car (last (shell-maker--extract-history
                                                          (shell-maker-prompt-regexp shell-maker--config)
                                                          :trimmed nil))))
                                             (t
                                              (shell-maker-next-command-and-response t :trimmed nil)))))
                               (when result
                                 `((:prompt . ,(car result))
                                   (:response . ,(cdr result))))))))
    interaction))

(defun agent-shell--current-shell ()
  "Current shell for viewport or shell buffer."
  (cond ((derived-mode-p 'agent-shell-mode)
         (current-buffer))
        ((or (derived-mode-p 'agent-shell-viewport-view-mode)
             (derived-mode-p 'agent-shell-viewport-edit-mode))
         (seq-first (seq-filter (lambda (shell-buffer)
                                  (equal (agent-shell-viewport--buffer
                                          :shell-buffer shell-buffer
                                          :existing-only t)
                                         (current-buffer)))
                                (agent-shell-buffers))))))

;;;###autoload
(cl-defun agent-shell-shell-buffer (&key viewport-buffer no-error no-create)
  "Return an `agent-shell' buffer for the current context.

A stable public API wrapping the internal resolver, intended for
packages that integrate with `agent-shell' programmatically.

Resolution order: viewport → current buffer → project buffers → prompt user.

VIEWPORT-BUFFER resolves from that viewport's shell buffer.  NO-ERROR
returns nil instead of signaling when none is found.  NO-CREATE skips
creating a buffer.

Example:
  (agent-shell-shell-buffer)
  (agent-shell-shell-buffer :no-error t)"
  (agent-shell--shell-buffer :viewport-buffer viewport-buffer
                             :no-error no-error
                             :no-create no-create))

(defun agent-shell--input ()
  "Return shell input (not yet submitted).
Return nil while the shell is busy and the region past the process mark
holds read-only agent-rendered output (e.g. a permission request) rather
than editable user input."
  (when-let* ((shell-buffer (agent-shell--shell-buffer)))
    (with-current-buffer shell-buffer
      ;; Based on `comint-kill-input' to get latest input.
      (when-let* ((start (or (marker-position comint-accum-marker)
                             (process-mark (get-buffer-process (current-buffer)))))
                  (input (buffer-substring start (point-max)))
                  ((not (string-empty-p (string-trim input))))
                  ;; Editable input only; agent-rendered UI here is read-only.
                  ((not (text-property-not-all start (point-max) 'read-only nil))))
        input))))

;;; Shell

(defun agent-shell-insert-shell-command-output ()
  "Execute a shell command and insert output as a code block.

The command executes asynchronously.  When finished, the output is
inserted into the prompt of the buffer it ran from, shell or viewport.
If the shell is busy with no live prompt, it is sent the way a prompt
is (see `agent-shell--prompt-send')."
  (declare (modes agent-shell-mode
                  agent-shell-viewport-view-mode
                  agent-shell-viewport-edit-mode))
  (interactive)
  (unless (or (derived-mode-p 'agent-shell-viewport-view-mode)
              (derived-mode-p 'agent-shell-viewport-edit-mode)
              (derived-mode-p 'agent-shell-mode))
    (user-error "Not in an `agent-shell' buffer"))
  (let* ((command (read-string "insert command output: "))
         (shell-buffer (or (agent-shell--current-shell)
                           (user-error "No shell available")))
         (destination-buffer (if (or (derived-mode-p 'agent-shell-viewport-view-mode)
                                     (derived-mode-p 'agent-shell-viewport-edit-mode))
                                 (agent-shell-viewport--buffer
                                  :shell-buffer shell-buffer)
                               shell-buffer))
         (output-buffer (with-current-buffer (generate-new-buffer (format "*%s*" command))
                          (insert "$ " command "\n\n")
                          (setq-local buffer-read-only t)
                          (let ((map (make-sparse-keymap)))
                            (define-key map (kbd "q") #'quit-window)
                            (use-local-map map))
                          (current-buffer)))
         (window-config (current-window-configuration))
         ;; Run the command in the shell buffer's directory, not the
         ;; calling buffer's (they differ when invoked from a viewport),
         ;; and through its file handler, so remote (TRAMP) shells
         ;; execute there instead of silently running locally.
         (default-directory (buffer-local-value 'default-directory shell-buffer))
         (proc (make-process
                :name command
                :buffer output-buffer
                :command (with-current-buffer shell-buffer
                           (agent-shell--build-command-for-execution
                            (list shell-file-name
                                  shell-command-switch
                                  ;; Merge stderr into stdout output
                                  ;; (all into output buffer)
                                  (format "%s 2>&1" command))))
                :connection-type 'pipe
                :file-handler t
                :filter
                (lambda (proc output)
                  (when (buffer-live-p (process-buffer proc))
                    (with-current-buffer (process-buffer proc)
                      (let ((inhibit-read-only t))
                        (goto-char (point-max))
                        (insert output)))))
                :sentinel
                (lambda (process _event)
                  (when (memq (process-status process) '(exit signal))
                    (message "Done")
                    (set-window-configuration window-config)
                    (let ((code-block (format "```shell
%s
```" (with-current-buffer output-buffer
       (buffer-string)))))
                      (if (agent-shell--can-insert-into-prompt-p :shell-buffer shell-buffer)
                          (when-let* ((inserted (with-current-buffer destination-buffer
                                                  (agent-shell-insert :text code-block
                                                                      :shell-buffer shell-buffer))))
                            (with-current-buffer (map-elt inserted :buffer)
                              (save-restriction
                                (narrow-to-region (map-elt inserted :start)
                                                  (map-elt inserted :end))
                                (agent-shell--render-markdown))))
                        (with-current-buffer shell-buffer
                          (agent-shell--prompt-send
                           :prompt (agent-shell--prompt-queue-read
                                    :initial (concat code-block "\n\n"))))))
                    (when (buffer-live-p output-buffer)
                      (kill-buffer output-buffer)))))))
    (set-process-query-on-exit-flag proc nil)
    (run-at-time "0.2 sec" nil
                 (lambda ()
                   (unless (equal (process-status proc) 'exit)
                     (agent-shell--display-buffer output-buffer))))))

;;; Completion

(defun agent-shell--file-mention (path)
  "Return PATH as an @ mention `agent-shell--parse-file-mentions' reads whole.

The parser stops a bare mention at the first space, so a path holding
whitespace is quoted.

For example:

  \"src/main.el\"   => \"@src/main.el\"
  \"My Design.png\" => \"@\\\"My Design.png\\\"\""
  (if (string-match-p "[[:space:]]" path)
      (format "@\"%s\"" path)
    (concat "@" path)))

(cl-defun agent-shell--get-files-context (&key files agent-cwd)
  "Process FILES into sendable text with image preview if applicable.

Uses AGENT-CWD to shorten file paths where necessary."
  (when files
    (mapconcat (lambda (file)
                 (when agent-cwd
                   (setq file (expand-file-name file agent-cwd)))
                 (if-let* ((image-display (agent-shell--load-image
                                           :file-path file
                                           :max-width 200)))
                     ;; Propertize text to display the image
                     (agent-shell--make-file-link
                      :label (propertize (agent-shell--file-mention file)
                                         'display image-display
                                         'pointer 'hand
                                         'agent-shell-context-image t
                                         'modification-hooks
                                         ;; Delete entire image if any of it is deleted.
                                         (list (lambda (edit-start edit-end)
                                                 (when-let* (((get-text-property edit-start 'agent-shell-context-image))
                                                             (image-start (or (previous-single-property-change
                                                                               (1+ edit-start) 'agent-shell-context-image)
                                                                              (point-min)))
                                                             (image-end (or (next-single-property-change
                                                                             edit-start 'agent-shell-context-image)
                                                                            (point-max)))
                                                             (inhibit-modification-hooks t))
                                                   (when (> image-end edit-end)
                                                     (delete-region edit-end image-end))
                                                   (when (< image-start edit-start)
                                                     (delete-region image-start edit-start))))))
                      :file file
                      ;; No link face for image (no underline).
                      :face nil
                      :hint "open image")
                   ;; Not an image, insert as normal text
                   (agent-shell--make-file-link
                    :label (if (and agent-cwd (file-in-directory-p file agent-cwd))
                               ;; File within project, shorten path.
                               (propertize (agent-shell--file-mention (file-relative-name file agent-cwd))
                                           'pointer 'hand)
                             (propertize (agent-shell--file-mention file)
                                         'pointer 'hand))
                    :file file
                    :hint "open file")))
               files
               "\n\n")))

(defun agent-shell-send-file (&optional prompt-for-file pick-shell)
  "Insert a file into `agent-shell'.

If visiting a file, send this file.

If invoked from shell, select a project file.

If invoked from `dired', use selection or region files.

With prefix argument PROMPT-FOR-FILE, always prompt for file selection.

When PICK-SHELL is non-nil, prompt for which shell buffer to use."
  (interactive "P")
  (if (and (region-active-p)
           (buffer-file-name))
      (agent-shell-send-region)
    (let* ((in-shell (derived-mode-p 'agent-shell-mode))
           (files (if (or in-shell prompt-for-file)
                      (list (completing-read "Send file: " (agent-shell--project-files)))
                    (or (agent-shell--buffer-files)
                        (when (buffer-file-name)
                          (list (buffer-file-name)))
                        (list (completing-read "Send file: " (agent-shell--project-files)))
                        (user-error "No file to send"))))
           (shell-buffer (when pick-shell
                           (agent-shell--read-shell-buffer
                            :prompt "Send file to shell: "))))
      (agent-shell-insert :text (agent-shell--get-files-context :files files)
                          :shell-buffer shell-buffer))))

(defun agent-shell-send-file-to (&optional prompt-for-file)
  "Like `agent-shell-send-file' but prompt for which shell to use.

With prefix argument PROMPT-FOR-FILE, always prompt for file selection."
  (interactive "P")
  (agent-shell-send-file prompt-for-file t))

(cl-defun agent-shell--buffer-files (&key obvious)
  "Return buffer file(s) or `dired' selected file(s).

Buffer filename is OBVIOUS if its an image."
  (if (and obvious
           (buffer-file-name)
           (image-supported-file-p (buffer-file-name)))
      (list (buffer-file-name))
    (or
     (agent-shell--dired-paths-in-region)
     (dired-get-marked-files))))

(defun agent-shell--dired-paths-in-region ()
  "If `dired' buffer, return region files.  nil otherwise."
  (when (and (equal major-mode 'dired-mode)
             (use-region-p))
    (let ((start (region-beginning))
          (end (region-end))
          (paths))
      (save-excursion
        (save-restriction
          (goto-char start)
          (while (< (point) end)
            ;; Skip non-file lines.
            (while (and (< (point) end) (dired-between-files))
              (forward-line 1))
            (when (dired-get-filename nil t)
              (setq paths (append paths (list (dired-get-filename nil t)))))
            (forward-line 1))))
      paths)))

(defalias 'agent-shell-insert-file #'agent-shell-send-file)

(defalias 'agent-shell-send-current-file #'agent-shell-send-file)

(defun agent-shell-send-other-file ()
  "Prompt to send a file into `agent-shell'.

Always prompts for file selection, even if a current file is available."
  (interactive)
  (agent-shell-send-file t))

(defun agent-shell-send-screenshot (&optional pick-shell)
  "Capture a screenshot and insert it into `agent-shell'.

The screenshot is saved to .agent-shell/screenshots in the shell's
project root.  The captured screenshot file path is then inserted into
the shell prompt.

When PICK-SHELL is non-nil, prompt for which shell buffer to use."
  (interactive)
  (let* ((shell-buffer (if pick-shell
                           (agent-shell--read-shell-buffer
                            :prompt "Send screenshot to shell: ")
                         (agent-shell--shell-buffer)))
         (screenshot-path (agent-shell--capture-screenshot
                           :destination-dir (with-current-buffer shell-buffer
                                              (agent-shell--dot-subdir "screenshots")))))
    (agent-shell-insert
     :text (agent-shell--get-files-context :files (list screenshot-path))
     :shell-buffer shell-buffer)))

(defun agent-shell-send-screenshot-to ()
  "Like `agent-shell-send-screenshot' but prompt for which shell to use."
  (interactive)
  (agent-shell-send-screenshot t))

(defun agent-shell-send-clipboard-image (&optional pick-shell)
  "Paste clipboard image and insert it into `agent-shell'.

May need external utilities.  See
`agent-shell-clipboard-image-handlers' for details.

The image is saved to .agent-shell/screenshots in the shell's project
root.  The saved image file path is then inserted into the shell prompt.

When PICK-SHELL is non-nil, prompt for which shell buffer to use."
  (interactive "P")
  (unless (window-system)
    (user-error "Clipboard image requires a window system"))
  (let* ((shell-buffer (if pick-shell
                           (agent-shell--read-shell-buffer
                            :prompt "Send image to shell: ")
                         (agent-shell--shell-buffer)))
         (image-path (agent-shell--save-clipboard-image
                      :destination-dir (with-current-buffer shell-buffer
                                         (agent-shell--dot-subdir "screenshots")))))
    (agent-shell-insert
     :text (agent-shell--get-files-context :files (list image-path))
     :shell-buffer shell-buffer)))

(defun agent-shell-send-clipboard-image-to ()
  "Like `agent-shell-send-clipboard-image' but prompt for which shell to use."
  (interactive)
  (agent-shell-send-clipboard-image t))

;; Inherit yank's `delete-selection' property so
;; `delete-selection-mode' replaces the active region on paste.
(put 'agent-shell-yank-dwim 'delete-selection 'yank)
(defun agent-shell-yank-dwim (&optional arg)
  "Yank or paste clipboard image into `agent-shell'.

If the clipboard contains an image, save it and insert as file context.
Otherwise, invoke `yank' with ARG as usual.

May need external utilities.  See
`agent-shell-clipboard-image-handlers' for details."
  (declare (modes agent-shell-mode))
  (interactive "*P")
  (if-let* (((window-system))
            (shell-buffer (agent-shell--shell-buffer))
            (image-path (agent-shell--save-clipboard-image
                         :destination-dir (with-current-buffer shell-buffer
                                            (agent-shell--dot-subdir "screenshots"))
                         :no-error t)))
      (agent-shell-insert
       :text (agent-shell--get-files-context :files (list image-path))
       :shell-buffer shell-buffer)
    (yank arg)))

;;; Permissions

(cl-defun agent-shell--append-title-detail (&key text detail)
  "Return TEXT with DETAIL appended, or DETAIL when TEXT is nil.

TEXT is returned as-is when it ends in a fenced code block.  Appending to
the closing fence line would leave the block unterminated and the
markdown renderer would show the fences verbatim.  See
https://github.com/xenodium/agent-shell/issues/767.

For example:

  TEXT \"edit\" and DETAIL \"foo.rs\"
  => \"edit (foo.rs)\"

  TEXT \"```console\\nls -la\\n```\" and DETAIL \"/home/user\"
  => \"```console\\nls -la\\n```\""
  (cond ((null text)
         detail)
        ((string-suffix-p "```" (string-trim-right text))
         text)
        (t
         (concat (string-trim-right text) " (" detail ")"))))

(cl-defun agent-shell--permission-title (&key tool-call)
  "Build a display title for a permission dialog from TOOL-CALL.

Combines the ACP ToolCall \\='title, \\='rawInput-derived command and
filepath, and the structured \\='content and \\='locations fields
\(when the agent provides them) into a user-facing string.

Simple substring deduplication avoids showing the same info
twice when an agent populates both \\='rawInput and \\='content,
or when a \\='locations path is already mentioned in title or
\\='content.

For example:

  TOOL-CALL with title \"edit\" and filepath \"/home/user/foo.rs\"
  => \"edit (foo.rs)\"

  TOOL-CALL with title \"Bash\" and command \"ls -la\"
  => \"```console\\nls -la\\n```\"

  TOOL-CALL with title \"emacs_eval-elisp\", kind \"other\",
  and rawInput ((expression . \"(+ 1 2 3)\"))
  => \"emacs_eval-elisp\\n\\n```\\n(+ 1 2 3)\\n```\"

  TOOL-CALL with title \"Bash\", command \"ls -la\"
  and locations ((path . \"/home/user\"))
  => \"```console\\nls -la\\n```\""
  (let* ((title (map-elt tool-call :title))
         (raw-input (map-elt tool-call :raw-input))
         (command (agent-shell--raw-input-command raw-input))
         (filepath (agent-shell--raw-input-file-path raw-input))
         ;; Fetch tools (eg. OpenCode's webfetch) put the target URL
         ;; under `url'.  Surface it in full below, since the basename
         ;; alone isn't enough to decide whether to allow the request.
         (url (seq-find #'stringp (list (map-elt raw-input 'url))))
         (content-texts
          (delq nil
                (mapcar (lambda (item)
                          (when-let* ((item-text (map-nested-elt item '(content text)))
                                      ((stringp item-text))
                                      ((not (string-empty-p item-text))))
                            item-text))
                        (append (map-elt tool-call :content) nil))))
         (location-paths
          (delq nil
                (mapcar (lambda (loc)
                          (when-let* ((path (map-elt loc 'path))
                                      ((stringp path))
                                      ((not (string-empty-p path))))
                            path))
                        (append (map-elt tool-call :locations) nil))))
         ;; Some agents don't include the command in the
         ;; permission/tool call title, so it's hard to know
         ;; what the permission is actually allowing.
         ;; Display command if needed.
         (text (if (and (stringp title)
                        (stringp command)
                        (not (string-empty-p command))
                        (string-match-p (regexp-quote command) title))
                   title
                 (or command title))))
    ;; Append filename to title when available and not
    ;; already included, so the user can see which file
    ;; the permission applies to.
    (when-let* ((filename (and filepath
                               (file-name-nondirectory filepath)))
                ((not (string-empty-p filename)))
                ((or (not text)
                     (not (string-match-p (regexp-quote filename) text)))))
      (setq text (agent-shell--append-title-detail :text text :detail filename)))
    ;; Append the URL to the title when available and not already
    ;; included, so the user can see which URL the permission applies
    ;; to.  Unlike filepaths, keep the full URL (not just its basename).
    ;; See https://github.com/xenodium/agent-shell/issues/745
    (when-let* ((url)
                ((not (string-empty-p url)))
                ((or (not text)
                     (not (string-match-p (regexp-quote url) text)))))
      (setq text (agent-shell--append-title-detail :text text :detail url)))
    ;; Fence execute commands so the markdown renderer
    ;; renders them verbatim, not as markdown.
    (when (and text
               (equal text command)
               (equal (map-elt tool-call :kind) "execute"))
      (setq text (concat "```console\n" text "\n```")))
    ;; For "other"/unspecified-kind tools (typically MCP), surface
    ;; the `rawInput' value when there is a single stringy field —
    ;; agents like OpenCode put the meaningful detail there
    ;; (e.g. emacs_eval-elisp's `expression') without populating
    ;; the structured `content' channel that Claude Code uses.
    (when-let* (((member (map-elt tool-call :kind) '(nil "other")))
                ((null command))
                ((null filepath))
                ((= (length raw-input) 1))
                (input-value (cdar raw-input))
                ((stringp input-value))
                ((not (string-empty-p input-value)))
                ((or (not text)
                     (not (string-match-p (regexp-quote input-value) text))))
                ((not (seq-find (lambda (c-text)
                                  (string-match-p (regexp-quote input-value) c-text))
                                content-texts))))
      (let ((fenced (agent-shell--format-tool-call-input raw-input)))
        (setq text (if text (concat text "\n\n" fenced) fenced))))
    ;; Fold in ACP `content' text blocks attached to the tool call.
    ;; Skip blocks whose text is already a substring of what we
    ;; have (e.g. Claude mirrors `rawInput.description' in `content').
    (dolist (content-text content-texts)
      (unless (and text
                   (string-match-p (regexp-quote content-text) text))
        (setq text (if text
                       (concat text "\n\n" content-text)
                     content-text))))
    ;; Fold in ACP `locations' paths.  Skip paths (or their
    ;; basenames) already present in the displayed text — covers
    ;; both filesystem paths the `rawInput' branch already
    ;; surfaced and URLs/commands embedded in `content' text.
    (dolist (path location-paths)
      (when-let* ((basename (file-name-nondirectory path))
                  ((or (not text)
                       (not (string-match-p (regexp-quote path) text))))
                  ((or (not text)
                       (equal basename path)
                       (string-empty-p basename)
                       (not (string-match-p (regexp-quote basename) text)))))
        (setq text (agent-shell--append-title-detail :text text :detail path))))
    text))

(cl-defun agent-shell--make-tool-call-permission-text (&key tool-call tool-call-id client state
                                                            source-session-id)
  "Create text to render permission dialog for TOOL-CALL.

TOOL-CALL is the saved tool-call alist; TOOL-CALL-ID identifies it
within STATE.  CLIENT is the ACP client used to send the response.
SOURCE-SESSION-ID, if any, is the subagent the dialog offers to open.

For example:

   ╭─

       ⚠ Tool Permission ⚠

       Add more cowbell

       [ View (v) ] [ Allow (y) ] [ Reject (n) ] [ Always Allow (!) ]


   ╰─"
  (let* ((actions (map-elt tool-call :permission-actions))
         (shell-buffer (map-elt state :buffer))
         (open-source (lambda ()
                        (interactive)
                        (agent-shell-subagents-display state source-session-id)))
         (keymap (let ((map (make-sparse-keymap)))
                   (dolist (action actions)
                     (when-let* ((char (map-elt action :char)))
                       (define-key map (kbd char)
                                   (lambda ()
                                     (interactive)
                                     (agent-shell--send-permission-response
                                      :client client
                                      :request-id (map-elt tool-call :permission-request-id)
                                      :option-id (map-elt action :option-id)
                                      :state state
                                      :tool-call-id tool-call-id
                                      :message-text (map-elt action :option))
                                     (when (equal (map-elt action :kind) "reject_once")
                                       (agent-shell--interrupt-after-reject
                                        shell-buffer tool-call))))))
                   ;; Add diff keybinding if diff info is available
                   (when (map-elt tool-call :diffs)
                     (define-key map "v" (agent-shell--make-diff-viewing-function
                                          :diffs (map-elt tool-call :diffs)
                                          :actions actions
                                          :client client
                                          :request-id (map-elt tool-call :permission-request-id)
                                          :state state
                                          :tool-call-id tool-call-id)))
                   (when source-session-id
                     (define-key map "o" open-source))
                   ;; Add interrupt keybinding.  A subagent's request keeps
                   ;; the reject bound to this key above, as an interrupt
                   ;; would leave it open.
                   (unless (map-elt tool-call :subagent-session-id)
                     (define-key map (kbd "C-c C-c")
                                 (lambda ()
                                   (interactive)
                                   (with-current-buffer shell-buffer
                                     (agent-shell-interrupt t)))))
                   map))
         (title (agent-shell--permission-title :tool-call tool-call))
         ;; Only a request that defaults to no shows its AIR reason: the
         ;; agent sends one with many ordinary requests too.
         (reason-parts (delq nil
                             (list (when (map-elt tool-call :permission-default-to-no)
                                     (map-elt tool-call :permission-description))
                                   (agent-shell-antigravity--format-auto-review-reason
                                    (map-elt tool-call :auto-review)))))
         (reason (when reason-parts
                   (string-join reason-parts "\n")))
         (diff-button (when (map-elt tool-call :diffs)
                        (agent-shell--make-permission-button
                         :text "View (v)"
                         :help "Press v to view diff"
                         :action (agent-shell--make-diff-viewing-function
                                  :diffs (map-elt tool-call :diffs)
                                  :actions actions
                                  :client client
                                  :request-id (map-elt tool-call :permission-request-id)
                                  :state state
                                  :tool-call-id tool-call-id)
                         :keymap keymap
                         :navigatable t
                         :char "v"
                         :option "view diff")))
         (open-button (when source-session-id
                        (agent-shell--make-permission-button
                         :text "Open (o)"
                         :help "Press o to open the subagent"
                         :action open-source
                         :keymap keymap
                         :navigatable t
                         :char "o"
                         :option "open the subagent"))))
    (format "╭─

    %s %s %s%s%s


    %s%s


╰─"
            (propertize agent-shell-permission-icon
                        'font-lock-face 'agent-shell-warning)
            (propertize "Tool Permission" 'font-lock-face 'agent-shell-permission-title)
            (propertize agent-shell-permission-icon
                        'font-lock-face 'agent-shell-warning)
            (if title
                (propertize
                 (format "\n\n\n    %s" title)
                 'font-lock-face 'agent-shell-input)
              "")
            (if reason
                (propertize
                 (concat "\n\n    " (string-replace "\n" "\n    " reason))
                 'font-lock-face 'agent-shell-warning)
              "")
            (mapconcat (lambda (button) (concat button " "))
                       (delq nil (list diff-button open-button))
                       "")
            (mapconcat (lambda (action)
                         (agent-shell--make-permission-button
                          :text (map-elt action :label)
                          :help (map-elt action :label)
                          :action (lambda ()
                                    (interactive)
                                    (agent-shell--send-permission-response
                                     :client client
                                     :request-id (map-elt tool-call :permission-request-id)
                                     :option-id (map-elt action :option-id)
                                     :state state
                                     :tool-call-id tool-call-id
                                     :message-text (format "Selected: %s" (map-elt action :option)))
                                    (when (equal (map-elt action :kind) "reject_once")
                                      (agent-shell--interrupt-after-reject
                                       shell-buffer tool-call)))
                          :keymap keymap
                          :char (map-elt action :char)
                          :option (map-elt action :option)
                          :navigatable t))
                       actions
                       " "))))

(defun agent-shell--interrupt-after-reject (shell-buffer tool-call)
  "Interrupt SHELL-BUFFER's turn, as TOOL-CALL's permission was rejected.

No point in rejecting the change but letting the agent continue (it
doesn't know why you have rejected the change).  May as well interrupt
so you can course-correct.

Does nothing for a subagent's TOOL-CALL: an interrupt would stop the
root's turn, and with some agents every other subagent."
  (unless (map-elt tool-call :subagent-session-id)
    (with-current-buffer shell-buffer
      (agent-shell-interrupt t))))

(cl-defun agent-shell--send-permission-response (&key client request-id option-id cancelled state tool-call-id message-text
                                                      keep-point unanswered)
  "Send a response to a permission request and clean up related dialog UI.
Does nothing if REQUEST-ID was already settled: a request gets one response.

Choose OPTION-ID or CANCELLED (never both).

CLIENT: The ACP client used to send the response.
REQUEST-ID: The ID of the original permission request.
OPTION-ID: The ID of the selected permission option.
CANCELLED: Non-nil if the request was cancelled instead of selecting an option.
STATE: The buffer-local agent-shell session state.
TOOL-CALL-ID: The tool call identifier.
MESSAGE-TEXT: Optional message to display after sending the response.
KEEP-POINT: Non-nil to leave point alone, when the user answered nothing.
UNANSWERED: Non-nil to send nothing, when the agent is gone."
  (unless (and request-id
               (equal request-id (map-nested-elt state (list :tool-calls tool-call-id
                                                             :permission-request-id))))
    (cl-return-from agent-shell--send-permission-response))
  (unless unanswered
    (acp-send-response
     :client client
     :response (acp-make-session-request-permission-response
                :request-id request-id
                :cancelled cancelled
                :option-id option-id)))
  ;; Kill any diff buffer opened for this tool call, suppressing the
  ;; on-exit callback since the permission is already being resolved.
  (when-let* ((diff-buf (map-nested-elt state (list :tool-calls tool-call-id :diff-buffer))))
    (agent-shell-diff-kill-buffer diff-buf))
  ;; Ensure in the shell buffer for state operations, as this
  ;; function may be invoked from a viewport buffer.
  (with-current-buffer (map-elt state :buffer)
    ;; Hide permission after sending response.
    (agent-shell--delete-permission-fragment state tool-call-id)
    ;; Note: Tool call data is no longer deleted here intentionally.
    ;; Subsequent tool_call_update notifications still need the data.
    ;; It gets cleared at end of turn once its group finishes.
    ;;
    ;; Do clear :permission-request-id so consumers can distinguish
    ;; between a pending permission request and one already answered.
    (when-let* ((tool-calls (map-elt state :tool-calls))
                (tool-call (map-elt tool-calls tool-call-id)))
      (map-put! tool-calls tool-call-id
                (map-delete tool-call :permission-request-id))
      ;; A subagent's row read "Needs approval" until now.
      (when-let* ((row (agent-shell--subagent-row-at
                        state (map-elt tool-call :subagent-session-id))))
        (agent-shell--refresh-subagent-row state row)))
    (agent-shell--cancel-idle-timer)
    (agent-shell--emit-event
     :event 'permission-response
     :data (list (cons :request-id request-id)
                 (cons :tool-call-id tool-call-id)
                 (cons :option-id option-id)
                 (cons :cancelled cancelled)))
    (when message-text
      (message "%s" message-text))
    (unless keep-point
      (agent-shell--jump-to-latest-pending-prompt-in-all-buffers :state state))))

(cl-defun agent-shell--resolve-permission-choice-to-action (&key choice actions)
  "Resolve `agent-shell-diff' CHOICE to permission action from ACTIONS.

CHOICE can be \\='accept or \\='reject.
Returns the matching action or nil if no match found."
  (cond
   ((equal choice 'accept)
    (seq-find (lambda (action)
                (string= (map-elt action :kind) "allow_once"))
              actions))
   ((equal choice 'reject)
    (seq-find (lambda (action)
                (string= (map-elt action :kind) "reject_once"))
              actions))
   (t nil)))

(defun agent-shell--diffs-title (diffs)
  "Return a header-line title for DIFFS.

Returns the file name when DIFFS are all of one file, or a \"N files\"
summary when they are of several."
  (let ((files (seq-uniq (mapcar (lambda (diff) (map-elt diff :file)) diffs))))
    (cond ((null diffs) nil)
          ((= (length files) 1)
           (when-let* ((file (car files)))
             (file-name-nondirectory file)))
          (t (format "%d files" (length files))))))

(cl-defun agent-shell--make-diff-viewing-function (&key diffs actions client request-id state tool-call-id)
  "Create a diffing handler for the ACP CLIENT's REQUEST-ID and TOOL-CALL-ID.

DIFFS as per `agent-shell--make-diff-infos'.
ACTIONS as per `agent-shell--make-permission-action'."
  (unless (derived-mode-p 'agent-shell-mode)
    (error "Not in a shell"))
  (let ((shell-buffer (current-buffer)))
    (lambda ()
      (interactive)
      (if-let* ((existing (map-nested-elt state (list :tool-calls tool-call-id :diff-buffer)))
                ((buffer-live-p existing)))
          (if-let* ((revisit (buffer-local-value 'agent-shell-diff-revisit-function
                                                 existing)))
              (with-current-buffer existing
                (funcall revisit))
            (pop-to-buffer existing '((display-buffer-reuse-window
                                       display-buffer-use-some-window
                                       display-buffer-same-window))))
        (let ((diff-buffer
               (funcall
                agent-shell-diff-function
                :shell-buffer shell-buffer
                :diffs diffs
                :title (agent-shell--diffs-title diffs)
                :on-accept (lambda ()
                             (interactive)
                             (let ((action (agent-shell--resolve-permission-choice-to-action
                                            :choice 'accept
                                            :actions actions)))
                               (with-current-buffer shell-buffer
                                 (agent-shell--send-permission-response
                                  :client client
                                  :request-id request-id
                                  :option-id (map-elt action :option-id)
                                  :state state
                                  :tool-call-id tool-call-id
                                  :message-text (map-elt action :option)))))
                :on-reject (lambda ()
                             (interactive)
                             (if (map-nested-elt state (list :tool-calls tool-call-id
                                                             :subagent-session-id))
                                 (let ((action (agent-shell--resolve-permission-choice-to-action
                                                :choice 'reject
                                                :actions actions)))
                                   (with-current-buffer shell-buffer
                                     (agent-shell--send-permission-response
                                      :client client
                                      :request-id request-id
                                      :option-id (map-elt action :option-id)
                                      :cancelled (not action)
                                      :state state
                                      :tool-call-id tool-call-id
                                      :message-text (map-elt action :option))))
                               (when (agent-shell-interrupt-confirmed-p)
                                 (with-current-buffer shell-buffer
                                   (agent-shell-interrupt t)))))
                :on-exit (lambda ()
                           (if-let* ((choice (condition-case nil
                                                 (if (y-or-n-p "Accept changes?")
                                                     'accept
                                                   'reject)
                                               (quit 'ignore)))
                                     (action (agent-shell--resolve-permission-choice-to-action
                                              :choice choice
                                              :actions actions)))
                               (progn
                                 (agent-shell--send-permission-response
                                  :client client
                                  :request-id request-id
                                  :option-id (map-elt action :option-id)
                                  :state state
                                  :tool-call-id tool-call-id
                                  :message-text (map-elt action :option))
                                 (when (eq choice 'reject)
                                   (agent-shell--interrupt-after-reject
                                    shell-buffer
                                    (map-nested-elt state (list :tool-calls tool-call-id)))))
                             (message "Ignored"))))))
          ;; Track the diff buffer in tool-call state so it can be
          ;; cleaned up when the permission is resolved externally.
          (when-let* ((tool-calls (map-elt state :tool-calls)))
            (map-put! tool-calls tool-call-id
                      (map-insert (map-elt tool-calls tool-call-id)
                                  :diff-buffer diff-buffer))))))))

(cl-defun agent-shell--make-permission-button (&key text help action keymap navigatable char option)
  "Create a permission button with TEXT, HELP, ACTION, and KEYMAP.

For example:

  \"[ Allow (y) ]\"

When NAVIGATABLE is non-nil, make button character navigatable.
CHAR and OPTION are used for cursor sensor messages."
  (let ((button (agent-shell--make-button
                 :text text
                 :help help
                 :keymap keymap
                 :action action)))
    (when navigatable
      ;; Make the button character navigatable.
      ;;
      ;; For example, the "y" in:
      ;;
      ;; Graphical: " Allow (y) "
      ;;
      ;; Terminal: "[ Allow (y) ]"
      ;;
      ;; so adjust the offsets accordingly.
      (let ((trailing (if (display-graphic-p) 2 3)))
        (put-text-property (- (length button) (+ trailing 1))
                           (- (length button) trailing)
                           'agent-shell-permission-button t button)
        (put-text-property (- (length button) (+ trailing 1))
                           (- (length button) trailing)
                           'cursor-sensor-functions
                           (list (lambda (_window _old-pos sensor-action)
                                   (when (eq sensor-action 'entered)
                                     (if char
                                         (agent-shell--echo "Press RET or %s to %s" char option)
                                       (agent-shell--echo "Press RET to %s" option)))))
                           button)))
    button))

(defconst agent-shell--permission-kind-order
  '("allow_once" "reject_once" "allow_always" "reject_always")
  "Display order for permission options, by ACP kind.

Agents send options in whichever order they like (some list rejection
first), but the dialog offers allowing before rejecting, unless the
agent marks the request `defaultToNo'.  See
`agent-shell--permission-decline-first-kind-order'.")

(defconst agent-shell--permission-decline-first-kind-order
  '("reject_once" "reject_always" "allow_once" "allow_always")
  "Display order for permission options the agent asks to default to no.

Point lands on the first button, so a stray RET must not approve.")

(defun agent-shell--permission-action-rank (action &optional decline-first)
  "Return the sort rank of ACTION, derived from its ACP kind.

Unknown kinds sort last.  See `agent-shell--permission-kind-order', or
`agent-shell--permission-decline-first-kind-order' when DECLINE-FIRST."
  (let ((order (if decline-first
                   agent-shell--permission-decline-first-kind-order
                 agent-shell--permission-kind-order)))
    (or (seq-position order (map-elt action :kind))
        (length order))))

(defun agent-shell--make-permission-actions (acp-options &optional decline-first)
  "Make actions from ACP-OPTIONS for shell rendering.

Actions are sorted by `agent-shell--permission-kind-order', ignoring the
order the agent sent them in.  When DECLINE-FIRST, as for a request the
agent marks `defaultToNo', they are sorted by
`agent-shell--permission-decline-first-kind-order' instead, and allow
actions get no key, so only RET or a click on one approves.

See `agent-shell--make-permission-action' for ACP-OPTION and return schema."
  (let (acp-seen-kinds)
    (seq-sort (lambda (a b)
                (< (agent-shell--permission-action-rank a decline-first)
                   (agent-shell--permission-action-rank b decline-first)))
              (delq nil (mapcar (lambda (acp-option)
                                  (let ((action (agent-shell--make-permission-action
                                                 :acp-option acp-option
                                                 :acp-seen-kinds acp-seen-kinds
                                                 :no-allow-keys decline-first)))
                                    (push (map-elt acp-option 'kind) acp-seen-kinds)
                                    action))
                                acp-options)))))

(cl-defun agent-shell--make-permission-action (&key acp-option acp-seen-kinds no-allow-keys)
  "Convert a single ACP-OPTION to an action alist.

ACP-OPTION should be a PermissionOption per ACP spec:

  https://agentclientprotocol.com/protocol/schema#permissionoption

  An alist of the form:

  ((\\='kind . \"allow_once\")
   (\\='name . \"Allow\")
   (\\='optionId . \"allow\"))

ACP-SEEN-KINDS is a list of kinds already processed.  If kind is in
ACP-SEEN-KINDS, omit the keybinding to avoid duplicates.  When
NO-ALLOW-KEYS, omit the keybinding of allow kinds as well.

Returns an alist of the form:

  ((:label . \"Allow (y)\")
   (:option . \"Allow\")
   (:char . ?y)
   (:kind . \"allow_once\")
   (:option-id . ...))

Returns nil if the ACP-OPTION kind is not recognized."
  (let* ((char-map `(("allow_always" . "!")
                     ("allow_once" . "y")
                     ("reject_once" . ,(or (ignore-errors
                                             (key-description (where-is-internal 'agent-shell-interrupt
                                                                                 agent-shell-mode-map t)))
                                           "n"))))
         (kind (map-elt acp-option 'kind))
         (char (unless (or (member kind acp-seen-kinds)
                           (and no-allow-keys
                                (member kind '("allow_once" "allow_always"))))
                 (map-elt char-map kind)))
         (name (map-elt acp-option 'name)))
    (when (map-elt char-map kind)
      (map-into `((:label . ,(if char (format "%s (%s)" name char) name))
                  (:option . ,name)
                  (:char . ,char)
                  (:kind . ,kind)
                  (:option-id . ,(map-elt acp-option 'optionId)))
                'alist))))

(defun agent-shell-jump-to-latest-permission-button-row ()
  "Jump to the latest permission button row.

Moves point to the first button of the latest permission row and syncs
that position into every window showing the buffer, across frames.  The
row is thus revealed even when the shell window is not the selected one
\(for example when a prompt bar has focus); a bare `goto-char' would only
move point in the selected window.  When the buffer is not displayed,
only its point moves, so a later display still shows the row.

Returns non-nil if a permission button was found, nil otherwise."
  (declare (modes agent-shell-mode))
  (interactive)
  (when-let* ((found (save-mark-and-excursion
                       (goto-char (point-max))
                       (agent-shell-previous-permission-button))))
    (deactivate-mark)
    (agent-shell--jump-to-position
     (save-excursion
       (goto-char found)
       (beginning-of-line)
       (agent-shell-next-permission-button)
       (point)))
    t))

(defun agent-shell--jump-to-latest-pending-prompt ()
  "Jump to the latest pending permission or elicitation form, else the end.

Whichever of the two sits later in the buffer wins, so answering one
prompt moves on to the next one waiting, whatever its kind.  With
nothing left waiting, point lands at `point-max'.

For example, with a permission waiting above a pending form, point
lands inside the form's \"(*)\":

   [ Allow (y) ] [ Reject (n) ]

   ╭─

       Which approach should I take?

            (*) Refactor first
            ( ) Add first

        Submit   Decline

   ╰─

Swap them around and point lands on the \"y\" of \"Allow (y)\".

Like the jumps it defers to, syncs point into every window showing the
buffer, across frames."
  (let ((permission (save-mark-and-excursion
                      (goto-char (point-max))
                      (agent-shell-previous-permission-button)))
        (form (agent-shell-elicitation--latest-form-position)))
    (cond
     ((and permission (or (not form) (> permission form)))
      (agent-shell-jump-to-latest-permission-button-row))
     (form
      (agent-shell-elicitation-jump-to-latest-form))
     (t
      (agent-shell--jump-to-position (point-max))))))

(cl-defun agent-shell--jump-to-latest-pending-prompt-in-all-buffers (&key state)
  "Jump to the latest pending prompt in STATE's shell buffer and viewport.

See `agent-shell--jump-to-latest-pending-prompt'."
  (with-current-buffer (map-elt state :buffer)
    (agent-shell--jump-to-latest-pending-prompt))
  (when-let* ((viewport-buffer (agent-shell-viewport--buffer
                               :shell-buffer (map-elt state :buffer)
                               :existing-only t)))
    (with-current-buffer viewport-buffer
      (agent-shell--jump-to-latest-pending-prompt))))

(defun agent-shell-next-permission-button ()
  "Jump to the next button."
  (declare (modes agent-shell-mode))
  (interactive)
  (when-let* ((found (save-mark-and-excursion
                       (when (get-text-property (point) 'agent-shell-permission-button)
                         (when-let* ((next-change (next-single-property-change (point) 'agent-shell-permission-button)))
                           (goto-char next-change)))
                       (when-let* ((next (text-property-search-forward
                                          'agent-shell-permission-button t t)))
                         (prop-match-beginning next)))))
    (deactivate-mark)
    (goto-char found)
    found))

(defun agent-shell-previous-permission-button ()
  "Jump to the previous button."
  (declare (modes agent-shell-mode))
  (interactive)
  (when-let* ((found (save-mark-and-excursion
                       (when (get-text-property (point) 'agent-shell-permission-button)
                         (when-let* ((prev-change (previous-single-property-change (point) 'agent-shell-permission-button)))
                           (goto-char prev-change)))
                       (when-let* ((prev (text-property-search-backward
                                          'agent-shell-permission-button t t)))
                         (prop-match-beginning prev)))))
    (deactivate-mark)
    (goto-char found)
    found))

;;; Region

(cl-defun agent-shell--insert-to-shell-buffer (&key shell-buffer text submit no-focus)
  "Insert TEXT into the agent shell buffer at `point-max'.

SHELL-BUFFER, when non-nil, specifies the target shell buffer.
Otherwise, uses `agent-shell--shell-buffer' to find one.

SUBMIT, when non-nil, submits the shell buffer after insertion.

NO-FOCUS, when non-nil, avoid focusing shell on insertion.

Returns an alist with insertion details or nil otherwise:

  ((:buffer . BUFFER)
   (:start . START)
   (:end . END))"
  (unless text
    (user-error "No text provided to insert"))
  (let* ((shell-buffer (or shell-buffer
                           (agent-shell--shell-buffer :no-create t))))
    (agent-shell--user-error-if-failed shell-buffer)
    (if (with-current-buffer shell-buffer
          (or (map-nested-elt agent-shell--state '(:session :id))
              (eq agent-shell-session-strategy 'new-deferred)
              ;; Inserting text now is also possible if there's
              ;; a prompt available to insert text into.
              (and (not submit) comint-last-prompt)))
        ;; Displaying before with-current-buffer below
        ;; ensures window is selected, thus window-point
        ;; is also updated after insertion.
        (let* ((inhibit-read-only t)
               (insert-start (if no-focus
                                 (with-current-buffer shell-buffer
                                   (point-max))
                               (agent-shell--display-buffer shell-buffer)
                               (point-max)))
               (insert-end nil)
               (landing nil))
          (with-current-buffer shell-buffer
            (when (and (shell-maker-busy)
                       (or submit (not (agent-shell--prompt-input-start))))
              (user-error "Busy, try later"))
            (when submit
              (agent-shell--ensure-session-not-archived))
            (save-excursion
              (save-restriction
                (if submit
                    (progn
                      (goto-char insert-start)
                      (insert text)
                      (setq insert-end (point)))
                  (let ((appended (agent-shell--append-to-input
                                   :text text
                                   :input-start (or (agent-shell--prompt-input-start)
                                                    insert-start)
                                   :land (not no-focus))))
                    (setq insert-start (map-elt appended :start)
                          insert-end (map-elt appended :end)
                          landing (map-elt appended :landing))))
                (narrow-to-region insert-start insert-end)
                ;; TODO: Render prompt markdown?
                ))
            (if submit
                (shell-maker-submit)
              ;; Land above the inserted text, ready to ask about it.
              (when landing
                (goto-char landing)
                (agent-shell--show-input))))
          `((:buffer . ,shell-buffer)
            (:start . ,insert-start)
            (:end . ,insert-end)))
      (let ((token nil))
        (setq token
              (agent-shell-subscribe-to
               :shell-buffer shell-buffer
               :event 'prompt-ready
               :on-event (lambda (_event)
                           (agent-shell-unsubscribe :subscription token)
                           (agent-shell--insert-to-shell-buffer
                            :text text :submit submit
                            :no-focus no-focus :shell-buffer shell-buffer))))
        nil))))

(defun agent-shell--push-origin (origin)
  "Push ORIGIN onto xref's marker stack if a jump landed in a shell.

ORIGIN is a marker taken before jumping, so \\[xref-go-back] comes back
to it, as it does from \\[xref-find-definitions].  Pushes only when the
selected window now shows a shell or viewport other than ORIGIN's
buffer, so hiding a shell or cancelling a picker pushes nothing.

For example, sending a region from foo.el pushes ORIGIN and
\\[xref-go-back] returns to it in foo.el."
  (when (and (not (eq (window-buffer) (marker-buffer origin)))
             (with-current-buffer (window-buffer)
               (derived-mode-p 'agent-shell-mode
                               'agent-shell-viewport-edit-mode
                               'agent-shell-viewport-view-mode)))
    (xref-push-marker-stack origin)))

(cl-defun agent-shell-insert (&key text submit no-focus shell-buffer)
  "Insert TEXT into the agent shell at `point-max'.

SUBMIT, when non-nil, submits the shell buffer after insertion.

NO-FOCUS, when non-nil, avoid focusing shell on insertion.

Use SHELL-BUFFER for insertion.

When `agent-shell-prefer-viewport-interaction' is non-nil, prefer inserting
into the viewport compose buffer instead of the shell buffer.  If no compose
buffer exists, one will be created.

Returns an alist with insertion details or nil otherwise:

  ((:buffer . BUFFER)
   (:start . START)
   (:end . END))

Uses optional SHELL-BUFFER to make paths relative to shell project.

When inserting lands in another buffer, where TEXT was sent from goes
on xref's marker stack, so \\[xref-go-back] comes back to it."
  (let ((origin (point-marker))
        (inserted (if (and (not (derived-mode-p 'agent-shell-mode))
                           (or agent-shell-prefer-viewport-interaction
                               (derived-mode-p 'agent-shell-viewport-edit-mode)
                               (derived-mode-p 'agent-shell-viewport-view-mode)))
                      (agent-shell-viewport--show-buffer :append text :submit submit
                                                         :no-focus no-focus :shell-buffer shell-buffer)
                    (agent-shell--insert-to-shell-buffer :text text :submit submit
                                                         :no-focus no-focus :shell-buffer shell-buffer))))
    (when inserted
      (agent-shell--push-origin origin))
    inserted))

(cl-defun agent-shell-send-region (&optional pick-shell)
  "Send region to last accessed shell buffer in project.

When PICK-SHELL is non-nil, prompt for which shell buffer to use."
  (interactive)
  (let* ((shell-buffer (or (when pick-shell
                             (agent-shell--read-shell-buffer
                              :prompt "Send region to shell: "))
                           (agent-shell--shell-buffer)))
         (text (agent-shell--get-region-context
                :deactivate t
                :agent-cwd (with-current-buffer shell-buffer
                             (agent-shell-cwd)))))
    (if (agent-shell--can-insert-into-prompt-p :shell-buffer shell-buffer)
        (agent-shell-insert :text text :shell-buffer shell-buffer)
      (with-current-buffer shell-buffer
        (agent-shell--prompt-send
         :prompt (agent-shell--prompt-queue-read :initial (concat text "\n\n")))))))

(defun agent-shell-send-region-to ()
  "Like `agent-shell-send-region' but prompt for which shell to use."
  (interactive)
  (agent-shell-send-region t))

(cl-defun agent-shell-send-dwim (&optional arg)
  "Send region or error at point to last accessed shell buffer in project.

With \\[universal-argument] prefix ARG, force start a new shell.

With \\[universal-argument] \\[universal-argument] prefix ARG, prompt to pick an existing shell.

On a busy shell this follows `agent-shell-busy-submit-default-function'
rather than hard-queueing, so the region in front of you can redirect
work already under way."
  (interactive "P")
  (cond
   ;; `agent-shell--dwim' already carries the context to the chosen shell
   ;; (deferring until the session is selected when needed), so let it own
   ;; the send rather than inserting a second time here.
   ((equal arg '(16))
    (agent-shell--dwim :switch-to-shell t))
   ((equal arg '(4))
    (agent-shell--dwim :new-shell t))
   (t
    (let* ((shell-buffer (agent-shell--shell-buffer))
           (text (agent-shell--context :shell-buffer shell-buffer)))
      (if (agent-shell--can-insert-into-prompt-p :shell-buffer shell-buffer)
          (agent-shell-insert :text text :shell-buffer shell-buffer)
        (with-current-buffer shell-buffer
          (agent-shell--prompt-send
           :prompt (agent-shell--prompt-queue-read :initial (concat text "\n\n")))))))))

(cl-defun agent-shell--prompt-dwim (&key disposition label pick-shell)
  "Read a prompt with DWIM context and send it with DISPOSITION.

DISPOSITION is `queue', `steer', or nil to follow
`agent-shell-busy-submit-default-function' (see
`agent-shell--prompt-send').  LABEL
names the action when asking which shell to use.  PICK-SHELL, when
non-nil, prompts for that shell rather than using the project's.

Prefills the minibuffer with `agent-shell--context' when available, but
does not send until the input is confirmed.

When `agent-shell-prefer-viewport-interaction' is non-nil, opens the
viewport compose buffer with the context prefilled instead.  DISPOSITION
travels with that buffer, so its send key still does what the calling
command's name said, however
`agent-shell-busy-submit-default-function' is set."
  (let ((shell-buffer
         (if pick-shell
             (get-buffer
              (completing-read (format "%s prompt to shell: " label)
                               (mapcar #'buffer-name (or (agent-shell-buffers)
                                                         (user-error "No shells available")))
                               nil t))
           (agent-shell--shell-buffer :no-create t))))
    (if agent-shell-prefer-viewport-interaction
        (agent-shell--display-viewport-when-ready
         :shell-buffer shell-buffer
         :context (or (agent-shell--context :shell-buffer shell-buffer) "")
         :edit t
         :disposition disposition)
      (let* ((context (when-let* ((text (agent-shell--context :shell-buffer shell-buffer)))
                        (concat text "\n\n")))
             (prompt (with-current-buffer shell-buffer
                       (or (map-nested-elt (agent-shell--state) '(:agent-config :shell-prompt))
                           (format "%s prompt: " label))))
             (request (minibuffer-with-setup-hook
                          (lambda ()
                            (agent-shell-completion--setup-minibuffer shell-buffer))
                        (read-string prompt context))))
        (with-current-buffer shell-buffer
          (agent-shell--prompt-send :prompt request :disposition disposition))))))

(cl-defun agent-shell-prompt-send-dwim (&optional arg)
  "Send a prompt with DWIM context to an existing shell.

`agent-shell-busy-submit-default-function' decides whether a prompt sent
while a turn is running joins that turn or waits for it.  Use
`agent-shell-prompt-queue-dwim' or `agent-shell-prompt-steer-dwim' to
pick one outright.

When called with prefix ARG, prompt to choose an existing shell.  See
`agent-shell--prompt-dwim' for how the prompt is read."
  (interactive "P")
  (agent-shell--prompt-dwim :label "Send" :pick-shell arg))

(cl-defun agent-shell-prompt-queue-dwim (&optional arg)
  "Queue a prompt with DWIM context for an existing shell.

The prompt waits for a running turn to end, whatever
`agent-shell-busy-submit-default-function' says.  With no turn running,
submit it immediately.

When called with prefix ARG, prompt to choose an existing shell.  See
`agent-shell--prompt-dwim' for how the prompt is read."
  (interactive "P")
  (agent-shell--prompt-dwim :disposition 'queue :label "Queue" :pick-shell arg))

(cl-defun agent-shell-prompt-steer-dwim (&optional arg)
  "Steer a prompt with DWIM context into the turn already running.

The prompt joins a running turn, whatever
`agent-shell-busy-submit-default-function' says, so the region or error
at hand can redirect work already under way.
An agent that cannot take a steered prompt causes a `user-error'.

When called with prefix ARG, prompt to choose an existing shell.  See
`agent-shell--prompt-dwim' for how the prompt is read."
  (interactive "P")
  (agent-shell--prompt-dwim :disposition 'steer :label "Steer" :pick-shell arg))

(cl-defun agent-shell--get-region-context (&key deactivate no-error agent-cwd)
  "Get region as insertable text, ready for sending to agent.

When DEACTIVATE is non-nil, deactivate region.

When NO-ERROR is non-nil, return nil and continue without error.

Uses AGENT-CWD to shorten file paths where necessary."
  (let* ((region (or (agent-shell--get-region :deactivate deactivate)
                     (unless no-error
                       (user-error "No region selected"))))
         (processed-text (if (map-elt region :file)
                             (let* ((line-start (map-elt region :line-start))
                                    (line-end (map-elt region :line-end))
                                    (file-path (if (and agent-cwd (file-in-directory-p (map-elt region :file) agent-cwd))
                                                   (file-relative-name (map-elt region :file) agent-cwd)
                                                 (map-elt region :file)))
                                    (file-link (agent-shell--make-file-link
                                                :label (if (= line-start line-end)
                                                           (format "%s:%d" file-path line-start)
                                                         (format "%s:%d-%d" file-path line-start line-end))
                                                :file (map-elt region :file)
                                                :line-start line-start
                                                :line-end line-end
                                                :hint "open file"))
                                    (numbered-preview
                                     (when-let* ((buffer (get-file-buffer (map-elt region :file))))
                                       (let ((char-start (map-elt region :char-start))
                                             (char-end (map-elt region :char-end))
                                             (max-preview-lines 5))
                                         (if (= (count-lines char-start char-end) 1)
                                             ;; Same line region? Avoid numbering.
                                             (agent-shell--buffer-substring-with-faces
                                              char-start char-end)
                                           (agent-shell--get-numbered-region
                                            :buffer buffer
                                            :from char-start
                                            :to char-end
                                            :cap max-preview-lines))))))
                               (if numbered-preview
                                   (concat file-link "\n\n" numbered-preview)
                                 file-link))
                           (map-elt region :content))))
    processed-text))

(defun agent-shell--buffer-substring-with-faces (start end)
  "Return text between START and END, preserving only face properties."
  (let ((text (buffer-substring start end))
        (pos 0))
    (while (< pos (length text))
      (let ((next (or (next-property-change pos text) (length text)))
            (props (text-properties-at pos text))
            remove-props)
        (while props
          (unless (memq (car props) '(face font-lock-face))
            (setq remove-props (plist-put remove-props (car props) nil)))
          (setq props (cddr props)))
        (when remove-props
          (remove-text-properties pos next remove-props text))
        (setq pos next)))
    text))

(cl-defun agent-shell--get-numbered-region (&key buffer from to cap trim)
  "Get region from BUFFER between FROM and TO locations.

Expands to include entire lines.

When TRIM is non-nil, trim empty lines from beginning and end.

If CAP is non-nil, truncate at CAP."
  (with-current-buffer buffer
    (save-excursion
      (goto-char from)
      (let* ((start-line (line-number-at-pos from))
             (end-line (save-excursion
                         (goto-char to)
                         (when (and (bolp) (not (bobp)))
                           (backward-char))
                         (line-number-at-pos)))
             (lines '())
             (current-line start-line))
        (goto-char (point-min))
        (forward-line (1- start-line))
        (while (<= current-line end-line)
          (let ((line-content (agent-shell--buffer-substring-with-faces
                               (line-beginning-position)
                               (line-end-position))))
            (push (concat (format "   %d: " current-line) line-content)
                  lines))
          (forward-line 1)
          (setq current-line (1+ current-line)))
        (let ((reversed-lines (nreverse lines)))
          (when trim
            ;; Trim empty lines from the beginning
            (while (and reversed-lines
                        (string-match-p "^   [0-9]+:[[:space:]]*$" (car reversed-lines)))
              (setq reversed-lines (cdr reversed-lines)))
            ;; Trim empty lines from the end
            (setq reversed-lines (nreverse reversed-lines))
            (while (and reversed-lines
                        (string-match-p "^   [0-9]+:[[:space:]]*$" (car reversed-lines)))
              (setq reversed-lines (cdr reversed-lines)))
            (setq reversed-lines (nreverse reversed-lines)))
          ;; Apply cap before final join
          (let ((final-lines reversed-lines))
            (if-let* (((and cap (> (length final-lines) cap)))
                      (full-text (string-join final-lines "\n"))
                      (id (gensym "agent-shell-region-")))
                (agent-shell--add-text-properties
                 (concat (string-join (seq-take final-lines cap) "\n")
                         "\n\n   "
                         (agent-shell--make-button
                          :text "Expand..."
                          :help "RET to expand"
                          :action
                          (lambda ()
                            (interactive)
                            (save-excursion
                              (goto-char (point-min))
                              (when-let* ((match (text-property-search-forward
                                                  'agent-shell-region-id id t))
                                          (inhibit-read-only t))
                                (delete-region (prop-match-beginning match)
                                               (prop-match-end match))
                                (goto-char (prop-match-beginning match))
                                (insert full-text))))))
                 'agent-shell-region-id id
                 'agent-shell-region-text full-text)
              (string-join final-lines "\n"))))))))


(cl-defun agent-shell--format-diagnostic (&key buffer beg end line col type text)
  "Format a diagnostic error with context.
BUFFER is the buffer containing the error.
BEG and END are the error region positions.
LINE and COL are the line and column numbers.
TYPE is the error type/level.
TEXT is the error message."
  (let* ((file (agent-shell--shorten-paths (buffer-file-name buffer) t))
         (code (when (and beg end)
                 (with-current-buffer buffer
                   (buffer-substring beg end))))
         (context-lines 3)
         (context (when beg
                    (with-current-buffer buffer
                      (save-excursion
                        (goto-char beg)
                        (let* ((start-line (max 1 (- line context-lines)))
                               (context-beg (progn
                                              (goto-char (point-min))
                                              (forward-line (1- start-line))
                                              (point)))
                               (context-end (progn
                                              (forward-line (+ context-lines context-lines 1))
                                              (point)))
                               (numbered-region (agent-shell--get-numbered-region
                                                 :buffer buffer
                                                 :from context-beg
                                                 :to context-end
                                                 :trim t))
                               ;; Replace the line number prefix for the error line
                               (error-line-prefix (format "   %d:" line))
                               (highlight-prefix (format "-> %d:" line)))
                          (replace-regexp-in-string
                           (regexp-quote error-line-prefix)
                           highlight-prefix
                           numbered-region
                           nil 'literal)))))))
    (if (or (not code) (string-empty-p (string-trim code)))
        (format "%s:%d:%d: %s: %s"
                (or file (buffer-name buffer))
                line (or col 0) type text)
      (format "%s:%d:%d: %s: %s\n\n%s"
              (or file (buffer-name buffer))
              line (or col 0) type text context))))

(defun agent-shell--get-flymake-error-context ()
  "Get flymake error at point, ready for sending to agent."
  (when-let* (((bound-and-true-p flymake-mode))
              (diagnostics (flymake-diagnostics (point))))
    (mapconcat
     (lambda (diagnostic)
       (let* ((buffer (flymake-diagnostic-buffer diagnostic))
              (beg (flymake-diagnostic-beg diagnostic))
              (end (flymake-diagnostic-end diagnostic))
              (type (flymake-diagnostic-type diagnostic))
              (text (flymake-diagnostic-text diagnostic))
              (line (with-current-buffer buffer
                      (line-number-at-pos beg)))
              (col (with-current-buffer buffer
                     (save-excursion
                       (goto-char beg)
                       (current-column)))))
         (agent-shell--format-diagnostic
          :buffer buffer
          :beg beg
          :end end
          :line line
          :col col
          :type type
          :text text)))
     diagnostics
     "\n\n")))

(defun agent-shell--get-flycheck-error-context ()
  "Get flycheck error at point, ready for sending to agent."
  (when-let* (((bound-and-true-p flycheck-mode))
              ((fboundp 'flycheck-overlay-errors-at))
              (errors (flycheck-overlay-errors-at (point))))
    (mapconcat
     (lambda (err)
       (let* ((buffer (current-buffer))
              (beg (flycheck-error-pos err))
              (end (when beg
                     (save-excursion
                       (goto-char beg)
                       (if-let* ((end-line (flycheck-error-end-line err))
                                 (end-col (flycheck-error-end-column err)))
                           (progn
                             (forward-line (- end-line (line-number-at-pos)))
                             (move-to-column end-col)
                             (point))
                         beg))))
              (type (flycheck-error-level err))
              (text (flycheck-error-message err))
              (line (flycheck-error-line err))
              (col (flycheck-error-column err)))
         (agent-shell--format-diagnostic
          :buffer buffer
          :beg beg
          :end end
          :line line
          :col col
          :type type
          :text text)))
     errors
     "\n\n")))

(defun agent-shell--get-error-context ()
  "Get error at point from either flymake or flycheck, whichever is available.
Tries flymake first, then flycheck."
  (or (agent-shell--get-flymake-error-context)
      (agent-shell--get-flycheck-error-context)))

(cl-defun agent-shell--get-current-line-context (&key agent-cwd)
  "Get the current line as insertable text, ready for sending to agent.

Uses AGENT-CWD to shorten file paths where necessary."
  (save-excursion
    (let ((start (line-beginning-position))
          (end (line-end-position)))
      (goto-char start)
      (set-mark end)
      (activate-mark)
      (agent-shell--get-region-context :deactivate t :no-error t :agent-cwd agent-cwd))))

(cl-defun agent-shell--context (&key shell-buffer)
  "Return context (if available).  Nil otherwise.

Uses optional SHELL-BUFFER to make paths relative to shell project.

Context could be either a region or error at point or files.
The sources checked are controlled by `agent-shell-context-sources'."
  (unless (and (derived-mode-p 'agent-shell-mode)
               (not (region-active-p)))
    (let ((agent-cwd (when shell-buffer
                       (with-current-buffer shell-buffer
                         (agent-shell-cwd)))))
      (seq-some
       (lambda (source)
         (pcase source
           ('files (agent-shell--get-files-context
                    :files (agent-shell--buffer-files :obvious t)
                    :agent-cwd agent-cwd))
           ('region (agent-shell--get-region-context
                     :deactivate t :no-error t
                     :agent-cwd agent-cwd))
           ('error (agent-shell--get-error-context))
           ('line (agent-shell--get-current-line-context
                   :agent-cwd agent-cwd))
           ((pred functionp)
            ;; Sources originally took no arguments.  Keep calling
            ;; those as before, so existing user functions don't break.
            (if (equal (cdr (func-arity source)) 0)
                (funcall source)
              (funcall source `((:shell-buffer . ,shell-buffer)))))))
       agent-shell-context-sources))))

(cl-defun agent-shell--get-region (&key deactivate)
  "Get the active region as an alist.

When DEACTIVATE is non-nil, deactivate region/selection.

Available values:

 :file :language :char-start :char-end :line-start :line-end and :content."
  (when (region-active-p)
    (let ((start (region-beginning))
          (end (region-end))
          (content (buffer-substring-no-properties (region-beginning) (region-end)))
          (language (string-remove-suffix "-mode" (string-remove-suffix "-ts-mode" (symbol-name major-mode))))
          (file (buffer-file-name)))
      (when deactivate
        (deactivate-mark))
      `((:file . ,file)
        (:language . ,language)
        (:char-start . ,start)
        (:char-end . ,end)
        (:line-start . ,(line-number-at-pos start))
        (:line-end . ,(save-excursion
                        (goto-char end)
                        (when (and (bolp) (not (bobp)))
                          (backward-char))
                        (line-number-at-pos)))
        (:content . ,content)))))

(cl-defun agent-shell--align-alist (&key data columns (separator "  ") joiner)
  "Align COLUMNS from DATA.

DATA is a list of alists.  COLUMNS is a list of extractor functions,
where each extractor takes one alist and returns a string for that
column.  SEPARATOR is the string used to join columns (defaults to
two spaces).  JOINER, when provided, wraps the result with
`string-join' using JOINER as the separator.

Returns a list of strings with spaced-aligned columns, or a single
joined string if JOINER is provided."
  (let* ((rows (mapcar
                (lambda (item)
                  (mapcar (lambda (extractor) (funcall extractor item))
                          columns))
                data))
         (widths (seq-reduce
                  (lambda (acc row)
                    (seq-mapn #'max
                              acc
                              (mapcar (lambda (cell) (length (or cell ""))) row)))
                  rows
                  (make-list (length columns) 0)))
         (result (mapcar (lambda (row)
                           (string-trim-right
                            (string-join
                             (seq-mapn (lambda (cell width)
                                         (format (format "%%-%ds" width) (or cell "")))
                                       row
                                       widths)
                             separator)))
                         rows)))
    (if joiner
        (string-join result joiner)
      result)))

(cl-defun agent-shell--get-decorated-region (&key deactivate)
  "Get the active region decorated with file path and Markdown code block.

When DEACTIVATE is non-nil, deactivate region/selection."
  (when-let* ((region-data (agent-shell--get-region :deactivate deactivate)))
    (let ((file (map-elt region-data :file))
          (start (map-elt region-data :char-start))
          (end (map-elt region-data :char-end))
          (language (map-elt region-data :language))
          (content (map-elt region-data :content)))
      (concat (if file
                  (format "%s#C%d-C%d\n\n" file start end)
                "")
              "```"
              language
              "\n"
              content
              "\n"
              "```"))))

(defun agent-shell--block-quote (text)
  "Return TEXT with each line prefixed by \"> \", displayed as a bar.

Underlying text keeps the \"> \" so it remains valid markdown;
the bar is a display-only override.  The `agent-shell-block-quote'
property tells `agent-shell--filter-buffer-substring' to drop the
\"> \" from copies so paste gives plain text."
  (let* ((bar      (propertize "▌" 'face 'agent-shell-markdown-blockquote))
         (wrap     (propertize "▌ " 'face 'agent-shell-markdown-blockquote))
         (quoted   (concat "> " (replace-regexp-in-string
                                 (rx "\n") "\n> " text)))
         (rendered (copy-sequence quoted))
         (pos      0))
    (add-text-properties
     0 (length rendered)
     (list 'wrap-prefix wrap
           'face 'agent-shell-markdown-blockquote
           'font-lock-face 'agent-shell-markdown-blockquote
           'agent-shell-block-quote t)
     rendered)
    (while (string-match (rx line-start ">") rendered pos)
      (put-text-property (match-beginning 0) (match-end 0)
                         'display bar rendered)
      (setq pos (match-end 0)))
    rendered))

;;; Session modes

(defun agent-shell--get-available-modes (state)
  "Get available modes list, preferring session modes over agent modes.

STATE is the agent shell state.

Returns the modes list from session if available, otherwise from
the agent's available modes."
  (if-let* ((mode-option (agent-shell--config-option-by-category state "mode")))
      (agent-shell--config-option-as-modes mode-option)
    (or (map-nested-elt state '(:session :modes))
        ;; Use agent-level availability as fallback.
        (map-nested-elt state '(:available-modes :modes)))))

(defun agent-shell--resolve-session-mode-name (mode-id available-session-modes)
  "Get the name of the session mode with MODE-ID from AVAILABLE-SESSION-MODES.

AVAILABLE-SESSION-MODES is the list of mode objects from the ACP
session/new response.  Each mode has an `:id' and `:name' field.
We look up the mode by ID to get its display name.

See https://agentclientprotocol.com/protocol/session-modes for details."
  (when-let* ((mode (seq-find (lambda (m)
                                (string= mode-id (map-elt m :id)))
                              available-session-modes)))
    (map-elt mode :name)))

(defun agent-shell-get-model-name (state)
  "Get the current model name from STATE.

Returns the model name if available, otherwise returns nil.
Prefers config option data when available."
  (let ((model-id (agent-shell--current-model-id state)))
    (or (map-elt (seq-find (lambda (model)
                             (string= (map-elt model :model-id)
                                      model-id))
                           (agent-shell--get-available-models state))
                 :name)
        model-id)))

(defun agent-shell-get-mode-name (state)
  "Get the current session mode name from STATE.

Returns the mode name if available, otherwise returns nil.
Prefers config option data when available."
  (when-let* ((mode-id (agent-shell--current-mode-id state)))
    (or (agent-shell--resolve-session-mode-name
         mode-id
         (agent-shell--get-available-modes state))
        mode-id)))

(defun agent-shell-get-thought-level-name (state)
  "Return current thought level display name from STATE or nil."
  (when-let* ((option (agent-shell--config-option-by-category state "thought_level"))
              (current (map-elt option :current-value)))
    (agent-shell--config-option-value-name option current)))

(defun agent-shell--busy-indicator-frame ()
  "Return busy frame string or nil if not busy.
An out-of-turn burst (streaming after `end_turn', tracked by a live
`:out-of-turn-timer') is prefixed with `↩' so it reads as after-turn activity
rather than a fresh turn."
  (when-let* ((agent-shell-show-busy-indicator)
              ((eq 'busy (map-nested-elt (agent-shell--state) '(:heartbeat :status))))
              (frames (pcase (if (functionp agent-shell-busy-indicator-frames)
                                 (funcall agent-shell-busy-indicator-frames)
                               agent-shell-busy-indicator-frames)
                        ('circle '("●" "●" "●" "●" "●" " " " " " " " "  " "))
                        ('wave '("▁" "▂" "▃" "▄" "▅" "▆" "▇" "█" "▇" "▆" "▅" "▄" "▃" "▂"))
                        ('dots-block '("⣷" "⣯" "⣟" "⡿" "⢿" "⣻" "⣽" "⣾"))
                        ('dots-round '("⢎⡰" "⢎⡡" "⢎⡑" "⢎⠱" "⠎⡱" "⢊⡱" "⢌⡱" "⢆⡱"))
                        ('wide '("░   " "░░  " "░░░ " "░░░░" "░░░ " "░░  " "░   " "    "))
                        ((and (pred stringp) frame) (list frame))
                        ((and (or (pred listp) (pred vectorp)) frames) frames)
                        (_ '("▁" "▂" "▃" "▄" "▅" "▆" "▇" "█" "▇" "▆" "▅" "▄" "▃" "▂"))))
              (value (map-nested-elt (agent-shell--state) '(:heartbeat :value))))
    (concat " "
            (when (map-elt (agent-shell--state) :out-of-turn-timer)
              (propertize "↩ " 'font-lock-face 'font-lock-doc-markup-face))
            (seq-elt frames (mod value (length frames))))))

(defun agent-shell--make-heartbeat-handler (shell-buffer)
  "Return a heartbeat handler drawing SHELL-BUFFER's busy indicators.

The handler redraws the shell's header, mode line and live prompt
marker, and its viewport's header, whichever are visible.  A busy tick
whose frames match those it last drew redraws nothing, so a static
indicator (see `agent-shell-busy-indicator-frames' and
`agent-shell-prompt-busy-frames') costs no redisplay while busy.

For example, with both set to \"(busy)\", a turn redraws on its starting
tick, its first busy tick and its ending tick, and on none in between.

Each tick also syncs the shell's status (see `agent-shell--sync-status'),
unless it lands mid-redisplay.

Busy ticks landing mid-redisplay (see `agent-shell--text-change-unsafe-p')
are skipped; the next one catches up."
  (let ((shell-frames nil)
        (viewport-frames nil))
    (lambda (_heartbeat status)
      (when (and (buffer-live-p shell-buffer)
                 (not (agent-shell--text-change-unsafe-p)))
        (with-current-buffer shell-buffer
          (agent-shell--sync-status)))
      (when-let* (((buffer-live-p shell-buffer))
                  ((not (and (eq status 'busy)
                             (agent-shell--text-change-unsafe-p))))
                  (frames (with-current-buffer shell-buffer
                            (list (agent-shell--busy-indicator-frame)
                                  (agent-shell-chat--busy-frame)
                                  agent-shell-chat-mode))))
        ;; 'ended is the final tick; render even if off-screen to
        ;; ensure animation is hidden.  Frames go unrecorded while
        ;; off-screen, so the next visible tick redraws.
        (if (or (eq status 'ended)
                (get-buffer-window shell-buffer t))
            (unless (and (eq status 'busy)
                         (equal frames shell-frames))
              (setq shell-frames frames)
              (with-current-buffer shell-buffer
                (agent-shell--update-header-and-mode-line
                 :cache-enabled (eq status 'busy))
                (if agent-shell-chat-mode
                    (agent-shell-chat--animate-live-marker)
                  (agent-shell--animate-busy-prompt))))
          (setq shell-frames nil))
        (when-let* ((viewport-buffer (agent-shell-viewport--buffer
                                      :shell-buffer shell-buffer
                                      :existing-only t)))
          (if (or (eq status 'ended)
                  (get-buffer-window viewport-buffer t))
              (unless (and (eq status 'busy)
                           (equal frames viewport-frames))
                (setq viewport-frames frames)
                (with-current-buffer viewport-buffer
                  (agent-shell-viewport--update-header
                   :cache-enabled (eq status 'busy))))
            (setq viewport-frames nil)))))))

(defun agent-shell--mode-line-model-menu ()
  "Build a menu keymap for selecting a model from the mode line.

For example: clicking \"[Sonnet]\" shows a popup with all available models."
  (let ((menu (make-sparse-keymap "LLM model"))
        (shell-buffer (agent-shell--shell-buffer)))
    (seq-do
     (lambda (model)
       (define-key menu (vector (intern (concat "model-" (map-elt model :model-id))))
                   `(menu-item ,(map-elt model :name)
                               (lambda () (interactive)
                                 (with-current-buffer ,shell-buffer
                                   (agent-shell--config-option-set-model-id
                                    :model-id ,(map-elt model :model-id))))
                               :button (:toggle . ,(equal (map-elt model :model-id)
                                                          (agent-shell--current-model-id (agent-shell--state)))))))
     (reverse (agent-shell--get-available-models (agent-shell--state))))
    menu))

(defun agent-shell--mode-line-mode-menu ()
  "Build a menu keymap for selecting a session mode from the mode line.

For example: clicking \"[Accept Edits]\" shows a popup with all available modes."
  (let ((menu (make-sparse-keymap "Session mode"))
        (shell-buffer (agent-shell--shell-buffer)))
    (seq-do
     (lambda (mode)
       (define-key menu (vector (intern (concat "mode-" (map-elt mode :id))))
                   `(menu-item ,(map-elt mode :name)
                               (lambda () (interactive)
                                 (with-current-buffer ,shell-buffer
                                   (agent-shell--config-option-set-mode-id
                                    :mode-id ,(map-elt mode :id))))
                               :button (:toggle . ,(equal (map-elt mode :id)
                                                          (agent-shell--current-mode-id (agent-shell--state)))))))
     (reverse (agent-shell--get-available-modes (agent-shell--state))))
    menu))

(defun agent-shell--mode-line-thought-level-menu ()
  "Build a menu keymap for selecting a thought level from the mode line.

Clicking the thought level segment in the header/mode-line shows this
popup."
  (let ((menu (make-sparse-keymap "Thought level"))
        (shell-buffer (agent-shell--shell-buffer))
        (current-id (agent-shell--current-thought-level-id (agent-shell--state))))
    (seq-do
     (lambda (value)
       (define-key menu (vector (intern (concat "thought-level-" (map-elt value :value))))
                   `(menu-item ,(map-elt value :name)
                               (lambda () (interactive)
                                 (with-current-buffer ,shell-buffer
                                   (agent-shell--config-option-set-thought-level-id
                                    :thought-level-id ,(map-elt value :value))))
                               :button (:toggle . ,(equal (map-elt value :value) current-id)))))
     (reverse (agent-shell--get-available-thought-levels (agent-shell--state))))
    menu))

(defun agent-shell--mode-line-config-option-menu (option)
  "Build a menu keymap for selecting a value of config OPTION.

For example: a \"Speed\" OPTION shows a popup with Standard, Fast and
Ultrafast, with its current value checked."
  (let ((menu (make-sparse-keymap (map-elt option :name)))
        (shell-buffer (agent-shell--shell-buffer)))
    (seq-do
     (lambda (choice)
       (define-key menu (vector (intern (concat "value-" (map-elt (cdr choice) :value))))
                   `(menu-item ,(car choice)
                               (lambda () (interactive)
                                 (with-current-buffer ,shell-buffer
                                   (agent-shell--set-session-config-option
                                    :config-id ,(map-elt option :id)
                                    :value ,(map-elt (cdr choice) :value))))
                               :button (:toggle . ,(equal (map-elt (cdr choice) :value)
                                                          (map-elt option :current-value))))))
     (reverse (agent-shell--config-option-value-choices option)))
    menu))

(defun agent-shell--mode-line-more-menu-items (menu)
  "Return MENU with a submenu added for each of `agent-shell--more-config-options'.

Each submenu is labelled with the option name and its current value,
for example \"Speed (Ultrafast)\"."
  (seq-do
   (lambda (option)
     (define-key menu (vector (intern (concat "config-" (map-elt option :id))))
                 `(menu-item ,(format "%s (%s)"
                                      (map-elt option :name)
                                      (agent-shell--config-option-value-name
                                       option (map-elt option :current-value)))
                             ,(agent-shell--mode-line-config-option-menu option))))
   (reverse (agent-shell--more-config-options (agent-shell--state))))
  menu)

(defun agent-shell--mode-line-more-menu ()
  "Build a menu keymap for the session options lacking a header segment.

Clicking the \"(+N)\" count after the text header settings shows this popup."
  (agent-shell--mode-line-more-menu-items (make-sparse-keymap "More")))

(defun agent-shell--mode-line-combined-menu ()
  "Build a combined menu keymap exposing all session settings.

The graphical SVG header renders as a single image, so clicks cannot
target individual segments.  Clicking anywhere on it pops up this menu,
which groups the per-segment menus (LLM model, thought level, session
mode) into submenus, followed by the remaining session options."
  (let ((menu (agent-shell--mode-line-more-menu-items
               (make-sparse-keymap "Agent shell"))))
    (when (agent-shell-get-mode-name (agent-shell--state))
      (define-key menu [mode]
                  `(menu-item "Session mode" ,(agent-shell--mode-line-mode-menu))))
    (when (agent-shell-get-thought-level-name (agent-shell--state))
      (define-key menu [thought-level]
                  `(menu-item "Thought level" ,(agent-shell--mode-line-thought-level-menu))))
    (when (agent-shell-get-model-name (agent-shell--state))
      (define-key menu [model]
                  `(menu-item "LLM model" ,(agent-shell--mode-line-model-menu))))
    menu))

(defun agent-shell--mode-line-format ()
  "Return `agent-shell''s mode-line format.

Typically includes the container indicator, model, session mode and activity
or nil if unavailable.

For example: \" ⧉ ➤ Sonnet ➤ Accept Edits ░░░ \".
Shows \" ⧉\" when a command prefix is used."
  (when-let* (((derived-mode-p 'agent-shell-mode))
              ((memq agent-shell-header-style '(none nil))))
    (concat (when agent-shell-command-prefix
              (propertize " ⧉ ➤"
                          'face 'agent-shell-container-indicator
                          'help-echo "Running in container"))
            (when-let* ((model-name (or (map-elt (seq-find (lambda (model)
                                                             (string= (map-elt model :model-id)
                                                                      (agent-shell--current-model-id (agent-shell--state))))
                                                           (agent-shell--get-available-models (agent-shell--state)))
                                                 :name)
                                        (agent-shell--current-model-id (agent-shell--state)))))
              (concat " " (propertize model-name
                                      'face 'agent-shell-model
                                      'help-echo (concat "Open LLM model menu "
                                                         (propertize (key-description (where-is-internal
                                                                                       'agent-shell-set-session-model
                                                                                       agent-shell-mode-map t))
                                                                     'face 'agent-shell-key-binding))
                                      'mouse-face 'mode-line-highlight
                                      'local-map (let ((map (make-sparse-keymap)))
                                                   (define-key map [mode-line mouse-1]
                                                               (agent-shell--mode-line-model-menu))
                                                   map))))
            (when-let* ((thought-level-name (agent-shell-get-thought-level-name (agent-shell--state))))
              (concat " ➤ " (propertize thought-level-name
                                        'face 'agent-shell-thought-level
                                        'help-echo (concat "Open thought level menu "
                                                           (propertize (key-description (where-is-internal
                                                                                         'agent-shell-set-session-thought-level
                                                                                         agent-shell-mode-map t))
                                                                       'face 'agent-shell-key-binding))
                                        'mouse-face 'mode-line-highlight
                                        'local-map (let ((map (make-sparse-keymap)))
                                                     (define-key map [mode-line mouse-1]
                                                                 (agent-shell--mode-line-thought-level-menu))
                                                     map))))
            (when-let* ((mode-name (agent-shell--resolve-session-mode-name
                                    (agent-shell--current-mode-id (agent-shell--state))
                                    (agent-shell--get-available-modes (agent-shell--state)))))
              (concat " ➤ " (propertize mode-name
                                        'face 'agent-shell-session-mode
                                        'help-echo (concat "Open session mode menu "
                                                           (propertize (key-description (where-is-internal
                                                                                         'agent-shell-set-session-mode
                                                                                         agent-shell-mode-map t))
                                                                       'face 'agent-shell-key-binding))
                                        'mouse-face 'mode-line-highlight
                                        'local-map (let ((map (make-sparse-keymap)))
                                                     (define-key map [mode-line mouse-1]
                                                                 (agent-shell--mode-line-mode-menu))
                                                     map))))
            (when-let* ((indicator (agent-shell--context-usage-indicator)))
              (concat " ➤ " indicator))
            (when-let* ((indicator (agent-shell--rate-limit-indicator
                                    (map-elt (agent-shell--state) :usage))))
              (concat " ➤ " indicator))
            (when-let* ((indicator (agent-shell--goal-indicator
                                    (map-elt (agent-shell--state) :goal))))
              (concat " ➤ " indicator))
            (agent-shell--busy-indicator-frame))))

(defun agent-shell--setup-modeline ()
  "Set up the modeline to display session mode.
Uses :eval so the mode updates automatically when state changes."
  (setq-local mode-line-misc-info
              (append mode-line-misc-info
                      '((:eval (agent-shell--mode-line-format))))))

(defun agent-shell-cycle-session-mode (&optional on-success)
  "Cycle through available session modes for the current `agent-shell' session.

Optionally, get notified of completion with ON-SUCCESS function."
  (declare (modes agent-shell-mode))
  (interactive)
  (unless (derived-mode-p 'agent-shell-mode)
    (user-error "Not in an agent-shell buffer"))
  (unless (map-nested-elt (agent-shell--state) '(:session :id))
    (user-error "No active session"))
  (unless (agent-shell--get-available-modes (agent-shell--state))
    (user-error "No session modes available"))
  (let* ((mode-ids (mapcar (lambda (mode)
                             (map-elt mode :id))
                           (agent-shell--get-available-modes (agent-shell--state))))
         (mode-idx (or (seq-position mode-ids
                                     (agent-shell--current-mode-id (agent-shell--state))
                                     #'string=) -1))
         (next-mode-idx (mod (1+ mode-idx) (length mode-ids)))
         (next-mode-id (nth next-mode-idx mode-ids)))
    (agent-shell--config-option-set-mode-id
     :mode-id next-mode-id
     :on-success on-success)))

(defun agent-shell-set-session-mode (&optional on-success)
  "Set session mode (if any available).

Optionally, get notified of completion with ON-SUCCESS function."
  (declare (modes agent-shell-mode))
  (interactive)
  (unless (derived-mode-p 'agent-shell-mode)
    (user-error "Not in an agent-shell buffer"))
  (unless (map-nested-elt (agent-shell--state) '(:session :id))
    (user-error "No active session"))
  (unless (agent-shell--get-available-modes (agent-shell--state))
    (user-error "No session modes available"))
  (let* ((current-mode-id (agent-shell--current-mode-id (agent-shell--state)))
         (default-mode-name (and current-mode-id
                                 (agent-shell--resolve-session-mode-name
                                  current-mode-id
                                  (agent-shell--get-available-modes (agent-shell--state)))))
         (mode-choices (mapcar (lambda (mode)
                                 (cons (map-elt mode :name)
                                       (map-elt mode :id)))
                               (agent-shell--get-available-modes (agent-shell--state))))
         (selection (completing-read "Set session mode: "
                                     (mapcar #'car mode-choices)
                                     nil t nil nil default-mode-name))
         (selected-mode-id (cdr (seq-find (lambda (choice)
                                            (string= selection (car choice)))
                                          mode-choices))))
    (unless selected-mode-id
      (user-error "Unknown session mode: %s" selection))
    (when (and current-mode-id (string= selected-mode-id current-mode-id))
      (error "Session mode already %s" selection))
    (agent-shell--config-option-set-mode-id
     :mode-id selected-mode-id
     :on-success on-success)))

(defun agent-shell--model-choices (models)
  "Return model picker choices for MODELS as (TITLE . MODEL-ID) pairs.

Each title aligns the model's name and id.  When any model names its
effort levels (:reasoning-efforts, from claude-agent-acp), every title
also lists them, so the picker shows which efforts a model offers
before switching to it.

For example:

  (agent-shell--model-choices
   \\='(((:model-id . \"opus\") (:name . \"Opus\")
      (:reasoning-efforts . (\"low\" \"max\")))
     ((:model-id . \"haiku\") (:name . \"Haiku\"))))
  => \\='((\"Opus   (opus)   effort: low/max\" . \"opus\")
       (\"Haiku  (haiku)  no effort levels\" . \"haiku\"))"
  (let ((columns (list #'agent-shell--config-option-value-display-name
                       (lambda (model)
                         (format "(%s)" (map-elt model :model-id))))))
    (when (seq-some (lambda (model) (map-elt model :reasoning-efforts)) models)
      (setq columns
            (append columns
                    (list (lambda (model)
                            (if-let* ((efforts (map-elt model :reasoning-efforts)))
                                (concat "effort: " (string-join efforts "/"))
                              "no effort levels"))))))
    (seq-mapn (lambda (title model)
                (cons title (map-elt model :model-id)))
              (agent-shell--align-alist :data models :columns columns)
              models)))

(defun agent-shell-set-session-model (&optional on-success)
  "Set session model.

Optionally, get notified of completion with ON-SUCCESS function."
  (declare (modes agent-shell-mode))
  (interactive)
  (unless (derived-mode-p 'agent-shell-mode)
    (user-error "Not in an agent-shell buffer"))
  (unless (map-nested-elt (agent-shell--state) '(:session :id))
    (user-error "No active session"))
  (unless (agent-shell--get-available-models (agent-shell--state))
    (user-error "No session models available"))
  (let* ((current-model-id (agent-shell--current-model-id (agent-shell--state)))
         (available-models (agent-shell--get-available-models (agent-shell--state)))
         (default-model-name (and current-model-id
                                  (map-elt (seq-find (lambda (model)
                                                       (string= (map-elt model :model-id) current-model-id))
                                                     available-models)
                                           :name)))
         (model-choices (agent-shell--model-choices available-models))
         (selection (completing-read "Set model: "
                                     (mapcar #'car model-choices)
                                     nil t nil nil
                                     (and default-model-name
                                          (car (seq-find (lambda (choice)
                                                           (string-prefix-p default-model-name (car choice)))
                                                         model-choices)))))
         (selected-model-id (cdr (seq-find (lambda (choice)
                                             (string= selection (car choice)))
                                           model-choices))))
    (unless selected-model-id
      (user-error "Unknown model: %s" selection))
    (when (and current-model-id (string= selected-model-id current-model-id))
      (error "Session model already %s" (map-elt (seq-find (lambda (model)
                                                             (string= (map-elt model :model-id) selected-model-id))
                                                           available-models)
                                                 :name)))
    (agent-shell--config-option-set-model-id
     :model-id selected-model-id
     :on-success on-success)))

(defun agent-shell-set-session-thought-level (&optional on-success)
  "Set thought level (reasoning effort) for the current session.

Optionally, get notified of completion with ON-SUCCESS function."
  (declare (modes agent-shell-mode))
  (interactive)
  (unless (derived-mode-p 'agent-shell-mode)
    (user-error "Not in an agent-shell buffer"))
  (unless (map-nested-elt (agent-shell--state) '(:session :id))
    (user-error "No active session"))
  (unless (agent-shell--get-available-thought-levels (agent-shell--state))
    (user-error "Agent does not advertise a thought level option for this session"))
  (let* ((current-id (agent-shell--current-thought-level-id (agent-shell--state)))
         (option (agent-shell--config-option-by-category (agent-shell--state) "thought_level"))
         (choices (mapcar (lambda (value)
                            (cons (agent-shell--config-option-value-display-name value)
                                  (map-elt value :value)))
                          (agent-shell--get-available-thought-levels (agent-shell--state))))
         (default-name (when current-id
                         (or (car (rassoc current-id choices))
                             (agent-shell--config-option-value-name option current-id))))
         (selection (completing-read "Set thought level: "
                                     (mapcar #'car choices)
                                     nil t nil nil default-name))
         (selected-id (cdr (seq-find (lambda (choice)
                                       (string= selection (car choice)))
                                     choices))))
    (unless selected-id
      (user-error "Unknown thought level: %s" selection))
    (when (and current-id (string= selected-id current-id))
      (error "Thought level already %s" selection))
    (agent-shell--config-option-set-thought-level-id
     :thought-level-id selected-id
     :on-success on-success)))

(defun agent-shell-set-session-config-option (&optional on-success)
  "Set a session config option.

Only `select' options are offered.  Optionally, get notified of completion
with ON-SUCCESS function."
  (declare (modes agent-shell-mode))
  (interactive)
  (unless (derived-mode-p 'agent-shell-mode)
    (user-error "Not in an agent-shell buffer"))
  (unless (map-nested-elt (agent-shell--state) '(:session :id))
    (user-error "No active session"))
  (unless (agent-shell--select-config-options (agent-shell--state))
    (user-error "No session config options available"))
  (let* ((config-choices (mapcar (lambda (option)
                                   (cons (map-elt option :name)
                                         option))
                                 (agent-shell--select-config-options (agent-shell--state))))
         (config-selection
          (completing-read
           "Set session option: "
           (lambda (string pred action)
             (if (eq action 'metadata)
                 `(metadata
                   (annotation-function
                    . ,(lambda (name)
                         (when-let* ((option (map-elt config-choices name)))
                           (concat
                            "  (current: "
                            (or (agent-shell--config-option-value-name
                                 option
                                 (map-elt option :current-value))
                                "")
                            ") "
                            (or (map-elt option :description) "")))))
                   (eager-display . t))
               (complete-with-action action config-choices string pred)))
           nil t))
         (selected-config-option (cdr (seq-find (lambda (choice)
                                                  (string= config-selection (car choice)))
                                                config-choices))))
    (unless selected-config-option
      (user-error "Unknown session config option: %s" config-selection))
    (let* ((value-choices (agent-shell--config-option-value-choices
                           selected-config-option))
           (current-value (map-elt selected-config-option :current-value))
           (default-value-name (car (seq-find (lambda (choice)
                                                (equal (map-elt (cdr choice) :value)
                                                       current-value))
                                              value-choices)))
           (value-selection
            (completing-read
             "Set value: "
             (lambda (string pred action)
               (if (eq action 'metadata)
                   `(metadata
                     (annotation-function
                      . ,(lambda (name)
                           (when-let* ((value (map-elt value-choices name)))
                             (concat
                              (if (equal (map-elt value :value) current-value)
                                  "  [current]"
                                "   ")
                              (when-let* ((description (map-elt value :description)))
                                (concat " " description))))))
                     (eager-display . t))
                 (complete-with-action action value-choices string pred)))
             nil t nil nil default-value-name))
           (selected-value (map-elt (cdr (seq-find (lambda (choice)
                                                     (string= value-selection (car choice)))
                                                   value-choices))
                                    :value)))
      (unless selected-value
        (user-error "Unknown session config value: %s" value-selection))
      (when (equal selected-value current-value)
        (error "%s already %s" config-selection value-selection))
      (agent-shell--set-session-config-option
       :config-id (map-elt selected-config-option :id)
       :value selected-value
       :on-success (lambda ()
                     (message "%s: %s" config-selection value-selection)
                     (when on-success
                       (funcall on-success)))))))

(defun agent-shell--make-auth-status (acp-auth-status)
  "Return ACP-AUTH-STATUS as an alist of :state and :accounts.

ACP-AUTH-STATUS is the params of an `auth/status_update' notification
as per the ACP RFD:

  https://agentclientprotocol.com/rfds/get-auth-state

Accounts are for display only, so those without a label are skipped.

For example:

  ((state . \"authenticated\")
   (accounts . [((label . \"Claude Max\")
                 (active . t)
                 (email . \"user@example.com\"))
                ((active . t))]))

becomes:

  ((:state . \"authenticated\")
   (:accounts . (((:label . \"Claude Max\")
                  (:description)
                  (:active . t)
                  (:name)
                  (:email . \"user@example.com\")
                  (:organization)))))"
  (list (cons :state (map-elt acp-auth-status 'state))
        (cons :accounts
              (seq-keep
               (lambda (acp-account)
                 (when (stringp (map-elt acp-account 'label))
                   (list (cons :label (map-elt acp-account 'label))
                         (cons :description (map-elt acp-account 'description))
                         (cons :active (eq (map-elt acp-account 'active) t))
                         (cons :name (map-elt acp-account 'name))
                         (cons :email (map-elt acp-account 'email))
                         (cons :organization (map-elt acp-account 'organization)))))
               (map-elt acp-auth-status 'accounts)))))

(defun agent-shell--format-auth-status (auth-status)
  "Format AUTH-STATUS for shell rendering.

AUTH-STATUS is as returned by `agent-shell--make-auth-status'.  Lists
each account's label, description and organization, leaving out the
user's name and email.  Without accounts, shows the state instead.

Example output:

  Claude Max (active)
  Example Inc.

  Vertex AI"
  (if-let* ((accounts (map-elt auth-status :accounts)))
      (string-join
       (seq-map
        (lambda (account)
          (let ((details (string-join
                          (seq-filter #'stringp
                                      (list (map-elt account :description)
                                            (map-elt account :organization)))
                          ", ")))
            (concat (propertize (map-elt account :label)
                                'font-lock-face 'agent-shell-list-name)
                    (when (map-elt account :active)
                      (propertize " (active)" 'font-lock-face 'agent-shell-secondary))
                    (unless (string-empty-p details)
                      (concat "\n" (propertize details 'font-lock-face 'agent-shell-secondary))))))
        accounts)
       "\n\n")
    (propertize (format "%s" (or (map-elt auth-status :state) "unknown"))
                'font-lock-face 'agent-shell-secondary)))

(defun agent-shell--format-available-modes (modes)
  "Format MODES for shell rendering."
  (string-join
   (seq-map
    (lambda (mode)
      (let ((name (when (map-elt mode :name)
                    (propertize (format "%s (id: %s)"
                                        (map-elt mode :name)
                                        (map-elt mode :id))
                                'font-lock-face 'agent-shell-list-name)))
            (desc (when (map-elt mode :description)
                    (propertize (map-elt mode :description)
                                'font-lock-face 'agent-shell-secondary))))
        (if desc
            (concat name "\n" desc)
          name)))
    modes)
   "\n\n"))

(defun agent-shell--format-available-models (models)
  "Format MODELS for shell rendering."
  (string-join
   (seq-map
    (lambda (model)
      (let ((name (concat
                   (when (map-elt model :name)
                     (propertize (map-elt model :name)
                                 'font-lock-face 'agent-shell-list-name))
                   (when (map-elt model :model-id)
                     (propertize (format " (id: %s)" (map-elt model :model-id))
                                 'font-lock-face 'agent-shell-list-name))
                   (when (map-elt model :recommended)
                     (propertize " (recommended)"
                                 'font-lock-face 'agent-shell-secondary))))
            (desc (when (map-elt model :description)
                    (propertize (map-elt model :description)
                                'font-lock-face 'agent-shell-secondary))))
        (if desc
            (concat name "\n" desc)
          name)))
    models)
   "\n\n"))

;;; Transient

(transient-define-prefix agent-shell-help-menu ()
  "Transient menu for `agent-shell' commands."
  [["Navigation"
    ("<tab>" "Next item" agent-shell-next-item :transient t)
    ("<backtab>" "Previous item" agent-shell-previous-item :transient t)
    ("C-M-u" "Up to table's first cell" agent-shell-backward-up-item :transient t)]
   ["Insert"
    ("!" "Shell command" agent-shell-insert-shell-command-output :transient t)
    ("@" "File" agent-shell-insert-file :transient t)
    ("d" "Dwim" agent-shell-send-dwim :transient t)
    ]]
  [["Session"
    ("m" "Cycle modes" agent-shell-cycle-session-mode :transient t)
    ("M" "Set mode" agent-shell-set-session-mode :transient t)
    ("v" "Set model" agent-shell-set-session-model :transient t)
    ("t" "Set thought level" agent-shell-set-session-thought-level :transient t)
    ("o" "Set option" agent-shell-set-session-config-option :transient t)
    ("C" "Interrupt" agent-shell-interrupt :transient t)
    ("g" "Set goal" agent-shell-set-goal :if agent-shell--goal-supported-p)
    ("G" "Clear goal" agent-shell-clear-goal :if agent-shell--goal-supported-p)]
   ["Shell"
    ("b" "Toggle" agent-shell-toggle :transient t)
    ("N" "New shell" agent-shell-new-shell)]]
  (interactive nil agent-shell-mode)
  (transient-setup 'agent-shell-help-menu))

;;; Transcript

(defcustom agent-shell-transcript-file-path-function #'agent-shell--default-transcript-file-path
  "Function to generate the full transcript file path.
Called with no arguments, should return a string path or nil to disable.
When nil, transcript saving is disabled."
  :type '(choice (const :tag "Disabled" nil)
                 (function :tag "Custom function"))
  :group 'agent-shell)

(defun agent-shell--default-transcript-file-path ()
  "Generate a transcript file path in project root.

For example:

 project/.agent-shell/transcripts/.

A remote project's transcripts are written on this machine instead, so
streaming a turn doesn't append to a file over the network."
  (let* ((dir (agent-shell--dot-subdir "transcripts" :local t))
         (filename (format-time-string "%F-%H-%M-%S.md"))
         (filepath (expand-file-name filename dir)))
    filepath))

(defun agent-shell--transcript-file-path ()
  "Return the transcript file path, or nil if disabled."
  (when-let* ((path-fn agent-shell-transcript-file-path-function))
    (condition-case err
        (funcall path-fn)
      (error
       (message "Failed to generate transcript path: %S" err)
       nil))))

(defun agent-shell--make-transcript-frontmatter (fields)
  "Return FIELDS rendered as a YAML frontmatter block.

FIELDS is an alist mapping string keys to string or Lisp time values.
Strings are emitted as double-quoted YAML scalars.  Times are emitted
unquoted in ISO 8601, so YAML reads them as timestamps.  Fields with
nil values are skipped, so optional fields can be passed as is.

For example:

  (agent-shell--make-transcript-frontmatter
   \=`((\"agent\" . \"Claude\")
     (\"started\" . ,(current-time))
     (\"model\" . nil)))

returns:

  ---
  agent: \"Claude\"
  started: 2025-11-02T18:17:41-05:00
  ---"
  (format "---
%s
---

"
          (string-join
           (map-apply (lambda (key value)
                        (format "%s: %s" key
                                (if (stringp value)
                                    (json-encode-string value)
                                  (format-time-string "%FT%T%:z" value))))
                      (map-filter (lambda (_key value) value) fields))
           "\n")))

(defun agent-shell--transcript-frontmatter-fields ()
  "Return the shell's transcript frontmatter fields, started now.

For example:

  ((\"agent\" . \"Claude\")
   (\"started\" . (26951 3205 123456 0))
   (\"working_directory\" . \"/path/to/project/\")
   (\"session_id\" . \"4526d669-3d57-4e2c-a739-9dc0b82f1775\")
   (\"model\" . \"default\")
   (\"title\" . \"Fix the login redirect\"))"
  (list (cons "agent" (or (map-nested-elt agent-shell--state '(:agent-config :mode-line-name))
                          (map-nested-elt agent-shell--state '(:agent-config :buffer-name))
                          "Unknown Agent"))
        (cons "started" (current-time))
        (cons "working_directory" (agent-shell-cwd))
        (cons "session_id" (map-nested-elt agent-shell--state '(:session :id)))
        (cons "model" (map-nested-elt agent-shell--state '(:session :model-id)))
        ;; Seeded from the first prompt before the file exists, so write
        ;; whatever the session has.
        (cons "title" (agent-shell--transcript-title-line
                       (map-nested-elt agent-shell--state '(:session :title))))))

(defun agent-shell--ensure-transcript-file ()
  "Return the transcript file path, creating it with header if needed.

Also recreates the file and its directory if deleted mid-session, as
long as the shell's working directory still exists.  On failure,
disable the transcript for this shell and return nil."
  (unless (derived-mode-p 'agent-shell-mode)
    (user-error "Not in an agent-shell buffer"))
  (when-let* ((filepath agent-shell--transcript-file)
              (dir (file-name-directory filepath)))
    (unless (file-exists-p filepath)
      (condition-case err
          (progn
            (unless (file-directory-p (agent-shell-cwd))
              (error "%s no longer exists" (agent-shell-cwd)))
            (make-directory dir t)
            (write-region
             (concat (agent-shell--make-transcript-frontmatter
                      (agent-shell--transcript-frontmatter-fields))
                     "# Agent Shell Transcript

")
             nil filepath nil 'no-message)
            (message "Created %s"
                     (agent-shell--shorten-paths filepath t)))
        (error
         (setq-local agent-shell--transcript-file nil)
         (message "Transcript disabled: %s" (error-message-string err)))))
    agent-shell--transcript-file))

(defun agent-shell--find-session-transcript (session-id directory)
  "Return the newest transcript in DIRECTORY for SESSION-ID, or nil.

Matches the `session_id' in each transcript's frontmatter (see
`agent-shell--ensure-transcript-file'), reading no more than the first
kilobyte of each file.  Newest means most recently modified.

For example, with DIRECTORY holding 2026-12-07-18-13-02.md, whose
frontmatter has

  session_id: \"4526d669-3d57-4e2c-a739-9dc0b82f1775\"

returns that file's path for SESSION-ID
\"4526d669-3d57-4e2c-a739-9dc0b82f1775\"."
  (when (file-directory-p directory)
    (with-temp-buffer
      (seq-find (lambda (file)
                  (erase-buffer)
                  (insert-file-contents file nil 0 1024)
                  (when-let* (((looking-at "---\n"))
                              (end (search-forward "\n---\n" nil t)))
                    (goto-char (point-min))
                    (search-forward (format "\nsession_id: %s\n"
                                            (json-encode-string session-id))
                                    end t)))
                (mapcar #'car
                        (sort (directory-files-and-attributes directory t "\\.md\\'" t)
                              (lambda (a b)
                                (time-less-p (file-attribute-modification-time (cdr b))
                                             (file-attribute-modification-time (cdr a))))))))))

(defun agent-shell--use-session-transcript (session-id)
  "Write the shell's transcript to SESSION-ID's existing one, if any.

Called once a session is resumed or loaded, so its conversation carries
on in the transcript it started in rather than a new one.  Looks in the
directory of the shell's own transcript path, so a custom
`agent-shell-transcript-file-path-function' works too.  Leaves the path
alone when there's no such transcript, or transcripts are disabled.

For example, resuming session \"4526d669-3d57-4e2c-a739-9dc0b82f1775\"
in a shell whose transcript would be

  project/.agent-shell/transcripts/2026-12-07-19-21-45.md

switches it to

  project/.agent-shell/transcripts/2026-12-07-18-13-02.md

when that file's frontmatter has the session's id."
  (when-let* ((agent-shell--transcript-file)
              (existing (agent-shell--find-session-transcript
                         session-id
                         (file-name-directory agent-shell--transcript-file))))
    (setq-local agent-shell--transcript-file existing)))

(cl-defun agent-shell--fork-transcript (&key session-id cursor-id)
  "Start the shell's transcript as a copy of forked SESSION-ID's, if any.

Called once a session is forked, so its transcript carries the
conversation so far and the fork's turns append after it.  The copy's
frontmatter is the fork's own, plus a `forked_from' field naming
SESSION-ID.  Leaves the transcript alone when it already exists,
transcripts are disabled, or SESSION-ID has no transcript.

With CURSOR-ID, the fork ended there rather than at the end of
SESSION-ID.  Transcripts don't record cursors, so leave the conversation
out rather than include interactions the fork doesn't have.

For example, forking session \"4526d669-3d57-4e2c-a739-9dc0b82f1775\"
into a shell whose transcript would be

  project/.agent-shell/transcripts/2026-12-07-19-21-45.md

writes that file with

  ---
  agent: \"Claude\"
  started: 2026-12-07T19:21:45+00:00
  working_directory: \"/path/to/project/\"
  session_id: \"9b1f0a3e-5c2d-4e8f-a1b2-c3d4e5f60718\"
  model: \"default\"
  forked_from: \"4526d669-3d57-4e2c-a739-9dc0b82f1775\"
  ---

followed by the body of SESSION-ID's transcript."
  (when-let* ((file agent-shell--transcript-file)
              ((not (file-exists-p file)))
              (source (agent-shell--find-session-transcript
                       session-id (file-name-directory file))))
    (let ((frontmatter (agent-shell--make-transcript-frontmatter
                        (append (agent-shell--transcript-frontmatter-fields)
                                (list (cons "forked_from" session-id))))))
      (with-demoted-errors "Couldn't copy forked transcript: %S"
        (with-temp-buffer
          (insert-file-contents source)
          (search-forward "\n---\n")
          (skip-chars-forward "\n")
          (delete-region (point-min) (if cursor-id (point-max) (point)))
          (insert frontmatter)
          (when cursor-id
            (insert "# Agent Shell Transcript\n\n"))
          (write-region nil nil file nil 'no-message))
        (message "Created %s" (agent-shell--shorten-paths file t))))))

(defun agent-shell--transcript-title-line (title)
  "Return TITLE as a transcript header field holds it, or nil when blank.

A title seeded from a prompt can span lines while a header field
cannot, so only its first line is kept, trimmed.

For example, \"  Fix the reader\\nand more\" returns \"Fix the reader\"."
  (let ((line (string-trim (car (split-string (or title "") "\n")))))
    (unless (string-empty-p line)
      line)))

(defun agent-shell--set-transcript-title-in-text (text title)
  "Return TEXT with the transcript header's title set to TITLE.

In a header written as YAML frontmatter (see
`agent-shell--make-transcript-frontmatter'), the title is the `title'
key.  The frontmatter opens with a `---' line and ends at the next one.
In an older Markdown header, the title is the `**Title:**' field, and
the header ends at the `---' separator, or at the first speaker heading
when a transcript has no separator.

Replaces the title when the header already has one, otherwise inserts
it as the header's last field.  Only the header is searched: the body
quotes transcript headers verbatim whenever an agent echoes a file or
an older transcript, and those lines must be left alone.

TITLE is reduced to its first line, since a title seeded from a prompt
can span lines while a header field cannot.  TEXT is returned unchanged
when TITLE is blank.

For example:

  (agent-shell--set-transcript-title-in-text
   \"**Agent:** Claude\\n\\n---\\n\" \"Fix the reader\")
    => \"**Agent:** Claude\\n**Title:** Fix the reader\\n\\n---\\n\""
  (if-let* ((title (agent-shell--transcript-title-line title)))
      (with-temp-buffer
        (insert text)
        (if-let* ((frontmatter-end
                   (save-excursion
                     (goto-char (point-min))
                     (and (looking-at "---[ \t]*$")
                          (progn (forward-line 1) t)
                          (re-search-forward "^---[ \t]*$" nil t)
                          (match-beginning 0))))
                  (field (format "title: %s" (json-encode-string title))))
            (progn
              (goto-char (point-min))
              (if (re-search-forward "^title:.*$" frontmatter-end t)
                  (replace-match field t t)
                (goto-char frontmatter-end)
                (insert field "\n")))
          (let ((header-end (save-excursion
                              (goto-char (point-min))
                              (cond
                               ((re-search-forward "^---[ \t]*$" nil t)
                                (match-beginning 0))
                               ((progn
                                  (goto-char (point-min))
                                  (re-search-forward "^## " nil t))
                                (match-beginning 0))
                               (t (point-max))))))
            (goto-char (point-min))
            (if (re-search-forward "^\\*\\*Title:\\*\\*.*$" header-end t)
                (replace-match (format "**Title:** %s" title) t t)
              (goto-char header-end)
              (skip-chars-backward " \t\n")
              (if (bolp)
                  (insert (format "**Title:** %s\n" title))
                (insert (format "\n**Title:** %s" title))))))
        (buffer-string))
    text))

(defun agent-shell--update-transcript-title (title)
  "Write TITLE into the transcript header of the current buffer's file.

Does nothing when transcripts are disabled, when TITLE is blank, or
when the transcript file does not exist yet.  Rewrites the whole file,
which is why it is only called when a title actually changes: agents
supply one generated title per session and users rename by hand.

The file is written back with the coding system it was read with.  Tool
output puts null bytes into transcripts, and Emacs reads such a file
with `no-conversion', so the buffer holds raw bytes; writing without
naming that coding system again would ask the user to choose one and
re-encode the file."
  (when-let* ((filepath agent-shell--transcript-file)
              ((stringp title))
              ((not (string-empty-p (string-trim title))))
              ((file-exists-p filepath)))
    (condition-case err
        (with-temp-buffer
          (insert-file-contents filepath)
          (let* ((coding (or last-coding-system-used
                             buffer-file-coding-system))
                 (text (buffer-string))
                 (updated (agent-shell--set-transcript-title-in-text
                           text title)))
            (unless (equal text updated)
              (erase-buffer)
              (insert updated)
              (let ((coding-system-for-write coding))
                (write-region nil nil filepath nil 'no-message)))))
      (error
       (message "Failed to write transcript title: %S" err)))))

;; A transcript's header is at its top, and well under this size.
(defconst agent-shell--transcript-header-bytes 4096
  "Bytes read from a transcript's start to find its header.")

(defun agent-shell--transcript-header-session-id (text)
  "Return the session id in the transcript header TEXT starts with, or nil.

Reads the `session_id' key of a YAML frontmatter header (see
`agent-shell--make-transcript-frontmatter') or the `**Session ID:**'
field of an older Markdown header, which ends at the `---' separator.
Only the header is searched, since the body quotes transcript headers
verbatim whenever an agent echoes another transcript.

  (agent-shell--transcript-header-session-id
   \"---\\nagent: \\\"Claude\\\"\\nsession_id: \\\"s1\\\"\\n---\\n\")
  ;; => \"s1\""
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (if (looking-at "---[ \t]*$")
        (let ((end (progn
                     (forward-line 1)
                     (save-excursion
                       (and (re-search-forward "^---[ \t]*$" nil t)
                            (match-beginning 0))))))
          (when (and end
                     (re-search-forward "^session_id:[ \t]*\\(\".*\"\\)[ \t]*$" end t))
            (ignore-errors (json-read-from-string (match-string 1)))))
      (let ((end (save-excursion
                   (cond
                    ((re-search-forward "^---[ \t]*$" nil t)
                     (match-beginning 0))
                    ((re-search-forward "^## " nil t)
                     (match-beginning 0))
                    (t (point-max))))))
        (when (re-search-forward "^\\*\\*Session ID:\\*\\*[ \t]*\\(.*[^ \t\n]\\)[ \t]*$" end t)
          (match-string 1))))))

(defun agent-shell--transcript-search-directories (buffer)
  "Return the directories holding transcripts of BUFFER's shell's sessions.

These are the transcripts root that `agent-shell-dot-subdir-function'
names (see `agent-shell--dot-subdir-path'), which a custom
`agent-shell-transcript-file-path-function' may nest transcripts under,
and the directory of the shell's own transcript, unless that is inside
the root.  Missing directories are left out, and nothing is created."
  (with-current-buffer buffer
    (let* ((root (condition-case nil
                     (agent-shell--dot-subdir-path "transcripts" :local t)
                   (error nil)))
           (root (when (and root (file-directory-p root))
                   (file-name-as-directory root)))
           (own (when-let* ((file agent-shell--transcript-file)
                            (dir (file-name-directory file))
                            ((file-directory-p dir)))
                  (file-name-as-directory dir))))
      (delq nil (list root
                      (unless (and root own (file-in-directory-p own root))
                        own))))))

(defun agent-shell--session-transcript-files (directories session-id)
  "Return the transcripts under DIRECTORIES whose header names SESSION-ID.

A session gets a transcript per shell that ran it, each named by when
it started (see `agent-shell--default-transcript-file-path'), so only
the header ties a file to a session; see
`agent-shell--transcript-header-session-id'.  Each directory is searched
recursively, since a custom `agent-shell-transcript-file-path-function'
may nest transcripts, say by date.  `subagents' directories are skipped:
subagent transcripts go with the transcript that spawned them (see
`agent-shell--delete-transcripts').  Missing directories are skipped,
and a directory inside another is searched once."
  (let ((directories (seq-filter #'file-directory-p (delq nil directories))))
    (seq-filter
     (lambda (file)
       (and (file-regular-p file)
            (with-temp-buffer
              (insert-file-contents file nil 0 agent-shell--transcript-header-bytes)
              ;; Most files don't name the session at all; skip them unparsed.
              (and (search-forward session-id nil t)
                   (progn
                     (goto-char (point-min))
                     ;; A long title can push the frontmatter's end past
                     ;; the bytes read, so read on.
                     (when (and (looking-at "---[ \t]*$")
                                (not (save-excursion
                                       (forward-line 1)
                                       (re-search-forward "^---[ \t]*$" nil t))))
                       (erase-buffer)
                       (insert-file-contents file))
                     (equal session-id
                            (agent-shell--transcript-header-session-id
                             (buffer-string))))))))
     (seq-uniq
      (mapcan (lambda (directory)
                (directory-files-recursively
                 directory "\\.md\\'" nil
                 (lambda (dir)
                   (not (equal (file-name-nondirectory dir) "subagents")))))
              directories)))))

(defun agent-shell--delete-transcripts (files roots)
  "Delete transcript FILES and their subagents' transcripts, within ROOTS.

A transcript's subagents write to a directory named after it (see
`agent-shell-subagents--transcript-directory'), which goes too, along
with its parent when that is left empty.  So does the transcript's own
directory when left empty, as long as it is inside one of ROOTS, the
directories FILES were found under, and not one of them.  Directories
still holding anything, such as screenshots, stay."
  (let ((roots (mapcar #'file-name-as-directory roots)))
    (dolist (file files)
      (delete-file file)
      (let ((subagents (agent-shell-subagents--transcript-directory file nil))
            (parent (file-name-sans-extension file))
            (own (file-name-directory file)))
        (when (file-directory-p subagents)
          (delete-directory subagents t))
        (when (and (file-directory-p parent)
                   (directory-empty-p parent))
          (delete-directory parent))
        (when (and (seq-some (lambda (root)
                               (and (file-in-directory-p own root)
                                    (not (file-equal-p own root))))
                             roots)
                   (directory-empty-p own))
          (delete-directory own))))))

(defun agent-shell--indent-markdown-headers (text)
  "Indent markdown headers in TEXT by 2 levels for transcript hierarchy.

Increases the level of all markdown headers while leaving content
inside code blocks unchanged.  Headers are capped at level 6
since markdown doesn't support deeper levels.

For example:

  (agent-shell--indent-markdown-headers \"# Foo\")
    => \"### Foo\"
  (agent-shell--indent-markdown-headers \"##### Deep\")
    => \"###### Deep\""
  (unless (stringp text)
    (setq text (or text "")))
  (let ((lines (split-string text "\n"))
        (in-code-block nil)
        (result nil))
    (dolist (line lines)
      (cond
       ;; Toggle code block state on fence lines (3+ backticks).
       ((string-match "\\`\\(```+\\)" line)
        (if in-code-block
            (when (>= (length (match-string 1 line)) in-code-block)
              (setq in-code-block nil))
          (setq in-code-block (length (match-string 1 line))))
        (push line result))
       ;; Outside code blocks, indent header lines.
       ((and (not in-code-block)
             (string-match "\\`\\(#+\\) " line))
        (let* ((hashes (match-string 1 line))
               (new-level (min 6 (+ (length hashes) 2)))
               (new-hashes (make-string new-level ?#)))
          (push (replace-regexp-in-string "\\`#+ " (concat new-hashes " ") line)
                result)))
       (t (push line result))))
    (mapconcat #'identity (nreverse result) "\n")))


(cl-defun agent-shell--append-transcript (&key text file-path)
  "Append TEXT to the transcript at FILE-PATH."
  (when (and file-path (agent-shell--ensure-transcript-file))
    (condition-case err
        (write-region text nil file-path t 'no-message)
      (error
       (setq-local agent-shell--transcript-file nil)
       (message "Transcript disabled: %s" (error-message-string err))))))

(cl-defun agent-shell--separate-transcript-after-agent-message (&key last-entry-type file-path)
  "Append a blank-line separator to the transcript at FILE-PATH.

Write the separator only when LAST-ENTRY-TYPE is
\"agent_message_chunk\", i.e. the turn ended while streaming an
agent message.  An agent message chunk may end without a trailing
newline (for example when interrupted), and without this separator
the next transcript section header lands on the same line as the
message body.  Call this at turn end on both the success and
failure paths."
  (when (equal last-entry-type "agent_message_chunk")
    (agent-shell--append-transcript :text "\n\n" :file-path file-path)))

(defun agent-shell--extract-tool-parameters (raw-input)
  "Extract and format tool parameters from RAW-INPUT.
Returns a formatted string of key parameters, or nil if no relevant
parameters found.  Excludes `command' and `description' as these are
already shown separately in transcript entries.

For example, given RAW-INPUT:

  \\='((filePath . \"/home/user/project/file.el\")
    (offset . 10)
    (limit . 20)
    (command . \"grep -r foo\")
    (description . \"Search for foo\"))

returns:

  \"filePath: /home/user/project/file.el
  offset: 10
  limit: 20\""
  (when-let* (((listp raw-input))
              (excluded-keys '(command description plan))
              (params (seq-remove
                       (lambda (pair)
                         (or (not (consp pair))
                             (let ((key (car pair))
                                   (value (cdr pair)))
                               (or (memq key excluded-keys)
                                   (null value)
                                   (and (stringp value) (string-empty-p value))))))
                       raw-input)))
    (mapconcat (lambda (pair)
                 (format "%s: %s"
                         (symbol-name (car pair))
                         (cond
                          ((stringp (cdr pair)) (cdr pair))
                          ((numberp (cdr pair)) (number-to-string (cdr pair)))
                          ((eq (cdr pair) t) "true")
                          (t (prin1-to-string (cdr pair))))))
               params
               "\n")))

(defun agent-shell--longest-backtick-run (text)
  "Return the length of the longest consecutive backtick sequence in TEXT.

For example:

  (agent-shell--longest-backtick-run \"no backticks\")
    => 0
  (agent-shell--longest-backtick-run \"has ``` three\")
    => 3
  (agent-shell--longest-backtick-run \"has ```` four and ``` three\")
    => 4"
  (let ((pos 0)
        (max-run 0))
    (while (string-match "`+" text pos)
      (setq max-run (max max-run (- (match-end 0) (match-beginning 0)))
            pos (match-end 0)))
    max-run))

(cl-defun agent-shell--make-transcript-tool-call-entry (&key status title kind description command parameters output)
  "Create a formatted transcript entry for a tool call.

Includes STATUS, TITLE, KIND, DESCRIPTION, COMMAND, PARAMETERS, and OUTPUT."
  (let* ((trimmed (string-trim output))
         (fence (make-string (max 3 (1+ (agent-shell--longest-backtick-run trimmed))) ?`)))
    (concat
     (agent-shell--truncate-tool-lines
      (concat
       (format "\n\n### Tool Call [%s]: %s\n"
               (or status "no status") (or title ""))
       (when kind
         (format "\n**Tool:** %s" kind))
       (format "\n**Timestamp:** %s" (format-time-string "%F %T"))
       (when description
         (format "\n**Description:** %s" description))
       (when command
         (format "\n**Command:** %s" command))
       (when parameters
         (format "\n**Parameters:**\n%s" parameters))))
     "\n\n"
     fence
     "\n"
     trimmed
     "\n"
     fence
     "\n")))

(defun agent-shell-open-transcript ()
  "Open the transcript file for the current `agent-shell' buffer."
  (declare (modes agent-shell-mode))
  (interactive)
  (unless (derived-mode-p 'agent-shell-mode)
    (error "Not in an agent-shell buffer"))
  (unless agent-shell--transcript-file
    (error "No transcript file available for this buffer"))
  (unless (file-exists-p agent-shell--transcript-file)
    (error "Transcript file does not exist: %s" agent-shell--transcript-file))
  (find-file agent-shell--transcript-file))

(defun agent-shell--echo (format-string &rest args)
  "Echo FORMAT-STRING and ARGS to the echo area without logging.

Like `message', but binds `message-log-max' to nil so the text is shown
transiently and not recorded in the *Messages* buffer.  Useful for
ephemeral status such as the pending prompt queue."
  (let ((message-log-max nil))
    (apply #'message format-string args)))

(defun agent-shell-narrow-to-block (count)
  "Narrow to the last COUNT navigatable blocks in the current buffer.
The buffer must be an `agent-shell-mode' buffer.  Narrow from the
start of the COUNTth-from-last navigatable block to `point-max'."
  (declare (modes agent-shell-mode))
  (interactive "P")
  (unless (derived-mode-p 'agent-shell-mode)
    (error "Not in an agent-shell buffer"))
  (save-excursion
    (widen)
    (goto-char (point-max))
    (dotimes (_ (or count 1)) (agent-shell-ui-backward-block))
    (when-let* ((block (agent-shell-ui--block-range :position (point))))
      (narrow-to-region (map-elt block :start) (point-max)))))

(defun agent-shell-quote-region ()
  "Quote the active region into the shell's latest prompt.

If point is at the last prompt, behave as regular editing (typing
the originating key) so the user can type `r' as plain input.

Otherwise, when a region is active, wrap it as a Markdown block quote
and insert it at the live prompt, point left below it, ready to type.
The mark is left where point was, so \\[universal-argument] \\[set-mark-command]
returns to where reading stopped, and so does \\[xref-go-back].  Busy
or not makes no difference: with `agent-shell-persistent-prompt-enabled'
there is a prompt to quote into for the whole turn.

Falls back to reading a follow-up prompt in the minibuffer, prefilled
with the block quote, when there is no prompt to insert into."
  (declare (modes agent-shell-mode))
  (interactive)
  (unless (derived-mode-p 'agent-shell-mode)
    (error "Not in a shell"))
  (cond
   ;; Composing at the live prompt: behave as regular editing.
   ((agent-shell--typing-at-prompt-p)
    (self-insert-command 1))
   ;; Region active and not at prompt: quote into prompt or queue.
   ((and (not (shell-maker-point-at-last-prompt-p))
         (region-active-p))
    (let ((quoted (agent-shell--block-quote
                   (string-trim
                    (map-elt (agent-shell--get-region :deactivate t) :content)))))
      (if (not (agent-shell--can-insert-into-prompt-p))
          (agent-shell--prompt-send
           :prompt (agent-shell--prompt-queue-read :initial (concat "\n\n" quoted "\n\n")))
        (push-mark nil t)
        (xref-push-marker-stack)
        (agent-shell-insert :text (concat quoted "\n\n")
                            :shell-buffer (current-buffer)
                            :no-focus t)
        (goto-char (point-max)))))
   ;; Otherwise: fall back to self-insert.
   (t
    (self-insert-command 1))))

(defun agent-shell--typing-at-prompt-p ()
  "Return non-nil when a character key was typed at the live prompt.
Single-character bindings in `agent-shell-mode-map' (`n', `+', ...)
consult this to insert the character while a prompt is being
composed, acting as commands anywhere else in the shell.

Where point is decides it, not whether the shell is busy: with
`agent-shell-persistent-prompt-enabled' a prompt is composed for the
whole turn, so type-ahead starting with a bound character has to reach
the buffer.
Without it there is no live prompt to compose into mid-turn, and this
answers nil regardless."
  (and (agent-shell--point-in-live-input-p)
       (integerp last-command-event)
       (> (length (this-command-keys-vector)) 0)
       ;; Ensure invoked using a key binding.
       (eq (key-binding (this-command-keys-vector)) this-command)))

(defun agent-shell--editing-list-at-prompt-p ()
  "Return non-nil when a list at the live prompt should be edited.

That is, when point is in the live input and the key pressed isn't a
printable character, so a bound character still reaches the buffer.

For example, TAB or S-TAB at the prompt answers t, but `n' or `p'
answers nil, as those are typed (see `agent-shell--typing-at-prompt-p')."
  (and (agent-shell--point-in-live-input-p)
       (not (and (characterp last-command-event)
                 (aref printable-chars last-command-event)))))

(defun agent-shell-image-scale-increase ()
  "Widen the image at point, or every image in the buffer, by one step.

If point is at the last prompt, behave as regular editing (typing
the originating key) so the user can type `+' as plain input.

See `agent-shell-markdown-image-scale-increase' for the sizing."
  (declare (modes agent-shell-mode))
  (interactive)
  (unless (derived-mode-p 'agent-shell-mode)
    (error "Not in a shell"))
  (if (agent-shell--typing-at-prompt-p)
      (self-insert-command 1)
    (agent-shell-markdown-image-scale-increase)))

(defun agent-shell-image-scale-decrease ()
  "Narrow the image at point, or every image in the buffer, by one step.

If point is at the last prompt, behave as regular editing (typing
the originating key) so the user can type `-' as plain input.

See `agent-shell-markdown-image-scale-decrease' for the sizing."
  (declare (modes agent-shell-mode))
  (interactive)
  (unless (derived-mode-p 'agent-shell-mode)
    (error "Not in a shell"))
  (if (agent-shell--typing-at-prompt-p)
      (self-insert-command 1)
    (agent-shell-markdown-image-scale-decrease)))

(defun agent-shell-image-scale-reset ()
  "Reset the image at point, or every image in the buffer, to its rendered size.

If point is at the last prompt, behave as regular editing (typing
the originating key) so the user can type `0' as plain input.

See `agent-shell-markdown-image-scale-reset', which errors when
there's nothing to reset."
  (declare (modes agent-shell-mode))
  (interactive)
  (unless (derived-mode-p 'agent-shell-mode)
    (error "Not in a shell"))
  (if (agent-shell--typing-at-prompt-p)
      (self-insert-command 1)
    (agent-shell-markdown-image-scale-reset)))

(defun agent-shell-trim (text)
  "Strip surrounding whitespace from TEXT, preserving renderer padding.

Like `string-trim', but whitespace chars carrying the
`agent-shell-non-trimmable' text property are treated as
intentional padding (e.g. the top/bottom vpad `\\n's the
source-block renderer inserts inside a fragment body) and left
alone.  A blind `string-trim' would consume those chars on the
first / last block of a response and visibly clip the panel.

For example:

  (agent-shell-trim \"\\n\\n  hello  \\n\\n\")
  => \"hello\"

  (agent-shell-trim
   (concat \"\\n\\nhello\\n\"
           (propertize \"\\n\" \\='agent-shell-non-trimmable t)
           \"\\n\\n\"))
  => \"hello\\n\\n\"  ;; tagged trailing `\\n' preserved"
  (and-let* ((text text)
             (start 0)
             (end (length text)))
    (while (and (< start end)
                (memq (seq-elt text start) '(?\s ?\t ?\n ?\r))
                (not (get-text-property
                      start 'agent-shell-non-trimmable text)))
      (setq start (1+ start)))
    (while (and (< start end)
                (memq (seq-elt text (1- end)) '(?\s ?\t ?\n ?\r))
                (not (get-text-property
                      (1- end) 'agent-shell-non-trimmable text)))
      (setq end (1- end)))
    (substring text start end)))

(defvar-local agent-shell--realign-timer nil
  "Pending idle timer that re-aligns this buffer's rendered markdown.")

(defun agent-shell--realign-rendered (buffer)
  "Re-align BUFFER's window-relative markdown: tables and images.
Deferred worker for `agent-shell--realign-on-change'.  Reschedules
itself when run mid-redisplay (see `agent-shell--text-change-unsafe-p')."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (if (agent-shell--text-change-unsafe-p)
          (setq agent-shell--realign-timer
                (run-with-idle-timer 0.15 nil #'agent-shell--realign-rendered
                                     buffer))
        (setq agent-shell--realign-timer nil)
        (agent-shell-markdown-rerender-tables)
        (agent-shell-markdown-rerender-images)))))

(defun agent-shell--realign-on-change (window)
  "Re-align the window-relative markdown of the buffer shown in WINDOW.

Installed buffer-locally on `window-size-change-functions' and
`window-buffer-change-functions', so it runs only for shell windows.
Acts on WINDOW's buffer rather than the current one: before Emacs 31
these hooks run with whatever buffer redisplay had current (usually
the selected window's).  Since Emacs 31 the buffer-change hook also
runs for a buffer removed from WINDOW, in which case WINDOW's buffer
is some other buffer; skip it unless it re-aligns too.

Table column widths and percentage image sizes are measured against
the display, so a resize or first display can change them; schedule a
re-render on any such change.  What actually needs re-doing is decided
per-item by `agent-shell-markdown-rerender-tables' and
`agent-shell-markdown-rerender-images' (via their stored widths),
so this can fire freely: it also catches content rendered while the
buffer was off-screen and then brought back into a same-width window.
Deferred to an idle timer, which also debounces a drag-resize into a
single re-render, because modifying a buffer from within these
redisplay hooks is unsafe."
  (when-let* (((window-live-p window))
              (buffer (window-buffer window))
              ((memq #'agent-shell--realign-on-change
                     (buffer-local-value 'window-size-change-functions
                                         buffer))))
    (with-current-buffer buffer
      (when (timerp agent-shell--realign-timer)
        (cancel-timer agent-shell--realign-timer))
      (setq agent-shell--realign-timer
            (run-with-idle-timer 0.15 nil #'agent-shell--realign-rendered
                                 buffer)))))

(defun agent-shell--enable-realign ()
  "Keep the current buffer's rendered markdown aligned to its window.

Installs buffer-local window-change handlers (see
`agent-shell--realign-on-change').  Being buffer-local they run only
for this buffer's windows and are removed automatically when the
buffer is killed.  Added to `agent-shell-mode-hook' and
`agent-shell-viewport-view-mode-hook' so both the shell and its
viewport realign; a same-size window switch also fires the
buffer-change hook, so first display is covered too.

A font change keeps window sizes, so `text-scale-mode-hook' (buffer
local), `after-setting-font-hook' (global, run by `set-frame-font'),
`enable-theme-functions' and `disable-theme-functions' (global, as a
theme can set the default font) realign too, through
`agent-shell--realign-on-font-change'."
  (add-hook 'window-size-change-functions
            #'agent-shell--realign-on-change nil t)
  (add-hook 'window-buffer-change-functions
            #'agent-shell--realign-on-change nil t)
  (add-hook 'text-scale-mode-hook
            #'agent-shell--realign-on-font-change nil t)
  (dolist (hook '(after-setting-font-hook
                  enable-theme-functions
                  disable-theme-functions))
    (add-hook hook #'agent-shell--realign-on-font-change)))

(defun agent-shell--realign-on-font-change (&rest _)
  "Re-align the rendered markdown of every shell window, after a font change.

Ignores its arguments, so it can run from hooks passing the theme,
such as `enable-theme-functions'.

Schedules `agent-shell--realign-on-change' for each window, which skips
the ones not showing a shell or viewport.  Tables laid out in another
font are laid out again, see `agent-shell-markdown-rerender-tables'.

For example, \\[set-frame-font] from JetBrains Mono to Menlo lays out
the visible shell tables again in Menlo."
  (walk-windows #'agent-shell--realign-on-change nil t))

(add-hook 'agent-shell-mode-hook #'agent-shell--enable-realign)
(add-hook 'agent-shell-viewport-view-mode-hook
          #'agent-shell--enable-realign)

(provide 'agent-shell)

;;; agent-shell.el ends here
