;;; agent-shell-experimental.el --- Experimental ACP features -*- lexical-binding: t; -*-

;; Copyright (C) 2024 Alvaro Ramirez

;; Author: Alvaro Ramirez https://xenodium.com
;; URL: https://github.com/xenodium/agent-shell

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
;; Report issues at https://github.com/xenodium/agent-shell/issues
;;
;; Experimental ACP features for agent-shell.
;;
;; session/push: Server-initiated prompt push.  The server sends
;; a request to the client, followed by session/update notifications,
;; concluded by an session_push_end notification.  The client
;; then responds to the original request.
;;
;; _session/steering: Steer a prompt into the turn already running,
;; instead of queueing it until the turn ends.  The client sends the
;; request; the agent answers whether the prompt joined the running
;; turn, or why it could not.  The steered prompt's own output arrives
;; as ordinary session/update notifications on the turn already in
;; flight, so nothing else changes.

;;; Code:

(require 'map)
(require 'agent-shell-prompt)
(eval-when-compile
  (require 'cl-lib))

(declare-function acp-send-response "acp")
(declare-function acp-make-error "acp")
(declare-function agent-shell--active-requests-p "agent-shell")
(declare-function agent-shell--activity-group-note-entry-type "agent-shell")
(declare-function agent-shell--cancel-idle-timer "agent-shell")
(declare-function agent-shell--emit-event "agent-shell")
(declare-function agent-shell--ensure-state-key "agent-shell")
(declare-function agent-shell--expand-truncated-regions "agent-shell")
(declare-function agent-shell--prompt-content-blocks "agent-shell")
(declare-function agent-shell--prompt-queue-process-next "agent-shell-prompt-queue")
(declare-function agent-shell--insert-to-shell-buffer "agent-shell")
(declare-function agent-shell--append-transcript "agent-shell")
(declare-function agent-shell--indent-markdown-headers "agent-shell")
(declare-function agent-shell--reset-undo-history "agent-shell")
(declare-function agent-shell--separate-transcript-after-agent-message "agent-shell")
(declare-function agent-shell--make-boxed-message "agent-shell")
(declare-function agent-shell--send-request "agent-shell")
(declare-function agent-shell--state "agent-shell")
(declare-function agent-shell--update-fragment "agent-shell")
(declare-function agent-shell--update-text "agent-shell")
(declare-function agent-shell-interrupt "agent-shell")
(declare-function comint-add-to-input-history "comint")
(declare-function shell-maker-busy "shell-maker")
(declare-function agent-shell-heartbeat-start "agent-shell-heartbeat")
(declare-function agent-shell-heartbeat-stop "agent-shell-heartbeat")
(declare-function shell-maker-insert-end-of-prompt-marker "shell-maker")

(defvar agent-shell-show-busy-indicator)
(defvar agent-shell--transcript-file)
(defvar shell-maker--busy)

(cl-defun agent-shell-experimental--on-session-push-request (&key state acp-request)
  "Handle an incoming session/push ACP-REQUEST with STATE.

The server pushes a prompt to the client, followed by session/update
notifications.  The client sends the response after receiving an
session_push_end notification.

If the client is busy (an active session/prompt or session/push is
in progress), the request is immediately rejected with an error."
  (if (seq-find (lambda (r)
                  (member (map-elt r :method)
                          '("session/prompt" "session/push")))
                (map-elt state :active-requests))
      ;; Busy. Reject push request.
      (acp-send-response
       :client (map-elt state :client)
       :response (agent-shell-experimental--make-session-push-response
                  :request-id (map-elt acp-request 'id)
                  :error (acp-make-error :code -32000
                                         :message "Busy")))
    (let ((request (agent-shell-experimental--normalize-request acp-request)))
      ;; Track as active so notifications are not treated as stale.
      (agent-shell--ensure-state-key state :active-requests)
      (map-put! state :active-requests
                (cons request (map-elt state :active-requests))))
    ;; Remove trailing empty shell prompt before push notifications render.
    (agent-shell-experimental--remove-trailing-prompt)
    ;; Give the pushed agent content its own end-of-prompt boundary so it
    ;; renders as an agent turn.  Without it the content attaches to the
    ;; previous turn with no agent marker, and chat mode (which anchors the
    ;; agent label on the marker) mislabels it as a user `Me' turn.
    (when-let* ((buffer (map-elt state :buffer)))
      (with-current-buffer buffer
        ;; A persistent prompt survives the removal above, and the marker
        ;; appends at `point-max', which is below it.  Narrow so the
        ;; boundary lands where the pushed content will render.
        (agent-shell--with-buffer-narrowed-to (agent-shell--live-prompt-start)
          (shell-maker-insert-end-of-prompt-marker))))
    ;; Mark busy so requests are queued rather than sent mid-push.
    ;; Cleared on session_push_end via `agent-shell--finish-output'.
    (setq shell-maker--busy t)
    (when agent-shell-show-busy-indicator
      (agent-shell-heartbeat-start
       :heartbeat (map-elt state :heartbeat)))
    (map-put! state :last-activity-time (current-time))
    (map-put! state :last-entry-type "session/push")))

(defun agent-shell-experimental--remove-trailing-prompt ()
  "Remove the trailing empty shell prompt if it is at end of buffer.

No-op under `agent-shell-persistent-prompt-enabled', where the shell is meant
to keep a prompt at the buffer end at all times: the push renders above
it, and deleting it here would take any unsubmitted input with it and
leave the shell with nowhere to type."
  (when-let* (((not agent-shell-persistent-prompt-enabled))
              (comint-last-prompt)
              (prompt-start (car comint-last-prompt))
              (prompt-end (cdr comint-last-prompt))
              ((= (marker-position prompt-end) (point-max))))
    (let ((inhibit-read-only t))
      (delete-region (marker-position prompt-start) (point-max)))))

(cl-defun agent-shell-experimental--on-session-push-end (&key state on-finished)
  "Handle session_push_end notification with STATE.

Finds the active push prompt request, sends the response, and
removes it from active requests.  Calls ON-FINISHED when done
to allow the caller to finalize (e.g. display a new shell prompt)."
  (when-let* ((push-request (seq-find (lambda (r)
                                        (equal (map-elt r :method) "session/push"))
                                      (map-elt state :active-requests))))
    (acp-send-response
     :client (map-elt state :client)
     :response (agent-shell-experimental--make-session-push-response
                :request-id (map-elt push-request :id)))
    (map-put! state :active-requests
              (seq-remove (lambda (r)
                            (equal (map-elt r :method) "session/push"))
                          (map-elt state :active-requests)))
    (agent-shell-heartbeat-stop
     :heartbeat (map-elt state :heartbeat))
    (map-put! state :last-entry-type "session_push_end")
    (when on-finished
      (funcall on-finished))))

(cl-defun agent-shell-experimental--make-session-push-response (&key request-id error)
  "Instantiate a \"session/push\" response.

REQUEST-ID is the ID of the incoming server request this responds to.
ERROR is an optional error object if the push prompt was rejected."
  (unless request-id
    (error ":request-id is required"))
  (if error
      `((:request-id . ,request-id)
        (:error . ,error))
    `((:request-id . ,request-id)
      (:result . nil))))

(defun agent-shell-experimental--methods ()
  "Return the list of experimental methods that replay session notifications."
  '("session/push"))

(cl-defun agent-shell-experimental--make-session-steering-request (&key session-id prompt)
  "Instantiate a \"_session/steering\" request for SESSION-ID carrying PROMPT.

Not part of the ACP spec -- the leading underscore marks it as an
extension -- but implemented under this name by the Claude and Codex
adapters, which advertise it as `_meta.steering.supported' in their
`initialize' response.  The ACP proposal that would standardise this is
`session/inject' (RFD 1261), still unmerged and targeting v2.

PROMPT is a vector of content blocks, the same shape `session/prompt'
takes.

The `idleBehavior' opt-in asks the agent to do nothing and say so when
no turn is running, rather than starting a detached turn out of our
sight.  Only the Claude adapter honours it; Codex's parameter parser
passes unknown keys through and ignores them, so a steer that races the
end of a turn can still come back `startedNewTurn' there.

For example:

  (agent-shell-experimental--make-session-steering-request
   :session-id \"sess-1\"
   :prompt [((type . \"text\") (text . \"just the filenames\"))])

  => ((:method . \"_session/steering\")
      (:params . ((sessionId . \"sess-1\")
                  (prompt . [((type . \"text\")
                              (text . \"just the filenames\"))])
                  (_meta . ((steering
                             . ((idleBehavior . \"promptRequired\"))))))))"
  (unless session-id
    (error ":session-id is required"))
  (unless prompt
    (error ":prompt is required"))
  `((:method . "_session/steering")
    (:params . ((sessionId . ,session-id)
                (prompt . ,(vconcat prompt))
                (_meta . ((steering . ((idleBehavior . "promptRequired")))))))))

(cl-defun agent-shell-experimental--send-steering (&key state prompt
                                                        on-delivered on-declined)
  "Steer PROMPT into the turn STATE's session is currently running.

Must be called from the shell buffer: PROMPT is converted with
`agent-shell--prompt-content-blocks', which reads the buffer's prompt
capabilities.

ON-DELIVERED (lambda (outcome)) is called once the agent took PROMPT, so
a caller holding its own copy (a pending prompt claimed out of the queue)
can drop it.  ON-DECLINED (lambda (reason outcome)) replaces the report
and interrupt below, for a caller that has somewhere else to put a prompt
the agent would not take.  Both are optional; with neither, this behaves
as `agent-shell-prompt-steer' needs it to.

Acts on the `outcome' the agent answers with:

  \"injected\"        - the prompt joined the turn that was running, so
                      render it as the user prompt it is.  Claude and
                      Codex.
  \"startedNewTurn\"  - no turn was running and the agent started one of
                      its own, which we did not ask for and cannot track.
                      Claude and Codex.
  \"promptRequired\"  - no turn was running and the agent left the prompt
                      with us to submit normally.  Claude only, and only
                      because the request opts into it; Codex ignores the
                      opt-in, though codex-acp#363 would bring it in line.
  \"failed\"          - the agent could not apply the steer.  Codex only.

Agents differ on which they answer with, so an unrecognised outcome, and
a request that fails outright, are treated as a steer that did not land:
reported in the shell, and the running turn interrupted.  A caller that
passes ON-DECLINED takes that decision over.

PROMPT goes into the input history first, as a submitted prompt does,
so it can be recalled with \\[comint-previous-input] whatever the agent
answers.

Automatic queue delivery is paused for the duration of the request and
settled by the outcome, because the turn can end before the answer
arrives: released when the prompt joined the turn, held when the agent
started a turn of its own, cleared when the steer did not land.  Without
it a queued prompt drains into a turn nothing here can see.  A hold an
earlier detached turn left is restored rather than cleared, since that
turn may still be running.  With several steers in flight, the pause
settles when the last of them answers, held if any started a turn."
  (comint-add-to-input-history (substring-no-properties prompt))
  (let* ((content-blocks (agent-shell--prompt-content-blocks
                          (agent-shell--expand-truncated-regions prompt)))
         (settle
          ;; HOLD is `detached-turn' when this steer started a turn of its
          ;; own, `released' when no turn is left running, and nil when it
          ;; leaves the hold as it was.  The pause stays `steering' until
          ;; the last steer in flight answers, since any of them can still
          ;; start a turn.
          (lambda (hold)
            (let ((in-flight (max 0 (1- (map-elt state :steers-in-flight)))))
              (map-put! state :steers-in-flight in-flight)
              (pcase hold
                ('detached-turn (map-put! state :steer-settles-to 'detached-turn))
                ('released (map-put! state :steer-settles-to nil)))
              (map-put! state :prompt-queue-paused
                        (if (> in-flight 0)
                            'steering
                          (map-elt state :steer-settles-to))))))
         (drain-if-idle
          ;; The tracked turn may have ended while the steer was in flight,
          ;; where its queue hook saw the pause and did nothing.
          (lambda ()
            (when (and (not (shell-maker-busy))
                       (map-elt state :pending-prompts))
              (agent-shell--prompt-queue-process-next))))
         (report-declined
          (lambda (reason outcome)
            (if on-declined
                (progn
                  (funcall on-declined reason outcome)
                  ;; Nothing interrupts here, so nothing else will drain what
                  ;; the caller just put back.  The interrupting path below
                  ;; leaves that to the cancelled turn's "Continue?" instead.
                  (funcall drain-if-idle))
              (agent-shell--update-fragment
               :state (agent-shell--state)
               :block-id (format "%s-steer-declined"
                                 (map-elt (agent-shell--state) :request-count))
               :body (agent-shell--make-boxed-message
                      :text (if reason
                                (format "Note: Steered prompt declined (%s)." reason)
                              "Note: Steered prompt declined."))
               :create-new t
               :above-last-prompt (not (agent-shell--active-requests-p
                                        (agent-shell--state))))
              (map-put! (agent-shell--state) :last-entry-type "steering_declined")
              ;; Interrupted so the agent does not carry on for a long while
              ;; in a direction the user believes they already corrected.  A
              ;; declined steer does not say whether continuing is harmless,
              ;; and the cost of guessing wrong is far higher one way than
              ;; interrupting current work.
              (agent-shell-interrupt t)))))
    ;; Ensured on the STATE we were handed, not via
    ;; `agent-shell--prompt-queue-migrate', which works on the buffer-local
    ;; variable and need not be this same object.
    (agent-shell--ensure-state-key state :prompt-queue-paused)
    (agent-shell--ensure-state-key state :steers-in-flight)
    (agent-shell--ensure-state-key state :steer-settles-to)
    (let ((in-flight (or (map-elt state :steers-in-flight) 0)))
      (when (zerop in-flight)
        ;; A detached turn's hold outlives the steer: the shell still looks
        ;; idle while that turn runs, so draining stays unsafe.
        (map-put! state :steer-settles-to
                  (and (eq (map-elt state :prompt-queue-paused) 'detached-turn)
                       'detached-turn)))
      (map-put! state :steers-in-flight (1+ in-flight)))
    (map-put! state :prompt-queue-paused 'steering)
    (condition-case err
        (agent-shell--send-request
         :state state
         :client (map-elt state :client)
         :request (agent-shell-experimental--make-session-steering-request
                   :session-id (map-nested-elt state '(:session :id))
                   :prompt content-blocks)
         :buffer (current-buffer)
         :on-failure (lambda (acp-error _raw-message)
                       (funcall settle nil)
                       ;; Unlike an agent answering with an outcome, a request
                       ;; that failed outright says nothing about why, so carry
                       ;; its error text.
                       (funcall report-declined (map-elt acp-error 'message) 'failed))
         :on-success
         (lambda (acp-response)
           (pcase (map-elt acp-response 'outcome)
             ;; Claude and Codex both answer with this one.
             ("injected"
              (agent-shell-experimental--render-steered-prompt
               :state (agent-shell--state) :prompt prompt)
              (funcall settle nil)
              (when on-delivered
                (funcall on-delivered 'injected))
              ;; An `injected' outcome confirms the tracked turn consumed the
              ;; prompt, so the queue is free to move again.
              (funcall drain-if-idle))
             ;; Claude only, and only because the request opts into it with
             ;; _meta.steering.idleBehavior set to "promptRequired".  A shell
             ;; that has not yet processed its own `session/prompt' response is
             ;; still busy, where submitting errors ("Busy, try later") without
             ;; inserting, so that case falls through to declined.
             ((and "promptRequired" (guard (not (shell-maker-busy))))
              (funcall settle 'released)
              (agent-shell--insert-to-shell-buffer :text prompt :submit t :no-focus t)
              (when on-delivered
                (funcall on-delivered 'prompt-required)))
             ;; Claude and Codex both answer with this one.  No `session/prompt'
             ;; owns this turn, so nothing signals when it ends: its output
             ;; arrives out of turn and the shell does not show as busy.  See
             ;; claude-agent-acp#903.
             ;;
             ;; TODO: Track the turn once an end signal exists.  claude-agent-acp
             ;; proposes `_session/turn_ended' for exactly this in #997, which
             ;; would let us close the turn out rather than just warn about it.
             ("startedNewTurn"
              (agent-shell--update-fragment
               :state (agent-shell--state)
               :block-id (format "%s-steer-detached-turn"
                                 (map-elt (agent-shell--state) :request-count))
               :body (agent-shell--make-boxed-message
                      :text "Note: Steered prompt still in progress.")
               :create-new t
               :above-last-prompt (not (agent-shell--active-requests-p
                                        (agent-shell--state))))
              (map-put! (agent-shell--state) :last-entry-type "steering_detached_turn")
              ;; The turn ending is what started this timer, and it would now
              ;; announce the agent idle while the turn it just began runs.
              ;; Nothing re-arms it for this turn, since that happens on the
              ;; `session/prompt' response there will never be.  A permission
              ;; request during the turn still arms it on its own.
              (agent-shell--cancel-idle-timer)
              ;; Held rather than released: the shell does not show as busy
              ;; while this turn runs, so an automatic send would fire a queued
              ;; prompt straight into a working agent.  The user resumes with
              ;; `agent-shell-prompt-queue-resume' once the output settles.
              (funcall settle 'detached-turn)
              ;; Consumed, whether we asked for it or not, so a caller holding
              ;; its own copy must not send it a second time.
              (when on-delivered
                (funcall on-delivered 'started-new-turn)))
             ;; Codex's "failed", a "promptRequired" this shell is too busy to
             ;; act on, and anything an agent we do not know about answers with.
             (_
              (funcall settle nil)
              (funcall report-declined (map-elt acp-response 'outcome) 'declined)))))
      (error
       ;; The request never went out, so nothing will settle the pause.
       (funcall settle nil)
       (if on-declined
           ;; The prompt never reached the agent, and a caller that has
           ;; somewhere else to put it promised not to drop it.  Letting the
           ;; error escape would take the prompt with it.
           (progn
             (funcall on-declined (error-message-string err) 'failed)
             (funcall drain-if-idle))
         ;; Nowhere to put it, so the caller has to see why the send failed.
         (signal (car err) (cdr err)))))))

(cl-defun agent-shell-experimental--render-steered-prompt (&key state prompt)
  "Render PROMPT into STATE's shell as the user prompt it is.

A steered prompt is never echoed back: neither the Claude nor the Codex
adapter forwards it as a `user_message_chunk' while the turn runs, so
the client renders it or it does not appear at all.

Uses the field/face shape comint gives a live prompt, so
`comint-next-prompt', `agent-shell-next-item', copying and screen-reader
prompt navigation treat it as a user prompt rather than as a new kind of
entry.  `shell-maker-insert-end-of-prompt-marker' then closes it, which
is what bounds the prompt for anything measuring it by searching forward
for the marker; without it such a search runs to the next submission and
takes the rest of the turn's output as this prompt's body.

The `[steer]' prefix carries the one thing this shape would otherwise
lose: that the prompt was injected into a running turn rather than
typed before one.  It carries `agent-shell-steer-prefix', so chat mode
can hide it and say so in the prompt's label instead.

The turn can end while the steer is in flight, leaving a live input
prompt at the buffer end by the time the agent answers.  Rendering above
it then keeps this out of comint's input area, where submitting would
send it as input."
  (map-put! state :chunked-group-count (1+ (map-elt state :chunked-group-count)))
  ;; A steer lands mid-stream, so the agent message it interrupts may have
  ;; ended without a trailing newline and the heading below would glue onto
  ;; its last line.
  (agent-shell--separate-transcript-after-agent-message
   :last-entry-type (map-elt state :last-entry-type)
   :file-path agent-shell--transcript-file)
  (agent-shell--append-transcript
   :text (format "## User (steered) (%s)\n\n%s\n\n"
                 (format-time-string "%F %T")
                 (agent-shell--indent-markdown-headers prompt))
   :file-path agent-shell--transcript-file)
  (with-current-buffer (map-elt state :buffer)
    ;; Both inserts land above a live input prompt.
    ;; `shell-maker-insert-end-of-prompt-marker' documents that narrowing as
    ;; the way to synthesize history above a live prompt.
    (let ((late-prompt-start (and (or agent-shell-persistent-prompt-enabled
                                      (not (shell-maker-busy)))
                                  (agent-shell--live-prompt-start))))
      (agent-shell--with-buffer-narrowed-to late-prompt-start
            (agent-shell--update-text
             :state state
             :block-id (format "%s-steered-user_message_chunk"
                               (map-elt state :chunked-group-count))
             :text (concat (propertize (map-nested-elt state '(:agent-config :shell-prompt))
                                       ;; Both faces, as a restored prompt
                                       ;; carries them: extraction finds
                                       ;; prompts with
                                       ;; `shell-maker--re-search-forward-prompt',
                                       ;; which wants the literal
                                       ;; `comint-highlight-prompt' (`memq',
                                       ;; so inheriting it through
                                       ;; `agent-shell-prompt' does not
                                       ;; count).  Without it the steer is
                                       ;; not a prompt to
                                       ;; `shell-maker--extract-history', and
                                       ;; it lands inside the previous
                                       ;; interaction's response along with
                                       ;; its own marker text.
                                       'font-lock-face '(agent-shell-prompt comint-highlight-prompt)
                                       'field 'output
                                       ;; What tells this prompt from a
                                       ;; submitted one when the viewport
                                       ;; pages by turn (see
                                       ;; `agent-shell--turns').
                                       'agent-shell-steered-prompt t)
                           (propertize "[steer] "
                                       'font-lock-face 'agent-shell-input
                                       'agent-shell-steer-prefix t)
                           (propertize prompt
                                       'font-lock-face 'agent-shell-input))
             :create-new t)
            (shell-maker-insert-end-of-prompt-marker)
            ;; Under the narrowing `point-max' is the live prompt's start,
            ;; so this keeps that prompt on its own line.
            (when late-prompt-start
              (let ((inhibit-read-only t))
                (goto-char (point-max))
                (insert "\n"))))
      (when late-prompt-start
        ;; Rendering above the prompt pushed any unsubmitted input down, so
        ;; undo entries recorded for it point at the shifted text.
        (agent-shell--reset-undo-history)))
    ;; An accepted steer is a user submission. Announce it.
    (agent-shell--emit-event
     :event 'input-submitted
     :data (list (cons :prompt (substring-no-properties prompt)))))
  ;; No viewport work here: the render above went through
  ;; `agent-shell--update-text', which mirrored the steer's line into a
  ;; viewport following the turn, and the viewport pages by turn (see
  ;; `agent-shell--turns'), so the steer and the rest of the turn read on
  ;; under the prompt that started it -- live, and again when a buffer
  ;; switch or paging re-reads the shell.
  ;;
  ;; Deliberately not "user_message_chunk": that value asks the replay path
  ;; to insert the end-of-prompt marker on the next notification, and one
  ;; has already gone in above.  Through `--note-entry-type', not a bare
  ;; `map-put!': a tool call before the steer left a per-session record
  ;; behind, and `agent-shell--activity-group-session-entry-type' prefers
  ;; that over the shared field once one exists, so only updating the
  ;; shared field here would leave the interrupted run looking open.
  (agent-shell--activity-group-note-entry-type state "steered_user_message"))

(defun agent-shell-experimental--normalize-request (request)
  "Normalize REQUEST from JSON symbol keys to keyword keys.

Incoming JSON-parsed requests use symbol keys (e.g. \\='method),
while internal request objects use keyword keys (e.g. :method).
This function converts the known keys that `acp--request-sender'
manually translates on the way out.

Example:

  \\='((method . \"session/push\")
    (id . 3)
    (params . ((prompt . [...]))))

becomes:

  \\='((:method . \"session/push\")
    (:id . 3)
    (:params . ((prompt . [...]))))"
  (seq-map (lambda (pair)
             (let ((key (car pair)))
               (cons (pcase key
                       ('method :method)
                       ('params :params)
                       ('id :id)
                       ('jsonrpc :jsonrpc)
                       (_ key))
                     (cdr pair))))
           request))

(provide 'agent-shell-experimental)

;;; agent-shell-experimental.el ends here
