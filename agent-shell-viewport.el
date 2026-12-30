;;; agent-shell-viewport.el --- Agent shell viewport interaction  -*- lexical-binding: t -*-

;; Copyright (C) 2025 Alvaro Ramirez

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

;; Viewport provides an alternative interaction mode for agent-shell.
;; It enables crafting queries, navigating conversation history,
;; and viewing responses in a dedicated buffer.
;;
;; Support the work https://github.com/sponsors/xenodium

;;; Code:

(require 'cursor-sensor)
(require 'seq)
(require 'subr-x)
(require 'window)
(require 'flymake)
(require 'agent-shell-block-motion)
(require 'agent-shell-dnd)
(require 'agent-shell-list-edit)
(require 'agent-shell-markdown-reveal)
(require 'agent-shell-markdown)
(require 'agent-shell-path)
(require 'agent-shell-prompt)
(require 'agent-shell-faces)
(require 'agent-shell-scroll)
(require 'shell-maker)
(require 'transient)

(eval-when-compile
  (require 'cl-lib))

(declare-function agent-shell--block-quote "agent-shell")
(declare-function agent-shell-subagents "agent-shell-subagents")
(declare-function agent-shell--current-shell "agent-shell")
(declare-function agent-shell--display-buffer "agent-shell")
(declare-function agent-shell--get-region "agent-shell")
(declare-function agent-shell--insert-to-shell-buffer "agent-shell")
(declare-function agent-shell--echo "agent-shell")
(declare-function agent-shell--turn-at-index "agent-shell")
(declare-function agent-shell--turn-position "agent-shell")
(declare-function agent-shell--prompt-queue-replace "agent-shell-prompt-queue")
(declare-function agent-shell--edit-prompt-submit "agent-shell-rewind")
(declare-function agent-shell--prompt-queue-paused-p "agent-shell-prompt-queue")
(declare-function agent-shell--prompt-queue-steer-at "agent-shell-prompt-queue")
(declare-function agent-shell--prompt-send "agent-shell-prompt-queue")
(declare-function agent-shell--prompt-steer "agent-shell-prompt-queue")
(declare-function agent-shell--prompt-steerable-p "agent-shell-prompt-queue")
(declare-function agent-shell--busy-submit-steers-p "agent-shell-prompt-queue")
(declare-function agent-shell--make-header-model "agent-shell")
(declare-function agent-shell--render-header-model "agent-shell")
(declare-function agent-shell--busy-indicator-frame "agent-shell")
(defvar agent-shell--header-last-model)
(declare-function agent-shell--context "agent-shell")
(declare-function agent-shell--shell-buffer "agent-shell")
(declare-function agent-shell--state "agent-shell")
(declare-function agent-shell--user-error-if-failed "agent-shell")
(declare-function agent-shell--prompt-queue-echo "agent-shell-prompt-queue")
(declare-function agent-shell--filter-buffer-substring "agent-shell")
(declare-function agent-shell-buffers "agent-shell")
(declare-function agent-shell-goto-last-interaction "agent-shell")
(declare-function agent-shell-interaction-at-point "agent-shell")
(declare-function agent-shell-copy-session-id "agent-shell")
(declare-function agent-shell-cycle-session-mode "agent-shell")
(declare-function agent-shell-elicitation-next-field "agent-shell-elicitation")
(declare-function agent-shell-elicitation-previous-field "agent-shell-elicitation")
(declare-function agent-shell-interrupt "agent-shell")
(declare-function agent-shell-interrupt-confirmed-p "agent-shell")
(declare-function agent-shell-open-transcript "agent-shell")
(declare-function agent-shell-prompt-queue "agent-shell-prompt-queue")
(declare-function agent-shell--busy-submit "agent-shell-prompt-queue")
(defvar agent-shell-busy-submit-default-function)
(defvar agent-shell-busy-submit-override-function)
(declare-function agent-shell-prompt-queue-edit "agent-shell-prompt-queue")
(declare-function agent-shell-prompt-queue-remove "agent-shell-prompt-queue")
(declare-function agent-shell-prompt-queue-resume "agent-shell-prompt-queue")
(declare-function agent-shell-view-acp-logs "agent-shell")
(declare-function agent-shell-view-traffic "agent-shell")
(declare-function agent-shell-save-traffic "agent-shell")
(declare-function agent-shell-next-permission-button "agent-shell")
(declare-function agent-shell-other-buffer "agent-shell")
(declare-function agent-shell-previous-permission-button "agent-shell")
(declare-function agent-shell-set-session-mode "agent-shell")
(declare-function agent-shell-set-session-model "agent-shell")
(declare-function agent-shell-set-session-thought-level "agent-shell")
(declare-function agent-shell-set-session-config-option "agent-shell")
(declare-function agent-shell-ui-backward-block "agent-shell")
(declare-function agent-shell-ui-forward-block "agent-shell")
(declare-function agent-shell-ui-mode "agent-shell")
(declare-function agent-shell--render-markdown "agent-shell")
(declare-function agent-shell--render-markdown-body "agent-shell")
(declare-function agent-shell-completion--setup "agent-shell-completion")
(declare-function agent-shell-yank-dwim "agent-shell")
(declare-function agent-shell-copy-dwim "agent-shell")
(defvar agent-shell--prompt-suggestion-overlay)
(declare-function agent-shell--prompt-suggestion-text "agent-shell-prompt-suggestion")
(declare-function agent-shell--prompt-suggestion-choices "agent-shell-prompt-suggestion")
(declare-function agent-shell--prompt-suggestion-offer "agent-shell-prompt-suggestion")
(declare-function agent-shell--prompt-suggestion-refresh "agent-shell-prompt-suggestion")
(declare-function agent-shell--prompt-suggestion-remove "agent-shell-prompt-suggestion")
(declare-function agent-shell--prompt-suggestion-after-change "agent-shell-prompt-suggestion")

(defvar-local agent-shell-viewport--clean-up t)

(defvar agent-shell-header-style)
(defvar agent-shell-prefer-viewport-interaction)
(defvar agent-shell-viewport-dismiss-on-send)
(defvar agent-shell-viewport-reply-style)
(defvar agent-shell-preferred-agent-config)
(defvar agent-shell-session-strategy)
(defvar agent-shell--state)

(defvar-local agent-shell-viewport--compose-snapshot nil
  "Alist with :content and :location from compose buffer before viewing history.")
;; The viewport buffer transitions between major modes which clears
;; buffer-local vars. Make snapshot permanent-local.
(put 'agent-shell-viewport--compose-snapshot 'permanent-local t)

(defvar-local agent-shell-viewport--page-cursor nil
  "Alist with :index and :point of the last history page read from compose.

Recorded on every transition from a history page to the compose page (see
`agent-shell-viewport--enter-compose-page'), and consulted by
`agent-shell-viewport-previous-page' so leaving the compose page returns to
the same page and reading position.  :index is a 1-based position counted
from the oldest page, so it keeps naming the same exchange even after new
turns extend history -- unlike the full :current/:total position alist,
which changes out from under a stale comparison.")
;; Survives mode switches (edit <-> view) which clear buffer-local vars.
(put 'agent-shell-viewport--page-cursor 'permanent-local t)

(defvar-local agent-shell-viewport--page-points nil
  "Alist mapping a history page index to the point last read on it.

Recorded whenever a page is left, and consulted by the paging commands so
returning to a page lands where reading stopped instead of on its prompt.
Indexes count from the oldest page, as in
`agent-shell-viewport--page-cursor'.")
(put 'agent-shell-viewport--page-points 'permanent-local t)

(defvar-local agent-shell-viewport--ring-index nil
  "Current index into `comint-input-ring' for history navigation.")
;; Survives mode switches (edit <-> view) which clear buffer-local vars.
(put 'agent-shell-viewport--ring-index 'permanent-local t)

(defun agent-shell-viewport--append-text (text &optional after)
  "Return where TEXT went after appending it to the compose buffer.

As `agent-shell--append-to-input' does, keeping a line above TEXT to
land on unless AFTER is non-nil.  The compose input starts after any cursor-intangible layout
text (e.g. the newline inserted by `agent-shell-viewport--initialize')."
  (agent-shell--append-to-input
   :text text
   :input-start (if (get-text-property (point-min) 'cursor-intangible)
                    (or (next-single-property-change (point-min) 'cursor-intangible)
                        (point-max))
                  (point-min))
   :land (not after)))

(defvar-local agent-shell-viewport--at-suggestion nil
  "Which suggestion M-n put in the compose buffer, from 0, or nil.
`agent-shell-viewport--compose-snapshot' then holds the draft it replaced.")
;; Survives mode switches (edit <-> view) which clear buffer-local vars.
(put 'agent-shell-viewport--at-suggestion 'permanent-local t)

(defvar-local agent-shell-viewport--edit-pending-index nil
  "Index of the pending prompt this compose buffer is editing, or nil.
When non-nil, submitting the compose buffer replaces the pending prompt at
this index instead of enqueueing a new one.")
;; Survives mode switches (edit <-> view) which clear buffer-local vars.
(put 'agent-shell-viewport--edit-pending-index 'permanent-local t)

(defvar-local agent-shell-viewport--edit-pending-prompt nil
  "Original text of the pending prompt being edited, or nil.")
;; Survives mode switches (edit <-> view) which clear buffer-local vars.
(put 'agent-shell-viewport--edit-pending-prompt 'permanent-local t)

(defvar-local agent-shell-viewport--edit-past-position nil
  "Marker at the start of the earlier prompt this compose buffer edits, or nil.

The marker is in the shell buffer.  When non-nil, sending the compose
buffer runs the draft in place of that prompt: the session is rewound or
forked before it (see `agent-shell-edit-prompt-at-point').  A position
rather than the prompt's session cursor, since a prompt without one can
still be forked at the agent message before it.

Unlike `agent-shell-viewport--edit-pending-index', paging away from the
compose page keeps it, as the parked draft is still the edit; so does
recalling history into the draft.  Sending the edit, cancelling or
overriding the draft, leaving the compose page with a blank draft, or
starting another edit clears it.")
;; Survives mode switches (edit <-> view) which clear buffer-local vars.
(put 'agent-shell-viewport--edit-past-position 'permanent-local t)

(defvar-local agent-shell-viewport--compose-disposition nil
  "What this compose buffer's send key does while a turn is running.

`steer', `queue', or nil to follow
`agent-shell-busy-submit-default-function'.

Set by whichever command opened the buffer, so a command that named its
behavior keeps it: a draft started by `agent-shell-prompt-queue-dwim'
still queues even when the setting says steer.  The header shows which it
is, since the draft outlives the command that started it.")
;; Survives mode switches (edit <-> view) which clear buffer-local vars.
(put 'agent-shell-viewport--compose-disposition 'permanent-local t)

(defvar-local agent-shell-viewport--steer-pending nil
  "Non-nil while this compose buffer awaits a steer outcome.")
(put 'agent-shell-viewport--steer-pending 'permanent-local t)

(cl-defun agent-shell-viewport--show-buffer (&key append context override submit no-focus shell-buffer edit disposition)
  "Show a viewport compose buffer for the agent shell.

APPEND is appended to the viewport compose buffer, leaving point on a
blank line after it.
CONTEXT is appended like APPEND, but a fresh draft leaves point in front
of it, to type the prompt above.  Without APPEND or CONTEXT, the shell's
`agent-shell--context' is used as CONTEXT.
OVERRIDE, when non-nil, replaces content verbatim (no trimming).
SUBMIT, when non-nil, submits after insertion.
NO-FOCUS, when non-nil, avoids focusing the viewport compose buffer.
SHELL-BUFFER, when non-nil, prefer this shell buffer.
EDIT, when non-nil, open in edit mode even while the shell is busy, so
the user can compose a prompt to queue (rather than staying in view mode).
DISPOSITION becomes the buffer's
`agent-shell-viewport--compose-disposition', so a command that named what
it does with a busy shell keeps that promise once its draft is sent.  It
is always written, nil included: the variable is `permanent-local', so
leaving it alone would let one command's choice apply to the next
command's draft.
NEW-SHELL, create a new shell (no history).

Returns an alist with insertion details or nil otherwise:

  ((:buffer . BUFFER)
   (:start . START)
   (:end . END))"
  (when submit
    (error "Not yet supported"))
  (when no-focus
    (error "Not yet supported"))
  (when (and append override)
    (error "Use :append or :override but not both"))
  (when (and append context)
    (error "Use :append or :context but not both"))
  (when-let* ((shell-buffer (or shell-buffer (agent-shell--shell-buffer)))
              (viewport-buffer (agent-shell-viewport--buffer :shell-buffer shell-buffer))
              (text (or append context
                        (agent-shell--context :shell-buffer shell-buffer) "")))
    (when (and override (not (string-empty-p text)))
      (error "Cannot override"))
    (let ((frame (selected-frame))
          (insert-start nil)
          (insert-end nil)
          (landing nil)
          (location nil))
      (with-current-buffer viewport-buffer
        (when (and override
                   ;; Only guard an in-progress compose draft.
                   (derived-mode-p 'agent-shell-viewport-edit-mode)
                   (not (= (buffer-size) 0)))
          (agent-shell--display-buffer viewport-buffer)
          (unless (y-or-n-p "Compose buffer is not empty.  Override?")
            ;; User does not want to override.
            ;; Treat as regular text (typically appended).
            (setq text (concat text
                               (unless (string-empty-p text)
                                 "\n\n")
                               override))
            (setq override nil)))
        ;; TODO: Do we need to get prompt and partial response,
        ;; in case viewport compose buffer is created for the
        ;; first time on an ongoing/busy shell session?
        (cond
         ;; Busy with no text/override to drop in -> stay in view mode.
         ;; When text/override is present, or EDIT is requested, fall through
         ;; to edit mode so the user can compose; `compose-send-*' will queue
         ;; on submit.
         ((and (not edit)
               (agent-shell-viewport--busy-p)
               (string-empty-p (string-trim text))
               (or (not override) (string-empty-p (string-trim override))))
          (agent-shell-viewport-view-mode))
         (override
          (agent-shell-viewport-edit-mode)
          (agent-shell-viewport--initialize)
          ;; The replaced draft took its edit along.
          (setq agent-shell-viewport--edit-past-position nil)
          (setq insert-start (point))
          (insert override)
          (setq insert-end (point)))
         (t
          (unless (derived-mode-p 'agent-shell-viewport-edit-mode)
            (agent-shell-viewport-edit-mode)
            (agent-shell-viewport--initialize)
            (when-let* ((snapshot agent-shell-viewport--compose-snapshot))
              (insert (map-elt snapshot :content))
              (goto-char (map-elt snapshot :location))
              (setq agent-shell-viewport--compose-snapshot nil)))
          (if (string-empty-p text)
              (setq insert-start (point-max)
                    insert-end (point-max))
            ;; Keep a blank line above context for typing.  When editing
            ;; a line of prose, continue after the inserted text instead.
            (let ((appended (agent-shell-viewport--append-text
                             text (or append (not (and (bolp) (eolp)))))))
              (setq insert-start (map-elt appended :start)
                    insert-end (map-elt appended :end)
                    landing (map-elt appended :landing))
              (goto-char (or landing insert-end))
              (when append
                (insert "\n\n"))))))
        ;; After the mode switches above, which is where a compose buffer
        ;; comes into being.
        (setq agent-shell-viewport--compose-disposition disposition)
        (setq location (point)))
      (agent-shell--display-buffer viewport-buffer)
      (when location
        (goto-char location)
        ;; Point is above the new text: show as much of it as fits.
        (if landing
            (agent-shell--show-input)
          (agent-shell-viewport--recenter)))
      (unless (eq frame (selected-frame))
        (agent-shell-viewport--update-header))
      `((:buffer . ,viewport-buffer)
        (:start . ,insert-start)
        (:end . ,insert-end)))))

(defun agent-shell-viewport--reset-compose-state ()
  "Forget what this compose buffer was in the middle of.

The peeked location, the history ring position and the saved draft belong
to the prompt being composed, so sending one clears all three together.
Called with the compose buffer current, from every send path -- a path
that reset only some of them would carry a stale peek or ring index into
the next draft."
  (setq agent-shell-viewport--compose-snapshot nil)
  (setq agent-shell-viewport--ring-index nil)
  (setq agent-shell-viewport--at-suggestion nil)
  (setq agent-shell-viewport--page-cursor nil))

(defun agent-shell-viewport--recenter ()
  "Position the window showing the current buffer without moving point.

At the end of the buffer, put point on the window's last line so the
preceding text stays visible.  Otherwise center point in the window.
Does nothing when no window shows the buffer."
  (when-let* ((window (get-buffer-window (current-buffer)))
              (pos (point)))
    (with-selected-window window
      (goto-char pos)
      (recenter (when (= pos (point-max)) -1)))))

(cl-defun agent-shell-viewport--compose-route (&key pending past send)
  "Hand the composed draft to the handler for what it edits.

Every compose send command delivers through here, so none can treat an
edit as a new prompt.  When the draft edits a queued prompt (see
`agent-shell-prompt-queue-edit'), calls PENDING with that prompt's
index and original text.  When it edits an earlier prompt (see
`agent-shell-edit-prompt-at-point'), calls PAST with no arguments, or
signals a `user-error' without PAST: queueing or steering has no turn
to join, as the edit replaces a finished one.  Otherwise calls SEND
with no arguments.  Each handler reads and clears the edit state as its
command needs.

Returns nil when PAST ran, since that edit completes later and owns the
compose buffer until then: the caller must leave the buffer alone.
Returns non-nil otherwise."
  (cond
   (agent-shell-viewport--edit-pending-index
    (funcall pending
             agent-shell-viewport--edit-pending-index
             agent-shell-viewport--edit-pending-prompt)
    t)
   (agent-shell-viewport--edit-past-position
    (unless past
      (user-error "An edit of an earlier prompt can only be sent, not queued or steered"))
    (funcall past)
    nil)
   (t
    (funcall send)
    t)))

(defun agent-shell-viewport--drop-blank-past-edit ()
  "Forget the earlier prompt this compose buffer edits when its draft is blank.
Run on leaving the compose page: a draft with text is parked and comes
back as the edit, while a blank one parks nothing, so the next draft
would otherwise inherit the edit."
  (when (string-empty-p (string-trim (buffer-string)))
    (setq agent-shell-viewport--edit-past-position nil)))

(cl-defun agent-shell-viewport--compose-send-past-edit (&key keep-composing)
  "Run the composed draft in place of the earlier prompt it edits.

Rewinds or forks the session before that prompt (see
`agent-shell--edit-prompt-submit').  Once the edit is on its way, the
draft and the edit state are cleared and, unless KEEP-COMPOSING, the
compose window is dismissed, as the result shows in the reloaded or
forked shell.  A refused or declined edit leaves both, so nothing typed
is lost and sending again retries it."
  (let ((viewport-buffer (current-buffer))
        (shell-buffer (agent-shell-viewport--shell-buffer))
        (position agent-shell-viewport--edit-past-position))
    (unless (and (buffer-live-p shell-buffer)
                 (eq (marker-buffer position) shell-buffer))
      (user-error "The prompt being edited is gone"))
    (agent-shell--edit-prompt-submit
     :shell-buffer shell-buffer
     :position (marker-position position)
     :prompt (string-trim (buffer-string))
     :from-viewport t
     :on-done
     (lambda ()
       ;; A rewind reloads the shell, which kills this buffer with the old one.
       (when (buffer-live-p viewport-buffer)
         (with-current-buffer viewport-buffer
           (setq agent-shell-viewport--edit-past-position nil)
           (agent-shell-viewport--reset-compose-state)
           (agent-shell-viewport--initialize)
           (unless keep-composing
             (agent-shell-viewport--dismiss viewport-buffer))))))))

(defun agent-shell-viewport-compose-send (&optional keep-composing)
  "Send the viewport composed prompt to the agent shell.

With prefix argument KEEP-COMPOSING, queue or send the prompt and keep the
compose buffer open in edit mode so another prompt can be composed and
queued right away, regardless of `agent-shell-viewport-dismiss-on-send'."
  (declare (modes agent-shell-viewport-edit-mode))
  (interactive "P")
  (unless (derived-mode-p 'agent-shell-viewport-edit-mode)
    (user-error "Not in a shell viewport buffer"))
  (agent-shell--user-error-if-failed (agent-shell-viewport--shell-buffer))
  (when (and (not (eq agent-shell-session-strategy 'new-deferred))
             (not (with-current-buffer (agent-shell-viewport--shell-buffer)
                    (map-nested-elt agent-shell--state '(:session :id)))))
    (user-error "Starting agent, please wait"))
  ;; An explicit `steer' draft cannot go through the paths below: they
  ;; leave the buffer before the agent has answered, and a declined steer
  ;; must keep the draft rather than clear it.
  (if (eq agent-shell-viewport--compose-disposition 'steer)
      (agent-shell-viewport-compose-steer keep-composing)
    (agent-shell-viewport--reset-compose-state)
    (cond
     (keep-composing
      (agent-shell-viewport--compose-deliver :keep-composing t))
     (agent-shell-viewport-dismiss-on-send
      (agent-shell-viewport-compose-send-and-dismiss))
     (agent-shell-prefer-viewport-interaction
      (agent-shell-viewport-compose-send-and-wait-for-response))
     (t
      (agent-shell-viewport-compose-send-and-kill)))))

(defun agent-shell-viewport-compose-send-override (&optional keep-composing)
  "Send the viewport composed prompt through the override route.

Mid-turn the prompt goes to `agent-shell-busy-submit-override-function'
rather than `agent-shell-busy-submit-default-function', so whichever of
queueing and steering is not the default is one keystroke away.  With no
turn running both simply submit, as \\[agent-shell-viewport-compose-send]
does.

KEEP-COMPOSING behaves as it does there, so \\[universal-argument]
\\[agent-shell-viewport-compose-send-override] overrides the route and
keeps the compose buffer open for the next prompt.

Rebinds the default for this one call rather than threading a flag
through each way of sending, so every route stays a single code path.

A compose buffer opened by a command that named its own delivery -- a
draft from `agent-shell-prompt-queue-dwim', say -- keeps that whatever
this rebinds, since `agent-shell-viewport--compose-disposition' outranks
the setting.  Overriding a draft that already promised one thing would
make the promise depend on which key sent it."
  (declare (modes agent-shell-viewport-edit-mode))
  (interactive "P")
  (let ((agent-shell-busy-submit-default-function
         agent-shell-busy-submit-override-function))
    (agent-shell-viewport-compose-send keep-composing)))

(defun agent-shell-viewport-compose-send-and-kill ()
  "Send the viewport composed prompt to the agent shell and kill compose buffer."
  (declare (modes agent-shell-viewport-edit-mode))
  (interactive)
  (unless (derived-mode-p 'agent-shell-viewport-edit-mode)
    (user-error "Not in a shell viewport buffer"))
  (let ((shell-buffer (agent-shell-viewport--shell-buffer))
        (viewport-buffer (current-buffer))
        (disposition agent-shell-viewport--compose-disposition)
        (prompt (string-trim (buffer-string))))
    (when (agent-shell-viewport--compose-route
           :pending
           (lambda (index expected)
             (setq agent-shell-viewport--edit-pending-index nil
                   agent-shell-viewport--edit-pending-prompt nil)
             (with-current-buffer shell-buffer
               (agent-shell--prompt-queue-replace
                :index index :expected expected :prompt prompt)))
           :past #'agent-shell-viewport--compose-send-past-edit
           :send
           (lambda ()
             (with-current-buffer shell-buffer
               (if (agent-shell-viewport--hold-p)
                   (agent-shell--prompt-send :prompt prompt :disposition disposition)
                 (agent-shell--insert-to-shell-buffer
                  :text prompt
                  :submit t)))))
      ;; Sending and killing viewport should not
      ;; ask user if they want to kill the shell also.
      ;; The intent is clear that they do not want that
      ;; since they are sending a prompt.
      (with-current-buffer viewport-buffer
        (let ((agent-shell-viewport--clean-up nil))
          (kill-buffer viewport-buffer)))
      (pop-to-buffer shell-buffer))))

(cl-defun agent-shell-viewport--compose-deliver (&key disposition keep-composing)
  "Deliver the composed prompt, then clear the compose buffer.

While a turn is running, DISPOSITION decides whether the prompt joins it
or waits for it, defaulting to this buffer's
`agent-shell-viewport--compose-disposition' (itself defaulting to
`agent-shell-busy-submit-default-function').  The prompt also waits
while automatic delivery is paused, and is submitted when nothing is
running and nothing is paused, so prompts can be fired in a row.
Signals a `user-error' when the draft is empty.  Leaves the compose
buffer open in edit mode, cleared.

When the prompt is submitted immediately, it is echoed to the minibuffer
as the active prompt, since the cleared compose buffer does not itself
show what was submitted.  Queueing and steering echo their own outcome.

A draft editing a pending prompt replaces that prompt instead, as every
other send path does, so the original does not run as well.  A draft
editing an earlier prompt runs in its place (see
`agent-shell-viewport--compose-send-past-edit', which gets
KEEP-COMPOSING), and is cleared only once that edit is on its way.

Returns nil for such an edit, which owns the buffer until then, and
non-nil otherwise."
  (let ((shell-buffer (agent-shell-viewport--shell-buffer))
        (prompt (string-trim (buffer-string)))
        (disposition (or disposition agent-shell-viewport--compose-disposition))
        (edited nil)
        ;; Sample state before the send below submits, queues or steers.
        (submitted (not (agent-shell-viewport--hold-p))))
    (when (agent-shell-viewport--compose-route
           :pending
           (lambda (index expected)
             (setq agent-shell-viewport--edit-pending-index nil
                   agent-shell-viewport--edit-pending-prompt nil
                   edited t)
             (with-current-buffer shell-buffer
               (agent-shell--prompt-queue-replace
                :index index :expected expected :prompt prompt)))
           :past
           (lambda ()
             (agent-shell-viewport--compose-send-past-edit
              :keep-composing keep-composing))
           :send
           (lambda ()
             (when (string-empty-p prompt)
               (user-error "Nothing to send"))
             (with-current-buffer shell-buffer
               (agent-shell--prompt-send :prompt prompt :disposition disposition))))
      (agent-shell-viewport--initialize)
      (when (and submitted (not edited))
        (agent-shell--prompt-queue-echo :active-prompt prompt))
      t)))

(cl-defun agent-shell-viewport--compose-dispose (&key keep-composing shell-buffer)
  "Leave the compose buffer where `agent-shell-viewport-compose-send' would.

Applies the same policy that command dispatches on, so delivering a
prompt lands the user in the same place however it was delivered:
KEEP-COMPOSING keeps the cleared buffer in edit mode,
`agent-shell-viewport-dismiss-on-send' dismisses its window,
`agent-shell-prefer-viewport-interaction' shows the interaction in view
mode, and by default the buffer is killed and SHELL-BUFFER focused.

Call with the compose buffer current, after it was cleared."
  (let ((viewport-buffer (current-buffer)))
    (cond
     ;; Composing again: the cleared buffer is already where it belongs.
     (keep-composing)
     (agent-shell-viewport-dismiss-on-send
      (agent-shell-viewport--dismiss viewport-buffer))
     (agent-shell-prefer-viewport-interaction
      (agent-shell-viewport-view-last))
     (t
      ;; Killing the compose buffer here should not ask whether to kill the
      ;; shell too: sending a prompt states the intent to keep it.
      (let ((agent-shell-viewport--clean-up nil))
        (kill-buffer viewport-buffer))
      (pop-to-buffer shell-buffer)))))

(defun agent-shell-viewport-compose-queue (&optional keep-composing)
  "Queue behind a running turn or submit when idle, then clear the buffer.

Where `agent-shell-viewport-compose-send' follows
`agent-shell-busy-submit-default-function' and
`agent-shell-viewport-compose-steer' selects steering, this selects
queue delivery whatever the setting is.

The compose buffer is then left where `agent-shell-viewport-compose-send'
leaves it (see `agent-shell-viewport--compose-dispose').  With prefix
argument KEEP-COMPOSING, it stays open in edit mode, cleared, so another
prompt can be composed right away.

Signals a `user-error' when the draft is empty.

When the draft is an edit of a pending prompt (see
`agent-shell-prompt-queue-edit'), it replaces that prompt in place rather
than queueing a second copy of it."
  (declare (modes agent-shell-viewport-edit-mode))
  (interactive "P")
  (unless (derived-mode-p 'agent-shell-viewport-edit-mode)
    (user-error "Not in a shell viewport buffer"))
  (let ((shell-buffer (agent-shell-viewport--shell-buffer))
        (prompt (string-trim (buffer-string))))
    (when (string-empty-p prompt)
      (user-error "Nothing to send"))
    (agent-shell-viewport--reset-compose-state)
    (agent-shell-viewport--compose-route
     :pending
     (lambda (index expected)
       (setq agent-shell-viewport--edit-pending-index nil
             agent-shell-viewport--edit-pending-prompt nil)
       (with-current-buffer shell-buffer
         (agent-shell--prompt-queue-replace
          :index index :expected expected :prompt prompt)))
     :send
     (lambda ()
       (with-current-buffer shell-buffer
         (agent-shell--prompt-send :prompt prompt :disposition 'queue))))
    (agent-shell-viewport--initialize)
    (agent-shell-viewport--compose-dispose :keep-composing keep-composing
                                           :shell-buffer shell-buffer)))

(defun agent-shell-viewport-compose-steer (&optional keep-composing)
  "Steer the composed prompt into the running turn, then clear the buffer.

Where `agent-shell-viewport-compose-send' follows
`agent-shell-busy-submit-default-function' and
`agent-shell-viewport-compose-queue' selects queue delivery, this
selects steering: it hands the draft to the turn already running (see
`agent-shell-prompt-steer'), so the agent can change course mid-work.

Signals a `user-error' when a running turn cannot be steered, and keeps
the draft when the agent declines it.  With no turn running the prompt is
submitted normally.

The buffer is read-only while the agent has not answered, since the draft
is what gets restored if it declines.

The compose buffer is then left where `agent-shell-viewport-compose-send'
leaves it (see `agent-shell-viewport--compose-dispose').  With prefix
argument KEEP-COMPOSING, it stays open in edit mode, cleared, so another
prompt can be composed right away.

Signals a `user-error' when the draft is empty.

When the draft is an edit of a pending prompt (see
`agent-shell-prompt-queue-edit'), a steer the agent will not take leaves
both the draft and the queue entry unchanged.  One it takes consumes the
entry; a decline restores the edited draft as that single queued entry."
  (declare (modes agent-shell-viewport-edit-mode))
  (interactive "P")
  (unless (derived-mode-p 'agent-shell-viewport-edit-mode)
    (user-error "Not in a shell viewport buffer"))
  (when agent-shell-viewport--steer-pending
    (user-error "Steer still pending"))
  (let ((shell-buffer (agent-shell-viewport--shell-buffer))
        (viewport-buffer (current-buffer))
        (prompt (string-trim (buffer-string))))
    (when (string-empty-p prompt)
      (user-error "Nothing to send"))
    (agent-shell-viewport--reset-compose-state)
    (setq agent-shell-viewport--steer-pending t
          buffer-read-only t)
    (condition-case err
        (let* ((edited nil)
               (delivered
                (lambda (_outcome)
                  (when (buffer-live-p viewport-buffer)
                    (with-current-buffer viewport-buffer
                      (setq buffer-read-only nil
                            agent-shell-viewport--steer-pending nil
                            agent-shell-viewport--edit-pending-index nil
                            agent-shell-viewport--edit-pending-prompt nil)
                      (agent-shell-viewport--initialize)
                      (agent-shell-viewport--compose-dispose
                       :keep-composing keep-composing
                       :shell-buffer shell-buffer)))))
               (declined
                (lambda (reason _outcome)
                  (when (buffer-live-p viewport-buffer)
                    (with-current-buffer viewport-buffer
                      (setq buffer-read-only nil
                            agent-shell-viewport--steer-pending nil)
                      ;; The queue entry went back, so the draft has to
                      ;; keep tracking it or a later send queues a second
                      ;; copy.
                      (when edited
                        (setq agent-shell-viewport--edit-pending-prompt prompt))))
                  (agent-shell--echo "Steer declined (%s): draft kept"
                                     (or reason "no outcome")))))
          (agent-shell-viewport--compose-route
           :pending
           (lambda (index expected)
             (setq edited t)
             (with-current-buffer shell-buffer
               (agent-shell--prompt-queue-steer-at
                :index index :prompt prompt :expected expected
                :on-delivered delivered :on-declined declined)))
           :send
           (lambda ()
             (with-current-buffer shell-buffer
               (agent-shell--prompt-steer
                :prompt prompt :on-delivered delivered :on-declined declined)))))
      (error
       (when (buffer-live-p viewport-buffer)
         (with-current-buffer viewport-buffer
           (setq buffer-read-only nil
                 agent-shell-viewport--steer-pending nil)))
       (signal (car err) (cdr err))))))

(defun agent-shell-viewport-compose-send-and-dismiss ()
  "Queue or send the composed prompt, then dismiss the compose window.

The compose window is dismissed, restoring the previous window layout."
  (declare (modes agent-shell-viewport-edit-mode))
  (interactive)
  (unless (derived-mode-p 'agent-shell-viewport-edit-mode)
    (user-error "Not in a shell viewport buffer"))
  (let ((viewport-buffer (current-buffer)))
    (when (agent-shell-viewport--compose-deliver)
      (agent-shell-viewport--dismiss viewport-buffer))))

(defun agent-shell-viewport--dismiss (viewport-buffer)
  "Hide VIEWPORT-BUFFER's window, restoring the previous layout.

Uses `quit-restore-window' so the window returns to what it displayed
before the compose buffer, matching `agent-shell-toggle'.  VIEWPORT-BUFFER
is not buried, so it stays recent and `agent-shell-buffers' keeps
resolving to its shell on the next invocation."
  (when-let* ((window (get-buffer-window viewport-buffer)))
    (quit-restore-window window)))

(defun agent-shell-viewport-compose-send-and-wait-for-response ()
  "Send the viewport composed prompt and display response in viewport."
  (declare (modes agent-shell-viewport-edit-mode))
  (interactive)
  (unless (derived-mode-p 'agent-shell-viewport-edit-mode)
    (user-error "Not in a shell viewport buffer"))
  (let ((shell-buffer (agent-shell-viewport--shell-buffer))
        (viewport-buffer (current-buffer))
        (prompt (string-trim (buffer-string))))
    (agent-shell-viewport--compose-route
     :pending
     (lambda (index expected)
       (setq agent-shell-viewport--edit-pending-index nil
             agent-shell-viewport--edit-pending-prompt nil)
       ;; Editing keeps the prompt unchanged on empty input rather than
       ;; erroring (`agent-shell--prompt-queue-replace' no-ops on empty).
       (with-current-buffer shell-buffer
         (agent-shell--prompt-queue-replace
          :index index :expected expected :prompt prompt))
       (with-current-buffer viewport-buffer
         ;; Clear first, or `agent-shell-viewport-view-last' parks the
         ;; edited prompt as a draft.
         (agent-shell-viewport--initialize)
         (agent-shell-viewport-view-last)))
     :past #'agent-shell-viewport--compose-send-past-edit
     :send
     (lambda ()
       (when (string-empty-p prompt)
         (agent-shell-viewport--initialize)
         (user-error "Nothing to send"))
       (cond
        ((agent-shell-viewport--hold-p)
         (let ((disposition agent-shell-viewport--compose-disposition))
           (with-current-buffer shell-buffer
             (agent-shell--prompt-send :prompt prompt :disposition disposition)))
         (with-current-buffer viewport-buffer
           ;; Clear first, or `agent-shell-viewport-view-last' parks the
           ;; sent prompt as a draft.
           (agent-shell-viewport--initialize)
           (agent-shell-viewport-view-last)))
        ((derived-mode-p 'agent-shell-viewport-view-mode)
         (agent-shell-viewport-edit-mode)
         (agent-shell-viewport--initialize))
        (t
         (agent-shell-viewport-view-mode)
         (agent-shell-viewport--initialize :prompt prompt)
         ;; (setq view-exit-action 'kill-buffer) TODO
         (when (string-equal prompt "clear")
           ;; Page indexes restart after a clear.
           (setq agent-shell-viewport--page-points nil)
           (agent-shell-viewport-edit-mode)
           (agent-shell-viewport--initialize))
         (agent-shell-viewport--recenter)
         (agent-shell--insert-to-shell-buffer
          :shell-buffer (agent-shell-viewport--shell-buffer)
          :text prompt
          :submit t
          :no-focus t)
         ;; TODO: Point should go to beginning of response after submission.
         ))))))

(defun agent-shell-viewport-interrupt ()
  "Interrupt active agent shell request."
  (declare (modes agent-shell-viewport-view-mode))
  (interactive)
  (agent-shell-viewport--ensure-buffer)
  (catch 'exit
    (let ((shell-buffer (agent-shell-viewport--shell-buffer)))
      ;; A turn a steer started runs without the shell showing as busy.
      (unless (or (agent-shell-viewport--busy-p)
                  (eq (map-elt (buffer-local-value 'agent-shell--state shell-buffer)
                               :prompt-queue-paused)
                      'detached-turn))
        (user-error "No pending request"))
      (unless (agent-shell-interrupt-confirmed-p)
        (throw 'exit nil))
      (with-current-buffer shell-buffer
        (agent-shell-interrupt t))
      (user-error "Aborted"))))

(cl-defun agent-shell-viewport--initialize (&key prompt response)
  "Initialize viewport compose buffer.

Optionally set its PROMPT and RESPONSE."
  (agent-shell-viewport--ensure-buffer)

  ;; Recalculate and cache position
  (agent-shell-viewport--position :force-refresh t)
  (let ((inhibit-read-only t))
    (erase-buffer)
    ;; A freshly-initialized compose buffer is not editing a pending
    ;; request unless a caller marks it one afterwards.  Clearing here
    ;; prevents a stale index from a previously-abandoned edit hijacking
    ;; the next compose.
    (setq agent-shell-viewport--edit-pending-index nil
          agent-shell-viewport--edit-pending-prompt nil)
    ;; Likewise the suggestion: `agent-shell-viewport-next-history' marks
    ;; it after inserting it through here.
    (setq agent-shell-viewport--at-suggestion nil)
    (when prompt
      (if (not (derived-mode-p 'agent-shell-viewport-view-mode))
          (insert prompt)
        ;; Render the echo before inserting the already-rendered response.
        ;; Keep the source on the entire result, including new list glyphs
        ;; and block padding, so the response boundary stays contiguous.
        (insert (propertize prompt
                            'line-prefix "  " 'wrap-prefix "  "
                            'face 'agent-shell-viewport-prompt
                            'font-lock-face 'agent-shell-viewport-prompt))
        (agent-shell--render-markdown :complete t)
        (goto-char (point-max))
        (add-text-properties (point-min) (point-max)
                             (list 'agent-shell-viewport-prompt prompt
                                   'rear-nonsticky t))))
    (when response
      (insert response)
      ;; RESPONSE is the shell's rendered text, with tables and images
      ;; laid out for the shell's window, or for none while the
      ;; viewport replaces it.  Replacing content fires no window-change
      ;; hook (see `agent-shell--realign-on-change'), so re-lay them out
      ;; for this buffer's window now.  A no-op when it isn't shown.
      (agent-shell-markdown-rerender-tables)
      (agent-shell-markdown-rerender-images))
    ;; Re-render the header from the freshly-cached position.  Without
    ;; this, callers that set content via this function (e.g.
    ;; `agent-shell-viewport-refresh' on switch) leave the header showing
    ;; the previously-rendered position.
    (agent-shell-viewport--update-header)
    ;; Keep the compose spacer tied to the actual buffer contents, even
    ;; when tests or callers stub header rendering.
    (agent-shell-viewport--sync-layout-spacer)
    ;; An empty compose buffer shows the suggested prompt in gray.
    ;; `erase-buffer' on an already empty buffer runs no change hook.
    (agent-shell--prompt-suggestion-refresh)))

(cl-defun agent-shell-viewport--prefill-edit (&key shell-buffer index text)
  "Prepare SHELL-BUFFER's viewport edit buffer to edit pending request INDEX.

Open the viewport edit buffer, prefill it with TEXT and mark it as editing
the pending request at INDEX.  Submitting it (see
`agent-shell-viewport-compose-send-and-wait-for-response') replaces that
request in place rather than enqueueing a new one.  Return the viewport
buffer."
  (let ((viewport-buffer (agent-shell-viewport--buffer :shell-buffer shell-buffer)))
    (with-current-buffer viewport-buffer
      (unless (derived-mode-p 'agent-shell-viewport-edit-mode)
        (agent-shell-viewport-edit-mode))
      (agent-shell-viewport--initialize)
      ;; Sending replaces the request in place, never steers it, so an
      ;; earlier command's disposition must not carry over.
      (setq agent-shell-viewport--compose-disposition nil)
      (goto-char (point-max))
      (when text
        (insert text))
      (setq agent-shell-viewport--edit-pending-index index
            agent-shell-viewport--edit-pending-prompt text
            agent-shell-viewport--edit-past-position nil))
    viewport-buffer))

(cl-defun agent-shell-viewport--prefill-past-edit (&key shell-buffer position text)
  "Prepare SHELL-BUFFER's compose buffer to edit the earlier prompt at POSITION.

Open the compose buffer, prefill it with TEXT, the prompt's text, and
mark it as editing that prompt (see
`agent-shell-viewport--edit-past-position').  A draft being composed,
shown or parked, is replaced only once the user agrees.  Return the
viewport buffer."
  (let ((viewport-buffer (agent-shell-viewport--buffer :shell-buffer shell-buffer)))
    (with-current-buffer viewport-buffer
      (let ((draft (if (derived-mode-p 'agent-shell-viewport-edit-mode)
                       (buffer-string)
                     (map-elt agent-shell-viewport--compose-snapshot :content))))
        (when (and draft
                   (not (string-empty-p (string-trim draft)))
                   (not (y-or-n-p "Replace the composed prompt with this edit? ")))
          (user-error "Cancelled")))
      (unless (derived-mode-p 'agent-shell-viewport-edit-mode)
        (agent-shell-viewport-edit-mode))
      (agent-shell-viewport--reset-compose-state)
      (agent-shell-viewport--initialize)
      ;; The edit is sent, never queued or steered.
      (setq agent-shell-viewport--compose-disposition nil)
      (insert text)
      (setq agent-shell-viewport--edit-past-position
            (with-current-buffer shell-buffer
              (copy-marker position)))
      (agent-shell-viewport--update-header))
    viewport-buffer))

(defun agent-shell-viewport--ensure-buffer ()
  "Ensure current buffer is a viewport and err otherwise."
  (unless (or (derived-mode-p 'agent-shell-viewport-view-mode)
              (derived-mode-p 'agent-shell-viewport-edit-mode))
    (user-error "Not in a shell viewport buffer")))

(defun agent-shell-viewport--prompt ()
  "Return the original prompt without its display properties."
  (when-let* ((start (agent-shell-viewport--prompt-start)))
    (substring-no-properties (get-text-property start 'agent-shell-viewport-prompt))))

(defun agent-shell-viewport--response ()
  "Return the buffer response."
  (save-excursion
    (goto-char (point-min))
    (when-let* ((start (if (get-text-property (point-min) 'agent-shell-viewport-prompt)
                           (point-min)
                         (next-single-property-change (point-min) 'agent-shell-viewport-prompt)))
                (found (get-text-property start 'agent-shell-viewport-prompt))
                (end (next-single-property-change start 'agent-shell-viewport-prompt)))
      (buffer-substring end (point-max)))))

(defun agent-shell-viewport--response-messages ()
  "Return the agent's messages in the buffer response, or nil if none.

Messages are the top-level `agent_message_chunk' fragments, joined by a
blank line.  Thoughts, tool calls and a subagent's messages (nested in
its row's group) are left out."
  (when-let* ((start (agent-shell-viewport--response-start)))
    ;; A body can span several `agent-shell-ui-state' intervals, so collect
    ;; text per fragment rather than per interval.
    (let ((pos start)
          (messages))
      (while (< pos (point-max))
        (let* ((state (get-text-property pos 'agent-shell-ui-state))
               (qualified-id (map-elt state :qualified-id))
               (next (next-single-property-change pos 'agent-shell-ui-state nil (point-max))))
          (when (and qualified-id
                     (not (map-elt state :group-id))
                     (string-suffix-p "-agent_message_chunk" qualified-id)
                     (eq (get-text-property pos 'agent-shell-ui-section) 'body))
            (let ((text (buffer-substring-no-properties pos next)))
              (if (equal (car (car messages)) qualified-id)
                  (setcdr (car messages) (concat (cdr (car messages)) text))
                (push (cons qualified-id text) messages))))
          (setq pos next)))
      (when messages
        (string-join (mapcar (lambda (message) (string-trim (cdr message)))
                             (nreverse messages))
                     "\n\n")))))

(defun agent-shell-viewport--prompt-start ()
  "Return the start position of the prompt, or nil if no prompt."
  (save-excursion
    (goto-char (point-min))
    (when-let* ((start (if (get-text-property (point-min) 'agent-shell-viewport-prompt)
                          (point-min)
                        (next-single-property-change (point-min) 'agent-shell-viewport-prompt))))
      (when (get-text-property start 'agent-shell-viewport-prompt)
        start))))

(defun agent-shell-viewport--response-start ()
  "Return the start position of the response, or nil if no response."
  (save-excursion
    (goto-char (point-min))
    (when-let* ((start (if (get-text-property (point-min) 'agent-shell-viewport-prompt)
                           (point-min)
                         (next-single-property-change (point-min) 'agent-shell-viewport-prompt)))
                (found (get-text-property start 'agent-shell-viewport-prompt))
                (end (next-single-property-change start 'agent-shell-viewport-prompt)))
      (when (< end (point-max))
        end))))

(defun agent-shell-viewport-compose-cancel ()
  "Cancel prompt composition."
  (declare (modes agent-shell-viewport-view-mode
                  agent-shell-viewport-edit-mode))
  (interactive)
  (agent-shell-viewport--ensure-buffer)
  (setq agent-shell-viewport--compose-snapshot nil)
  (let ((viewport-buffer (current-buffer))
        (shell-buffer (agent-shell-viewport--shell-buffer)))
    (cond
     ((and agent-shell-viewport-dismiss-on-send
           (derived-mode-p 'agent-shell-viewport-edit-mode))
      (when (or (string-empty-p (string-trim (buffer-string)))
                (y-or-n-p "Discard composed prompt? "))
        (setq agent-shell-viewport--edit-past-position nil)
        (agent-shell-viewport--initialize)
        (agent-shell-viewport--dismiss viewport-buffer)))
     ;; View mode
     ((derived-mode-p 'agent-shell-viewport-view-mode)
      (bury-buffer))
     ;; Edit mode, no history to go back to
     ((with-current-buffer shell-buffer
        (not (shell-maker-history-position)))
      (when (or (string-empty-p (string-trim (buffer-string)))
                (y-or-n-p "Discard composed prompt? "))
        (setq agent-shell-viewport--edit-past-position nil)
        (agent-shell-viewport--initialize)
        (bury-buffer)))
     ;; Edit mode, has history
     (t
      (when (or (string-empty-p (string-trim (buffer-string)))
                (y-or-n-p "Discard composed prompt? "))
        (setq agent-shell-viewport--edit-past-position nil)
        (if agent-shell-prefer-viewport-interaction
            (progn
              ;; Clear first: leaving compose parks what it holds, which
              ;; would keep the discarded draft.  Return to the page read
              ;; before composing, as `agent-shell-viewport-previous-page' does.
              (agent-shell-viewport--initialize)
              (agent-shell-viewport--leave-compose-page))
          (agent-shell-other-buffer)
          (kill-buffer viewport-buffer)))))))

(defun agent-shell-viewport-previous-history ()
  "Insert previous prompt from history into compose buffer."
  (declare (modes agent-shell-viewport-edit-mode))
  (interactive)
  (unless (derived-mode-p 'agent-shell-viewport-edit-mode)
    (user-error "Not in a shell viewport buffer"))
  (let ((index agent-shell-viewport--at-suggestion))
    (cond
     ((and index (> index 0)
           (nth (1- index) (agent-shell--prompt-suggestion-choices)))
      ;; Back to the previous suggestion; edits to this one are dropped.
      (agent-shell-viewport--show-suggestion (1- index)))
     (index
      ;; Back from the first suggestion to the draft it replaced.
      (agent-shell-viewport--restore-compose-snapshot))
     (t
      (agent-shell-viewport--previous-history)))))

(defun agent-shell-viewport--show-suggestion (index)
  "Replace the compose buffer's text with suggestion INDEX."
  (agent-shell-viewport--initialize :prompt "")
  (setq agent-shell-viewport--at-suggestion index)
  (agent-shell--prompt-suggestion-offer index)
  (agent-shell-viewport--recenter))

(defun agent-shell-viewport--restore-compose-snapshot ()
  "Put back the draft saved in `agent-shell-viewport--compose-snapshot'."
  (let ((snapshot agent-shell-viewport--compose-snapshot))
    (setq agent-shell-viewport--ring-index nil)
    (agent-shell-viewport--initialize)
    (when snapshot
      (insert (map-elt snapshot :content))
      (goto-char (map-elt snapshot :location))
      (setq agent-shell-viewport--compose-snapshot nil))
    (agent-shell-viewport--recenter)))

(defun agent-shell-viewport--previous-history ()
  "Insert the previous prompt from history into the compose buffer."
  (let* ((ring (with-current-buffer (agent-shell-viewport--shell-buffer)
                 (seq-filter
                  (lambda (item)
                    (not (string-empty-p item)))
                  (ring-elements comint-input-ring))))
         (next-index (unless (seq-empty-p ring)
                       (if agent-shell-viewport--ring-index
                           (1+ agent-shell-viewport--ring-index)
                         0))))
    ;; Save in-progress compose text before first history navigation.
    (when (and (not agent-shell-viewport--ring-index)
               (not agent-shell-viewport--compose-snapshot))
      (setq agent-shell-viewport--compose-snapshot
            `((:content . ,(buffer-string))
              (:location . ,(point)))))
    (cond
     ;; Empty ring.
     ((not next-index)
      (setq agent-shell-viewport--ring-index nil))
     ;; Already at oldest entry, clamp.
     ((>= next-index (seq-length ring))
      (setq agent-shell-viewport--ring-index (1- (seq-length ring))))
     (t
      (setq agent-shell-viewport--ring-index next-index)))
    (when agent-shell-viewport--ring-index
      (agent-shell-viewport--initialize
       :prompt (seq-elt ring agent-shell-viewport--ring-index))
      (agent-shell-viewport--recenter))))

(defun agent-shell-viewport-next-history ()
  "Insert next prompt from history into compose buffer.

Past the newest entry, inserts the prompt the agent predicts you will
send next, saving the draft it replaces, and then each alternative it
offered, in its order; \\[agent-shell-viewport-previous-history] steps
back to the draft.  See `agent-shell-prompt-suggestions'.  TAB runs this
command too, from the gray suggestion and from an unedited suggestion
that has a next one."
  (declare (modes agent-shell-viewport-edit-mode))
  (interactive)
  (unless (derived-mode-p 'agent-shell-viewport-edit-mode)
    (user-error "Not in a shell viewport buffer"))
  (cond
   (agent-shell-viewport--at-suggestion
    (let ((index (1+ agent-shell-viewport--at-suggestion)))
      (unless (nth index (agent-shell--prompt-suggestion-choices))
        (user-error "End of future history"))
      (agent-shell-viewport--show-suggestion index)))
   (agent-shell-viewport--ring-index
    (let* ((ring (with-current-buffer (agent-shell-viewport--shell-buffer)
                   (seq-filter
                    (lambda (item)
                      (not (string-empty-p item)))
                    (ring-elements comint-input-ring))))
           (next-index (1- agent-shell-viewport--ring-index)))
      (if (< next-index 0)
          ;; Past newest entry, restore in-progress compose text.
          (agent-shell-viewport--restore-compose-snapshot)
        ;; Show older entry.
        (setq agent-shell-viewport--ring-index next-index)
        (agent-shell-viewport--initialize
         :prompt (seq-elt ring next-index))
        (agent-shell-viewport--recenter))))
   ((agent-shell--prompt-suggestion-choices)
    ;; Past the draft, into future history.  Saved the way
    ;; `agent-shell-viewport-previous-history' saves it, so a draft
    ;; already parked by paging is kept.
    (unless agent-shell-viewport--compose-snapshot
      (setq agent-shell-viewport--compose-snapshot
            `((:content . ,(buffer-string))
              (:location . ,(point)))))
    (agent-shell-viewport--show-suggestion 0))
   (t
    (user-error "No more history"))))

(defun agent-shell-viewport-search-history ()
  "Search prompt history, select, and insert into compose buffer.

From a history page, switch to the compose page first, restoring any
parked draft, and insert at the draft's point.  The prompt is read
before leaving the page, so quitting the search stays on it."
  (declare (modes agent-shell-viewport-view-mode
                  agent-shell-viewport-edit-mode))
  (interactive)
  (agent-shell-viewport--ensure-buffer)
  (let ((prompt (with-current-buffer (agent-shell-viewport--shell-buffer)
                  (let ((items (delete-dups
                                (seq-filter
                                 (lambda (item)
                                   (not (string-empty-p item)))
                                 (ring-elements comint-input-ring)))))
                    (completing-read
                     "History: "
                     ;; Keep newest first, as completion UIs may re-sort
                     ;; otherwise.
                     (lambda (string pred action)
                       (if (eq action 'metadata)
                           '(metadata (display-sort-function . identity)
                                      (cycle-sort-function . identity))
                         (complete-with-action action items string pred)))
                     nil t)))))
    (when (derived-mode-p 'agent-shell-viewport-view-mode)
      (agent-shell-viewport--enter-compose-page))
    (insert prompt)
    (agent-shell-viewport--recenter)))

(defun agent-shell-viewport--leave-compose-page (&optional n)
  "Snapshot the draft and return to the page last read from compose.

Falls back to the newest page, and to its start, when no page was
recorded to return to.  N (default 1) counts that page as the first step
back, so each further step shows one page earlier, the same as following
with `agent-shell-viewport-previous-page'.  Called by
`agent-shell-viewport-previous-page' when it is invoked from the compose
page."
  (setq n (or n 1))
  (when (< n 0)
    (user-error "No next page"))
  (unless (zerop n)
    (unless (with-current-buffer (agent-shell-viewport--shell-buffer)
              (shell-maker-history-position))
      (user-error "No history"))
    (let* ((total (map-elt (agent-shell-viewport--position :force-refresh t)
                           :total))
           (cursor agent-shell-viewport--page-cursor)
           (remembered (min total (or (map-elt cursor :index) total)))
           (target (max 1 (- remembered (1- n)))))
      ;; A discarded draft was cleared first, so there is nothing to park.
      (unless (string-empty-p (string-trim (buffer-string)))
        (setq agent-shell-viewport--compose-snapshot
              `((:content . ,(buffer-string))
                (:location . ,(point)))))
      (agent-shell-viewport-view-mode)
      (agent-shell-viewport--show-page target)
      ;; Restore the exact reading point on the remembered page, but only
      ;; within its bounds -- a point captured on a differently-sized page
      ;; could land anywhere.
      (when-let* (((eql target (map-elt cursor :index)))
                  (point (map-elt cursor :point))
                  ((<= (point-min) point (point-max))))
        (goto-char point)
        (agent-shell-viewport--recenter)
        (setf (map-elt agent-shell-viewport--page-cursor :point) point)))))

(defun agent-shell-viewport-view-last ()
  "Display the last request/response interaction."
  (declare (modes agent-shell-viewport-view-mode
                  agent-shell-viewport-edit-mode))
  (interactive)
  (agent-shell-viewport--ensure-buffer)
  (agent-shell-goto-last-interaction)
  (when-let* ((current (agent-shell-interaction-at-point)))
    ;; Leaving compose parks the draft, so `agent-shell-viewport-reply'
    ;; can restore it.  Callers leaving with a draft they discarded or
    ;; sent clear compose first, so there is nothing to park.
    (when (and (derived-mode-p 'agent-shell-viewport-edit-mode)
               (not (string-empty-p (string-trim (buffer-string)))))
      (setq agent-shell-viewport--compose-snapshot
            `((:content . ,(buffer-string))
              (:location . ,(point)))))
    (agent-shell-viewport-view-mode)
    (agent-shell-viewport--initialize
     :prompt (map-elt current :prompt)
     :response (map-elt current :response))
    (goto-char (point-min))
    (agent-shell-viewport--recenter)
    current))

(defun agent-shell-viewport-refresh ()
  "Refresh viewport buffer content with current item from shell."
  (declare (modes agent-shell-viewport-view-mode
                  agent-shell-viewport-edit-mode))
  (interactive)
  (agent-shell-viewport--ensure-buffer)
  (when-let* ((viewport-buffer (current-buffer))
              (current (agent-shell-interaction-at-point)))
    (agent-shell-viewport--initialize
     :prompt (map-elt current :prompt)
     :response (map-elt current :response))
    (goto-char (point-min))
    (agent-shell-viewport--recenter)
    current))

(cl-defun agent-shell-viewport--showing-latest-p (&key viewport-buffer)
  "Return non-nil when VIEWPORT-BUFFER is showing the latest interaction."
  (when-let* ((viewport-buffer (or viewport-buffer (current-buffer)))
              (position (with-current-buffer viewport-buffer
                          (agent-shell-viewport--position))))
    (= (map-elt position :current)
       (map-elt position :total))))

(defun agent-shell-viewport-next-item (&optional leave-table)
  "Go to next item.

Could be a prompt, an expandable item, a displayed image, a rendered
link, a source block, a blockquote, or a rendered markdown table.  A
table is entered at its first cell, then walked one cell (and one link
inside a cell) at a time, moving on to the item after it once past its
last one.  If at point-max, attempt to switch to next interaction.

With prefix LEAVE-TABLE, carry on from the end of the table point is
in, landing on the item after it rather than on its next cell."
  (declare (modes agent-shell-viewport-view-mode))
  (interactive "P")
  (unless (derived-mode-p 'agent-shell-viewport-view-mode)
    (error "Not in a viewport buffer"))
  ;; Leaving the table point is in — navigate on from its end, where its
  ;; own cells and their links are behind the search.
  (when-let* ((leave-table)
              (table (agent-shell-markdown-table-at (point))))
    (goto-char (map-elt table :end)))
  (let* ((current-pos (point))
         (prompt-start (agent-shell-viewport--prompt-start))
         (response-start (agent-shell-viewport--response-start))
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
         ;; Filter positions to only those after current position
         (candidates (seq-filter (lambda (position)
                                   (> position current-pos))
                                 (seq-map (lambda (position)
                                            (agent-shell-markdown-table--entry-position
                                             :position position :from current-pos))
                                          (delq nil (list prompt-start
                                                          response-start
                                                          block-pos
                                                          button-pos
                                                          field-pos
                                                          image-pos
                                                          link-pos
                                                          source-block-pos
                                                          blockquote-pos
                                                          table-pos)))))
         (next-pos (if candidates
                       (seq-min candidates)
                     ;; No more items, try point-max if not already there
                     (when (< current-pos (point-max))
                       (point-max)))))
    (if next-pos
        (progn
          (deactivate-mark)
          (goto-char next-pos)
          (agent-shell-viewport--recenter))
      ;; At point-max with no more items, try next interaction
      (condition-case nil
          (agent-shell-viewport-next-page)
        (error
         ;; At the end of all interactions, stay at point-max
         nil)))))

(defun agent-shell-viewport-previous-item (&optional leave-table)
  "Go to previous item.

Could be a prompt, an expandable item, a displayed image, a rendered
link, a source block, a blockquote, or a rendered markdown table.  A
table above is entered at its first cell, so navigating again from
there leaves it for the item above it.  If at the first item, attempt
to switch to previous interaction.

With prefix LEAVE-TABLE, carry on from the start of the table point is
in, as `agent-shell-viewport-next-item' does from its end."
  (declare (modes agent-shell-viewport-view-mode))
  (interactive "P")
  (unless (derived-mode-p 'agent-shell-viewport-view-mode)
    (error "Not in a viewport buffer"))
  ;; Leaving the table point is in — navigate on from its start, where
  ;; its own cells and their links are behind the search.
  (when-let* ((leave-table)
              (table (agent-shell-markdown-table-at (point))))
    (goto-char (map-elt table :start)))
  (let* ((current-pos (point))
         (prompt-start (agent-shell-viewport--prompt-start))
         (response-start (agent-shell-viewport--response-start))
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
         ;; Filter positions to only those before current position
         (candidates (seq-filter (lambda (position)
                                   (< position current-pos))
                                 (seq-map (lambda (position)
                                            (agent-shell-markdown-table--entry-position
                                             :position position :from current-pos))
                                          (delq nil (list prompt-start
                                                          response-start
                                                          block-pos
                                                          button-pos
                                                          field-pos
                                                          image-pos
                                                          link-pos
                                                          source-block-pos
                                                          blockquote-pos
                                                          table-pos)))))
         (next-pos (when candidates
                     (seq-max candidates))))
    (if next-pos
        (progn
          (deactivate-mark)
          (goto-char next-pos)
          (agent-shell-viewport--recenter))
      ;; No more items before current position, try previous interaction
      (condition-case nil
          ;; Switch to previous page and stop at point-max (call next-interaction directly)
          (agent-shell-viewport-next-page :backwards t)
        (error
         ;; At the beginning of all interactions, stay at first item
         (when prompt-start
           (goto-char prompt-start)
           (agent-shell-viewport--recenter)))))))

(defconst agent-shell-viewport--suffix " [viewport]"
  "Suffix appended to shell buffer name to create viewport buffer name.")

(cl-defun agent-shell-viewport--buffer (&key shell-buffer existing-only)
  "Get the viewport buffer associated with a SHELL-BUFFER.

With EXISTING-ONLY, only return existing buffers without creating."
  (when-let* ((shell-buffer (or shell-buffer
                                (agent-shell--shell-buffer))))
    (with-current-buffer shell-buffer
      (let* ((viewport-buffer-name (concat (buffer-name (get-buffer shell-buffer))
                                           agent-shell-viewport--suffix))
             (viewport-buffer (get-buffer viewport-buffer-name)))
        (if viewport-buffer
            viewport-buffer
          (if existing-only
              nil
            (with-current-buffer (get-buffer-create viewport-buffer-name)
              (agent-shell-viewport-edit-mode)
              (current-buffer))))))))

(defun agent-shell-viewport--follow-shell-rename (old-shell-name new-shell-name)
  "Rename the viewport paired with OLD-SHELL-NAME to pair with NEW-SHELL-NAME.

Viewports pair with their shell by name (see `agent-shell-viewport--buffer'),
so a renamed shell must carry its viewport along.  Does nothing when the
shell has no viewport.

For example, renaming shell \"Claude @ proj: Fix tests\" to \"work\"
renames its viewport from \"Claude @ proj: Fix tests [viewport]\" to
\"work [viewport]\"."
  (when-let* ((viewport-buffer (get-buffer (concat old-shell-name
                                                   agent-shell-viewport--suffix))))
    (with-current-buffer viewport-buffer
      (rename-buffer (concat new-shell-name agent-shell-viewport--suffix) t))))

(defun agent-shell-viewport--make-viewport-rename-handler (viewport-buffer)
  "Return a `buffer-list-update-hook' function renaming VIEWPORT-BUFFER's shell.

The counterpart of `agent-shell-viewport--follow-shell-rename':
renaming VIEWPORT-BUFFER renames its shell to match, keeping the pair.
The viewport suffix is restored if dropped.  Add it to VIEWPORT-BUFFER's
local hook, which runs with VIEWPORT-BUFFER current (as `rename-buffer'
does with the renamed buffer).

For example, renaming viewport \"proj [viewport]\" to either \"work\"
or \"work [viewport]\" renames shell \"proj\" to \"work\" and leaves
the viewport as \"work [viewport]\"."
  (let ((viewport-name (buffer-name viewport-buffer)))
    (lambda ()
      (when-let* ((new-viewport-name (buffer-name viewport-buffer))
                  ((not (equal new-viewport-name viewport-name))))
        (let ((old-viewport-name viewport-name))
          (setq viewport-name new-viewport-name)
          ;; A shell renamed first has already renamed this viewport (see
          ;; `agent-shell-viewport--follow-shell-rename'), so the
          ;; shell's old name no longer resolves and there's nothing to do.
          (when-let* (((string-suffix-p agent-shell-viewport--suffix old-viewport-name))
                      (shell-buffer (get-buffer (string-remove-suffix
                                                 agent-shell-viewport--suffix
                                                 old-viewport-name)))
                      ((provided-mode-derived-p
                        (buffer-local-value 'major-mode shell-buffer)
                        'agent-shell-mode)))
            ;; Restore a dropped suffix first, so the shell can take the
            ;; name.  Names are recorded before each rename, making the
            ;; renames' own hook runs no-ops.
            (unless (string-suffix-p agent-shell-viewport--suffix viewport-name)
              (setq viewport-name (generate-new-buffer-name
                                   (concat viewport-name agent-shell-viewport--suffix)))
              (rename-buffer viewport-name))
            (with-current-buffer shell-buffer
              (rename-buffer (string-remove-suffix agent-shell-viewport--suffix
                                                   new-viewport-name)
                             t))
            ;; The shell may have taken a unique variant (for example,
            ;; "work<2>"), so follow it.
            (unless (equal viewport-name (concat (buffer-name shell-buffer)
                                                 agent-shell-viewport--suffix))
              (setq viewport-name (generate-new-buffer-name
                                   (concat (buffer-name shell-buffer)
                                           agent-shell-viewport--suffix)))
              (rename-buffer viewport-name))))))))

(cl-defun agent-shell-viewport--enter-compose-page (&key quoted-text)
  "Switch from a history page to the compose page.

QUOTED-TEXT, when non-nil, is inserted as a block quote as part of the
draft -- used when replying to a selected region or a whole response.
Called with no QUOTED-TEXT by a plain `agent-shell-viewport-reply'.

Point lands after QUOTED-TEXT when given, else at the parked draft's
point (recentered), else at the end.  Callers that append, like
`agent-shell-viewport-reply-1', must move to the end themselves.

Remembers the page being left so a later `agent-shell-viewport-previous-page'
can return to it."
  (when-let* ((pos (agent-shell-viewport--position :force-refresh t)))
    (setf (alist-get (map-elt pos :current) agent-shell-viewport--page-points)
          (point))
    (setq agent-shell-viewport--page-cursor
          `((:index . ,(map-elt pos :current))
            (:point . ,(point)))))
  (with-current-buffer (agent-shell-viewport--shell-buffer)
    (goto-char (point-max)))
  (let ((snapshot agent-shell-viewport--compose-snapshot))
    (agent-shell-viewport-edit-mode)
    (agent-shell-viewport--initialize)
    ;; A reply names no disposition.  Written, as
    ;; `agent-shell-viewport--show-buffer' writes it, so an earlier
    ;; command's choice does not carry over.
    (setq agent-shell-viewport--compose-disposition nil)
    (when snapshot
      (insert (map-elt snapshot :content))
      (setq agent-shell-viewport--compose-snapshot nil))
    (if quoted-text
        ;; Inserted text wins over the parked point: leave point after it.
        (progn
          (goto-char (point-max))
          (insert (if snapshot "\n\n" "")
                  (agent-shell--block-quote quoted-text) "\n\n"))
      (goto-char (if snapshot
                     (map-elt snapshot :location)
                   (point-max))))
    (agent-shell-viewport--recenter)))

(defun agent-shell-viewport-reply (&optional other-style)
  "Reply as a follow-up to the selected text, or to the page.

Composes on the compose page or appends to the parked draft from the
minibuffer, following `agent-shell-viewport-reply-style'.  With a
prefix argument OTHER-STYLE, replies the other way, which with the
minibuffer style is how the compose page opens on the draft."
  (declare (modes agent-shell-viewport-view-mode))
  (interactive "P")
  (if (agent-shell-viewport--reply-in-minibuffer-p other-style)
      (progn
        (unless (derived-mode-p 'agent-shell-viewport-view-mode)
          (user-error "Not in a shell viewport buffer"))
        (let ((region (map-elt (agent-shell--get-region :deactivate t) :content)))
          (agent-shell-viewport--reply-to-draft
           :quoted-text (when region (string-trim region)))))
    (agent-shell-viewport--compose-reply)))

(defun agent-shell-viewport--reply-in-minibuffer-p (other-style)
  "Return non-nil when a reply goes through the minibuffer.
OTHER-STYLE non-nil picks the style `agent-shell-viewport-reply-style'
does not name."
  (xor other-style (eq agent-shell-viewport-reply-style 'minibuffer)))

(defun agent-shell-viewport--compose-reply ()
  "Switch to the compose page, quoting the selected text, if any."
  (unless (derived-mode-p 'agent-shell-viewport-view-mode)
    (user-error "Not in a shell viewport buffer"))
  (let ((region (map-elt (agent-shell--get-region :deactivate t) :content)))
    (agent-shell-viewport--enter-compose-page
     :quoted-text (when region (string-trim region)))))

(defvar agent-shell-viewport--reply-preview-lines 4
  "Most lines of quoted text previewed above a minibuffer reply.")

(defvar agent-shell-viewport--reply-preview-reserved-rows 4
  "Minibuffer rows a minibuffer reply keeps clear of the preview.
Room for the prompt, the label `agent-shell-chat-mode' puts above it,
and a line of input.")

(defun agent-shell-viewport--reply-preview (text width rows)
  "Return a preview of quoted TEXT, cut to fit WIDTH columns and ROWS.

Opens with a caption line and keeps to
`agent-shell-viewport--reply-preview-lines' lines of TEXT, indented
under the caption, with a final \"…\" line when TEXT has more.  Ends
with a newline, so the prompt starts on a line of its own.  Returns nil
when ROWS leaves no room for a line of TEXT.  For example, with 2 lines:

  Replying to:
    one
    two
    …

The caption keeps the first row plain ASCII.  A glyph rising above the
font's ascent grows the first row of a window past the height the
minibuffer is sized for, and a preview taller than the minibuffer can
grow overflows it.  Either way redisplay can only scroll past the whole
preview, an overlay string at one position, to point, hiding the prompt
and the input."
  (let* ((lines (split-string text "\n"))
         (fits (min agent-shell-viewport--reply-preview-lines (1- rows)))
         (shown (if (length> lines fits)
                    (append (seq-take lines (min agent-shell-viewport--reply-preview-lines
                                                 (- rows 2)))
                            '("…"))
                  lines)))
    (when (length> shown (if (length> lines fits) 1 0))
      (concat (propertize "Replying to:\n" 'face 'shadow)
              (mapconcat (lambda (line)
                           (propertize (concat "  " (truncate-string-to-width
                                                     line (- width 2) nil nil "…"))
                                       'face 'agent-shell-markdown-blockquote))
                         shown "\n")
              "\n"))))

(defun agent-shell-viewport--max-minibuffer-rows ()
  "Return how many rows the current minibuffer window can grow to."
  (if (floatp max-mini-window-height)
      (floor (* max-mini-window-height (frame-height)))
    max-mini-window-height))

(defun agent-shell-viewport--show-reply-preview (text)
  "Preview TEXT above the prompt of the current minibuffer.
Shows nothing when the minibuffer has no room for it."
  (when-let* ((preview (agent-shell-viewport--reply-preview
                        text (window-max-chars-per-line)
                        (- (agent-shell-viewport--max-minibuffer-rows)
                           agent-shell-viewport--reply-preview-reserved-rows))))
    ;; An after-string, not a before-string: at one position, after-strings
    ;; display ahead of other overlays' before-strings, such as the label
    ;; `agent-shell-chat-mode' puts over the prompt, whereas before-strings
    ;; of equal priority come in no set order (see `compare_overlay_entries'
    ;; in xdisp.c).
    (overlay-put (make-overlay (point-min) (point-min)) 'after-string preview)))

(defvar agent-shell-viewport--reply-send nil
  "How the minibuffer reply being read asked to send the draft.

\\<agent-shell-viewport-edit-mode-map>nil to only add the reply to the draft, `default' to send it as
\\[agent-shell-viewport-compose-send] does on the compose page, or
`override' as \\[agent-shell-viewport-compose-send-override] does.")

(defun agent-shell-viewport-reply-send ()
  "Add the minibuffer reply to the draft and send the draft."
  (interactive)
  (setq agent-shell-viewport--reply-send 'default)
  (exit-minibuffer))

(defun agent-shell-viewport-reply-send-override ()
  "Add the minibuffer reply to the draft and send it through the override route.

See `agent-shell-viewport-compose-send-override'."
  (interactive)
  (setq agent-shell-viewport--reply-send 'override)
  (exit-minibuffer))

(defvar agent-shell-viewport-reply-minibuffer-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'agent-shell-viewport-reply-send)
    (define-key map (kbd "M-RET") #'agent-shell-viewport-reply-send-override)
    (define-key map (kbd "M-<return>") #'agent-shell-viewport-reply-send-override)
    map)
  "Keymap added while reading a minibuffer reply from the viewport.

RET only adds the reply to the draft; these keys send the draft too,
bound as the compose page binds its send commands.")

(cl-defun agent-shell-viewport--reply-to-draft (&key quoted-text)
  "Read a reply from the minibuffer and append it to the parked draft.

QUOTED-TEXT, when non-nil, goes in as a block quote ahead of the reply.
The draft is what `agent-shell-viewport--compose-snapshot' parks, so the
compose page opens on it, with point at its end.  Quitting, or an empty
reply with no QUOTED-TEXT, leaves the draft alone.

While reading, QUOTED-TEXT is previewed above the prompt (see
`agent-shell-viewport--reply-preview'), and the keys in
`agent-shell-viewport-reply-minibuffer-map' send the draft, reply
included, from the compose page."
  (let* ((agent-shell-viewport--reply-send nil)
         (reply (string-trim
                 (minibuffer-with-setup-hook
                     (lambda ()
                       (use-local-map (make-composed-keymap
                                       agent-shell-viewport-reply-minibuffer-map
                                       (current-local-map)))
                       (when (and quoted-text (not (string-empty-p quoted-text)))
                         (agent-shell-viewport--show-reply-preview quoted-text)))
                   (with-current-buffer (agent-shell-viewport--shell-buffer)
                     (agent-shell--prompt-queue-read)))))
         (addition (string-join
                    (delq nil (list (when quoted-text
                                      (agent-shell--block-quote quoted-text))
                                    (unless (string-empty-p reply) reply)))
                    "\n\n")))
    (unless (string-empty-p addition)
      (let ((content (if-let* ((draft (map-elt agent-shell-viewport--compose-snapshot
                                               :content)))
                         (concat draft "\n\n" addition)
                       addition)))
        (setq agent-shell-viewport--compose-snapshot
              `((:content . ,content)
                (:location . ,(1+ (length content)))))
        (unless agent-shell-viewport--reply-send
          (agent-shell--echo "Reply added to draft"))))
    (when agent-shell-viewport--reply-send
      (unless agent-shell-viewport--compose-snapshot
        (user-error "Nothing to send"))
      ;; Sent from the compose page, as `agent-shell-viewport-reply-yes'
      ;; does, so the draft takes whichever route that page would.
      (agent-shell-viewport--enter-compose-page)
      (goto-char (point-max))
      (if (eq agent-shell-viewport--reply-send 'override)
          (agent-shell-viewport-compose-send-override)
        (agent-shell-viewport-compose-send)))))

(defun agent-shell-viewport-quote-reply (&optional other-style)
  "Reply with the agent's messages block-quoted.

Falls back to the entire response when it holds no agent message.
Follows `agent-shell-viewport-reply-style', or with a prefix argument
OTHER-STYLE, the other style (see `agent-shell-viewport-reply')."
  (declare (modes agent-shell-viewport-view-mode))
  (interactive "P")
  (unless (derived-mode-p 'agent-shell-viewport-view-mode)
    (user-error "Not in a shell viewport buffer"))
  (let ((response (or (agent-shell-viewport--response-messages)
                      (agent-shell-viewport--response)
                      "")))
    (if (agent-shell-viewport--reply-in-minibuffer-p other-style)
        (agent-shell-viewport--reply-to-draft
         :quoted-text (string-trim (substring-no-properties response)))
      (agent-shell-viewport--enter-compose-page
       :quoted-text (string-trim (substring-no-properties response))))))

(defun agent-shell-viewport-reply-yes ()
  "Reply with \"yes\" and send immediately."
  (declare (modes agent-shell-viewport-view-mode))
  (interactive)
  (when (agent-shell-viewport--busy-p)
    (user-error "Busy, please wait"))
  (agent-shell-viewport--compose-reply)
  (goto-char (point-max))
  (insert "yes")
  (agent-shell-viewport-compose-send))

(defun agent-shell-viewport-reply-1 ()
  "Reply with \"1\" and send immediately."
  (declare (modes agent-shell-viewport-view-mode))
  (interactive)
  (when (agent-shell-viewport--busy-p)
    (user-error "Busy, please wait"))
  (agent-shell-viewport--compose-reply)
  (goto-char (point-max))
  (insert "1")
  (agent-shell-viewport-compose-send))

(defun agent-shell-viewport-reply-2 ()
  "Reply with \"2\" and send immediately."
  (declare (modes agent-shell-viewport-view-mode))
  (interactive)
  (when (agent-shell-viewport--busy-p)
    (user-error "Busy, please wait"))
  (agent-shell-viewport--compose-reply)
  (goto-char (point-max))
  (insert "2")
  (agent-shell-viewport-compose-send))

(defun agent-shell-viewport-reply-3 ()
  "Reply with \"3\" and send immediately."
  (declare (modes agent-shell-viewport-view-mode))
  (interactive)
  (when (agent-shell-viewport--busy-p)
    (user-error "Busy, please wait"))
  (agent-shell-viewport--compose-reply)
  (goto-char (point-max))
  (insert "3")
  (agent-shell-viewport-compose-send))

(defun agent-shell-viewport-reply-4 ()
  "Reply with \"4\" and send immediately."
  (declare (modes agent-shell-viewport-view-mode))
  (interactive)
  (when (agent-shell-viewport--busy-p)
    (user-error "Busy, please wait"))
  (agent-shell-viewport--compose-reply)
  (goto-char (point-max))
  (insert "4")
  (agent-shell-viewport-compose-send))

(defun agent-shell-viewport-reply-5 ()
  "Reply with \"5\" and send immediately."
  (declare (modes agent-shell-viewport-view-mode))
  (interactive)
  (when (agent-shell-viewport--busy-p)
    (user-error "Busy, please wait"))
  (agent-shell-viewport--compose-reply)
  (goto-char (point-max))
  (insert "5")
  (agent-shell-viewport-compose-send))

(defun agent-shell-viewport-reply-6 ()
  "Reply with \"6\" and send immediately."
  (declare (modes agent-shell-viewport-view-mode))
  (interactive)
  (when (agent-shell-viewport--busy-p)
    (user-error "Busy, please wait"))
  (agent-shell-viewport--compose-reply)
  (goto-char (point-max))
  (insert "6")
  (agent-shell-viewport-compose-send))

(defun agent-shell-viewport-reply-7 ()
  "Reply with \"7\" and send immediately."
  (declare (modes agent-shell-viewport-view-mode))
  (interactive)
  (when (agent-shell-viewport--busy-p)
    (user-error "Busy, please wait"))
  (agent-shell-viewport--compose-reply)
  (goto-char (point-max))
  (insert "7")
  (agent-shell-viewport-compose-send))

(defun agent-shell-viewport-reply-8 ()
  "Reply with \"8\" and send immediately."
  (declare (modes agent-shell-viewport-view-mode))
  (interactive)
  (when (agent-shell-viewport--busy-p)
    (user-error "Busy, please wait"))
  (agent-shell-viewport--compose-reply)
  (goto-char (point-max))
  (insert "8")
  (agent-shell-viewport-compose-send))

(defun agent-shell-viewport-reply-9 ()
  "Reply with \"9\" and send immediately."
  (declare (modes agent-shell-viewport-view-mode))
  (interactive)
  (when (agent-shell-viewport--busy-p)
    (user-error "Busy, please wait"))
  (agent-shell-viewport--compose-reply)
  (goto-char (point-max))
  (insert "9")
  (agent-shell-viewport-compose-send))

(defun agent-shell-viewport-reply-more ()
  "Reply with \"more\" and send immediately."
  (declare (modes agent-shell-viewport-view-mode))
  (interactive)
  (when (agent-shell-viewport--busy-p)
    (user-error "Busy, please wait"))
  (agent-shell-viewport--compose-reply)
  (goto-char (point-max))
  (insert "more")
  (agent-shell-viewport-compose-send))

(defun agent-shell-viewport-reply-again ()
  "Reply with \"again\" and send immediately."
  (declare (modes agent-shell-viewport-view-mode))
  (interactive)
  (when (agent-shell-viewport--busy-p)
    (user-error "Busy, please wait"))
  (agent-shell-viewport--compose-reply)
  (goto-char (point-max))
  (insert "again")
  (agent-shell-viewport-compose-send))

(defun agent-shell-viewport-reply-continue ()
  "Reply with \"continue\" and send immediately."
  (declare (modes agent-shell-viewport-view-mode))
  (interactive)
  (when (agent-shell-viewport--busy-p)
    (user-error "Busy, please wait"))
  (agent-shell-viewport--compose-reply)
  (goto-char (point-max))
  (insert "continue")
  (agent-shell-viewport-compose-send))

(defun agent-shell-viewport-previous-page (&optional n restore-point)
  "Go back one page.

From a history page, shows the preceding interaction.  From the compose
page, returns to the page last read (or the newest page, when none was
recorded), snapshotting the draft first.

N (default 1) is how many interactions to move back; a prefix argument
supplies it.  From the compose page, the return counts as the first of
them.  A negative N moves forward instead, though never into compose.

With RESTORE-POINT, as when called interactively, a history page shown
again lands where it was last read."
  (declare (modes agent-shell-viewport-view-mode
                  agent-shell-viewport-edit-mode))
  (interactive (list (prefix-numeric-value current-prefix-arg) t))
  (agent-shell-viewport--ensure-buffer)
  (if (derived-mode-p 'agent-shell-viewport-edit-mode)
      (agent-shell-viewport--leave-compose-page n)
    (agent-shell-viewport-next-page :backwards t :start-at-top t :n n
                                    :restore-point restore-point)))

(cl-defun agent-shell-viewport-next-page (&key backwards start-at-top n
                                               restore-point)
  "Show next interaction (request / response).

If BACKWARDS is non-nil, go to previous interaction.
If START-AT-TOP is non-nil, position at point-min regardless of direction.
N (default 1) is how many interactions to move; a prefix argument
supplies it.  A negative N moves the other way, and a zero N does
nothing.  A jump past either end stops on the first or last page.
With RESTORE-POINT, as when called interactively, the page shown lands
where it was last read, when it was read before.

Paging never enters the compose page: a repeated key or a count that
overshoots would otherwise land in the draft and type into it.  Use
`agent-shell-viewport-reply' to compose."
  (declare (modes agent-shell-viewport-view-mode
                  agent-shell-viewport-edit-mode))
  (interactive (list :n (prefix-numeric-value current-prefix-arg)
                     :restore-point t))
  (agent-shell-viewport--ensure-buffer)
  (when (derived-mode-p 'agent-shell-viewport-edit-mode)
    (user-error "No next page"))
  (setq n (or n 1))
  (when (zerop n)
    (cl-return-from agent-shell-viewport-next-page))
  (when (< n 0)
    (setq backwards (not backwards))
    (setq n (- n)))
  (let ((pos (agent-shell-viewport--position :force-refresh t)))
    (unless pos
      (user-error "No history"))
    (let ((current (map-elt pos :current))
          (total (map-elt pos :total)))
      (cond
       ((and (not backwards) (= current total))
        (user-error "Last page"))
       ((and backwards (= current 1))
        (user-error "First page"))
       (t
        (setf (alist-get current agent-shell-viewport--page-points) (point))
        (agent-shell-viewport--show-page
         (max 1 (min total (+ current (if backwards (- n) n))))
         :at-end (and backwards (not start-at-top))
         :restore-point restore-point))))))

(cl-defun agent-shell-viewport--show-page (index &key at-end restore-point)
  "Show history page INDEX, counted from the oldest page.

Point goes to the start of the page, or its end with AT-END.  With
RESTORE-POINT, it goes instead to the point last read on the page, if
recorded in `agent-shell-viewport--page-points' and still within the
page.  Records INDEX as the page cursor and returns the shown
\(PROMPT . RESPONSE)."
  (let ((next (with-current-buffer (agent-shell-viewport--shell-buffer)
                ;; Index-based, rather than a relative
                ;; comint-previous-prompt/next-prompt step, so a tool
                ;; result that echoes the prompt string inside a response
                ;; is never mistaken for a real prompt (comint-prompt-regexp
                ;; is unanchored).  A page is a turn: a steered prompt and
                ;; its answer read on inside the page of the turn they
                ;; joined (see `agent-shell--turns').
                (let ((turn (agent-shell--turn-at-index index)))
                  (unless turn
                    (error "Page %d not found" index))
                  (goto-char (map-elt turn :position))
                  (cons (map-elt turn :prompt)
                        (map-elt turn :response))))))
    (agent-shell-viewport--initialize
     :prompt (car next) :response (cdr next))
    (goto-char
     (let ((remembered (and restore-point
                            (alist-get index agent-shell-viewport--page-points))))
       (cond
        ((and remembered (<= (point-min) remembered (point-max))) remembered)
        (at-end (point-max))
        (t (point-min)))))
    (agent-shell-viewport--recenter)
    (setq agent-shell-viewport--page-cursor
          `((:index . ,index)
            (:point . ,(point))))
    next))

(defun agent-shell-viewport-set-session-model ()
  "Set session model."
  (declare (modes agent-shell-viewport-view-mode
                  agent-shell-viewport-edit-mode))
  (interactive)
  (agent-shell-viewport--ensure-buffer)
  (let* ((shell-buffer (or (agent-shell--current-shell)
                           (user-error "Not in an agent-shell buffer")))
         (viewport-buffer (agent-shell-viewport--buffer
                           :shell-buffer shell-buffer
                           :existing-only t)))
    (with-current-buffer shell-buffer
      (agent-shell-set-session-model
       (lambda ()
         (with-current-buffer viewport-buffer
           (agent-shell-viewport--update-header)))))))

(defun agent-shell-viewport-set-session-mode ()
  "Set session mode."
  (declare (modes agent-shell-viewport-view-mode
                  agent-shell-viewport-edit-mode))
  (interactive)
  (agent-shell-viewport--ensure-buffer)
  (let* ((shell-buffer (or (agent-shell--current-shell)
                           (user-error "Not in an agent-shell buffer")))
         (viewport-buffer (agent-shell-viewport--buffer
                           :shell-buffer shell-buffer
                           :existing-only t)))
    (with-current-buffer shell-buffer
      (agent-shell-set-session-mode
       (lambda ()
         (when viewport-buffer
           (with-current-buffer viewport-buffer
             (agent-shell-viewport--update-header))))))))

(defun agent-shell-viewport-set-session-thought-level ()
  "Set thought level (reasoning effort) for the current session."
  (declare (modes agent-shell-viewport-view-mode
                  agent-shell-viewport-edit-mode))
  (interactive)
  (agent-shell-viewport--ensure-buffer)
  (let* ((shell-buffer (or (agent-shell--current-shell)
                           (user-error "Not in an agent-shell buffer")))
         (viewport-buffer (agent-shell-viewport--buffer
                          :shell-buffer shell-buffer
                          :existing-only t)))
    (with-current-buffer shell-buffer
      (agent-shell-set-session-thought-level
       (lambda ()
         (when viewport-buffer
           (with-current-buffer viewport-buffer
             (agent-shell-viewport--update-header))))))))

(defun agent-shell-viewport-set-session-config-option ()
  "Set a session config option."
  (declare (modes agent-shell-viewport-view-mode
                  agent-shell-viewport-edit-mode))
  (interactive)
  (agent-shell-viewport--ensure-buffer)
  (let* ((shell-buffer (or (agent-shell--current-shell)
                           (user-error "Not in an agent-shell buffer")))
         (viewport-buffer (agent-shell-viewport--buffer
                           :shell-buffer shell-buffer
                           :existing-only t)))
    (with-current-buffer shell-buffer
      (agent-shell-set-session-config-option
       (lambda ()
         (when viewport-buffer
           (with-current-buffer viewport-buffer
             (agent-shell-viewport--update-header))))))))

(defun agent-shell-viewport-cycle-session-mode ()
  "Cycle through available session modes."
  (declare (modes agent-shell-viewport-view-mode
                  agent-shell-viewport-edit-mode))
  (interactive)
  (agent-shell-viewport--ensure-buffer)
  (let* ((shell-buffer (or (agent-shell--current-shell)
                           (user-error "Not in an agent-shell buffer")))
         (viewport-buffer (agent-shell-viewport--buffer
                           :shell-buffer shell-buffer
                           :existing-only t)))
    (with-current-buffer shell-buffer
      (agent-shell-cycle-session-mode
       (lambda ()
         (when viewport-buffer
           (with-current-buffer viewport-buffer
             (agent-shell-viewport--update-header))))))))

(defun agent-shell-viewport-view-traffic ()
  "View agent shell traffic buffer."
  (declare (modes agent-shell-viewport-view-mode
                  agent-shell-viewport-edit-mode))
  (interactive)
  (agent-shell-viewport--ensure-buffer)
  (let ((shell-buffer (or (agent-shell--current-shell)
                          (user-error "Not in an agent-shell buffer"))))
    (with-current-buffer shell-buffer
      (agent-shell-view-traffic))))

(defun agent-shell-viewport-save-traffic ()
  "Save agent shell traffic to a .traffic file and reveal it in `dired'."
  (declare (modes agent-shell-viewport-view-mode
                  agent-shell-viewport-edit-mode))
  (interactive)
  (agent-shell-viewport--ensure-buffer)
  (let ((shell-buffer (or (agent-shell--current-shell)
                          (user-error "Not in an agent-shell buffer"))))
    (with-current-buffer shell-buffer
      (agent-shell-save-traffic))))

(defun agent-shell-viewport-view-acp-logs ()
  "View agent shell ACP logs buffer."
  (declare (modes agent-shell-viewport-view-mode
                  agent-shell-viewport-edit-mode))
  (interactive)
  (agent-shell-viewport--ensure-buffer)
  (let ((shell-buffer (or (agent-shell--current-shell)
                          (user-error "Not in an agent-shell buffer"))))
    (with-current-buffer shell-buffer
      (agent-shell-view-acp-logs))))

;; The viewport queueing commands were renamed to the
;; `agent-shell-viewport-prompt-queue' namespace.  A package upgrade
;; reloads this file into a running session without unbinding the old
;; names, leaving them bound to stale definitions.  Unbind them so they
;; no longer show up in `M-x' or run outdated code.
;; TODO: Remove after 2026-08-28.
(dolist (command '(agent-shell-viewport-queue-request
                   agent-shell-viewport-resume-pending-requests
                   agent-shell-viewport-remove-pending-request))
  (fmakunbound command))

(defun agent-shell-viewport-prompt-queue ()
  "Queue or immediately send a prompt depending on shell busy state."
  (declare (modes agent-shell-viewport-view-mode
                  agent-shell-viewport-edit-mode))
  (interactive)
  (agent-shell-viewport--ensure-buffer)
  (let ((shell-buffer (or (agent-shell--current-shell)
                          (user-error "Not in an agent-shell buffer"))))
    (with-current-buffer shell-buffer
      (call-interactively #'agent-shell-prompt-queue))))

(defun agent-shell-viewport-prompt-queue-resume ()
  "Resume processing pending prompts in the queue."
  (declare (modes agent-shell-viewport-view-mode
                  agent-shell-viewport-edit-mode))
  (interactive)
  (agent-shell-viewport--ensure-buffer)
  (let ((shell-buffer (or (agent-shell--current-shell)
                          (user-error "Not in an agent-shell buffer"))))
    (with-current-buffer shell-buffer
      (agent-shell-prompt-queue-resume))))

(defun agent-shell-viewport-prompt-queue-remove ()
  "Remove pending prompts."
  (declare (modes agent-shell-viewport-view-mode
                  agent-shell-viewport-edit-mode))
  (interactive)
  (agent-shell-viewport--ensure-buffer)
  (let ((shell-buffer (or (agent-shell--current-shell)
                          (user-error "Not in an agent-shell buffer"))))
    (with-current-buffer shell-buffer
      (call-interactively #'agent-shell-prompt-queue-remove))))

(defun agent-shell-viewport-prompt-queue-edit ()
  "Edit a pending prompt in the queue."
  (declare (modes agent-shell-viewport-view-mode
                  agent-shell-viewport-edit-mode))
  (interactive)
  (agent-shell-viewport--ensure-buffer)
  (let ((shell-buffer (or (agent-shell--current-shell)
                          (user-error "Not in an agent-shell buffer"))))
    (with-current-buffer shell-buffer
      (call-interactively #'agent-shell-prompt-queue-edit))))

(defun agent-shell-viewport-copy-session-id ()
  "Copy the current session ID to the kill ring."
  (declare (modes agent-shell-viewport-view-mode
                  agent-shell-viewport-edit-mode))
  (interactive)
  (agent-shell-viewport--ensure-buffer)
  (let ((shell-buffer (or (agent-shell--current-shell)
                          (user-error "Not in an agent-shell buffer"))))
    (with-current-buffer shell-buffer
      (agent-shell-copy-session-id))))

(defun agent-shell-viewport-open-transcript ()
  "Open the transcript file for the current `agent-shell' session."
  (declare (modes agent-shell-viewport-view-mode
                  agent-shell-viewport-edit-mode))
  (interactive)
  (agent-shell-viewport--ensure-buffer)
  (let ((shell-buffer (or (agent-shell--current-shell)
                          (user-error "Not in an agent-shell buffer"))))
    (with-current-buffer shell-buffer
      (agent-shell-open-transcript))))

;; Continuously fetching position can get expensive. Cache it.
(defvar-local agent-shell-viewport--position-cache nil
  "Cached position alist with :current and :total.")

(cl-defun agent-shell-viewport--position (&key force-refresh)
  "Return the position in history of the shell buffer.

When FORCE-REFRESH is non-nil, recalculate and update cache."
  (agent-shell-viewport--ensure-buffer)
  (if (and (not force-refresh) agent-shell-viewport--position-cache)
      agent-shell-viewport--position-cache
    (let ((position (when-let* ((shell-buffer (agent-shell-viewport--shell-buffer)))
                      (with-current-buffer shell-buffer
                        ;; In turns, not exchanges: a steered prompt is an
                        ;; exchange of its own in the shell but not a page
                        ;; here (see `agent-shell--turns').
                        (agent-shell--turn-position)))))
      (setq agent-shell-viewport--position-cache position)
      position)))

(cl-defun agent-shell-viewport--busy-p (&key viewport-buffer)
  "Return non-nil if the associated shell buffer is busy.

VIEWPORT-BUFFER is the viewport buffer to check."
  (when-let* ((shell-buffer (agent-shell--shell-buffer
                             :viewport-buffer viewport-buffer
                             :no-error t)))
    (with-current-buffer shell-buffer
      shell-maker--busy)))

(cl-defun agent-shell-viewport--hold-p (&key viewport-buffer)
  "Return non-nil when a composed prompt must not be submitted as a new turn.

VIEWPORT-BUFFER is the viewport buffer to check.

This covers a `shell-maker' turn reported as busy and an untracked turn
started by a steer, whose queue stays paused until the user resumes it.
The second looks idle from here, so submitting on `agent-shell-viewport--busy-p'
alone fires a prompt at a working agent."
  (or (agent-shell-viewport--busy-p :viewport-buffer viewport-buffer)
      (when-let* ((shell-buffer (agent-shell--shell-buffer
                                 :viewport-buffer viewport-buffer
                                 :no-error t)))
        (with-current-buffer shell-buffer
          (agent-shell--prompt-queue-paused-p)))))

(defun agent-shell-viewport--tab-takes-suggestion-p ()
  "Return non-nil when TAB should run `agent-shell-viewport-next-history'.

That is at an empty compose buffer showing the suggestion in gray, and
at a suggestion M-n or TAB inserted, unedited, when another follows it.
Never while in-buffer completion runs: a popup cycles its candidates
with TAB."
  (and (derived-mode-p 'agent-shell-viewport-edit-mode)
       (not completion-in-region-mode)
       (if (= (buffer-size) 0)
           (overlayp agent-shell--prompt-suggestion-overlay)
         (when-let* ((index agent-shell-viewport--at-suggestion)
                     (choices (agent-shell--prompt-suggestion-choices))
                     ((nth (1+ index) choices)))
           (equal (buffer-string) (nth index choices))))))

(defconst agent-shell-viewport--tab-suggestion-binding
  '(menu-item "" agent-shell-viewport-next-history
              :filter (lambda (command)
                        (when (agent-shell-viewport--tab-takes-suggestion-p)
                          command)))
  "TAB binding that takes the suggestion, or else gives way.
When the suggestion does not apply, the filter returns nil and TAB falls
through to the next keymap.")

(defvar agent-shell-viewport--list-edit-overriding-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map agent-shell-list-edit-mode-map)
    ;; A filter's nil does not reach the parent map, so name list
    ;; editing's TAB here instead.
    (define-key map (kbd "TAB")
                '(menu-item "" agent-shell-viewport-next-history
                            :filter (lambda (command)
                                      (if (agent-shell-viewport--tab-takes-suggestion-p)
                                          command
                                        (lookup-key agent-shell-list-edit-mode-map
                                                    (kbd "TAB"))))))
    map)
  "Stands in for `agent-shell-list-edit-mode-map' in compose buffers.
List editing binds TAB, and a minor mode's keys outrank the major
mode's, so TAB reaches the suggestion only through this map.  A
completion popup's keymap is installed later, ahead of this one.")

(defvar agent-shell-viewport-edit-mode-map
  (let ((map (make-sparse-keymap)))
    ;; Takes the suggestion with list editing off; see
    ;; `agent-shell-viewport--list-edit-overriding-map' for when it is on.
    (define-key map (kbd "TAB") agent-shell-viewport--tab-suggestion-binding)
    (define-key map (kbd "C-c C-c") #'agent-shell-viewport-compose-send)
    ;; Both spellings: a GUI frame and a terminal disagree on which arrives.
    (define-key map (kbd "M-RET") #'agent-shell-viewport-compose-send-override)
    (define-key map (kbd "M-<return>") #'agent-shell-viewport-compose-send-override)
    (define-key map (kbd "C-c C-i") #'agent-shell-viewport-compose-steer)
    (define-key map (kbd "C-c C-q") #'agent-shell-viewport-compose-queue)
    (define-key map (kbd "C-c C-p") #'agent-shell-viewport-previous-page)
    (define-key map (kbd "C-c C-k") #'agent-shell-viewport-compose-cancel)
    (define-key map (kbd "C-c C-h") #'agent-shell-viewport-compose-help-menu)
    (define-key map (kbd "C-<tab>") #'agent-shell-viewport-cycle-session-mode)
    (define-key map (kbd "C-c C-m") #'agent-shell-viewport-set-session-mode)
    (define-key map (kbd "C-c C-v") #'agent-shell-viewport-set-session-model)
    (define-key map (kbd "C-c C-t") #'agent-shell-viewport-set-session-thought-level)
    (define-key map (kbd "C-c C-s") #'agent-shell-viewport-set-session-config-option)
    (define-key map (kbd "C-c C-o") #'agent-shell-other-buffer)
    (define-key map (kbd "M-p") #'agent-shell-viewport-previous-history)
    (define-key map (kbd "M-n") #'agent-shell-viewport-next-history)
    (define-key map (kbd "M-r") #'agent-shell-viewport-search-history)
    (define-key map [remap yank] #'agent-shell-yank-dwim)
    map)
  "Keymap for `agent-shell-viewport-edit-mode'.")

(defvar agent-shell-viewport-view-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'agent-shell-viewport-interrupt)
    (define-key map (kbd "TAB") #'agent-shell-viewport-next-item)
    (define-key map (kbd "<backtab>") #'agent-shell-viewport-previous-item)
    (define-key map (kbd "n") #'agent-shell-viewport-next-item)
    (define-key map (kbd "p") #'agent-shell-viewport-previous-item)
    (define-key map (kbd "C-M-u") #'agent-shell-backward-up-item)
    (define-key map (kbd "f") #'agent-shell-viewport-next-page)
    (define-key map (kbd "b") #'agent-shell-viewport-previous-page)
    (define-key map (kbd "r") #'agent-shell-viewport-reply)
    (define-key map (kbd "R") #'agent-shell-viewport-quote-reply)
    (define-key map (kbd "M-r") #'agent-shell-viewport-search-history)
    (define-key map (kbd "y") #'agent-shell-viewport-reply-yes)
    (define-key map (kbd "1") #'agent-shell-viewport-reply-1)
    (define-key map (kbd "2") #'agent-shell-viewport-reply-2)
    (define-key map (kbd "3") #'agent-shell-viewport-reply-3)
    (define-key map (kbd "4") #'agent-shell-viewport-reply-4)
    (define-key map (kbd "5") #'agent-shell-viewport-reply-5)
    (define-key map (kbd "6") #'agent-shell-viewport-reply-6)
    (define-key map (kbd "7") #'agent-shell-viewport-reply-7)
    (define-key map (kbd "8") #'agent-shell-viewport-reply-8)
    (define-key map (kbd "9") #'agent-shell-viewport-reply-9)
    (define-key map (kbd "+") #'agent-shell-markdown-image-scale-increase)
    (define-key map (kbd "-") #'agent-shell-markdown-image-scale-decrease)
    (define-key map (kbd "0") #'agent-shell-markdown-image-scale-reset)
    (define-key map (kbd "q") #'bury-buffer)
    (define-key map [remap kill-ring-save] #'agent-shell-copy-dwim)
    (define-key map (kbd "C-<tab>") #'agent-shell-viewport-cycle-session-mode)
    (define-key map (kbd "v") #'agent-shell-viewport-set-session-model)
    (define-key map (kbd "m") #'agent-shell-viewport-reply-more)
    (define-key map (kbd "a") #'agent-shell-viewport-reply-again)
    (define-key map (kbd "c") #'agent-shell-viewport-reply-continue)
    (define-key map (kbd "s") #'agent-shell-viewport-set-session-mode)
    (define-key map (kbd "t") #'agent-shell-viewport-set-session-thought-level)
    (define-key map (kbd "o") #'agent-shell-other-buffer)
    (define-key map (kbd "S") #'agent-shell-subagents)
    (define-key map (kbd "C-c C-s") #'agent-shell-viewport-set-session-config-option)
    (define-key map (kbd "C-c C-o") #'agent-shell-other-buffer)
    (define-key map (kbd "?") #'agent-shell-viewport-help-menu)
    map)
  "Keymap for `agent-shell-viewport-view-mode'.")

(transient-define-prefix agent-shell-viewport--help-menu ()
  "`agent-shell' viewport help menu."
  [:class transient-columns
          :setup-children
          (lambda (_)
            (transient-parse-suffixes
             'agent-shell-viewport-help-menu
             (list
              (apply #'vector "Viewport Help"
                     (agent-shell-viewport--make-transient-group
                      agent-shell-viewport-view-mode-map
                      '(((:function . agent-shell-viewport-next-item)
                         (:description . "Next item"))
                        ((:function . agent-shell-viewport-previous-item)
                         (:description . "Previous item"))
                        ((:function . agent-shell-backward-up-item)
                         (:description . "Up to table's first cell"))
                        ((:function . agent-shell-viewport-next-page)
                         (:description . "Next page"))
                        ((:function . agent-shell-viewport-previous-page)
                         (:description . "Previous Page"))
                        ((:function . agent-shell-other-buffer)
                         (:description . "Switch to shell")
                         (:transient . nil))
                        ((:function . bury-buffer)
                         (:description . "Close")
                         (:transient . nil)))))
              (apply #'vector ""
                     (agent-shell-viewport--make-transient-group
                      agent-shell-viewport-view-mode-map
                      `(((:function . agent-shell-viewport-reply)
                         (:description . ,(agent-shell-viewport--reply-description)))
                        ((:function . agent-shell-viewport-quote-reply)
                         (:description . "Quote reply…"))
                        ((:function . agent-shell-viewport-search-history)
                         (:description . "Reply from history…"))
                        ((:function . agent-shell-viewport-reply-yes)
                         (:description . "Reply \"yes\"")
                         (:if-not . agent-shell-viewport--busy-p))
                        ((:function . agent-shell-viewport-reply-more)
                         (:description . "Reply \"more\"")
                         (:if-not . agent-shell-viewport--busy-p))
                        ((:function . agent-shell-viewport-reply-again)
                         (:description . "Reply \"again\"")
                         (:if-not . agent-shell-viewport--busy-p))
                        ((:function . agent-shell-viewport-reply-continue)
                         (:description . "Reply \"continue\"")
                         (:if-not . agent-shell-viewport--busy-p))
                        ((:function . agent-shell-viewport-reply-1)
                         (:description . "Reply \"1\"")
                         (:if-not . agent-shell-viewport--busy-p)))))
              (apply #'vector ""
                     (agent-shell-viewport--make-transient-group
                      agent-shell-viewport-view-mode-map
                      '(((:function . agent-shell-viewport-reply-2)
                         (:description . "Reply \"2\"")
                         (:if-not . agent-shell-viewport--busy-p))
                        ((:function . agent-shell-viewport-reply-3)
                         (:description . "Reply \"3\"")
                         (:if-not . agent-shell-viewport--busy-p))
                        ((:function . agent-shell-viewport-set-session-model)
                         (:description . "Set model"))
                        ((:function . agent-shell-viewport-set-session-mode)
                         (:description . "Set mode"))
                        ((:function . agent-shell-viewport-set-session-thought-level)
                         (:description . "Set thought level"))
                        ((:function . agent-shell-viewport-set-session-config-option)
                         (:description . "Set option"))
                        ((:function . agent-shell-viewport-cycle-session-mode)
                         (:description . "Cycle mode"))
                        ((:function . agent-shell-viewport-interrupt)
                         (:description . "Interrupt")))))
              (apply #'vector ""
                     (agent-shell-viewport--make-transient-group
                      agent-shell-viewport-view-mode-map
                      '(((:function . agent-shell-viewport-view-traffic)
                         (:description . "View traffic"))
                        ((:function . agent-shell-viewport-save-traffic)
                         (:description . "Save traffic"))
                        ((:function . agent-shell-viewport-view-acp-logs)
                         (:description . "View logs"))
                        ((:function . agent-shell-viewport-copy-session-id)
                         (:description . "Copy session ID"))
                        ((:function . agent-shell-viewport-open-transcript)
                         (:description . "Open transcript"))
                        ((:function . agent-shell-subagents)
                         (:description . "List subagents")
                         (:transient . nil))
                        ((:function . agent-shell-markdown-image-scale-increase)
                         (:description . "Widen images"))
                        ((:function . agent-shell-markdown-image-scale-decrease)
                         (:description . "Narrow images"))
                        ((:function . agent-shell-markdown-image-scale-reset)
                         (:description . "Reset image size")))))
              )))]
  (interactive nil agent-shell-viewport-view-mode)
  (transient-setup 'agent-shell-viewport--help-menu))

(defun agent-shell-viewport-help-menu ()
  "Show viewport and display the transient help menu (bound to ? in view mode)."
  (declare (modes agent-shell-viewport-view-mode))
  (interactive)
  (unless (derived-mode-p 'agent-shell-viewport-view-mode)
    (error "Not in a viewport buffer"))
  (call-interactively #'agent-shell-viewport--help-menu))

(transient-define-prefix agent-shell-viewport--compose-help-menu ()
  "`agent-shell' viewport compose help menu."
  [:class transient-columns
          :setup-children
          (lambda (_)
            (transient-parse-suffixes
             'agent-shell-viewport-compose-help-menu
             (list
              (apply #'vector "Compose Help"
                     (agent-shell-viewport--make-transient-group
                      agent-shell-viewport-edit-mode-map
                      '(((:function . agent-shell-viewport-compose-send)
                         (:description . "Submit"))
                        ((:function . agent-shell-viewport-compose-steer)
                         (:description . "Steer running turn"))
                        ((:function . agent-shell-viewport-compose-queue)
                         (:description . "Queue behind turn or submit"))
                        ((:function . agent-shell-viewport-compose-cancel)
                         (:description . "Cancel"))
                        ((:function . agent-shell-viewport-previous-page)
                         (:description . "Previous Page")))))
              (apply #'vector ""
                     (agent-shell-viewport--make-transient-group
                      agent-shell-viewport-edit-mode-map
                      '(((:function . agent-shell-viewport-previous-history)
                         (:description . "Previous prompt"))
                        ((:function . agent-shell-viewport-next-history)
                         (:description . "Next prompt"))
                        ((:function . agent-shell-viewport-search-history)
                         (:description . "Search prompts")))))
              (apply #'vector ""
                     (agent-shell-viewport--make-transient-group
                      agent-shell-viewport-edit-mode-map
                      '(((:function . agent-shell-viewport-set-session-model)
                         (:description . "Set model"))
                        ((:function . agent-shell-viewport-set-session-mode)
                         (:description . "Set mode"))
                        ((:function . agent-shell-viewport-set-session-thought-level)
                         (:description . "Set thought level"))
                        ((:function . agent-shell-viewport-set-session-config-option)
                         (:description . "Set option"))
                        ((:function . agent-shell-viewport-cycle-session-mode)
                         (:description . "Cycle mode"))
                        ((:function . agent-shell-other-buffer)
                         (:description . "Switch to shell")
                         (:transient . nil))))))))]
  (interactive nil agent-shell-viewport-edit-mode)
  (transient-setup 'agent-shell-viewport--compose-help-menu))

(defun agent-shell-viewport-compose-help-menu ()
  "Show the transient help menu for compose (edit) mode."
  (declare (modes agent-shell-viewport-edit-mode))
  (interactive)
  (unless (derived-mode-p 'agent-shell-viewport-edit-mode)
    (error "Not in a compose buffer"))
  (call-interactively #'agent-shell-viewport--compose-help-menu))

(defun agent-shell-viewport--make-transient-group (keymap commands)
  "Build a list of transient suffix specs from COMMANDS using KEYMAP.
Each element of COMMANDS is an alist with keys :function, :description,
and optionally :if, :if-not, or :transient (defaults to t).
Returns only suffixes whose function has a binding in KEYMAP."
  (seq-filter
   #'identity
   (seq-map (lambda (command)
              (when-let* ((keys (where-is-internal (map-elt command :function)
                                                   keymap t))
                          ((not (keymapp keys)))
                          (description (map-elt command :description)))
                (append (list (key-description keys) description (map-elt command :function)
                              :transient (map-elt command :transient t))
                        (when-let* ((pred (map-elt command :if)))
                          (list :if pred))
                        (when-let* ((pred (map-elt command :if-not)))
                          (list :if-not pred)))))
            commands)))

(defvar-local agent-shell-viewport--layout-spacer-overlay nil
  "Display-only spacer overlay for text-header compose buffers.")
;; Survives mode switches (edit <-> view) which clear buffer-local vars.
;; Without this, a reply's view->edit switch orphans the previous overlay
;; and stacks a new one, adding an extra visible blank line per reply.
(put 'agent-shell-viewport--layout-spacer-overlay 'permanent-local t)

(defun agent-shell-viewport--position-layout-spacer ()
  "Anchor the compose newline at the first visible character.
Emacs skips overlay strings at the start of invisible markup."
  (when-let* ((spacer agent-shell-viewport--layout-spacer-overlay))
    (save-restriction
      (widen)
      (let ((pos (point-min)))
        (while (and (< pos (point-max)) (invisible-p pos))
          (setq pos (next-single-char-property-change pos 'invisible)))
        (unless (eq pos (overlay-start spacer))
          (move-overlay spacer pos pos))))))

(defun agent-shell-viewport--sync-layout-spacer ()
  "Keep the text-header compose spacer in sync with the current mode.

The spacer is display-only so the compose buffer contains only text the user
edits, completes, and submits."
  (when (overlayp agent-shell-viewport--layout-spacer-overlay)
    (delete-overlay agent-shell-viewport--layout-spacer-overlay)
    (setq agent-shell-viewport--layout-spacer-overlay nil))
  (when (and (derived-mode-p 'agent-shell-viewport-edit-mode)
             (eq agent-shell-header-style 'text))
    (setq agent-shell-viewport--layout-spacer-overlay
          (make-overlay (point-min) (point-min)))
    ;; Emacs draws after-strings at a position before its before-strings,
    ;; higher priority first.  As the highest-priority after-string, the
    ;; newline comes before everything else at the start of the buffer,
    ;; such as a completion popup's preview of an empty region.
    (overlay-put agent-shell-viewport--layout-spacer-overlay
                 'priority most-positive-fixnum)
    (overlay-put agent-shell-viewport--layout-spacer-overlay
                 'after-string "\n")
    (agent-shell-viewport--position-layout-spacer)))

(defun agent-shell-viewport--compose-disposition-label (disposition)
  "Return the label for what a send will do while a turn is running.

DISPOSITION is a compose buffer's own
`agent-shell-viewport--compose-disposition', or nil to follow
`agent-shell-busy-submit-default-function'.

A plain send reports \"queue\" when a preferred steer cannot be made, since
that is what it will actually do.  An explicit steer draft reports
\"steer unavailable\" instead, because sending will error rather than
change delivery method.  Both read `agent-shell--prompt-steerable-p', the
same predicate the dispatch asks, so the label and the send cannot drift
apart.  The check reads the shell's state, so it runs there rather than
in this viewport buffer.

A custom `agent-shell-busy-submit-default-function' reports \"send\": what
it does with the prompt is its own business, and naming it \"queue\" would
be a guess this header states as fact."
  (let ((steerable
         (when-let* ((shell-buffer (agent-shell-viewport--shell-buffer)))
           (with-current-buffer shell-buffer
             (agent-shell--prompt-steerable-p)))))
    (cond
     ((eq disposition 'queue) "queue")
     ((eq disposition 'steer)
      (if steerable "steer" "steer unavailable"))
     ((agent-shell--busy-submit-steers-p) (if steerable "steer" "queue"))
     ((eq agent-shell-busy-submit-default-function #'agent-shell-busy-submit-queue)
      "queue")
     (t "send"))))

(defun agent-shell-viewport--reply-description ()
  "Return the menu wording for replying from this viewport.

While a turn runs, names where the reply will land -- the compose buffer
this opens sends with the same disposition, so promising \"Reply\" when it
will queue reads as a different action than the one that happens.  Shared
by the graphical and text headers, which render the same entry."
  (if (agent-shell-viewport--busy-p)
      (format "%s reply…"
              (capitalize (agent-shell-viewport--compose-disposition-label
                           agent-shell-viewport--compose-disposition)))
    "Reply…"))

(defvar-local agent-shell-viewport--header-last-model nil
  "Header model from the last full viewport header update.

Like `agent-shell--header-last-model', reused by heartbeat ticks.")

(defvar-local agent-shell-viewport--header-last-inputs nil
  "Inputs `agent-shell-viewport--header-last-model' was built from.

See `agent-shell-viewport--header-inputs'.")

(cl-defun agent-shell-viewport--update-header (&key cache-enabled)
  "Update header and mode line based on `agent-shell-header-style'.

Automatically determines position, status, key hints and menu keys based
on current major mode.

With CACHE-ENABLED non-nil (used by heartbeat ticks), reuse the model
from the last full update while its inputs hold, refreshing only the
page position and the animated busy frame."
  (agent-shell-viewport--ensure-buffer)
  (when-let* ((shell-buffer (agent-shell-viewport--shell-buffer)))
    (let* ((inputs (agent-shell-viewport--header-inputs shell-buffer))
           (model (if (and cache-enabled
                           agent-shell-viewport--header-last-model
                           (equal inputs agent-shell-viewport--header-last-inputs))
                      (let ((copy (copy-alist agent-shell-viewport--header-last-model)))
                        (map-put! copy :position (agent-shell-viewport--position-label))
                        (map-put! copy :busy-indicator-frame
                                  (with-current-buffer shell-buffer
                                    (agent-shell--busy-indicator-frame)))
                        copy)
                    (setq agent-shell-viewport--header-last-inputs inputs)
                    (setq agent-shell-viewport--header-last-model
                          (agent-shell-viewport--make-header-model shell-buffer)))))
      (when-let* ((header (with-current-buffer shell-buffer
                            (agent-shell--render-header-model model))))
        (setq-local header-line-format header))))
  (agent-shell-viewport--sync-layout-spacer))

(defun agent-shell-viewport--header-inputs (shell-buffer)
  "Return what the viewport header model depends on, besides its position.

Status and key hints follow the major mode, whether the draft edits an
earlier prompt, whether SHELL-BUFFER is busy and what a send would do
then.  Everything else comes from the shell, so
any full update of its own header (usage, model or mode changes) also
invalidates the viewport's, as does a frame resize.

For example:

  (agent-shell-viewport-view-mode nil \"queue\" ((:buffer-name . ...) ...) 1920)"
  (list major-mode
        (and agent-shell-viewport--edit-past-position t)
        (when (agent-shell-viewport--busy-p)
          (agent-shell-viewport--compose-disposition-label
           agent-shell-viewport--compose-disposition))
        (buffer-local-value 'agent-shell--header-last-model shell-buffer)
        (frame-pixel-width)))

(defun agent-shell-viewport--position-label ()
  "Return the page position label, e.g. \"2/5\", or nil on the compose page."
  ;; No position label on the compose page: `status' already says "Edit"
  ;; there, and a page count has nothing left to disambiguate once there's
  ;; only one compose page to be on.
  (unless (derived-mode-p 'agent-shell-viewport-edit-mode)
    (let ((pos (or (agent-shell-viewport--position)
                   (list (cons :current 1) (cons :total 1)))))
      (format "%d/%d" (map-elt pos :current) (map-elt pos :total)))))

(defun agent-shell-viewport--make-header-model (shell-buffer)
  "Return a full header model for this viewport, built in SHELL-BUFFER."
  (let* ((position-label (agent-shell-viewport--position-label))
         (status (cond
                  ((and agent-shell-viewport--edit-past-position
                        (derived-mode-p 'agent-shell-viewport-edit-mode))
                   (propertize "Edit earlier prompt"
                               'face 'agent-shell-viewport-status-edit))
                  ((and (agent-shell-viewport--busy-p)
                        (derived-mode-p 'agent-shell-viewport-edit-mode))
                   (propertize (format "Edit (%s)"
                                       (agent-shell-viewport--compose-disposition-label
                                        agent-shell-viewport--compose-disposition))
                               'face 'agent-shell-viewport-status-edit))
                  ((agent-shell-viewport--busy-p) (propertize "Busy" 'face 'agent-shell-viewport-status-busy))
                  ((derived-mode-p 'agent-shell-viewport-edit-mode)
                   (propertize "Edit" 'face 'agent-shell-viewport-status-edit))
                  ((derived-mode-p 'agent-shell-viewport-view-mode)
                   (propertize "View" 'face 'agent-shell-viewport-status-view))))
         (key-hints (cond
                    ((derived-mode-p 'agent-shell-viewport-edit-mode)
                     (list
                      `((:key . ,(key-description (where-is-internal
                                                   'agent-shell-viewport-compose-send
                                                   agent-shell-viewport-edit-mode-map t)))
                        (:description . "Submit"))
                      `((:key . ,(key-description (where-is-internal
                                                   'agent-shell-viewport-compose-cancel
                                                   agent-shell-viewport-edit-mode-map t)))
                        (:description . "Cancel"))
                      `((:key . ,(key-description (where-is-internal
                                                   'agent-shell-viewport-previous-page
                                                   agent-shell-viewport-edit-mode-map t)))
                        (:description . "Previous Page"))
                      `((:key . ,(key-description (where-is-internal
                                                   'agent-shell-viewport-compose-help-menu
                                                   agent-shell-viewport-edit-mode-map t)))
                        (:description . "Help"))))
                    ((derived-mode-p 'agent-shell-viewport-view-mode)
                     (append
                      (list
                       `((:key . ,(key-description (where-is-internal
                                                    'agent-shell-viewport-next-item
                                                    agent-shell-viewport-view-mode-map t)))
                         (:description . "Next"))
                       `((:key . ,(key-description (where-is-internal
                                                    'agent-shell-viewport-previous-item
                                                    agent-shell-viewport-view-mode-map t)))
                         (:description . "Previous")))
                      (list
                       `((:key . ,(key-description (where-is-internal
                                                    'agent-shell-viewport-reply
                                                    agent-shell-viewport-view-mode-map t)))
                         (:description . ,(agent-shell-viewport--reply-description))))
                      (when (agent-shell-viewport--busy-p)
                        (list
                         `((:key . ,(key-description (where-is-internal
                                                      'agent-shell-viewport-interrupt
                                                      agent-shell-viewport-view-mode-map t)))
                           (:description . "Interrupt"))))
                      (list
                       `((:key . ,(key-description (where-is-internal
                                                    'agent-shell-viewport-help-menu
                                                    agent-shell-viewport-view-mode-map t)))
                         (:description . "Help")))))))
         (keymap (cond
                  ((derived-mode-p 'agent-shell-viewport-edit-mode)
                   agent-shell-viewport-edit-mode-map)
                  ((derived-mode-p 'agent-shell-viewport-view-mode)
                   agent-shell-viewport-view-mode-map)))
         (model-binding (when keymap
                          (key-description (where-is-internal
                                            'agent-shell-viewport-set-session-model
                                            keymap t))))
         (mode-binding (when keymap
                         (key-description (where-is-internal
                                           'agent-shell-viewport-set-session-mode
                                           keymap t))))
         (thought-level-binding (when keymap
                                  (key-description (where-is-internal
                                                    'agent-shell-viewport-set-session-thought-level
                                                    keymap t)))))
    (with-current-buffer shell-buffer
      (agent-shell--make-header-model (agent-shell--state)
                                      :position position-label
                                      :status status
                                      :key-hints key-hints
                                      :menu-keys `((:model . ,model-binding)
                                                   (:mode . ,mode-binding)
                                                   (:thought-level . ,thought-level-binding))))))

(cl-defun agent-shell-viewport--shell-buffer (&optional viewport-buffer)
  "Get the shell buffer associated with VIEWPORT-BUFFER.

Derives shell buffer name by removing the viewport suffix from buffer name.
Returns nil if VIEWPORT-BUFFER is not a viewport buffer or shell doesn't exist."
  (when-let* ((viewport-name (buffer-name (or viewport-buffer (current-buffer))))
              ((string-suffix-p agent-shell-viewport--suffix viewport-name))
              (shell-name (substring viewport-name 0
                                     (- (length viewport-name)
                                        (length agent-shell-viewport--suffix)))))
    (get-buffer shell-name)))

(defun agent-shell-viewport--clean-up ()
  "Clean up resources.

For example, offer to kill associated shell session."
  (agent-shell-viewport--ensure-buffer)
  (if (and agent-shell-viewport--clean-up
           ;; Only offer to kill shell buffers when viewport buffer
           ;; is explicitly being killed from a viewport buffer.
           (eq (current-buffer)
               (window-buffer (selected-window))))
      ;; Temporarily disable cleaning up to avoid multiple clean-ups
      ;; triggered by shell buffers attempting to kill viewport buffer.
      (let ((agent-shell-viewport--clean-up nil))
        (when-let* ((shell-buffers (seq-filter (lambda (shell-buffer)
                                                 (and (equal (agent-shell-viewport--buffer
                                                              :shell-buffer shell-buffer
                                                              :existing-only t)
                                                             (current-buffer))
                                                      ;; Skip shells already shutting down (client
                                                      ;; is nil after agent-shell--shutdown).
                                                      (buffer-local-value 'agent-shell--state shell-buffer)
                                                      (map-elt (buffer-local-value 'agent-shell--state shell-buffer) :client)))
                                               (agent-shell-buffers)))
                    ((y-or-n-p "Kill shell session too?")))
          (mapc (lambda (shell-buffer)
                  (kill-buffer shell-buffer))
                shell-buffers)))))

(define-derived-mode agent-shell-viewport-edit-mode text-mode "Agent Shell Viewport (Edit)"
  "Major mode for composing agent shell prompts.

\\{agent-shell-viewport-edit-mode-map}"
  :interactive nil
  (cursor-intangible-mode +1)
  (setq buffer-read-only nil)
  ;; Indent composed text to match the response body's base `line-prefix'
  ;; (see `agent-shell-ui--indent-text') and the echoed prompt in view
  ;; mode, so submitting doesn't jump the content sideways.  The buffer
  ;; variables apply to every typed line and are cleared on the next
  ;; major-mode change, so view mode keeps its own text-property prefixes.
  (setq-local line-prefix "  ")
  (setq-local wrap-prefix "  ")
  (agent-shell-completion--setup)
  (agent-shell-list-edit-mode +1)
  (setq-local minor-mode-overriding-map-alist
              (cons (cons 'agent-shell-list-edit-mode
                          agent-shell-viewport--list-edit-overriding-map)
                    minor-mode-overriding-map-alist))
  (agent-shell--enable-dnd)
  (yank-media-handler "image/.*" #'agent-shell--yank-media-image)
  (agent-shell-viewport--update-header)
  (let ((inhibit-read-only t))
    (erase-buffer))
  (add-hook 'agent-shell-markdown-reveal--after-update-hook
            #'agent-shell-viewport--position-layout-spacer nil t)
  (when agent-shell-viewport-compose-markdown-reveal
    (agent-shell-markdown-reveal-mode +1))
  (add-hook 'after-change-functions #'agent-shell--prompt-suggestion-after-change nil t)
  (add-hook 'completion-in-region-mode-hook #'agent-shell--prompt-suggestion-refresh nil t)
  ;; The gray text belongs to the compose page; view mode shows none.
  (add-hook 'change-major-mode-hook #'agent-shell--prompt-suggestion-remove nil t)
  (add-hook 'change-major-mode-hook #'agent-shell-viewport--drop-blank-past-edit nil t)
  (agent-shell--prompt-suggestion-refresh)
  ;; A major-mode change keeps `buffer-undo-list', so without this undo
  ;; in compose brings back the pages view mode erased and inserted.
  (setq buffer-undo-list nil)
  (add-hook 'buffer-list-update-hook
            (agent-shell-viewport--make-viewport-rename-handler (current-buffer)) nil t)
  (add-hook 'kill-buffer-hook #'agent-shell-viewport--clean-up nil t))

(define-derived-mode agent-shell-viewport-view-mode text-mode "Agent Shell Viewport (View)"
  "Major mode for viewing agent shell prompts (read-only).

\\{agent-shell-viewport-view-mode-map}"
  :interactive nil
  (cursor-intangible-mode +1)
  (agent-shell-ui-mode +1)
  (add-hook 'agent-shell-ui-post-expand-fragment-at-point-hook
            #'agent-shell--render-markdown-body nil t)
  (add-hook 'post-command-hook
            #'agent-shell-markdown--handle-point-in-table nil t)
  (add-hook 'post-command-hook #'agent-shell--reveal-elided-paths nil t)
  (agent-shell--enable-dnd)
  (yank-media-handler "image/.*" #'agent-shell--yank-media-image)
  (agent-shell-viewport--update-header)
  (setq-local filter-buffer-substring-function #'agent-shell--filter-buffer-substring)
  (setq-local beginning-of-defun-function #'agent-shell--beginning-of-block)
  (setq-local end-of-defun-function #'agent-shell--end-of-block)
  ;; Scroll just enough to keep point visible, never recentering, so
  ;; the end stays at the bottom while following output.
  (setq-local scroll-conservatively 101)
  (add-hook 'xref-backend-functions #'agent-shell-markdown-xref-backend nil t)
  ;; Rendered code blocks carry their language's syntax table as a
  ;; `syntax-table' text property, so sexp commands read a block's body
  ;; with the block's syntax rather than this buffer's prose syntax.
  ;; See `agent-shell-markdown--apply-syntax-from'.
  (setq-local parse-sexp-lookup-properties t)
  ;; Blocks are already fontified.  An unmatched quote in one must not
  ;; turn the rest of the page into a string.
  (setq-local font-lock-defaults '(nil t))
  (setq buffer-read-only t)
  (add-hook 'buffer-list-update-hook
            (agent-shell-viewport--make-viewport-rename-handler (current-buffer)) nil t)
  (add-hook 'kill-buffer-hook #'agent-shell-viewport--clean-up nil t))

(provide 'agent-shell-viewport)

;;; agent-shell-viewport.el ends here
