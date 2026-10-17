;;; agent-shell-prompt-suggestion.el --- Predicted next prompts for agent-shell -*- lexical-binding: t; -*-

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
;; ✨ Please support this work https://github.com/sponsors/xenodium ✨

;;; Commentary:
;;
;; The prompt the agent predicts the user sends next, offered as "future
;; history": one step past the newest entry of prompt history, the way the
;; minibuffer offers its defaults on M-n.
;;
;;   oldest ... M-p <- newest <- [what you typed] -> M-n -> 1st -> 2nd ...
;;
;; An empty prompt shows the most likely suggestion in gray.  M-n
;; inserts it as ordinary input, saving what was typed, and each further
;; M-n steps to the agent's next alternative, in its order.  M-p steps
;; back through them to what was typed.  In a viewport compose buffer,
;; TAB steps forward too, from the gray text and from an unedited
;; suggestion that has a next one; elsewhere TAB keeps list editing, and
;; a completion popup keeps its own TAB.  The gray text hides while
;; in-buffer completion runs.  The alternatives are also a
;; `completion-at-point' function, for `completion-at-point-functions'
;; or `cape-capf-super':
;;
;;   (add-hook 'completion-at-point-functions
;;             #'agent-shell-prompt-suggestion-completion-at-point nil t)
;;
;; claude-agent-acp and omp publish the prediction after a turn ends, as
;; `session_info_update' with `_meta.promptSuggestions =
;; {suggestions: [{text}, ...]}', and clear it with an empty list.

;;; Code:

(require 'comint)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'agent-shell-faces)
(require 'agent-shell-prompt)

(defvar agent-shell--state)
(declare-function agent-shell--ensure-state-key "agent-shell")
(declare-function agent-shell-viewport--buffer "agent-shell-viewport")
(declare-function agent-shell-viewport--shell-buffer "agent-shell-viewport")

(defcustom agent-shell-prompt-suggestions t
  "How to offer the prompt the agent predicts you will send next.

t        Show it in gray in an empty prompt, and insert it with
         \\[agent-shell-next-input] past the newest history entry.
`history' Insert it with \\[agent-shell-next-input] only; draw nothing.
nil      Off.  Claude Code is also asked not to make the prediction,
         for shells started after the change."
  :type '(choice (const :tag "Show in gray and insert with M-n" t)
                 (const :tag "Insert with M-n only" history)
                 (const :tag "Off" nil))
  :group 'agent-shell)

(defvar-local agent-shell--prompt-suggestion-draft nil
  "What the prompt held before \\[agent-shell-next-input] put a suggestion there.
Nil while the prompt is not showing a suggestion.  \"\" when nothing
was typed.  \\[agent-shell-previous-input] puts it back.")

(defvar-local agent-shell--prompt-suggestion-index nil
  "Which suggestion \\[agent-shell-next-input] put in the prompt, from 0.
Nil while the prompt is not showing a suggestion.")

(defvar-local agent-shell--prompt-suggestion-overlay nil
  "The overlay showing the suggestion in gray, or nil.")
;; Survives the viewport's edit <-> view mode switches, so the switch's
;; `change-major-mode-hook' can still find and delete it.
(put 'agent-shell--prompt-suggestion-overlay 'permanent-local t)

(defun agent-shell--prompt-suggestions-from-acp (acp-value)
  "Return the suggestions in ACP-VALUE, most likely first, or nil.

ACP-VALUE is the `_meta.promptSuggestions' of a `session_info_update'.
Texts are trimmed; blank ones and repeats are dropped:

  (agent-shell--prompt-suggestions-from-acp
   \='((suggestions . [((text . \"  \")) ((text . \"Run the tests\\n\"))
                     ((text . \"Commit it\"))])))
  ;; => (\"Run the tests\" \"Commit it\")"
  (seq-uniq
   (seq-keep (lambda (suggestion)
               (when-let* (((listp suggestion))
                           (text (map-elt suggestion 'text))
                           ((stringp text))
                           (text (string-trim text))
                           ((not (string-empty-p text))))
                 text))
             (and (listp acp-value) (map-elt acp-value 'suggestions)))))

(defun agent-shell--prompt-suggestion-from-acp (acp-value)
  "Return the most likely suggestion in ACP-VALUE, or nil when it holds none.
See `agent-shell--prompt-suggestions-from-acp'."
  (car (agent-shell--prompt-suggestions-from-acp acp-value)))

(defun agent-shell--prompt-suggestion-choices ()
  "Return the suggestions to offer in the current buffer, most likely first.
The current buffer is a shell, or a viewport compose buffer reading its
shell's suggestions.  Nil when there are none or they are off."
  (when agent-shell-prompt-suggestions
    (let ((state (cond
                  ((derived-mode-p 'agent-shell-mode) agent-shell--state)
                  ((derived-mode-p 'agent-shell-viewport-edit-mode)
                   (when-let* ((shell-buffer (agent-shell-viewport--shell-buffer))
                               ((buffer-live-p shell-buffer)))
                     (buffer-local-value 'agent-shell--state shell-buffer))))))
      (or (map-elt state :prompt-suggestions)
          (when-let* ((suggestion (map-elt state :prompt-suggestion)))
            (list suggestion))))))

(defun agent-shell--prompt-suggestion-input-start ()
  "Return where typed input starts in the current buffer, or nil.
The input area of a live shell prompt, or all of a compose buffer."
  (cond
   ((derived-mode-p 'agent-shell-mode) (agent-shell--prompt-input-start))
   ((derived-mode-p 'agent-shell-viewport-edit-mode) (point-min))))

(defun agent-shell-prompt-suggestion-completion-at-point ()
  "Complete the typed prompt as one of the agent's predicted prompts.

A `completion-at-point' function: the whole input is completed against
the predictions, in the agent's order.  It declines when there are none
or point is outside the input, and lets the next function try when none
matches.  Combine it with others through `cape-capf-super'."
  (when-let* ((choices (agent-shell--prompt-suggestion-choices))
              (start (agent-shell--prompt-suggestion-input-start))
              ((>= (point) start)))
    (list start (point-max)
          (lambda (string predicate action)
            (if (eq action 'metadata)
                '(metadata (category . agent-shell-prompt-suggestion)
                           (display-sort-function . identity)
                           (cycle-sort-function . identity))
              (complete-with-action action choices string predicate)))
          :company-kind (lambda (_) 'magic)
          :exclusive 'no)))

(defun agent-shell--prompt-suggestion-offer (&optional index)
  "Insert prediction INDEX, the most likely when nil, at the empty input."
  (goto-char (point-max))
  (insert (nth (or index 0) (agent-shell--prompt-suggestion-choices))))

(defun agent-shell--prompt-suggestion-text ()
  "Return the suggestion to offer in the current buffer, or nil.
The current buffer is a shell, or a viewport compose buffer reading its
shell's suggestion."
  (when agent-shell-prompt-suggestions
    (cond
     ((derived-mode-p 'agent-shell-mode)
      (map-elt agent-shell--state :prompt-suggestion))
     ((derived-mode-p 'agent-shell-viewport-edit-mode)
      (when-let* ((shell-buffer (agent-shell-viewport--shell-buffer))
                  ((buffer-live-p shell-buffer)))
        (map-elt (buffer-local-value 'agent-shell--state shell-buffer)
                 :prompt-suggestion))))))

(defun agent-shell--prompt-suggestion-position ()
  "Return where gray text goes in the current buffer, or nil for nowhere.
In a shell, the input area of a live prompt with nothing typed.  In a
compose buffer, the start of an empty buffer.  Nowhere while in-buffer
completion runs here: a popup previews its candidate in the empty input."
  (cond
   ((and completion-in-region-mode
         (let ((start (car-safe completion-in-region--data)))
           (and (markerp start) (eq (marker-buffer start) (current-buffer)))))
    nil)
   ((derived-mode-p 'agent-shell-mode)
    (when-let* ((start (agent-shell--prompt-input-start))
                ((= start (point-max))))
      start))
   ((derived-mode-p 'agent-shell-viewport-edit-mode)
    (when (= (buffer-size) 0)
      (point-min)))))

(defun agent-shell--prompt-suggestion-ghost (suggestion)
  "Return SUGGESTION's first line as the gray text to display.
The `cursor' property keeps point drawn before the text, where typing
goes, rather than after it."
  (let ((ghost (propertize (car (split-string suggestion "\n"))
                           'face 'agent-shell-prompt-suggestion)))
    (put-text-property 0 1 'cursor t ghost)
    ghost))

(defun agent-shell--prompt-suggestion-remove ()
  "Delete the current buffer's gray suggestion, if any."
  (when (overlayp agent-shell--prompt-suggestion-overlay)
    (delete-overlay agent-shell--prompt-suggestion-overlay))
  (setq agent-shell--prompt-suggestion-overlay nil))

(defun agent-shell--prompt-suggestion-refresh ()
  "Show the suggestion in gray in the current buffer, or hide it.
Shows it when `agent-shell-prompt-suggestions' is t, a suggestion is
stored and there is an empty prompt to put it in."
  (agent-shell--prompt-suggestion-remove)
  (when-let* (((eq agent-shell-prompt-suggestions t))
              (suggestion (agent-shell--prompt-suggestion-text))
              (position (agent-shell--prompt-suggestion-position))
              (overlay (make-overlay position position nil t nil)))
    (overlay-put overlay 'agent-shell-prompt-suggestion t)
    ;; Emacs draws the strings of other overlays at POSITION first: their
    ;; after-strings, then before-strings by increasing priority.  As the
    ;; highest-priority before-string, the gray text comes last, beside
    ;; point, even after the viewport's text-header spacer newline.
    (overlay-put overlay 'priority most-positive-fixnum)
    (overlay-put overlay 'before-string (agent-shell--prompt-suggestion-ghost suggestion))
    (setq agent-shell--prompt-suggestion-overlay overlay)))

(defun agent-shell--prompt-suggestion-after-change (&rest _)
  "Redraw the gray suggestion after a buffer change.
Typing hides it, and deleting back to an empty prompt shows it again.
Does nothing in a buffer that has neither a suggestion nor gray text,
which is what most changes during a turn's output look like."
  (when (or agent-shell--prompt-suggestion-overlay
            (agent-shell--prompt-suggestion-text))
    (agent-shell--prompt-suggestion-refresh)))

(defun agent-shell--prompt-suggestion-watch ()
  "Redraw the gray suggestion when the current shell buffer changes.
`shell-maker-finish-output-hook' covers a suggestion that arrives
before the prompt it belongs in is printed, and
`completion-in-region-mode-hook' in-buffer completion starting or ending."
  (add-hook 'after-change-functions #'agent-shell--prompt-suggestion-after-change nil t)
  (add-hook 'completion-in-region-mode-hook #'agent-shell--prompt-suggestion-refresh nil t)
  (add-hook 'shell-maker-finish-output-hook #'agent-shell--prompt-suggestion-refresh nil t))

(defun agent-shell--set-prompt-suggestions (state suggestions)
  "Record SUGGESTIONS, most likely first, as STATE's predicted prompts.
Nil when there are none.  Redraws the gray text, which shows the first,
in the shell and in its viewport compose buffer."
  (agent-shell--ensure-state-key state :prompt-suggestion)
  (agent-shell--ensure-state-key state :prompt-suggestions)
  (map-put! state :prompt-suggestion (car suggestions))
  (map-put! state :prompt-suggestions suggestions)
  (when-let* ((shell-buffer (map-elt state :buffer))
              ((buffer-live-p shell-buffer)))
    (with-current-buffer shell-buffer
      (agent-shell--prompt-suggestion-watch)
      (agent-shell--prompt-suggestion-refresh)
      (when-let* ((viewport-buffer (agent-shell-viewport--buffer
                                    :shell-buffer shell-buffer
                                    :existing-only t)))
        (with-current-buffer viewport-buffer
          (agent-shell--prompt-suggestion-refresh))))))

(defun agent-shell--set-prompt-suggestion (state suggestion)
  "Record SUGGESTION as STATE's only predicted prompt, nil when there is none."
  (agent-shell--set-prompt-suggestions state (and suggestion (list suggestion))))

(defun agent-shell--prompt-suggestion-spend (state)
  "Forget STATE's suggestion: a prompt was sent, so it no longer applies.
claude-agent-acp clears it too once the prompt reaches it, but not before
the turn has started."
  (when-let* ((shell-buffer (map-elt state :buffer))
              ((buffer-live-p shell-buffer)))
    (with-current-buffer shell-buffer
      (setq agent-shell--prompt-suggestion-draft nil
            agent-shell--prompt-suggestion-index nil)))
  (agent-shell--set-prompt-suggestion state nil))

(defun agent-shell--replace-prompt-input (text)
  "Replace what is typed at the live prompt with TEXT, leaving point after it."
  (let ((start (agent-shell--prompt-input-start)))
    (delete-region start (point-max))
    (goto-char (point-max))
    (insert text)))

(defun agent-shell-next-input (arg)
  "Cycle forwards through input history, then through the suggested prompts.

Past the newest entry, inserts the prompt the agent predicts you will
send next, replacing what is typed, and then each alternative it
offered, in its order; \\[agent-shell-previous-input] steps back to what
was typed.  See `agent-shell-prompt-suggestions'.  Otherwise this is
`comint-next-input', moving ARG entries."
  (interactive "*p")
  (cond
   ((and agent-shell--prompt-suggestion-index
         (agent-shell--prompt-input-start))
    (let* ((index (1+ agent-shell--prompt-suggestion-index))
           (suggestion (nth index (agent-shell--prompt-suggestion-choices))))
      (unless suggestion
        (user-error "End of future history"))
      (setq agent-shell--prompt-suggestion-index index)
      (agent-shell--replace-prompt-input suggestion)))
   ((and (null comint-input-ring-index)
         (agent-shell--prompt-input-start)
         (agent-shell--prompt-suggestion-choices))
    (setq agent-shell--prompt-suggestion-draft
          (buffer-substring (agent-shell--prompt-input-start) (point-max)))
    (setq agent-shell--prompt-suggestion-index 0)
    (agent-shell--replace-prompt-input
     (car (agent-shell--prompt-suggestion-choices))))
   (t
    (comint-next-input arg))))

(defun agent-shell-previous-input (arg)
  "Cycle backwards through input history, saving input.

From a suggested prompt that \\[agent-shell-next-input] inserted, steps
back to the previous suggestion, and from the first to what was typed
before it.  Edits to a suggestion are dropped on leaving it.  Otherwise
this is `comint-previous-input', moving ARG entries."
  (interactive "*p")
  (if-let* ((index agent-shell--prompt-suggestion-index)
            ((agent-shell--prompt-input-start)))
      (if-let* (((> index 0))
                (suggestion (nth (1- index) (agent-shell--prompt-suggestion-choices))))
          (progn
            (setq agent-shell--prompt-suggestion-index (1- index))
            (agent-shell--replace-prompt-input suggestion))
        (agent-shell--replace-prompt-input (or agent-shell--prompt-suggestion-draft ""))
        (setq agent-shell--prompt-suggestion-draft nil
              agent-shell--prompt-suggestion-index nil))
    (comint-previous-input arg)))

(provide 'agent-shell-prompt-suggestion)

;;; agent-shell-prompt-suggestion.el ends here
