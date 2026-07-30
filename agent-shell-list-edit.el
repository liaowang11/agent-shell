;;; agent-shell-list-edit.el --- Markdown list editing minor mode  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alvaro Ramirez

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
;; A small minor mode for editing markdown-style bullet and numbered
;; lists.  Typing a newline continues the current item (or breaks out
;; when the item is empty), TAB indents, and `<backtab>' de-indents.
;;
;; Report issues at https://github.com/xenodium/agent-shell/issues
;;
;; Support the work https://github.com/sponsors/xenodium

;;; Code:

(require 'map)
(require 'subr-x)

(declare-function evil-insert-state "evil-states")
(declare-function evil-open-above "evil-commands")
(declare-function evil-open-below "evil-commands")

(defconst agent-shell-list-edit--indent-step 2
  "Number of spaces used when indenting/de-indenting a list item.")

(defconst agent-shell-list-edit--bullet-re
  (rx line-start
      (group (zero-or-more (any " \t")))
      (group (any "-*+"))
      " "
      (group (zero-or-more not-newline)))
  "Regexp matching a markdown bullet list item.
Group 1 is the leading indent, group 2 is the bullet character,
group 3 is the item content.")

(defconst agent-shell-list-edit--numbered-re
  (rx line-start
      (group (zero-or-more (any " \t")))
      (group (one-or-more digit))
      "."
      " "
      (group (zero-or-more not-newline)))
  "Regexp matching a markdown numbered list item.
Group 1 is the leading indent, group 2 is the number,
group 3 is the item content.")

(defun agent-shell-list-edit--at-item ()
  "Return an alist describing the list item on the current line, or nil.

The alist contains :type (\\='bullet or \\='numbered), :indent, :marker
and :content.

For example, a line \"  - hello\" returns:

  ((:type . bullet) (:indent . \"  \") (:marker . \"-\") (:content . \"hello\"))

And \"1. step\" returns:

  ((:type . numbered) (:indent . \"\") (:marker . \"1\") (:content . \"step\"))"
  (save-excursion
    (beginning-of-line)
    (cond
     ((looking-at agent-shell-list-edit--bullet-re)
      `((:type . bullet)
        (:indent . ,(match-string-no-properties 1))
        (:marker . ,(match-string-no-properties 2))
        (:content . ,(match-string-no-properties 3))))
     ((looking-at agent-shell-list-edit--numbered-re)
      `((:type . numbered)
        (:indent . ,(match-string-no-properties 1))
        (:marker . ,(match-string-no-properties 2))
        (:content . ,(match-string-no-properties 3)))))))

(defun agent-shell-list-edit--insert-next-marker (item)
  "Insert the list marker following ITEM."
  (insert (map-elt item :indent))
  (pcase (map-elt item :type)
    ('bullet
     (insert (map-elt item :marker)))
    ('numbered
     (insert (number-to-string
              (1+ (string-to-number (map-elt item :marker))))
             ".")))
  (insert " "))

(defun agent-shell-list-edit-continue-item ()
  "Continue the list item on the line above point, just after a newline.

Inserts the item's next marker at point.  When the item above is
empty, removes its marker instead, ending the list.  Does nothing
when the line above is not a list item.

For example, with point after \"- first\\n\" inserts \"- \", after
\"1. step\\n\" inserts \"2. \", and \"- \\n\" becomes \"\\n\"."
  (when-let* ((item (save-excursion
                      (forward-line -1)
                      (agent-shell-list-edit--at-item))))
    (if (string-empty-p (string-trim (map-elt item :content)))
        (delete-region (line-beginning-position 0) (line-end-position 0))
      (insert (map-elt item :indent)
              (pcase (map-elt item :type)
                ('bullet (concat (map-elt item :marker) " "))
                ('numbered (format "%d. " (1+ (string-to-number
                                               (map-elt item :marker))))))))))

(defun agent-shell-list-edit--continue-on-newline ()
  "Continue the list item above point once a newline is typed.

For `post-self-insert-hook', which `newline' runs, so \\`RET', \\`C-j'
or any other key inserting a newline continues the list.  Pasted or
programmatic text is left alone.

For example, typing a newline after \"- first\" leaves \"- first\\n- \"
\(see `agent-shell-list-edit-continue-item')."
  (when (eq last-command-event ?\n)
    (agent-shell-list-edit-continue-item)))

(defun agent-shell-list-edit-open-below ()
  "Open a line below, continuing the current list item if applicable.

On an empty list item, remove the whole prefix (indent + marker) and
open a plain line below."
  (interactive)
  (let ((item (agent-shell-list-edit--at-item)))
    (end-of-line)
    (cond
     ((and item (string-empty-p (string-trim (map-elt item :content))))
      (delete-region (line-beginning-position) (point))
      (newline))
     (item
      (newline)
      (agent-shell-list-edit--insert-next-marker item))
     (t (newline)))))

(defun agent-shell-list-edit-open-above ()
  "Open a line above, continuing the current list item if applicable.

The new line reuses the current item's indent and marker, so the
current numbered item is renumbered (N becomes N+1).  On an empty
list item, remove the whole prefix (indent + marker) and stay on the
line."
  (interactive)
  (beginning-of-line)
  (let ((item (agent-shell-list-edit--at-item)))
    (cond
     ((and item (string-empty-p (string-trim (map-elt item :content))))
      (delete-region (point) (line-end-position)))
     (item
      (insert (map-elt item :indent)
              (if (eq (map-elt item :type) 'numbered)
                  (concat (map-elt item :marker) ".")
                (map-elt item :marker))
              " \n")
      (backward-char)
      (when (eq (map-elt item :type) 'numbered)
        (save-excursion
          (forward-line)
          (beginning-of-line)
          (when (looking-at agent-shell-list-edit--numbered-re)
            (replace-match
             (number-to-string (1+ (string-to-number (match-string 2))))
             nil nil nil 2)))))
     (t
      (newline)
      (forward-line -1)))))

(defun agent-shell-list-edit-evil-open-below (count)
  "Open a line below in Evil's insert state, continuing a list item.

Off a list item this is `evil-open-below' with COUNT.  On one, the line
opens through `agent-shell-list-edit-open-below' and COUNT is ignored."
  (interactive "p")
  (if (agent-shell-list-edit--at-item)
      (progn
        (agent-shell-list-edit-open-below)
        (evil-insert-state 1))
    (evil-open-below count)))

(defun agent-shell-list-edit-evil-open-above (count)
  "Open a line above in Evil's insert state, continuing a list item.

Off a list item this is `evil-open-above' with COUNT.  On one, the line
opens through `agent-shell-list-edit-open-above' and COUNT is ignored."
  (interactive "p")
  (if (agent-shell-list-edit--at-item)
      (progn
        (agent-shell-list-edit-open-above)
        (evil-insert-state 1))
    (evil-open-above count)))

(defun agent-shell-list-edit-indent-line ()
  "Indent the current list item.

Adds `agent-shell-list-edit--indent-step' spaces at the start of the
line.  When point is not on a list item, falls back to
`indent-for-tab-command'."
  (declare (modes agent-shell-list-edit-mode))
  (interactive)
  (if (agent-shell-list-edit--at-item)
      (save-excursion
        (beginning-of-line)
        (insert (make-string agent-shell-list-edit--indent-step ?\s)))
    (indent-for-tab-command)))

(defun agent-shell-list-edit-dedent-line ()
  "De-indent the current list item.

Removes `agent-shell-list-edit--indent-step' spaces from the start of
the line.  When point is not on an indented list item, does nothing."
  (declare (modes agent-shell-list-edit-mode))
  (interactive)
  (when-let* ((indent (map-elt (agent-shell-list-edit--at-item) :indent))
              ((>= (length indent) agent-shell-list-edit--indent-step)))
    (save-excursion
      (beginning-of-line)
      (delete-char agent-shell-list-edit--indent-step))))

(defvar agent-shell-list-edit-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "TAB") #'agent-shell-list-edit-indent-line)
    (define-key map (kbd "<backtab>") #'agent-shell-list-edit-dedent-line)
    (define-key map [remap evil-open-below]
                #'agent-shell-list-edit-evil-open-below)
    (define-key map [remap evil-open-above]
                #'agent-shell-list-edit-evil-open-above)
    map)
  "Keymap for `agent-shell-list-edit-mode'.")

(define-minor-mode agent-shell-list-edit-mode
  "Minor mode for editing markdown-style lists.

Continues bullet (\"- \", \"* \", \"+ \") and numbered (\"1. \") items
when a newline is typed, by \\`RET', \\`C-j' or any other key.  Typing a
newline on an empty list item removes the marker and breaks out of the
list.  TAB and \\`<backtab>' indent and de-indent the current item.  Evil's open-below and open-above commands are
remapped to their list-aware counterparts."
  :lighter " ListEdit"
  :interactive (agent-shell-viewport-edit-mode)
  :keymap agent-shell-list-edit-mode-map
  (if agent-shell-list-edit-mode
      (add-hook 'post-self-insert-hook
                #'agent-shell-list-edit--continue-on-newline nil t)
    (remove-hook 'post-self-insert-hook
                 #'agent-shell-list-edit--continue-on-newline t)))

(provide 'agent-shell-list-edit)

;;; agent-shell-list-edit.el ends here
