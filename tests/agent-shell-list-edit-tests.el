;;; agent-shell-list-edit-tests.el --- Tests for agent-shell-list-edit -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; Run via:
;;
;;   `emacs -batch -l ert -l tests/agent-shell-list-edit-tests.el \
;;          -f ert-run-tests-batch-and-exit'

;;; Code:

(require 'ert)

(load-file (expand-file-name "../agent-shell-list-edit.el"
                             (file-name-directory
                              (or load-file-name buffer-file-name))))

(defun agent-shell-list-edit-tests--run (input fn)
  "Place INPUT into a temp buffer with \"|\" marking point, then call FN.

Return the resulting buffer string with \"|\" reinserted at the final
point location.  For example, INPUT \"- foo|\" places point after
\"foo\"."
  (with-temp-buffer
    (insert input)
    (goto-char (point-min))
    (search-forward "|")
    (delete-char -1)
    (funcall fn)
    (insert "|")
    (buffer-string)))

(defun agent-shell-list-edit-tests--type-newline ()
  "Type a newline with `agent-shell-list-edit-mode' enabled."
  (agent-shell-list-edit-mode +1)
  (call-interactively #'newline))

(ert-deftest agent-shell-list-edit--at-item-recognizes-bullet ()
  (with-temp-buffer
    (insert "- hello")
    (goto-char (point-min))
    (should (equal (agent-shell-list-edit--at-item)
                   '((:type . bullet)
                     (:indent . "")
                     (:marker . "-")
                     (:content . "hello"))))))

(ert-deftest agent-shell-list-edit--at-item-recognizes-indented-bullet ()
  (with-temp-buffer
    (insert "  * nested")
    (goto-char (point-min))
    (should (equal (agent-shell-list-edit--at-item)
                   '((:type . bullet)
                     (:indent . "  ")
                     (:marker . "*")
                     (:content . "nested"))))))

(ert-deftest agent-shell-list-edit--at-item-recognizes-numbered ()
  (with-temp-buffer
    (insert "12. step")
    (goto-char (point-min))
    (should (equal (agent-shell-list-edit--at-item)
                   '((:type . numbered)
                     (:indent . "")
                     (:marker . "12")
                     (:content . "step"))))))

(ert-deftest agent-shell-list-edit--at-item-returns-nil-on-plain-line ()
  (with-temp-buffer
    (insert "just some prose")
    (goto-char (point-min))
    (should-not (agent-shell-list-edit--at-item))))

(ert-deftest agent-shell-list-edit--at-item-returns-nil-without-space-after-marker ()
  (with-temp-buffer
    (insert "-nope")
    (goto-char (point-min))
    (should-not (agent-shell-list-edit--at-item))))

(ert-deftest agent-shell-list-edit-mode-newline-continues-bullet ()
  (should (equal
           (agent-shell-list-edit-tests--run
            "- foo|"
            #'agent-shell-list-edit-tests--type-newline)
           "- foo\n- |")))

(ert-deftest agent-shell-list-edit-mode-newline-preserves-indent-and-marker ()
  (should (equal
           (agent-shell-list-edit-tests--run
            "  + foo|"
            #'agent-shell-list-edit-tests--type-newline)
           "  + foo\n  + |")))

(ert-deftest agent-shell-list-edit-mode-newline-increments-numbered ()
  (should (equal
           (agent-shell-list-edit-tests--run
            "1. one|"
            #'agent-shell-list-edit-tests--type-newline)
           "1. one\n2. |")))

(ert-deftest agent-shell-list-edit-mode-newline-empty-bullet-breaks-out ()
  (should (equal
           (agent-shell-list-edit-tests--run
            "- foo\n- |"
            #'agent-shell-list-edit-tests--type-newline)
           "- foo\n\n|")))

(ert-deftest agent-shell-list-edit-mode-newline-empty-indented-bullet-breaks-out ()
  (should (equal
           (agent-shell-list-edit-tests--run
            "  - |"
            #'agent-shell-list-edit-tests--type-newline)
           "\n|")))

(ert-deftest agent-shell-list-edit-mode-newline-plain-line-just-newlines ()
  (should (equal
           (agent-shell-list-edit-tests--run
            "prose|"
            #'agent-shell-list-edit-tests--type-newline)
           "prose\n|")))

(ert-deftest agent-shell-list-edit-mode-newline-continues-on-c-j ()
  ;; C-j runs `electric-newline-and-maybe-indent', not `newline'.
  (should (equal
           (agent-shell-list-edit-tests--run
            "- foo|"
            (lambda ()
              (agent-shell-list-edit-mode +1)
              (call-interactively #'electric-newline-and-maybe-indent)))
           "- foo\n- |")))

(ert-deftest agent-shell-list-edit-mode-ignores-inserted-newlines ()
  (should (equal
           (agent-shell-list-edit-tests--run
            "- foo|"
            (lambda ()
              (agent-shell-list-edit-mode +1)
              (insert "\n")))
           "- foo\n|")))

(ert-deftest agent-shell-list-edit-open-below-continues-bullet ()
  (should (equal
           (agent-shell-list-edit-tests--run
            "- f|oo"
            #'agent-shell-list-edit-open-below)
           "- foo\n- |")))

(ert-deftest agent-shell-list-edit-open-below-preserves-indent-and-marker ()
  (should (equal
           (agent-shell-list-edit-tests--run
            "  + f|oo"
            #'agent-shell-list-edit-open-below)
           "  + foo\n  + |")))

(ert-deftest agent-shell-list-edit-open-below-increments-numbered ()
  (should (equal
           (agent-shell-list-edit-tests--run
            "1. o|ne"
            #'agent-shell-list-edit-open-below)
           "1. one\n2. |")))

(ert-deftest agent-shell-list-edit-open-below-empty-bullet-breaks-out ()
  (should (equal
           (agent-shell-list-edit-tests--run
            "- foo\n- |"
            #'agent-shell-list-edit-open-below)
           "- foo\n\n|")))

(ert-deftest agent-shell-list-edit-open-below-plain-line-opens-below ()
  (should (equal
           (agent-shell-list-edit-tests--run
            "pro|se"
            #'agent-shell-list-edit-open-below)
           "prose\n|")))

(ert-deftest agent-shell-list-edit-open-above-continues-bullet ()
  (should (equal
           (agent-shell-list-edit-tests--run
            "- f|oo"
            #'agent-shell-list-edit-open-above)
           "- |\n- foo")))

(ert-deftest agent-shell-list-edit-open-above-preserves-indent-and-marker ()
  (should (equal
           (agent-shell-list-edit-tests--run
            "  + f|oo"
            #'agent-shell-list-edit-open-above)
           "  + |\n  + foo")))

(ert-deftest agent-shell-list-edit-open-above-bumps-original-number ()
  (should (equal
           (agent-shell-list-edit-tests--run
            "1. o|ne"
            #'agent-shell-list-edit-open-above)
           "1. |\n2. one")))

(ert-deftest agent-shell-list-edit-open-above-empty-bullet-strips-marker ()
  (should (equal
           (agent-shell-list-edit-tests--run
            "- foo\n- |"
            #'agent-shell-list-edit-open-above)
           "- foo\n|")))

(ert-deftest agent-shell-list-edit-open-above-plain-line-opens-above ()
  (should (equal
           (agent-shell-list-edit-tests--run
            "pro|se"
            #'agent-shell-list-edit-open-above)
           "|\nprose")))

(ert-deftest agent-shell-list-edit-mode-remaps-evil-open-commands ()
  "The minor mode integrates with Evil without requiring Evil at load time."
  (should
   (eq (lookup-key agent-shell-list-edit-mode-map [remap evil-open-below])
       #'agent-shell-list-edit-evil-open-below))
  (should
   (eq (lookup-key agent-shell-list-edit-mode-map [remap evil-open-above])
       #'agent-shell-list-edit-evil-open-above)))

(defun agent-shell-list-edit-tests--evil-keys (input keys)
  "Type KEYS from Evil's normal state into INPUT, \"|\" marking point.

Return the buffer string with \"|\" at point, and the Evil state left."
  (with-temp-buffer
    (switch-to-buffer (current-buffer))
    (text-mode)
    (evil-local-mode 1)
    (agent-shell-list-edit-mode 1)
    (insert input)
    (goto-char (point-min))
    (search-forward "|")
    (delete-char -1)
    (evil-normal-state)
    (execute-kbd-macro (kbd keys))
    (let ((state evil-state))
      (insert "|")
      (list (buffer-string) state))))

(ert-deftest agent-shell-list-edit-evil-open-enters-insert-state ()
  "Evil's `o' and `O' still open a line in insert state, list item or not."
  (skip-unless (require 'evil nil t))
  (should (equal (agent-shell-list-edit-tests--evil-keys "- fo|o" "o")
                 '("- foo\n- |" insert)))
  (should (equal (agent-shell-list-edit-tests--evil-keys "- fo|o" "O")
                 '("- |\n- foo" insert)))
  (should (equal (agent-shell-list-edit-tests--evil-keys "pro|se" "o")
                 '("prose\n|" insert)))
  ;; A count still repeats the opened line off a list item.
  (should (equal (agent-shell-list-edit-tests--evil-keys "pro|se" "2oX <escape>")
                 '("prose\nX\n|X" normal)))
  ;; And `.' repeats on one.
  (should (equal (car (agent-shell-list-edit-tests--evil-keys "- a|" "ob <escape>."))
                 "- a\n- b\n- |b")))

(ert-deftest agent-shell-list-edit-indent-line-indents-bullet ()
  (should (equal
           (agent-shell-list-edit-tests--run
            "- foo|"
            #'agent-shell-list-edit-indent-line)
           "  - foo|")))

(ert-deftest agent-shell-list-edit-indent-line-indents-numbered ()
  (should (equal
           (agent-shell-list-edit-tests--run
            "1. step|"
            #'agent-shell-list-edit-indent-line)
           "  1. step|")))

(ert-deftest agent-shell-list-edit-dedent-line-dedents-bullet ()
  (should (equal
           (agent-shell-list-edit-tests--run
            "    - foo|"
            #'agent-shell-list-edit-dedent-line)
           "  - foo|")))

(ert-deftest agent-shell-list-edit-dedent-line-no-op-without-enough-indent ()
  (should (equal
           (agent-shell-list-edit-tests--run
            "- foo|"
            #'agent-shell-list-edit-dedent-line)
           "- foo|")))

(ert-deftest agent-shell-list-edit-dedent-line-no-op-on-plain-line ()
  (should (equal
           (agent-shell-list-edit-tests--run
            "    prose|"
            #'agent-shell-list-edit-dedent-line)
           "    prose|")))

(provide 'agent-shell-list-edit-tests)

;;; agent-shell-list-edit-tests.el ends here
