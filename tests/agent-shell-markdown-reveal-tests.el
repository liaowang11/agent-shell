;;; agent-shell-markdown-reveal-tests.el --- Tests for agent-shell-markdown-reveal -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; Run via:
;;
;;   `.claude/scripts/run-ert.sh markdown-reveal'

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'seq)
(require 'agent-shell)
(require 'agent-shell-markdown)
(require 'agent-shell-markdown-reveal)
(require 'agent-shell-viewport)

(defmacro agent-shell-markdown-reveal-tests--with-draft (text &rest body)
  "Run BODY in a temp buffer holding TEXT with the reveal mode on.
Point starts at `point-min'."
  (declare (indent 1) (debug t))
  `(with-temp-buffer
     (insert ,text)
     (agent-shell-markdown-reveal-mode +1)
     (goto-char (point-min))
     (run-hooks 'post-command-hook)
     ,@body))

(defun agent-shell-markdown-reveal-tests--move (position)
  "Move point to POSITION, running the command hooks as a command would."
  (run-hooks 'pre-command-hook)
  (goto-char position)
  (run-hooks 'post-command-hook))

(defun agent-shell-markdown-reveal-tests--pos (needle &optional offset)
  "Return the buffer position of NEEDLE's first char plus OFFSET.
For example, in \"a **b**\" NEEDLE \"b\" returns 5."
  (save-excursion
    (goto-char (point-min))
    (search-forward needle)
    (+ (match-beginning 0) (or offset 0))))

(defun agent-shell-markdown-reveal-tests--visible ()
  "Return the current buffer's text without its invisible chars."
  (apply #'string
         (seq-remove #'null
                     (mapcar (lambda (pos)
                               (unless (invisible-p pos) (char-after pos)))
                             (number-sequence (point-min) (1- (point-max)))))))

(defun agent-shell-markdown-reveal-tests--faces-at (position)
  "Return the faces this mode's overlays put on the char at POSITION."
  (seq-keep (lambda (overlay)
              (and (overlay-get overlay 'agent-shell-markdown-reveal)
                   (overlay-get overlay 'face)))
            (overlays-at position)))

(defun agent-shell-markdown-reveal-tests--overlays ()
  "Return every overlay this mode owns in the current buffer."
  (seq-filter (lambda (overlay)
                (overlay-get overlay 'agent-shell-markdown-reveal))
              (overlays-in (point-min) (point-max))))

;;; Reveal at point

(ert-deftest agent-shell-markdown-reveal-hides-markup-away-from-point-test ()
  "Markup is hidden while point is outside the element."
  (agent-shell-markdown-reveal-tests--with-draft "say **hello** now"
    (should (equal (agent-shell-markdown-reveal-tests--visible) "say hello now"))))

(ert-deftest agent-shell-markdown-reveal-shows-markup-at-point-test ()
  "Moving into an element reveals its markup; moving out hides it again."
  (agent-shell-markdown-reveal-tests--with-draft "say **hello** now"
    (agent-shell-markdown-reveal-tests--move
     (agent-shell-markdown-reveal-tests--pos "ell"))
    (should (equal (agent-shell-markdown-reveal-tests--visible) "say **hello** now"))
    (agent-shell-markdown-reveal-tests--move (point-max))
    (should (equal (agent-shell-markdown-reveal-tests--visible) "say hello now"))))

(ert-deftest agent-shell-markdown-reveal-keeps-element-open-at-its-end-test ()
  "Point right after an element's last char keeps the element revealed."
  (agent-shell-markdown-reveal-tests--with-draft "say **hello** now"
    (agent-shell-markdown-reveal-tests--move
     (agent-shell-markdown-reveal-tests--pos " now"))
    (should (equal (agent-shell-markdown-reveal-tests--visible) "say **hello** now"))
    (agent-shell-markdown-reveal-tests--move
     (agent-shell-markdown-reveal-tests--pos "now"))
    (should (equal (agent-shell-markdown-reveal-tests--visible) "say hello now"))))

(ert-deftest agent-shell-markdown-reveal-nested-elements-test ()
  "Point in a nested element reveals both it and the element around it."
  (agent-shell-markdown-reveal-tests--with-draft "x **bold _italic_ end** y"
    (should (equal (agent-shell-markdown-reveal-tests--visible)
                   "x bold italic end y"))
    (let ((italic (agent-shell-markdown-reveal-tests--pos "talic")))
      (should (memq 'agent-shell-markdown-bold
                    (agent-shell-markdown-reveal-tests--faces-at italic)))
      (should (memq 'agent-shell-markdown-italic
                    (agent-shell-markdown-reveal-tests--faces-at italic)))
      (agent-shell-markdown-reveal-tests--move italic))
    (should (equal (agent-shell-markdown-reveal-tests--visible)
                   "x **bold _italic_ end** y"))
    ;; In the bold text only: the italic element closes.
    (agent-shell-markdown-reveal-tests--move
     (agent-shell-markdown-reveal-tests--pos "nd"))
    (should (equal (agent-shell-markdown-reveal-tests--visible)
                   "x **bold italic end** y"))))

(ert-deftest agent-shell-markdown-reveal-cursor-motion-does-not-rescan-test ()
  "Moving point toggles visibility without rebuilding the overlays."
  (agent-shell-markdown-reveal-tests--with-draft "say **hello** now"
    (let ((before (agent-shell-markdown-reveal-tests--overlays)))
      (agent-shell-markdown-reveal-tests--move
       (agent-shell-markdown-reveal-tests--pos "ell"))
      (agent-shell-markdown-reveal-tests--move (point-max))
      (should (seq-set-equal-p before (agent-shell-markdown-reveal-tests--overlays))))))

;;; Active region

(ert-deftest agent-shell-markdown-reveal-shows-markup-under-region-test ()
  "An active region reveals every element it overlaps, not just point's.
Otherwise a selection would show less than it copies."
  (agent-shell-markdown-reveal-tests--with-draft "a **b** c _d_ e"
    (let ((transient-mark-mode t))
      (set-mark (point-min))
      (agent-shell-markdown-reveal-tests--move (point-max))
      (should (region-active-p))
      (should (equal (agent-shell-markdown-reveal-tests--visible) "a **b** c _d_ e"))
      ;; Only the bold element is under this region.
      (agent-shell-markdown-reveal-tests--move
       (agent-shell-markdown-reveal-tests--pos " c"))
      (should (equal (agent-shell-markdown-reveal-tests--visible) "a **b** c d e"))
      (deactivate-mark)
      (agent-shell-markdown-reveal-tests--move (point-max))
      (should (equal (agent-shell-markdown-reveal-tests--visible) "a b c d e")))))

;;; Predicate

(ert-deftest agent-shell-markdown-reveal-predicate-keeps-markup-hidden-test ()
  "While the predicate returns nil, point and region reveal nothing."
  (agent-shell-markdown-reveal-tests--with-draft "say **hello** now"
    (let* ((reveal nil)
           (agent-shell-markdown-reveal-predicate (lambda () reveal))
           (transient-mark-mode t))
      (agent-shell-markdown-reveal-tests--move
       (agent-shell-markdown-reveal-tests--pos "ell"))
      (should (equal (agent-shell-markdown-reveal-tests--visible) "say hello now"))
      (set-mark (point-min))
      (agent-shell-markdown-reveal-tests--move (point-max))
      (should (equal (agent-shell-markdown-reveal-tests--visible) "say hello now"))
      (deactivate-mark)
      (setq reveal t)
      (agent-shell-markdown-reveal-tests--move
       (agent-shell-markdown-reveal-tests--pos "ell"))
      (should (equal (agent-shell-markdown-reveal-tests--visible) "say **hello** now"))
      ;; Turning false again hides what was open, without moving point.
      (setq reveal nil)
      (run-hooks 'post-command-hook)
      (should (equal (agent-shell-markdown-reveal-tests--visible) "say hello now")))))

(ert-deftest agent-shell-markdown-reveal-point-steps-off-hidden-markup-test ()
  "Point never rests on markup that stays hidden.
The cursor is drawn on the next visible char, so a command would act on
text other than the one it appears to be on."
  (agent-shell-markdown-reveal-tests--with-draft "say **hello** now"
    (let ((agent-shell-markdown-reveal-predicate #'ignore))
      ;; Forwards onto the opening markup: on to the content.
      (agent-shell-markdown-reveal-tests--move
       (agent-shell-markdown-reveal-tests--pos "**hello"))
      (should (= (point) (agent-shell-markdown-reveal-tests--pos "hello")))
      ;; Backwards onto it: back to the char before the markup.
      (agent-shell-markdown-reveal-tests--move
       (agent-shell-markdown-reveal-tests--pos "*hello"))
      (should (= (point) (agent-shell-markdown-reveal-tests--pos " **hello")))
      ;; Forwards onto the closing markup: past it.
      (agent-shell-markdown-reveal-tests--move
       (agent-shell-markdown-reveal-tests--pos "o**"))
      (agent-shell-markdown-reveal-tests--move
       (agent-shell-markdown-reveal-tests--pos "** now"))
      (should (= (point) (agent-shell-markdown-reveal-tests--pos " now")))
      ;; Backwards onto it: back to the content's last char.
      (agent-shell-markdown-reveal-tests--move
       (agent-shell-markdown-reveal-tests--pos "* now"))
      (should (= (point) (agent-shell-markdown-reveal-tests--pos "o**")))
      (should (equal (agent-shell-markdown-reveal-tests--visible) "say hello now")))))

(ert-deftest agent-shell-markdown-reveal-point-stays-on-line-off-hidden-markup-test ()
  "Stepping off hidden markup never leaves the line.
Markup opening a line has no char before it, and markup closing one
has none after it."
  (agent-shell-markdown-reveal-tests--with-draft "**one**\n**two**"
    (let ((agent-shell-markdown-reveal-predicate #'ignore))
      ;; Backwards onto markup at the start of the second line.
      (agent-shell-markdown-reveal-tests--move
       (agent-shell-markdown-reveal-tests--pos "two"))
      (agent-shell-markdown-reveal-tests--move
       (agent-shell-markdown-reveal-tests--pos "*two"))
      (should (= (point) (agent-shell-markdown-reveal-tests--pos "two")))
      ;; Forwards onto markup at the end of the first line.
      (agent-shell-markdown-reveal-tests--move
       (agent-shell-markdown-reveal-tests--pos "e**"))
      (agent-shell-markdown-reveal-tests--move
       (agent-shell-markdown-reveal-tests--pos "**\n"))
      (should (= (point) (agent-shell-markdown-reveal-tests--pos "e**"))))))

(ert-deftest agent-shell-markdown-reveal-point-stays-on-revealed-markup-test ()
  "Point rests on markup that is shown, so it can be edited."
  (agent-shell-markdown-reveal-tests--with-draft "say **hello** now"
    (agent-shell-markdown-reveal-tests--move
     (agent-shell-markdown-reveal-tests--pos "*hello"))
    (should (= (point) (agent-shell-markdown-reveal-tests--pos "*hello")))))

;;; Faces

(ert-deftest agent-shell-markdown-reveal-faces-test ()
  "Each element's content carries the view renderer's face."
  (dolist (case '(("a **b** c" "b" agent-shell-markdown-bold)
                  ("a __b__ c" "b" agent-shell-markdown-bold)
                  ("a *b* c" "b" agent-shell-markdown-italic)
                  ("a _b_ c" "b" agent-shell-markdown-italic)
                  ("a ~~b~~ c" "b" agent-shell-markdown-strikethrough)
                  ("a `b` c" "b" agent-shell-markdown-inline-code)
                  ("a [b](https://example.com) c" "b" agent-shell-markdown-link)
                  ("# Big\nbody" "Big" agent-shell-markdown-header-1)
                  ("text\n### Mid\n" "Mid" agent-shell-markdown-header-3)))
    (agent-shell-markdown-reveal-tests--with-draft (nth 0 case)
      (agent-shell-markdown-reveal-tests--move (point-max))
      (should (memq (nth 2 case)
                    (agent-shell-markdown-reveal-tests--faces-at
                     (agent-shell-markdown-reveal-tests--pos (nth 1 case))))))))

(ert-deftest agent-shell-markdown-reveal-visible-text-test ()
  "Only markup is hidden: links lose brackets and URL, headers their hashes."
  (dolist (case '(("a [docs](https://example.com) c" "a docs c")
                  ("x\n## Title\ny" "x\nTitle\ny")
                  ("a `code` b" "a code b")
                  ("a `` `x` `` b" "a `x` b")
                  ("a ~~b~~ c" "a b c")))
    (agent-shell-markdown-reveal-tests--with-draft (concat "z " (nth 0 case))
      (should (equal (agent-shell-markdown-reveal-tests--visible)
                     (concat "z " (nth 1 case)))))))

(ert-deftest agent-shell-markdown-reveal-fenced-block-test ()
  "A fenced block's body gets the block face and its fences stay visible."
  (agent-shell-markdown-reveal-tests--with-draft "x\n```elisp\n(a **b**)\n```\ny"
    (should (equal (agent-shell-markdown-reveal-tests--visible)
                   "x\n```elisp\n(a **b**)\n```\ny"))
    (should (memq 'agent-shell-markdown-source-block
                  (agent-shell-markdown-reveal-tests--faces-at
                   (agent-shell-markdown-reveal-tests--pos "(a"))))
    (should-not (memq 'agent-shell-markdown-bold
                      (agent-shell-markdown-reveal-tests--faces-at
                       (agent-shell-markdown-reveal-tests--pos "b**"))))))

(ert-deftest agent-shell-markdown-reveal-blockquote-test ()
  "A blockquote line carries the blockquote face."
  (agent-shell-markdown-reveal-tests--with-draft "x\n> quoted\ny"
    (should (memq 'agent-shell-markdown-blockquote
                  (agent-shell-markdown-reveal-tests--faces-at
                   (agent-shell-markdown-reveal-tests--pos "quoted"))))
    (should-not (agent-shell-markdown-reveal-tests--faces-at
                 (agent-shell-markdown-reveal-tests--pos "y")))))

;;; What stays raw

(ert-deftest agent-shell-markdown-reveal-leaves-code-raw-test ()
  "Markup inside an inline code span is not styled."
  (agent-shell-markdown-reveal-tests--with-draft "z a `**x** [l](u)` b"
    (should (equal (agent-shell-markdown-reveal-tests--visible) "z a **x** [l](u) b"))
    (should-not (memq 'agent-shell-markdown-bold
                      (agent-shell-markdown-reveal-tests--faces-at
                       (agent-shell-markdown-reveal-tests--pos "x"))))))

(ert-deftest agent-shell-markdown-reveal-leaves-plain-words-raw-test ()
  "Intraword underscores, a lone glob star and prompt tokens stay raw."
  (dolist (text '("z snake_case_name here"
                  "z ls src/*.el"
                  "z /review @src/a_b_c.el ^opus"
                  "z - item one\nz - item two"
                  "z | a | b |\n|---|---|"
                  "z ![alt](image.png)"))
    (agent-shell-markdown-reveal-tests--with-draft text
      (should (equal (agent-shell-markdown-reveal-tests--visible) text))
      (should-not (agent-shell-markdown-reveal-tests--overlays)))))

(ert-deftest agent-shell-markdown-reveal-ignores-escaped-delimiters-test ()
  "A backslash-escaped delimiter neither opens nor closes emphasis.
The backslash itself is hidden, as the view renderer drops it, and
shows again with point on it."
  (agent-shell-markdown-reveal-tests--with-draft "z \\*not italic\\* here"
    (should (equal (agent-shell-markdown-reveal-tests--visible) "z *not italic* here"))
    (should-not (memq 'agent-shell-markdown-italic
                      (agent-shell-markdown-reveal-tests--faces-at
                       (agent-shell-markdown-reveal-tests--pos "not"))))
    (agent-shell-markdown-reveal-tests--move
     (agent-shell-markdown-reveal-tests--pos "*not"))
    (should (equal (agent-shell-markdown-reveal-tests--visible) "z \\*not italic* here"))))

(ert-deftest agent-shell-markdown-reveal-matches-view-renderer-test ()
  "The hidden markup and faces match what the view renderer draws.
Compares the visible text and per-char emphasis faces with
`agent-shell-markdown-convert' on the same markdown."
  (let ((faces '(agent-shell-markdown-bold agent-shell-markdown-italic
                 agent-shell-markdown-strikethrough agent-shell-markdown-inline-code
                 agent-shell-markdown-link)))
    (dolist (text '("z a **b** c"
                    "z a _b_ and *c*"
                    "z ~~gone~~ now"
                    "z **`let*` form**"
                    "z see [docs](https://example.com) now"
                    "z snake_case_name"
                    "z ls src/*.el"
                    "z **bold _it_ more**"
                    "z a `**x**` b"
                    "z 中**粗体**文"
                    "z a * b *"
                    "z **a *b* c**"
                    "z *a **b** c*"
                    "z ***x***"
                    "z **let\\***"
                    "z *a\\*b*"
                    "z \\[x](y)"
                    "z [a `b`](u)"
                    "z **[l](u)**"))
      (let ((rendered (agent-shell-markdown-convert text)))
        (agent-shell-markdown-reveal-tests--with-draft text
          (should (equal (agent-shell-markdown-reveal-tests--visible)
                         (substring-no-properties rendered)))
          (let ((visible (seq-remove #'invisible-p
                                     (number-sequence (point-min) (1- (point-max))))))
            (seq-do-indexed
             (lambda (pos index)
               (let ((ours (seq-intersection
                            faces (agent-shell-markdown-reveal-tests--faces-at pos)))
                     (theirs (seq-intersection
                              faces (ensure-list
                                     (get-text-property index 'face rendered)))))
                 (should (equal (list text index (seq-sort #'string< ours))
                                (list text index (seq-sort #'string< theirs))))))
             visible)))))))

;;; Buffer text stays clean

(ert-deftest agent-shell-markdown-reveal-leaves-text-unpropertized-test ()
  "The draft's text is unchanged and carries no text properties."
  (let ((text "z **b** _i_ ~~s~~ `c` [l](u)\n# H\n> q\n```\ncode\n```\n"))
    (agent-shell-markdown-reveal-tests--with-draft text
      (agent-shell-markdown-reveal-tests--move
       (agent-shell-markdown-reveal-tests--pos "b"))
      (should (agent-shell-markdown-reveal-tests--overlays))
      (should (equal (buffer-string) text))
      (should (equal-including-properties (buffer-string) text)))))

;;; Edits

(ert-deftest agent-shell-markdown-reveal-edit-breaks-element-test ()
  "Deleting a delimiter removes the element's overlays."
  (agent-shell-markdown-reveal-tests--with-draft "z **bold** y"
    (should (agent-shell-markdown-reveal-tests--overlays))
    (goto-char (agent-shell-markdown-reveal-tests--pos "**" 1))
    (delete-char 1)
    (should (equal (buffer-string) "z *bold** y"))
    (should-not (memq 'agent-shell-markdown-bold
                      (agent-shell-markdown-reveal-tests--faces-at
                       (agent-shell-markdown-reveal-tests--pos "bold"))))
    (should-not (seq-some (lambda (overlay) (overlay-get overlay 'invisible))
                          (agent-shell-markdown-reveal-tests--overlays)))))

(ert-deftest agent-shell-markdown-reveal-edit-creates-element-test ()
  "Typing a closing delimiter creates the element, revealed at point."
  (agent-shell-markdown-reveal-tests--with-draft "z **bold* y"
    (should-not (agent-shell-markdown-reveal-tests--overlays))
    (goto-char (agent-shell-markdown-reveal-tests--pos "* y"))
    (insert "*")
    (run-hooks 'post-command-hook)
    (should (memq 'agent-shell-markdown-bold
                  (agent-shell-markdown-reveal-tests--faces-at
                   (agent-shell-markdown-reveal-tests--pos "bold"))))
    ;; Point sits inside the new element, so its markup shows.
    (should (equal (agent-shell-markdown-reveal-tests--visible) "z **bold** y"))
    (agent-shell-markdown-reveal-tests--move (point-max))
    (should (equal (agent-shell-markdown-reveal-tests--visible) "z bold y"))))

(ert-deftest agent-shell-markdown-reveal-rebuild-keeps-point-element-open-test ()
  "An edit inside an element rebuilds it without hiding its markup."
  (agent-shell-markdown-reveal-tests--with-draft "z **bold** y"
    (agent-shell-markdown-reveal-tests--move
     (agent-shell-markdown-reveal-tests--pos "ld"))
    (insert "X")
    (should (equal (agent-shell-markdown-reveal-tests--visible) "z **boXld** y"))))

(ert-deftest agent-shell-markdown-reveal-large-draft-debounces-test ()
  "Above the size limit an edit schedules a rebuild instead of running it."
  (let ((agent-shell-markdown-reveal--sync-limit 10))
    (agent-shell-markdown-reveal-tests--with-draft "z **bold** and more"
      (should (agent-shell-markdown-reveal-tests--overlays))
      (goto-char (point-max))
      (insert " **new**")
      (should agent-shell-markdown-reveal--timer)
      (should-not (memq 'agent-shell-markdown-bold
                        (agent-shell-markdown-reveal-tests--faces-at
                         (agent-shell-markdown-reveal-tests--pos "new"))))
      (agent-shell-markdown-reveal--rebuild-from-timer (current-buffer))
      (should-not agent-shell-markdown-reveal--timer)
      (should (memq 'agent-shell-markdown-bold
                    (agent-shell-markdown-reveal-tests--faces-at
                     (agent-shell-markdown-reveal-tests--pos "new"))))
      ;; Disabling cancels a pending rebuild.
      (insert " more")
      (let ((timer agent-shell-markdown-reveal--timer))
        (should timer)
        (agent-shell-markdown-reveal-mode -1)
        (should-not agent-shell-markdown-reveal--timer)
        (should-not (memq timer timer-idle-list))))))

(ert-deftest agent-shell-markdown-reveal-after-change-preserves-match-data-test ()
  "An edit does not clobber the caller's match data."
  (agent-shell-markdown-reveal-tests--with-draft "z **bold** y"
    (goto-char (point-min))
    (should (re-search-forward "bold" nil t))
    (let ((data (match-data)))
      (goto-char (point-max))
      (insert " **more**")
      (should (equal (match-data) data)))))

;;; Lifecycle

(ert-deftest agent-shell-markdown-reveal-disable-cleans-up-test ()
  "Disabling the mode removes every overlay and the invisibility entry."
  (agent-shell-markdown-reveal-tests--with-draft "z **b** `c`\n# h"
    (should (agent-shell-markdown-reveal-tests--overlays))
    (should (memq 'agent-shell-markdown-reveal buffer-invisibility-spec))
    (agent-shell-markdown-reveal-mode -1)
    (should-not (agent-shell-markdown-reveal-tests--overlays))
    (should-not (and (listp buffer-invisibility-spec)
                     (memq 'agent-shell-markdown-reveal buffer-invisibility-spec)))
    (should-not (memq #'agent-shell-markdown-reveal--after-change after-change-functions))
    (should-not (memq #'agent-shell-markdown-reveal--post-command post-command-hook))
    (should-not (memq #'agent-shell-markdown-reveal--record-point pre-command-hook))
    (should (equal (agent-shell-markdown-reveal-tests--visible) "z **b** `c`\n# h"))))

(ert-deftest agent-shell-markdown-reveal-major-mode-change-cleans-up-test ()
  "Switching major mode leaves no overlays behind."
  (agent-shell-markdown-reveal-tests--with-draft "z **b**"
    (should (agent-shell-markdown-reveal-tests--overlays))
    (fundamental-mode)
    (should-not (agent-shell-markdown-reveal-tests--overlays))))

;;; Lists

(ert-deftest agent-shell-markdown-reveal-list-markers-test ()
  "Preview nested bullets, numbers and tasks without rewriting the draft."
  (let ((text "intro\n- **bold**\n  * nested\n    + deep\n1. one\n2) two\n- [ ] todo\n- [X] done"))
    (agent-shell-markdown-reveal-tests--with-draft text
      (dolist (case '(("- **" "•") ("* nested" "◦") ("+ deep" "•")
                      ("- [ ]" "□") ("- [X]" "✓")))
        (should (equal (get-char-property (agent-shell-markdown-reveal-tests--pos (car case))
                                          'display)
                       (cadr case))))
      (dolist (marker '("1." "2)"))
        (should (memq 'agent-shell-markdown-list-marker
                      (agent-shell-markdown-reveal-tests--faces-at
                       (agent-shell-markdown-reveal-tests--pos marker)))))
      (should (memq 'agent-shell-markdown-list-done
                    (agent-shell-markdown-reveal-tests--faces-at
                     (agent-shell-markdown-reveal-tests--pos "done"))))
      (should (memq 'agent-shell-markdown-bold
                    (agent-shell-markdown-reveal-tests--faces-at
                     (agent-shell-markdown-reveal-tests--pos "bold"))))
      (should (equal-including-properties text (buffer-string))))))

(ert-deftest agent-shell-markdown-reveal-list-selection-test ()
  "Reveal just the edited or selected lines when the predicate allows it."
  (let ((transient-mark-mode t)
        (agent-shell-markdown-reveal-predicate #'ignore))
    (agent-shell-markdown-reveal-tests--with-draft "- [x] first\n- second\n- third"
      (let ((second (agent-shell-markdown-reveal-tests--pos "- second")))
        (agent-shell-markdown-reveal-tests--move 7)
        (should (equal (get-char-property 1 'display) "✓"))
        (setq agent-shell-markdown-reveal-predicate nil)
        (run-hooks 'post-command-hook)
        (should-not (get-char-property 1 'display))
        (should-not (invisible-p 4))
        (should (equal (get-char-property second 'display) "•"))
        (set-mark (point))
        (agent-shell-markdown-reveal-tests--move (+ second 3))
        (should-not (get-char-property 1 'display))
        (should-not (get-char-property second 'display))
        (deactivate-mark)
        (agent-shell-markdown-reveal-tests--move (point-max))
        (should (equal (get-char-property 1 'display) "✓"))
        (should (equal (get-char-property second 'display) "•"))))))

(ert-deftest agent-shell-markdown-reveal-list-edit-test ()
  "Editing a checkbox updates the preview and leaves literal lines alone."
  (let ((agent-shell-markdown-reveal-predicate #'ignore))
    (agent-shell-markdown-reveal-tests--with-draft "- [ ] task\n```\n- code\n```\n\\- literal\n---\n**-** text"
      (goto-char 4)
      (delete-char 1)
      (insert "x")
      (should (equal (get-char-property 1 'display) "✓"))
      (dolist (literal '("- code" "- literal" "---" "-**"))
        (should-not (get-char-property (agent-shell-markdown-reveal-tests--pos literal)
                                       'display))))))

;;; Compose buffer wiring

(defmacro agent-shell-markdown-reveal-tests--with-compose (&rest body)
  "Run BODY in a fresh `agent-shell-viewport-edit-mode' buffer."
  (declare (indent 0) (debug t))
  `(with-temp-buffer
     (cl-letf (((symbol-function 'agent-shell-viewport--update-header) #'ignore))
       (agent-shell-viewport-edit-mode)
       ,@body)))

(ert-deftest agent-shell-markdown-reveal-compose-enables-mode-when-on-test ()
  "The compose buffer enables the mode only when the option is on."
  (let ((agent-shell-viewport-compose-markdown-reveal t))
    (agent-shell-markdown-reveal-tests--with-compose
      (should agent-shell-markdown-reveal-mode)
      (insert "z **b** y")
      (should (equal (agent-shell-markdown-reveal-tests--visible) "z b y"))))
  (let ((agent-shell-viewport-compose-markdown-reveal nil))
    (agent-shell-markdown-reveal-tests--with-compose
      (should-not agent-shell-markdown-reveal-mode)
      (insert "z **b** y")
      (should-not (agent-shell-markdown-reveal-tests--overlays)))))

(ert-deftest agent-shell-markdown-reveal-compose-spacer-test ()
  "Keep one visible newline above the draft as leading markup toggles."
  (let ((agent-shell-header-style 'text)
        (agent-shell-viewport-compose-markdown-reveal t)
        (agent-shell-markdown-reveal-predicate #'ignore))
    (agent-shell-markdown-reveal-tests--with-compose
      (agent-shell-viewport--sync-layout-spacer)
      (insert "# **Title**")
      (cl-flet ((check-spacer (pos)
                  (let ((spacer agent-shell-viewport--layout-spacer-overlay))
                    (should (equal (overlay-get spacer 'after-string) "\n"))
                    (should (= (overlay-start spacer) (overlay-end spacer) pos))
                    (should-not (invisible-p pos))
                    (should (equal (buffer-string) "# **Title**")))))
        (check-spacer 5)
        (agent-shell-viewport--sync-layout-spacer)
        (check-spacer 5)
        (setq agent-shell-markdown-reveal-predicate nil)
        (agent-shell-markdown-reveal-tests--move 6)
        (check-spacer 1)
        (setq agent-shell-markdown-reveal-predicate #'ignore)
        (run-hooks 'post-command-hook)
        (check-spacer 5)
        (agent-shell-markdown-reveal-mode -1)
        (check-spacer 1)))))

(ert-deftest agent-shell-markdown-reveal-compose-list-edit-still-works-test ()
  "RET still continues a bullet list with the mode on."
  (let ((agent-shell-viewport-compose-markdown-reveal t))
    (agent-shell-markdown-reveal-tests--with-compose
      (insert "- **first** item")
      (call-interactively #'newline)
      (should (equal (buffer-string) "- **first** item\n- ")))))

(ert-deftest agent-shell-markdown-reveal-compose-view-mode-cleans-up-test ()
  "Leaving compose for view mode drops the overlays."
  (let ((agent-shell-viewport-compose-markdown-reveal t))
    (agent-shell-markdown-reveal-tests--with-compose
      (insert "z **b** y")
      (should (agent-shell-markdown-reveal-tests--overlays))
      (agent-shell-viewport-view-mode)
      (should-not (agent-shell-markdown-reveal-tests--overlays)))))

(provide 'agent-shell-markdown-reveal-tests)

;;; agent-shell-markdown-reveal-tests.el ends here
