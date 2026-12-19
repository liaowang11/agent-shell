;;; agent-shell-markdown-reveal.el --- Live markdown preview while composing  -*- lexical-binding: t; -*-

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
;; A minor mode previewing markdown in a buffer being edited, such as
;; the viewport compose buffer.  Markup is hidden and its content drawn
;; with the faces the view renderer uses (see `agent-shell-markdown'),
;; while the markup of the element at point is shown so it can be
;; edited.
;;
;; Everything is drawn with overlays, so the buffer text, which is
;; read with `buffer-string' when a prompt is sent, never changes and
;; never carries text properties from this mode.
;;
;; Report issues at https://github.com/xenodium/agent-shell/issues
;;
;; Support the work https://github.com/sponsors/xenodium

;;; Code:

(require 'agent-shell-markdown)
(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)

(defcustom agent-shell-viewport-compose-markdown-reveal nil
  "Non-nil previews markdown in the viewport compose buffer while editing.

Markup such as `**' or `[...](url)' is hidden and its content styled
as the sent prompt will be, while the markup of the element at point
stays visible for editing.  See `agent-shell-markdown-reveal-mode'."
  :type 'boolean
  :group 'agent-shell)

(defconst agent-shell-markdown-reveal--sync-limit 10000
  "Buffer size, in chars, above which a rebuild waits for idle time.
Smaller buffers are rebuilt on every change, so the preview never
lags behind typing.  A rebuild of 10000 chars dense with markup takes
roughly 30ms, about as long as a keystroke can wait unnoticed.")

(defconst agent-shell-markdown-reveal--idle-delay 0.3
  "Idle seconds before rebuilding a buffer above the size limit.
See `agent-shell-markdown-reveal--sync-limit'.")

(defvar agent-shell-markdown-reveal-predicate nil
  "Function deciding whether markup may be revealed right now, or nil.

Called with no arguments in the buffer after each command.  While it
returns nil, every element stays rendered, whatever point and the
region are on.  Nil reveals always.

For example, to keep the rendered text still under `evil' normal-state
motions and reveal markup only while typing or selecting:

  (setq agent-shell-markdown-reveal-predicate
        (lambda () (not (evil-normal-state-p))))")

(defvar agent-shell-markdown-reveal-mode)

(defvar-local agent-shell-markdown-reveal--after-update-hook nil
  "Hook run after markup visibility changes, including mode shutdown.")

(defvar-local agent-shell-markdown-reveal--timer nil
  "Idle timer for a pending rebuild, or nil.")

(defvar-local agent-shell-markdown-reveal--revealed nil
  "Element overlays whose markup is currently shown.")

(defvar-local agent-shell-markdown-reveal--point-before nil
  "Where point was before the current command, or nil.")

;;; Recognition
;;
;; The view renderer finds nested emphasis such as "**a *b* c**" only
;; because each pass deletes the markup it styles and the passes repeat
;; until nothing changes.  To match it, recognition runs on a scratch
;; copy of the buffer whose chars carry their source position on
;; `agent-shell-markdown-reveal-source'.  Markup is deleted from the
;; copy as the renderer deletes it, and every element is reported in
;; source positions, read back off the chars that remain.

(defun agent-shell-markdown-reveal--source (position)
  "Return the source position of the scratch char at POSITION."
  (get-text-property position 'agent-shell-markdown-reveal-source))

(defun agent-shell-markdown-reveal--source-runs (start end)
  "Return the source positions of scratch chars START..END as ranges.
Chars that were adjacent in the source share one (START . END) range.

For example, if the scratch chars 3..6 came from source positions 3,
4, 9 and 10, this returns ((3 . 5) (9 . 11))."
  (let ((runs '()))
    (dolist (source (mapcar #'agent-shell-markdown-reveal--source
                            (number-sequence start (1- end))))
      (if (and runs (= (cdar runs) source))
          (setcdr (car runs) (1+ source))
        (push (cons source (1+ source)) runs)))
    (nreverse runs)))

(defun agent-shell-markdown-reveal--source-range (start end)
  "Return the source range spanned by scratch chars START..END, or nil.
For example, scratch chars from source positions 3 and 9 span (3 . 10)."
  (when (< start end)
    (cons (agent-shell-markdown-reveal--source start)
          (1+ (agent-shell-markdown-reveal--source (1- end))))))

(cl-defun agent-shell-markdown-reveal--make-element (&key markup content face)
  "Return an element hiding MARKUP and facing CONTENT with FACE.
MARKUP is a list of scratch (START . END) ranges and CONTENT one
scratch range, or nil; the element holds their source positions (see
`agent-shell-markdown-reveal--elements')."
  (list (cons :markup (seq-mapcat
                       (lambda (range)
                         (agent-shell-markdown-reveal--source-runs
                          (car range) (cdr range)))
                       markup))
        (cons :content (when content
                         (agent-shell-markdown-reveal--source-range
                          (car content) (cdr content))))
        (cons :face face)))

(defun agent-shell-markdown-reveal--source-block-elements (source-blocks)
  "Return elements facing each complete block in SOURCE-BLOCKS.
SOURCE-BLOCKS are descriptors from `agent-shell-markdown--source-blocks'.
The fences stay visible, so nothing is hidden."
  (seq-keep (lambda (block)
              (when (map-elt block :complete)
                (agent-shell-markdown-reveal--make-element
                 :content (cons (map-nested-elt block '(:block :start))
                                (map-nested-elt block '(:block :end)))
                 :face 'agent-shell-markdown-source-block)))
            source-blocks))

(cl-defun agent-shell-markdown-reveal--encode-escapes (&key avoid-ranges)
  "Swap each backslash escape such as `\\*' for a placeholder char.
Returns an element hiding each backslash.

The placeholder, `agent-shell-markdown--escape-placeholder', carries
the escaped char's source position and is no markup char, so the later
passes treat an escaped delimiter as text, as
`agent-shell-markdown--encode-escapes' arranges for the view renderer.
Escapes inside AVOID-RANGES (code, where a backslash is literal) are
left alone.

For example, \"\\\\*a\\\\*\" yields two elements, one per backslash."
  (let ((elements '()))
    (goto-char (point-min))
    (while (re-search-forward agent-shell-markdown--escape-regexp nil t)
      (if-let* ((avoid (agent-shell-markdown-in-avoid-range-p
                        (match-beginning 0) (match-end 0) avoid-ranges)))
          (goto-char (cdr avoid))
        (let ((start (match-beginning 0))
              (source (agent-shell-markdown-reveal--source (match-beginning 1))))
          (push (agent-shell-markdown-reveal--make-element
                 :markup (list (cons start (1+ start))))
                elements)
          (delete-region start (match-end 0))
          (insert (propertize (char-to-string agent-shell-markdown--escape-placeholder)
                              'agent-shell-markdown-reveal-source source)))))
    elements))

(cl-defun agent-shell-markdown-reveal--emphasis-pass (&key regexp face avoid-ranges valid-p)
  "Return elements for the emphasis spans REGEXP matches, deleting their markup.

REGEXP's group 1 spans the whole construct; group 2, or group 3 when 2
did not participate, spans the content.  Spans inside or reaching into
AVOID-RANGES are skipped, as is any span for which VALID-P, called with
the markup start and end, returns nil.  Each element faces its content
with FACE and hides the delimiters on either side.

This is the loop in `agent-shell-markdown--replace-bolds',
`agent-shell-markdown--replace-italics' and
`agent-shell-markdown--replace-strikethroughs', recording an element
where those call `agent-shell-markdown--emphasize-span'."
  (let ((elements '()))
    (goto-char (point-min))
    (while (re-search-forward regexp nil t)
      (let* ((markup-start (match-beginning 1))
             (markup-end (match-end 1))
             (content-start (or (match-beginning 2) (match-beginning 3)))
             (content-end (or (match-end 2) (match-end 3)))
             (avoid (agent-shell-markdown-in-avoid-range-p
                     markup-start markup-end avoid-ranges)))
        (cond
         (avoid
          (goto-char (cdr avoid)))
         ((or (agent-shell-markdown--straddles-avoid-range-p
               markup-start markup-end avoid-ranges)
              (and valid-p (not (funcall valid-p markup-start markup-end))))
          (goto-char (1+ markup-start)))
         (t
          (push (agent-shell-markdown-reveal--make-element
                 :markup (list (cons markup-start content-start)
                               (cons content-end markup-end))
                 :content (cons content-start content-end)
                 :face face)
                elements)
          (delete-region content-end markup-end)
          (delete-region markup-start content-start)
          (goto-char (+ markup-start (- content-end content-start)))))))
    elements))

(cl-defun agent-shell-markdown-reveal--bold-pass (&key avoid-ranges)
  "Return elements for `**X**' / `__X__' spans outside AVOID-RANGES.
Follows `agent-shell-markdown--replace-bolds'.

For example, \"a **b** c\" yields one element facing \"b\"."
  (agent-shell-markdown-reveal--emphasis-pass
   :regexp (rx (group
                (or (seq "**" (group (one-or-more
                                      (agent-shell-markdown--emphasis-content "*")))
                         "**")
                    (seq "__" (group (one-or-more
                                      (agent-shell-markdown--emphasis-content "_")))
                         "__"))))
   :face 'agent-shell-markdown-bold
   :avoid-ranges avoid-ranges
   :valid-p (lambda (markup-start markup-end)
              (and (agent-shell-markdown--emphasis-delimiter-p
                    :position markup-start :length 2 :opening t)
                   (agent-shell-markdown--emphasis-delimiter-p
                    :position (- markup-end 2) :length 2)))))

(cl-defun agent-shell-markdown-reveal--italic-pass (&key avoid-ranges)
  "Return elements for `*X*' / `_X_' spans outside AVOID-RANGES.
Follows `agent-shell-markdown--replace-italics': a delimiter that is
part of a longer run, such as either star of \"**b**\", is left to the
bold pass, and intraword underscores stay literal.

For example, \"a _b_ c\" yields one element facing \"b\", while
\"snake_case_name\" yields none."
  (agent-shell-markdown-reveal--emphasis-pass
   :regexp (rx (group
                (or (seq "*" (group (one-or-more
                                     (agent-shell-markdown--emphasis-content "*")))
                         "*")
                    (seq "_" (group (one-or-more
                                     (agent-shell-markdown--emphasis-content "_")))
                         "_"))))
   :face 'agent-shell-markdown-italic
   :avoid-ranges avoid-ranges
   :valid-p (lambda (markup-start markup-end)
              (not (or (eq (char-before markup-start) (char-after markup-start))
                       (eq (char-after markup-end) (char-before markup-end))
                       (not (and (agent-shell-markdown--emphasis-delimiter-p
                                  :position markup-start :length 1 :opening t)
                                 (agent-shell-markdown--emphasis-delimiter-p
                                  :position (1- markup-end) :length 1))))))))

(cl-defun agent-shell-markdown-reveal--strikethrough-pass (&key avoid-ranges)
  "Return elements for `~~X~~' spans outside AVOID-RANGES.
Follows `agent-shell-markdown--replace-strikethroughs', which applies
no flanking rules.

For example, \"a ~~b~~ c\" yields one element facing \"b\"."
  (agent-shell-markdown-reveal--emphasis-pass
   :regexp (rx (group "~~" (group (one-or-more
                                   (agent-shell-markdown--emphasis-content "~")))
                      "~~"))
   :face 'agent-shell-markdown-strikethrough
   :avoid-ranges avoid-ranges))

(cl-defun agent-shell-markdown-reveal--header-pass (&key avoid-ranges)
  "Return elements for ATX headers outside AVOID-RANGES.

Hides the `#' run and the blanks around it and faces the title by
level, as `agent-shell-markdown--replace-headers' renders a complete
header: a header ending the buffer counts, since a draft has no
trailing newline while it is typed.  Blockquote markers before the
`#'s stay visible.

For example, \"## Title\" yields one element hiding \"## \" and facing
\"Title\" with `agent-shell-markdown-header-2'."
  (let ((elements '()))
    (goto-char (point-min))
    (while (re-search-forward
            (rx bol
                (group (zero-or-more
                        (regexp agent-shell-markdown--blockquote-marker-regexp)))
                (zero-or-more blank) (group (one-or-more "#"))
                (one-or-more blank)
                (group (one-or-more (not (any "\n"))))
                (or "\n" eos))
            nil t)
      (if-let* ((avoid (agent-shell-markdown-in-avoid-range-p
                        (match-end 1) (match-end 0) avoid-ranges)))
          (goto-char (max (point) (cdr avoid)))
        (push (agent-shell-markdown-reveal--make-element
               :markup (list (cons (match-end 1) (match-beginning 3)))
               :content (cons (match-beginning 3) (match-end 3))
               :face (intern (format "agent-shell-markdown-header-%d"
                                     (min (- (match-end 2) (match-beginning 2)) 6))))
              elements)))
    elements))

(cl-defun agent-shell-markdown-reveal--inline-code-pass (&key avoid-ranges)
  "Return elements for closed inline code spans outside AVOID-RANGES.

Spans pair as in `agent-shell-markdown--style-inline-code': a run of
backticks closes on the next run of the same length on its line, and
one space is dropped from each side of a body that starts and ends
with one.  An unclosed run is left alone, as it is while typing.

For example, \"a `b` c\" yields one element facing \"b\" and hiding
both backticks."
  (let ((elements '()))
    (goto-char (point-min))
    (while-let ((span (agent-shell-markdown--next-code-span
                       :avoid-ranges avoid-ranges)))
      (when (map-elt span :end)
        (let* ((padding (if (string-match-p
                             "\\` .*[^ ].* \\'"
                             (buffer-substring-no-properties
                              (map-elt span :body-start) (map-elt span :body-end)))
                            1
                          0))
               (body-start (+ (map-elt span :body-start) padding))
               (body-end (- (map-elt span :body-end) padding)))
          (push (agent-shell-markdown-reveal--make-element
                 :markup (list (cons (map-elt span :start) body-start)
                               (cons body-end (map-elt span :end)))
                 :content (cons body-start body-end)
                 :face 'agent-shell-markdown-inline-code)
                elements))))
    elements))

(cl-defun agent-shell-markdown-reveal--link-pass (&key avoid-ranges)
  "Return elements for `[title](url)' links outside AVOID-RANGES.

The title is faced as a link and the brackets and `(url)' are hidden,
as `agent-shell-markdown--replace-links' renders them.  Images
\(`![alt](src)') stay raw.

For example, \"see [docs](https://example.com)\" yields one element
facing \"docs\"."
  (let ((elements '())
        (regexp (agent-shell-markdown--link-markup-regexp)))
    (goto-char (point-min))
    (while (re-search-forward regexp nil t)
      (let* ((markup-start (match-beginning 0))
             (markup-end (match-end 0))
             (image (eq (char-before markup-start) ?!))
             (avoid (unless image
                      (agent-shell-markdown-in-avoid-range-p
                       markup-start markup-end avoid-ranges))))
        (cond
         (avoid (goto-char (cdr avoid)))
         (image nil)
         (t
          (push (agent-shell-markdown-reveal--make-element
                 :markup (list (cons markup-start (match-beginning 1))
                               (cons (match-end 1) markup-end))
                 :content (cons (match-beginning 1) (match-end 1))
                 :face 'agent-shell-markdown-link)
                elements)))))
    elements))

(cl-defun agent-shell-markdown-reveal--blockquote-pass (&key avoid-ranges)
  "Return elements facing `>' lines outside AVOID-RANGES as blockquotes.
Nothing is hidden: the `>' markers stay as typed.

For example, \"> quoted\" yields one element facing the whole line."
  (let ((elements '()))
    (goto-char (point-min))
    (while (re-search-forward
            (rx bol (zero-or-more blank)
                ">" (zero-or-more (any " \t>"))
                (zero-or-more (not (any "\n"))))
            nil t)
      (unless (agent-shell-markdown-in-avoid-range-p
               (match-beginning 0) (match-end 0) avoid-ranges)
        (push (agent-shell-markdown-reveal--make-element
               :content (cons (match-beginning 0) (match-end 0))
               :face 'agent-shell-markdown-blockquote)
              elements))
      (forward-line 1))
    elements))

(defun agent-shell-markdown-reveal--list-elements (source-ranges)
  "Collect list items outside fenced SOURCE-RANGES before scratch edits.
Read the original lines so escaped or emphasized markers stay literal."
  (let (elements)
    (goto-char (point-min))
    (while (re-search-forward agent-shell-markdown--list-item-regexp nil t)
      (let ((start (match-beginning 2))
            (end (match-end 2))
            (body (match-end 3))
            (line-end (match-end 0))
            (indent (- (match-end 1) (match-beginning 1))))
        (unless (agent-shell-markdown-in-avoid-range-p start end source-ranges)
          (if (> (- end start) 1)
              (push (agent-shell-markdown-reveal--make-element
                     :content (cons start end) :face 'agent-shell-markdown-list-marker)
                    elements)
            (let* ((box (agent-shell-markdown--list-checkbox body))
                   (done (and box (not (equal box " "))))
                   (glyph (cond (done agent-shell-markdown-list-checkbox-checked)
                                (box agent-shell-markdown-list-checkbox-unchecked)
                                (t (agent-shell-markdown--list-bullet (/ indent 2)))))
                   (tail (if box (+ body 3) end)))
              ;; Replace the first char and hide the rest of a task marker.
              ;; This keeps point off the hidden part in normal state.
              (push (cons (cons :glyph glyph)
                          (agent-shell-markdown-reveal--make-element
                           :markup (if box (list (cons start end) (cons end tail))
                                     (list (cons start end)))
                           :content (cons tail line-end)
                           :face (and done 'agent-shell-markdown-list-done)))
                    elements))))))
    elements))

(defun agent-shell-markdown-reveal--free-markers (ranges)
  "Detach the markers in RANGES, a sequence of (START . END) conses.
A rebuild runs on every keystroke; detached markers stop costing
the scratch buffer's edits anything right away."
  (seq-doseq (range ranges)
    (set-marker (car range) nil)
    (set-marker (cdr range) nil)))

(defun agent-shell-markdown-reveal--elements ()
  "Return every markdown element in the current buffer.

Each element is an alist in buffer positions:

  ((:markup . RANGES)    (START . END) ranges hidden away from point
   (:content . RANGE)    (START . END) range drawn with FACE, or nil
   (:face . FACE)         optional content face
   (:glyph . STRING))     optional replacement for the first markup range

The passes run in the view renderer's order (see
`agent-shell-markdown-replace-markup') on a scratch copy of the buffer.
Nothing inside code is styled: fenced blocks and inline code bodies are
avoid-ranges for every other pass, as in the view renderer."
  (let ((text (buffer-substring-no-properties (point-min) (point-max)))
        (offset (point-min)))
    (with-temp-buffer
      (insert text)
      (dotimes (index (length text))
        (put-text-property (1+ index) (+ 2 index)
                           'agent-shell-markdown-reveal-source (+ offset index)))
      (let* ((case-fold-search nil)
             (source-blocks (agent-shell-markdown--source-blocks))
             (source-ranges (agent-shell-markdown--source-block-ranges source-blocks))
             (inline-ranges (agent-shell-markdown--make-markers
                             (agent-shell-markdown--inline-code-ranges
                              :avoid-ranges source-ranges)))
             (avoid-ranges (agent-shell-markdown-sort-ranges source-ranges inline-ranges))
             (elements (append
                        (agent-shell-markdown-reveal--source-block-elements source-blocks)
                        (agent-shell-markdown-reveal--list-elements source-ranges)
                        (agent-shell-markdown-reveal--encode-escapes
                         :avoid-ranges avoid-ranges))))
        (while-let ((found (append (agent-shell-markdown-reveal--italic-pass
                                    :avoid-ranges avoid-ranges)
                                   (agent-shell-markdown-reveal--bold-pass
                                    :avoid-ranges avoid-ranges)
                                   (agent-shell-markdown-reveal--strikethrough-pass
                                    :avoid-ranges avoid-ranges))))
          (setq elements (append found elements)))
        (setq elements (append (agent-shell-markdown-reveal--header-pass
                                :avoid-ranges avoid-ranges)
                               (agent-shell-markdown-reveal--inline-code-pass
                                :avoid-ranges source-ranges)
                               (agent-shell-markdown-reveal--link-pass
                                :avoid-ranges avoid-ranges)
                               (agent-shell-markdown-reveal--blockquote-pass
                                :avoid-ranges avoid-ranges)
                               elements))
        (agent-shell-markdown-reveal--free-markers source-ranges)
        (agent-shell-markdown-reveal--free-markers inline-ranges)
        elements))))

;;; Overlays

(defun agent-shell-markdown-reveal--make-overlay (start end &rest properties)
  "Return a new overlay over START..END carrying PROPERTIES.
The overlay is tagged `agent-shell-markdown-reveal', which is how
`agent-shell-markdown-reveal--remove-overlays' finds it."
  (let ((overlay (make-overlay start end nil t nil)))
    (overlay-put overlay 'agent-shell-markdown-reveal t)
    (while properties
      (overlay-put overlay (pop properties) (pop properties)))
    overlay))

(defun agent-shell-markdown-reveal--decorate (element)
  "Draw ELEMENT (see `agent-shell-markdown-reveal--elements') with overlays.

Each markup range gets an overlay hiding it, the content an overlay
facing it, and, when there is markup, one more overlay spans the whole
element and lists its markup overlays under
`agent-shell-markdown-reveal-markup' so point can reveal them."
  (let ((markup (seq-keep (lambda (range)
                            (when (< (car range) (cdr range))
                              (agent-shell-markdown-reveal--make-overlay
                               (car range) (cdr range)
                               'invisible 'agent-shell-markdown-reveal)))
                          (map-elt element :markup)))
        (content (map-elt element :content)))
    (when-let* ((glyph (map-elt element :glyph))
                (marker (car markup)))
      (overlay-put marker 'invisible nil)
      (overlay-put marker 'agent-shell-markdown-reveal-glyph glyph)
      (overlay-put marker 'display glyph)
      (overlay-put marker 'face 'agent-shell-markdown-list-marker))
    (when (and content (map-elt element :face))
      (agent-shell-markdown-reveal--make-overlay
       (car content) (cdr content) 'face (map-elt element :face)))
    (when markup
      (agent-shell-markdown-reveal--make-overlay
       (seq-min (append (and content (list (car content)))
                        (mapcar #'overlay-start markup)))
       (seq-max (append (and content (list (cdr content)))
                        (mapcar #'overlay-end markup)))
       'agent-shell-markdown-reveal-markup markup))))

(defun agent-shell-markdown-reveal--remove-overlays ()
  "Delete every overlay this mode put in the current buffer."
  (save-restriction
    (widen)
    (dolist (overlay (overlays-in (point-min) (point-max)))
      (when (overlay-get overlay 'agent-shell-markdown-reveal)
        (delete-overlay overlay))))
  (setq agent-shell-markdown-reveal--revealed nil))

(defun agent-shell-markdown-reveal--elements-at (position)
  "Return the element overlays containing POSITION or ending right at it.
Counting an element that ends at POSITION keeps it open while text is
typed at its end.

For example, with point after the last `*' of \"**b**\" the bold
element is returned."
  (seq-uniq
   (seq-filter (lambda (overlay)
                 (overlay-get overlay 'agent-shell-markdown-reveal-markup))
               (append (overlays-at position)
                       (when (> position (point-min))
                         (overlays-at (1- position)))))))

(defun agent-shell-markdown-reveal--elements-in-region ()
  "Return the element overlays the active region overlaps, or nil.
A selection copies markup along with the text, so it shows the markup
of everything it covers rather than only of the element at point.

The char after the region's end counts as covered: `evil' draws its
selection over the char at point, which the region stops short of."
  (when (region-active-p)
    (seq-filter (lambda (overlay)
                  (overlay-get overlay 'agent-shell-markdown-reveal-markup))
                (overlays-in (region-beginning)
                             (min (point-max) (1+ (region-end)))))))

(defun agent-shell-markdown-reveal--set-revealed (element revealed)
  "Show ELEMENT's raw markup when REVEALED, otherwise its preview."
  (dolist (markup (overlay-get element 'agent-shell-markdown-reveal-markup))
    (if-let* ((glyph (overlay-get markup 'agent-shell-markdown-reveal-glyph)))
        (overlay-put markup 'display (unless revealed glyph))
      (overlay-put markup 'invisible (unless revealed 'agent-shell-markdown-reveal)))))

(defun agent-shell-markdown-reveal--update ()
  "Show the markup of the elements at point and hide the rest.
Elements under an active region are shown too, and none are while
`agent-shell-markdown-reveal-predicate' returns nil.  Moving point
runs this from `post-command-hook', where it only toggles visibility
on overlays already drawn, without scanning the buffer."
  (let ((wanted (when (or (not agent-shell-markdown-reveal-predicate)
                          (funcall agent-shell-markdown-reveal-predicate))
                  (seq-uniq
                   (append (agent-shell-markdown-reveal--elements-at (point))
                           (agent-shell-markdown-reveal--elements-in-region))))))
    (dolist (element agent-shell-markdown-reveal--revealed)
      (unless (memq element wanted)
        (agent-shell-markdown-reveal--set-revealed element nil)))
    (dolist (element wanted)
      (agent-shell-markdown-reveal--set-revealed element t))
    (setq agent-shell-markdown-reveal--revealed wanted)
    (run-hooks 'agent-shell-markdown-reveal--after-update-hook)))

(defun agent-shell-markdown-reveal--post-command ()
  "Update what is revealed, then keep point off markup left hidden.
Point only moves here, never from `after-change-functions', where a
command is still in the middle of its edit."
  (agent-shell-markdown-reveal--update)
  (agent-shell-markdown-reveal--step-off-hidden-markup))

(defun agent-shell-markdown-reveal--hidden-p (position)
  "Return non-nil when this mode hides the char at POSITION."
  (and (< position (point-max))
       (eq (get-char-property position 'invisible) 'agent-shell-markdown-reveal)))

(defun agent-shell-markdown-reveal--record-point ()
  "Remember point, for `agent-shell-markdown-reveal--step-off-hidden-markup'."
  (setq agent-shell-markdown-reveal--point-before (point)))

(defun agent-shell-markdown-reveal--step-off-hidden-markup ()
  "Move point off markup that stays hidden, the way the command was going.

The cursor of a point on hidden text is drawn on the next visible
char, so a command would act on text other than the one the cursor
appears to be on.  This only arises while
`agent-shell-markdown-reveal-predicate' keeps markup at point hidden.

Point goes past the markup when it got there moving forwards, and to
the char before it when moving backwards, without leaving the line:
markup opening a line is left forwards and markup closing one
backwards.

For example, with every element rendered, moving right from the space
in \"a **b**\" lands on \"b\" rather than on the first hidden `*'."
  (when (agent-shell-markdown-reveal--hidden-p (point))
    (let ((start (point))
          (end (point))
          (line-start (line-beginning-position))
          (line-end (line-end-position))
          (backwards (and agent-shell-markdown-reveal--point-before
                          (< (point) agent-shell-markdown-reveal--point-before))))
      (while (and (> start line-start)
                  (agent-shell-markdown-reveal--hidden-p (1- start)))
        (setq start (1- start)))
      (while (and (< end line-end)
                  (agent-shell-markdown-reveal--hidden-p end))
        (setq end (1+ end)))
      (goto-char (cond ((= start line-start) end)
                       ((or backwards (= end line-end)) (1- start))
                       (t end))))))

(defun agent-shell-markdown-reveal--rebuild ()
  "Redraw every element in the current buffer, keeping point's open."
  (save-excursion
    (save-restriction
      (widen)
      (save-match-data
        (agent-shell-markdown-reveal--remove-overlays)
        (mapc #'agent-shell-markdown-reveal--decorate
              (agent-shell-markdown-reveal--elements)))))
  (agent-shell-markdown-reveal--update))

(defun agent-shell-markdown-reveal--cancel-timer ()
  "Cancel the pending idle rebuild, if any."
  (when agent-shell-markdown-reveal--timer
    (cancel-timer agent-shell-markdown-reveal--timer)
    (setq agent-shell-markdown-reveal--timer nil)))

(defun agent-shell-markdown-reveal--rebuild-from-timer (buffer)
  "Run the rebuild BUFFER's idle timer was scheduled for."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (agent-shell-markdown-reveal--cancel-timer)
      (when agent-shell-markdown-reveal-mode
        (with-demoted-errors "agent-shell-markdown-reveal: %S"
          (agent-shell-markdown-reveal--rebuild))))))

(defun agent-shell-markdown-reveal--after-change (&rest _)
  "Rebuild the preview after a buffer change.
Buffers above `agent-shell-markdown-reveal--sync-limit' are rebuilt
once Emacs is idle instead.  Errors are demoted to messages: one
escaping `after-change-functions' would make Emacs drop the other
functions on it, such as the compose buffer's prompt suggestion."
  (if (> (buffer-size) agent-shell-markdown-reveal--sync-limit)
      (unless agent-shell-markdown-reveal--timer
        (setq agent-shell-markdown-reveal--timer
              (run-with-idle-timer agent-shell-markdown-reveal--idle-delay nil
                                   #'agent-shell-markdown-reveal--rebuild-from-timer
                                   (current-buffer))))
    (with-demoted-errors "agent-shell-markdown-reveal: %S"
      (agent-shell-markdown-reveal--rebuild))))

(defun agent-shell-markdown-reveal--turn-off ()
  "Turn off `agent-shell-markdown-reveal-mode'.
For `change-major-mode-hook': overlays outlive a major-mode change,
so the preview would otherwise stay drawn in the next mode."
  (agent-shell-markdown-reveal-mode -1))

;;;###autoload
(define-minor-mode agent-shell-markdown-reveal-mode
  "Preview markdown in place while editing it.

Bold, italic, strikethrough, inline code, links and headers lose their
markup and take the faces `agent-shell-markdown' renders them with;
fenced code blocks and blockquotes are faced in place.  The markup of
the element at point, and of any element around it, is shown so it can
be edited.  List items show bullets, styled numbers or task boxes,
with completed tasks struck through.  Tables and images stay as typed.

Only overlays are used, so the buffer text is never changed."
  :lighter nil
  :interactive (agent-shell-viewport-edit-mode)
  (if agent-shell-markdown-reveal-mode
      (progn
        (add-to-invisibility-spec 'agent-shell-markdown-reveal)
        (add-hook 'after-change-functions #'agent-shell-markdown-reveal--after-change nil t)
        (add-hook 'pre-command-hook #'agent-shell-markdown-reveal--record-point nil t)
        (add-hook 'post-command-hook #'agent-shell-markdown-reveal--post-command nil t)
        (add-hook 'change-major-mode-hook #'agent-shell-markdown-reveal--turn-off nil t)
        (add-hook 'kill-buffer-hook #'agent-shell-markdown-reveal--cancel-timer nil t)
        (agent-shell-markdown-reveal--rebuild))
    (remove-hook 'after-change-functions #'agent-shell-markdown-reveal--after-change t)
    (remove-hook 'pre-command-hook #'agent-shell-markdown-reveal--record-point t)
    (remove-hook 'post-command-hook #'agent-shell-markdown-reveal--post-command t)
    (remove-hook 'change-major-mode-hook #'agent-shell-markdown-reveal--turn-off t)
    (remove-hook 'kill-buffer-hook #'agent-shell-markdown-reveal--cancel-timer t)
    (agent-shell-markdown-reveal--cancel-timer)
    (agent-shell-markdown-reveal--remove-overlays)
    (remove-from-invisibility-spec 'agent-shell-markdown-reveal)
    (run-hooks 'agent-shell-markdown-reveal--after-update-hook)))

(provide 'agent-shell-markdown-reveal)

;;; agent-shell-markdown-reveal.el ends here
