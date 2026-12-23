;;; agent-shell-elicitation.el --- ACP elicitation forms -*- lexical-binding: t; -*-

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
;; Renders `elicitation/create' requests as an in-buffer form.
;;
;; An agent uses an elicitation to ask a structured question mid-turn
;; and wait for the answer.  Support is opt-in per client: an agent
;; cannot tell an unimplemented elicitation from a declined one, so it
;; adapts by not asking at all.  The Claude adapter drops its
;; `AskUserQuestion' tool from the model's toolset when the client stays
;; silent, and auto-declines elicitations coming from MCP servers.
;;
;; Advertising `elicitation.form' is therefore a promise to render any
;; form the schema permits, so every `ElicitationPropertySchema' variant
;; is covered here.  What is not covered is constraint validation
;; (`minLength', `pattern', `minimum', `minItems' and friends): only a
;; required-presence gate runs on submit, since without it we would send
;; a response the schema forbids.  An agent that cares about the rest
;; rejects the answer and asks again.
;;
;; URL mode (`elicitation.url') asks the user to open a link instead, to
;; sign in to an MCP server for example.  It renders as a card showing
;; the message and the whole URL, which is only ever opened when the user
;; says so.  Accepting means the link was opened, not that whatever is
;; behind it is done: the agent reports that with a later
;; `elicitation/complete' notification.  A link can arrive with no turn
;; in flight (Claude raises MCP sign-ins right after session setup) and
;; can outlive the turn it arrived in, so unlike a form it neither moves
;; point then nor goes away when a turn ends.
;;
;; Form state lives in `agent-shell--state' under `:elicitations', keyed
;; by the JSON-RPC request id -- the only identifier every elicitation
;; carries.  Rendered text holds identity only (which elicitation, which
;; field, which option); the named commands below read those properties
;; at point and look the authoritative entry up.  Fragment-local text
;; properties would not do: `agent-shell--update-fragment' writes into
;; both the shell buffer and the viewport buffer, so a fragment's own
;; state exists in two copies, which for field values is a correctness
;; bug rather than the harmless divergence it is for fold state.
;;
;; See https://github.com/xenodium/agent-shell/issues/792

;;; Code:

(require 'agent-shell-faces)
(require 'agent-shell-scroll)
(require 'agent-shell-ui)
(require 'map)
(require 'seq)
(require 'text-property-search)
(require 'url-parse)
(eval-when-compile
  (require 'cl-lib))

(declare-function acp-make-error "acp")
(declare-function acp-send-response "acp")
(declare-function agent-shell--append-transcript "agent-shell")
(declare-function agent-shell--cancel-idle-timer "agent-shell")
(declare-function agent-shell--start-idle-timer "agent-shell")
(declare-function agent-shell--active-requests-p "agent-shell")
(declare-function agent-shell--delete-fragment "agent-shell")
(declare-function agent-shell--jump-to-latest-pending-prompt-in-all-buffers "agent-shell")
(declare-function agent-shell--emit-event "agent-shell")
(declare-function agent-shell--render-tool-call-fragment "agent-shell")
(declare-function agent-shell--save-tool-call "agent-shell")
(declare-function agent-shell--session-subagent-group "agent-shell")
(declare-function agent-shell--state "agent-shell")
(declare-function agent-shell--subagent-name-label "agent-shell")
(declare-function agent-shell--update-fragment "agent-shell")
(declare-function agent-shell-markdown-convert "agent-shell-markdown")
(declare-function agent-shell-interrupt "agent-shell")
(declare-function agent-shell-viewport--buffer "agent-shell-viewport")
(declare-function agent-shell-viewport--shell-buffer "agent-shell-viewport")

(defvar agent-shell--subagent-group)
(defvar agent-shell--transcript-file)
(defvar agent-shell-elicitation--stay)

(defun agent-shell-elicitation--questionnaire-p (raw-input)
  "Return non-nil when RAW-INPUT is an ask-the-user questionnaire.

Agents bridging an ask-the-user tool onto elicitation call it with the
questions as its input, so the tool call carries the whole questionnaire
and its `content' later carries the answers.  Recognising that shape is
what lets such a call render as prose rather than as a JSON dump, live
and on a restored session alike -- restore replays notifications but
never requests, so the form itself never comes back and the tool call is
all there is.

Read from the input rather than from a mark left when the form was
raised, since nothing marks it on restore.

For example:

  (agent-shell-elicitation--questionnaire-p
   \\='((questions . [((question . \"Which colour?\"))])))
  => t"
  (when-let* ((questions (map-elt raw-input 'questions))
              ((not (seq-empty-p questions))))
    (seq-every-p (lambda (question) (map-elt question 'question)) questions)))

(defun agent-shell-elicitation--generic-title-p (title)
  "Return non-nil when TITLE is nil, empty, or a generic ask-question name.

For example:

  (agent-shell-elicitation--generic-title-p \"Run ask_question\")
  => t

  (agent-shell-elicitation--generic-title-p \"Which colour?\")
  => nil"
  (or (null title)
      (let ((trimmed (string-trim title)))
        (or (string-empty-p trimmed)
            (string-match-p "\\`\\(?:run \\)?ask[_ ]question\\'"
                            (downcase trimmed))))))

(defun agent-shell-elicitation--questionnaire-title (raw-input)
  "Return a tool-call title built from RAW-INPUT's questions, or nil.

For a single question, returns its text; for multiple questions, appends
\"(+N more)\".

For example:

  (agent-shell-elicitation--questionnaire-title
   \\='((questions . [((question . \"Which colour?\"))
                   ((question . \"Which size?\"))])))
  => \"Which colour? (+1 more)\""
  (when (agent-shell-elicitation--questionnaire-p raw-input)
    (let* ((questions (append (map-elt raw-input 'questions) nil))
           (first (map-elt (car questions) 'question)))
      (if (cdr questions)
          (format "%s (+%d more)" first (1- (length questions)))
        first))))

(defun agent-shell-elicitation--format-questionnaire (raw-input)
  "Format RAW-INPUT's questions as readable prose, or nil when not one.

Used when a completed questionnaire tool call has no agent-supplied
content or recorded answer, such as on session restore.

For example:

  (agent-shell-elicitation--format-questionnaire
   \\='((questions . [((question . \"Colour?\")) ((question . \"Size?\"))])))
  => \"1. Colour?\\n2. Size?\""
  (when (agent-shell-elicitation--questionnaire-p raw-input)
    (let ((questions (append (map-elt raw-input 'questions) nil)))
      (if (cdr questions)
          (string-join
           (seq-map-indexed (lambda (question index)
                              (format "%d. %s" (1+ index) (map-elt question 'question)))
                            questions)
           "\n")
        (map-elt (car questions) 'question)))))

(cl-defun agent-shell-elicitation--pending-for-tool-call-p (&key state tool-call-id)
  "Return non-nil when a form raised for TOOL-CALL-ID in STATE awaits an answer.

While it does, that tool call renders no body of its own: the form is
showing the same questions interactively just below it."
  (when tool-call-id
    (seq-find (lambda (entry)
                (and (eq (map-elt (cdr entry) :status) 'pending)
                     (equal (map-elt (cdr entry) :tool-call-id) tool-call-id)))
              (map-elt state :elicitations))))

(defconst agent-shell-elicitation--advertised-modes '("form" "url")
  "Elicitation modes this client advertises in `initialize'.

An agent must not send a mode we did not advertise, so anything else
is answered with an invalid-params error rather than rendered.")


(defun agent-shell-elicitation--assoc-put (alist key value)
  "Return ALIST with KEY bound to VALUE, replacing any existing binding.

`map-insert' would prepend a second binding rather than replace the
first, so an alist edited once per interaction would grow an entry per
keystroke while `map-elt' quietly read the newest.

For example:

  (agent-shell-elicitation--assoc-put \\='((a . 1) (b . 2)) \\='a 3)
  => ((a . 3) (b . 2))"
  (cons (cons key value) (map-delete (copy-alist alist) key)))

;;; Schema parsing

(defun agent-shell-elicitation--enum-options (values)
  "Normalize VALUES, an untitled enum, into option alists.

VALUES arrives as a JSON array, so a vector.  Each option becomes:

  ((:value . \"red\") (:title . \"red\") (:description . nil))

For example:

  (agent-shell-elicitation--enum-options [\"red\" \"blue\"])
  => (((:value . \"red\") (:title . \"red\") (:description . nil))
      ((:value . \"blue\") (:title . \"blue\") (:description . nil)))"
  (seq-map (lambda (value)
             (list (cons :value value)
                   (cons :title value)
                   (cons :description nil)))
           (append values nil)))

(defun agent-shell-elicitation--titled-options (options)
  "Normalize OPTIONS, a sequence of ACP `EnumOption', into option alists.

Each `EnumOption' carries a `const' value, a human-readable `title' and
an optional `description'.

For example:

  (agent-shell-elicitation--titled-options
   [((const . \"a\") (title . \"Approach A\") (description . \"Safer\"))])
  => (((:value . \"a\") (:title . \"Approach A\") (:description . \"Safer\")))"
  (seq-map (lambda (option)
             (list (cons :value (map-elt option 'const))
                   (cons :title (or (map-elt option 'title)
                                    (map-elt option 'const)))
                   (cons :description (map-elt option 'description))
                   (cons :preview (agent-shell-elicitation--option-preview option))))
           (append options nil)))

(defconst agent-shell-elicitation--option-meta-key '_claude/askUserQuestionOption
  "`_meta' key an option's preview travels under.

Unlike the free-text companion marker, this one is namespaced to the
agent that sends it, so only Claude sends a preview today.  An option
without it renders without a preview to open.")

(defun agent-shell-elicitation--option-preview (option)
  "Return OPTION's preview text, or nil when there is none.

A preview is the longer form of an answer -- a mockup, a snippet, an
outline of what picking it would do -- that an agent attaches for the
client to show on demand.

For example:

  (agent-shell-elicitation--option-preview
   \\='((const . \"a\") (_meta (_claude/askUserQuestionOption (preview . \"…\")))))
  => \"…\""
  (map-nested-elt option (list '_meta
                               agent-shell-elicitation--option-meta-key
                               'preview)))

(defun agent-shell-elicitation--field-options (schema)
  "Return SCHEMA's selectable options, or nil when it has none.

Both spellings of each enum shape are folded into one option list:
`oneOf' and `enum' for a single-select string, `items.anyOf' and
`items.enum' for a multi-select array."
  (cond ((map-elt schema 'oneOf)
         (agent-shell-elicitation--titled-options (map-elt schema 'oneOf)))
        ((map-elt schema 'enum)
         (agent-shell-elicitation--enum-options (map-elt schema 'enum)))
        ((map-nested-elt schema '(items anyOf))
         (agent-shell-elicitation--titled-options (map-nested-elt schema '(items anyOf))))
        ((map-nested-elt schema '(items enum))
         (agent-shell-elicitation--enum-options (map-nested-elt schema '(items enum))))))

(defun agent-shell-elicitation--field-type (schema)
  "Return SCHEMA's field type as a symbol.

One of `single-select', `multi-select', `boolean', `string', `number',
`integer', or `unsupported' for the schema's forward-compatibility
variant, whose `type' this client has no way to render.

A string is a single-select only once it offers options, so the two
share a `type' and are told apart by that:

  (agent-shell-elicitation--field-type \\='((type . \"string\")))
  => string

  (agent-shell-elicitation--field-type
   \\='((type . \"string\") (enum . [\"a\"])))
  => single-select"
  (pcase (map-elt schema 'type)
    ("string" (if (agent-shell-elicitation--field-options schema)
                  'single-select
                'string))
    ("array" 'multi-select)
    ("boolean" 'boolean)
    ("number" 'number)
    ("integer" 'integer)
    (_ 'unsupported)))

(defun agent-shell-elicitation--field-default (type schema)
  "Return SCHEMA's initial value for a field of TYPE, or nil when unset.

A multi-select default is a JSON array, so it arrives as a vector and is
returned as a list.  A boolean `false' default is indistinguishable from
an absent one, since acp.el parses JSON `false' and `null' alike as nil;
such a field simply starts unchecked.

For example:

  (agent-shell-elicitation--field-default
   \\='multi-select \\='((default . [\"a\" \"b\"])))
  => (\"a\" \"b\")"
  (when-let* ((default (map-elt schema 'default)))
    (pcase type
      ('multi-select (append default nil))
      ('boolean t)
      (_ default))))

(defconst agent-shell-elicitation--custom-answer-meta-key '_askUserQuestionCustomAnswer
  "`_meta' key marking a text field as another field's free-text companion.

Agents bridging an ask-the-user tool onto elicitation send a select
field and a free-text \"Other\" field per question, and mark the second
as belonging to the first.  The key is deliberately un-namespaced so the
same marker is recognisable across Claude, Codex and any other bridge.
claude-agent-acp now sends it to JetBrains AIR only, so
`agent-shell-elicitation--link-custom-answers' also recognises its
companions by name.

Unlike agent-namespaced `_meta' decoration, acting on this is what makes
the form readable: rendered as a field of its own, the companion reads
as a second question rather than as part of the one it answers.")

(defun agent-shell-elicitation--custom-answer-for (schema)
  "Return the field key SCHEMA declares itself the free-text companion of.

Checks both `_meta._askUserQuestionCustomAnswer' and
`_meta.jetbrains.air.customAnswer'.  Returns nil for an ordinary field.
See `agent-shell-elicitation--custom-answer-meta-key'."
  (or (map-nested-elt schema (list '_meta
                                    agent-shell-elicitation--custom-answer-meta-key
                                    'questionId))
      (map-nested-elt schema '(_meta jetbrains air customAnswer questionId))))

(defun agent-shell-elicitation--convention-custom-answer-for (field fields)
  "Return the select key FIELD is a naming-convention \"Other\" box for, or nil.

Matches an optional unlinked string field titled \"Other\" whose key is
`<select>_other', where `<select>' is a select in FIELDS.  That is how
Antigravity names its free-text companions, with no `_meta' marker.

For example, given `q1' (a select) and optional `q1_other' titled \"Other\":

  => \"q1\""
  (when-let* (((eq (map-elt field :type) 'string))
              ((not (map-elt field :required)))
              ((not (map-elt field :custom-answer-for)))
              ((equal (downcase (or (map-elt field :title) "")) "other"))
              (key (map-elt field :key))
              ((string-match "\\`\\(.+\\)_other\\'" key))
              (parent-key (match-string 1 key))
              ((seq-find (lambda (each)
                           (and (equal (map-elt each :key) parent-key)
                                (memq (map-elt each :type)
                                      '(single-select multi-select))))
                         fields)))
    parent-key))

(defun agent-shell-elicitation--custom-suffix-parent (key)
  "Return the select key KEY names as a `<key>_custom' companion, or nil.

For example:

  (agent-shell-elicitation--custom-suffix-parent \"question_0_custom\")
  => \"question_0\""
  (when (and (stringp key) (string-suffix-p "_custom" key))
    (string-remove-suffix "_custom" key)))

(defun agent-shell-elicitation--link-custom-answers (fields &optional infer-by-name)
  "Fold each free-text companion in FIELDS into the select it answers for.

The select gains `:custom-key', naming the companion; the companion gains
`:folded-into', naming the select.  The renderer then offers the companion
as a checkbox under that select rather than as a field of its own.  The
two still answer independently, each under its own key: the agent
decides how a pick and typed text combine.

A companion is found by its `_meta' marker (see
`agent-shell-elicitation--custom-answer-meta-key') or, with
INFER-BY-NAME, by name: a text field keyed `<key>_custom' answers for
the select keyed `<key>'.  claude-agent-acp names its \"Other\" fields
that way but only sends the marker to JetBrains AIR.  Pass INFER-BY-NAME
only for forms known to come from an ask-the-user tool, where that
naming is the bridge's own, so a server's field that merely happens to
end in `_custom' is never taken for a companion.  An optional text
field titled \"Other\" keyed `<key>_other' is folded whatever the
form's source: Antigravity marks its companions only that
way (see `agent-shell-elicitation--convention-custom-answer-for').

A companion whose named field is missing, or is not a select, is left
alone and renders as the ordinary text field it is.

For example, given a select `question_0' and a companion naming it:

  => the select gains (:custom-key . \"question_0_custom\")
     and the companion gains (:folded-into . \"question_0\")"
  (let ((links (seq-keep
                (lambda (field)
                  (when-let* (((eq (map-elt field :type) 'string))
                              (parent-key (or (map-elt field :custom-answer-for)
                                              (when infer-by-name
                                                (agent-shell-elicitation--custom-suffix-parent
                                                 (map-elt field :key)))
                                              (agent-shell-elicitation--convention-custom-answer-for
                                               field fields)))
                              (parent (seq-find (lambda (each)
                                                  (equal (map-elt each :key) parent-key))
                                                fields))
                              ((memq (map-elt parent :type) '(single-select multi-select))))
                    (cons parent-key (map-elt field :key))))
                fields)))
    (seq-map (lambda (field)
               (cond ((map-elt links (map-elt field :key))
                      (agent-shell-elicitation--assoc-put
                       field :custom-key (map-elt links (map-elt field :key))))
                     ((rassoc (map-elt field :key) links)
                      (agent-shell-elicitation--assoc-put
                       field :folded-into (car (rassoc (map-elt field :key) links))))
                     (t field)))
             fields)))

(cl-defun agent-shell-elicitation--parse-schema (&key requested-schema infer-custom-by-name)
  "Return REQUESTED-SCHEMA's fields as an ordered list of descriptors.

INFER-CUSTOM-BY-NAME is passed on to
`agent-shell-elicitation--link-custom-answers'.

REQUESTED-SCHEMA is an ACP `ElicitationSchema': an object schema whose
`properties' are the form's fields and whose `required' array names the
ones that must carry a value.  Property order is the order the agent
sent, which is the order the form renders in.

Each descriptor is an alist:

  ((:key . \"colour\")
   (:type . single-select)
   (:raw-type . \"string\")
   (:title . \"Colour\")
   (:description . \"Pick one.\")
   (:required . t)
   (:options . (((:value . \"red\") (:title . \"Red\") (:description . nil))))
   (:default . nil)
   (:custom-answer-for . nil)
   (:custom-key . nil)
   (:folded-into . nil))

`:custom-answer-for' through `:folded-into' carry the free-text
companion link, see `agent-shell-elicitation--link-custom-answers'.

For example:

  (agent-shell-elicitation--parse-schema
   :requested-schema \\='((type . \"object\")
                       (properties . ((note . ((type . \"string\")))))
                       (required . [\"note\"])))
  => (((:key . \"note\") (:type . string) (:raw-type . \"string\")
       (:title . nil) (:description . nil) (:required . t)
       (:options . nil) (:default . nil) (:custom-answer-for . nil)
       (:custom-key . nil) (:folded-into . nil)))"
  (let ((required (append (map-elt requested-schema 'required) nil)))
    (agent-shell-elicitation--link-custom-answers
     (seq-map (lambda (property)
                (let ((type (agent-shell-elicitation--field-type (cdr property))))
                  (list (cons :key (symbol-name (car property)))
                        (cons :type type)
                        (cons :raw-type (map-elt (cdr property) 'type))
                        (cons :title (map-elt (cdr property) 'title))
                        (cons :description (map-elt (cdr property) 'description))
                        (cons :required (and (member (symbol-name (car property)) required) t))
                        (cons :options (agent-shell-elicitation--field-options (cdr property)))
                        (cons :default (agent-shell-elicitation--field-default
                                        type (cdr property)))
                        (cons :custom-answer-for
                              (agent-shell-elicitation--custom-answer-for (cdr property))))))
              (map-elt requested-schema 'properties))
     infer-custom-by-name)))

(defun agent-shell-elicitation--initial-values (fields)
  "Return the starting value alist for FIELDS, seeded from their defaults.

A single-select with no default starts on its first option, the way a
radio group on a web form does; picking it again clears it when the
question is optional.  Other fields with no default are left out
entirely, so an untouched optional field is omitted from the response
rather than sent as null.

For example:

  (agent-shell-elicitation--initial-values
   \\='(((:key . \"n\") (:default . 3))
     ((:key . \"note\") (:default . nil))
     ((:key . \"pick\") (:type . single-select)
      (:options . (((:value . \"a\")) ((:value . \"b\")))))))
  => ((\"pick\" . \"a\") (\"n\" . 3))"
  (seq-reduce (lambda (values field)
                (if-let* ((value (or (map-elt field :default)
                                     (when (eq (map-elt field :type) 'single-select)
                                       (map-elt (seq-first (map-elt field :options))
                                                :value)))))
                    (cons (cons (map-elt field :key) value) values)
                  values))
              fields nil))


;;; Response encoding

(defun agent-shell-elicitation--encode-value (type value)
  "Encode VALUE for a field of TYPE as an ACP `ElicitationContentValue'.

Booleans serialize as t/`:false' rather than t/nil, matching acp.el's
convention: nil is how it spells JSON null.  Integers are floored so
`1' never goes out as `1.0'.  A multi-select becomes a vector, since
`json-serialize' reads a plain list as an alist.

For example:

  (agent-shell-elicitation--encode-value \\='integer 3.0) => 3
  (agent-shell-elicitation--encode-value \\='boolean nil) => :false
  (agent-shell-elicitation--encode-value \\='multi-select \\='(\"a\")) => [\"a\"]"
  (pcase type
    ('boolean (if (eq value t) t :false))
    ('integer (truncate value))
    ('number (float value))
    ('multi-select (vconcat value))
    (_ value)))

(defun agent-shell-elicitation--value-present-p (type value)
  "Return non-nil when VALUE counts as an answer for a field of TYPE.

An empty multi-select is no answer, nor is an empty string.  Booleans
are not decided here: an unticked checkbox is indistinguishable from an
absent one, so whether it answers anything depends on the field rather
than the value -- see `agent-shell-elicitation--checkbox-answers-p'."
  (pcase type
    ('multi-select (and value t))
    ('string (and (stringp value) (not (string-empty-p value))))
    (_ (and value t))))

(defun agent-shell-elicitation--checkbox-answers-p (field value)
  "Return non-nil when checkbox FIELD holding VALUE has an answer to send.

An unticked checkbox is indistinguishable on screen from one the user
never reached, so it is left out rather than reported as `no'.  It does
answer when ticked, when the schema marked it required (a required
checkbox has to be answerable `no'), or when a default gave it a
starting position.

Zed's elicitation form applies the same rule.

One caveat is specific to this client: acp.el decodes JSON `false' and
`null' alike as nil, so a schema default of `false' is indistinguishable
from no default at all, and such a checkbox is treated as having none."
  (or (eq value t)
      (map-elt field :required)
      (and (map-elt field :default) t)))

(cl-defun agent-shell-elicitation--field-answer (&key field values)
  "Return what FIELD answers given VALUES, or nil when it answers nothing.

A select and its free-text companion answer independently: each sends
its own value under its own key, and the agent decides how the two
combine.  So the answer lists every wire entry it makes, alongside one
line for a settled form to show:

  ((:entries . (((:key . \"question_0\") (:type . single-select)
                 (:value . \"Red\"))
                ((:key . \"question_0_custom\") (:type . string)
                 (:value . \"warm, please\"))))
   (:display . \"Red (note: warm, please)\"))

That is the shape Claude's adapter reads: for a single-select, a pick
plus text sends the pick as the answer and the text as its note, and
text alone is the answer; for a multi-select, the text joins the
ticks as one more item."
  (let* ((type (map-elt field :type))
         (value (map-elt values (map-elt field :key)))
         (custom-key (map-elt field :custom-key))
         (custom (map-elt values custom-key))
         (custom-p (and custom-key
                        (agent-shell-elicitation--value-present-p 'string custom)))
         (entries
          (append
           (cond
            ((eq type 'unsupported) nil)
            ((eq type 'boolean)
             (when (agent-shell-elicitation--checkbox-answers-p field value)
               (list (list (cons :key (map-elt field :key))
                           (cons :type 'boolean)
                           (cons :value value)))))
            ((agent-shell-elicitation--value-present-p type value)
             (list (list (cons :key (map-elt field :key))
                         (cons :type type)
                         (cons :value value)))))
           (when custom-p
             (list (list (cons :key custom-key)
                         (cons :type 'string)
                         (cons :value custom)))))))
    (when entries
      (let ((shown (when (seq-find (lambda (entry)
                                     (equal (map-elt entry :key) (map-elt field :key)))
                                   entries)
                     (agent-shell-elicitation--render-value field value))))
        (list (cons :entries entries)
              (cons :display
                    (cond ((not custom-p) shown)
                          ((not shown) custom)
                          ((eq type 'multi-select) (concat shown ", " custom))
                          (t (format "%s (note: %s)" shown custom)))))))))

(defun agent-shell-elicitation--answerable (fields)
  "Return FIELDS minus every companion folded into a select.
A companion contributes through its select, so walking both would count
one question twice."
  (seq-remove (lambda (field) (map-elt field :folded-into)) fields))

(cl-defun agent-shell-elicitation--make-content (&key fields values)
  "Encode VALUES for FIELDS as an elicitation response `content' map.

Fields with no value are omitted rather than sent as null, and so are
fields whose type this client could not render.  Returns nil when
nothing was answered, which serializes as an empty JSON object.

A select and its free-text companion each contribute their own entry,
see `agent-shell-elicitation--field-answer'.

For example:

  (agent-shell-elicitation--make-content
   :fields \\='(((:key . \"n\") (:type . integer)) ((:key . \"m\") (:type . string)))
   :values \\='((\"n\" . 2)))
  => ((n . 2))"
  (seq-reduce (lambda (content field)
                (append content
                        (seq-map (lambda (entry)
                                   (cons (intern (map-elt entry :key))
                                         (agent-shell-elicitation--encode-value
                                          (map-elt entry :type)
                                          (map-elt entry :value))))
                                 (map-elt (agent-shell-elicitation--field-answer
                                           :field field :values values)
                                          :entries))))
              (agent-shell-elicitation--answerable fields) nil))

(cl-defun agent-shell-elicitation--make-response (&key request-id action url fields values)
  "Instantiate an \"elicitation/create\" response.

REQUEST-ID is the id of the incoming request this answers.  ACTION is
one of `accept', `decline' or `cancel'.  FIELDS and VALUES are only
read for `accept', to build the response `content', which accepting a
URL does not have.

For example:

  (agent-shell-elicitation--make-response :request-id 7 :action \\='decline)
  => ((:request-id . 7) (:result . ((action . \"decline\"))))"
  (unless request-id
    (error ":request-id is required"))
  `((:request-id . ,request-id)
    (:result . ,(if (and (eq action 'accept) (not url))
                    `((action . "accept")
                      (content . ,(agent-shell-elicitation--make-content
                                   :fields fields :values values)))
                  `((action . ,(symbol-name action)))))))


;;; State

(defun agent-shell-elicitation--ensure-state (state)
  "Add the keys elicitation needs to STATE when a session predates them.
Without this, `map-put!' fails on a mid-session package update."
  (dolist (key '(:elicitations :active-requests))
    (unless (assq key state)
      (nconc state (list (cons key nil)))))
  state)

(cl-defun agent-shell-elicitation--clear (&key state)
  "Drop STATE's forms at the end of a turn.

A form settles within the turn that raised it -- the agent is blocked
on the answer until it does -- so nothing here is still awaiting one.
A link does not: one not opened yet, or opened and not reported
complete, is kept.  Nor does a subagent's form, as the subagent can
outlive the turn.
Settled entries are cleared alongside `:tool-calls' rather than kept:
the rendered text is already correct and the transcript already has the
answer, so there is nothing left to look up."
  (agent-shell-elicitation--ensure-state state)
  (map-put! state :elicitations
            (seq-filter (lambda (entry)
                          (if (map-elt (cdr entry) :url)
                              (and (memq (map-elt (cdr entry) :status) '(pending answered))
                                   (not (map-elt (cdr entry) :completed)))
                            (and (map-elt (cdr entry) :subagent-session-id)
                                 (eq (map-elt (cdr entry) :status) 'pending))))
                        (map-elt state :elicitations)))
  (dolist (entry (copy-sequence (map-elt state :elicitations)))
    (when (and (map-elt (cdr entry) :url)
               (not (map-elt (cdr entry) :out-of-turn)))
      (agent-shell-elicitation--put
       state (car entry)
       (agent-shell-elicitation--assoc-put (cdr entry) :out-of-turn t))
      (agent-shell-elicitation--render :state state :id (car entry))))
  (map-put! state :active-requests
            (seq-remove (lambda (request)
                          (equal (map-elt request :method) "elicitation/create"))
                        (map-elt state :active-requests))))

(defun agent-shell-elicitation--field (elicitation key)
  "Return ELICITATION's field named KEY, or nil when it has none."
  (seq-find (lambda (field) (equal (map-elt field :key) key))
            (map-elt elicitation :fields)))

(defun agent-shell-elicitation--get (state id)
  "Return the elicitation ID's entry in STATE, or nil when it is gone."
  (map-nested-elt state (list :elicitations id)))

(defun agent-shell-elicitation--put (state id elicitation)
  "Store ELICITATION under ID in STATE's `:elicitations'."
  (agent-shell-elicitation--ensure-state state)
  (map-put! state :elicitations
            (agent-shell-elicitation--assoc-put
             (map-elt state :elicitations) id elicitation)))

(cl-defun agent-shell-elicitation--pending-p (&key shell-buffer)
  "Return non-nil if an elicitation is holding a turn up for an answer.
A link that arrived outside any turn holds none up.
When SHELL-BUFFER is non-nil, check that buffer instead of the current one."
  (with-current-buffer (or shell-buffer (current-buffer))
    (seq-some (lambda (entry)
                (and (eq (map-elt (cdr entry) :status) 'pending)
                     (not (map-elt (cdr entry) :out-of-turn))))
              (map-elt (agent-shell--state) :elicitations))))

(defun agent-shell-elicitation--shell-buffer ()
  "Return the shell buffer backing the current buffer.

A form renders into both the shell buffer and the viewport buffer, but
only the shell buffer holds the authoritative state, so acting on a
control resolves back to it either way."
  (if (derived-mode-p 'agent-shell-viewport-view-mode)
      (agent-shell-viewport--shell-buffer)
    (current-buffer)))


;;; Rendering

(defvar agent-shell-elicitation-form-map
  (let ((map (make-sparse-keymap)))
    (dotimes (n 9)
      (define-key map (number-to-string (1+ n)) #'agent-shell-elicitation-pick-option))
    ;; y as a permission dialog allows with.  Not n to decline: the
    ;; viewport moves to the next item with n, and walking down through
    ;; a form would decline it.
    (define-key map "y" #'agent-shell-elicitation-submit)
    (define-key map "d" #'agent-shell-elicitation-decline)
    (define-key map (kbd "C-c C-c") #'agent-shell-elicitation-interrupt)
    (define-key map [remap self-insert-command] #'ignore)
    map)
  "Keymap active anywhere on a pending elicitation form.

Applied as a `keymap' text property over the whole form, question and
headings included, rather than on its controls alone: a form arrives
with point on its question, which is not a control, and answering from
there is the point of having keys at all.  Outside the form nothing is
shadowed.

\\<agent-shell-elicitation-form-map>A digit picks that option of the question at point, or of the first
question when point is above them all.  From anywhere in the form but
its text fields (see `agent-shell-elicitation-text-field-map'),
\\[agent-shell-elicitation-submit] submits, \\[agent-shell-elicitation-decline] declines and \\[agent-shell-elicitation-interrupt] cancels.  Typing
runs `ignore' rather than erroring, since the text is read-only.

Parent of `agent-shell-elicitation-map', so rebinding a key here
reaches the controls too.  Rebind with `define-key' rather than `setq':
already rendered forms hold on to this keymap object.")

(defvar agent-shell-elicitation-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map agent-shell-elicitation-form-map)
    (define-key map (kbd "RET") #'agent-shell-elicitation-act)
    (define-key map [mouse-1] #'agent-shell-elicitation-act)
    map)
  "Keymap active on an elicitation form's controls.

Applied as a `keymap' text property by
`agent-shell-elicitation--make-control', so it reaches the options,
fields and buttons and nothing else.  Scoping RET to that text is what
leaves the rest of the buffer alone: RET still submits the prompt
everywhere outside a control.

Everything else comes from its parent, `agent-shell-elicitation-form-map'.

Rebind with `define-key' rather than `setq': already rendered forms hold
on to this keymap object.")

(defvar agent-shell-elicitation-text-field-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map agent-shell-elicitation-map)
    (map-keymap (lambda (event _)
                  (when (and (characterp event) (aref printable-chars event))
                    (define-key map (vector event)
                                #'agent-shell-elicitation-type-into-field)))
                agent-shell-elicitation-form-map)
    (define-key map [remap self-insert-command] #'agent-shell-elicitation-type-into-field)
    map)
  "Keymap active on an elicitation form's text fields.

Typing there starts editing the field with what was typed, the form's
own printable keys included: an answer starting with y would otherwise
submit the form.  Everything else comes from its parent,
`agent-shell-elicitation-map'.")

(defconst agent-shell-elicitation--indent "    "
  "Indentation shared by every line of a rendered form.")

(defconst agent-shell-elicitation--empty-value "(empty)"
  "Placeholder shown in place of a text field with no value yet.")

(cl-defun agent-shell-elicitation--make-control (&key text id key value action hint help
                                                     (navigable t)
                                                     (keymap agent-shell-elicitation-map))
  "Return TEXT propertized as an elicitation control.

ID identifies the elicitation, KEY the field within it and VALUE the
option within that field, so `agent-shell-elicitation-act' can look the
authoritative entry up rather than close over it.  ACTION names what
invoking the control does: `select', `toggle', `read', `custom',
`preview', `submit', `copy-url' or `decline'.  HINT is a verb echoed when the cursor enters
TEXT.

HELP is offered as `help-echo', which `display-local-help' reads out, so
a preview can be read with \\[display-local-help] without expanding it.

One character carries `agent-shell-elicitation-navigable', which is
what TAB stops on.  By default it is the first, putting point at the
start of the control where a screen reader reads the whole line from.
Pass NAVIGABLE as a character offset to stop elsewhere, such as inside
an option's \"( )\" marker, where the cursor reads as sitting in the box
it toggles.  Pass NAVIGABLE nil for chrome that acts but should not be a
stop of its own.

KEYMAP is applied as the `keymap' property and defaults to
`agent-shell-elicitation-map'."
  (let ((control (apply #'agent-shell--add-text-properties
                        text
                        (append
                         (list 'agent-shell-elicitation-control
                               (list (cons :id id)
                                     (cons :key key)
                                     (cons :value value)
                                     (cons :action action))
                               'keymap keymap
                               'pointer 'hand
                               'rear-nonsticky t)
                         (when help
                           (list 'help-echo help))
                         (when hint
                           (list 'cursor-sensor-functions
                                 (list (lambda (_window _old-pos sensor-action)
                                         (when (eq sensor-action 'entered)
                                           (agent-shell-ui--echo-action-hint
                                            hint #'agent-shell-elicitation-act
                                            keymap))))))))))
    (when navigable
      (let ((at (if (natnump navigable) navigable 0)))
        (put-text-property at (1+ at) 'agent-shell-elicitation-navigable t control)))
    control))

(cl-defun agent-shell-elicitation--make-form-text (&key text id key)
  "Return TEXT carrying the form keys for elicitation ID's field KEY.

Wherever TEXT has no keymap of its own, `agent-shell-elicitation-form-map'
is applied, so a control keeps its own map, which inherits from that one
anyway.  Wherever it has no `agent-shell-elicitation-scope' yet, ID and
KEY are recorded there, which is how a digit pressed on a heading or
description knows which question it answers.  KEY is nil for text
belonging to no question, such as the form's own question line.

Both fill gaps rather than overwrite, so a whole form can go through
here after its questions have, and each question keeps its scope."
  (let ((text (copy-sequence text))
        (scope (list (cons :id id) (cons :key key))))
    (dolist (fill (list (cons 'keymap agent-shell-elicitation-form-map)
                        (cons 'agent-shell-elicitation-scope scope)))
      (let ((start 0))
        (while (< start (length text))
          (let ((end (next-single-property-change start (car fill) text (length text))))
            (unless (get-text-property start (car fill) text)
              (put-text-property start end (car fill) (cdr fill) text))
            (setq start end)))))
    (put-text-property 0 (length text) 'rear-nonsticky t text)
    text))

(defun agent-shell-elicitation--key-label (text command)
  "Return TEXT followed by the key running COMMAND on a form, when it has one.

Read from `agent-shell-elicitation-form-map' rather than written out, so
a rebound key is what the label names.

For example, \"Submit\" with `agent-shell-elicitation-submit' returns
\"Submit (y)\" with the default bindings."
  (if-let* ((key (seq-find (lambda (key) (not (mouse-event-p (aref key 0))))
                           (where-is-internal
                            command (list agent-shell-elicitation-form-map)))))
      (format "%s (%s)" text (key-description key))
    text))

(defun agent-shell-elicitation--number-title (number title)
  "Return TITLE prefixed with the digit picking it, when NUMBER has one.
Only 1 to 9 are bound, so any other NUMBER leaves TITLE alone."
  (if (<= 1 number 9)
      (format "%d. %s" number title)
    title))

(defun agent-shell-elicitation--box (text)
  "Return TEXT drawn as a button, matching `agent-shell--make-button'.
Uses [ ] brackets on displays that cannot draw a box border.

Only the drawing is borrowed, not the helper itself.
`agent-shell--make-button' binds RET in a fresh keymap per call and
keeps the shared map as its parent, so a child binding shadows the
parent and rebinding RET in `agent-shell-elicitation-map' would not
reach the buttons -- the problem its own TODO records as issue #759.
Applying that map directly as a `keymap' property instead leaves every
key in one rebindable place, and this is the only piece of
`agent-shell--make-button' left to reproduce."
  (if (display-graphic-p)
      (agent-shell--add-text-properties (format " %s " text)
                                        'font-lock-face '(:box t)
                                        'face '(:box t))
    (format "[ %s ]" text)))

(defun agent-shell-elicitation--field-heading (field)
  "Return FIELD's display heading, falling back to its key."
  (or (map-elt field :title) (map-elt field :key)))

(defun agent-shell-elicitation--option-title (field value)
  "Return the title FIELD gives VALUE, or VALUE itself when it has none.

An option's `const' is what travels on the wire, but its `title' is what
the user picked by name, so that is what a settled form reads back."
  (or (map-elt (seq-find (lambda (option)
                           (equal (map-elt option :value) value))
                         (map-elt field :options))
               :title)
      value))

(defun agent-shell-elicitation--render-value (field value)
  "Return VALUE for FIELD as the text of a settled form.

Selected options read back by title rather than by the `const' sent on
the wire, a multi-select renders its picks comma-joined, and a boolean
renders as yes or no.

For example, a single-select holding \"a\" whose option is titled
\"Approach A\" renders as \"Approach A\"."
  (pcase (map-elt field :type)
    ('single-select (agent-shell-elicitation--option-title field value))
    ('multi-select (string-join
                    (seq-map (lambda (each)
                               (agent-shell-elicitation--option-title field each))
                             value)
                    ", "))
    ('boolean (if (eq value t) "yes" "no"))
    (_ (format "%s" value))))

(defun agent-shell-elicitation--marker (multi selected)
  "Return the marker for an option, given MULTI and whether it is SELECTED.
Checkboxes for a multi-select, radio buttons otherwise."
  (cond ((and multi selected) "[x]")
        (multi "[ ]")
        (selected "(*)")
        (t "( )")))

(defun agent-shell-elicitation--with-wrap-prefix (text prefix)
  "Return TEXT with `wrap-prefix' set to PREFIX.

For example:

  (get-text-property 0 \\='wrap-prefix
                     (agent-shell-elicitation--with-wrap-prefix \"abc\" \"  \"))
  => \"  \""
  ;; Marked so the fragment's own indent keeps it (see
  ;; `agent-shell-ui--indent-text').
  (agent-shell--add-text-properties text 'wrap-prefix prefix
                                    'agent-shell-ui-nested-prefix t))

(defun agent-shell-elicitation--custom-description (field custom)
  "Return CUSTOM's description for FIELD, dropping redundant prompt copies.

Antigravity's companion repeats \"Optional free-form answer to: <question>\"
verbatim beneath the options; return nil when it matches FIELD's heading.

For example, when FIELD is titled \"Colour\" and CUSTOM's description is
\"Optional free-form answer to: Colour\":

  => nil"
  (when-let* ((description (map-elt custom :description)))
    (unless (equal description
                   (concat "Optional free-form answer to: "
                           (agent-shell-elicitation--field-heading field)))
      description)))

(cl-defun agent-shell-elicitation--make-option-line (&key id field value title description
                                                         action multi selected preview hint
                                                         (indent agent-shell-elicitation--indent))
  "Return one marked option line of FIELD in elicitation ID.

TITLE and DESCRIPTION label it, VALUE identifies which option it is (nil
for the free-text companion, which has no option value of its own),
ACTION is what invoking it does, and MULTI and SELECTED pick the marker.

PREVIEW is the longer form of the answer, when the agent sent one.  It
shows under the description while the option is SELECTED, drawn as a
code block the way replies draw one (see
`agent-shell-elicitation--preview-block').  Nothing in the protocol
asks for a toggle: the agent describes a preview as shown when its
option is focused, and picking an option is how a form focuses it.
Unselected, `display-local-help' still reads it out.

INDENT is the leading whitespace the option sits at, so options can hang
under their question.  HINT overrides the echoed verb ACTION implies.
DESCRIPTION is muted with `agent-shell-secondary', leaving the option
titles to stand out."
  (concat
   indent
   (agent-shell-elicitation--make-control
    :text (format "%s %s" (agent-shell-elicitation--marker multi selected) title)
    :id id
    :key (map-elt field :key)
    :value value
    :action action
    ;; Inside the marker, on the space, `*' or `x' it toggles.
    :navigable 1
    :help preview
    :hint (or hint
              (pcase action
                ('custom "type your own answer")
                ('toggle "toggle this option")
                (_ (if (and selected (not (map-elt field :required)))
                       "clear this option"
                     "pick this option")))))
   (when description
     (concat "\n" indent "    "
             (propertize description 'font-lock-face 'agent-shell-secondary)))
   (when (and preview selected)
     ;; A blank line above, matching the one the next line leaves below.
     (concat "\n\n" (agent-shell-elicitation--preview-block
                     preview (concat indent "    "))))))

(defun agent-shell-elicitation--preview-block (text indent)
  "Return preview TEXT drawn as a code block, inset by INDENT.

Rendered by `agent-shell-markdown-convert' as an unlabelled fenced
block, so it reads exactly like code in a reply: tinted padding above
and below, a \"snippet ⧉\" label that copies it, and a tinted gutter.
That panel is laid out with `line-prefix' rather than leading spaces,
so its prefix is widened by INDENT to sit under the option instead of
at the window's edge, and marked `agent-shell-ui-nested-prefix' so the
fragment it lands in indents it further rather than replacing it.

The fence is one backtick longer than any run inside TEXT, so a preview
that is itself markdown stays whole.

The result ends in a newline: the bottom padding line is that newline,
tinted.

For example:

  (substring-no-properties
   (agent-shell-elicitation--preview-block \"(+ 1 2)\" \"        \"))
  => \"\\nsnippet ⧉\\n\\n(+ 1 2)\\n\\n\"

with every line drawn behind the `line-prefix' \"        \" plus two
tinted columns."
  (let* ((longest (seq-reduce (lambda (longest run) (max longest (length run)))
                              (split-string text "[^`]+" t)
                              0))
         (fence (make-string (max 3 (1+ longest)) ?`))
         (block (agent-shell-markdown-convert
                 (concat fence "\n" (string-trim-right text "\n+") "\n" fence)))
         (prefix (concat indent
                         (propertize "  " 'face 'agent-shell-markdown-source-block))))
    (let ((position 0))
      (while (< position (length block))
        (let ((next (or (next-single-property-change position 'line-prefix block)
                        (length block))))
          (when (get-text-property position 'line-prefix block)
            ;; Nested, so the fragment's own indent goes in front of
            ;; these rather than replacing them (see
            ;; `agent-shell-ui--indent-text').
            (add-text-properties position next
                                 (list 'line-prefix prefix 'wrap-prefix prefix
                                       'agent-shell-ui-nested-prefix t)
                                 block))
          (setq position next))))
    block))

(cl-defun agent-shell-elicitation--make-select-lines (&key id field value multi custom custom-value
                                                          indent)
  "Return FIELD's option lines for elicitation ID given its current VALUE.

With MULTI, options are checkboxes toggled independently and VALUE is a
list; otherwise they are radio buttons and VALUE is the single pick.

CUSTOM is FIELD's free-text companion, when it has one, and CUSTOM-VALUE
whatever has been typed into it.  It renders as a checkbox of its own,
independent of the options, labelled with its own heading, and with
\"Heading: text\" once something is typed.  It sits last among the
options, its checkbox setting it apart from a single-select's radio
buttons.  The companion's own description is not shown: it explains the
field as the agent laid it out, not as rendered here.

INDENT is the leading whitespace every option sits at."
  (append
   (seq-map-indexed
    (lambda (option index)
      (agent-shell-elicitation--make-option-line
       :id id :field field
       :value (map-elt option :value)
       :title (agent-shell-elicitation--number-title
               (1+ index) (map-elt option :title))
       :description (map-elt option :description)
       :action (if multi 'toggle 'select)
       :multi multi
       :selected (if multi
                     (and (member (map-elt option :value) value) t)
                   (equal (map-elt option :value) value))
       :preview (map-elt option :preview)
       :indent indent))
    (map-elt field :options))
   (when custom
     (list (agent-shell-elicitation--make-option-line
            :id id :field custom
            :title (agent-shell-elicitation--number-title
                    (1+ (length (map-elt field :options)))
                    (if custom-value
                        (format "%s: %s"
                                (agent-shell-elicitation--field-heading custom)
                                custom-value)
                      (agent-shell-elicitation--field-heading custom)))
            :action 'custom
            :multi t
            :selected (and custom-value t)
            :hint (if custom-value "clear this answer" "type your own answer")
            :indent indent)))))

(cl-defun agent-shell-elicitation--make-field-text (&key id field value custom custom-value
                                                        number hide-heading)
  "Return FIELD's rendered lines for elicitation ID given its current VALUE.

Selects render as their question in bold, a blank line, then one marked
line per option, hanging under the question.  The question is FIELD's
description, which is where an agent puts the full question text; its
title is only a short label, so it stands in for the question only when
there is no description, and never when HIDE-HEADING is non-nil.  NUMBER,
when non-nil, prefixes the question as \"1. \" and so on.

A boolean renders as a lone checkbox carrying its own heading, since
a single checkbox reads correctly without the extra line.  Text-ish
fields render as `Heading: value', preceded by their description so it
is read before the minibuffer opens.

CUSTOM is FIELD's free-text companion and CUSTOM-VALUE what has been
typed into it, both nil unless FIELD is a select that has one.

For example, the second single-select of a form renders as:

    2. Which colour?

         (*) 1. Red
         ( ) 2. Blue"
  (let* ((heading (agent-shell-elicitation--field-heading field))
         (description (map-elt field :description))
         (muted (when description
                  (propertize description 'font-lock-face 'agent-shell-secondary))))
    (string-join
     (delq nil
           (pcase (map-elt field :type)
             ((or 'single-select 'multi-select)
              (let* ((question (or description (unless hide-heading heading)))
                     (prefix (if number (format "%d. " number) ""))
                     (hang (concat agent-shell-elicitation--indent
                                   (make-string (length prefix) ?\s)
                                   "  ")))
                (append (when question
                          (list (concat agent-shell-elicitation--indent
                                        (propertize (concat prefix question)
                                                    'font-lock-face 'bold))
                                ""))
                        (agent-shell-elicitation--make-select-lines
                         :id id :field field :value value
                         :multi (eq (map-elt field :type) 'multi-select)
                         :custom custom :custom-value custom-value
                         :indent (if question
                                     hang
                                   agent-shell-elicitation--indent)))))
             ('boolean
              (list (concat agent-shell-elicitation--indent
                            (agent-shell-elicitation--make-control
                             :text (format "%s %s" (if (eq value t) "[x]" "[ ]") heading)
                             :id id :key (map-elt field :key) :action 'toggle
                             :hint "toggle this checkbox"))
                    (when muted
                      (concat agent-shell-elicitation--indent "    " muted))))
             ('unsupported
              (list (propertize (concat agent-shell-elicitation--indent heading)
                                'font-lock-face 'agent-shell-section-heading
                                'wrap-prefix agent-shell-elicitation--indent)
                    (agent-shell-elicitation--with-wrap-prefix
                     (format "%sUnsupported field type \"%s\", left unanswered."
                             agent-shell-elicitation--indent
                             (map-elt field :raw-type))
                     agent-shell-elicitation--indent)))
             (_
              (list (when muted
                      (concat agent-shell-elicitation--indent muted))
                    (concat agent-shell-elicitation--indent
                            (agent-shell-elicitation--make-control
                             :text (format "%s: %s" heading
                                           (if value
                                               (agent-shell-elicitation--render-value field value)
                                             agent-shell-elicitation--empty-value))
                             :id id :key (map-elt field :key) :action 'read
                             :hint "edit this field"
                             :keymap agent-shell-elicitation-text-field-map))))))
     "\n")))

(defun agent-shell-elicitation--answered-p (elicitation field)
  "Return non-nil when FIELD of ELICITATION carries an answer.

Asks the same question the response encoder asks, so the gate on Submit
and what actually goes out can never disagree: a select answered by its
free-text companion counts, and so does a checkbox the schema requires.

See `agent-shell-elicitation--field-answer'."
  (and (agent-shell-elicitation--field-answer
        :field field :values (map-elt elicitation :values))
       t))

(defun agent-shell-elicitation--keep-required-answered (elicitation key value)
  "Return VALUE for field KEY of ELICITATION, unless it unanswers a question.

Signals a `user-error' instead when VALUE would leave a required
question, answered until now, with no answer: it could then not be
submitted, so its last answer stays put the way a radio button's does.
The question is KEY's own field, or the select it is the free-text
companion of.

For example, with a required select `colour' holding \"red\":

  (agent-shell-elicitation--keep-required-answered elicitation \"colour\" nil)
  => user-error: \"Colour\" is required

  (agent-shell-elicitation--keep-required-answered elicitation \"colour\" \"blue\")
  => \"blue\""
  (let* ((field (agent-shell-elicitation--field elicitation key))
         (question (or (agent-shell-elicitation--field
                        elicitation (map-elt field :folded-into))
                       field)))
    (when (and (map-elt question :required)
               (agent-shell-elicitation--answered-p elicitation question)
               (not (agent-shell-elicitation--field-answer
                     :field question
                     :values (if value
                                 (agent-shell-elicitation--assoc-put
                                  (map-elt elicitation :values) key value)
                               (map-delete (copy-alist (map-elt elicitation :values))
                                           key)))))
      (user-error "\"%s\" is required"
                  (agent-shell-elicitation--field-heading question)))
    value))

(defun agent-shell-elicitation--blocker (elicitation)
  "Return why ELICITATION cannot be submitted, or nil when it can.

A required field this client cannot render blocks submission outright,
since no value we could send would satisfy the schema; Decline is then
the only answer left.  A required field merely left empty blocks until
it is filled in."
  (when-let* ((field (seq-find
                      (lambda (field)
                        (and (map-elt field :required)
                             (or (eq (map-elt field :type) 'unsupported)
                                 (not (agent-shell-elicitation--answered-p
                                       elicitation field)))))
                      (map-elt elicitation :fields))))
    (if (eq (map-elt field :type) 'unsupported)
        (cons 'unsupported
              (format "\"%s\" is required but uses field type \"%s\", which this client cannot render."
                      (agent-shell-elicitation--field-heading field)
                      (map-elt field :raw-type)))
      (cons 'missing
            (format "\"%s\" is required."
                    (agent-shell-elicitation--field-heading field))))))

(defun agent-shell-elicitation--make-buttons (elicitation)
  "Return ELICITATION's button row, plus the reason Submit is missing.

Submit is dropped when a required field uses a type this client cannot
render, since no answer we could send would satisfy the schema.  A
required field that is merely empty keeps Submit, which then reports the
missing field rather than sending an invalid response."
  (let* ((blocker (agent-shell-elicitation--blocker elicitation))
         (unanswerable (eq (car blocker) 'unsupported)))
    (string-join
     (delq nil
           (list
            (when unanswerable
              (format "%sCannot submit: %s" agent-shell-elicitation--indent (cdr blocker)))
            (concat
             agent-shell-elicitation--indent
             (unless unanswerable
               (concat (agent-shell-elicitation--make-control
                        :text (agent-shell-elicitation--box
                               (agent-shell-elicitation--key-label
                                "Submit" #'agent-shell-elicitation-submit))
                        :id (map-elt elicitation :id) :action 'submit
                        :hint "submit this form")
                       " "))
             (agent-shell-elicitation--make-control
              :text (agent-shell-elicitation--box
                     (agent-shell-elicitation--key-label
                      "Decline" #'agent-shell-elicitation-decline))
              :id (map-elt elicitation :id) :action 'decline
              :hint "decline this form"))))
     "\n\n")))

(defun agent-shell-elicitation--url-host (url)
  "Return the host of URL.
For example, \"https://example.com/login?state=1\" returns
\"example.com\"."
  (url-host (url-generic-parse-url url)))

(defun agent-shell-elicitation--make-url-buttons (elicitation)
  "Return the button row of ELICITATION, a link."
  (concat
   agent-shell-elicitation--indent
   (string-join
    (seq-map (pcase-lambda (`(,label ,action ,hint))
               (agent-shell-elicitation--make-control
                :text (agent-shell-elicitation--box label)
                :id (map-elt elicitation :id) :action action :hint hint))
             (list (list (agent-shell-elicitation--key-label
                          "Open in browser" #'agent-shell-elicitation-submit)
                         'submit "open this link in the browser")
                   (list "Copy URL" 'copy-url "copy this link to open it yourself")
                   (list (agent-shell-elicitation--key-label
                          "Decline" #'agent-shell-elicitation-decline)
                         'decline "decline to open this link")))
    " ")))

(defun agent-shell-elicitation--make-url-settled-text (elicitation)
  "Return what became of ELICITATION, a link, naming only its host.

The full URL is left out, since this goes to the transcript too and a
sign-in URL carries one-time secrets."
  (concat agent-shell-elicitation--indent
          (pcase (map-elt elicitation :status)
            ('answered
             (format (if (map-elt elicitation :completed)
                         "Finished (%s)"
                       "Link accepted, waiting for %s")
                     (agent-shell-elicitation--url-host (map-elt elicitation :url))))
            ('declined "Declined")
            (_ "Cancelled"))))

(defun agent-shell-elicitation--make-url-texts (elicitation)
  "Return ELICITATION's sections, a link, one string each.

The URL shows in full while it can still be needed, so the user sees
where it leads before opening it, and can open it again after."
  (let ((pending (eq (map-elt elicitation :status) 'pending))
        (link (propertize (concat agent-shell-elicitation--indent
                                  (map-elt elicitation :url))
                          'font-lock-face 'link)))
    (cond (pending
           (list link (agent-shell-elicitation--make-url-buttons elicitation)))
          ((and (eq (map-elt elicitation :status) 'answered)
                (not (map-elt elicitation :completed)))
           (list link (agent-shell-elicitation--make-url-settled-text elicitation)))
          (t
           (list (agent-shell-elicitation--make-url-settled-text elicitation))))))

(defun agent-shell-elicitation--make-answer-texts (elicitation)
  "Return one \"Question: answer\" string per question ELICITATION answered.

Read from the same answers the response carries, so a settled form and
the wire can never disagree."
  (seq-keep (lambda (field)
              (when-let* ((answer (agent-shell-elicitation--field-answer
                                   :field field
                                   :values (map-elt elicitation :values))))
                (format "%s: %s"
                        (agent-shell-elicitation--field-heading field)
                        (map-elt answer :display))))
            (agent-shell-elicitation--answerable (map-elt elicitation :fields))))

(defun agent-shell-elicitation--make-answer-lines (elicitation)
  "Return indented \"Question: answer\" lines for ELICITATION."
  (seq-map (lambda (line)
             (agent-shell-elicitation--with-wrap-prefix
              (concat agent-shell-elicitation--indent line)
              agent-shell-elicitation--indent))
           (agent-shell-elicitation--make-answer-texts elicitation)))

(defun agent-shell-elicitation--make-tool-call-summary (elicitation)
  "Return an unindented Q&A summary string for ELICITATION's tool call body."
  (pcase (map-elt elicitation :status)
    ('answered
     (if-let* ((answers (agent-shell-elicitation--make-answer-texts elicitation)))
         (string-join answers "\n")
       "Answered with no input"))
    ('declined "Declined")
    (_ "Cancelled")))

(defun agent-shell-elicitation--make-settled-text (elicitation)
  "Return ELICITATION's body once it has been answered, declined or cancelled.

Unlike a permission dialog, which deletes its fragment on answer, a
settled form stays on screen showing what was sent."
  (if (map-elt elicitation :url)
      (agent-shell-elicitation--make-url-settled-text elicitation)
    (pcase (map-elt elicitation :status)
      ('answered
       (if-let* ((answers (agent-shell-elicitation--make-answer-lines elicitation)))
           (concat agent-shell-elicitation--indent "Answered\n\n"
                   (string-join answers "\n"))
         (concat agent-shell-elicitation--indent "Answered with no input")))
      ('declined (concat agent-shell-elicitation--indent "Declined"))
      (_ (concat agent-shell-elicitation--indent "Cancelled")))))

(defun agent-shell-elicitation--make-field-texts (elicitation)
  "Return ELICITATION's questions, one rendered block each.

Companions are left out: each renders inside the select it belongs to,
so walking both would render one question twice.

Selects are numbered when there is more than one of them, so a long form
reads as a list of questions.  A lone field under a message drops its
title: the message is already its question, and the title only a short
label for it.

Each block carries the form keys scoped to its question, so a digit
pressed on its heading picks from its options."
  (let* ((fields (agent-shell-elicitation--answerable (map-elt elicitation :fields)))
         (selects (seq-filter (lambda (field)
                                (memq (map-elt field :type)
                                      '(single-select multi-select)))
                              fields))
         (hide-heading (and (map-elt elicitation :message)
                            (length= fields 1))))
    (seq-map (lambda (field)
               (agent-shell-elicitation--make-form-text
                :text (agent-shell-elicitation--make-field-text
                       :id (map-elt elicitation :id)
                       :field field
                       :value (map-nested-elt elicitation (list :values (map-elt field :key)))
                       :custom (agent-shell-elicitation--field
                                elicitation (map-elt field :custom-key))
                       :custom-value (map-nested-elt
                                      elicitation (list :values (map-elt field :custom-key)))
                       :number (when-let* (((length> selects 1))
                                           (position (seq-position selects field #'eq)))
                                 (1+ position))
                       :hide-heading hide-heading)
                :id (map-elt elicitation :id)
                :key (map-elt field :key)))
             fields)))

(defun agent-shell-elicitation--add-wrap-prefixes (text)
  "Return TEXT with each line's `wrap-prefix' set to its hanging indent.

A long question or description then wraps under its own text rather
than back at the left margin.  The hang is the line's leading
whitespace, plus an option marker such as \"( ) \" or a question
number such as \"2. \" when the line starts with one.

For example:

  (agent-shell-elicitation--add-wrap-prefixes \"    2. Which?\\n      ( ) A\")
  => #(\"    2. Which?\\n      ( ) A\"
       0 13 (wrap-prefix \"       \" agent-shell-ui-nested-prefix t)
       14 25 (wrap-prefix \"          \" agent-shell-ui-nested-prefix t))"
  (let ((text (copy-sequence text))
        (start 0))
    (while (< start (length text))
      (let ((end (or (string-search "\n" text start) (length text))))
        (when (and (< start end)
                   ;; Already laid out by `line-prefix', as a preview's
                   ;; code block is: its own prefixes stand.
                   (not (get-text-property start 'wrap-prefix text))
                   (string-match
                    (rx (* " ")
                        (? (or (seq (any "([") (any " *x") (any ")]") " ")
                               (seq (+ digit) ". "))))
                    text start))
          (add-text-properties start end
                               (list 'wrap-prefix
                                     (make-string (- (match-end 0) start) ?\s)
                                     ;; Kept under the fragment's own indent
                                     ;; (see `agent-shell-ui--indent-text').
                                     'agent-shell-ui-nested-prefix t)
                               text))
        (setq start (1+ end))))
    text))

(defun agent-shell-elicitation--mark-form-start (text)
  "Return TEXT with its first character marked as a form's start.

`agent-shell-elicitation-jump-to-latest-form' looks for this mark to
find the latest form, then lands on its first control from there.  Only
pending forms carry it, so a settled form left on screen is never a
jump target.

Marked here rather than found by searching the rendered text, so it
cannot drift out of step with the layout."
  (when text
    (let ((marked (copy-sequence text)))
      (put-text-property 0 1 'agent-shell-elicitation-form-start t marked)
      marked)))

(defun agent-shell-elicitation--make-text (elicitation)
  "Create text to render the form for ELICITATION.

ELICITATION is the entry the variable `agent-shell--state' holds under
`:elicitations'.  Pure: every interaction mutates that entry and calls
this again, and the fresh body is pushed through
`agent-shell--update-fragment'.

For example:

   ╭─

       Please answer the following questions.

       1. Which approach should I take?

            (*) 1. Refactor first
            ( ) 2. Add first

       2. Which tests should run?

            [x] 1. Unit
            [ ] 2. Integration

        Submit (y)   Decline (d)

   ╰─"
  (let* ((pending (eq (map-elt elicitation :status) 'pending))
         (question (when-let* ((message (map-elt elicitation :message)))
                     (propertize (concat agent-shell-elicitation--indent message)
                                 'font-lock-face 'agent-shell-input
                                 'wrap-prefix agent-shell-elicitation--indent)))
         (sections (cond
                    ((map-elt elicitation :url)
                     (agent-shell-elicitation--make-url-texts elicitation))
                    (pending
                     (append (agent-shell-elicitation--make-field-texts elicitation)
                             (list (agent-shell-elicitation--make-buttons elicitation))))
                    (t
                     (list (agent-shell-elicitation--make-settled-text elicitation)))))
         (body (delq nil (cons question sections)))
         (text (format "╭─

%s

╰─"
            (agent-shell-elicitation--add-wrap-prefixes
             ;; A link from outside any turn is no jump target: answering
             ;; a later permission would otherwise move point back to it.
             (string-join (cons (if (and pending (not (map-elt elicitation :out-of-turn)))
                                    (agent-shell-elicitation--mark-form-start (car body))
                                  (car body))
                                (cdr body))
                          "\n\n")))))
    ;; The whole box, borders and blank lines included, so the keys do
    ;; not stop working wherever point happens to sit on it.
    (if pending
        (agent-shell-elicitation--make-form-text :text text :id (map-elt elicitation :id))
      text)))


;;; Requests

(defun agent-shell-elicitation--ask-tool-call-p (state tool-call-id)
  "Return non-nil when TOOL-CALL-ID in STATE is an ask-the-user tool call.

Told apart by its raw input carrying a `questions' list, the input
shape of Claude's AskUserQuestion.  The adapter sends that tool call
before the elicitation that bridges it, so it is already in STATE by
the time the form arrives.

For example, given STATE whose tool call \"toolu_1\" has the raw input

  ((questions . [((question . \"Which theme?\"))]))

  (agent-shell-elicitation--ask-tool-call-p state \"toolu_1\") => t
  (agent-shell-elicitation--ask-tool-call-p state nil) => nil"
  (when-let* ((tool-call-id)
              (questions (map-nested-elt state (list :tool-calls tool-call-id
                                                     :raw-input 'questions)))
              ((or (vectorp questions) (consp questions))))
    (length> questions 0)))

(cl-defun agent-shell-elicitation--on-create-request (&key state acp-request)
  "Handle an incoming \"elicitation/create\" ACP-REQUEST with STATE.

Parses the requested schema into fields, stores them under the request
id and renders the form.  A link is handled by
`agent-shell-elicitation--on-url-request' instead.  A mode we never
advertised is answered with an invalid-params error rather than
rendered, since responding to it would claim a capability we do not
have."
  (unless (member (map-nested-elt acp-request '(params mode))
                  agent-shell-elicitation--advertised-modes)
    (acp-send-response
     :client (map-elt state :client)
     :response `((:request-id . ,(map-elt acp-request 'id))
                 (:error . ,(acp-make-error
                             :code -32602
                             :message (format "Unsupported elicitation mode: %s"
                                              (map-nested-elt acp-request '(params mode)))))))
    (cl-return-from agent-shell-elicitation--on-create-request))
  (when (equal (map-nested-elt acp-request '(params mode)) "url")
    (agent-shell-elicitation--on-url-request :state state :acp-request acp-request)
    (cl-return-from agent-shell-elicitation--on-create-request))
  (let* ((request-id (map-elt acp-request 'id))
         (tool-call-id (map-nested-elt acp-request '(params toolCallId)))
         (question (map-nested-elt acp-request '(params message)))
         (subagent-session-id (car (agent-shell--session-subagent-group
                                    state (map-nested-elt acp-request '(params sessionId)))))
         (fields (agent-shell-elicitation--parse-schema
                  :requested-schema (map-nested-elt acp-request '(params requestedSchema))
                  :infer-custom-by-name (agent-shell-elicitation--ask-tool-call-p
                                         state tool-call-id))))
    (agent-shell-elicitation--put
     state request-id
     (list (cons :id request-id)
           (cons :tool-call-id tool-call-id)
           (cons :subagent-session-id subagent-session-id)
           ;; A subagent's form can be answered turns later, and must
           ;; still settle where it was raised.
           (cons :namespace-id (map-elt state :request-count))
           ;; The adapter emits the `tool_call' before the elicitation
           ;; referencing it, so a question already showing as that
           ;; call's title would otherwise be rendered twice.  Not for a
           ;; subagent, whose tool call shows in its own buffer.  Also drop
           ;; Antigravity's generic boilerplate message on a 1-question
           ;; form so point lands directly on the question heading.
           (cons :message (unless (or (and tool-call-id
                                           (not subagent-session-id)
                                           (equal question
                                                  (map-nested-elt
                                                   state (list :tool-calls tool-call-id :title))))
                                      (and (equal question "The agent has a question.")
                                           (= (length (agent-shell-elicitation--answerable fields)) 1)))
                            question))
           (cons :fields fields)
           (cons :values (agent-shell-elicitation--initial-values fields))
           (cons :status 'pending)))
    ;; Track as active so out-of-turn gating treats the form as in-turn
    ;; content, the way an in-flight `session/prompt' does.  A
    ;; subagent's is not the turn's: it may come, or stay, with none.
    (agent-shell-elicitation--ensure-state state)
    (unless subagent-session-id
      (map-put! state :active-requests
                (cons (list (cons :method "elicitation/create")
                            (cons :id request-id))
                      (map-elt state :active-requests))))
    (agent-shell-elicitation--render :state state :id request-id)
    (agent-shell-elicitation--jump-in-all-buffers :state state)
    ;; A form left unanswered blocks the turn exactly as an unanswered
    ;; permission does, so arm the same idle notification the permission
    ;; path arms.  Cancelled in `agent-shell-elicitation--respond'.
    (let ((data (list (cons :request-id request-id)
                      (cons :tool-call-id tool-call-id)
                      (cons :message question)
                      (cons :meta (map-nested-elt acp-request '(params _meta))))))
      (agent-shell--emit-event :event 'elicitation-request :data data)
      (agent-shell--start-idle-timer :event 'elicitation-request :data data))
    (map-put! state :last-entry-type "elicitation/create")))

(cl-defun agent-shell-elicitation--on-url-request (&key state acp-request)
  "Handle ACP-REQUEST, an \"elicitation/create\" in \"url\" mode, with STATE.

Renders a card offering the link.  Anything but an http(s) URL is
answered with an invalid-params error, since `browse-url' would hand
other schemes to whichever program claims them.

For example, params of:

  ((mode . \"url\")
   (sessionId . \"session-1\")
   (message . \"Authenticate with MCP server linear\")
   (url . \"https://linear.app/oauth?state=1\")
   (elicitationId . \"mcp-oauth-1\"))"
  (let* ((request-id (map-elt acp-request 'id))
         (message (map-nested-elt acp-request '(params message)))
         (url (map-nested-elt acp-request '(params url)))
         (out-of-turn (not (agent-shell--active-requests-p state)))
         (data (list (cons :request-id request-id)
                     (cons :tool-call-id (map-nested-elt acp-request '(params toolCallId)))
                     (cons :message message)
                     (cons :url url)
                     (cons :meta (map-nested-elt acp-request '(params _meta))))))
    (if (not (and (stringp url)
                  (let ((case-fold-search t))
                    (string-match-p "\\`https?://[^[:space:][:cntrl:]]+\\'" url))))
        (acp-send-response
         :client (map-elt state :client)
         :response `((:request-id . ,request-id)
                     (:error . ,(acp-make-error
                                 :code -32602
                                 :message "Only http and https URLs can be opened"))))
      ;; Not tracked in `:active-requests': the agent may wait on a link
      ;; for minutes with no turn in flight, and a turn that is in flight
      ;; is tracked there already.
      (agent-shell-elicitation--put
       state request-id
       (list (cons :id request-id)
             (cons :message message)
             (cons :subagent-session-id
                   (car (agent-shell--session-subagent-group
                         state (map-nested-elt acp-request '(params sessionId)))))
             (cons :tool-call-id (map-nested-elt acp-request '(params toolCallId)))
             (cons :url url)
             (cons :elicitation-id (map-nested-elt acp-request '(params elicitationId)))
             ;; Settled turns later, it must still replace this card.
             (cons :namespace-id (map-elt state :request-count))
             (cons :out-of-turn out-of-turn)
             (cons :status 'pending)))
      (agent-shell-elicitation--render :state state :id request-id)
      (unless out-of-turn
        (agent-shell-elicitation--jump-in-all-buffers :state state))
      (with-current-buffer (map-elt state :buffer)
        (agent-shell--emit-event :event 'elicitation-request :data data)
        (agent-shell--start-idle-timer :event 'elicitation-request :data data))
      (map-put! state :last-entry-type "elicitation/create"))))

(cl-defun agent-shell-elicitation--complete (&key state elicitation-id)
  "Settle the link ELICITATION-ID in STATE, which the agent reports done.

Comes from an \"elicitation/complete\" notification.  A link still
pending was opened some other way, so its request is accepted."
  (when-let* ((elicitation-id)
              (id (car (seq-find (lambda (entry)
                                   (equal (map-elt (cdr entry) :elicitation-id)
                                          elicitation-id))
                                 (map-elt state :elicitations))))
              ((memq (map-elt (agent-shell-elicitation--get state id) :status)
                     '(pending answered))))
    (agent-shell-elicitation--put
     state id (agent-shell-elicitation--assoc-put
               (agent-shell-elicitation--get state id) :completed t))
    (let ((agent-shell-elicitation--stay t))
      (unless (agent-shell-elicitation--respond :state state :id id :action 'accept)
        (agent-shell-elicitation--render :state state :id id)))))

(cl-defun agent-shell-elicitation--withdraw (&key state id)
  "Cancel elicitation ID in STATE, which the agent no longer waits for.

Comes from a \"$/cancel_request\" notification.  Leaves point alone,
since the user did not answer anything.  Does nothing when ID is not a
pending elicitation."
  (let ((agent-shell-elicitation--stay t))
    (agent-shell-elicitation--respond :state state :id id :action 'cancel)))

(cl-defun agent-shell-elicitation--render (&key state id)
  "Re-render elicitation ID's form from STATE.

The only supported re-render path: the UI layer keeps no content model,
so every interaction mutates state and pushes a freshly built body.
A native subagent's form is headed with its name, since nothing else
says who asks."
  (when-let* ((elicitation (agent-shell-elicitation--get state id)))
    (agent-shell--update-fragment
     :state state
     :namespace-id (map-elt elicitation :namespace-id)
     :block-id (format "elicitation-%s" id)
     :label-left (when-let* ((group (agent-shell--session-subagent-group
                                     state (map-elt elicitation :subagent-session-id))))
                   (concat (or (agent-shell--subagent-name-label (cdr group)) "Subagent")
                           " "
                           (propertize "asks" 'font-lock-face 'agent-shell-section-heading)))
     :body (with-current-buffer (map-elt state :buffer)
             (agent-shell-elicitation--make-text elicitation))
     :expanded t
     :navigation 'never
     :above-last-prompt (not (agent-shell--active-requests-p state)))))

(cl-defun agent-shell-elicitation--settle (&key state id)
  "Leave elicitation ID's answer in STATE on screen, as form or tool call.

A questionnaire bridged from an ask-the-user tool lives on in the tool
call that raised it, whose `content' spells the answers out in prose.
The form is removed there, so the answer reads the same whether it was
just given or replayed from a restored session -- the same tool call
rendering either way, since restore never brings the form back.

Anything else -- an elicitation from an MCP server, or one scoped to a
request rather than a session -- has no tool call behind it, so the
settled form stays as the only record of what was asked."
  (if (agent-shell-elicitation--tool-call-records-p :state state :id id)
      (progn
        (agent-shell--delete-fragment
         :state state
         :namespace-id (map-nested-elt state (list :elicitations id :namespace-id))
         :block-id (format "elicitation-%s" id))
        (when-let* ((elicitation (agent-shell-elicitation--get state id))
                    (tool-call-id (map-elt elicitation :tool-call-id))
                    (tool-call (map-nested-elt state (list :tool-calls tool-call-id))))
          ;; A subagent's tool call renders in the subagent's buffer.
          (let ((agent-shell--subagent-group
                 (agent-shell--session-subagent-group
                  state (map-elt elicitation :subagent-session-id))))
            (agent-shell--save-tool-call
             state tool-call-id
             (list (cons :elicitation-body
                         (agent-shell-elicitation--make-tool-call-summary elicitation))))
            (when (map-elt tool-call :group-id)
              (agent-shell--render-tool-call-fragment
               :state state :tool-call-id tool-call-id)))))
    (agent-shell-elicitation--render :state state :id id)))

(cl-defun agent-shell-elicitation--tool-call-records-p (&key state id)
  "Return non-nil when elicitation ID's tool call in STATE stands in for its form."
  (when-let* ((tool-call-id (map-nested-elt state (list :elicitations id :tool-call-id))))
    (agent-shell-elicitation--questionnaire-p
     (map-nested-elt state (list :tool-calls tool-call-id :raw-input)))))

(cl-defun agent-shell-elicitation--jump-in-all-buffers (&key state)
  "Reveal STATE's latest form in the shell buffer and its viewport."
  (with-current-buffer (map-elt state :buffer)
    (agent-shell-elicitation-jump-to-latest-form))
  (when-let* ((viewport-buffer (agent-shell-viewport--buffer
                               :shell-buffer (map-elt state :buffer)
                               :existing-only t)))
    (with-current-buffer viewport-buffer
      (agent-shell-elicitation-jump-to-latest-form))))

(defvar agent-shell-elicitation--stay nil
  "Non-nil while a command run away from its form is answering it.
Answering then leaves point alone instead of jumping to the next prompt.")

(cl-defun agent-shell-elicitation--respond (&key state id action)
  "Answer elicitation ID in STATE with ACTION and settle its form.

ACTION is one of `accept', `decline' or `cancel'.  Answering an
elicitation that already settled is a no-op, so a racing interrupt
cannot respond to one request twice."
  (when-let* ((elicitation (agent-shell-elicitation--get state id))
              ((eq (map-elt elicitation :status) 'pending)))
    (acp-send-response
     :client (map-elt state :client)
     :response (agent-shell-elicitation--make-response
                :request-id id
                :action action
                :url (map-elt elicitation :url)
                :fields (map-elt elicitation :fields)
                :values (map-elt elicitation :values)))
    (agent-shell-elicitation--put
     state id
     (agent-shell-elicitation--assoc-put
      elicitation :status (pcase action
                            ('accept 'answered)
                            ('decline 'declined)
                            (_ 'cancelled))))
    (map-put! state :active-requests
              (seq-remove (lambda (request)
                            (and (equal (map-elt request :method) "elicitation/create")
                                 (equal (map-elt request :id) id)))
                          (map-elt state :active-requests)))
    (agent-shell-elicitation--settle :state state :id id)
    (unless agent-shell-elicitation--stay
      (agent-shell--jump-to-latest-pending-prompt-in-all-buffers :state state))
    ;; Both of these read buffer-local state (the transcript path, the
    ;; event subscriptions), and answering can be driven from the
    ;; viewport buffer, so resolve them against the shell.
    (with-current-buffer (map-elt state :buffer)
      (agent-shell--cancel-idle-timer)
      (agent-shell--append-transcript
       :text (format "\n## Question (%s)\n\n%s\n"
                     (format-time-string "%F %T")
                     (substring-no-properties
                      (agent-shell-elicitation--make-settled-text
                       (agent-shell-elicitation--get state id))))
       :file-path agent-shell--transcript-file)
      (agent-shell--emit-event
       :event 'elicitation-response
       :data (list (cons :request-id id)
                   (cons :action action)
                   (cons :values (map-elt elicitation :values)))))
    t))

(cl-defun agent-shell-elicitation--cancel-pending (&key state)
  "Cancel every pending elicitation in STATE holding its turn up.

Called from `agent-shell-interrupt': without it, interrupting a shell
that is sitting on a form leaves the agent waiting for an answer that
is never coming.  A subagent's stays, as the subagent can keep running."
  (seq-reduce (lambda (cancelled entry)
                ;; `or' with the answer first, so every form is visited
                ;; rather than stopping at the first one cancelled.
                (or (unless (or (map-elt (cdr entry) :out-of-turn)
                                (map-elt (cdr entry) :subagent-session-id))
                      (agent-shell-elicitation--respond
                       :state state :id (car entry) :action 'cancel))
                    cancelled))
              ;; Copied, since responding rewrites `:elicitations'.
              (copy-sequence (map-elt state :elicitations))
              nil))


(cl-defun agent-shell-elicitation--abandon-pending (&key state)
  "Settle STATE's pending forms as cancelled, answering nothing.

For a turn that failed: the agent no longer waits for an answer and may
no longer be running, but the forms on screen would still offer one.
A link from outside any turn stays, as it was not the turn's, and so
does a subagent's form, as the subagent can keep running."
  (dolist (entry (copy-sequence (map-elt state :elicitations)))
    (unless (or (map-elt (cdr entry) :out-of-turn)
                (map-elt (cdr entry) :subagent-session-id))
      (agent-shell-elicitation--abandon :state state :id (car entry)))))

(cl-defun agent-shell-elicitation--abandon (&key state id)
  "Settle elicitation ID in STATE as cancelled, if pending, answering nothing."
  (when-let* ((elicitation (agent-shell-elicitation--get state id))
              ((eq (map-elt elicitation :status) 'pending)))
    (agent-shell-elicitation--put
     state id (agent-shell-elicitation--assoc-put elicitation :status 'cancelled))
    (agent-shell-elicitation--settle :state state :id id)))

(cl-defun agent-shell-elicitation--cancel-subagent-pending (&key state subagent-session-id
                                                                 tool-call-id unanswered)
  "Cancel the pending forms of SUBAGENT-SESSION-ID in STATE.
Only those about TOOL-CALL-ID, when given.  UNANSWERED non-nil sends
nothing, for an agent that is gone."
  (dolist (entry (copy-sequence (map-elt state :elicitations)))
    (when (and (equal (map-elt (cdr entry) :subagent-session-id) subagent-session-id)
               (or (not tool-call-id)
                   (equal (map-elt (cdr entry) :tool-call-id) tool-call-id)))
      (if unanswered
          (agent-shell-elicitation--abandon :state state :id (car entry))
        (agent-shell-elicitation--respond
         :state state :id (car entry) :action 'cancel)))))


;;; Commands

(defun agent-shell-elicitation--control-at-point ()
  "Return the elicitation control at point, or nil when there is none."
  (get-text-property (point) 'agent-shell-elicitation-control))

(defun agent-shell-elicitation--goto-control (control)
  "Move point back to CONTROL, when it is still rendered in this buffer.

Every interaction replaces the whole form body, so without this point
would land wherever the replacement left it rather than on the option
just toggled.  CONTROL carries identity only -- which elicitation,
field and option -- so it survives the value change that triggered the
re-render and still matches.

Lands on the control's TAB stop when it has one inside it, such as
within an option's \"( )\" marker, so point returns where TAB put it.

Returns the position moved to, or nil when CONTROL is gone (a settled
form has no controls left)."
  (when-let* ((found (save-mark-and-excursion
                       (goto-char (point-min))
                       (when-let* ((match (text-property-search-forward
                                           'agent-shell-elicitation-control
                                           control #'equal)))
                         (let* ((start (prop-match-beginning match))
                                (end (prop-match-end match))
                                (stop (if (get-text-property
                                           start 'agent-shell-elicitation-navigable)
                                          start
                                        (next-single-property-change
                                         start 'agent-shell-elicitation-navigable nil end))))
                           (if (< stop end) stop start))))))
    (agent-shell--jump-to-position found)
    found))

(defun agent-shell-elicitation--read-string (prompt initial)
  "Read a string with PROMPT, prefilled with INITIAL and point at its end.

Prefilled by inserting rather than through the INITIAL-INPUT argument
of `read-string', which is deprecated.  Follows
`agent-shell--prompt-queue-read' for the shape."
  (minibuffer-with-setup-hook
      (lambda ()
        (when initial
          (insert initial)))
    (read-string prompt)))

(cl-defun agent-shell-elicitation--read-value (&key field value)
  "Read a new value for FIELD from the minibuffer, starting at VALUE.

A number or integer field loops until the input parses, so bad input is
rejected while it can still be corrected rather than at submit time.
An integer field rejects a fractional value rather than truncating it:
answering 1.9 with 1 would report something the user did not type.
Each retry is prefilled with the text that was rejected, so the
correction starts from what was typed.  Returns nil when the field is
left empty, which omits it from the response.

Quitting the minibuffer leaves the field alone: this runs as an argument
to the call that stores the value, so nothing is stored."
  (let ((prompt (format "%s: " (agent-shell-elicitation--field-heading field)))
        (initial (when value (agent-shell-elicitation--render-value field value))))
    (pcase (map-elt field :type)
      ((or 'number 'integer)
       (let ((wholep (eq (map-elt field :type) 'integer))
             (input nil)
             (complaint ""))
         (while (not input)
           (let ((read (string-trim (agent-shell-elicitation--read-string
                                     (concat complaint prompt) initial))))
             (cond ((string-empty-p read) (setq input 'empty))
                   ((string-match-p (if wholep
                                        (rx bos (opt (any "+-")) (+ digit) eos)
                                      (rx bos (opt (any "+-"))
                                          (or (seq (+ digit) (opt "." (* digit)))
                                              (seq "." (+ digit)))
                                          eos))
                                    read)
                    (setq input (string-to-number read)))
                   ;; Complain in the prompt, which the re-opened minibuffer
                   ;; would otherwise cover, and hand back the rejected text:
                   ;; prefilling the original would prepend it to the retry.
                   (t (setq complaint (if wholep
                                          "Whole number needed.  "
                                        "Not a number.  "))
                      (setq initial read)))))
         (unless (eq input 'empty) input)))
      (_ (let ((read (agent-shell-elicitation--read-string prompt initial)))
           (unless (string-empty-p read) read))))))

(defun agent-shell-elicitation--set-values (state id pairs)
  "Store PAIRS against elicitation ID in STATE, then re-render once.

PAIRS is an alist of field key to value.  A nil value removes the
field, so it is omitted from the response.  Applied together, so
setting several renders once rather than through in-between forms."
  (when-let* ((elicitation (agent-shell-elicitation--get state id)))
    (agent-shell-elicitation--put
     state id
     (agent-shell-elicitation--assoc-put
      elicitation :values
      (seq-reduce (lambda (values pair)
                    (if (cdr pair)
                        (agent-shell-elicitation--assoc-put values (car pair) (cdr pair))
                      (map-delete (copy-alist values) (car pair))))
                  pairs
                  (map-elt elicitation :values))))
    (agent-shell-elicitation--render :state state :id id)))

(defun agent-shell-elicitation--set-value (state id key value)
  "Set field KEY of elicitation ID in STATE to VALUE and re-render.
A nil VALUE removes the field, so it is omitted from the response."
  (agent-shell-elicitation--set-values state id (list (cons key value))))

(defun agent-shell-elicitation--pending (state id)
  "Return elicitation ID's entry in STATE, or signal when it is not pending."
  (let ((elicitation (agent-shell-elicitation--get state id)))
    (unless (and elicitation (eq (map-elt elicitation :status) 'pending))
      (user-error "This question is no longer awaiting an answer"))
    elicitation))

(defun agent-shell-elicitation--perform (control &optional stay)
  "Do what CONTROL says, then return point to it unless STAY.

CONTROL names an elicitation, field, option and action, the way the
`agent-shell-elicitation-control' property of rendered text does, so
every command drives the form the same way whether it read CONTROL at
point or built it from a key.

Pass STAY when the command ran away from the form, so point is left
where it was, in the prompt being typed in, say."
  (let ((shell-buffer (agent-shell-elicitation--shell-buffer))
        (acted-in (current-buffer))
        (agent-shell-elicitation--stay stay))
    (with-current-buffer shell-buffer
      (let* ((state (agent-shell--state))
             (id (map-elt control :id))
             (elicitation (agent-shell-elicitation--pending state id)))
        (pcase (map-elt control :action)
          ;; Picking the option already picked clears it, so an optional
          ;; question can be left unanswered again.
          ('select
           (agent-shell-elicitation--set-value
            state id (map-elt control :key)
            (agent-shell-elicitation--keep-required-answered
             elicitation (map-elt control :key)
             (unless (equal (map-nested-elt elicitation
                                            (list :values (map-elt control :key)))
                            (map-elt control :value))
               (map-elt control :value)))))
          ('toggle
           (let ((current (map-nested-elt elicitation
                                          (list :values (map-elt control :key)))))
             (agent-shell-elicitation--set-value
              state id (map-elt control :key)
              (agent-shell-elicitation--keep-required-answered
               elicitation (map-elt control :key)
               (if (map-elt control :value)
                   (if (member (map-elt control :value) current)
                       (remove (map-elt control :value) current)
                     (append current (list (map-elt control :value))))
                 (if (eq current t) :false t))))))
          ('read
           (agent-shell-elicitation--set-value
            state id (map-elt control :key)
            (agent-shell-elicitation--read-value
             :field (agent-shell-elicitation--field elicitation (map-elt control :key))
             :value (map-nested-elt elicitation
                                    (list :values (map-elt control :key))))))
          ;; A select's free-text companion is a checkbox of its own:
          ;; ticking it reads the text, unticking it drops the text.
          ;; Either way the select's own pick is left alone.
          ('custom
           (agent-shell-elicitation--set-value
            state id (map-elt control :key)
            (agent-shell-elicitation--keep-required-answered
             elicitation (map-elt control :key)
             (unless (map-nested-elt elicitation (list :values (map-elt control :key)))
               (agent-shell-elicitation--read-value
                :field (agent-shell-elicitation--field elicitation (map-elt control :key)))))))
          ('submit (agent-shell-elicitation--submit :state state :id id))
          ('copy-url
           (kill-new (map-elt elicitation :url))
           (agent-shell-elicitation--respond :state state :id id :action 'accept)
           (message "URL copied, open it to continue"))
          ;; Declining a link turns down one sign-in, not the turn.
          ((and 'decline (guard (map-elt elicitation :url)))
           (agent-shell-elicitation--respond :state state :id id :action 'decline)
           (message "Declined"))
          ('decline
           (agent-shell-elicitation--respond :state state :id id :action 'decline)
           (message "Declined")
           ;; Like rejecting a permission, declining also interrupts:
           ;; left to carry on, the agent does not know why it was
           ;; declined, so stop and let the user course-correct.
           (agent-shell-interrupt t)))))
    (unless stay
      (with-current-buffer acted-in
        (agent-shell-elicitation--goto-control control)))))

(defun agent-shell-elicitation-act ()
  "Act on the elicitation control at point.

Reads which elicitation, field and option the control names from its
text properties, then mutates the authoritative entry in the variable
`agent-shell--state' and re-renders.  Named rather than a per-control
closure so it stays rebindable (see issue #759)."
  (declare (modes agent-shell-mode))
  (interactive)
  (agent-shell-elicitation--perform
   (or (agent-shell-elicitation--control-at-point)
       (user-error "No question control at point"))))

(defun agent-shell-elicitation-type-into-field ()
  "Edit the text field at point, starting with the key just typed."
  (declare (modes agent-shell-mode))
  (interactive)
  (push last-command-event unread-command-events)
  (condition-case err
      (agent-shell-elicitation-act)
    ;; Unread, the key would run again as a command of its own.
    (t (when (eq (car unread-command-events) last-command-event)
         (pop unread-command-events))
       (signal (car err) (cdr err)))))

(defun agent-shell-elicitation--scope-at-point ()
  "Return the elicitation and field the form text at point belongs to.
The result has `:id' and `:key', and is nil outside a pending form."
  (or (agent-shell-elicitation--control-at-point)
      (get-text-property (point) 'agent-shell-elicitation-scope)))

(defun agent-shell-elicitation--newest-pending-id ()
  "Return the id of the form that arrived last and is still pending, or nil.

Read from `:active-requests', which gains a form when it arrives and
loses it when it is answered.  Not from `:elicitations': storing a
form moves it to the front, so its order says which one was touched
last rather than which one the agent asked last.  Links are not
tracked there, so one is only returned when no form is pending."
  (with-current-buffer (agent-shell-elicitation--shell-buffer)
    (or (map-elt (seq-find (lambda (request)
                             (equal (map-elt request :method) "elicitation/create"))
                           (map-elt (agent-shell--state) :active-requests))
                 :id)
        (car (seq-find (lambda (entry)
                         (and (map-elt (cdr entry) :url)
                              (eq (map-elt (cdr entry) :status) 'pending)))
                       (map-elt (agent-shell--state) :elicitations))))))

(defun agent-shell-elicitation--target ()
  "Return the form a command acts on, and whether point is on it.

The form at point when there is one, otherwise the newest pending one,
so a command bound across the whole buffer, or run from the prompt,
still has a form to answer.  Returns (SCOPE . ON-FORM), where SCOPE has
`:id' and `:key' as `agent-shell-elicitation--scope-at-point' does."
  (if-let* ((scope (agent-shell-elicitation--scope-at-point)))
      (cons scope t)
    (cons (list (cons :id (or (agent-shell-elicitation--newest-pending-id)
                              (user-error "No question awaiting an answer")))
                (cons :key nil))
          nil)))

(defun agent-shell-elicitation--question-key (elicitation key)
  "Return the key of the question in ELICITATION a digit at KEY picks from.

That is KEY's own select, the select KEY is the free-text answer of,
or, from anywhere else in the form, its first select.  Nil when the
form asks no multiple-choice question at all."
  (let ((field (agent-shell-elicitation--field elicitation key))
        (select-p (lambda (field)
                    (memq (map-elt field :type) '(single-select multi-select)))))
    (cond ((map-elt field :folded-into))
          ((funcall select-p field) key)
          (t (map-elt (seq-find select-p (map-elt elicitation :fields)) :key)))))

(defun agent-shell-elicitation--option-controls (elicitation key)
  "Return the controls of select KEY in ELICITATION, in numbered order.

One per option, then one for the free-text answer when the question has
one, built the way `agent-shell-elicitation--make-option-line' renders
them, so point can find the one just picked."
  (let* ((id (map-elt elicitation :id))
         (field (agent-shell-elicitation--field elicitation key))
         (action (if (eq (map-elt field :type) 'multi-select) 'toggle 'select)))
    (append
     (seq-map (lambda (option)
                (list (cons :id id) (cons :key key)
                      (cons :value (map-elt option :value)) (cons :action action)))
              (map-elt field :options))
     (when-let* ((custom-key (map-elt field :custom-key))
                 ((agent-shell-elicitation--field elicitation custom-key)))
       (list (list (cons :id id) (cons :key custom-key)
                   (cons :value nil) (cons :action 'custom)))))))

(defun agent-shell-elicitation-pick-option (number)
  "Pick option NUMBER of the question at point.

Bound to the digits in `agent-shell-elicitation-form-map', which name
the option they pick.  Point above every question, on the form's own
question line where it arrives, picks from the first one.  In a
multi-select, picking an option again unticks it, and the number after
the last option is the free-text answer, when there is one.

Run away from any form, it picks from the first question of the newest
pending one and leaves point where it is.

Run from a key other than a digit, NUMBER is read from the minibuffer."
  (declare (modes agent-shell-mode))
  (interactive (list (if (and (characterp last-command-event)
                              (<= ?1 last-command-event ?9))
                         (- last-command-event ?0)
                       (read-number "Option: "))))
  (pcase-let ((`(,scope . ,on-form) (agent-shell-elicitation--target)))
    (agent-shell-elicitation--perform
     (with-current-buffer (agent-shell-elicitation--shell-buffer)
       (let* ((elicitation (agent-shell-elicitation--pending
                            (agent-shell--state) (map-elt scope :id)))
              (key (or (agent-shell-elicitation--question-key
                        elicitation (map-elt scope :key))
                       (user-error "No options to pick in this form"))))
         (or (and (> number 0)
                  (nth (1- number)
                       (agent-shell-elicitation--option-controls elicitation key)))
             (user-error "No option %d" number))))
     (not on-form))))

(defun agent-shell-elicitation--form-command (action)
  "Run the form-wide ACTION, `submit' or `decline', for the form at point.
Away from any form, run it for the newest pending one."
  (pcase-let ((`(,scope . ,on-form) (agent-shell-elicitation--target)))
    (agent-shell-elicitation--perform
     (list (cons :id (map-elt scope :id))
           (cons :key nil) (cons :value nil) (cons :action action))
     (not on-form))))

(defun agent-shell-elicitation-submit ()
  "Submit the form at point, as its Submit button does.
Away from any form, submit the newest pending one."
  (declare (modes agent-shell-mode))
  (interactive)
  (agent-shell-elicitation--form-command 'submit))

(defun agent-shell-elicitation-decline ()
  "Decline the form at point, as its Decline button does.
Away from any form, decline the newest pending one."
  (declare (modes agent-shell-mode))
  (interactive)
  (agent-shell-elicitation--form-command 'decline))

(cl-defun agent-shell-elicitation--submit (&key state id)
  "Submit elicitation ID in STATE, or say why it cannot be submitted.
Submitting a link opens it in the browser."
  (let ((elicitation (agent-shell-elicitation--get state id)))
    (if-let* ((blocker (agent-shell-elicitation--blocker elicitation)))
        (user-error "Cannot submit: %s" (cdr blocker))
      ;; Opened first, so a browser that fails to start leaves the link
      ;; pending.
      (when (map-elt elicitation :url)
        (browse-url (map-elt elicitation :url)))
      (agent-shell-elicitation--respond :state state :id id :action 'accept)
      (message (if (map-elt elicitation :url) "Opened in browser" "Answer sent")))))

(defun agent-shell-elicitation-interrupt ()
  "Interrupt the shell backing the form at point.

Bound on the form's own controls so the usual interrupt key still works
there, where `agent-shell-mode-map' is shadowed by the form's keymap.
On a link from outside any turn there is nothing to interrupt, so only
the link is cancelled.  So is a subagent's form, which an interrupt
leaves open."
  (declare (modes agent-shell-mode))
  (interactive)
  (let ((id (map-elt (agent-shell-elicitation--scope-at-point) :id)))
    (with-current-buffer (agent-shell-elicitation--shell-buffer)
      (if-let* ((elicitation (agent-shell-elicitation--get (agent-shell--state) id))
                ((or (map-elt elicitation :out-of-turn)
                     (map-elt elicitation :subagent-session-id))))
          (agent-shell-elicitation--respond
           :state (agent-shell--state) :id id :action 'cancel)
        (agent-shell-interrupt t)))))


;;; Navigation

(defun agent-shell-elicitation-next-field ()
  "Jump to the next elicitation form control."
  (declare (modes agent-shell-mode))
  (interactive)
  (when-let* ((found (save-mark-and-excursion
                       (when (get-text-property (point) 'agent-shell-elicitation-navigable)
                         (when-let* ((next-change (next-single-property-change
                                                   (point) 'agent-shell-elicitation-navigable)))
                           (goto-char next-change)))
                       (when-let* ((next (text-property-search-forward
                                          'agent-shell-elicitation-navigable t t)))
                         (prop-match-beginning next)))))
    (deactivate-mark)
    (goto-char found)
    found))

(defun agent-shell-elicitation-previous-field ()
  "Jump to the previous elicitation form control."
  (declare (modes agent-shell-mode))
  (interactive)
  (when-let* ((found (save-mark-and-excursion
                       (when (get-text-property (point) 'agent-shell-elicitation-navigable)
                         (when-let* ((prev-change (previous-single-property-change
                                                   (point) 'agent-shell-elicitation-navigable)))
                           (goto-char prev-change)))
                       (when-let* ((prev (text-property-search-backward
                                          'agent-shell-elicitation-navigable t t)))
                         (prop-match-beginning prev)))))
    (deactivate-mark)
    (goto-char found)
    found))

(defun agent-shell-elicitation--latest-form-position ()
  "Return the position of the latest pending form's first control.

A form with nothing to answer yields its start.  Returns nil when no
form is pending.  Point is left untouched."
  (save-mark-and-excursion
    (goto-char (point-max))
    (when-let* ((match (text-property-search-backward
                        'agent-shell-elicitation-form-start t t)))
      (goto-char (prop-match-beginning match))
      (if-let* ((control (text-property-search-forward
                          'agent-shell-elicitation-navigable t t)))
          (prop-match-beginning control)
        (prop-match-beginning match)))))

(defun agent-shell-elicitation-jump-to-latest-form ()
  "Jump to the first control of the latest elicitation form.

Point lands where TAB would first stop, inside the first option's
marker, so the form can be answered right away.  A form with nothing to
answer lands on its buttons.

Syncs that position into every window showing the buffer, across
frames, so the form is revealed even when the shell window is not the
selected one.  A bare `goto-char' would only move point in the selected
window.

Returns non-nil if a form was found, nil otherwise."
  (declare (modes agent-shell-mode))
  (interactive)
  (when-let* ((found (agent-shell-elicitation--latest-form-position)))
    (deactivate-mark)
    (agent-shell--jump-to-position found)
    t))

(provide 'agent-shell-elicitation)

;;; agent-shell-elicitation.el ends here
