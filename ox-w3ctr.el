;;; ox-w3ctr.el --- Org W3C TR HTML export back-end -*- lexical-binding:t;-*-

;; Copyright (C) 2024-2026 include-yy <yy@egh0bww1.com>

;; Author: include-yy <yy@egh0bww1.com>
;; Maintainer: include-yy <yy@egh0bww1.com>
;; Created: 2024-03-18 04:51:00+0900

;; Package-Version: 0.3.3
;; Package-Requires: ((emacs "32.0.50"))
;; Keywords: tools, hypermedia
;; URL: https://github.com/include-yy/ox-w3ctr

;; SPDX-License-Identifier: GPL-3.0-or-later

;; Ox-w3ctr is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published
;; by the Free Software Foundation, either version 3 of the License,
;; or (at your option) any later version.

;; Ox-w3ctr is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with Ox-w3ctr.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;;   /\_/\*    ___ __  __    __    __  ___   ___ _____ ___    ,___,
;;  ( o.o )   / _ \\ \/ / __ \ \/\/ /   __| / __|_   _| _ \   (o,o)
;;  /|   |\   \___//_/\_\     \_/\_/   ___| \___| |_| |_|_\   /)__)
;;
;; This library implements an HTML5 export back-end for Org mode styled
;; after W3C Technical Reports, originally based on `ox-html.el'.
;;
;; Quick start:
;;
;; Load `ox-w3ctr' and invoke `org-export-dispatch' (C-c C-e):
;; - w H : export to an HTML buffer (`org-w3ctr-export-as-html')
;; - w h : export to an HTML file (`org-w3ctr-export-to-html')
;; - w o : export to an HTML file and open it
;;
;; Configuration options live under the `org-export-w3ctr' customization
;; group.
;;
;; The bundled `assets/' directory provides the W3C TR stylesheet and
;; navigation script.  An optional Node.js helper in `jstools/' adds
;; Shiki syntax highlighting and server-side MathJax rendering.
;;
;; For readers interested in the W3C Technical Report markup and styling
;; conventions this back-end draws from, see:
;; - ReSpec (https://respec.org/docs/)
;; - Bikeshed (https://speced.github.io/bikeshed/)
;; - W3C TR 2021 Stylesheets (https://www.w3.org/StyleSheets/TR/2021/)
;; - W3C TR Design (https://github.com/w3c/tr-design)
;;
;; Acknowledgments:
;;
;; Thanks to the AI models that helped with refactoring, testing,
;; and reviewing this package:
;; - **Claude 5.5 Opus, Claude Fable 5** (https://www.anthropic.com/)
;; - DeepSeek 4.0 Pro, DeepSeek 4.0 Flash, DeepSeek 4.1 Flash
;;   (https://www.deepseek.com/)
;; - MiMo 2.5 Pro, MiMo 2.6 Pro, MiMo 2.6 Pro UltraSpeed
;;   (https://mimo.mi.com/)
;; - Gemini 4 Hydrogen, ***Gemini 4 Neon***, Gemini 4 Carbon
;;   (https://gemini.google.com/)
;; - **GPT 6.2 Astra**, GPT 6.2 Sol, ***GPT 6.3 Astra*** (https://openai.com/)
;; - Grok 4.7 (https://x.ai/)
;;
;; And to the coding agents that drove the workflow:
;; - OpenCode (https://opencode.ai/)
;; - Pi (https://pi.dev/)
;; - Claude Code (https://claude.com/product/claude-code)
;; - DeepSeek Harness (https://www.deepseek.com/harness/)
;; - Antigravity (https://antigravity.google/)
;; - Cursor (https://cursor.com/)
;; - Codex (https://openai.com/codex/)
;;
;; Special thanks to Shikasar7 <cicalashi@gmail.com>, who pushed me down
;; the coding-agent rabbit hole and is therefore indirectly responsible
;; for all the refactored lines below.

;;; History:

;; See the Git log for changes and the Git tags for releases.

;;; Code:

;;;; Dependencies
(require 'subr-x)
(require 'inline)
(require 'pcase)
(require 'seq)
(require 'time-date)
(require 'jsonrpc)
(require 'url-util)
(require 'xml)
(require 'ox)

;;;; Fundamental utilities
(defconst t-version "0.3.3"
  "Version string of the ox-w3ctr package.")

(define-error 't-error "ox-w3ctr-error")

(defun t-error (string &rest args)
  "Signal an `org-w3ctr-error' error.  STRING is formatted with ARGS."
  (declare (ftype (function (string &rest t) nil)))
  (signal 't-error (list (apply #'format-message string args))))

(defconst t--dir
  (let ((source (or load-file-name buffer-file-name)))
    (unless source
      (t-error "Cannot determine the ox-w3ctr directory"))
    (file-name-directory source))
  "The root directory of the ox-w3ctr package.")

;; All transcoders share INFO.  `org-w3ctr--pput' ignores the return
;; value of `plist-put', so check that other transcoders can see both
;; updated and new properties through the original non-empty plist.
(unless (let ((p (list :old nil)))
          (and (eq p (plist-put p :old 'updated))
               (eq p (plist-put p :new 'added))
               (eq (plist-get p :old) 'updated)
               (eq (plist-get p :new) 'added)))
  (t-error "`plist-put' does not modify a non-empty plist in place"))

;;;; Define Back-End
(org-export-define-backend 'w3ctr
  '(;; See https://orgmode.org/worg/org-syntax.html for Org syntax.
    ;; Entries follow the definition order in this file; items outside
    ;; their Org syntax category are noted inline.
    ;;@ greater elements
    ;; footnote-definition                      (collected by ox)
    ;; inlinetasks `inlinetask'                 (not implemented)
    ;; property drawers `property-drawer'       (not implemented)
    (center-block . t-center-block)             ; #+begin_center
    (drawer . t-drawer)                         ; :name: ... :end:
    (dynamic-block . t-dynamic-block)           ; #+begin: name para
    (footnote-reference . t-footnote-reference) ; [fn:] (an object)
    (item . t-item)                             ; plain list item
    (plain-list . t-plain-list)                 ; plain list
    (quote-block . t-quote-block)               ; #+begin_quote
    (special-block . t-special-block)           ; #+begin_{sth}
    (table-cell . t-table-cell)                 ; | | (an object)
    (table-row . t-table-row)                   ; | | (a lesser element)
    (table . t-table)                           ; | | | \n | | |
    ;;@ lesser elements
    ;; babel call                               (expanded by ox)
    ;; clock `clock'                            (not implemented)
    ;; comments                                 (not exported)
    ;; comment block                            (not exported)
    ;; diary sexp `diary-sexp'                  (not implemented)
    ;; node properties `node-property'          (not implemented)
    ;; planning `planning'                      (not implemented)
    (export-block . t-export-block)             ; #+begin_export
    (export-snippet . t-export-snippet)         ; @@html:something@@ (an object)
    (fixed-width . t-fixed-width)               ; ^: contents
    (horizontal-rule . t-horizontal-rule)       ; -----------
    (keyword . t-keyword)                       ; #+KEY: value
    (verse-block . t-verse-block)               ; #+begin_verse
    (latex-fragment . t-latex-fragment)         ; \(, \[ (an object)
    (latex-environment . t-latex-environment)   ; \begin
    (paragraph . t-paragraph)                   ; \n ... \n
    (example-block . t-example-block)           ; #+begin_example
    (src-block . t-src-block)                   ; #+begin_src lang
    (inline-src-block . t-inline-src-block)     ; src_LANG{body} (an object)
    ;;@ objects
    ;; citation                                 (handled by oc)
    ;; citation reference                       (handled by oc)
    ;; inline babel calls                       (expanded by ox)
    ;; macros                                   (expanded by ox)
    (entity . t-entity)                         ; \alpha, \cent
    (line-break . t-line-break)                 ; \\
    (target . t-target)                         ; <<target>>
    (radio-target . t-radio-target)             ; <<<contents>>>
    (statistics-cookie . t-statistics-cookie)   ; [%] [/]
    (subscript . t-subscript)                   ; a_{b}
    (superscript . t-superscript)               ; a^{b}
    (bold . t-bold)                             ; *a*
    (italic . t-italic)                         ; /a/
    (underline . t-underline)                   ; _a_
    (verbatim . t-verbatim)                     ; =a=
    (code . t-code)                             ; ~a~
    (strike-through . t-strike-through)         ; +a+
    (plain-text . t-plain-text)
    (timestamp . t-timestamp)                   ; <...>, [...]
    (link . t-link)                             ; [[...][...]]
    ;;@ headline section
    (section . t-section)
    (headline . t-headline)
    ;;@ top-level structure
    (inner-template . t-inner-template)
    (template . t-template))
  :filters-alist '((:filter-options . t-options-filter)
                   (:filter-parse-tree . t-image-link-filter)
                   (:filter-final-output . t-final-function))
  :menu-entry
  '(?w "Export to W3CTR HTML"
       ((?H "As HTML buffer" t-export-as-html)
        (?h "As HTML file" t-export-to-html)
        (?o "As HTML file and open"
            (lambda (a s v b)
              (if a (t-export-to-html t s v b)
                (org-open-file (t-export-to-html nil s v b)))))))
  :options-alist
  '(;; Footnote
    (:html-footnote-wrapper nil nil t-footnote-wrapper)
    (:html-footnote-separator nil nil t-footnote-separator)
    (:html-footnote-section-title nil nil t-footnote-section-title)
    ;; Item and Plain Lists
    (:html-checkbox-type nil nil t-checkbox-type)
    ;; Special Block
    (:html-special-block-alist nil nil t-special-block-alist)
    (:html-special-block-head-function nil nil t-special-block-head-function)
    ;; LaTeX
    (:with-latex nil "tex" t-with-latex)
    (:html-latex-preamble "HTML_LATEX" nil nil newline)
    (:html-math-custom-format-function nil nil t-math-custom-format-function)
    ;; Fontify: token IR
    (:html-fontify-faces nil nil t-fontify-faces)
    (:html-fontify-extra-faces nil nil t-fontify-extra-faces)
    (:html-fontify-lang-alist nil nil t-fontify-lang-alist)
    ;; Fontify: font-lock engine
    (:html-fontify-face-fallback nil nil t-fontify-face-fallback)
    (:html-fontify-run-mode-hooks nil nil t-fontify-run-mode-hooks)
    (:html-fontify-reuse-buffer nil nil t-fontify-reuse-buffer)
    ;; Fontify: Shiki engine
    (:html-fontify-shiki-timeout nil nil t-fontify-shiki-timeout)
    ;; Fontify: dispatcher
    (:html-fontify-method nil "fontify" t-fontify-method)
    (:html-fontify-on-error nil nil t-fontify-on-error)
    (:html-fontify-unknown-language nil nil t-fontify-unknown-language)
    (:html-fontify-client-config nil nil t-fontify-client-config)
    (:html-fontify-client-head-function nil nil t-fontify-client-head-function)
    ;; Markup texts
    (:html-text-markup-alist nil nil t-text-markup-alist)
    ;; Timestamp
    (:html-timezone "HTML_TIMEZONE" nil t-timezone)
    (:html-export-timezone "HTML_EXPORT_TIMEZONE" nil t-export-timezone)
    (:html-timestamp-formats nil nil t-timestamp-formats)
    (:html-timestamp-format-function nil nil t-timestamp-format-function)
    ;; Link and Images
    (:html-link-org-files-as-html nil nil t-link-org-files-as-html)
    (:html-inline-images nil "html-inline-images" t-inline-images)
    (:html-inline-image-rules nil nil t-inline-image-rules)
    (:html-extension nil nil t-extension)
    (:html-external-link-function nil nil t-external-link-function)
    ;; Todo
    (:html-todo-kwd-class-prefix nil nil t-todo-kwd-class-prefix)
    (:html-todo-format-function nil nil t-todo-format-function)
    ;; Priority
    (:html-priority-format-function nil nil t-priority-format-function)
    ;; Tags
    (:html-tags-format-function nil nil t-tags-format-function)
    (:html-tag-class-prefix nil nil t-tag-class-prefix)
    ;; Headline
    (:html-headline-format-function nil nil t-headline-format-function)
    (:html-toplevel-hlevel nil nil t-toplevel-hlevel)
    (:html-honor-ox-headline-levels nil nil t-honor-ox-headline-levels)
    (:html-container nil nil t-container-element)
    (:html-self-link-headlines nil "html-self-link-headlines" t-self-link-headlines)
    (:html-heading-format-function nil nil t-heading-format-function)
    ;; <meta>
    (:html-viewport nil nil t-viewport)
    (:html-meta-tags nil nil t-meta-tags)
    (:author "AUTHOR" nil user-full-name space)
    (:description "DESCRIPTION" nil nil newline)
    (:keywords "KEYWORDS" nil nil space)
    ;; Math
    (:html-mathjax-config nil nil t-mathjax-config)
    (:html-math-head-function nil nil t-math-head-function)
    ;; <head>
    (:html-head "HTML_HEAD" nil t-head newline)
    (:html-head-extra "HTML_HEAD_EXTRA" nil t-head-extra newline)
    (:html-head-include-style nil "html-style" t-head-include-style)
    ;; Navbar
    (:html-link-home "HTML_LINK_HOME" nil t-link-home)
    (:html-link-up "HTML_LINK_UP" nil t-link-up)
    (:html-home/up-format "HTML_HOME/UP_FORMAT" nil t-home/up-format newline)
    ;; Org applies 'parse' to Lisp defaults too, including vectors.
    ;; Keep the winning value separate from Org's parsed keyword objects.
    (:html-link-navbar "HTML_LINK_NAVBAR" nil t-link-navbar)
    (:html-navbar-objects "HTML_LINK_NAVBAR" nil nil parse)
    (:html-navbar-format-function nil nil t-navbar-format-function)
    ;; CC badges
    (:html-use-cc-badges nil "cc-badges" t-use-cc-badges)
    (:html-license nil "license" t-public-license)
    (:html-license-format-function nil nil t-license-format-function)
    (:html-cc-badges-format-function nil nil t-cc-badges-format-function)
    ;; Pre/Postamble
    (:html-include-preamble nil "html-preamble" t)
    (:html-preamble nil nil t-preamble)
    (:html-include-postamble nil "html-postamble" t)
    (:html-postamble nil nil t-postamble)
    (:creator "CREATOR" nil t-creator-string)
    ;; Table of Contents
    (:html-toc-element nil nil t-toc-element)
    (:html-toc-title nil nil t-toc-title)
    (:html-toc-headline-format-function nil nil t-toc-headline-format-function)
    ;; Template
    (:html-logo "HTML_LOGO" nil t-logo)
    ;; Org applies `parse' to Lisp defaults too; keep the parsed keyword
    ;; objects separate so a Lisp logo value is not parsed.
    (:html-logo-objects "HTML_LOGO" nil nil parse)
    (:html-logo-format-function nil nil t-logo-format-function)
    (:html-include-fixup-js nil "fixup-js" t-include-fixup-js)
    (:html-fixup-js "HTML_FIXUP_JS" nil t-fixup-js newline)
    (:subtitle "SUBTITLE" nil nil parse)
    ;; Misc
    (:html-indent nil nil t-indent)))

;;; User Configuration Variables.

(defgroup org-export-w3ctr nil
  "Options for exporting Org mode files to HTML."
  :tag "Org Export W3CTR HTML"
  :group 'org-export)

;;;; Footnote
(defcustom t-footnote-wrapper '("[" . "]")
  "Cons cell (PREFIX . SUFFIX) wrapping footnote references and labels.

PREFIX and SUFFIX are raw HTML strings placed before and after the
footnote link in references, or before and after the label in the
footnotes section."
  :group 'org-export-w3ctr
  :type '(cons (string :tag "Prefix") (string :tag "Suffix"))
  :safe (lambda (v)
          (and (consp v) (stringp (car v)) (stringp (cdr v)))))

(defcustom t-footnote-separator ""
  "Raw HTML inserted between adjacent footnote references.
Whitespace between references in the Org source prevents insertion.
The default empty string adds no separator."
  :group 'org-export-w3ctr
  :type 'string
  :safe #'stringp)

(defcustom t-footnote-section-title "References"
  "Heading text of the footnotes section.

W3C technical reports use \"References\".  Unlike ox-html, which
derives its heading from the translation machinery
\(`org-export-translate'), this is a plain string to set per
installation."
  :group 'org-export-w3ctr
  :type 'string
  :safe #'stringp)

;;;; Item and Plain Lists
(defconst t-checkbox-types
  '((unicode
     (on . "&#x2611;")
     (off . "&#x2610;")
     (trans . "&#x2612;"))
    (ascii
     (on . "<code>[X]</code>")
     (off . "<code>[&#xa0;]</code>")
     (trans . "<code>[-]</code>"))
    (html
     (on . "<input type=\"checkbox\" checked>")
     (off . "<input type=\"checkbox\">")
     (trans . "<input type=\"checkbox\">")))
  "Alist of checkbox types.
The cdr of each entry is an alist of three checkbox states for
HTML export: `on', `off' and `trans'.

Choices are:
  `unicode' Unicode characters (HTML entities)
  `ascii'   ASCII characters
  `html'    HTML checkboxes")

(defcustom t-checkbox-type 'unicode
  "Specify the type of checkboxes for HTML export.

Possible values are the keys of `org-w3ctr-checkbox-types', whose
markup is described there."
  :group 'org-export-w3ctr
  :type (cons 'choice
              (mapcar (lambda (entry) (list 'const (car entry)))
                      t-checkbox-types))
  :safe (lambda (v) (and (assq v t-checkbox-types) t)))

;;;; Special Block
;; See https://html.spec.whatwg.org/#valid-custom-element-name
(defconst t--custom-element-name-regexp
  (rx string-start
      (any "a-z")
      (* (any "a-z0-9._"))
      "-"
      (* (any "a-z0-9._-"))
      string-end)
  "Regexp for the ASCII name syntax used by this back-end.
Match it with `org-w3ctr--custom-element-name-p', which turns off
case folding and excludes `org-w3ctr--custom-element-reserved-regexp'.")

(defconst t--custom-element-reserved-regexp
  (rx string-start
      (or "annotation-xml" "color-profile"
          "font-face" "font-face-src" "font-face-uri"
          "font-face-format" "font-face-name"
          "missing-glyph")
      string-end)
  "Regexp matching the eight WHATWG reserved custom element names.
Match with `case-fold-search' bound to nil.")

(defun t--custom-element-name-p (name)
  "Return t if the back-end accepts NAME as a custom element name.
NAME must start with a lowercase ASCII letter and contain a hyphen.
Allow only lowercase ASCII letters, digits, dots, underscores and
hyphens.  Exclude the eight reserved SVG and MathML names."
  (declare (ftype (function (string) boolean))
           (pure t) (important-return-value t))
  (let ((case-fold-search nil))
    (and (string-match-p t--custom-element-name-regexp name)
         (not (string-match-p t--custom-element-reserved-regexp name))
         t)))

(defcustom t-special-block-alist nil
  "Alist of special block handlers and custom element definitions.

Each entry is (NAME . PLIST) where NAME is a unique non-empty string
matching the special block type.  Without `:handler', NAME must pass
the ASCII naming rules of `org-w3ctr--custom-element-name-p'.  For
example, (\"x-card\") alone exports the block as <x-card>...</x-card>.

The following keys control rendering and resources.

- `:handler'    function (ATTRS CONTENTS PARAMS INFO) returning the
                complete HTML string; NAME needs no hyphen and may
                override special block types such as note or section.
                Org parses quote as a separate element type with its
                own transcoder.  Incompatible with `:transform' and a
                non-blank `:template'.
- `:transform'  function (CONTENTS PARAMS INFO) returning preprocessed
                inner HTML for a custom element.
- `:template'   raw HTML string inserted before a custom element's
                contents (for example, Declarative Shadow DOM).
- `:css', `:src'    URL string or list of URL strings for <head>.
- `:style', `:script'  inline CSS or module JS string for <head>.

ATTRS is a formatted HTML attribute string with a leading space when
non-empty.  Insert it in the opening tag of the element that should
carry the block's id so cross-references can reach it.  For example, use
  (format \"<aside%s>%s</aside>\" attrs contents).

For both callbacks, CONTENTS is a string of rendered HTML, empty for
an empty block.  INFO is the export options plist.

PARAMS is the text after the block name on the opening line, as a
string with leading and trailing whitespace removed, or nil if blank.
For example, #+begin_my-card :title Hi :self-link t passes the string
\":title Hi :self-link t\" to either callback.

A `:handler' interprets PARAMS and supplies its own self-links.
For a custom element, the back-end reads `:self-link' (t or nil,
default nil) without removing it from PARAMS.  When enabled, the
block needs an ID and the link precedes the transformed body.

Each key may occur only once per entry.
Other keys are left to `org-w3ctr-special-block-head-function'.
Malformed, invalid, or duplicate entries signal `org-w3ctr-error'."
  :group 'org-export-w3ctr
  :type '(alist :key-type string :value-type plist))

(defcustom t-special-block-head-function
  #'t-special-block-head-default-function
  "Function returning the <head> contents for the special blocks used.

It is called with two arguments:
- SPECS  the (NAME . PLIST) entries of `org-w3ctr-special-block-alist'
         whose NAME is used by a special block in the document, in
         registry order and without duplicates.  It is never called
         with an empty SPECS.
- INFO   the info plist.

It should return a string, or nil for nothing.  The default is
`org-w3ctr-special-block-head-default-function', which reads the
`:css', `:style', `:src', and `:script' keys."
  :group 'org-export-w3ctr
  :type 'function)

;;;; Lisp Evaluation
(defcustom t-allow-eval nil
  "Non-nil means allow evaluating Lisp in the document during export.

This gates `EMACS-LISP'/`ELISP' export blocks, `#+E:' keywords, and
`@@e:' snippets (`LISP-DATA', `#+D:', and `@@d:' never evaluate and
are unaffected).  Because this runs arbitrary code, keep it nil for
untrusted documents and bind it around trusted exports instead.  It
is deliberately not a file option."
  :group 'org-export-w3ctr
  :type 'boolean
  :risky t)

;;;; LaTeX
(defcustom t-with-latex 'mathjax
  "Control how LaTeX math expressions are processed in HTML export.

The value specifies the rendering method:
- nil                : Drop the math (Org's `tex:nil')
- `verbatim'         : Show TeX source as text, including its delimiters
- `mathjax', t       : Render math using MathJax (client-side); a bare
                       t is the legacy alias
- `mathml-by-mathjax': Convert to MathML via jstools (MathJax)
- `svg-by-mathjax'   : Convert to inline SVG via jstools (MathJax)
- `custom'           : Use `org-w3ctr-math-custom-format-function'

In MathJax modes, repeated #+HTML_LATEX: keywords supply this document's
TeX preamble in source order.  Server modes render body math and
referenced footnotes together, including forward references.  Each
formula in the document title, subtitle and default navbar is independent.
It can use the preamble but cannot reference body equations or create
an equation target."
  :group 'org-export-w3ctr
  :type '(choice
          (const :tag "Drop the math" nil)
          (const :tag "Show TeX source as text" verbatim)
          (const :tag "Use MathJax to display math" mathjax)
          (const :tag "Use MathJax (legacy alias)" t)
          (const :tag "Use MathJax to render MathML" mathml-by-mathjax)
          (const :tag "Use MathJax to render SVG" svg-by-mathjax)
          (const :tag "Use custom method" custom))
  :safe (lambda (v)
          (memq v '(nil verbatim mathjax t mathml-by-mathjax
                        svg-by-mathjax custom))))

(defcustom t-math-custom-format-function
  #'t-math-custom-default-format-function
  "Function formatting a LaTeX fragment or environment for `custom' mode.

The function receives FRAG and the export plist INFO.  FRAG is
unescaped LaTeX, including the original delimiters, as in \"$x$\".
For environments the exporter removes common indentation.
Return HTML, MathML or SVG to insert verbatim, or nil to emit nothing.
The default displays FRAG as HTML-escaped text.

The exporter emits blank formulas and undelimited fragments such as
bare \\ref{LABEL} and \\eqref{LABEL} as HTML-escaped text without
calling this function.

Calls can occur out of document order, and the same fragment may be
formatted again for a table of contents entry.  Keep the result
independent of call order and call count."
  :group 'org-export-w3ctr
  :type 'function)

;;;; Fontify token IR
(defun t--fontify-symbol-p (name)
  "Return non-nil if NAME is a non-boolean, non-keyword symbol."
  (declare (ftype (function (t) boolean))
           (pure t) (important-return-value t))
  (and (symbolp name) (not (booleanp name)) (not (keywordp name))))

(defun t--fontify-plist-p (object &optional keys)
  "Return non-nil if OBJECT is a property list with distinct keyword keys.

When KEYS, a list of keywords, is non-nil, each key of OBJECT must
also be one of KEYS."
  (declare (ftype (function (t &optional list) boolean))
           (pure t) (important-return-value t))
  (and (plistp object)
       (let ((p object) seen (ok t))
         (while (and ok p)
           (let ((key (car p)))
             (if (and (keywordp key) (not (memq key seen))
                      (or (null keys) (memq key keys)))
                 (push key seen)
               (setq ok nil)))
           (setq p (cddr p)))
         ok)))

(defun t--fontify-slug-p (slug)
  "Return t if SLUG is a lowercase ASCII token class suffix."
  (declare (ftype (function (t) boolean)) (pure t) (important-return-value t))
  (let ((case-fold-search nil))
    (and (stringp slug) (string-match-p "\\`[a-z][a-z0-9-]*\\'" slug) t)))

(defun t--fontify-language-p (name)
  "Return t if NAME is a non-blank language string."
  (declare (ftype (function (t) boolean)) (pure t) (important-return-value t))
  (and (stringp name) (not (string-blank-p name))))

(defun t--fontify-lang-plist-p (props)
  "Return t if PROPS contains valid per-language engine settings.
Allow additional keywords for custom engines."
  (declare (ftype (function (t) boolean)) (pure t) (important-return-value t))
  (and (t--fontify-plist-p props)
       (let ((mode (plist-get props :font-lock))
             (name (plist-get props :shiki)))
         (and (or (null mode) (t--fontify-symbol-p mode))
              (or (null name) (t--fontify-language-p name))))))

(defun t--fontify-field (type tag predicate message &rest args)
  "Return a Customize field of TYPE with label TAG for a fontify option.
Use PREDICATE for both initial values and edits.  Report MESSAGE for
invalid edits after checking any child fields.  ARGS supplies the
remaining widget properties and child types."
  (declare (ftype (function (symbol string function string &rest t) list))
           (important-return-value t))
  (apply #'list type :tag tag :error message
         :match (lambda (_widget value) (funcall predicate value))
         :validate (lambda (widget)
                     ;; A plist can contain an unfinished Lisp expression.
                     (or (seq-some (lambda (child) (widget-apply child :validate))
                                   (widget-get widget :children))
                         (unless (funcall predicate (widget-value widget))
                           widget)))
         args))

(defconst t--fontify-slug-widget
  (t--fontify-field 'string "Slug" #'t--fontify-slug-p
                    "Expected a slug matching [a-z][a-z0-9-]*")
  "Customize field for token slugs in face tables and the palette.")

(defconst t--fontify-faces-widget
  (list 'alist
        :key-type (t--fontify-field 'symbol "Face" #'t--fontify-symbol-p
                                    "Use a face symbol other than nil, t or a keyword")
        :value-type t--fontify-slug-widget)
  "Customize type shared by the base and extra face tables.")

(defcustom t-fontify-faces
  '(;; faces.el, excluding bold, italic, bold-italic, underline, ...
    (shadow . "h")
    (success . "sc")
    (warning . "w")
    (error . "e")
    ;; font-lock.el
    (font-lock-comment-face . "c")
    (font-lock-comment-delimiter-face . "cd")
    (font-lock-string-face . "s")
    (font-lock-doc-face . "d")
    (font-lock-doc-markup-face . "m")
    (font-lock-keyword-face . "k")
    (font-lock-builtin-face . "b")
    (font-lock-function-name-face . "f")
    (font-lock-variable-name-face . "v")
    (font-lock-type-face . "t")
    (font-lock-constant-face . "o")
    (font-lock-warning-face . "wr")
    (font-lock-negation-char-face . "nc")
    (font-lock-preprocessor-face . "pp")
    (font-lock-regexp-grouping-construct . "rc")
    (font-lock-regexp-grouping-backslash . "rb")
    ;; font-lock.el, the faces added with tree-sitter that inherit
    ;; from none of the above.
    (font-lock-number-face . "n")
    (font-lock-operator-face . "op")
    ;; css-mode: reuse the function-name / keyword colours.
    (css-property . "f")
    (css-selector . "k"))
  "Alist of (FACE . SLUG) pairs used to highlight code.

A run of code in FACE becomes <span class=\"tok-SLUG\">; the colours
of the slugs live in the stylesheet (see `org-w3ctr-fontify-palette').
FACE is a symbol other than nil, t or a keyword.  It need not be
defined yet.  A SLUG starts with a lowercase ASCII letter followed
by lowercase ASCII letters, digits or hyphens.  Several faces can
share a slug.  For faces without an entry, see
`org-w3ctr-fontify-face-fallback'.  The table omits `default' so
plain text gets no span.  Add your own pairs to
`org-w3ctr-fontify-extra-faces'."
  :group 'org-export-w3ctr
  :type t--fontify-faces-widget)

(defcustom t-fontify-extra-faces nil
  "Alist of (FACE . SLUG) pairs consulted before `org-w3ctr-fontify-faces'.

Use it to map a mode's own faces to existing slugs, or to new ones
that your own stylesheet colours."
  :group 'org-export-w3ctr
  :type t--fontify-faces-widget)

(defcustom t-fontify-lang-alist
  '(("json" :font-lock js-json-mode))
  "Alist of (LANG . PLIST) choosing how each engine handles LANG.

LANG is a non-blank source language string.  The first matching entry
wins.  PLIST accepts distinct keywords, including custom engine keys.
Use a major mode symbol for `:font-lock' to override
`org-src-get-lang-mode', or a non-blank string for `:shiki' to
override the default Shiki language name LANG.
A nil value makes that engine decline LANG.  The default maps
\"json\", for which Org guesses the absent `json-mode', to the
built-in `js-json-mode'."
  :group 'org-export-w3ctr
  :type (list 'alist
              :key-type (t--fontify-field 'string "Language" #'t--fontify-language-p
                                          "Language name cannot be blank")
              :value-type
              (t--fontify-field 'plist "Engines" #'t--fontify-lang-plist-p
                                (concat "Use distinct keywords, a mode symbol for :font-lock"
                                        " and a non-blank string for :shiki, or nil"))))

;;;; Fontify stylesheet
(defun t--fontify-palette-plist-p (props)
  "Return t for valid light and dark colours and optional styles in PROPS."
  (declare (ftype (function (t) boolean)) (pure t) (important-return-value t))
  (and (t--fontify-plist-p props '(:light :dark :style))
       (let ((case-fold-search nil)
             (styles (plist-get props :style)))
         (and (seq-every-p
               (lambda (key)
                 (let ((color (plist-get props key)))
                   (and (stringp color)
                        (string-match-p "\\`#[0-9a-f]\\{6\\}\\'" color))))
               '(:light :dark))
              (proper-list-p styles)
              (null (seq-difference styles '(bold italic)))))))

(defun t--check-fontify-palette (palette)
  "Check PALETTE and signal `org-w3ctr-error' for the first invalid entry.
Require a non-empty list of distinct slugs with valid colours and
styles.  Return nil on success."
  (declare (ftype (function (t) null)))
  (unless (and (proper-list-p palette) palette)
    (t-error "Fontify palette must be a non-empty list: %S" palette))
  (let (seen)
    (dolist (entry palette)
      (unless (and (t--fontify-slug-p (car-safe entry))
                   (t--fontify-palette-plist-p (cdr entry)))
        (t-error "Malformed fontify palette entry: %S" entry))
      (when (member (car entry) seen)
        (t-error "Duplicate fontify palette slug: %S" (car entry)))
      (push (car entry) seen))))

(defcustom t-fontify-palette
  '(("h" :light "#57606a" :dark "#8b949e")
    ("sc" :light "#116329" :dark "#56d364")
    ("w" :light "#7d4e00" :dark "#e3b341" :style (bold))
    ("e" :light "#cf222e" :dark "#ff7b72")
    ("c" :light "#57606a" :dark "#8b949e" :style (italic))
    ("cd" :light "#57606a" :dark "#8b949e" :style (italic))
    ("s" :light "#0a3069" :dark "#a5d6ff")
    ("d" :light "#1a7f37" :dark "#7ee787")
    ("m" :light "#0550ae" :dark "#79c0ff")
    ("k" :light "#cf222e" :dark "#ff7b72")
    ("b" :light "#953800" :dark "#ffa657")
    ("f" :light "#6f42c1" :dark "#d2a8ff")
    ("v" :light "#0550ae" :dark "#79c0ff")
    ("t" :light "#0b6e75" :dark "#56d4dd")
    ("o" :light "#0550ae" :dark "#79c0ff")
    ("wr" :light "#cf222e" :dark "#ff7b72" :style (bold))
    ("nc" :light "#cf222e" :dark "#ff7b72")
    ("pp" :light "#8a4600" :dark "#f0883e")
    ("rc" :light "#116329" :dark "#56d364")
    ("rb" :light "#7d4e00" :dark "#e3b341")
    ("n" :light "#11663f" :dark "#78dda7")
    ("op" :light "#a0361c" :dark "#ff9b80"))
  "Colours and styles to generate for code highlighting.

Supply at least one (SLUG :light COLOR :dark COLOR [:style STYLES])
entry.  Each SLUG follows the rules of `org-w3ctr-fontify-faces' and
occurs only once.  Each COLOR is a lowercase \"#rrggbb\" string.
STYLES is a list of `bold' and `italic' symbols.

`org-w3ctr-fontify-faces' and `org-w3ctr-fontify-extra-faces' define
the slugs that highlighting engines can emit.  This palette controls
the CSS generated by `org-w3ctr-fontify-update-stylesheet': one
--tok-SLUG property with a value per theme and one .tok-SLUG rule.
The shipped colours reach a WCAG contrast of at least 4.5:1 on
every code background of assets/style.css, in both themes."
  :group 'org-export-w3ctr
  :type (t--fontify-field
         'alist "Palette"
         (lambda (value)
           (condition-case nil (progn (t--check-fontify-palette value) t)
             (org-w3ctr-error nil)))
         "Use at least one palette entry and distinct slugs"
         :key-type t--fontify-slug-widget
         :value-type (t--fontify-field
                      'plist "Colours and styles" #'t--fontify-palette-plist-p
                      (concat "Use lowercase #rrggbb for :light and :dark"
                              " and an optional :style list of bold or italic"))))

;;;; Fontify font-lock engine
(defcustom t-fontify-face-fallback 'inherit
  "What to do with a face that has no slug of its own.

All three settings follow `face-alias' after a direct lookup fails.

- `none' stops there.
- `inherit' also follows `:inherit' and uses the first ancestor
  with a slug.
- `inline' tries `inherit' first.  If no slug matches, it uses an
  inline style when the face attributes yield CSS.  The style depends
  on the exporting Emacs's theme and display and ignores the page's
  light/dark switch.

Text with neither a slug nor an inline style gets no span.
See `org-w3ctr-show-fontify-report' for faces without a slug."
  :group 'org-export-w3ctr
  :type '(choice (const inherit) (const inline) (const none))
  :safe (lambda (v) (memq v '(inherit inline none))))

(defcustom t-fontify-run-mode-hooks nil
  "Non-nil means run the major mode's hooks when fontifying code.

By default the mode's hooks are delayed (see the function
`delay-mode-hooks'), so personal hooks (LSP clients, linters, minor
modes that add faces) can neither slow the export nor make its
output depend on the machine."
  :group 'org-export-w3ctr
  :type 'boolean
  :safe #'booleanp)

(defcustom t-fontify-reuse-buffer nil
  "Non-nil means reuse font-lock buffers across source blocks.

By default each source block gets a fresh temporary buffer, so
buffer-local state and overlays cannot leak across blocks.  When
non-nil, `org-w3ctr--font-lock-tokens' keeps one buffer per major mode
and `org-w3ctr-fontify-run-mode-hooks' setting in
`org-w3ctr--font-lock-buffers' across blocks and exports, skipping
repeated mode initialization.

Run `org-w3ctr-clear-fontify-buffers' after changing a major mode's
highlighting setup."
  :group 'org-export-w3ctr
  :type 'boolean
  :safe #'booleanp)

;;;; Fontify Shiki engine
(defun t--shiki-timeout-p (value)
  "Return t if VALUE is a finite positive number of seconds."
  (declare (ftype (function (t) boolean)) (pure t) (important-return-value t))
  (and (numberp value) (< 0 value 1.0e+INF)))

(defcustom t-fontify-shiki-timeout 10
  "Seconds the `shiki' engine waits for the helper's answer.

Use a finite positive number, or nil for the RPC client's default
per-request timeout.
A request that takes longer counts as a failure of the engine (see
`org-w3ctr-fontify-on-error'), which is then not used again in that
export.  The first request of a session also starts the helper
process and loads Shiki."
  :group 'org-export-w3ctr
  :type '(choice (const :tag "RPC client default" nil)
                 (restricted-sexp :tag "Seconds" :value 10
                                  :type-error "Expected a finite positive number"
                                  :match-alternatives (t--shiki-timeout-p)))
  :safe (lambda (v) (or (null v) (t--shiki-timeout-p v))))

;;;; Fontify dispatcher
(defun t--fontify-chain-p (names)
  "Return t if NAMES is a list of distinct engine names.
Registration is checked when exporting a code block."
  (declare (ftype (function (t) boolean)) (pure t) (important-return-value t))
  (and (proper-list-p names)
       (seq-every-p #'t--fontify-symbol-p names)
       (length= (seq-uniq names #'eq) (length names))))

(defcustom t-fontify-method 'font-lock
  "Method used to fontify source code.

Use a name from `org-w3ctr-fontify-engines', a list of distinct names
tried in order until one takes the block, or nil for no highlighting.
The exporter appends `plain' if the chain omits it.  The engines are:
- `font-lock': colour the code with Emacs font-lock, through the
  language's major mode (see `org-w3ctr--font-lock-tokens').
- `shiki': colour it with Shiki in the jstools Node helper (see
  `org-w3ctr--shiki-tokens').
- `client': leave highlighting to the browser (see
  `org-w3ctr-fontify-client-config').  A numbered block signals
  `org-w3ctr-error' if dispatch reaches this engine.
- `plain': no colour.

An unknown name signals `org-w3ctr-error' during export.  Set it
per file with `#+OPTIONS: fontify:nil' (or `fontify:(shiki
font-lock)'), and per block with the opening-line `:fontify'
parameter, for example `#+begin_src python :fontify nil'."
  :group 'org-export-w3ctr
  :type `(choice (const :tag "Emacs font-lock" font-lock)
                 (const :tag "Shiki" shiki)
                 (const :tag "Browser highlighting" client)
                 (const :tag "No highlighting" nil)
                 (restricted-sexp :tag "Other engine" :value plain
                                  :match-alternatives (t--fontify-symbol-p))
                 ,(t--fontify-field
                   'repeat "Engines, in order" #'t--fontify-chain-p
                   "Each engine may occur only once"
                   '(restricted-sexp :tag "Engine" :value plain
                                     :match-alternatives (t--fontify-symbol-p))))
  :safe (lambda (v) (or (t--fontify-symbol-p v) (t--fontify-chain-p v))))

(defun t--fontify-engine-plist-p (props &optional live)
  "Return t if PROPS describes a fontify engine.
Allow function names before their definitions are loaded.  When LIVE
is non-nil, require both callbacks to be callable now."
  (declare (ftype (function (t &optional boolean) boolean))
           (side-effect-free t) (important-return-value t))
  (and (t--fontify-plist-p props '(:fontify :available :hint))
       (string-or-null-p (plist-get props :hint))
       (seq-every-p
        (lambda (key)
          (let ((fn (plist-get props key)))
            (or (functionp fn) (and (not live) (t--fontify-symbol-p fn)))))
        '(:fontify :available))))

(defcustom t-fontify-engines
  '((font-lock :fontify t--font-lock-tokens :available always)
    (shiki :fontify t--shiki-tokens :available t--shiki-available-p
           :hint "it needs node on `exec-path' and \"npm ci\" in jstools/")
    (client :fontify t--client-tokens :available always)
    (plain :fontify t--plain-tokens :available always))
  "Alist of (NAME . PLIST): the highlighting engines.

NAME is a non-boolean, non-keyword symbol used in
`org-w3ctr-fontify-method'.  PLIST holds:
- `:fontify', a function called with CODE, LANG and INFO that
  returns a list of (CLASS . TEXT) tokens covering CODE (see
  `org-w3ctr--fontify-check-tokens'), or `:decline' when it does
  not handle LANG; it may signal an error when it fails.
- `:available', a function called with INFO that returns nil when
  the engine cannot run at all (a missing program, say); such an
  engine is skipped without being called, and reported as
  `org-w3ctr-fontify-on-error' says.
- `:hint', optionally, a string saying what the engine needs, added
  to the message about an unavailable engine; a blank string is
  ignored.
Each key may occur only once.  Customize accepts callback names before
their definitions are loaded.  Selecting an engine with an unknown
key or a missing function signals `org-w3ctr-error'.
The `plain' engine is the last resort and must stay registered."
  :group 'org-export-w3ctr
  :type (list 'alist
              :key-type '(restricted-sexp :tag "Engine" :value plain
                                          :match-alternatives (t--fontify-symbol-p))
              :value-type (t--fontify-field
                           'plist "Engine settings" #'t--fontify-engine-plist-p
                           (concat "Use :fontify and :available callbacks"
                                   " and an optional :hint string"))))

(defcustom t-fontify-on-error 'warn
  "What to do when a highlighting engine is unavailable or fails.

An unavailable engine, an engine that signals an error, or one that
returns invalid tokens is disabled for the rest of the export.
- `error': signal `org-w3ctr-error' naming the engine.
- `warn': warn once per engine and continue with the next engine.
- `silent': continue with the next engine without warning.

An engine that declines a language remains available for later blocks."
  :group 'org-export-w3ctr
  :type '(choice (const error) (const warn) (const silent))
  :safe (lambda (v) (memq v '(error warn silent))))

(defcustom t-fontify-unknown-language 'warn
  "What to do when the available highlighters all decline a language.

This policy applies when at least one engine tried before `plain'
declined and every other engine tried either declined or was
unavailable.  For example, if Shiki is unavailable and font-lock
declines, `org-w3ctr-fontify-on-error' handles Shiki first.  If export
continues, this option decides how to handle the language:
- `error': signal `org-w3ctr-error' naming the language and block.
- `warn': warn once per language and export, then emit plain text.
- `plain': emit plain text.  The report still lists the language.
A block without a language never counts."
  :group 'org-export-w3ctr
  :type '(choice (const error) (const warn) (const plain))
  :safe (lambda (v) (memq v '(error warn plain))))

(defcustom t-fontify-client-config ""
  "HTML to insert in <head> for client-side code highlighting.

`org-w3ctr-fontify-client-head-default-function' inserts a non-blank
string verbatim.  An empty or blank string uses the bundled
`assets/highlight-client.html' fragment.  Set this option to nil
to omit the setup.  Run `org-w3ctr-clear-js' after editing the file."
  :group 'org-export-w3ctr
  :type '(choice (text :tag "HTML override (blank uses bundled setup)")
                 (const :tag "Omit client setup" nil)))

(defcustom t-fontify-client-head-function
  #'t-fontify-client-head-default-function
  "Function returning the client-side highlighting setup for <head>.

Called with one argument, the INFO plist, only when at least one
block used the `client' engine (`:html-client-fontify-langs' is
non-nil).  Should return a string, or nil for nothing.  The default
is `org-w3ctr-fontify-client-head-default-function'."
  :group 'org-export-w3ctr
  :type 'function)

;;;; Markup texts
(defconst t--text-markup-types
  '(bold code italic strike-through underline verbatim)
  "Org markup types with configurable HTML wrappers.")

(defcustom t-text-markup-alist
  '((bold . ("<b>" . "</b>"))
    (code . ("<code>" . "</code>"))
    (italic . ("<i>" . "</i>"))
    (strike-through . ("<s>" . "</s>"))
    (underline . ("<u>" . "</u>"))
    (verbatim . ("<code>" . "</code>")))
  "Association list mapping Org markup types to HTML wrappers.

Each entry is (TYPE . WRAPPER).  TYPE is one of `bold', `code',
`italic', `strike-through', `underline' or `verbatim'.  Each type
may occur at most once.

WRAPPER is a (PREFIX . SUFFIX) pair of raw HTML strings.  Insert
them verbatim around the exported text.  A nil wrapper or a missing
entry leaves the text unwrapped."
  :group 'org-export-w3ctr
  :type (cons 'set
              (mapcar (lambda (key)
                        `(cons :format "%v" (const ,key)
                               (choice (const :tag "No wrapper" nil)
                                       (cons (string :tag "Prefix")
                                             (string :tag "Suffix")))))
                      t--text-markup-types)))

;;;; Timestamp
(defconst t-timezone-regex
  (rx-let ((hour (last)
                 (or (seq (? "0") digit) (seq "1" last)))
           (hhmm (last limit)
                 (or (seq (or (seq "0" digit) (seq "1" last))
                          (in "0-5") digit)
                     limit)))
    (rx string-start
        (or "local"
            (seq (or "UTC" "GMT")
                 (? (group (or (seq "+" (hour (in "0-4")))
                               (seq "-" (hour (in "0-2")))))))
            (group (or (seq "+" (hhmm (in "0-3") "1400"))
                       (seq "-" (hhmm (in "0-1") "1200")))))
        string-end))
  "Regular expression for matching supported time zone designators.")

(defun t--timezone-string-p (value)
  "Return non-nil if VALUE is a valid time zone designator string.

Leading and trailing white space is ignored and matching is
case-insensitive against `org-w3ctr-timezone-regex'."
  (declare (ftype (function (t) boolean))
           (side-effect-free t) (important-return-value t))
  (and (stringp value)
       (let ((case-fold-search t))
         (string-match-p t-timezone-regex (string-trim value)))
       t))

(defconst t--timezone-widget
  '(string :value "local"
           :match (lambda (_widget value) (t--timezone-string-p value))
           :validate (lambda (widget)
                       (unless (t--timezone-string-p (widget-value widget))
                         widget))
           :error "Invalid time zone.  Use local, UTC, UTC+8 or +0545, for example.")
  "Customize field for source and export time zone strings.")

(defcustom t-timezone "local"
  "Specify the source time zone for Org timestamps.

The default, \"local\", treats each clock time as floating: it has no
UTC offset and is independent of the machine running the export.

For a fixed offset, use one of these forms:
- \"UTC\" or \"GMT\" for zero offset.
- \"UTC\" or \"GMT\" followed by a signed whole hour, such as \"UTC+8\".
- A signed four-digit offset, such as \"+0545\" or \"-0330\".

Fixed offsets range from -12:00 to +14:00 inclusive.  Matching
ignores case and surrounding whitespace.

Set this per document with, for example, #+HTML_TIMEZONE: +0545."
  :group 'org-export-w3ctr
  :set (lambda (symbol value)
         (unless (t--timezone-string-p value)
           (error "Invalid time zone designator: %s" value))
         (set-default symbol value))
  :type t--timezone-widget
  :safe #'t--timezone-string-p)

(defcustom t-export-timezone nil
  "Specify the target time zone for HTML datetime attributes.

The default timestamp formatter handles this option as follows:
- nil (the default): keep the source clock time and its offset, if any.
- \"local\": keep the source clock time and omit the offset.
- A fixed offset accepted by `org-w3ctr-timezone': convert to that
  offset.  A clock time with a floating source signals `org-w3ctr-error'.

Date-only attributes keep the source calendar date.  The visible
timestamp text uses the source clock time.

Set this per document with, for example, #+HTML_EXPORT_TIMEZONE: UTC."
  :group 'org-export-w3ctr
  :set (lambda (symbol value)
         (when (and value (not (t--timezone-string-p value)))
           (error "Invalid time zone designator: %s" value))
         (set-default symbol value))
  :type (list 'choice '(const :tag "Keep source time zone" nil) t--timezone-widget)
  :safe (lambda (v) (or (null v) (t--timezone-string-p v))))

(defun t--timestamp-formats-p (value)
  "Return t if VALUE is a valid timestamp format option."
  (declare (ftype (function (t) boolean)) (pure t) (important-return-value t))
  (or (null value) (eq value 'raw)
      (and (consp value) (stringp (car value)) (stringp (cdr value)))))

(defcustom t-timestamp-formats 'raw
  "Control the visible text produced by the default timestamp formatter.

- `raw' (the default): preserve the source text of each endpoint or
  diary timestamp, applying only HTML text escaping.
- nil: use Org timestamp syntax.  When `org-display-custom-times' is
  non-nil, use `org-timestamp-custom-formats' for non-diary timestamps.
- (DATE . DATE-TIME): use these `format-time-string' formats for
  date-only and timed endpoints, respectively.  Each endpoint of a
  range uses its own format.  Include any desired brackets in the
  format strings.

Diary timestamps use Org syntax in both non-raw modes.  When a range
produces two <time> elements, `:with-special-strings' controls the
separator between them.

Regenerating date text requires a date that Emacs can encode on the
exporting system.  Raw date-only timestamps use calendar fields
directly, including for the datetime attribute.

Formatted text uses the source time zone.  For a fixed offset, %z
gives the numeric offset and %Z gives UTC, UTC+HH:MM or UTC-HH:MM.
For a floating time, %z, %Z and %s signal `org-w3ctr-error'.
The datetime attribute follows `org-w3ctr-export-timezone'."
  :group 'org-export-w3ctr
  :type '(choice (const :tag "Raw Org text" raw)
                 (const :tag "Org default" nil)
                 (cons (string :tag "Date format")
                       (string :tag "Date-time format")))
  :safe #'t--timestamp-formats-p)

(defcustom t-timestamp-format-function #'t-timestamp-default-format-function
  "Specify the function that renders an Org timestamp as HTML.

The function receives two arguments, the parsed TIMESTAMP object and
the export INFO plist.  Its return value is used directly as HTML.
Return a string, including an empty string to omit the timestamp.
A non-string result signals `org-w3ctr-error'.

The default, `org-w3ctr-timestamp-default-format-function', uses
`org-w3ctr-timestamp-formats' for the visible text.  It emits one or
two <time> elements for ordinary timestamps and renders diary
timestamps as text.  A custom function can call the default formatter
for any timestamps it wants to handle in the usual way."
  :group 'org-export-w3ctr
  :type 'function)

;;;; Link and Images
(defcustom t-link-org-files-as-html t
  "Non-nil means rewrite the final Org extension in file links.
Replace a final \".org\" extension, ignoring case, with the extension
specified by `org-w3ctr-extension'.  When nil, keep the original
extension."
  :group 'org-export-w3ctr
  :type 'boolean
  :safe #'booleanp)

(defun t--extension-p (value)
  "Return t if VALUE is a valid HTML file extension.
Allow empty strings and internal dots.  Reject a leading dot, slash,
backslash or NUL."
  (declare (ftype (function (t) boolean))
           (pure t) (important-return-value t))
  (and (stringp value)
       (not (string-prefix-p "." value))
       (not (string-match-p (rx (any ?/ ?\\ ?\0)) value))))

(defcustom t-inline-images t
  "Whether to render matching image links as <img> elements.

Set `html-inline-images' to t or nil on the #+OPTIONS line.
When nil, export image links as ordinary links.  An image description
such as file:a.png in `[[URL][file:a.png]]' then remains text.
The default header logo formatter ignores this switch."
  :group 'org-export-w3ctr
  :type 'boolean
  :safe #'booleanp)

(defconst t-inline-image-extensions
  '(".jpeg" ".jpg" ".jfif" ".png" ".apng" ".gif" ".svg"
    ".webp" ".avif" ".jxl" ".bmp" ".ico")
  "Image file extensions that can be inlined into HTML.

These are the formats modern browsers render natively in an
<img> element.")

(defconst t--inline-image-url-tail
  (concat "[^?#]*" (regexp-opt t-inline-image-extensions)
          "\\(?:[?#].*\\)?\\'")
  "Regexp matching an image path and optional URL query and fragment.
Anchor it at the start of the path so a suffix in the query or
fragment cannot match on its own.")

(defconst t-inline-image-path-regexp
  (concat "\\`" t--inline-image-url-tail)
  "Regexp matching an image URL path, optionally with a query or fragment.
For example, \"a.png?v=1\" matches and \"article?name=a.png\" does not.")

(defcustom t-inline-image-rules
  ;; Org includes the //authority in the path of HTTP and HTTPS links.
  (let ((http (concat "\\`//[^/?#]+/" t--inline-image-url-tail)))
    `(("file" . ,(concat (regexp-opt t-inline-image-extensions) "\\'"))
      ("http" . ,http)
      ("https" . ,http)))
  "Alist of (TYPE . REGEXP) rules for recognizing inline images.
TYPE is a link type string.  Match REGEXP against the parsed link path,
ignoring case.  A nil alist uses `org-export-default-inline-image-rule'.
Set `org-w3ctr-inline-images' to nil to disable inline images.
The options filter checks all rules even when images are disabled.

By default, HTTP and HTTPS links need an image extension at the end
of the URL path, before any query or fragment.  For file links, the
extension must end the file name.  Both ? and # are literal file
name characters, and Org separates any ::search option beforehand.

To use data URIs, evaluate (org-link-set-parameters \"data\") once
and add (\"data\" . \".\") to this alist.  Supply your own image data,
as in [[data:image/png;base64,...]].  The exporter applies
`url-encode-url' to the URI and uses an empty alt by default."
  :group 'org-export-w3ctr
  :type '(alist :key-type string :value-type regexp))

(defcustom t-extension "html"
  "File extension for exported HTML, without the leading dot.
An extension may contain dots, as in \"mobile.html\", but no slash,
backslash or NUL.
Use the empty string for extensionless output.  A nil
`:html-extension' override keeps this setting.  The same extension
applies to Org file links when `org-w3ctr-link-org-files-as-html'
is non-nil."
  :group 'org-export-w3ctr
  :type '(restricted-sexp
          :tag "Extension"
          :match-alternatives (t--extension-p))
  :safe #'t--extension-p)

(defcustom t-external-link-function #'t-external-link-default-function
  "Function to resolve cross-file links with a target fragment.

The function receives five arguments.
- TYPE     `file' for a `file:' link with a search option, or `id' for
           a cross-file `id:' link.
- RAW-PATH the file path supplied by Org, before URL conversion.
- PATH     the file URL after any conversion relative to
           `:base-directory', extension rewriting and percent-encoding.
- OPTION   the search option string (for `file', such as \"#custom-id\"
           or \"*Heading\") or the Org ID string (for `id').
- INFO     the export info plist.

For example, with default settings, [[file:./some page.org::#jump]]
gives RAW-PATH \"./some page.org\", PATH \"./some%20page.html\" and
OPTION \"#jump\".

Return the resolved URL without HTML escaping, or signal
`org-w3ctr-error'.  The default is
`org-w3ctr-external-link-default-function', which accepts `#custom-id'
fragments on `file:' links and signals `org-w3ctr-error' otherwise."
  :group 'org-export-w3ctr
  :type 'function)

;;;; Todo
(defcustom t-todo-kwd-class-prefix ""
  "Prefix for CSS classes applied to TODO keywords.

The default formatter emits two classes: the status (\"todo\" or
\"done\") and the normalized keyword with this prefix.  For example,
the prefix \"kw-\" gives WAIT-1 the keyword class \"kw-WAIT_1\"."
  :group 'org-export-w3ctr
  :type 'string
  :safe #'stringp)

(defcustom t-todo-format-function #'t-todo-default-format-function
  "Custom function for formatting TODO keywords.

The function receives the transcoded TODO keyword and the export INFO
plist.  Return an HTML string, or nil to omit the keyword.  The
default is `org-w3ctr-todo-default-format-function', which wraps
the keyword in a <span> with status-based CSS classes."
  :group 'org-export-w3ctr
  :type 'function)

;;;; Priority
(defcustom t-priority-format-function #'t-priority-default-format-function
  "Custom function for formatting priority markers.

The function receives the parsed priority integer and the export INFO
plist.  For example, [#A] supplies 65 and [#1] supplies 1.  Return an
HTML string, or nil to omit the marker.  The default is
`org-w3ctr-priority-default-format-function'."
  :group 'org-export-w3ctr
  :type 'function)

;;;; Tags
(defcustom t-tags-format-function #'t-tags-default-format-function
  "Custom function for formatting tags.

The function receives the list of raw tag strings and the export INFO
plist.  Return an HTML string, or nil to omit the tags.
The default is `org-w3ctr-tags-default-format-function',
which wraps each tag in a <span> with a class based on
`:html-tag-class-prefix' and the tag name."
  :group 'org-export-w3ctr
  :type 'function)

(defcustom t-tag-class-prefix ""
  "Prefix for CSS classes applied to individual tags.

The default formatter prepends this string to each normalized tag
name.  For example, the prefix \"tag-\" gives a@b the class \"tag-a_b\"."
  :group 'org-export-w3ctr
  :type 'string
  :safe #'stringp)

;;;; Headline
(defcustom t-headline-format-function
  #'t-headline-default-format-function
  "Function to format headline text.

The function receives six arguments.
- TODO      the TODO keyword as HTML, or nil.
- TODO-TYPE the symbol `todo', `done' or nil.
- PRIORITY  the priority of the headline (integer or nil).
- TEXT      the main headline text as HTML, including inline markup.
- TAGS      a list of raw tag strings.  Escape them for HTML output.
- INFO      the export options (plist).

The function should return the formatted HTML string for the headline.
The default is `org-w3ctr-headline-default-format-function'."
  :group 'org-export-w3ctr
  :type 'function)

;; See `org-html-toplevel-hlevel' for more information.
(defcustom t-toplevel-hlevel 2
  "The <H> level for level 1 headings in HTML export.

Must be an integer between 2 and 6, inclusive; other values signal
`org-w3ctr-error' during export."
  :group 'org-export-w3ctr
  :type '(choice (const 2) (const 3) (const 4) (const 5) (const 6))
  :safe (lambda (v) (and (integerp v) (<= 2 v 6))))

(defcustom t-honor-ox-headline-levels nil
  "Non-nil means honor `org-export-headline-levels' when exporting.

When non-nil, a headline whose relative level exceeds
`org-export-headline-levels' is exported as a low-level list item,
as ox-html does.  When nil, only headlines deeper than <h6> are
exported as list items."
  :group 'org-export-w3ctr
  :type 'boolean
  :safe #'booleanp)

;; A global container must allow nested headings of the same kind.
;; Forms cannot nest, nor can headers and footers.  Details requires
;; a summary first, and a dialog hides its contents until opened.
(defun t--headline-container-tag-p (tag)
  "Return t if TAG can wrap a normal heading and its contents.
Match flow containers case-insensitively.  Custom elements follow the
same naming rules as special blocks."
  (declare (ftype (function (t) boolean))
           (side-effect-free t) (important-return-value t))
  (and (stringp tag)
       (or (member (downcase tag)
                   '("section" "article" "aside" "nav" "div"
                     "blockquote" "figure" "fieldset" "search"))
           (t--custom-element-name-p tag))
       t))

(defcustom t-container-element "section"
  "HTML element enclosing each normal heading and its contents.

Use \"section\" (the default), \"article\", \"aside\", \"nav\", \"div\",
\"blockquote\", \"figure\", \"fieldset\" or \"search\" in any letter case.
A custom element such as \"x-card\" must follow the ASCII naming rules of
`org-w3ctr--custom-element-name-p'.  Nil selects \"div\".  \"main\" is not
accepted because the inner template already supplies it.  A headline's
HTML_CONTAINER property overrides this option.  An unsupported tag
signals `org-w3ctr-error' on export."
  :group 'org-export-w3ctr
  :type '(choice (const :tag "Use div" nil)
                 (restricted-sexp
                  :tag "Container tag" :value "section"
                  :match-alternatives (t--headline-container-tag-p)))
  :safe (lambda (v) (or (null v) (t--headline-container-tag-p v))))

(defcustom t-self-link-headlines t
  "Whether to include a self-link anchor in each normal heading.

Set `html-self-link-headlines' to t or nil on the #+OPTIONS line.
Turning off self-links preserves section IDs and links from the TOC."
  :group 'org-export-w3ctr
  :type 'boolean
  :safe #'booleanp)

(defcustom t-heading-format-function
  #'t-heading-default-format-function
  "Function to format the heading block.

The function receives six arguments.
- HEADLINE the headline element.
- TITLE    the HTML returned by `org-w3ctr-headline-format-function'.
- H        the heading tag name (for example, \"h2\").
- ID       the container's literal ID.  For a self-link, use
           (concat \"#\" (url-hexify-string id)) as the URL.
- CLASS    the validated HTML_HEADLINE_CLASS names joined by single
           spaces, or nil when absent or blank.
- INFO     the export options (plist).

It returns the HTML for the heading element (for example,
`<h2 class=\"heading\">...</h2>').  The default is
`org-w3ctr-heading-default-format-function', which builds the section
number and self-link from `org-w3ctr--headline-secno' and
`org-w3ctr--headline-self-link'."
  :group 'org-export-w3ctr
  :type 'function)

;;;; <meta>
(defun t--viewport-key (key)
  "Return the viewport name for KEY, or nil for an invalid key.
Use a non-keyword, non-boolean symbol's name or trim a string.  Reject
empty names, whitespace, commas and equal signs."
  (declare (ftype (function (t) (or null string)))
           (pure t) (important-return-value t))
  (let ((name (cond ((and key (symbolp key)
                          (not (keywordp key)) (not (booleanp key)))
                     (symbol-name key))
                    ((stringp key) (string-trim key)))))
    (and name (string-match-p "\\`[^ \t\n\f\r,=]+\\'" name) name)))

(defcustom t-viewport '((width "device-width")
                        (initial-scale "1"))
  "Options for the viewport meta tag, in output order.

Each entry is a (KEY VALUE) pair.  KEY is a non-keyword, non-boolean
symbol or a non-blank string.  After trimming, keys must contain no
whitespace, commas or equal signs.  VALUE is a string or nil.

Omit entries with nil or blank values.  If no entries remain, omit
the viewport meta tag.

See https://developer.mozilla.org/en-US/docs/Web/HTML/Reference/Elements/meta/name/viewport"
  :group 'org-export-w3ctr
  ;; The list widget otherwise treats a missing value as an explicit nil.
  :type '(repeat
          (list :match (lambda (widget entry)
                         (and (proper-list-p entry) (length= entry 2)
                              (t--viewport-key (car entry))
                              (widget-group-match widget entry)))
                ;; Customize calls :validate when applying edits.  The
                ;; entry's :match only checks values supplied up front.
                (choice :validate
                        (lambda (widget)
                          (or (widget-choice-validate widget)
                              (let* ((field (car (widget-get widget :children)))
                                     (key (widget-value field)))
                                (unless (t--viewport-key key)
                                  (widget-put field :error
                                              (format "Invalid viewport key: %S" key))
                                  field))))
                        (symbol :value width) string)
                (choice string (const :tag "Omit" nil)))))

(defcustom t-meta-tags #'t-meta-tags-default
  "Metadata for the HTML head.

The default function `org-w3ctr-meta-tags-default' supplies author,
description, keywords and generator tags.  To replace them, supply a
list of entries or a function that takes the export INFO plist and
returns such a list.

Each entry is nil (skip) or (LABEL IDENTITY &optional CONTENT) with
string fields, as in (\"name\" \"author\" \"Alice\").  Omitting CONTENT or
using nil omits the content attribute.  LABEL cannot be \"id\".
If LABEL is \"content\", omit CONTENT or set it to nil."
  :group 'org-export-w3ctr
  :type '(choice
          (repeat
           (choice (list (string :tag "Meta label")
                         (string :tag "Label value")
                         (choice (const :tag "Omit content attribute" nil)
                                 (string :tag "Content value")))
                   (const :tag "Skip tag" nil)))
          function))

;;;; Math
(defcustom t-mathjax-config
  "\
<script>
  window.MathJax = { tex: { tags: 'ams' } };
</script>
<script async
  src=\"https://cdn.jsdelivr.net/npm/mathjax@4/tex-mml-chtml.js\">
</script>"
  "HTML setup for client-side MathJax rendering.

The default math head function inserts this HTML into <head> when
the page contains math and `:with-latex' is `mathjax' or t.
The default setup loads MathJax 4 with AMS equation numbering.

See https://docs.mathjax.org/en/latest/options/index.html"
  :group 'org-export-w3ctr
  :type 'text)

(defcustom t-math-head-function #'t-math-head-default-function
  "Function returning the math setup to insert into <head>.

Called with the INFO plist; return a string (or nil)."
  :group 'org-export-w3ctr
  :type 'function)

;;;; <head>
(defcustom t-head ""
  "Raw HTML to insert in <head> before `org-w3ctr-head-extra'.

Supply a string or a function that takes the export INFO plist and
returns an HTML string or nil to insert nothing.

Use #+HTML_HEAD: in a document or `:html-head' in a publishing project."
  :group 'org-export-w3ctr
  :type '(choice text function))

(defcustom t-head-extra ""
  "Raw HTML to insert in <head> after `org-w3ctr-head'.

Supply a string or a function that takes the export INFO plist and
returns an HTML string or nil to insert nothing.

Use #+HTML_HEAD_EXTRA: in a document or `:html-head-extra' in a
publishing project."
  :group 'org-export-w3ctr
  :type '(choice text function))

(defcustom t-head-include-style t
  "Whether to include CSS styles in the exported HTML.

Set `html-style' to t or nil on the #+OPTIONS line.
When t, the styles defined by `org-w3ctr-style' or loaded from
`org-w3ctr-style-file' are included in the HTML <head>.  When nil,
no default style is emitted."
  :group 'org-export-w3ctr
  :type 'boolean
  :safe #'booleanp)

(defvar t--style-cache nil
  "Cached CSS loaded from `org-w3ctr-style-file', as (FILE . CSS).

`org-w3ctr--load-css' stores the expanded path and wrapped contents so
that repeated exports do not re-read the file; `org-w3ctr-clear-css'
resets it.")

(defcustom t-style nil
  "Raw HTML style markup to embed directly in the exported <head>.

Write complete elements such as <style>...</style> or <link ...>;
the string is inserted verbatim without wrapping.  When non-empty
and not whitespace-only, it takes precedence over
`org-w3ctr-style-file'."
  :group 'org-export-w3ctr
  :type '(choice string (const nil)))

(defun t--absolute-file-name-p (value)
  "Return non-nil if VALUE is an absolute file name string."
  (declare (ftype (function (t) boolean))
           (pure t) (important-return-value t))
  (and (stringp value) (file-name-absolute-p value)))

(defcustom t-style-file (file-name-concat t--dir "assets" "style.css")
  "Absolute path to a readable regular CSS file, or nil.

Use this file when `org-w3ctr-style' is nil or blank.  Set this option
to nil to omit the fallback.  Changing it through Customize clears the
cache.  The default is `assets/style.css' in the package directory.

The exporter embeds the file in a <style> element.  A literal </style>
ends the element even inside a CSS string or comment.  In a CSS string,
write \\3C /style> to produce the same text without closing the element."
  :group 'org-export-w3ctr
  :initialize #'custom-initialize-default
  :set (lambda (symbol value)
         (unless (or (null value) (t--absolute-file-name-p value))
           (error "Invalid style file: %S" value))
         (set-default symbol value)
         ;; Refresh the cached CSS.
         (setq t--style-cache nil))
  :type '(choice
          (const :tag "None" nil)
          (restricted-sexp
           :tag "Absolute CSS file"
           :match-alternatives (t--absolute-file-name-p))))

;;;; Navbar
(defcustom t-link-home ""
  "URL for the `HOME' link in the legacy navigation bar.

The legacy bar appears only when `org-w3ctr-link-navbar' yields
no links; see `org-w3ctr-home/up-format' for its format.  When
this option is empty or blank, the `HOME' anchor falls back to
`org-w3ctr-link-up', and the reverse also holds.  A non-nil,
non-string value signals `org-w3ctr-error' when the legacy bar is
built."
  :group 'org-export-w3ctr
  :type '(choice (const nil) string)
  :safe #'string-or-null-p)

(defcustom t-link-up ""
  "URL for the `UP' link in the legacy navigation bar.

The legacy bar appears only when `org-w3ctr-link-navbar' yields
no links; see `org-w3ctr-home/up-format' for its format.  When
this option is empty or blank, the `UP' anchor falls back to
`org-w3ctr-link-home', and the reverse also holds.  A non-nil,
non-string value signals `org-w3ctr-error' when the legacy bar is
built."
  :group 'org-export-w3ctr
  :type '(choice (const nil) string)
  :safe #'string-or-null-p)

(defconst t--default-home/up-format
  "<nav id=\"navbar\">\n <a href=\"%s\"> UP </a>
 <a href=\"%s\"> HOME </a>\n</nav>"
  "Built-in HTML format for the legacy Home/Up navigation bar.")

(defcustom t-home/up-format t--default-home/up-format
  "Format string for the legacy home/up navigation bar.

The default bar shares id \"navbar\" with the navbar of
`org-w3ctr-navbar-default-format-function', so one CSS rule
styles both.

The first %s receives the `UP' link and the second the `HOME'
link.  Both go in verbatim, without HTML escaping.  Set the
option per file with the HTML_HOME/UP_FORMAT keyword: as in
ox-html, multiple keyword lines are joined with newlines.  The
bar is omitted entirely when `org-w3ctr-link-up' and
`org-w3ctr-link-home' are both empty or blank.  The transcoder
normalizes the result to end in a newline."
  :group 'org-export-w3ctr
  :type 'string)

(defcustom t-link-navbar nil
  "Navigation bar links.

Use an Org string such as \"[[../index.html][Up]]\", a list of text
strings and parsed Org objects, or nil for the legacy Home/Up bar.
For (URL . NAME) pairs use a vector such as [(\"../index.html\" . \"Up\")].
The default formatter inserts both strings verbatim without escaping.
The default formatter parses strings and copies lists into Org
objects; a custom navbar formatter receives the value unchanged.

The export option `:html-link-navbar' accepts the same values.
Set #+HTML_LINK_NAVBAR: to Org text to override them in a document.

A value that yields no links (nil, an empty vector, or a list
that transcodes to nothing) falls back to the legacy bar; see
`org-w3ctr--format-legacy-navbar'.  To suppress the navbar
entirely, set `org-w3ctr-navbar-format-function' to nil."
  :group 'org-export-w3ctr
  :type 'sexp)

(defcustom t-navbar-format-function #'t-navbar-default-format-function
  "Function used to generate the HTML for the navbar, or nil.

Set this option to nil to disable the navbar.  Otherwise the function
receives the export INFO plist and returns the complete navbar HTML
as a string, or nil to omit the navbar for this export.

A custom function receives `:html-link-navbar' unchanged.  For repeated
#+HTML_LINK_NAVBAR: keywords this option holds the first value.
The default `org-w3ctr-navbar-default-format-function' uses Org's
combined parse of all occurrences unless a filter changes the option."
  :group 'org-export-w3ctr
  :type '(choice (const :tag "Disable" nil) function))

;;;; CC badges
(defcustom t-use-cc-badges t
  "Whether to append the CC badge icons to the license line.

Set `cc-badges' to t or nil on the #+OPTIONS line.
`org-w3ctr-license-default-format-function' reads this option;
the icons for a license come from `org-w3ctr--cc-icon-names'."
  :group 'org-export-w3ctr
  :type 'boolean
  :safe #'booleanp)

(defconst t-public-license-alist
  '((nil "Not Specified")
    ( cc0 "CC0 1.0 Universal"
      "https://creativecommons.org/publicdomain/zero/1.0/")
    ( public-domain-mark "Public Domain Mark 1.0"
      "https://creativecommons.org/publicdomain/mark/1.0/")
    (all-rights-reserved "All Rights Reserved")
    (all-rights-reversed "All Rights Reversed")
    ;; 4.0 (the whole suite: six licenses).
    ( cc-by-4.0 "CC BY 4.0"
      "https://creativecommons.org/licenses/by/4.0/")
    ( cc-by-nc-4.0 "CC BY-NC 4.0"
      "https://creativecommons.org/licenses/by-nc/4.0/")
    ( cc-by-nc-nd-4.0 "CC BY-NC-ND 4.0"
      "https://creativecommons.org/licenses/by-nc-nd/4.0/")
    ( cc-by-nc-sa-4.0 "CC BY-NC-SA 4.0"
      "https://creativecommons.org/licenses/by-nc-sa/4.0/")
    ( cc-by-nd-4.0 "CC BY-ND 4.0"
      "https://creativecommons.org/licenses/by-nd/4.0/")
    ( cc-by-sa-4.0 "CC BY-SA 4.0"
      "https://creativecommons.org/licenses/by-sa/4.0/")
    ;; 3.0 Unported (the whole suite; not recommended by Creative
    ;; Commons).  Jurisdiction ports (US, IGO, and friends), the
    ;; retired Sampling / Sampling Plus / Developing Nations licenses,
    ;; and the 2.x series are deliberately out of scope.
    ( cc-by-3.0 "CC BY 3.0"
      "https://creativecommons.org/licenses/by/3.0/")
    ( cc-by-nc-3.0 "CC BY-NC 3.0"
      "https://creativecommons.org/licenses/by-nc/3.0/")
    ( cc-by-nc-nd-3.0 "CC BY-NC-ND 3.0"
      "https://creativecommons.org/licenses/by-nc-nd/3.0/")
    ( cc-by-nc-sa-3.0 "CC BY-NC-SA 3.0"
      "https://creativecommons.org/licenses/by-nc-sa/3.0/")
    ( cc-by-nd-3.0 "CC BY-ND 3.0"
      "https://creativecommons.org/licenses/by-nd/3.0/")
    ( cc-by-sa-3.0 "CC BY-SA 3.0"
      "https://creativecommons.org/licenses/by-sa/3.0/"))
  "Alist mapping license symbols to display names and deed URLs.

Each element has the form (SYMBOL DISPLAY-NAME &optional URL);
an entry without a URL renders as a plain name.  The catalogue is
complete for the CC 3.0 and 4.0 suites and the public-domain
tools: it lists what Creative Commons publishes and recommends
none.  CC license symbols read `cc-<components>-<version>', from
which `org-w3ctr--cc-icon-names' derives the icon names.  See
`org-w3ctr-license-default-format-function' for how entries are
rendered.")

(defcustom t-public-license nil
  "Default license for exported content.

Value should be one of the symbols in
`org-w3ctr-public-license-alist'."
  :group 'org-export-w3ctr
  :type (cons 'choice
              (mapcar (lambda (entry) (list 'const (car entry)))
                      t-public-license-alist))
  :safe (lambda (v) (and (assq v t-public-license-alist) t)))

(defcustom t-license-format-function #'t-license-default-format-function
  "Function used to format the license line.

It is called with one argument, the INFO plist, and must return an
HTML string.  The default is
`org-w3ctr-license-default-format-function'."
  :group 'org-export-w3ctr
  :type 'function)

(defcustom t-cc-badges-format-function #'t-cc-badges-default-format-function
  "The function used to render the CC badge icons for a license.

The default license formatter calls this function with the LICENSE
symbol and export INFO plist for a linked license when badges are
enabled.  Return an HTML string, or nil or the empty string to omit
the icons without hiding the license text.  The default,
`org-w3ctr-cc-badges-default-format-function', embeds the icons
as base64 images; replace it for other markup, for example a
shared SVG sprite or inline <svg>."
  :group 'org-export-w3ctr
  :type 'function)

;;;; Pre/Postamble

(defcustom t-preamble #'t-preamble-default-function
  "Function that returns the HTML preamble, or nil to omit it.

The function receives the export options plist INFO.  Return an HTML
string, or nil to omit the preamble.  Blank strings are also omitted.
Set #+OPTIONS: html-preamble:nil to skip the function for a document.
The default switch value t leaves the Lisp setting in control.
Server-side math can reuse Org nodes in the document math scan."
  :group 'org-export-w3ctr
  :type '(choice (const :tag "None" nil) function))

(defcustom t-postamble #'t-postamble-default-function
  "Function that returns the HTML postamble, or nil to omit it.

The function follows the same contract as `org-w3ctr-preamble'.
Set #+OPTIONS: html-postamble:nil to skip the function for a document.
The default switch value t leaves the Lisp setting in control.
The default returns a link back to the document title."
  :group 'org-export-w3ctr
  :type '(choice (const :tag "None" nil) function))

(defcustom t-creator-string
  (format "<a href=\"https://www.gnu.org/software/emacs/\">\
Emacs</a> %s (<a href=\"https://orgmode.org\">Org</a> mode %s) \
<a href=\"https://github.com/include-yy/ox-w3ctr\">ox-w3ctr</a> %s"
          emacs-version
          (if (fboundp 'org-version) (org-version)
            "unknown version")
          t-version)
  "Raw HTML describing the tools that created the document.

The CREATOR keyword sets this string for one document.  Use
#+OPTIONS: creator:t to show it in the default preamble.
Nil and blank strings display \"[Not Specified]\".
See also `org-html-creator-string'."
  :group 'org-export-w3ctr
  :type '(choice (const :tag "Not specified" nil) string))

;;;; Table of Contents
(defcustom t-toc-element 'ul
  "List element of the table of contents.

The default `ul' keeps the extreme no-CSS display clean: `ol'
would add browser numbering on top of the inlined section
numbers.  With the stylesheet applied both render alike (it drops
the markers), so `ol' is the better choice for list semantics
wherever a stylesheet is guaranteed."
  :group 'org-export-w3ctr
  :type '(choice (const ul) (const ol))
  :safe (lambda (v) (memq v '(ul ol))))

(defcustom t-toc-title "Table of Contents"
  "Heading text of the table of contents.

The exporter escapes this string as plain text.  It does not
translate it according to the document language."
  :group 'org-export-w3ctr
  :type 'string
  :safe #'stringp)

(defcustom t-toc-headline-format-function
  #'t-toc-headline-default-format-function
  "The function used to format a table of contents entry.

This function is called with a HEADLINE element and an INFO plist.
It should return the entry HTML: an anchor to the headline's
reference.  The default,
`org-w3ctr-toc-headline-default-format-function', pairs the section
number with the headline text; replace the function to change the
entry markup."
  :group 'org-export-w3ctr
  :type 'function)

;;;; Template
(defcustom t-logo nil
  "Header logo shown in `<div class=\"head\">', or nil.

Set this option in Lisp or with the HTML_LOGO keyword.  Supply an
image source such as `./logo.svg', an Org image link such as
`[[./logo.svg]]', or a clickable image such as
`[[https://example.com][file:./logo.svg]]'.  Lisp callers may also
supply an already parsed list of Org objects.

The HTML_LOGO keyword supports Org macros; Lisp values are used as
supplied.

The default `org-w3ctr-logo-format-function' renders the logo even
when `org-w3ctr-inline-images' is nil.  Org links must still match
the configured image rules."
  :group 'org-export-w3ctr
  :type '(choice (const :tag "None" nil) string sexp))

(defcustom t-logo-format-function #'t-logo-default-format-function
  "Function used to generate the header logo HTML, or nil.

Set this option to nil to disable the logo.  Otherwise, the function
receives the export INFO plist and returns HTML to insert at the top
of `<div class=\"head\">'.  Return nil or an empty string to omit the logo.

The HTML_LOGO keyword supplies its text in `:html-logo'.  See
`org-w3ctr-logo-default-format-function' for the default renderer."
  :group 'org-export-w3ctr
  :type '(choice (const :tag "Disable" nil) function))

(defcustom t-include-fixup-js t
  "Non-nil means include the fixup JavaScript in the exported HTML.

Set `fixup-js' to t or nil on the #+OPTIONS line.
When enabled, insert a non-blank `:html-fixup-js' before </body>,
using the bundled `assets/fixup.js' when the option is nil or blank.
Disabling fixup leaves other scripts, including MathJax, unaffected."
  :group 'org-export-w3ctr
  :type 'boolean
  :safe #'booleanp)

(defcustom t-fixup-js ""
  "Raw HTML script markup to inject before the closing </body> tag.

Write complete elements such as <script>...</script>; the string is
inserted verbatim without wrapping.  When non-blank, it overrides
`assets/fixup.js' shipped with the package; when empty or blank, the
exporter loads that file instead.  A non-nil, non-string value signals
`org-w3ctr-error' when the script is emitted.  See
`org-w3ctr--load-fixup-js'."
  :group 'org-export-w3ctr
  :type '(choice (const nil) string))

;;;; Misc
(defcustom t-indent nil
  "Non-nil means indent the generated HTML.

Warning: non-nil may break indentation of source code blocks."
  :group 'org-export-w3ctr
  :type 'boolean
  :safe #'booleanp)

;;; Basic utilities

;;;; OINFO oclosure
;; Lightweight per-property cache for the export INFO plist.  Each cached
;; property has a dedicated oclosure that remembers the last INFO object
;; (by `eq') and its value, avoiding repeated `plist-get' scans.
;;
;; Clear caches after option validation, the full template and final
;; output filtering.  The optional `org-w3ctr-oinfo-cleanup-before-export'
;; hook releases references left by aborted exports.  See
;; `org-w3ctr-oinfo-enabled' for the build-time benchmarking switch.
;;
;; IDEA: An alternative runtime layout is a fixed-size vector (parallel
;; pids/vals/cnts vectors or a flat stride-3 vector) addressed by
;; compile-time integer indices from `org-w3ctr--pget' / `org-w3ctr--pput'.
;; That keeps the compile-time dispatch while giving better cache locality,
;; C-level `fillarray' cleanup, and zero `fset' symbols in `obarray'.

(eval-and-compile
  (defvar t-oinfo-enabled t
    "Non-nil means enable OINFO when compiling or loading the source.

When nil, `org-w3ctr--pget' and `org-w3ctr--pput' expand to plain
`plist-get' and `plist-put' calls with no oclosures.  To change the
setting, load the source directly or recompile and load the result.
An existing .elc retains its compile-time choice.  Check
`org-w3ctr--oinfo-cache-p' for the active setting.

This is a build-time switch for benchmarking and verifying the
cache against the plain path; releases ship with it enabled.")

  ;; Decided once, when the file is compiled or evaluated; it cannot
  ;; change at run time.
  (defconst t--oinfo-cache-p (eval-when-compile (not (null t-oinfo-enabled)))
    "Non-nil if this build of ox-w3ctr uses the OINFO cache.")

  (oclosure-define t--oinfo
    "Caching oclosure for one property of an export INFO plist.

PID - The INFO plist the slots were filled from (compared with `eq').
KEY - The property keyword this oclosure caches.
VAL - The value of KEY in PID, or nil if it is absent.
CNT - How many times the oclosure has been called, hits and misses alike."
    (pid :mutable t :type list)
    (key :type symbol)
    (val :mutable t)
    (cnt :mutable t :type integer))

  (defun t--make-cache-oclosure (keyword)
    "Return a fresh caching oclosure for the property KEYWORD.

Call the oclosure with an INFO plist to get the value of KEYWORD in it;
it remembers the plist it last saw, so further calls with the same plist
skip the lookup.  It is only used while `org-w3ctr--oinfo-cache-p' is
non-nil: `org-w3ctr--pput' keeps it in sync and `org-w3ctr--oinfo-cleanup'
clears it."
    (declare (ftype (function (symbol) function))
             (important-return-value t))
    (oclosure-lambda (t--oinfo (pid nil) (key keyword)
                               (val nil) (cnt 0))
        (info)
      (incf cnt)
      (if (eq pid info) val
        (setq pid info val (plist-get info key)))))

  (defun t--oinfo-oclosure (key)
    "Return the symbol whose function cell holds the oclosure for KEY.

KEY is a property keyword; the returned symbol is named
`org-w3ctr--oinfo' followed by KEY (for example,
`org-w3ctr--oinfo:title').  Storing each oclosure in a named symbol's
function cell lets inlined `org-w3ctr--pget' calls reach it from
byte-compiled code."
    (declare (ftype (function (symbol) symbol))
             (important-return-value t))
    (intern (concat "org-w3ctr--oinfo" (symbol-name key))))

  ;; Favor repeated reads, especially of internal state near the end
  ;; of INFO.  A missing key also costs a full scan on every lookup.
  ;; Most template options are read only once per export.  The title
  ;; is shared by the document head and body.
  ;; `:html-math-count' and `:html-latex-cache' are intentionally not
  ;; cached.  The counter is read-modify-written for every emitted math
  ;; fragment, so caching would save only the read scan; the LaTeX cache
  ;; is read repeatedly only in server-MathJax documents.  Their
  ;; corpus-wide benefit is negligible compared to the keys below.
  (defconst t--oinfo-cache-props
    '(;; Item and Plain Lists
      :html-checkbox-type
      ;; LaTeX
      :with-latex :html-math-custom-format-function
      ;; Timestamp
      :html-timezone :html-export-timezone
      :html-timestamp-formats :html-timestamp-format-function
      ;; Link and Images
      :html-link-org-files-as-html
      :html-inline-images :html-inline-image-rules
      :html-extension :html-external-link-function
      ;; Markup and plain text
      :html-text-markup-alist
      :with-smart-quotes :with-special-strings :preserve-breaks
      ;; Headline and section
      :html-todo-kwd-class-prefix :html-todo-format-function
      :with-todo-keywords
      :html-priority-format-function :with-priority
      :html-tags-format-function :html-tag-class-prefix :with-tags
      :html-headline-format-function
      :html-toplevel-hlevel :html-honor-ox-headline-levels
      :html-container :html-self-link-headlines
      :html-heading-format-function
      ;; Document head and body
      :title
      ;; Internal export state
      :html-reference-cache
      :html-link-description-errors :html-fontify-state
      :html-special-block-registry-checked :html-table-align-cache
      :html-coderef-cache)
    "List of property keys cached by the OINFO oclosures.

Access these keys only through `org-w3ctr--pget' and `org-w3ctr--pput',
never `plist-get' or `plist-put', so in-place mutations stay in sync
with the cache.")

  (defconst t--oinfo-cache-alist
    (static-when t--oinfo-cache-p
      (let (alist)
        (dolist (a t--oinfo-cache-props alist)
          (let ((fname (t--oinfo-oclosure a)))
            (fset fname (t--make-cache-oclosure a))
            (push (cons a fname) alist)))))
    "Alist mapping each cached property key to its oclosure symbol.

Built from `org-w3ctr--oinfo-cache-props' using
`org-w3ctr--oinfo-oclosure', with each symbol's function cell bound to
a fresh oclosure.  Nil when `org-w3ctr--oinfo-cache-p' is nil.")

  (define-inline t--pget (info prop)
    "Return the value of PROP in INFO, or nil if absent.

Like `plist-get', except keys in `org-w3ctr--oinfo-cache-props'
are read through the OINFO cache when `org-w3ctr--oinfo-cache-p'
is non-nil."
    (if-let* ((f (static-when t--oinfo-cache-p
                   (alist-get (inline-const-val prop)
                              t--oinfo-cache-alist))))
        (inline-quote (funcall #',f ,info))
      (inline-quote (plist-get ,info ,prop))))

  (define-inline t--pput (info prop value)
    "Set PROP to VALUE in INFO and return VALUE.

INFO must be a non-empty plist (`plist-put' mutates the cons cells of
INFO in place and discards its return value).

When `org-w3ctr--oinfo-cache-p' is non-nil and PROP is in
`org-w3ctr--oinfo-cache-props', update both INFO (write-through) and
that key's oclosure so nested exports and `org-w3ctr--oinfo-cleanup'
cannot lose written values.  Otherwise update INFO in place with
`plist-put'.

Unlike `plist-put', return VALUE rather than INFO.  VALUE is
evaluated before any update, so it may safely read PROP from INFO."
    (if-let* ((f (static-when t--oinfo-cache-p
                   (alist-get (inline-const-val prop)
                              t--oinfo-cache-alist))))
        (inline-quote
         (funcall (lambda (o i k v)
                    (plist-put i k v)
                    (setf (t--oinfo--pid o) i)
                    (setf (t--oinfo--val o) v)
                    v)
                  (symbol-function #',f) ,info ,prop ,value))
      (inline-letevals (info prop value)
        (inline-quote (prog1 ,value (plist-put ,info ,prop ,value)))))))

(defun t--oinfo-cleanup ()
  "Clear every OINFO oclosure's cached INFO reference and value.

Run after option validation, full template rendering and final output
filtering.  Leave lookup counters unchanged (see
`org-w3ctr-clear-oinfo-statistics').  Do nothing when the cache is
disabled."
  (declare (ftype (function () null)))
  (dolist (pair t--oinfo-cache-alist)
    (let ((o (symbol-function (cdr pair))))
      (setf (t--oinfo--pid o) nil)
      (setf (t--oinfo--val o) nil))))

(defun t-oinfo-cleanup-before-export (&rest _)
  "Clear the OINFO caches before an export.

Add this hook to `org-export-before-processing-functions' to release
cached INFO plists left behind by exports aborted before the final
output filter runs.  All arguments are ignored."
  (declare (ftype (function (&rest t) null)))
  (t--oinfo-cleanup))

(defun t--oinfo-statistics-entry (pair)
  "Return a statistics table entry for the OINFO cache PAIR.
PAIR maps a property key to its oclosure symbol.  The count column
stores the numeric lookup count as a text property for sorting."
  (declare (ftype (function (cons) list))
           (important-return-value t))
  (let ((key (car pair))
        (count (t--oinfo--cnt (symbol-function (cdr pair)))))
    (list key (vector (symbol-name key)
                      (propertize (format "%6d" count) 'count count)))))

(defun t-collect-oinfo-statistics ()
  "Display how often each cached OINFO key has been looked up.

\\<tabulated-list-mode-map>\
Present the statistics in a `tabulated-list-mode' buffer where you can
click column headers to re-sort, or press \\[tabulated-list-sort] on a
column.  Press \\[revert-buffer] to refresh the statistics.

The counts begin when the file is loaded and keep growing across
exports; `org-w3ctr-clear-oinfo-statistics' zeroes them."
  (interactive)
  (with-current-buffer (get-buffer-create "*ox-w3ctr-oinfo*")
    (tabulated-list-mode)
    (setq tabulated-list-format
          [("Property" 40 t) ("Count" 10 t--oinfo-compare-count
                              :right-align t)]
          tabulated-list-entries
          (lambda ()
            (mapcar #'t--oinfo-statistics-entry t--oinfo-cache-alist))
          tabulated-list-sort-key (cons "Count" t))
    (tabulated-list-init-header)
    (tabulated-list-print)
    (goto-char (point-min))
    (switch-to-buffer-other-window (current-buffer))))

(defun t--oinfo-compare-count (a b)
  "Return t if OINFO statistic entry A has a smaller count than B.
Each entry stores its count as the `count' text property on column 1."
  (declare (ftype (function (list list) boolean))
           (pure t)
           (important-return-value t))
  (< (get-text-property 0 'count (aref (cadr a) 1))
     (get-text-property 0 'count (aref (cadr b) 1))))

(defun t-clear-oinfo-statistics ()
  "Clear the OINFO caches and reset their lookup counters.

Like `org-w3ctr--oinfo-cleanup', and additionally zero the
`cnt' slot of every oclosure, so that the figures from
`org-w3ctr-collect-oinfo-statistics' start again from zero."
  (interactive)
  (dolist (pair t--oinfo-cache-alist)
    (let ((o (symbol-function (cdr pair))))
      (setf (t--oinfo--pid o) nil)
      (setf (t--oinfo--val o) nil)
      (setf (t--oinfo--cnt o) 0))))

;;;; String helpers

(defsubst t--nw-p (s)
  "Return S if it is a string that has non-whitespace characters.
Otherwise, return nil."
  (declare (ftype (function (t) (or null string)))
           (pure t) (important-return-value t))
  ;; See `string-blank-p'.
  (and (stringp s) (string-match-p "[^ \r\t\n]" s) s))

(defsubst t--2str (s)
  "Return S as a string if it is a non-nil symbol, number or string.
Use `symbol-name' for symbols and bind `float-output-format' to nil
when converting numbers.  Return nil for all other values."
  (declare (ftype (function (t) (or null string)))
           (pure t) (important-return-value t))
  (pcase s
    ('nil nil)
    ((pred symbolp) (symbol-name s))
    ((pred stringp) s)
    ((pred numberp) (let ((float-output-format nil)) (number-to-string s)))
    (_ nil)))

(defsubst t--trim (s)
  "Trim leading and trailing whitespace from S, preserving match data.
Whitespace here means spaces, tabs, newlines and carriage returns."
  (declare (ftype (function (string) string))
           (pure t) (important-return-value t))
  (save-match-data (string-trim s)))

(defsubst t--nw-trim (s)
  "Trim S only if it is a non-empty, non-whitespace string.
Return nil otherwise."
  (declare (ftype (function (t) (or null string)))
           (pure t) (important-return-value t))
  (and (t--nw-p s) (t--trim s)))

(defun t--prepend-newline (contents)
  "Prepend a newline to CONTENTS if it is a non-empty string.
Otherwise, return an empty string."
  (declare (ftype (function (t) string))
           (pure t) (important-return-value t))
  (if (and (stringp contents) (not (string-empty-p contents)))
      (concat "\n" contents)
    ""))

(defun t--make-string (n string)
  "Return a new string by repeating STRING N times.
Return \"\" when N is not positive or STRING is empty."
  (declare (ftype (function (integer string) string))
           (pure t) (important-return-value t))
  (if (and (> n 0) (not (string-empty-p string)))
      (mapconcat #'identity (make-list n string)) ""))

;;;; HTML escaping

(defun t--encode-plain-text (text)
  "Escape `&', `<', `>' in TEXT for safe embedding in HTML content."
  (declare (ftype (function (string) string))
           (pure t) (important-return-value t))
  ;; `&' first, or the entities inserted later would be re-escaped.
  ;; `string-replace' is literal: TEXT comes back unchanged when it
  ;; holds none of these characters, so a call copies nothing.
  (string-replace
   ">" "&gt;"
   (string-replace
    "<" "&lt;"
    (string-replace "&" "&amp;" text))))

(defun t--encode-plain-text* (text)
  "Escape `&', `<', `>', and both quote characters in TEXT.

The result is safe to use inside an HTML attribute value."
  (declare (ftype (function (string) string))
           (pure t) (important-return-value t))
  ;; As `org-w3ctr--encode-plain-text', plus the two quotes an
  ;; attribute value must not contain raw (see
  ;; https://stackoverflow.com/a/2428595).  `&' stays first.
  (string-replace
   "\"" "&quot;"
   (string-replace
    "'" "&apos;"
    (string-replace
     ">" "&gt;"
     (string-replace
      "<" "&lt;"
      (string-replace "&" "&amp;" text))))))

;;;; HTML attributes

;; Both `#+attr__:' and `#+attr_html:' parse into a shared attribute IR
;; (intermediate representation): an alist of (NAME . VALUE) pairs where
;; NAME is a validated string with ASCII letters lowercased and VALUE is a
;; string, t (boolean), or nil (explicitly omitted).

;; Attribute names must consist of one or more characters other than
;; controls, U+0020 SPACE, U+0022 ("), U+0027 ('), U+003E (>), U+002F (/),
;; U+003D (=), and noncharacters.  In the HTML syntax, attribute names,
;; even those for foreign elements, may be written with any mix of ASCII
;; lower and ASCII upper alphas.
;;
;; https://html.spec.whatwg.org/multipage/syntax.html#attributes-2
;; https://infra.spec.whatwg.org/#control
;; https://infra.spec.whatwg.org/#noncharacter
;;
;; The syntax list above omits '<', but the HTML tokenizer reports
;; unexpected-character-in-attribute-name for it.  Reject it here
;; because attribute names are emitted verbatim.
;; https://html.spec.whatwg.org/multipage/parsing.html#attribute-name-state
;;
;; Names are emitted verbatim in start tags.  A symbol contributes its
;; name, so a keyword keeps its leading colon.  A name that cannot be
;; written directly as a symbol can be a string, e.g. the form
;; `("x;y" "red")' sets attribute `x;y' to `red'.
(defun t--check-attr-name (name)
  "Validate HTML attribute NAME and lowercase its ASCII letters.

NAME must be a non-nil symbol or string; a symbol contributes its name,
so a keyword keeps its leading colon.  A string name must be nonempty
and contain no controls, U+0020 SPACE, double or single quotes, angle
brackets, `/', `=' or noncharacters.  Signal `org-w3ctr-error' for an
invalid name."
  (declare (ftype (function (t) string))
           (important-return-value t))
  (let ((str (cond ((stringp name) name)
                   ((and name (symbolp name)) (symbol-name name)))))
    (unless (and str
                 (not (string-empty-p str))
                 (not (seq-some
                       (lambda (char)
                         (or (<= char #x1f)
                             (and (<= #x7f char) (<= char #x9f))
                             (memq char '(#x20 #x22 #x27 #x2f #x3c #x3d #x3e))
                             (and (<= #xfdd0 char) (<= char #xfdef))
                             (memq (logand char #xffff) '(#xfffe #xffff))))
                       str)))
      (t-error "Invalid HTML attribute name: %S" name))
    (mapconcat (lambda (char)
                 (char-to-string (if (and (<= ?A char) (<= char ?Z))
                                     (+ char 32)
                                   char)))
               str "")))

(defun t--parse-attr-sexps (forms)
  "Parse S-expression attribute list FORMS into an IR alist.

FORMS is a proper list of attribute specs:
- A vector [c1 c2 ...] becomes (\"class\" . \"c1 c2 ...\"); [] is
  skipped.
- A `nil` item, including the empty list from `()`, is skipped.
- A symbol or string atom becomes a boolean attribute (NAME . t).
- A proper list (NAME) becomes (NAME . t).
- A proper list (NAME nil) becomes (NAME . nil), explicitly omitting
  the attribute (for example suppressing an auto-generated id or default
  alt).
- A proper list (NAME VAL1 VAL2 ...) concatenates its values into
  (NAME . \"VAL1VAL2...\").

Return an alist of (NAME . VALUE) pairs with lowercased attribute
names, where VALUE is a string, t, or nil.  Signal `org-w3ctr-error'
on invalid syntax, invalid names or values, or duplicate attributes."
  (declare (ftype (function (t) list))
           (important-return-value t))
  (unless (proper-list-p forms)
    (t-error "Invalid attribute list: %S" forms))
  (let* ((join (lambda (seq sep what)
                 (mapconcat (lambda (x)
                              (or (t--2str x)
                                  (t-error "Invalid %s: %S" what x)))
                            seq sep)))
         (parse (lambda (item)
                  (pcase item
                    ('[] nil)
                    ((pred null) nil)
                    ((pred vectorp)
                     (cons "class" (funcall join item " " "class token")))
                    ((or (and (pred atom) k) `(,k))
                     (cons (t--check-attr-name k) t))
                    (`(,k nil)
                     (cons (t--check-attr-name k) nil))
                    ((and `(,k . ,vals) (guard (proper-list-p vals)))
                     (let ((name (t--check-attr-name k)))
                       (cons name
                             (funcall join vals ""
                                      (concat "attribute value for " name)))))
                    (_ (t-error "Invalid attribute entry: %S" item)))))
         (pairs (delq nil (mapcar parse forms)))
         seen)
    (dolist (pair pairs pairs)
      (when (member (car pair) seen)
        (t-error "Duplicate HTML attribute: %s" (car pair)))
      (push (car pair) seen))))

(defun t--parse-attr-plist (plist)
  "Parse `:attr_html' PLIST into an IR alist of (NAME . VALUE) pairs.

PLIST is a proper even-length property list of symbol or keyword keys
and string or nil values.  A nil value records an explicitly omitted
attribute (for example `:id nil' suppresses an auto-generated id).
Signal `org-w3ctr-error' on malformed plists, invalid attribute names,
non-string values, or duplicate attributes."
  (declare (ftype (function (t) list))
           (important-return-value t))
  (unless (proper-list-p plist)
    (t-error "Invalid attribute plist: %S" plist))
  (let ((rest plist)
        acc)
    (while rest
      (unless (cdr rest)
        (t-error "Odd-length attribute plist: %S" plist))
      (let* ((key (car rest))
             (val (cadr rest))
             (name (condition-case nil
                       (t--check-attr-name
                        (cond ((keywordp key) (substring (symbol-name key) 1))
                              ((and key (symbolp key)) (symbol-name key))))
                     (org-w3ctr-error
                      (t-error "Invalid HTML attribute name: %S" key)))))
        (setq rest (cddr rest))
        (unless (string-or-null-p val)
          (t-error "Invalid attribute value for %s: %S" name val))
        (when (assoc name acc)
          (t-error "Duplicate HTML attribute: %s" name))
        (push (cons name val) acc)))
    (nreverse acc)))

(defun t--parse-element-attrs (element)
  "Return the HTML attributes of ELEMENT as an alist of (NAME . VALUE).

Read `:attr__' as Lisp forms.  Even an empty `:attr__' takes precedence
over `:attr_html'; so does `()'.  Use `#+attr__: (xml:lang en)' for
names containing a colon or dot.  In `:attr_html',
`org-export-read-attribute' may skip such names or include them in the
preceding value.  Signal `org-w3ctr-error' for malformed entries or
duplicate names."
  (declare (ftype (function (t) list))
           (important-return-value t))
  (if-let* ((raw (org-element-property :attr__ element)))
      (when-let* ((str (t--nw-p (mapconcat #'identity raw " "))))
        (let* ((sstr (concat "(" str ")"))
               (res (condition-case nil (read-from-string sstr)
                      (error (t-error "Invalid attribute #+attr__: %s" str)))))
          (unless (and (= (cdr res) (length sstr))
                       (proper-list-p (car res)))
            (t-error "Invalid attribute #+attr__: %s" str))
          (t--parse-attr-sexps (car res))))
    (t--parse-attr-plist (org-export-read-attribute :attr_html element))))

(defun t--format-attrs (attrs)
  "Format parsed attribute alist ATTRS into an HTML attribute string.

Each entry in ATTRS is (NAME . VALUE), where VALUE is nil to omit the
attribute, t for a boolean attribute (\" name\"), or a string
\(\" name=\\\"escaped\\\"\").  Return a string starting with a leading
space, or \"\" when nothing is emitted."
  (declare (ftype (function (list) string))
           (pure t) (important-return-value t))
  (mapconcat
   (pcase-lambda (`(,name . ,val))
     (cond ((null val) "")
           ((eq val t) (concat " " name))
           (t (format " %s=\"%s\"" name (t--encode-plain-text* val)))))
   attrs))

;;;; Files and source positions

(defun t--load-file (file)
  "Read FILE as UTF-8 without BOM handling.

Return the contents as a string with Emacs's usual end-of-line
conversion.  A leading UTF-8 BOM is kept as U+FEFF.  BOM-prefixed
asset files are unsupported because the BOM would remain in the output.
Signal `org-w3ctr-error' if FILE is a directory or cannot be read."
  (declare (ftype (function (string) string))
           (important-return-value t))
  (with-temp-buffer
    ;; Deliberately plain UTF-8: BOM-prefixed files are unsupported.
    (let ((coding-system-for-read 'utf-8))
      (condition-case err
          (insert-file-contents file)
        (file-error
         (t-error "Cannot read %s: %s" file (error-message-string err)))))
    (buffer-substring-no-properties (point-min) (point-max))))

(defun t--node-line-number (node pos)
  "Return the absolute line number of NODE's position POS in this buffer.
Return nil if NODE belongs to another buffer or POS is not an
accessible integer position.  Org parses keyword values in a
separate buffer."
  (declare (ftype (function (t t) (or null integer)))
           (important-return-value t))
  (and (integerp pos)
       (eq (org-element-property :buffer node) (current-buffer))
       (<= (point-min) pos (point-max))
       (line-number-at-pos pos t)))

;;;; References

;; Deterministic reference generation: derive a stable key from the
;; element's structure and hash it with SHA-1 to an "orgXXXXXXXX" id,
;; re-hashing with an incrementing salt on collision.  Cached per
;; export under `:html-reference-cache' directly in INFO so nested exports
;; preserve the outer registry.  It also tracks explicit ids to reject
;; duplicates across distinct elements.

(defun t--reference-cache (info)
  "Return the (BY-DATUM . BY-ID) reference hash tables for INFO.
BY-DATUM (an `eq' table) caches each datum's assigned id.
BY-ID (an `equal' table) maps string ids and normalized target-name
keys to their owning datum to detect collisions and duplicates.
Initialize and store the pair in `:html-reference-cache' on first use.
Return nil when INFO is nil."
  (declare (ftype (function (list) (or null cons)))
           (important-return-value t))
  (when info
    (or (t--pget info :html-reference-cache)
        (t--pput info :html-reference-cache
                 (cons (make-hash-table :test #'eq)
                       (make-hash-table :test #'equal))))))

(defun t--encode-fragment (id)
  "Encode HTML ID as a URL fragment without the leading hash sign.
Keep ID itself unchanged in the HTML and the reference registry."
  (declare (ftype (function (string) string))
           (important-return-value t))
  (url-hexify-string id))

(defun t--register-id (datum id info)
  "Record ID as belonging to DATUM in INFO and return ID.
Signal `org-w3ctr-error' if a different element in INFO already owns ID.
When DATUM was previously registered under a different id, remove that
stale reverse entry so the two maps stay consistent.
Do nothing and return ID when INFO is nil."
  (declare (ftype (function (t string list) string)))
  (when-let* ((cache (t--reference-cache info)))
    (let* ((by-datum (car cache))
           (by-id (cdr cache))
           (owner (gethash id by-id)))
      (cond
       ((not owner)
        (when-let* ((prev (gethash datum by-datum)))
          (remhash prev by-id))
        (puthash id datum by-id)
        (puthash datum id by-datum))
       ((not (eq owner datum))
        (t-error "Duplicate HTML id %S" id)))))
  id)

(defun t--reference-key (datum)
  "Return a deterministic hash input string for DATUM.
DATUM is an element or target/radio-target object.

For a headline, use the `:raw-value' chain from its outermost ancestor
headline down to DATUM so identical subheadings in different sections
produce distinct keys.  For a target or radio-target, use its `:value'.
For any other element, combine its type, caption, and `:value' (falling
back to interpreted Org text when `:value' is absent)."
  (declare (ftype (function (t) string))
           (important-return-value t))
  (let ((type (org-element-type datum)))
    (pcase type
      (`headline
       (let ((cur datum)
             titles)
         (while cur
           (when (eq (org-element-type cur) 'headline)
             (push (or (org-element-property :raw-value cur) "") titles))
           (setq cur (org-element-parent cur)))
         (mapconcat #'identity (cons "headline" titles) "\0")))
      ((or `target `radio-target)
       (format "%s\0%s" type (or (org-element-property :value datum) "")))
      (_
       (let ((cap (when-let* ((c (org-element-property :caption datum)))
                    (org-element-interpret-data (caar c))))
             (body (or (org-element-property :value datum)
                       (org-element-interpret-data datum)
                       "")))
         (format "%s\0%s\0%s" type (or cap "") body))))))

(defun t--hash-reference (key salt)
  "Return an \"orgXXXXXXXX\" reference id hashed from KEY and SALT.
KEY is a string from `org-w3ctr--reference-key' and SALT is a
non-negative integer (0 for the initial hash, 1, 2, ... on collision).

For SALT > 0, prefix KEY with \"\\0SALT\\0\" so salted payloads cannot
collide with unsalted keys (which always begin with an element type
name and use \"\\0\" internally as a separator)."
  (declare (ftype (function (string integer) string))
           (pure t) (important-return-value t))
  (let ((payload (if (zerop salt) key (format "\0%d\0%s" salt key))))
    (concat "org"
            (substring (secure-hash 'sha1
                                    (encode-coding-string payload 'utf-8))
                       0 8))))

(defun t--get-reference (datum info)
  "Return a deterministic, unique \"orgXXXXXXXX\" reference string for DATUM.
DATUM is an element or object.  INFO is the info plist.

References are cached per export in `:html-reference-cache' as
a (BY-DATUM . BY-ID) pair of hash tables.  If the candidate id is
already owned by another element (explicit or generated), the salt is
incremented and re-hashed until an unused id is found."
  (declare (ftype (function (t list) string))
           (important-return-value t))
  (let* ((cache (t--reference-cache info))
         (by-datum (car cache))
         (by-id (cdr cache)))
    (or (and by-datum (gethash datum by-datum))
        (let* ((key (t--reference-key datum))
               (salt 0)
               (id (t--hash-reference key salt)))
          (when by-id
            (while (gethash id by-id)
              (setq salt (1+ salt)
                    id (t--hash-reference key salt)))
            (t--register-id datum id info))
          id))))

(defun t--target-reference (datum info)
  "Return the HTML id for ordinary target or radio target DATUM.
Use an ordinary target's name if it starts with an ASCII letter and
contains only ASCII letters, digits, hyphens or underscores.
Generate an ID for any other target.  Signal `org-w3ctr-error' if
another target in export INFO has the same name, compared as Org
target search cells compare names: ignoring case and whitespace."
  (declare (ftype (function (t list) string))
           (important-return-value t))
  (let* ((name (org-element-property :value datum))
         (by-id (cdr (t--reference-cache info)))
         ;; Mirror `org-export-search-cells' for targets.  Radio targets
         ;; share the key so equal names conflict across both kinds.
         (key (and by-id (stringp name)
                   (cons 'target (mapcar #'upcase (split-string name)))))
         (owner (and key (gethash key by-id)))
         (case-fold-search nil))
    (when (and owner (not (eq owner datum)))
      (let ((line (t--node-line-number datum (org-element-property :begin datum))))
        (t-error "Duplicate Org target name %S%s" name
                 (if line (format " at line %d" line) ""))))
    ;; Claim the target name only after the HTML ID has been registered.
    (prog1 (if (and (org-element-type-p datum 'target)
                    (stringp name)
                    (string-match-p "\\`[a-zA-Z][a-zA-Z0-9_-]*\\'" name))
               (t--register-id datum name info)
             (t--get-reference datum info))
      (when key (puthash key datum by-id)))))

(defun t--check-id (id kind)
  "Validate ID as an HTML id string and return it.
ID is the candidate string and KIND is a label (such as \"CUSTOM_ID\",
\"NAME\", \"ID\", or \"id\") for error messages.

Signal `org-w3ctr-error' when ID is not a non-empty string, or when it
contains NUL or ASCII whitespace."
  (declare (ftype (function (t string) string))
           (important-return-value t))
  (unless (and (stringp id)
               (not (string-empty-p id))
               (not (string-match-p "[\0 \t\n\f\r]" id)))
    (t-error "Invalid %s value: %S" kind id))
  id)

(defun t--reference (datum info &optional named-only)
  "Return an HTML reference string for in-document DATUM, or nil.
DATUM is an element or target/radio-target from the current parse
tree, and INFO is the info plist.

Resolve either kind of target with `org-w3ctr--target-reference'.
For other elements, use a headline's `CUSTOM_ID', then `NAME', then
`ID' with an \"ID-\" prefix.  Otherwise generate an ID.

Named #+RESULTS qualify for a generated ID, since Org can resolve
links to them and the source block may already own the literal name.
When NAMED-ONLY is non-nil, return nil for unlabeled elements other
than headlines and either kind of target.  Signal `org-w3ctr-error'
if `CUSTOM_ID', `NAME', or `ID' fails `org-w3ctr--check-id', if
another node in INFO already owns the same ID, or if another target
has the same name ignoring case and whitespace."
  (declare (ftype (function (t list &optional boolean) (or null string)))
           (important-return-value t))
  (let ((type (org-element-type datum)))
    (if (memq type '(target radio-target))
        (t--target-reference datum info)
      (let ((explicit
             (or (and (eq type 'headline)
                      (when-let* ((cid (org-element-property :CUSTOM_ID datum)))
                        (t--check-id cid "CUSTOM_ID")))
                 (when-let* ((name (org-element-property :name datum)))
                   (t--check-id name "NAME"))
                 (when-let* ((id (org-element-property :ID datum)))
                   (concat "ID-" (t--check-id id "ID"))))))
        (cond
         (explicit (t--register-id datum explicit info))
         ((and named-only (not (eq type 'headline))
               (not (t--nw-p (car (org-element-property :results datum)))))
          nil)
         (t (t--get-reference datum info)))))))

(defun t--explicit-id (entry element info)
  "Validate and register an explicit `id' attribute ENTRY for ELEMENT.
ENTRY is the (\"id\" . VALUE) cons from an IR attribute alist, ELEMENT
is its Org element, and INFO is the info plist.

Return nil when VALUE is nil (explicitly suppressing an automatic id).
Otherwise validate VALUE with `org-w3ctr--check-id', register it via
`org-w3ctr--register-id', and return it.  Signal `org-w3ctr-error' if
VALUE is invalid or already claimed by another element in INFO."
  (declare (ftype (function (cons t list) (or null string))))
  (when-let* ((val (cdr entry)))
    (t--register-id element (t--check-id val "id") info)))

(defun t--element-id (element info &optional named-only)
  "Return the HTML id for ELEMENT under the given naming policy.

ELEMENT is an element or target/radio-target object.  INFO is the
export plist.  Pass NAMED-ONLY as the transcoder does.  Callers must
check that ELEMENT will be exported before requesting an id.

Unlike `org-w3ctr--reference', this accounts for explicit id
overrides in `:attr__' or `:attr_html' (sharing
`org-w3ctr--parse-element-attrs' and `org-w3ctr--explicit-id' with
`org-w3ctr--element-attrs') and returns nil for elements whose
transcoders emit no id."
  (declare (ftype (function (t list &optional boolean) (or null string)))
           (important-return-value t))
  (let ((type (org-element-type element)))
    (cond
     ;; Elements whose transcoders never emit an id attribute.
     ((or (memq type '(export-block latex-environment dynamic-block keyword))
          (and (eq type 'table)
               (eq (org-element-property :type element) 'table.el)))
      nil)
     ;; Headlines and targets do not read `:attr__' / `:attr_html' for id.
     ((memq type '(headline target radio-target))
      (t--reference element info named-only))
     (t
      (if-let* ((explicit (assoc "id" (t--parse-element-attrs element))))
          (t--explicit-id explicit element info)
        (t--reference element info named-only))))))

(defun t--block-self-link (block info label named-only)
  "Return the self-link requested by BLOCK, or an empty string.

Read the opening line's `:self-link' parameter as t or nil (default).
For t, resolve the outer element's id with INFO and NAMED-ONLY,
and use LABEL as the link's accessible name.  Signal `org-w3ctr-error'
for an invalid value or a requested link without a target."
  (declare (ftype (function (t list string boolean) string))
           (important-return-value t))
  (let* ((params (org-element-property :parameters block))
         (args (seq-filter (lambda (cell) (eq (car cell) :self-link))
                           (org-babel-parse-header-arguments params t))))
    (if (null args) ""
      (let* ((line (t--node-line-number
                    block (org-element-property :post-affiliated block)))
             (where (if line (format " at line %d" line) ""))
             (val (cdar args)))
        (when (cdr args)
          (t-error "Duplicate :self-link parameter%s" where))
        (if (equal val "nil") ""
          (unless (equal val "t")
            (t-error "Invalid :self-link value %S%s (expected t or nil)"
                     val where))
          (let ((id (or (t--element-id block info named-only)
                        (t-error ":self-link t requires a block id%s" where))))
            (format
             "<a class=\"self-link\" href=\"#%s\" aria-label=\"%s\"></a>\n"
             (t--encode-fragment id) (t--encode-plain-text* label))))))))

;;;; Element attributes

(defun t--format-ir-attrs (attrs element info &optional named-only)
  "Format parsed attribute alist ATTRS for ELEMENT as an HTML string.

Validate and register an explicit `id' in ATTRS, or prepend one from
`org-w3ctr--reference' using INFO and NAMED-ONLY.  Return a string
with a leading space, or \"\" when empty."
  (declare (ftype (function (list t list &optional boolean) string))
           (important-return-value t))
  (if-let* ((explicit (assoc "id" attrs)))
      (progn
        (t--explicit-id explicit element info)
        (t--format-attrs attrs))
    (let ((ref (t--reference element info named-only)))
      (t--format-attrs (if ref (cons (cons "id" ref) attrs) attrs)))))

(defun t--element-attrs (element info &optional named-only)
  "Return the formatted HTML attributes string for ELEMENT.

Parse ELEMENT's attributes and format them via
`org-w3ctr--format-ir-attrs' with INFO and NAMED-ONLY."
  (declare (ftype (function (t list &optional boolean) string))
           (important-return-value t))
  (t--format-ir-attrs
   (t--parse-element-attrs element) element info named-only))

;;;; Image recognition

;; See (info "(org)Images")
;; Options:
;; - :html-inline-images      (`org-w3ctr-inline-images')
;; - :html-inline-image-rules (`org-w3ctr-inline-image-rules')
;; - :expand-links            (`org-export-expand-links', body only)

;; Math collection and paragraph rendering must agree with the link
;; transcoder on which paragraphs contain just one image.

;; The "exactly one link" rule below fixes an upstream Org bug found
;; while refactoring `ox-html.el'; see
;; https://lists.gnu.org/archive/html/emacs-orgmode/2026-09/msg00073.html
(defun t--sole-image-link-p (objects link-image-p)
  "Return t if OBJECTS contain a single image link apart from white space.

OBJECTS is a list of elements or objects, such as the contents of a
paragraph or a link description.  LINK-IMAGE-P must return non-nil
for the sole top-level link.  Stop at the first disqualifying object."
  (declare (ftype (function (list function) boolean))
           (important-return-value t))
  (let (found)
    (catch 'invalid
      (dolist (obj objects found)
        (cond
         ((stringp obj) (when (t--nw-p obj) (throw 'invalid nil)))
         ((and (not found) (org-element-type-p obj 'link)
               (funcall link-image-p obj))
          (setq found t))
         (t (throw 'invalid nil)))))))

(defun t--image-path-part-p (object)
  "Return t if OBJECT can be part of a literal image path.
Org may parse parts of a file name like brand_v2.svg as subscripts.
Allow text, subscripts and superscripts, including their nested forms."
  (declare (ftype (function (t) boolean))
           (important-return-value t))
  (or (stringp object)
      (and (org-element-type-p object '(subscript superscript))
           (seq-every-p #'t--image-path-part-p (org-element-contents object)))))

(defun t--parse-image-link (text)
  "Parse TEXT as a candidate image link, or return nil for a partial match.
Use the current buffer's syntax table and `org-link-translation-function'
so the temporary buffer parses the same path as a direct link."
  (declare (ftype (function (string) list))
           (important-return-value t))
  (let ((table (syntax-table))
        (translate org-link-translation-function))
    (with-temp-buffer
      (set-syntax-table table)
      (insert text)
      (goto-char (point-min))
      (let* ((org-link-translation-function translate)
             (case-fold-search t)
             (link (org-element-link-parser)))
        (and link (= (org-element-property :end link) (point-max)) link)))))

(defun t--expand-image-links (data info &optional expand-links)
  "Expand image descriptions in DATA using the inline image rules in INFO.

When EXPAND-LINKS is non-nil, expand environment variables in newly
parsed file paths before testing the image rules.
Replace each matching description with its parsed link.  Leave other
markup intact for the usual transcoders.
Modify DATA in place and return it."
  (declare (ftype (function (t list &optional t) t)))
  (let ((link-re (format "\\`\\(?:%s\\|%s\\)\\'"
                         org-link-plain-re org-link-angle-re))
        (rules (t--pget info :html-inline-image-rules))
        (case-fold-search t))
    (org-element-map data 'link
      (lambda (outer)
        ;; Parse first so a ::search suffix cannot supply the image extension.
        (when-let* ((desc (org-element-contents outer))
                    (_ (seq-every-p #'t--image-path-part-p desc))
                    (text (org-element-interpret-data desc))
                    (_ (string-match-p link-re text))
                    (inner (t--parse-image-link text)))
          ;; Org expanded the original file links before parse-tree filters.
          (when (and expand-links
                     (equal (org-element-property :type inner) "file"))
            (org-element-put-property
             inner :path
             (substitute-env-in-file-name (org-element-property :path inner))))
          (when (org-export-inline-image-p inner rules)
            (org-element-adopt (org-element-set-contents outer) inner))))
      info nil 'link t))
  data)

(defun t--link-description-image-p (link rules)
  "Return non-nil when LINK's description is a single image link.

The description may hold only white space and one link, and that link
must match RULES (see `org-w3ctr-inline-image-rules').

Use `org-w3ctr--expand-image-links' to expand a plain-text image
description into a link object before calling this function."
  (declare (ftype (function (t list) boolean))
           (important-return-value t))
  (t--sole-image-link-p
   (org-element-contents link)
   (lambda (obj) (org-export-inline-image-p obj rules))))

(defun t-inline-image-p (link info)
  "Return non-nil if LINK satisfies the inline image rules.

Use the validated `:html-inline-image-rules' from INFO.  Either LINK has no
description and its path matches a rule for its type, or its
description consists of a single matching link apart from white space.

For a clickable image such as `[[URL][file:img.png]]', first expand
the description with `org-w3ctr-image-link-filter'.  A bare file name
such as `img.png' stays plain text."
  (declare (ftype (function (t list) t))
           (important-return-value t))
  (let ((rules (t--pget info :html-inline-image-rules)))
    (if (not (org-element-contents link))
        (org-export-inline-image-p link rules)
      (t--link-description-image-p link rules))))

(defun t-standalone-image-p (element info &optional predicate)
  "Return t if ELEMENT is a standalone image.

INFO is the info plist and must enable `:html-inline-images'.
ELEMENT must be a paragraph or a link whose direct parent is a
paragraph.  Apart from white space, the paragraph must contain
exactly one link that satisfies the inline image rules.

If PREDICATE is non-nil, call it with the paragraph before checking
its contents.  A nil result rejects ELEMENT."
  (declare (ftype (function (t list &optional (or null function)) boolean))
           (important-return-value t))
  (let ((paragraph (pcase (org-element-type element)
                     (`paragraph element)
                     (`link (org-element-parent element)))))
    (and (t--pget info :html-inline-images)
         (eq (org-element-type paragraph) 'paragraph)
         (or (not predicate) (funcall predicate paragraph))
         (t--sole-image-link-p
          (org-element-contents paragraph)
          (lambda (obj) (t-inline-image-p obj info))))))

;;;; Image attributes

(defconst t--img-attr-names
  '("alt" "srcset" "sizes" "crossorigin" "usemap" "ismap" "controls"
    "width" "height" "referrerpolicy" "decoding" "loading" "fetchpriority"
    "align" "border" "hspace" "vspace" "name" "longdesc" "lowsrc"
    "datasrc" "datafld")
  "HTML attribute names routed from a standalone image to its <img>.

The first thirteen are the current WHATWG `img' attributes, except
`src' (the link sets the URL).  The last nine are the historical,
obsolete or non-conforming `img' attributes; they are kept because old
documents still use them, and an author who writes one gets it on the
<img> it describes.  Every other attribute stays on the <figure>.
Checked against the WHATWG HTML Living Standard (img and obsolete
sections) as of 2026-11-29.")

(defun t--split-img-attrs (attrs)
  "Split IR alist ATTRS into the <img> half and the <figure> half.

Return a cons (IMG . FIGURE).  An entry whose name is in
`org-w3ctr--img-attr-names' goes to IMG, every other entry to FIGURE,
and each half keeps its input order.  Does not validate; see
`org-w3ctr--check-img-attrs'."
  (declare (ftype (function (list) (cons list list)))
           (side-effect-free t) (important-return-value t))
  (let (img figure)
    (dolist (entry attrs)
      (if (member (car entry) t--img-attr-names)
          (push entry img)
        (push entry figure)))
    (cons (nreverse img) (nreverse figure))))

(defun t--check-img-attrs (attrs element)
  "Return IR alist ATTRS unchanged, after rejecting an image `:src'.

ELEMENT is the paragraph that carries ATTRS; its line is named in the
error when it has a valid position.  Signal `org-w3ctr-error' when ATTRS
has a `src' entry: the URL is set by the link, so an attribute must not
override it, and another link is the way to show a different image.
Every other name passes, including the historical ones."
  (declare (ftype (function (list t) list))
           (important-return-value t))
  (when-let* ((entry (assoc "src" attrs)))
    (let* ((beg (org-element-property :begin element))
           (line (t--node-line-number element beg)))
      (t-error
       (concat "Image attribute :src (%S) is not allowed%s; "
               "the link sets the image URL, so write another link instead")
       (cdr entry)
       (if line (format " at line %d" line) ""))))
  attrs)

(defun t--standalone-img-attrs (paragraph)
  "Parse, validate, and split attributes of standalone image PARAGRAPH.

Return a cons (IMG . FIGURE) of IR alists from
`org-w3ctr--split-img-attrs', after rejecting a forbidden `:src' with
`org-w3ctr--check-img-attrs'."
  (declare (ftype (function (t) (cons list list)))
           (important-return-value t))
  (t--split-img-attrs
   (t--check-img-attrs (t--parse-element-attrs paragraph) paragraph)))

;;;; Default CSS export.

;; Options:
;; - `org-w3ctr-style'
;; - `org-w3ctr-style-file'

(defun t--load-css (_info)
  "Return the default style markup for HTML export, or nil.  Ignore INFO.

Prefer nonblank `org-w3ctr-style'.  Otherwise cache the wrapped contents
of `org-w3ctr-style-file' by expanded path in `org-w3ctr--style-cache'.
Signal `org-w3ctr-error' if `org-w3ctr-style' is neither nil nor a
string, or if the file name is relative or reading fails."
  (declare (ftype (function (t) (or null string)))
           (important-return-value t))
  (unless (string-or-null-p t-style)
    (t-error "Invalid org-w3ctr-style: %S" t-style))
  (or (t--nw-p t-style)
      (when t-style-file
        (unless (t--absolute-file-name-p t-style-file)
          (t-error "Expected an absolute CSS file name: %S" t-style-file))
        ;; On Windows an absolute path can inherit the current drive.
        (let ((file (expand-file-name t-style-file)))
          (if (and (consp t--style-cache)
                   (equal (car t--style-cache) file)
                   (t--nw-p (cdr t--style-cache)))
              (cdr t--style-cache)
            (let* ((str (t--load-file file))
                   (str* (org-element-normalize-string str))
                   (css (format "<style>\n%s</style>\n" str*)))
              (setq t--style-cache (cons file css))
              css))))))

(defun t-clear-css ()
  "Clear the cached CSS loaded from `org-w3ctr-style-file'.

When CSS is loaded from `org-w3ctr-style-file', its content is cached
to improve performance.  If you modify the external CSS file and want
the changes to take effect on the next export, run this command to
clear the cache.  This forces the exporter to re-read the file."
  (interactive)
  (setq t--style-cache nil))

;;;; JSON-RPC

;; A JSON-RPC 2.0 client built on `jsonrpc.el'.  `org-w3ctr--jrpc' is the
;; generic layer; `org-w3ctr--jstools' is the one instance used here, whose
;; COMMAND starts the jstools Node helper (MathJax and Shiki).  The helper
;; speaks Content-Length framing (see jstools/index.js), which is what
;; `jsonrpc.el' reads and writes too.

(oclosure-define t--jrpc
  "Callable JSON-RPC client.

NAME - the client and connection name.
CONN - the last `jsonrpc-process-connection', or nil before first use
       or after shutdown.  An idle exit leaves the connection available
       for log inspection.  Use `org-w3ctr--jrpc-live-connection' to
       check whether the process is running.
CACHE - a plist of validated results reusable while CONN is live.
TIMEOUT - the default per-request timeout, in seconds.
COMMAND - the argv used to (re)start the server.
METHODS - the method names this client may call; nil disables the check."
  (name :type string)
  (conn :mutable t)
  (cache :mutable t :type list)
  (timeout :type number)
  (command :type list)
  (methods :type list))

(defun t--jrpc-make (name command &optional timeout methods)
  "Return an `org-w3ctr--jrpc' client for COMMAND.

NAME is the client and connection name.  COMMAND is the argv of the
server process.  TIMEOUT is the default per-request timeout in seconds,
10.0 when nil.  METHODS is the list of method names the client may
call, or nil to allow any.  Once connected, the client takes arguments
METHOD, PARAMS, and optional TIMEOUT; use `org-w3ctr--jcall' to start
or restart the connection on demand."
  (declare (ftype (function (string list &optional (or null number) list)
                            function))
           (important-return-value t))
  (oclosure-lambda (t--jrpc (name name)
                            (conn nil)
                            (cache nil)
                            (timeout (or timeout 10.0))
                            (command command)
                            (methods methods))
      (method params &optional timeout-override)
    (jsonrpc-request conn method params
                     :timeout (or timeout-override timeout))))

(defun t--jrpc-connect (name command)
  "Return a new `jsonrpc-process-connection' running COMMAND.

NAME names the connection and its process.  The process factory wires
stderr to the forwarding buffer created by `jsonrpc.el'.  If startup
fails, release that buffer and its pipe and propagate the error."
  (declare (ftype (function (string list) t))
           (important-return-value t))
  ;; Predict the unique name before jsonrpc calls `generate-new-buffer'.
  ;; `jsonrpc-stderr-buffer' is only usable after the factory returns.
  (let ((stderr-name (generate-new-buffer-name (format "*%s stderr*" name))))
    (make-instance
     'jsonrpc-process-connection
     :name name
     :process
     (lambda (_conn)
       (let ((stderr (or (get-buffer stderr-name)
                         (t-error "Missing jsonrpc stderr buffer for %s" name)))
             proc)
         (unwind-protect
             (setq proc (make-process :name name :command command
                                      :connection-type 'pipe :stderr stderr
                                      :noquery t :coding 'binary))
           (unless proc
             ;; Do not forward the pipe's exit message to a new events buffer.
             (let ((inhibit-modification-hooks t))
               (kill-buffer stderr)))))))))

(defun t--jrpc-live-connection (client)
  "Return CLIENT's connection if it is running, or nil without starting it."
  (declare (ftype (function (t) t)) (important-return-value t))
  (let ((conn (t--jrpc--conn client)))
    (and conn (jsonrpc-running-p conn) conn)))

(defun t--jrpc-shutdown (client)
  "Shut down CLIENT's connection and clear its connection cache.

Send EOF to a live helper before waiting for it to exit.
CLIENT is an `org-w3ctr--jrpc' object.  Return nil."
  (declare (ftype (function (t) null)))
  (let ((conn (t--jrpc--conn client)))
    (setf (t--jrpc--cache client) nil)
    (when conn
      ;; `jsonrpc-shutdown' expects us to have requested an exit.
      ;; The helper may close the pipe between the check and the EOF.
      (ignore-errors
        (when (jsonrpc-running-p conn)
          (process-send-eof (jsonrpc--process conn))))
      (ignore-errors (jsonrpc-shutdown conn t)))
    (setf (t--jrpc--conn client) nil)))

(defun t--jrpc-ensure (client)
  "Return CLIENT's live connection, starting one if needed.

CLIENT is an `org-w3ctr--jrpc' object.  A dead or absent connection is
shut down and rebuilt from CLIENT's `command', and the result is stored
back in CLIENT's `conn' slot."
  (declare (ftype (function (t) t)))
  (or (t--jrpc-live-connection client)
      (progn
        (t--jrpc-shutdown client)
        (setf (t--jrpc--conn client)
              (t--jrpc-connect (t--jrpc--name client)
                               (t--jrpc--command client))))))

(defun t--jcall (client method params &optional timeout)
  "Call METHOD on CLIENT, restarting its connection if needed.

CLIENT is an `org-w3ctr--jrpc' object.  METHOD is a method name and
PARAMS the JSON-RPC params value.  TIMEOUT overrides CLIENT's default.
Return the decoded `result' of the response.  Signal `org-w3ctr-error'
when METHOD is outside CLIENT's METHODS; a remote error or a timeout
surfaces as `jsonrpc-error'."
  (declare (ftype (function (t symbol t &optional (or null number)) t))
           (important-return-value t))
  (let ((allowed (t--jrpc--methods client)))
    (unless (or (null allowed) (memq method allowed))
      (t-error "Unknown RPC method for %s: %s"
               (t--jrpc--name client) method)))
  (t--jrpc-ensure client)
  (funcall client method params timeout))

(defconst t--jstools-methods
  '(renderMathDocument highlight highlightLanguages)
  "The RPC methods ox-w3ctr exposes from the jstools helper.

`renderMathDocument' renders formulas in an isolated document.
`highlight' returns tokens for a code block.  `highlightLanguages'
lists the languages supported by Shiki.  The helper's test methods
`echo' and `add' are unavailable through this client.")

(defvar t--jstools
  (t--jrpc-make "ox-w3ctr-jstools"
                (list "node" (file-name-concat t--dir "jstools" "index.js")
                      "--timeout" "30000")
                nil t--jstools-methods)
  "The JSON-RPC client for the jstools Node helper (MathJax and Shiki).")

(defun t--jstools-available-p (&optional package)
  "Return t if the jstools helper is available for optional PACKAGE.

Before startup, check for Node in the variable `exec-path', a readable
entry script and a local node_modules directory.  Check the directory of
PACKAGE until a successful request confirms that the current connection
has loaded it.  A Shiki language list also serves as its load marker."
  (declare (ftype (function (&optional (or null string)) boolean))
           (important-return-value t))
  (let* ((live (t--jrpc-live-connection t--jstools))
         (cache (and live (t--jrpc--cache t--jstools))))
    (if (and live (pcase package
                    ('nil t)
                    ("mathjax" (plist-get cache :mathjax))
                    ("shiki" (plist-get cache :shiki-languages))))
        t
      (when-let* ((cmd (t--jrpc--command t--jstools))
                  (script (cadr cmd))
                  (_ (or live (and (executable-find (car cmd))
                                   (file-readable-p script))))
                  (dir (file-name-directory script))
                  (modules (file-name-concat dir "node_modules")))
        (file-directory-p
         (if package (file-name-concat modules package) modules))))))

(defun t-show-jstools-events ()
  "Show the latest jstools event log, even after the helper exits.
Signal a user error if there is no connection to inspect."
  (interactive)
  (let ((conn (t--jrpc--conn t--jstools)))
    (unless conn (user-error "No jstools connection to inspect"))
    (pop-to-buffer (jsonrpc-events-buffer conn))))

(defun t-launch-jstools ()
  "Start or restart the jstools helper process."
  (interactive)
  (t--jrpc-shutdown t--jstools)
  (t--jrpc-ensure t--jstools))

;;; Greater elements

;;;; Center Block

;; See (info "(org)Paragraphs")
;; Use `<div>' instead of the obsolete HTML `<center>'.
(defun t-center-block (center-block contents info)
  "Transcode a CENTER-BLOCK element from Org to HTML.
CONTENTS is the block text (nil becomes \"\").  INFO is the info plist.

Return a <div> element as a string.  Without user attributes, add an
inline centering style; with `#+attr__:' or `#+attr_html:' (even when
empty), drop it and let the user control attributes.  Only named blocks
get an automatic id; captions are dropped."
  (declare (ftype (function (t (or null string) list) string))
           (important-return-value t))
  (let* ((has-user-attrs (or (org-element-property :attr__ center-block)
                             (org-element-property :attr_html center-block)))
         (attrs (t--element-attrs center-block info t)))
    (format "<div%s%s>%s</div>" attrs
            (if has-user-attrs "" " style=\"text-align:center;\"")
            (t--prepend-newline contents))))

;;;; Drawer

;; See (info "(org)Drawers")
(defun t-drawer (drawer contents info)
  "Transcode a DRAWER element from Org to HTML.
CONTENTS is the drawer text (or nil).  INFO is the info plist.

Return a <details> element with a <summary>.  The <summary> text is the
non-blank caption if present, or the drawer name otherwise.  Accept
`#+attr__:' and `#+attr_html:' for custom attributes; only named
drawers get an automatic id."
  (declare (ftype (function (t (or null string) list) string))
           (important-return-value t))
  (let* ((caption (org-export-get-caption drawer))
         (summary (or (and caption (t--nw-p (org-export-data caption info)))
                      (t--encode-plain-text
                       (org-element-property :drawer-name drawer)))))
    (format "<details%s><summary>%s</summary>%s</details>"
            (t--element-attrs drawer info t)
            summary
            (t--prepend-newline contents))))

;;;; Dynamic Block

;; See (info "(org)Dynamic Blocks")
(defun t-dynamic-block (_dynamic-block contents _info)
  "Return the rendered child HTML of DYNAMIC-BLOCK.
CONTENTS holds that HTML, or nil for an empty block, which yields \"\".
INFO is unused."
  (declare (ftype (function (t (or null string) list) string))
           (pure t) (important-return-value t))
  (or contents ""))

;;;; Footnote

;; See (info "(org)Creating Footnotes")
;; Options:
;; - :html-footnote-wrapper (`org-w3ctr-footnote-wrapper')
;; - :html-footnote-separator (`org-w3ctr-footnote-separator')
;; - :html-footnote-section-title (`org-w3ctr-footnote-section-title')

;; FIXME: Upstream Org bug -- self-referencing or mutually recursive
;; standard footnote definitions (e.g., "[fn:1] test [fn:1]") overflow
;; `max-lisp-eval-depth' inside `org-cite-process-citations' when
;; `:with-cite-processors' is non-nil (default), before any backend
;; transcoder runs.  With `:with-cite-processors nil' (or inline
;; footnotes), export succeeds because `org-export--footnote-reference-map'
;; tracks seen labels.  Report upstream to Org mode.

(defun t--footnote-named-label (label)
  "Return LABEL if it contains a character other than an ASCII digit.
Return nil for absent, empty, or numeric labels so the caller uses the
exported footnote number."
  (declare (ftype (function ((or null string)) (or null string)))
           (pure t) (important-return-value t))
  (and label (string-match-p "[^0-9]" label) label))

(defun t--footnote-id (key)
  "Return the HTML id for footnote KEY, a label or an export number."
  (declare (ftype (function ((or string integer)) string))
           (pure t) (important-return-value t))
  (format "fn-%s" key))

(defun t--footnote-wrap (text info)
  "Wrap TEXT with `:html-footnote-wrapper' from INFO.
TEXT is a string or integer.  Signal `org-w3ctr-error' when
`:html-footnote-wrapper' is not a cons cell of two strings."
  (declare (ftype (function ((or string integer) list) string))
           (important-return-value t))
  (let ((wrapper (t--pget info :html-footnote-wrapper)))
    (unless (and (consp wrapper)
                 (stringp (car wrapper))
                 (stringp (cdr wrapper)))
      (t-error "Invalid :html-footnote-wrapper: %S" wrapper))
    (format "%s%s%s" (car wrapper) text (cdr wrapper))))

(defun t-footnote-reference (footnote-reference _contents info)
  "Transcode a FOOTNOTE-REFERENCE object from Org to HTML.
CONTENTS is nil.  INFO is the info plist.

Return the formatted link string pointing to the matching definition
in the footnotes section.  Footnote references adjacent in the source are
separated by `:html-footnote-separator'; wrapping uses
`:html-footnote-wrapper'."
  (declare (ftype (function (t t list) string))
           (important-return-value t))
  (concat
   ;; Insert separator between two footnotes in a row.
   (when-let* ((sep (t--pget info :html-footnote-separator))
               (_ (not (string-empty-p sep)))
               (prev (org-export-get-previous-element footnote-reference info))
               (_ (org-element-type-p prev 'footnote-reference))
               (_ (zerop (org-element-property :post-blank prev))))
     sep)
   (let* ((label (org-element-property :label footnote-reference))
          (key (or (t--footnote-named-label label)
                   (org-export-get-footnote-number footnote-reference info))))
     (t--footnote-wrap
      (format "<a href=\"#%s\">%s</a>" (t--encode-fragment (t--footnote-id key)) key)
      info))))

(defun t--footnote-definition (definition info)
  "Format a footnote DEFINITION into HTML.
DEFINITION is a (NUMBER LABEL DEF) tuple from
`org-export-collect-footnote-definitions'.  INFO is the info plist.

Return a string containing the <dt> and <dd> elements, with the label
wrapped by `:html-footnote-wrapper' and the body trimmed."
  (declare (ftype (function (list list) string))
           (important-return-value t))
  (pcase-let* ((`(,n ,label ,def) definition)
               (key (or (t--footnote-named-label label) n)))
    (format "<dt id=\"%s\">%s</dt>\n<dd>\n%s\n</dd>"
            (t--register-id definition (t--footnote-id key) info)
            (t--footnote-wrap key info)
            (t--trim (org-export-data def info)))))

(defun t--footnote-definitions (info)
  "Return the referenced footnote definitions for this export INFO.
Collect them in Org's reference order on first use.  Callers share
the resulting list of (NUMBER LABEL BODY) entries and must treat it
as read-only.  Return nil when there are no referenced definitions."
  (declare (ftype (function (list) list)) (important-return-value t))
  (when info
    ;; Wrap the list so an empty collection is also a cache hit.
    (car (or (t--pget info :html-footnote-definitions)
             (t--pput info :html-footnote-definitions
                      (list (org-export-collect-footnote-definitions info)))))))

(defun t--link-destination-visible-p (node info)
  "Return t if NODE is visible under the footnote rules for INFO.
Skip footnote sections, including their subheadings.  A referenced
note's body is exported separately, even inside such a section.
The definition itself has no anchor of its own."
  (declare (ftype (function (t list) boolean))
           (important-return-value t))
  ;; The nearest note takes precedence over the enclosing section.
  (let ((boundary
         (org-element-lineage-map node
             (lambda (parent)
               (and (or (not (org-element-type-p parent 'headline))
                        (org-element-property :footnote-section-p parent))
                    parent))
           '(headline footnote-definition footnote-reference) t t)))
    (or (not boundary)
        (and (not (eq node boundary))
             (not (org-element-type-p boundary 'headline))
             (let ((body (org-element-contents boundary)))
               (seq-some (lambda (entry) (eq body (caddr entry)))
                         (t--footnote-definitions info)))))))

(defun t--document-body-roots (info)
  "Return the parse tree and referenced footnote bodies in INFO, in order."
  (declare (ftype (function (list) list)) (important-return-value t))
  (cons (t--pget info :parse-tree)
        (mapcar #'caddr (t--footnote-definitions info))))

(defun t--footnote-section (info)
  "Format the footnotes section for INFO.
INFO is the info plist.

Return a <section id=\"references\"> holding an <h2> heading with
`:html-footnote-section-title' (defaulting to
`org-w3ctr-footnote-section-title') and a <dl> of entries from
`org-export-collect-footnote-definitions', or nil when there are no
footnotes."
  (declare (ftype (function (list) (or null string)))
           (important-return-value t))
  (when-let* ((definitions (t--footnote-definitions info)))
    (concat
     (format "<section id=\"%s\">\n"
             (t--register-id 'references "references" info))
     (format "<h2>%s</h2>\n"
             (t--encode-plain-text
              (or (t--pget info :html-footnote-section-title)
                  t-footnote-section-title)))
     "<dl>\n"
     (mapconcat (lambda (d) (t--footnote-definition d info))
                definitions "\n")
     "\n</dl>\n</section>\n")))

;;;; Item

;; See (info "(org)Plain lists")
;; Options:
;; - :html-checkbox-type (`org-w3ctr-checkbox-type')

;; See (info "(org)Checkboxes")
(defun t--format-checkbox (checkbox info)
  "Format CHECKBOX into HTML followed by a space, or \"\".

Return \"\" when CHECKBOX is nil.  Otherwise look up the checkbox type
from INFO's `:html-checkbox-type' in `org-w3ctr-checkbox-types'.
Signal `org-w3ctr-error' for an unknown type.  For a known type,
return the markup for `on', `off', or `trans' followed by a space,
or \"\" for an unrecognized state."
  (declare (ftype (function (t list) string))
           (important-return-value t))
  (if (not checkbox) ""
    (let* ((type (t--pget info :html-checkbox-type))
           (states (assq type t-checkbox-types)))
      (unless states
        (t-error "Unknown checkbox type: %S" type))
      (if-let* ((markup (cdr (assq checkbox (cdr states)))))
          (concat markup " ")
        ""))))

(defun t--splice-item-prefix (prefix contents)
  "Prepend PREFIX to CONTENTS, splicing inside a leading <p> tag.
PREFIX is a formatted item prefix (or \"\").  CONTENTS is the
trimmed item contents (or nil).

When both are non-empty and CONTENTS starts with a <p> opening tag,
insert PREFIX right after that tag to keep it inline with
the first paragraph; otherwise concatenate PREFIX and CONTENTS."
  (declare (ftype (function (string (or null string)) string))
           (pure t) (important-return-value t))
  (let ((body (or contents ""))
        (case-fold-search nil))
    (save-match-data
      (if (and (not (string-empty-p prefix))
               (string-match
                (rx string-start "<p"
                    (optional (any " \t\n\f\r")
                              (* (or (not (any ">\"'"))
                                     (seq "\"" (* (not (any "\""))) "\"")
                                     (seq "'" (* (not (any "'"))) "'"))))
                    ">")
                body))
          (concat (match-string 0 body) prefix
                  (substring body (match-end 0)))
        (concat prefix body)))))

(defun t--format-list-item (contents checkbox info &optional counter term)
  "Format CONTENTS as an HTML list item with CHECKBOX.
CONTENTS is nil or a string.  INFO supplies the checkbox style.
When COUNTER is an integer, use it as the value attribute of the item.
When TERM is present, insert the rendered term and its :: delimiter
after the checkbox and before the body."
  (declare (ftype (function ((or null string) t list &optional
                             (or null integer) (or null string))
                            string))
           (important-return-value t))
  (let* ((body (t--nw-trim contents))
         (checkbox (t--format-checkbox checkbox info))
         (prefix (if term (concat checkbox term (if body " :: " " ::"))
                   checkbox)))
    (format "<li%s>%s</li>"
            (if counter (format " value=\"%d\"" counter) "")
            (t--splice-item-prefix prefix body))))

(defun t--format-descriptive-item (contents checkbox info term)
  "Format a descriptive list item into HTML.
CONTENTS and TERM are nil or strings.  CHECKBOX and INFO are passed
to `org-w3ctr--format-checkbox'.

Return a <dt>...</dt><dd>...</dd> string, with TERM (prefixed by
any checkbox) in <dt>."
  (declare (ftype (function ((or null string) t list (or null string)) string))
           (important-return-value t))
  (let ((checkbox (t--format-checkbox checkbox info))
        (term (or term "")))
    (format "<dt>%s%s</dt><dd>%s</dd>"
            checkbox term (or (t--nw-trim contents) ""))))

;; Org decides the type of a whole list from its first item, and each
;; item is exported under that type.  An item that does not match is
;; exported as is, without an error:
;; - in a descriptive list, an item without " :: " gets an empty <dt>;
;; - in an ordinary list, the term and its " :: " delimiter are preserved.
(defun t-item (item contents info)
  "Transcode an ITEM element from Org to HTML.
CONTENTS is nil or a string.  INFO is the info plist.

Return the formatted item string, dispatching on the parent list's
type (`ordered', `unordered', or `descriptive').  Signal
`org-w3ctr-error' on an unknown list type."
  (declare (ftype (function (t (or null string) list) string))
           (important-return-value t))
  (let* ((plain-list (org-element-parent item))
         (type (org-element-property :type plain-list))
         (checkbox (org-element-property :checkbox item))
         (term (when-let* ((tag (org-element-property :tag item)))
                 (org-export-data tag info))))
    (pcase type
      ((or 'ordered 'unordered)
       (let ((counter (and (eq type 'ordered) (org-element-property :counter item))))
         (t--format-list-item contents checkbox info counter term)))
      ('descriptive
       (t--format-descriptive-item contents checkbox info term))
      (_ (t-error "Unknown list item type: %s" type)))))

;;;; Plain List

;; See (info "(org)Plain Lists")
(defun t-plain-list (plain-list contents info)
  "Transcode a PLAIN-LIST element from Org to HTML.
CONTENTS is the list text (nil becomes \"\").  INFO is the info plist.

Return an <ol>, <ul>, or <dl> element as a string.  Accept `#+attr__:'
and `#+attr_html:' for custom attributes; only named lists get an
automatic id.  Signal `org-w3ctr-error' on an unknown list type."
  (declare (ftype (function (t (or null string) list) string))
           (important-return-value t))
  (let* ((type (pcase (org-element-property :type plain-list)
                 ('ordered "ol") ('unordered "ul") ('descriptive "dl")
                 (other (t-error "Unknown HTML list type: %s" other))))
         (attributes (t--element-attrs plain-list info t)))
    (format "<%s%s>\n%s</%s>" type attributes (or contents "") type)))

;;;; Quote Block

;; See (info "(org)Paragraphs")
(defun t-quote-block (quote-block contents info)
  "Transcode a QUOTE-BLOCK element from Org to HTML.
CONTENTS is the block text (nil becomes \"\").  INFO is the info plist.

Return a <blockquote> element as a string.  Accept `#+attr__:' and
`#+attr_html:' for custom attributes; only named blocks get an
automatic id.  Captions are dropped."
  (declare (ftype (function (t (or null string) list) string))
           (important-return-value t))
  (format "<blockquote%s>%s</blockquote>"
          (t--element-attrs quote-block info t)
          (t--prepend-newline contents)))

;;;; Special Block

;; See (info "(org)Blocks") and (info "(org)HTML doctypes")
;; `org-w3ctr-special-block' dispatches types listed in
;; `:html-special-block-alist' to either their `:handler' function or
;; `org-w3ctr--special-block-custom'; all others go to
;; `org-w3ctr--special-block-builtin' (HTML5 elements and <div> fallbacks).
;; <head> assets for used registered blocks are injected by
;; `org-w3ctr--build-head' via `:html-special-block-head-function'.

;; Options:
;; - :html-special-block-alist (`org-w3ctr-special-block-alist')
;; - :html-special-block-head-function
;;   (`org-w3ctr-special-block-head-function')

(defconst t-html5-elements
  '("article" "aside" "audio" "canvas" "details" "figcaption"
    "figure" "footer" "header" "menu" "meter" "nav" "output"
    "progress" "section" "summary" "video")
  "Special block types exported as the HTML element of the same name.
Copied from `org-html-html5-elements' for compatibility; matched
case-sensitively.")

(defun t--special-block-builtin (special-block contents info)
  "Transcode SPECIAL-BLOCK as an HTML5 element or a <div>.
CONTENTS is the block text (nil becomes \"\").  INFO is the info plist.

Return the formatted element string.  A type in
`org-w3ctr-html5-elements' becomes that element; any other type
becomes a <div> with the type as its class.  With `#+attr__:' or
`#+attr_html:' (even when empty), drop that default class and let the
user control attributes.  Only named blocks get an automatic id.
A `:self-link t' parameter prepends a link to the block."
  (declare (ftype (function (t (or null string) list) string))
           (important-return-value t))
  (let* ((type (org-element-property :type special-block))
         (html5 (member type t-html5-elements))
         (tag (if html5 type "div"))
         (attrs (if (or html5 (org-element-property :attr__ special-block)
                        (org-element-property :attr_html special-block))
                    (t--parse-element-attrs special-block)
                  (list (cons "class" type))))
         (link (t--block-self-link special-block info (concat type " block") t)))
    (format "<%s%s>%s</%s>" tag
            (t--format-ir-attrs attrs special-block info t)
            (t--prepend-newline (concat link contents)) tag)))

(defun t--special-block-validate-entry (entry)
  "Validate special block ENTRY and return its name.
ENTRY is a (NAME . PLIST) pair from `org-w3ctr-special-block-alist'.
Signal `org-w3ctr-error' if its name, keys, or values are invalid."
  (declare (ftype (function (t) string)))
  (unless (and (consp entry)
               (stringp (car entry))
               (not (string-empty-p (car entry)))
               (plistp (cdr entry)))
    (t-error "Malformed special block registry entry: %S" entry))
  (let* ((name (car entry))
         (val (cdr entry))
         (handler (plist-get val :handler)))
    (let ((tail val))
      (while tail
        (when (plist-member (cddr tail) (car tail))
          (t-error "Duplicate key %S for special block %s" (car tail) name))
        (setq tail (cddr tail))))
    (when (and handler (not (functionp handler)))
      (t-error "Invalid :handler for %s: %S" name handler))
    (if handler
        (when (or (t--nw-p (plist-get val :template))
                  (plist-get val :transform))
          (t-error
           ":handler cannot be combined with :template or :transform for %s"
           name))
      (unless (t--custom-element-name-p name)
        (t-error "Invalid custom element name: %s" name))
      (when-let* ((xform (plist-get val :transform)))
        (unless (functionp xform)
          (t-error "Invalid :transform for %s: %S" name xform))))
    (dolist (key '(:template :style :script))
      (when-let* ((v (plist-get val key)))
        (unless (stringp v)
          (t-error "Invalid %s for %s: %S" key name v))))
    (dolist (key '(:css :src))
      (when-let* ((v (plist-get val key)))
        (unless (or (stringp v)
                    (and (proper-list-p v)
                         (seq-every-p #'stringp v)))
          (t-error "Invalid %s for %s: %S" key name v))))
    name))

(defun t--special-block-validate-registry (registry &optional info)
  "Signal `org-w3ctr-error' if REGISTRY is malformed.
REGISTRY is the value of `:html-special-block-alist': a proper list of
entries with distinct names, each checked by
`org-w3ctr--special-block-validate-entry'.
When optional INFO is non-nil, cache REGISTRY as validated in INFO so
repeated checks of the same object are skipped.  Return nil when
REGISTRY is well-formed."
  (declare (ftype (function (t &optional list) null)))
  (unless (and info
               (eq registry
                   (t--pget info :html-special-block-registry-checked)))
    (unless (proper-list-p registry)
      (t-error "Malformed special block registry: %S" registry))
    (let (seen)
      (dolist (entry registry)
        (let ((name (t--special-block-validate-entry entry)))
          (when (member name seen)
            (t-error "Duplicate special block entry: %s" name))
          (push name seen))))
    (when info
      (t--pput info :html-special-block-registry-checked registry)
      nil)))

(defun t--special-block-custom (special-block contents info spec)
  "Transcode SPECIAL-BLOCK as the custom element named by its type.
CONTENTS is the rendered child HTML (nil becomes \"\").
SPEC is the validated (NAME . PLIST) entry from
`:html-special-block-alist'.

Return the formatted custom element string.  When SPEC has a
`:transform' function, use its return value as the body.  It receives
CONTENTS as a string, the parameter text from the opening line (or nil),
and the export plist INFO.  Signal `org-w3ctr-error' if it returns
anything other than a string.

A non-blank `:template' supplies trusted HTML (such as a Declarative
Shadow DOM <template>).  Normalize its ending to a single newline and
insert it before the body.  Only named blocks get an automatic id."
  (declare (ftype (function (t (or null string) list list) string))
           (important-return-value t))
  (let* ((type (org-element-property :type special-block))
         (plist (cdr spec))
         (link (t--block-self-link special-block info (concat type " block") t))
         (body (or contents ""))
         (xform (plist-get plist :transform))
         (body (if (not xform) body
                 (let ((out (funcall xform body
                                     (org-element-property
                                      :parameters special-block)
                                     info)))
                   (unless (stringp out)
                     (t-error ":transform for %s must return a string, got %S"
                              type out))
                   out)))
         (template (plist-get plist :template))
         (tpl (and (t--nw-p template)
                   (org-element-normalize-string template))))
    (format "<%s%s>%s</%s>" type
            (t--element-attrs special-block info t)
            (t--prepend-newline (concat tpl link body))
            type)))

(defun t-special-block (special-block contents info)
  "Transcode a SPECIAL-BLOCK element from Org to HTML.
CONTENTS holds the rendered child HTML, or nil for an empty block.
INFO supplies the special block registry.

Return the formatted HTML string.  Types registered in
`:html-special-block-alist' either delegate to their `:handler'
function or export as custom elements of the same name; others in
`org-w3ctr-html5-elements' keep their HTML5 tag name, and the rest
become a <div class=\"TYPE\"> (with user attributes replacing the
default class).  Only named blocks get an automatic id; captions are
dropped.  Signal `org-w3ctr-error' on a malformed registry or invalid
handler return value.  Built-in and custom elements accept the opening
line parameter `:self-link t' or `:self-link nil' (default).  A handler
receives the original parameters and controls its own self-links."
  (declare (ftype (function (t (or null string) list) string))
           (important-return-value t))
  (let ((type (org-element-property :type special-block))
        (registry (t--pget info :html-special-block-alist)))
    (t--special-block-validate-registry registry info)
    (if-let* ((spec (assoc type registry)))
        (if-let* ((handler (plist-get (cdr spec) :handler)))
            (let ((out (funcall handler
                                (t--element-attrs special-block info t)
                                (or contents "")
                                (org-element-property
                                 :parameters special-block)
                                info)))
              (unless (stringp out)
                (t-error "Special block handler for %s must return a string, got %S"
                         type out))
              out)
          (t--special-block-custom special-block contents info spec))
      (t--special-block-builtin special-block contents info))))

(defun t--special-block-used-elements (info)
  "Return the registry entries for special blocks used in INFO.

Scan the body and referenced footnote definitions for exported special
blocks, and return the matching (NAME . PLIST) entries of
`:html-special-block-alist' in registry order, without duplicates.
Registry order keeps the result stable when blocks move in the
document.  Signal `org-w3ctr-error' if the registry is malformed."
  (declare (ftype (function (list) list))
           (important-return-value t))
  (when-let* ((registry (t--pget info :html-special-block-alist)))
    (t--special-block-validate-registry registry info)
    (let (used)
      (dolist (data (t--document-body-roots info))
        (org-element-map data 'special-block
          (lambda (block) (push (org-element-property :type block) used) nil)
          info nil 'footnote-definition))
      (seq-filter (lambda (entry) (member (car entry) used))
                  registry))))

(defun t--special-block-head-entry (entry seen)
  "Generate <head> markup for one special block registry ENTRY.
ENTRY is (NAME . PLIST).  SEEN is a list of `:src' URL strings and
\(:css . URL) pairs already emitted.  `:css' and `:src' may each be a
URL string or a list of URL strings.  Return (MARKUP . SEEN) where
MARKUP is the generated string (possibly empty) and SEEN is the
updated seen-list."
  (declare (ftype (function (cons list) cons))
           (pure t) (important-return-value t))
  (let ((plist (cdr entry))
        (parts nil))
    (let ((css (plist-get plist :css)))
      (dolist (url (if (stringp css) (list css) css))
        (when-let* (((t--nw-p url))
                    (key (cons :css url))
                    ((not (member key seen))))
          (push key seen)
          (push (format "<link rel=\"stylesheet\" href=\"%s\">\n"
                        (t--encode-plain-text* url))
                parts))))
    (when-let* ((style (plist-get plist :style))
                ((t--nw-p style)))
      (push (format "<style>\n%s</style>\n"
                    (org-element-normalize-string style))
            parts))
    (let ((src (plist-get plist :src)))
      (dolist (url (if (stringp src) (list src) src))
        (when-let* (((t--nw-p url))
                    ((not (member url seen))))
          (push url seen)
          (push (format "<script type=\"module\" src=\"%s\"></script>\n"
                        (t--encode-plain-text* url))
                parts))))
    (when-let* ((js (plist-get plist :script))
                ((t--nw-p js)))
      (push (format "<script type=\"module\">\n%s</script>\n"
                    (org-element-normalize-string js))
            parts))
    (cons (apply #'concat (nreverse parts)) seen)))

(defun t-special-block-head-default-function (specs _info)
  "Return <head> assets for the special-block entries in SPECS.

SPECS and INFO are as for `org-w3ctr-special-block-head-function'.
For each entry, `:css' (a URL or list of URLs) becomes
<link rel=\"stylesheet\" href=...>, `:style' an inline <style>,
`:src' (a URL or list of URLs) <script type=\"module\" src=...>, and
`:script' an inline module script.  Deduplicate stylesheet URLs and
module URLs separately.  Supply trusted CSS and JavaScript for
`:style' and `:script'.  Return nil when nothing is produced."
  (declare (ftype (function (list t) (or null string)))
           (pure t) (important-return-value t))
  (let ((seen nil)
        (parts nil))
    (dolist (entry specs)
      (let ((result (t--special-block-head-entry entry seen)))
        (setq seen (cdr result))
        (push (car result) parts)))
    (t--nw-p (apply #'concat (nreverse parts)))))

(defun t--special-block-head (info)
  "Return the <head> contents for the special blocks used in INFO.
INFO is the info plist.  Call `:html-special-block-head-function'
with the used entries, or return nil when no registered plist entry is
used.  Signal `org-w3ctr-error' if the registry is malformed or the
head function is not callable or returns neither a string nor nil."
  (declare (ftype (function (list) (or null string)))
           (important-return-value t))
  (when-let* ((specs (t--special-block-used-elements info)))
    (let ((fun (t--pget info :html-special-block-head-function)))
      (unless (functionp fun)
        (t-error "Invalid :html-special-block-head-function: %S" fun))
      (let ((out (funcall fun specs info)))
        (unless (string-or-null-p out)
          (t-error "Special block head function returned a non-string: %S" out))
        out))))

;;;; Table

(defun t--table-cell-cookie-alignment (cell)
  "Return the alignment specified by CELL's cookie, or nil.
Recognize <l>, <c>, and <r> with an optional decimal width."
  (declare (ftype (function (t) symbol))
           (important-return-value t))
  (pcase (org-element-contents cell)
    (`(,(and (pred stringp) value))
     (let ((case-fold-search nil))
       (when (string-match-p "\\`<[lrc][0-9]*>\\'" value)
         (pcase (aref value 1)
           (?l 'left) (?c 'center) (?r 'right)))))))

(defun t--table-column-alignments (table info)
  "Return a hash table of explicit column alignments for TABLE.
INFO is the export plist.  Keys are zero-based column indices and
values are `left', `center', or `right'.  The last alignment cookie
in each column wins.  Width-only cookies leave the alignment alone."
  (declare (ftype (function (t list) hash-table))
           (important-return-value t))
  (let ((alignments (make-hash-table :test #'eql))
        (case-fold-search nil))
    (save-match-data
      (dolist (row (org-element-contents table) alignments)
        (when (org-export-table-row-is-special-p row info)
          (let ((column 0))
            (dolist (cell (org-element-contents row))
              (when-let* ((align (t--table-cell-cookie-alignment cell)))
                (puthash column align alignments))
              (setq column (1+ column)))))))))

(defun t--table-cell-align (cell info)
  "Return the explicit alignment for CELL's column, or nil so CSS decides.
Collect the alignments once per table when INFO holds the export state."
  (declare (ftype (function (t list) symbol))
           (important-return-value t))
  (let* ((table (org-export-get-parent-table cell))
         (cache (and info
                     (or (t--pget info :html-table-align-cache)
                         (t--pput info :html-table-align-cache
                                  (make-hash-table :test #'eq)))))
         (alignments (if cache
                         (or (gethash table cache)
                             (puthash table (t--table-column-alignments table info)
                                      cache))
                       (t--table-column-alignments table info))))
    (unless (hash-table-empty-p alignments)
      (let* ((cells (org-element-contents (org-element-parent cell)))
             (column (- (length cells) (length (memq cell cells)))))
        (gethash column alignments)))))

(defun t--table-widest-row-data-cells (table info)
  "Return the data cells of TABLE's widest exportable row, or nil.
INFO is the info plist.  Skip rule rows, special rows and the
special marker column.  Prefer the first row when widths are equal."
  (declare (ftype (function (t list) list))
           (important-return-value t))
  (let ((width 0) widest)
    (org-element-map table 'table-row
      (lambda (row)
        (let* ((cells (org-element-contents row))
               (n (length cells)))
          (when (and (> n width) (not (org-export-table-row-is-special-p row info)))
            (setq widest cells width n)))
        nil)
      info nil 'table-row)
    (if (org-export-table-has-special-column-p table) (cdr widest) widest)))

(defun t--table-column-specs (table info)
  "Return the <colgroup> markup describing TABLE's column groups.
INFO is the info plist.

Each column group is emitted as a single <colgroup span=\"N\">
element.  <col> children are omitted: alignment lives on the cells,
and no other per-column attribute is expressible in Org."
  (declare (ftype (function (t list) string))
           (important-return-value t))
  (let ((n 0) out)
    (dolist (cell (t--table-widest-row-data-cells table info))
      (setq n (1+ n))
      (when (org-export-table-cell-ends-colgroup-p cell info)
        (push (format "\n<colgroup span=\"%d\"></colgroup>" n) out)
        (setq n 0)))
    (mapconcat #'identity (nreverse out) "")))

(defun t--table.el-table (table _info)
  "Format a table.el TABLE into HTML, or return nil.
INFO is the info plist.

Return nil when TABLE is not a `table.el' table; otherwise delegate
rendering to the autoloaded `table-generate-source'."
  (declare (ftype (function (t list) (or null string)))
           (important-return-value t))
  (when (eq (org-element-property :type table) 'table.el)
    (let ((outbuf (generate-new-buffer " *org-export-table*")))
      (unwind-protect
          (progn
            (with-temp-buffer
              (insert (org-element-property :value table))
              (goto-char (point-min))
              (re-search-forward "^[ \t]*|[^|]" nil t)
              (table-generate-source 'html outbuf))
            (with-current-buffer outbuf
              (org-trim (buffer-string))))
        (kill-buffer outbuf)))))

(defun t-table-cell (table-cell contents info)
  "Transcode a TABLE-CELL element from Org to HTML.
CONTENTS is the cell text (or nil).  INFO is the info plist.

Return a <th> or <td> element as a string.  Empty or whitespace-only
cells become &#xa0;.  Header-row cells use <th scope=\"col\">; other
cells use <td>.  An explicit alignment cookie adds an inline style."
  (declare (ftype (function (t (or null string) list) string))
           (important-return-value t))
  (let* ((row (org-element-parent table-cell))
         (table (org-export-get-parent-table table-cell))
         (align (t--table-cell-align table-cell info))
         (attrs (if align (format " style=\"text-align:%s\"" align) ""))
         (contents (if (t--nw-p contents) contents "&#xa0;")))
    (if (and (org-export-table-has-header-p table info)
             (eql 1 (org-export-table-row-group row info)))
        (format "\n<th scope=\"col\"%s>%s</th>" attrs contents)
      (format "\n<td%s>%s</td>" attrs contents))))

(defun t-table-row (table-row contents info)
  "Transcode a TABLE-ROW element from Org to HTML.
CONTENTS is the transcoded cells.  INFO is the info plist.

Return nil for rule rows.  For standard rows, return a <tr> element
wrapped with <thead>/</thead> or <tbody>/</tbody> at row-group
boundaries."
  (declare (ftype (function (t (or null string) list) (or null string)))
           (important-return-value t))
  ;; Rules are ignored since table separators are deduced from the
  ;; borders of the current row.
  (when (eq (org-element-property :type table-row) 'standard)
    (let* ((group (org-export-table-row-group table-row info))
           (start (org-export-table-row-starts-rowgroup-p table-row info))
           (end (org-export-table-row-ends-rowgroup-p table-row info))
           (group-tags
            (if (and (eql 1 group)
                     (org-export-table-has-header-p
                      (org-export-get-parent-table table-row) info))
                '("<thead>\n" . "\n</thead>")
              '("<tbody>\n" . "\n</tbody>"))))
      (concat (and start (car group-tags))
              "<tr>" contents "\n</tr>"
              (and end (cdr group-tags))))))

(defun t-table (table contents info)
  "Transcode a TABLE element from Org to HTML.
For a standard Org table, CONTENTS holds the rendered rows or nil.
Return a <table> with an optional caption and column groups.  Use
INFO to export the caption and resolve the id.  Accept attributes from
`#+attr__:' or `#+attr_html:'.  Only named tables get an automatic id.

For a `table.el' table, return the HTML that `table-generate-source'
produces from the ASCII table in TABLE."
  (declare (ftype (function (t (or null string) list) string))
           (important-return-value t))
  (if (eq (org-element-property :type table) 'table.el)
      (t--table.el-table table info)
    (let ((caption (when-let* ((cap (org-export-get-caption table)))
                     (format "\n<caption>%s</caption>"
                             (org-export-data cap info))))
          (specs (t--table-column-specs table info)))
      (format "<table%s>%s%s%s</table>"
              (t--element-attrs table info t)
              (or caption "")
              specs
              (t--prepend-newline contents)))))

;;; Lesser elements

;;;; TOC requests

;; Adapted from `org-html-keyword', with its quirks fixed: the list
;; kinds and "headlines" match regardless of case and surrounding
;; blanks, and the depth is the number right after "headlines", not
;; the first number anywhere in the value.

(defun t--toc-list-type (value)
  "Return the element type selected by a tables or listings TOC VALUE.
Match \"tables\" (returning `table') or \"listings\" (returning
`src-block') case-insensitively, ignoring surrounding ASCII whitespace.
Return nil otherwise."
  (declare (ftype (function (string) symbol))
           (pure t) (important-return-value t))
  (let ((case-fold-search t))
    (cond ((string-match-p "\\`[ \t\n\r]*tables[ \t\n\r]*\\'" value) 'table)
          ((string-match-p "\\`[ \t\n\r]*listings[ \t\n\r]*\\'" value)
           'src-block))))

(defun t--toc-headline-request (keyword value info)
  "Return (DEPTH SCOPE) for a headline TOC at KEYWORD with VALUE and INFO.
Return nil for other TOC kinds.  Resolve an explicit target before
considering local scope."
  (declare (ftype (function (t string list) list)) (important-return-value t))
  (let ((case-fold-search t))
    (when (string-match "\\`\\s-*headlines\\>\\(?:\\s-+\\([0-9]+\\)\\)?" value)
      (list (and (match-string 1 value)
                 (string-to-number (match-string 1 value)))
            (cond
             ((string-match ":target\\s-+\\(\".+?\"\\|\\S-+\\)" value)
              (org-export-resolve-link (org-strip-quotes (match-string 1 value)) info))
             ((string-match-p "\\<local\\>" value) keyword))))))

(defun t--visible-index-entries (entries info)
  "Keep only ENTRIES outside hidden footnote content in export INFO.
Use the same entries for index rendering and index-only math."
  (declare (ftype (function (list list) list))
           (important-return-value t))
  (seq-filter (lambda (node) (t--link-destination-visible-p node info))
              entries))

;;;; LaTeX rendering

;; See (info "(org)LaTeX fragments")
;; Options:
;; - :with-latex (`org-w3ctr-with-latex')
;; - :html-math-custom-format-function
;;   (`org-w3ctr-math-custom-format-function')

(defun t-math-custom-default-format-function (frag _info)
  "Return FRAG as HTML-escaped text, preserving its TeX delimiters.
INFO is ignored."
  (declare (ftype (function (string t) string))
           (pure t) (important-return-value t))
  (t--encode-plain-text frag))

(defun t--split-latex (frag)
  "Split LaTeX FRAG into a (TEX . KIND) cons cell.

Strip outer `$$...$$' or `\\[...\\]' delimiters with KIND `display',
and outer `$...$' or `\\(...\\)' delimiters with KIND `inline'.  Any
other string (such as a `\\begin{...}' environment or a bare TeX
command) is kept as is with KIND nil."
  (declare (ftype (function (string) cons))
           (pure t) (important-return-value t))
  (let ((len (length frag)))
    (cond
     ((and (>= len 4)
           (string-prefix-p "$$" frag)
           (string-suffix-p "$$" frag))
      (cons (substring frag 2 -2) 'display))
     ((and (>= len 4)
           (string-prefix-p "\\[" frag)
           (string-suffix-p "\\]" frag))
      (cons (substring frag 2 -2) 'display))
     ((and (>= len 2)
           (string-prefix-p "$" frag)
           (string-suffix-p "$" frag)
           (not (string-prefix-p "$$" frag))
           (not (string-suffix-p "$$" frag)))
      (cons (substring frag 1 -1) 'inline))
     ((and (>= len 4)
           (string-prefix-p "\\(" frag)
           (string-suffix-p "\\)" frag))
      (cons (substring frag 2 -2) 'inline))
     (t (cons frag nil)))))

(defun t--normalize-latex (split)
  "Return TeX from SPLIT with delimiters for client-side MathJax.

SPLIT is a (TEX . KIND) pair from `org-w3ctr--split-latex'.
Wrap inline math in \\(...\\) and display math in \\=\\[...\\].
Return TEX unchanged when KIND is nil."
  (declare (ftype (function (cons) string))
           (pure t) (important-return-value t))
  (pcase split
    (`(,tex . display) (concat "\\[" tex "\\]"))
    (`(,tex . inline)  (concat "\\(" tex "\\)"))
    (`(,tex . nil)     tex)))

(defun t--latex-reference-p (frag)
  "Return non-nil if FRAG consists entirely of \\ref{LABEL} or \\eqref{LABEL}."
  (declare (ftype (function (string) t))
           (pure t) (important-return-value t))
  (let ((case-fold-search nil))
    (string-match-p
     (rx string-start
         "\\" (or "ref" "eqref")
         "{" (+ (not (any "{}\n"))) "}"
         string-end)
     frag)))

(defun t--latex-kind (split default-display)
  "Classify SPLIT from `org-w3ctr--split-latex' for rendering.
Return `inline' or `display' for non-blank delimited math, `reference'
for a bare equation reference, or nil for plain text.  DEFAULT-DISPLAY
treats other non-blank, delimiter-less input as a display environment."
  (declare (ftype (function (cons boolean) symbol))
           (pure t) (important-return-value t))
  (when (t--nw-p (car split))
    (or (cdr split)
        (and (t--latex-reference-p (car split)) 'reference)
        (and default-display 'display))))

(defun t--latex-document-entry (tex kind node)
  "Return a MathJax entry for TEX of renderable KIND at NODE.
The plist holds `:tex', the JSON flags `:display' and `:reference',
and `:line', the source line number or nil when unavailable."
  (declare (ftype (function (string symbol t) list)) (important-return-value t))
  (list :tex tex
        :display (if (eq kind 'display) t :json-false)
        :reference (if (eq kind 'reference) t :json-false)
        :line (and node (t--node-line-number
                         node (or (org-element-property :post-affiliated node)
                                  (org-element-property :begin node))))))

(defun t--latex-index-contents (roots info)
  "Return alternate titles and captions used by indexes in export INFO.
Collect ALT_TITLE values at the depth and scope of each headline TOC.
Look in ROOTS for explicit TOCs and lists of tables or source blocks."
  (declare (ftype (function (list list) list)) (important-return-value t))
  (let ((depth (t--pget info :with-toc)) requests types contents)
    (when depth (push (list (and (wholenump depth) depth) nil) requests))
    (dolist (root roots)
      (org-element-map root 'keyword
        (lambda (keyword)
          (when (equal (org-element-property :key keyword) "TOC")
            (let* ((value (or (org-element-property :value keyword) ""))
                   (type (t--toc-list-type value)))
              (if type (push type types)
                (when-let* ((request
                             (t--toc-headline-request keyword value info)))
                  (push request requests))))))
        info nil '(footnote-definition footnote-reference)))
    (dolist (request requests)
      (dolist (head (t--visible-index-entries
                     (apply #'org-export-collect-headlines info request) info))
        (when-let* ((alt (org-element-property :ALT_TITLE head)))
          (push alt contents))))
    (dolist (type (delete-dups types))
      (dolist (node (t--visible-index-entries
                     (if (eq type 'table)
                         (org-export-collect-tables info)
                       (org-export-collect-listings info))
                     info))
        (when-let* ((caption (or (org-export-get-caption node t)
                                 (org-export-get-caption node))))
          (push caption contents))))
    (nreverse contents)))

(defun t--latex-nodes (root info)
  "Return math nodes in ROOT and its visible full captions under INFO.
Traverse a headline's regular title and contents.  Its ALT_TITLE
belongs to the TOC.  Footnote bodies are separate roots."
  (declare (ftype (function (t list) list)) (important-return-value t))
  (when (consp root)
    (let ((math '(latex-fragment latex-environment))
          (captions '(table example-block src-block paragraph drawer)))
      (mapcan
       #'identity
       (org-element-map root (cons 'headline (append math captions))
         (lambda (node)
           (cond
            ((org-element-type-p node math) (list node))
            ((org-element-type-p node 'headline)
             (append (org-element-map (org-element-property :title node)
                         math #'identity info nil
                         '(footnote-definition footnote-reference))
                     (t--latex-nodes (org-element-contents node) info)))
            ((and (org-element-property :caption node)
                  (not (eq (org-element-property :type node) 'table.el))
                  (or (not (org-element-type-p node 'paragraph))
                      (t-standalone-image-p node info)))
             (org-element-map (org-export-get-caption node)
                 math #'identity info nil
                 '(footnote-definition footnote-reference)))))
         info nil '(headline footnote-definition footnote-reference))))))

(defun t--latex-document-entries (info)
  "Return (NODE ENTRY INDEX-ONLY) triples in reading order for INFO.
Collect body and referenced footnote math first.  Append math
found only in a requested index with INDEX-ONLY set to t.  Include each
source node once.  Only ENTRY is sent to MathJax."
  (declare (ftype (function (list) list)) (important-return-value t))
  (let* ((roots (t--document-body-roots info))
         (seen (make-hash-table :test #'eq))
         entries)
    (dolist (index-only '(nil t))
      (dolist (root (if index-only (t--latex-index-contents roots info) roots))
        (dolist (node (t--latex-nodes root info))
          (unless (gethash node seen)
            (puthash node t seen)
            (let* ((env (org-element-type-p node 'latex-environment))
                   (raw (or (org-element-property :value node) ""))
                   (frag (if env (org-remove-indentation raw) raw))
                   (split (t--split-latex frag)))
              (when-let* ((kind (t--latex-kind split env)))
                (push (list node (t--latex-document-entry (car split) kind node)
                            index-only)
                      entries)))))))
    (nreverse entries)))

(defun t--render-math-document (entries mode info)
  "Render the vector ENTRIES in an isolated MathJax document.
MODE selects MathML or SVG.  The TeX preamble from INFO is processed
before ENTRIES and contributes no entry to the response.
Return one HTML string per entry in order and store any non-empty
head setup in INFO's `:html-math-head'.  Signal `org-w3ctr-error'
when MathJax is unavailable, rendering fails, or the reply is malformed."
  (declare (ftype (function (vector symbol list) vector))
           (important-return-value t))
  (unless (t--jstools-available-p "mathjax")
    (t-error "Server-side MathJax is unavailable"))
  (let* ((format (if (eq mode 'svg-by-mathjax) "svg" "mathml"))
         (preamble (or (t--pget info :html-latex-preamble) ""))
         (params (list :format format :preamble preamble :entries entries))
         (count (length entries))
         (base (t--jrpc--timeout t--jstools))
         (timeout (min (* base 12) (+ base (/ count 4))))
         (out
          (condition-case err
              (t--jcall t--jstools 'renderMathDocument params timeout)
            (jsonrpc-error
             (t-error "MathJax document failed: %s"
                      (or (alist-get 'jsonrpc-error-message (cdr err))
                          (error-message-string err))))))
         (items (and (plistp out) (plist-get out :items)))
         (head (and (plistp out) (plist-get out :head))))
    (unless (and (vectorp items)
                 (= count (length items))
                 (seq-every-p #'stringp items)
                 (stringp head))
      (t-error "Invalid MathJax document response: %S" out))
    (setf (plist-get (t--jrpc--cache t--jstools) :mathjax) t)
    ;; Inline metadata rendered later must not erase the display style.
    (when (and info (not (string-empty-p head)))
      (t--pput info :html-math-head head))
    items))

(defconst t--latex-target-attribute-regexp
  (rx (+ (any " \t\r\n\f"))
      (group (+ (not (any " \t\r\n\f/=>\"'"))))
      (opt (* (any " \t\r\n\f")) "=" (* (any " \t\r\n\f"))
           (or (seq "\"" (group (* (not (any "\"")))) "\"")
               (seq "'" (group (* (not (any "'")))) "'")
               (group (+ (or (not (any " \t\r\n\f/>"))
                             (seq (+ "/") (not (any " \t\r\n\f/>")))))))))
  "Match a whole HTML attribute, including its leading whitespace.")

(defun t--latex-target-tag (tag action table)
  "Apply ACTION to the equation target on start TAG and return the tag.

`mark' assigns the MathJax id a number in TABLE and adds that number
as data-org-eqtarget.  `omit' removes the id and marker from a TOC
copy.  `finalize' removes the marker and uses TABLE to keep only the
first id for each number."
  (declare (ftype (function (string symbol (or null hash-table)) string))
           (important-return-value t))
  (let ((pos 0) id id-range marker marker-range remove-ranges)
    (while (string-match t--latex-target-attribute-regexp tag pos)
      (setq pos (match-end 0))
      (let ((value (or (match-string 2 tag)
                       (match-string 3 tag)
                       (match-string 4 tag))))
        (pcase (downcase (match-string 1 tag))
          ("id"
           (setq id value
                 id-range (cons (match-beginning 0) pos)))
          ("data-org-eqtarget"
           (setq marker value
                 marker-range (cons (match-beginning 0) pos))))))
    (pcase action
      ('mark
       (when (and id (string-prefix-p "mjx-eqn:" id) (not marker-range))
         (let ((number
                (or (gethash id table)
                    (puthash id (1+ (hash-table-count table)) table)))
               (end (cdr id-range)))
           (setq tag (concat (substring tag 0 end)
                             (format " data-org-eqtarget=\"%d\"" number)
                             (substring tag end))))))
      ('omit
       ;; A direct TOC render can supply an unmarked MathJax target.
       (when (or marker-range (and id (string-prefix-p "mjx-eqn:" id)))
         (setq remove-ranges (list marker-range id-range))))
      ('finalize
       (when marker-range
         (push marker-range remove-ranges)
         (cond ((or (null id) (and marker (gethash marker table)))
                (push id-range remove-ranges))
               (marker (puthash marker t table))))))
    ;; Remove from right to left to preserve the original offsets.
    (dolist (range (sort (delq nil remove-ranges)
                         :key #'car :reverse t)
                   tag)
      (setq tag (concat (substring tag 0 (car range))
                        (substring tag (cdr range)))))))

(defconst t--latex-markup-regexp
  (rx (or "<!--" "<![CDATA["
          (seq "<" (group alpha (* (not (any " \t\r\n\f/>"))))
               (* (or (not (any "\"'>"))
                      (seq "\"" (* (not (any "\""))) "\"")
                      (seq "'" (* (not (any "'"))) "'")))
               ">")))
  "Match a comment opener, a CDATA opener, or a complete start tag.
Group 1 holds the tag name.  A quoted attribute value may contain >.")

(defun t--skip-html-opaque (token)
  "Advance point past the literal contents of opaque HTML TOKEN.

TOKEN is a lowercased comment opener, CDATA opener, or start-tag name
matched by `org-w3ctr--latex-markup-regexp', with point right after the
match.  Do nothing for ordinary tags or self-closing opaque tags."
  (declare (ftype (function (string) t)))
  (let ((case-fold-search t))
    (pcase token
      ("<!--" (search-forward "-->" nil 'move))
      ("<![cdata[" (search-forward "]]>" nil 'move))
      ((or "script" "style" "textarea" "title" "iframe"
           "xmp" "noembed" "noframes")
       (unless (eq (char-before (1- (point))) ?/)
         (re-search-forward
          (concat "</" token "[ \t\r\n\f]*>") nil 'move))))))

(defun t--latex-equation-targets (html action &optional table)
  "Return HTML with ACTION applied to equation targets in document order.

For `mark', TABLE maps MathJax ids to numbers across the render batch.
Use `omit' for TOC copies.  For `finalize', record the marker strings
of retained ids in a fresh TABLE.  Only marked tags are finalized."
  (declare (ftype (function (string symbol &optional (or null hash-table))
                            string))
           (important-return-value t))
  (let ((case-fold-search t)
        (needle (pcase action
                  ('mark "mjx-eqn:")
                  ('omit (rx (or "mjx-eqn:" "data-org-eqtarget")))
                  (_ "data-org-eqtarget"))))
    (if (not (string-match-p needle html)) html
      (with-temp-buffer
        (insert html)
        (goto-char (point-min))
        (let ((table (or table (and (eq action 'finalize)
                                    (make-hash-table :test #'equal)))))
          (while (re-search-forward t--latex-markup-regexp nil t)
            (let* ((beg (match-beginning 0))
                   (end (point))
                   (name (match-string-no-properties 1))
                   (token (downcase
                           (or name (match-string-no-properties 0)))))
              ;; Rewrite only a start tag that may carry a target.
              (when (and name (save-excursion
                                (goto-char beg)
                                (re-search-forward needle end t)))
                (let* ((tag (buffer-substring beg end))
                       (replacement
                        (t--latex-target-tag tag action table)))
                  (unless (eq tag replacement)
                    (delete-region beg end)
                    (insert replacement))))
              ;; Skip literal contents before scanning the next tag.
              (t--skip-html-opaque token))))
        (buffer-string)))))

(defun t--latex-document-cache (info)
  "Return the rendered math keyed by source node for this export INFO.
On first use collect the body and referenced footnotes in
reading order and render them in one isolated MathJax document.
Keep the batch's id-to-number map in :html-latex-targets for finalization.
Signal `org-w3ctr-error' if index-only math produces an equation target."
  (declare (ftype (function (list) hash-table))
           (important-return-value t))
  (or (t--pget info :html-latex-cache)
      (let* ((cache (make-hash-table :test #'eq))
             (numbers (make-hash-table :test #'equal))
             (entries (t--latex-document-entries info))
             (out (when entries
                    (t--render-math-document
                     (vconcat (mapcar #'cadr entries))
                     (t--pget info :with-latex)
                     info))))
        (seq-mapn
         (pcase-lambda (`(,node ,entry ,index-only) html)
           (let ((marked (t--latex-equation-targets html 'mark numbers)))
             (when (and index-only (not (equal marked html)))
               (t-error "Equation target in index-only math%s: %s"
                        (if-let* ((line (plist-get entry :line)))
                            (format " at line %d" line) "")
                        (plist-get entry :tex)))
             (puthash node marked cache)))
         entries out)
        (when (> (hash-table-count numbers) 0)
          (t--pput info :html-latex-targets numbers))
        (t--pput info :html-latex-cache cache))))

(defvar t--metadata-info nil
  "Export INFO while rendering the default navbar, title or subtitle.
Compare by identity so a nested export still batches its own body math.")

(defun t--latex-server-output (split kind mode info node)
  "Return server-rendered HTML for SPLIT of semantic KIND under MODE.
Use NODE's cached result in the body of a document export with INFO.
Render metadata and direct calls as independent one-entry documents.
Signal `org-w3ctr-error' if metadata produces an equation target."
  (declare (ftype (function (cons symbol symbol list t) string))
           (important-return-value t))
  (let ((metadata (and info (eq info t--metadata-info))))
    (if (and node (not metadata) (t--pget info :parse-tree))
        (or (gethash node (t--latex-document-cache info))
            (t-error "Server-side LaTeX outside the document math scan: %s"
                     (org-element-property :value node)))
      (let* ((entry (t--latex-document-entry (car split) kind node))
             (html (aref (t--render-math-document (vector entry) mode info) 0)))
        (when (and metadata (not (equal html (t--latex-equation-targets html 'omit))))
          (t-error "Equation target in metadata: %s" (car split)))
        html))))

(defun t--latex-custom-output (frag info)
  "Render FRAG with the custom LaTeX formatter in INFO.
Signal `org-w3ctr-error' if the formatter is not callable or
returns anything but a string or nil."
  (declare (ftype (function (string list) (or null string)))
           (important-return-value t))
  (let ((render (t--pget info :html-math-custom-format-function)))
    (unless (functionp render)
      (t-error "Invalid :html-math-custom-format-function: %S" render))
    (let ((out (funcall render frag info)))
      (unless (string-or-null-p out)
        (t-error "Custom LaTeX renderer returned a non-string: %S" out))
      out)))

(defun t--format-latex (frag mode info &optional default-display node)
  "Format LaTeX FRAG under MODE, returning an HTML string or nil.
INFO is the info plist.  Non-nil DEFAULT-DISPLAY treats a
delimiter-less FRAG (such as an environment) as display math.  NODE
identifies FRAG in the server-side cache for body math.

MODE is `:with-latex' (nil, `verbatim', `mathjax'/t,
`mathml-by-mathjax', `svg-by-mathjax', or `custom').  Blank bodies
and delimiter-less fragments with nil DEFAULT-DISPLAY are
HTML-escaped as plain text, except for equation references in MathJax
modes.  In `custom' mode, bare equation references bypass the custom
formatter and are HTML-escaped as plain text.  Emitted math increments
`:html-math-count' in INFO.
Signal `org-w3ctr-error' on an unknown MODE, an invalid RPC result,
or a custom result that is neither a string nor nil."
  (declare (ftype (function (string t list &optional boolean t)
                            (or null string)))
           (important-return-value t))
  ;; Org handles nil and verbatim before calling the transcoder.
  (unless (memq mode '(nil verbatim))
    (unless (memq mode '(mathjax t mathml-by-mathjax svg-by-mathjax custom))
      (t-error "Unknown LaTeX mode: %S" mode))
    (if-let* ((split (t--split-latex frag))
              (kind (t--latex-kind split default-display))
              (_ (not (and (eq mode 'custom) (eq kind 'reference)))))
        (let ((out (pcase mode
                     ('custom (t--latex-custom-output frag info))
                     ((or 'mathjax 't)
                      (t--encode-plain-text (t--normalize-latex split)))
                     (_ (t--latex-server-output split kind mode info node)))))
          (when (and info (or (not (eq mode 'custom)) (t--nw-p out)))
            (t--pput info :html-math-count
                     (1+ (or (t--pget info :html-math-count) 0))))
          out)
      (t--encode-plain-text frag))))

;; Suppose \label{energy} names equation (1).  With server-side MathJax,
;; a reference in ordinary text links to the equation.
;;   See \eqref{energy}.
;;   See <a href="#mjx-eqn%3Aenergy">(1)</a>.
;;
;; Inside an Org link or a TOC entry, keep the number but remove its
;; link so the outer anchor is the only one.
;;   [[https://example.org][See \eqref{energy}]]
;;   <a href="https://example.org">See (1)</a>
;;
;; Client-side MathJax runs after export and can still create a nested
;; link when the browser typesets the TeX.
(defun t--latex-strip-links (html mode bare)
  "Remove navigation links from server-rendered math HTML in MODE.
Non-nil BARE means HTML is a standalone equation reference.  Preserve
the displayed number and any SVG glyph references."
  (declare (ftype (function (string symbol t) string)) (important-return-value t))
  (if bare
      (replace-regexp-in-string "\\`<a [^>]+>\\(.*\\)</a>\\'" "\\1" html t)
    (let ((case-fold-search t))
      (pcase mode
        ('svg-by-mathjax
         (replace-regexp-in-string
          (rx (or (seq "<a"
                       (or ">"
                           (seq (any " \t\r\n\f/")
                                (* (or (not (any "\"'>"))
                                       (seq "\"" (* (not (any "\""))) "\"")
                                       (seq "'" (* (not (any "'"))) "'")))
                                ">")))
                  (seq "</a" (* (any " \t\r\n\f")) ">")))
          "" html t t))
        ('mathml-by-mathjax
         (replace-regexp-in-string
          t--latex-markup-regexp
          (lambda (tag)
            (if (string-prefix-p "<!" tag) tag
              (save-match-data
                (replace-regexp-in-string
                 (rx (+ (any " \t\r\n\f")) "href"
                     (* (any " \t\r\n\f")) "=" (* (any " \t\r\n\f"))
                     (or (seq "\"" (* (not (any "\""))) "\"")
                         (seq "'" (* (not (any "'"))) "'")))
                 "" tag t t))))
          html t t))))))

(defun t--render-latex-fragment (fragment info &optional toc)
  "Render FRAGMENT under INFO, stripping server math links inside links.
Non-nil TOC renders a copy inside a TOC anchor and omits equation IDs."
  (declare (ftype (function (t list &optional boolean) (or null string)))
           (important-return-value t))
  (let* ((value (or (org-element-property :value fragment) ""))
         (mode (t--pget info :with-latex))
         (html (t--format-latex value mode info nil fragment)))
    (if (and html (memq mode '(mathml-by-mathjax svg-by-mathjax))
             (or toc (org-element-lineage fragment '(link))))
        (let ((bare (t--latex-reference-p value)))
          (t--latex-strip-links
           (if (and toc (not bare)) (t--latex-equation-targets html 'omit) html)
           mode bare))
      html)))

;;;; TOC entry backend

;; The TOC-entry swap below leans on ox.el internals.  Re-check them
;; when Org changes version; the drift test
;; `org-w3ctr--toc-entry-channel-assumptions' guards the cheap ones.
;;
;;   * `:back-end', `:translate-alist' and `:exported-data' are the
;;     channel slots `org-export--annotate-info' fills and that
;;     `org-export-data', `org-export-transcoder' and
;;     `org-export-filter-apply-functions' consume.  Swapping them in
;;     place is what `org-export-data-with-backend' does by copying.
;;   * `org-export-toc-entry-backend' returns an UNNAMED backend
;;     (`org-export-backend-name' is nil), so filters get nil as the
;;     backend name -- the same as through
;;     `org-export-data-with-backend'.
;;   * `org-export-transcoder' picks the first `assq' match, so the
;;     overrides must precede the inherited w3ctr transcoders.
;;   * `plist-put' must keep a non-empty plist's head cell (checked at
;;     load time at the top of this file), or the swap would change
;;     INFO's identity and defeat the zero-flip OINFO cache.
(defun t--toc-latex-fragment (fragment _contents info)
  "Render FRAGMENT inside a TOC link, with CONTENTS and export INFO.
For server math, omit equation targets from the heading's copy and
strip nested links so the result is valid inside the TOC anchor."
  (declare (ftype (function (t t list) (or null string))) (important-return-value t))
  (t--render-latex-fragment fragment info t))

(defconst t--toc-entry-backend
  (org-export-toc-entry-backend 'w3ctr '(latex-fragment . t--toc-latex-fragment))
  "The TOC-entry backend derived from the w3ctr backend.

It adds the math override to the link, footnote-reference, radio-target
and target overrides supplied by `org-export-toc-entry-backend'.
Built once at load time, after the w3ctr backend is registered.")

(defconst t--toc-entry-translate-alist
  (org-export-get-all-transcoders t--toc-entry-backend)
  "The full translation table of `org-w3ctr--toc-entry-backend'.

The TOC-entry overrides come first, then every w3ctr transcoder.
Immutable; built once at load time.")

(defun t--render-toc-entries (info render)
  "Call RENDER with the TOC backend active in INFO and return its result.
Restore the main backend and its exported-data cache on exit."
  (declare (ftype (function (list function) t)))
  (let ((main-backend (t--pget info :back-end))
        (main-alist (t--pget info :translate-alist))
        (main-hash (t--pget info :exported-data)))
    (t--pput info :back-end t--toc-entry-backend)
    (t--pput info :translate-alist t--toc-entry-translate-alist)
    (t--pput info :exported-data (make-hash-table :test 'eq))
    (unwind-protect
        (funcall render)
      (t--pput info :back-end main-backend)
      (t--pput info :translate-alist main-alist)
      (t--pput info :exported-data main-hash))))

(defvar t--toc-link-context nil
  "Pair (INFO . HINT) while rendering the contents of a TOC or index link.
Compare INFO by identity so a nested export has its own context.")

;;;; TOC assembly

;; Options:
;; - :html-toc-element (`org-w3ctr-toc-element')
;; - :html-toc-title (`org-w3ctr-toc-title')
;; - :html-toc-headline-format-function
;;   (`org-w3ctr-toc-headline-format-function')
;; - :html-toplevel-hlevel (`org-w3ctr-toplevel-hlevel')
;; - :with-toc (`org-export-with-toc')

(defun t--get-info-toc-element (info)
  "Return the TOC list tag from INFO as a string.

INFO is the export options plist.  The `:html-toc-element' option
is the symbol `ul' or `ol'; return its name.  Signal
`org-w3ctr-error' for any other value."
  (declare (ftype (function (list) string))
           (important-return-value t))
  (let ((tag (t--pget info :html-toc-element)))
    (pcase tag
      (`ul "ul") (`ol "ol")
      (_ (t-error "Invalid TOC list tag: %S" tag)))))

(defun t--toc-alist-to-text (toc-entries info &optional top)
  "Return the innards of a table of contents as a string.

TOC-ENTRIES is a non-empty alist of (TITLE . LEVEL) pairs in
document order, TITLE a string and LEVEL the headline's relative
level.  INFO is the export options plist; its `:html-toc-element'
chooses the list tag.  With TOP non-nil, nesting starts at level
zero; otherwise it starts one below the first entry's level.  Lists
open and close with the level changes; the result carries no
wrapper."
  (declare (ftype (function (list list &optional boolean) string))
           (important-return-value t))
  (let* ((tag (t--get-info-toc-element info))
         (open (format "\n<%s class=\"toc\">\n<li>" tag))
         (close (format "</li>\n</%s>\n" tag))
         (levels (mapcar #'cdr toc-entries))
         (base (if top 0 (1- (apply #'min levels))))
         ;; Each entry deepens or climbs from its predecessor; the
         ;; first compares against the base level.
         (deltas (seq-mapn #'- levels (cons base levels)))
         (step (pcase-lambda (`(,title . ,delta))
                 (if (> delta 0)
                     (concat (t--make-string delta open) title)
                   (concat (t--make-string (- delta) close)
                           "</li>\n<li>" title)))))
    (concat
     (mapconcat step (seq-mapn #'cons (mapcar #'car toc-entries) deltas))
     (t--make-string (- (car (last levels)) base) close))))

(defun t--build-toc (depth info &optional scope)
  "Build the innards of a table of contents.

DEPTH is the headline depth `org-export-collect-headlines' takes;
nil collects every level up to `org-export-headline-levels'.  INFO
is the export options plist.  Optional argument SCOPE is an
element that limits the collection to its own subtree; it also
shifts the nesting start, a scoped table beginning one level below
its first entry while a full one begins at level zero.  Each entry
is rendered by the `:html-toc-headline-format-function' hook.
Return the nested list as a string, or nil when no headline falls
within DEPTH.  Signal `org-w3ctr-error' for an invalid formatter or
non-string entry result.

While the entries render, the TOC-entry backend's `:back-end' and
`:translate-alist' and a fresh `:exported-data' hash are swapped
into INFO in place, so the title objects transcode against the
flattening backend yet keep INFO's identity: the OINFO cache's
`eq' check stays true and cached-key lookups keep hitting.  The
three slots are restored on the way out, error or not."
  (declare (ftype (function ((or null integer) list &optional t)
                            (or null string)))
           (important-return-value t))
  (when-let* ((hs (t--visible-index-entries
                   (org-export-collect-headlines info depth scope) info)))
    (let ((fmt (t--pget info :html-toc-headline-format-function)))
      (unless (functionp fmt)
        (t-error "Invalid :html-toc-headline-format-function: %S" fmt))
      (t--render-toc-entries
       info
       (lambda ()
         (t--toc-alist-to-text
          (mapcar (lambda (h)
                    (let ((html (funcall fmt h info)))
                      (unless (stringp html)
                        (t-error "TOC headline formatter returned %S; expected HTML string"
                                 html))
                      (cons html (org-export-get-relative-level h info))))
                  hs)
          info (not scope)))))))

(defun t--build-table-of-contents (info)
  "Build the document table of contents for export INFO.

INFO is the export options plist.  Return the <nav id=\"toc\">
block, holding a heading with the `:html-toc-title' text at the
`:html-toplevel-hlevel' level and the entries from
`org-w3ctr--build-toc', or nil when `:with-toc' is nil or no
headline falls within its depth.  A nil `:with-toc' means no
table at all, distinct from the unlimited depth
`org-w3ctr--build-toc' gives that value."
  (declare (ftype (function (list) (or null string)))
           (important-return-value t))
  (when-let* ((depth (t--pget info :with-toc))
              (toc (t--build-toc (and (wholenump depth) depth) info)))
    (let ((top-level (t--pget info :html-toplevel-hlevel))
          (title (or (t--pget info :html-toc-title) t-toc-title)))
      (unless (and (integerp top-level) (<= 2 top-level 6))
        (t-error "Invalid HTML top level: %S" top-level))
      (unless (stringp title)
        (t-error "Invalid :html-toc-title: %S" title))
      (concat
       (format "<nav id=\"%s\">\n"
               (t--register-id 'toc "toc" info))
       (format "<h%d>%s</h%d>" top-level (t--encode-plain-text title) top-level)
       toc
       "</nav>\n"))))

(defun t--list-of-elements (collect-fn info)
  "Return an HTML list of elements from COLLECT-FN and INFO, or nil.

COLLECT-FN is a function that takes INFO and returns a list of Org
elements; each must carry a caption, as
`org-export-collect-listings' and `org-export-collect-tables'
guarantee.  INFO is the export options plist.

Each list item displays the element's caption -- the short one
when it has one, else the full one -- and links to the element
when `org-w3ctr--element-id' returns an id (named-only).  Elements
without an id are rendered as plain text.  Return nil when no
visible elements remain."
  (declare (ftype (function (function list) (or null string)))
           (important-return-value t))
  (when-let* ((entries (t--visible-index-entries (funcall collect-fn info) info)))
    (t--render-toc-entries
     info
     (lambda ()
       (concat
        "<ul class=\"index\">\n"
        (mapconcat
         (lambda (entry)
           (let* ((label (t--element-id entry info t))
                  (caption (or (org-export-get-caption entry t)
                               (org-export-get-caption entry)))
                  (t--toc-link-context (and label (cons info "a short caption")))
                  (title (t--trim (org-export-data caption info))))
             (format "<li>%s</li>"
                     (if (not label) title
                       (format "<a href=\"#%s\">%s</a>"
                               (t--encode-fragment label) title)))))
         entries "\n")
        "\n</ul>")))))

(defun t--list-of-listings (info)
  "Return an HTML list of source code listings, or nil.

INFO is the export options plist.  Delegate to
`org-w3ctr--list-of-elements' over `org-export-collect-listings';
return nil when there is no listing."
  (declare (ftype (function (list) (or null string)))
           (important-return-value t))
  (t--list-of-elements #'org-export-collect-listings info))

(defun t--list-of-tables (info)
  "Return an HTML list of tables, or nil.

INFO is the export options plist.  Delegate to
`org-w3ctr--list-of-elements' over `org-export-collect-tables';
return nil when there is no table."
  (declare (ftype (function (list) (or null string)))
           (important-return-value t))
  (t--list-of-elements #'org-export-collect-tables info))

(defun t--keyword-toc (keyword value info)
  "Transcode TOC KEYWORD with VALUE using INFO.

KEYWORD is the keyword element holding VALUE; it serves as the
scope when VALUE asks for a \"local\" table.  VALUE, matched
without regard to case, determines the list to generate:
- \"tables\": a list of tables.
- \"listings\": a list of source code listings.
- \"headlines\": a table of contents, optionally followed by a
  depth number and by \":target LINK\" or \"local\" for scope.  The
  depth is the number right after \"headlines\"; a \":target\"
  takes precedence over \"local\".

INFO is the export options plist.  Return the list as a string,
or nil when VALUE selects none of the three or the list is empty."
  (declare (ftype (function (t string list) (or null string)))
           (important-return-value t))
  (pcase (t--toc-list-type value)
    ('table (t--list-of-tables info))
    ('src-block (t--list-of-listings info))
    (_ (when-let* ((request (t--toc-headline-request keyword value info)))
         (t--build-toc (car request) info (cadr request))))))

;;;; Export Block

;; https://developer.mozilla.org/en-US/docs/Glossary/Void_element
(defconst t--void-element-regexp
  (rx string-start
      (or "area" "base" "br" "col" "embed" "hr"
          "img" "input" "link" "meta" "param"
          "source" "track" "wbr")
      string-end)
  "Regexp matching HTML void elements.

Void elements cannot have child nodes and have no closing tag.  Used
to omit closing tags during HTML generation.")

(defun t--sexp2html-tag (tag)
  "Return TAG as a lowercased HTML tag name.
TAG must be a non-nil symbol whose name starts with an ASCII letter
and contains only ASCII letters, digits, dots, underscores, colons,
or hyphens.  Signal `org-w3ctr-error' for an invalid tag."
  (declare (ftype (function (t) string))
           (important-return-value t))
  (let ((name (and tag (symbolp tag) (symbol-name tag)))
        (case-fold-search nil))
    (unless (and name
                 (string-match-p
                  (rx string-start (any "a-zA-Z")
                      (* (any "a-zA-Z0-9._:-")) string-end)
                  name))
      (t-error "Invalid S-expression tag: %S" tag))
    (downcase name)))

(defun t--sexp2html-attrs (attr-ls &optional handle-id path)
  "Return the normalized HTML attribute alist for ATTR-LS.

ATTR-LS is nil or t for no attributes, or a proper list of attribute
specifications for `org-w3ctr--parse-attr-sexps'.  Signal
`org-w3ctr-error' for malformed attributes or an invalid ID.
If supplied, call HANDLE-ID with the validated ID and the element's
PATH.  Use its return value as the ID, omitting it if nil."
  (declare (ftype (function (t &optional function list) list))
           (important-return-value t))
  (cond ((booleanp attr-ls) nil)
        ((proper-list-p attr-ls)
         (let* ((attrs (t--parse-attr-sexps attr-ls))
                (entry (assoc "id" attrs)))
           (when-let* ((value (cdr entry))
                       (id (t--check-id value "id")))
             (when handle-id (setcdr entry (funcall handle-id id path))))
           attrs))
        (t (t-error "Invalid S-expression attribute list: %S" attr-ls))))

(defun t--register-sexp-ids (ids source info)
  "Register the IDs in IDS for Org node SOURCE in export INFO.
IDS maps ID strings to non-empty child paths within the form.  Intern
each path per source so a second render uses the same owner object.
Check the whole form for duplicate IDs before registering any of them."
  (declare (ftype (function (hash-table t list) t)))
  (let* ((sources (or (t--pget info :html-sexp-id-owners)
                      (t--pput info :html-sexp-id-owners
                               (make-hash-table :test #'eq))))
         (paths (or (gethash source sources)
                    (puthash source (make-hash-table :test #'equal) sources)))
         (by-id (cdr (t--reference-cache info))))
    (maphash (lambda (id path)
               (when-let* ((taken (gethash id by-id)))
                 (unless (eq taken (gethash path paths))
                   (t-error "Duplicate HTML id %S" id))))
             ids)
    (maphash (lambda (id path)
               (t--register-id (or (gethash path paths)
                                   (puthash path (cons source path) paths))
                               id info))
             ids)))

;; https://html.spec.whatwg.org/multipage/text-level-semantics.html#the-a-element
;; https://html.spec.whatwg.org/multipage/dom.html#interactive-content
(defun t--link-element-problem (tag attrs)
  "Describe why TAG with normalized ATTRS cannot occur inside a link.
Return a string identifying the element and any offending attribute,
or nil if it passes the anchor content checks."
  (declare (ftype (function (string list) (or null string)))
           (side-effect-free t) (important-return-value t))
  (let ((problem
         (cond
          ((cdr (assoc "tabindex" attrs)) " with tabindex")
          ((member tag '("a" "button" "details" "embed" "iframe" "label"
                         "select" "textarea")) "")
          ((equal tag "input")
           (let ((type (cdr (assoc "type" attrs))))
             (unless (and (stringp type) (string-equal-ignore-case type "hidden"))
               "")))
          ((and (member tag '("audio" "video" "img")) (cdr (assoc "controls" attrs)))
           " with controls")
          ((and (equal tag "img") (cdr (assoc "usemap" attrs))) " with usemap"))))
    (when problem (format "<%s>%s" tag problem))))

;; https://html.spec.whatwg.org/multipage/dom.html#phrasing-content
(defconst t--phrasing-tags
  '("a" "abbr" "audio" "b" "bdi" "bdo" "br" "button" "canvas" "cite"
    "code" "data" "datalist" "del" "dfn" "em" "embed" "i" "iframe"
    "img" "input" "ins" "kbd" "label" "map" "mark" "math" "meter"
    "noscript" "object" "output" "picture" "progress" "q" "ruby" "s"
    "samp" "script" "select" "slot" "small" "span" "strong" "sub"
    "sup" "svg" "template" "textarea" "time" "u" "var" "video" "wbr")
  "Built-in elements that always belong to HTML phrasing content.")

;; https://html.spec.whatwg.org/multipage/links.html#body-ok
(defun t--inline-data-element-p (tag attrs parents)
  "Return non-nil if TAG with normalized ATTRS is allowed in inline data.
PARENTS lists enclosing tags, nearest first, ending with the symbol
`snippet'.  Allow phrasing content and the special children of elements
such as picture, ruby and select.  This checks the inline boundary,
leaving each element's full content model to the author."
  (declare (ftype (function (string list list) t))
           (side-effect-free t) (important-return-value t))
  (let ((parent (car parents)))
    (or (member tag t--phrasing-tags)
        (t--custom-element-name-p tag)
        (pcase tag
          ("area" (member "map" parents))
          ("meta" (cdr (assoc "itemprop" attrs)))
          ("link"
           (or (cdr (assoc "itemprop" attrs))
               (and-let* ((rel (cdr (assoc "rel" attrs)))
                          ((stringp rel))
                          (words (split-string (downcase rel) "[ \t\n\r\f]+" t)))
                 (seq-every-p
                  (lambda (word)
                    (member word '("dns-prefetch" "modulepreload" "pingback"
                                   "preconnect" "prefetch" "preload" "stylesheet")))
                  words))))
          ("source" (member parent '("picture" "audio" "video")))
          ("track" (member parent '("audio" "video")))
          ((or "rp" "rt") (equal parent "ruby"))
          ("selectedcontent" (member "select" (cdr (member "button" parents))))
          ("legend" (equal parent "optgroup"))
          ((or "option" "optgroup" "hr" "div")
           ;; A select or optgroup may group its options with divs.
           (while (equal (car parents) "div") (setq parents (cdr parents)))
           (pcase (car parents)
             ("select" t)
             ("optgroup" (member tag '("option" "div")))
             ("datalist" (and (equal parent "datalist") (equal tag "option")))))))))

(defun t--sexp2html-node (node path handle-id &optional report parents)
  "Render NODE at PATH, passing its explicit ID and PATH to HANDLE-ID.
PATH lists child positions from NODE back to the root of the form.
When inside a link, call REPORT with each link content violation.
Non-nil PARENTS tracks the enclosing tags for inline HTML validation."
  (declare (ftype (function (t list function &optional (or null function) list)
                            string))
           (important-return-value t))
  (pcase node
    ('nil "")
    ((or (pred symbolp) (pred stringp) (pred numberp))
     (t--encode-plain-text (t--2str node)))
    ((pred listp)
     (unless (proper-list-p node)
       (t-error "Invalid S-expression form: %S" node))
     (let* ((tag (t--sexp2html-tag (car node)))
            (attrs (t--sexp2html-attrs (cadr node) handle-id path))
            (html-attrs (t--format-attrs attrs))
            (children (cddr node))
            (index 0))
       (when parents
         (unless (t--inline-data-element-p tag attrs parents)
           (t-error "Invalid <%s> in phrasing content.  Use #+D: or a LISP-DATA block"
                    tag))
         ;; Foreign vocabularies and template fragments have their own rules.
         (setq parents (unless (member tag '("svg" "math" "template"))
                         (cons tag parents))))
       (when report
         (when-let* ((problem (t--link-element-problem tag attrs)))
           (funcall report problem))
         ;; Template contents live in a separate document fragment.
         (when (equal tag "template") (setq report nil)))
       (if (string-match-p t--void-element-regexp tag)
           (progn
             (when children
               (t-error "Void element <%s> cannot have children: %S"
                        tag children))
             (format "<%s%s>" tag html-attrs))
         (format "<%s%s>%s</%s>" tag html-attrs
                 (mapconcat (lambda (child)
                              (prog1 (t--sexp2html-node child (cons index path)
                                                        handle-id report parents)
                                (setq index (1+ index))))
                            children)
                 tag))))
    (_ (t-error "Unsupported S-expression node: %S" node))))

(defun t--record-link-problem (link problem info &optional snippet)
  "Record the first PROBLEM in LINK's description in export INFO.
SNIPPET identifies the offending export snippet, or is nil for a
clickable image.  Defer the error until the backend emits an anchor,
since a custom protocol may consume the description without one."
  (declare (ftype (function (t string list &optional t) null)))
  (let ((errors (t--pget info :html-link-description-errors)))
    (unless (assq link errors)
      (t--pput info :html-link-description-errors
               (cons (list link snippet problem) errors))))
  nil)

(defun t--sexp2html (data &optional source info)
  "Recursively convert Lisp S-expression DATA into an HTML string.

DATA may be:
- nil: return \"\".
- A symbol, string, or number: convert via `org-w3ctr--2str' and
  escape via `org-w3ctr--encode-plain-text'.
- A proper list (TAG ATTRS . CHILDREN): TAG is validated and lowercased
  by `org-w3ctr--sexp2html-tag',
  ATTRS is nil, t, or an attribute list for `org-w3ctr--parse-attr-sexps',
  and CHILDREN are converted recursively.  For example,
  (p ((class \"foo\")) \"Hi\") becomes \"<p class=\\\"foo\\\">Hi</p>\".

For an inline export snippet, require HTML phrasing content.
Register explicit IDs by their position within SOURCE, the Org node,
when export INFO is supplied.  In TOC and index copies omit IDs.
Reject interactive elements, anchors and tabindex in linked copies.
For an ordinary link, record the first conflict for `org-w3ctr-link'
to report if it wraps the description in an anchor.
Signal `org-w3ctr-error' for conflicting IDs, an unsupported node,
an improper list, invalid TAG or ATTRS, or any child of a void element."
  (declare (ftype (function (t &optional t list) string))
           (important-return-value t))
  (let* ((copy (eq (t--pget info :back-end) t--toc-entry-backend))
         (hint (and copy (eq info (car t--toc-link-context))
                    (cdr t--toc-link-context)))
         (snippet (and (consp source) (org-element-type-p source 'export-snippet)))
         (link (and snippet (not copy) info (org-element-lineage source '(link))))
         ids problem
         (html (t--sexp2html-node
                data (list 0)
                (lambda (id path)
                  (unless ids (setq ids (make-hash-table :test #'equal)))
                  (when (gethash id ids) (t-error "Duplicate HTML id %S" id))
                  (puthash id path ids)
                  (unless copy id))
                (when (or hint link)
                  (lambda (issue)
                    (unless problem (setq problem issue))))
                (and snippet '(snippet)))))
    (when problem
      (if hint
          (t-error "Invalid %s inside a TOC link.  Use plain text in %s"
                   problem hint)
        (t--record-link-problem link problem info source)))
    (when (and ids info (not copy)) (t--register-sexp-ids ids source info))
    html))

;; `org-w3ctr--eval-lisp' backs all six Lisp-in-Org entry points:
;; EMACS-LISP/ELISP and LISP-DATA blocks, @@e:/@@d: snippets, and
;; #+E:/#+D: keywords.
(defun t--eval-lisp (element value type context &optional info)
  "Read the single Lisp form in VALUE according to TYPE and return a string.
ELEMENT is the Org element or object being exported.  VALUE is the raw
Lisp text.  TYPE is `eval' or `sexp'.  CONTEXT is the construct label
for error messages (for example, \"EMACS-LISP block\").  INFO is the
export options plist used to register IDs in structured data.

When TYPE is `eval', require `org-w3ctr-allow-eval' before reading,
evaluate the form with lexical binding, and convert the result via
`org-w3ctr--2str' without HTML escaping (nil and non-scalars become
\"\").  When TYPE is `sexp', render the form as HTML via
`org-w3ctr--sexp2html'.  A VALUE containing only Lisp whitespace and
comments returns \"\" without reading or checking
`org-w3ctr-allow-eval'; trailing non-comment text after the form
signals `org-w3ctr-error'.

Signal `org-w3ctr-error' on an unknown TYPE.  Any gate, read,
evaluation, or rendering error is re-signaled as `org-w3ctr-error'
prefixed with CONTEXT and the line number when available.  For export
blocks and keywords, report the line after any affiliated keywords.
Otherwise use ELEMENT's `:begin'.  Omit the line number for positions
outside the current buffer."
  (declare (ftype (function (t string symbol string &optional list) string))
           (important-return-value t))
  (unless (memq type '(eval sexp))
    (t-error "Unknown Lisp handling type: %S" type))
  (let ((blank-re "\\`\\(?:[ \t\r\n\f]\\|;[^\n]*\\)*\\'"))
    (if (string-match-p blank-re value) ""
      (condition-case err
          (progn
            (when (and (eq type 'eval) (not t-allow-eval))
              (t-error (concat "Lisp evaluation is disabled; "
                               "set `org-w3ctr-allow-eval' to enable it")))
            (pcase-let* ((`(,form . ,end) (read-from-string value)))
              (unless (string-match-p blank-re (substring value end))
                (t-error "Trailing content after Lisp form"))
              (pcase type
                ('eval
                 (or (t--2str (save-excursion
                                (save-restriction
                                  (eval form t))))
                     ""))
                ('sexp
                 (t--sexp2html form element info)))))
        (error
         ;; A nested `org-w3ctr-error' (from the gate, `eval', or
         ;; `org-w3ctr--sexp2html') has a clean message already; do not
         ;; re-render it with its type name and quotes, as
         ;; `error-message-string' would.
         (let ((beg (or (and (memq (org-element-type element)
                                   '(export-block keyword))
                             (org-element-property :post-affiliated element))
                        (org-element-property :begin element)))
               (msg (if (and (eq (car err) 't-error)
                             (stringp (cadr err))
                             (null (cddr err)))
                        (cadr err)
                      (error-message-string err))))
           (if-let* ((line (t--node-line-number element beg)))
               (t-error "%s at line %d: %s" context line msg)
             ;; Org parses ALT_TITLE in a separate buffer.
             (if-let* ((info)
                       ((eq info (car t--toc-link-context)))
                       (head (org-element-lineage element '(headline)))
                       ((org-element-property :ALT_TITLE head))
                       (pos (org-element-property :begin head))
                       (line (t--node-line-number head pos)))
                 (t-error "%s in ALT_TITLE of heading at line %d: %s"
                          context line msg)
               (t-error "%s: %s" context msg)))))))))

;; See (info "(org)Quoting HTML tags")
;; The parser upcases `:type' and keeps `:value' as written, list
;; indentation included (stripping common indentation would alter a JS
;; template literal or a multi-line Lisp string).

(defun t-export-block (export-block _contents info)
  "Transcode an EXPORT-BLOCK element from Org to HTML.
CONTENTS is nil.  INFO is the info plist.

Return the exported string according to the upcased `:type': HTML
passes through raw; CSS and JS/JAVASCRIPT wrap in <style> and
<script>; EMACS-LISP and ELISP evaluate a single Lisp form
\(requiring `org-w3ctr-allow-eval') and emit the result raw;
LISP-DATA renders a single S-expression as HTML; any other type
yields \"\".

A missing `:value' defaults to \"\"; attributes, names, and captions
are ignored.  Signal `org-w3ctr-error' when Lisp evaluation is
disabled or fails, or when an S-expression is malformed."
  (declare (ftype (function (t t list) string))
           (important-return-value t))
  (let* ((type (org-element-property :type export-block))
         (value (or (org-element-property :value export-block) "")))
    (pcase type
      ("HTML" value)
      ("CSS" (format "<style>%s</style>" (t--prepend-newline value)))
      ((or "JS" "JAVASCRIPT")
       (format "<script>%s</script>" (t--prepend-newline value)))
      ((or "EMACS-LISP" "ELISP")
       (t--eval-lisp export-block value 'eval "EMACS-LISP block"))
      ("LISP-DATA"
       (t--eval-lisp export-block value 'sexp "LISP-DATA block" info))
      (_ ""))))

;;;; Export Snippet

;; See (info "(org)Quoting HTML tags")
;; Org parses @@BACKEND:VALUE@@.  This exporter matches BACKEND directly,
;; independently of `org-export-snippet-translation-alist'.  Its h, e,
;; and d names mirror the #+H:, #+E:, and #+D: keywords.

(defun t-export-snippet (export-snippet _contents info)
  "Transcode an EXPORT-SNIPPET object from Org to HTML.
CONTENTS is nil.  INFO is the info plist.

Return the exported string.  The `:back-end' name is matched
case-insensitively: \"html\" and \"h\" pass through raw; \"e\"
evaluates a single Lisp form (requiring `org-w3ctr-allow-eval') and
emits the result raw.  The \"d\" backend renders one S-expression as
HTML phrasing content.  Any other back-end yields \"\".

A missing `:value' defaults to \"\".  Signal `org-w3ctr-error' when
Lisp evaluation is disabled or fails, or when an S-expression is
malformed."
  (declare (ftype (function (t t list) string))
           (important-return-value t))
  (let ((backend (org-element-property :back-end export-snippet))
        (value (or (org-element-property :value export-snippet) "")))
    (pcase (and (stringp backend) (downcase backend))
      ((or "h" "html") value)
      ("e" (t--eval-lisp export-snippet value 'eval "@@e snippet"))
      ("d" (t--eval-lisp export-snippet value 'sexp "@@d snippet" info))
      (_ ""))))

;;;; Fixed Width

;; See (info "(org)Literal Examples")
;; The block is a bare <pre>: `.example' would turn a layout block into
;; a numbered example box, so unlike ox-html no class is added.  The
;; parser removes indentation before each colon, the colon itself, and
;; at most one ordinary space after it.  The remaining leading spaces
;; and tabs are content and are preserved in the <pre>.

(defun t-fixed-width (fixed-width _contents info)
  "Transcode a FIXED-WIDTH element from Org to HTML.
CONTENTS is nil.  INFO is the info plist.

Return a bare <pre> element.  A missing `:value' yields an empty body.
Preserve blank text, adding a newline if HTML would consume its first
one.  Escape non-blank text and wrap it in newlines.  Accept `#+attr__:' and
`#+attr_html:' for custom attributes; only named blocks get an
automatic id.  Captions are dropped."
  (declare (ftype (function (t t list) string))
           (important-return-value t))
  (let ((value (or (org-element-property :value fixed-width) "")))
    (format "<pre%s>%s</pre>"
            (t--element-attrs fixed-width info t)
            (cond ((t--nw-p value)
                   (concat "\n" (t--encode-plain-text value) "\n"))
                  ((string-prefix-p "\n" value) (concat "\n" value))
                  (t value)))))

;;;; Horizontal Rule

;; See (info "(org)Horizontal Rules")

(defun t-horizontal-rule (horizontal-rule _contents info)
  "Transcode a HORIZONTAL-RULE element from Org to HTML.
CONTENTS is nil.  INFO is the info plist.

Return a void <hr> element as a string.  Accept `#+attr__:' and
`#+attr_html:' for custom attributes; only named rules get an
automatic id.  Captions are dropped."
  (declare (ftype (function (t t list) string))
           (important-return-value t))
  (format "<hr%s>" (t--element-attrs horizontal-rule info t)))

;;;; Keyword

;; See (info "(org)Quoting HTML tags") and (info "(org)Table of Contents")
;; Org parses #+KEY: VALUE.  Alongside #+HTML: and #+TOC:, this exporter
;; handles #+H:, #+E:, and #+D: as the keyword forms of its h, e, and d
;; export snippets.

(defun t-keyword (keyword _contents info)
  "Transcode a KEYWORD element from Org to HTML.
CONTENTS is nil.  INFO is the info plist.

Return a string, or nil when nothing is emitted, according to the
upcased `:key': H and HTML pass through raw; E evaluates a single
Lisp form (requiring `org-w3ctr-allow-eval') and emits the result
raw; D renders a single S-expression as HTML; TOC builds a table of
contents, tables, or listings; any other key yields nil.

A missing `:value' defaults to \"\".  Signal `org-w3ctr-error' when
Lisp evaluation is disabled or fails, or when an S-expression is
malformed."
  (declare (ftype (function (t t list) (or null string)))
           (important-return-value t))
  (let ((key (org-element-property :key keyword))
        (value (or (org-element-property :value keyword) "")))
    (pcase key
      ((or "H" "HTML") value)
      ("E" (t--eval-lisp keyword value 'eval "#+E keyword"))
      ("D" (t--eval-lisp keyword value 'sexp "#+D keyword" info))
      ("TOC" (t--keyword-toc keyword value info))
      (_ nil))))

;;;; Verse Block

;; See (info "(org)Paragraphs")
;; No `class="verse"' (ox-html hardcodes one): the W3C stylesheet
;; defines no `.verse' rule, so it would be a dead class; set
;; `#+attr__:' when a styling hook is wanted.

(defun t-verse-block (verse-block contents info)
  "Transcode a VERSE-BLOCK element from Org to HTML.
CONTENTS is the block text (nil becomes \"\").  INFO is the info plist.

Return a <p> element as a string: leading whitespace on each line
becomes &#xa0;, trailing spaces and tabs before a newline are stripped,
and each newline becomes <br>.  A literal lowercase
<br> immediately before the newline, allowing intervening spaces or
tabs, counts as that break.  Other raw HTML spellings such as <br/>
and <br /> remain in the output alongside the generated break.
Accept `#+attr__:' and `#+attr_html:' for custom attributes; only
named blocks get an automatic id.  Captions are dropped."
  (declare (ftype (function (t (or null string) list) string))
           (important-return-value t))
  (let ((case-fold-search nil))
    (format
     "<p%s>%s</p>"
     (t--element-attrs verse-block info t)
     ;; Org has already combined verse text and rendered snippets in CONTENTS.
     ;; A newline inside raw HTML is therefore treated as a verse line break.
     (t--prepend-newline
      (replace-regexp-in-string
       "^[ \t]+" (lambda (m) (t--make-string (length m) "&#xa0;"))
       ;; An explicit `\\' line break is already `<br>\n'; absorb the
       ;; `<br>' so the newline does not add a second one.
       (replace-regexp-in-string
        "\\(?:<br>\\)?[ \t]*\n" "<br>\n" (or contents "") t t)
       t t)))))

;;;; LaTeX

(defun t-latex-fragment (latex-fragment _contents info)
  "Transcode a LATEX-FRAGMENT object from Org to HTML.
CONTENTS is nil.  INFO is the info plist.

Return the fragment formatted according to `:with-latex', or nil when
that mode emits nothing.  A missing `:value' defaults to \"\".  Signal
`org-w3ctr-error' on an unknown `:with-latex' mode or an invalid
custom or RPC result."
  (declare (ftype (function (t t list) (or null string)))
           (important-return-value t))
  (t--render-latex-fragment latex-fragment info))

(defun t-latex-environment (latex-environment _contents info)
  "Transcode a LATEX-ENVIRONMENT element from Org to HTML.
CONTENTS is nil.  INFO is the info plist.

Return the environment, with common indentation removed, formatted
according to `:with-latex', or nil when that mode emits nothing.  A
missing `:value' defaults to \"\"; attributes, names, and captions are
ignored.  Signal `org-w3ctr-error' on an unknown `:with-latex' mode or
an invalid custom or RPC result."
  (declare (ftype (function (t t list) (or null string)))
           (important-return-value t))
  (t--format-latex
   (org-remove-indentation
    (or (org-element-property :value latex-environment) ""))
   (t--pget info :with-latex) info t latex-environment))

;;;; Paragraph

;; See (info "(org)Paragraphs")
;; A paragraph holding one image becomes <figure><figcaption>.  The
;; "Figure N" label is the W3C stylesheet's counter on figcaption; do not
;; compute it in Elisp.  `#+attr__' and `#+attr_html' on a standalone
;; image split by name: image attributes (`org-w3ctr--img-attr-names')
;; go to the <img>, which `org-w3ctr-link' renders, and the rest stay on
;; the <figure>.

(defun t--wrap-image (contents caption attrs)
  "Wrap CONTENTS in a <figure> element for standalone images.

CONTENTS is the image HTML.  CAPTION is the caption string (may be
empty).  ATTRS is a pre-formatted attribute string for the <figure>
tag.  Return the formatted <figure> element as a string."
  (declare (ftype (function (string string string) string))
           (pure t) (important-return-value t))
  (let ((body (t--trim contents))
        (cap (t--nw-trim caption)))
    (format "<figure%s>\n%s%s</figure>"
            attrs
            (if (string-empty-p body) "" (concat body "\n"))
            (if cap (format "<figcaption>%s</figcaption>\n" cap) ""))))

(defun t--compact-item-paragraph-p (paragraph info)
  "Return non-nil if PARAGRAPH can omit its <p> wrapper under INFO.
It must be the first element of a list item, followed by at most
one sub-list."
  (declare (ftype (function (t list) boolean)) (important-return-value t))
  (and (org-element-type-p (org-element-parent paragraph) 'item)
       (not (org-export-get-previous-element paragraph info))
       (let ((next (org-export-get-next-element paragraph info 2)))
         (or (null next)
             (and (null (cdr next))
                  (org-element-type-p (car next) 'plain-list))))))

(defun t-paragraph (paragraph contents info)
  "Transcode a PARAGRAPH element from Org to HTML.
CONTENTS is the rendered paragraph body or nil.  INFO supplies the
export settings and reference registry.

A standalone image gets a <figure> with its caption and figure
attributes.  A compact list item's first paragraph omits <p> when
alone or followed only by a sub-list; its attributes go on a <span>.
Other non-empty paragraphs use <p>.  An empty paragraph emits a <span>
with its attributes, or \"\" when all attributes are absent or omitted.
Accept attributes from `#+attr__:' and `#+attr_html:'.
Only named paragraphs get an automatic id.  Captions apply only to
standalone images."
  (declare (ftype (function (t (or null string) list) string))
           (important-return-value t))
  (if (t-standalone-image-p paragraph info)
      (let* ((caption (org-export-get-caption paragraph))
             (cap (if caption (org-export-data caption info) ""))
             (figure-attrs (cdr (t--standalone-img-attrs paragraph))))
        (t--wrap-image (or contents "") cap
                       (t--format-ir-attrs figure-attrs paragraph info t)))
    (let ((body (t--nw-trim contents))
          (attrs (t--element-attrs paragraph info t)))
      (cond
       ((null body)
        (if (string-empty-p attrs) "" (format "<span%s></span>" attrs)))
       ((t--compact-item-paragraph-p paragraph info)
        (if (string-empty-p attrs) body (format "<span%s>%s</span>" attrs body)))
       (t (format "<p%s>%s</p>" attrs body))))))

;;;; Fontify token IR

;; Highlighting engines return raw (CLASS . TEXT) tokens and never emit
;; HTML; validation, merging, and HTML escaping live in one place here.

;; Options:
;; - :html-fontify-faces (`org-w3ctr-fontify-faces')
;; - :html-fontify-extra-faces (`org-w3ctr-fontify-extra-faces')
;; - :html-fontify-lang-alist (`org-w3ctr-fontify-lang-alist')

(defun t--fontify-face-table (info)
  "Return the (FACE . SLUG) alist in force for INFO.
INFO is the info plist.

The result is INFO's `:html-fontify-extra-faces' followed by its
`:html-fontify-faces', so an extra entry shadows a default one.  Signal
`org-w3ctr-error' if either table is not a proper list or an entry is
not a (FACE . SLUG) pair, FACE being a non-boolean, non-keyword symbol
and SLUG a lowercase letter followed by lowercase letters, digits or
hyphens.  When INFO already has a fontify state, cache the validated
table there keyed by `eq' on both input lists."
  (declare (ftype (function (list) list))
           (important-return-value t))
  (let* ((state (t--pget info :html-fontify-state))
         (extra (t--pget info :html-fontify-extra-faces))
         (faces (t--pget info :html-fontify-faces))
         (cached (and state (gethash '(cache . face-table) state))))
    (if (and cached (eq (car cached) extra) (eq (cadr cached) faces))
        (nth 2 cached)
      (unless (proper-list-p extra)
        (t-error "Fontify extra faces must be a list: %S" extra))
      (unless (proper-list-p faces)
        (t-error "Fontify faces must be a list: %S" faces))
      (let ((table (append extra faces)))
        (dolist (entry table)
          (unless (and (consp entry)
                       (t--fontify-symbol-p (car entry))
                       (t--fontify-slug-p (cdr entry)))
            (t-error "Malformed fontify face entry: %S" entry)))
        (when state
          (puthash '(cache . face-table) (list extra faces table) state))
        table))))

(defun t--fontify-slugs (info)
  "Return the allowed token slugs under INFO.
INFO is the info plist.

They are the distinct slugs from `org-w3ctr--fontify-face-table'.
When INFO already has a fontify state, cache the list there keyed by
`eq' on the face table."
  (declare (ftype (function (list) list))
           (important-return-value t))
  (let* ((state (t--pget info :html-fontify-state))
         (table (t--fontify-face-table info))
         (cached (and state (gethash '(cache . slugs) state))))
    (if (and cached (eq (car cached) table))
        (cdr cached)
      (let ((slugs (delete-dups (mapcar #'cdr table))))
        (when state
          (puthash '(cache . slugs) (cons table slugs) state))
        slugs))))

(defun t--fontify-lang-entry (lang info)
  "Return the plist for LANG in INFO's `:html-fontify-lang-alist', or nil.

LANG is a language name string (or nil to validate only); INFO is the
info plist.  Validate the whole alist (caching it in INFO's fontify
state when present) and signal `org-w3ctr-error' if any (NAME . PLIST)
entry is malformed: NAME a non-blank string, PLIST passing
`org-w3ctr--fontify-plist-p', `:font-lock' a non-keyword symbol other
than t, `:shiki' nil or a non-blank string; other keys are allowed."
  (declare (ftype (function ((or null string) list) list))
           (important-return-value t))
  (let* ((state (t--pget info :html-fontify-state))
         (alist (t--pget info :html-fontify-lang-alist))
         (cached (and state (gethash '(cache . lang-alist) state))))
    (unless (and cached (eq (car cached) alist))
      (unless (proper-list-p alist)
        (t-error "Fontify language alist must be a list: %S" alist))
      (dolist (entry alist)
        (unless (and (consp entry)
                     (t--fontify-language-p (car entry))
                     (t--fontify-lang-plist-p (cdr entry)))
          (t-error "Malformed fontify language entry: %S" entry)))
      (when state
        (puthash '(cache . lang-alist) (cons alist t) state)))
    (and lang (cdr (assoc lang alist)))))

(defun t--fontify-check-tokens (tokens code engine info)
  "Return TOKENS after checking that they faithfully describe CODE.

TOKENS is the list of (CLASS . TEXT) that ENGINE, a symbol, returned
for the string CODE.  INFO is the info plist.  Each TEXT must be a
non-empty string; each CLASS nil, a slug from `org-w3ctr--fontify-slugs'
or (style . CSS) with a non-blank string CSS; and the texts must
concatenate back to CODE exactly.  Signal `org-w3ctr-error' naming
ENGINE otherwise."
  (declare (ftype (function (t string symbol list) list))
           (important-return-value t))
  (unless (proper-list-p tokens)
    (t-error "Engine %s returned a non-list: %S" engine tokens))
  (let ((slugs (t--fontify-slugs info)))
    (dolist (token tokens)
      (unless (and (consp token)
                   (stringp (cdr token))
                   (not (string-empty-p (cdr token)))
                   (let ((class (car token)))
                     (or (null class)
                         (member class slugs)
                         (and (eq (car-safe class) 'style)
                              (t--nw-p (cdr class))))))
        (t-error "Engine %s returned a malformed token: %S" engine token))))
  (unless (string= (mapconcat #'cdr tokens) code)
    (t-error "Engine %s returned tokens that do not add up to the code"
             engine))
  tokens)

(defun t--fontify-merge (tokens)
  "Return TOKENS with each run of adjacent equal classes joined.

TOKENS is a list of (CLASS . TEXT); classes are compared with
`equal'.  The texts and their order are kept, so the result still
concatenates to the same code.  TOKENS itself is not modified."
  (declare (ftype (function (list) list))
           (pure t) (important-return-value t))
  (let (out)
    (while tokens
      (let* ((first (pop tokens))
             (class (car first))
             (parts (list (cdr first))))
        (while (and tokens (equal (caar tokens) class))
          (push (cdr (pop tokens)) parts))
        (push (if (cdr parts)
                  (cons class (apply #'concat (nreverse parts)))
                first)
              out)))
    (nreverse out)))

(defun t--fontify-render (tokens)
  "Return the bare HTML for the checked TOKENS.

TOKENS is a list of (CLASS . TEXT), as accepted by
`org-w3ctr--fontify-check-tokens'.  Each TEXT is HTML-escaped.  A
slug CLASS wraps it in <span class=\"tok-SLUG\">, a (style . CSS)
CLASS in <span style=\"CSS\"> with CSS attribute-escaped; a nil
CLASS, or a TEXT that is only spaces, tabs and line breaks, leaves it
unwrapped.  The result has no wrapper element."
  (declare (ftype (function (list) string))
           (pure t) (important-return-value t))
  (mapconcat
   (lambda (token)
     (let ((class (car token))
           (escaped (t--encode-plain-text (cdr token))))
       (cond
        ((or (null class)
             (string-match-p "\\`[ \t\n\r\f]+\\'" (cdr token)))
         escaped)
        ((stringp class)
         (concat "<span class=\"tok-" class "\">" escaped "</span>"))
        (t (concat "<span style=\"" (t--encode-plain-text* (cdr class))
                   "\">" escaped "</span>")))))
   tokens))

(defun t--fontify-split-lines (tokens)
  "Split TOKENS on line breaks into a list of per-line token lists.

TOKENS is a list of (CLASS . TEXT) pairs as returned by
`org-w3ctr--fontify-merge'.  Break on LF, CRLF, and CR (including a
CR at the end of one token followed by LF at the start of the next),
keeping CLASS on every segment.  Return nil when TOKENS is nil."
  (declare (ftype (function (list) list))
           (pure t) (important-return-value t))
  (when tokens
    (let ((lines nil)
          (cur nil)
          (skip-lf nil))
      (dolist (token tokens)
        (let* ((class (car token))
               (text (cdr token))
               (len (length text))
               (start 0)
               pos)
          (when (> len 0)
            (when (and skip-lf (eq (aref text 0) ?\n))
              (setq start 1))
            (setq skip-lf nil)
            (while (setq pos (string-match-p "[\r\n]" text start))
              (when (> pos start)
                (push (cons class (substring text start pos)) cur))
              (push (nreverse cur) lines)
              (setq cur nil)
              (if (eq (aref text pos) ?\r)
                  (if (and (< (1+ pos) len) (eq (aref text (1+ pos)) ?\n))
                      (setq start (+ pos 2))
                    (setq start (1+ pos))
                    (when (= start len)
                      (setq skip-lf t)))
                (setq start (1+ pos))))
            (when (< start len)
              (push (cons class (substring text start)) cur)))))
      (push (nreverse cur) lines)
      (nreverse lines))))

(defun t--fontify-render-lines (tokens)
  "Render TOKENS into newline-separated `<span class=\"line\">' elements.
TOKENS is a list of (CLASS . TEXT) pairs."
  (declare (ftype (function (list) string))
           (pure t) (important-return-value t))
  (mapconcat (lambda (line)
               (concat "<span class=\"line\"><span class=\"line-content\">"
                       (t--fontify-render line)
                       "</span></span>"))
             (t--fontify-split-lines tokens)
             "\n"))

;;;; Fontify report

;; Each export owns an `equal' hash table in `:html-fontify-state'.
;; `org-w3ctr--pput' writes through to INFO, so clearing OINFO preserves
;; the counts.  Each call to `org-w3ctr--fontify-state' selects that
;; table for the report, including during body-only exports and direct
;; calls to `org-w3ctr-fontify-code'.

;; Key shapes:
;; - (KIND . KEY)              -> count; KIND in
;;                                `org-w3ctr--fontify-report-sections'
;; - (broken . ENGINE)         -> t; engine disabled for this export
;; - (warned . (EVENT . KEY))  -> count; deduplicates per-export warnings
;; - (cache . face-table)      -> (EXTRA FACES TABLE)
;; - (cache . slugs)           -> (TABLE . SLUGS)
;; - (cache . lang-alist)      -> (ALIST . t); validated `:html-fontify-lang-alist'

(defvar t--fontify-last-state nil
  "State most recently returned by `org-w3ctr--fontify-state', or nil.

A nested export can select its own state even if it later fails.
The outer export selects its state again when it resumes highlighting.
Empty code and code without a language leave this variable unchanged.")

(defconst t--fontify-report-sections
  '((engine . "Blocks fontified, by engine")
    (decline . "Blocks declined, by engine")
    (failure . "Engine failures")
    (unavailable . "Engines found unavailable")
    (unknown-language . "Languages no engine took")
    (missed-face . "Faces without a slug (runs)")
    (unknown-slug . "Slugs an engine sent but no table knows"))
  "Alist of (KIND . HEADING): the report's sections, in order.")

(defun t--fontify-state (info)
  "Return the fontify state of the export INFO, creating it if needed.

INFO is the info plist; it must be non-empty (otherwise signal
`org-w3ctr-error'), since a new state is stored in it under
`:html-fontify-state' and a nil plist cannot keep it.  Record the
returned state in `org-w3ctr--fontify-last-state'."
  (declare (ftype (function (list) hash-table))
           (important-return-value t))
  (unless (and info (plistp info))
    (t-error "Fontify state requires a non-empty info plist"))
  (setq t--fontify-last-state
        (or (t--pget info :html-fontify-state)
            (t--pput info :html-fontify-state (make-hash-table :test #'equal)))))

(defun t--fontify-note (state kind key)
  "Count one KIND event about KEY in STATE; return the new count.

KIND is one of the symbols of `org-w3ctr--fontify-report-sections'
or an internal marker; KEY is what the event is about: an engine, a
language, a face or a slug."
  (declare (ftype (function (hash-table symbol t) integer)))
  (let ((k (cons kind key)))
    (puthash k (1+ (gethash k state 0)) state)))

(defun t--fontify-report-text (state)
  "Return the text of the fontify report for STATE.

Each section of `org-w3ctr--fontify-report-sections' with at least
one entry lists its keys, the most frequent first; entries of other
kinds are ignored.  With no entry to show at all, say there is
nothing to report."
  (declare (ftype (function (hash-table) string))
           (important-return-value t))
  (let ((by-kind (make-hash-table :test #'eq))
        parts)
    (maphash (lambda (k n)
               (when (assq (car k) t--fontify-report-sections)
                 (push (cons (format "%s" (cdr k)) n)
                       (gethash (car k) by-kind))))
             state)
    (pcase-dolist (`(,kind . ,heading) t--fontify-report-sections)
      (when-let* ((rows (gethash kind by-kind)))
        (setq rows (sort rows (lambda (a b)
                                (if (= (cdr a) (cdr b))
                                    (string< (car a) (car b))
                                  (> (cdr a) (cdr b))))))
        (push (format "%s\n%s\n" heading
                      (mapconcat (pcase-lambda (`(,key . ,n))
                                   (format "%6d  %s" n key))
                                 rows "\n"))
              parts)))
    (if parts (mapconcat #'identity (nreverse parts) "\n")
      "Nothing to report.\n")))

(defun t--fontify-report-refresh (&optional _ignore-auto _noconfirm)
  "Refresh the current buffer with the latest fontify report.
IGNORE-AUTO and NOCONFIRM are ignored (see `revert-buffer-function')."
  (declare (ftype (function (&optional t t) null)))
  (unless t--fontify-last-state
    (user-error "No export has fontified code yet"))
  (let ((inhibit-read-only t))
    (widen)
    (erase-buffer)
    (insert (t--fontify-report-text t--fontify-last-state)))
  (goto-char (point-min))
  nil)

(defun t-show-fontify-report ()
  "Show counts for the most recently active highlighting run.

\\<special-mode-map>\
An export or a call to `org-w3ctr-fontify-code' selects its own report
when it processes code.  A nested export can leave its report active
even if it fails.  Highlighting more code in the outer export selects
the outer report again.

Show each engine's counts of highlighted and declined blocks, failures
and unavailability.  List unknown languages, unmapped faces and unknown
token slugs.  Each section lists the highest counts first.  Press
\\[revert-buffer] in the report buffer to refresh it."
  (interactive)
  (unless t--fontify-last-state
    (user-error "No export has fontified code yet"))
  (with-current-buffer (get-buffer-create "*ox-w3ctr fontify report*")
    (unless (derived-mode-p 'special-mode)
      (special-mode))
    (setq-local revert-buffer-function #'t--fontify-report-refresh)
    (t--fontify-report-refresh)
    (pop-to-buffer (current-buffer))))

;;;; Fontify stylesheet

;; `org-w3ctr-fontify-palette' is the single source of highlighting
;; colours, enforced against assets/style.css by a test.  Rules use
;; `var(--tok-SLUG)' so a block can recolour a slug locally with
;; `#+attr__: (style "--tok-k: red")'.

(defconst t--fontify-css-begin
  "/* BEGIN generated by org-w3ctr-fontify-update-stylesheet */"
  "The line that opens the generated block of the stylesheet.")

(defconst t--fontify-css-end
  "/* END generated by org-w3ctr-fontify-update-stylesheet */"
  "The line that closes the generated block of the stylesheet.")

(defun t--fontify-stylesheet (palette)
  "Return the CSS for the highlighting PALETTE, including its marker lines.

Each slug gets a --tok-SLUG property on :root and a .tok-SLUG rule
that uses it.  The property uses light-dark() to follow the page's
color scheme.

PALETTE is a non-empty proper list with entries of the form
\(SLUG :light COLOR :dark COLOR [:style STYLES]), as in
`org-w3ctr-fontify-palette'.  Each SLUG starts with a lowercase ASCII
letter followed by zero or more lowercase ASCII letters, digits or
hyphens.  Each COLOR is a lowercase hexadecimal #rrggbb string.
STYLES is a list of `bold' and `italic' symbols.

Signal `org-w3ctr-error' for an invalid PALETTE, including duplicate
slugs and unknown or repeated property keys."
  (declare (ftype (function (t) string))
           (important-return-value t))
  (t--check-fontify-palette palette)
  (let (vars rules)
    (dolist (entry palette)
      (let* ((slug (car entry))
             (plist (cdr entry))
             (lc (plist-get plist :light))
             (dc (plist-get plist :dark))
             (styles (plist-get plist :style)))
        (push (format "  --tok-%s: light-dark(%s, %s);" slug lc dc) vars)
        (push (concat (format ".tok-%s { color: var(--tok-%s);" slug slug)
                      (if (memq 'bold styles) " font-weight: 700;" "")
                      (if (memq 'italic styles) " font-style: italic;" "")
                      " }")
              rules)))
    (concat t--fontify-css-begin "\n"
            ":root {\n" (mapconcat #'identity (nreverse vars) "\n") "\n}\n"
            (mapconcat #'identity (nreverse rules) "\n") "\n"
            t--fontify-css-end "\n")))

(defun t--fontify-stylesheet-bounds ()
  "Return (BEG . END) of the generated block in the current buffer.

BEG is the start of the line `org-w3ctr--fontify-css-begin' and END
the end of the line `org-w3ctr--fontify-css-end', past its newline.
Each marker must fill its line exactly, in its own case.  Signal
`org-w3ctr-error' unless each marker appears exactly once, the
opening one first."
  (declare (ftype (function () cons))
           (important-return-value t))
  (save-excursion
    (let* ((case-fold-search nil)
           (find (lambda (line)
                   (goto-char (point-min))
                   (let ((re (concat "^" (regexp-quote line) "$")) hits)
                     (while (re-search-forward re nil t)
                       (push (match-beginning 0) hits))
                     (unless (= (length hits) 1)
                       (t-error "Expected one line %S, found %d"
                                line (length hits)))
                     (car hits))))
           (beg (funcall find t--fontify-css-begin))
           (end (funcall find t--fontify-css-end)))
      (unless (< beg end)
        (t-error "The fontify palette markers are out of order"))
      (goto-char end)
      (forward-line 1)
      (cons beg (point)))))

(defun t-fontify-update-stylesheet (&optional file)
  "Write `org-w3ctr-fontify-palette' into the stylesheet FILE.

FILE defaults to assets/style.css of this package.  The generated
CSS block between its BEGIN and END marker lines is replaced in
place, keeping the rest of FILE intact.  The file is written as
UTF-8 with LF line ends, and the CSS cache is cleared via
`org-w3ctr-clear-css'.  Return FILE."
  (interactive)
  (let ((file (or file (file-name-concat t--dir "assets" "style.css"))))
    (with-temp-buffer
      (let ((coding-system-for-read 'utf-8))
        (insert-file-contents file))
      (let ((bounds (t--fontify-stylesheet-bounds)))
        (delete-region (car bounds) (cdr bounds))
        (goto-char (car bounds))
        (insert (t--fontify-stylesheet t-fontify-palette)))
      (let ((coding-system-for-write 'utf-8-unix))
        (write-region nil nil file nil 'silent)))
    (t-clear-css)
    file))

;;;; Fontify font-lock engine

;; Fontifies code via Emacs major modes and `font-lock', inspired by
;; engrave-faces v0.3.1 (https://github.com/tecosaur/engrave-faces).

;; Options:
;; - :html-fontify-face-fallback (`org-w3ctr-fontify-face-fallback')
;; - :html-fontify-run-mode-hooks (`org-w3ctr-fontify-run-mode-hooks')
;; - :html-fontify-reuse-buffer (`org-w3ctr-fontify-reuse-buffer')

;; Bound around the mode setup, so declared special here.
(defvar treesit-auto-install-grammar)

(defvar t--font-lock-buffers nil
  "Alist of reusable font-lock buffers, keyed by (MODE . RUN-HOOKS).

Each value is a buffer initialized in MODE (with hooks run when
RUN-HOOKS is non-nil).  `org-w3ctr--font-lock-tokens' fills and reuses
it when `:html-fontify-reuse-buffer' is non-nil; call
`org-w3ctr-clear-fontify-buffers' to kill the buffers and reset.")

(defvar t--font-lock-busy nil
  "Cache keys dynamically reserved by active font-lock calls.")

(defconst t--font-lock-css-weights
  '((thin . 100) (ultralight . 200) (extralight . 200) (extra-light . 200)
    (ultra-light . 200) (light . 300) (semi-light . 350) (semilight . 350)
    (demilight . 350) (book . 380) (medium . 500) (semi-bold . 600)
    (semibold . 600) (demibold . 600) (demi-bold . 600) (demi . 600)
    (bold . 700) (extra-bold . 800) (extrabold . 800) (ultra-bold . 800)
    (ultrabold . 800) (black . 900) (heavy . 900) (ultra-heavy . 1000)
    (ultraheavy . 1000))
  "Alist of Emacs font weights to CSS `font-weight' values.

Normal weights are absent: they need no declaration.")

;; Font-lock modes and `:inherit' chains use all Emacs `face' shapes.
;; Flattening them once into symbols and plists gives slug lookup,
;; inline CSS and missed-face reporting one uniform input.
(defun t--font-lock-normalize-face (prop)
  "Return the face property PROP as a list of faces, the first winning.

PROP is what a `face' text property may hold: nil, a face name (a
symbol other than t or a keyword), an anonymous face (a property
list starting with a keyword), a (foreground-color . COLOR) or
\(background-color . COLOR) pair with a string COLOR, or a list of
those; a value written as (quote X) is unwrapped, as engrave-faces
does.  Each face in the result is a symbol or a plist.  Anything
else gives nil."
  (declare (ftype (function (t) list))
           (pure t) (important-return-value t))
  (cond
   ((null prop) nil)
   ((symbolp prop) (and (not (eq prop t)) (not (keywordp prop)) (list prop)))
   ((not (consp prop)) nil)
   ((eq (car prop) 'quote)
    (and (proper-list-p prop) (= (length prop) 2)
         (t--font-lock-normalize-face (cadr prop))))
   ;; A malformed plist must not fall through to the list case below,
   ;; which would pick faces out of its values.
   ((keywordp (car prop)) (and (plistp prop) (list prop)))
   ;; Legacy color pairs -> anonymous plists.
   ((eq (car prop) 'foreground-color)
    (and (stringp (cdr prop)) (list (list :foreground (cdr prop)))))
   ((eq (car prop) 'background-color)
    (and (stringp (cdr prop)) (list (list :background (cdr prop)))))
   ;; Flatten nested specs; fresh outer lists keep `mapcan' pure.
   ((proper-list-p prop) (mapcan #'t--font-lock-normalize-face prop))))

(defun t--font-lock-face-slug (face table inherit)
  "Return the slug that TABLE gives FACE, or nil.

FACE is a face symbol or an anonymous face (a plist), and TABLE an
alist of (FACE . SLUG).  Face aliases (see `face-alias') are followed
before consulting `:inherit'.  When INHERIT is non-nil, a face without
an entry is looked up through its `:inherit' chain, depth first, and
the first ancestor with an entry wins; each face is visited at most
once, so a cycle ends."
  (declare (ftype (function (t list t) (or null string)))
           (important-return-value t))
  (let ((todo (list face)) seen slug)
    (while (and todo (not slug))
      (let ((f (pop todo)))
        (unless (member f seen)
          (push f seen)
          (setq slug (and (symbolp f) (cdr (assq f table))))
          (unless slug
            (let ((alias (and (symbolp f) (get f 'face-alias))))
              (cond
               (alias
                (when (and (symbolp alias)
                           (not (eq alias t))
                           (not (keywordp alias)))
                  (push alias todo)))
               (inherit
                (let ((parent (cond ((consp f) (plist-get f :inherit))
                                    ((facep f) (face-attribute f :inherit)))))
                  (unless (memq parent '(nil unspecified))
                    (setq todo (append (t--font-lock-normalize-face parent)
                                       todo)))))))))))
    slug))

(defun t--font-lock-color (color)
  "Return COLOR, a color name or spec, as a \"#rrggbb\" string, or nil.

The value is the color's standard definition, from
`tty-color-standard-values', whatever the display: a batch Emacs
would otherwise round it to its terminal palette."
  (declare (ftype (function (t) (or null string)))
           (important-return-value t))
  (when-let* (((stringp color))
              ((not (string-prefix-p "unspecified" color)))
              (rgb (tty-color-standard-values (tty-color-canonicalize color))))
    (apply #'format "#%02x%02x%02x" (mapcar (lambda (c) (ash c -8)) rgb))))

(defun t--font-lock-face-attribute (faces attribute)
  "Return the first specified value of ATTRIBUTE among FACES, or nil.

FACES is a list of face symbols and plists, the first winning.
Search a face's inherited attributes before later faces, ignoring
`default' even when inherited explicitly.  An explicit nil value takes
precedence over inherited values and later faces."
  (declare (ftype (function (list symbol) t))
           (important-return-value t))
  (let ((value 'unspecified) expanded)
    (while (and faces (eq value 'unspecified))
      (let ((face (pop faces)))
        (cond
         ((eq face 'default) nil)
         ((consp face)
          (when-let* ((entry (plist-member face attribute)))
            (setq value (cadr entry)))
          (when (and (eq value 'unspecified) (not (memq face expanded)))
            (push face expanded)
            (let ((parents (t--font-lock-normalize-face
                            (plist-get face :inherit))))
              (setq faces (append (remq 'default parents) faces)))))
         ((facep face)
          (let ((direct (face-attribute face attribute nil nil)))
            (unless (and (stringp direct)
                         (string-prefix-p "unspecified" direct))
              (setq value direct)))
          (when (and (eq value 'unspecified) (not (memq face expanded)))
            (push face expanded)
            (let ((parents (t--font-lock-normalize-face
                            (face-attribute face :inherit nil nil))))
              (setq faces (append (remq 'default parents) faces))))))))
    (unless (eq value 'unspecified) value)))

(defun t--font-lock-inline-style (faces)
  "Return the CSS declarations for the merged attributes of FACES, or nil.

FACES is a list of face symbols and plists, the first winning; the
`default' face is ignored.  Colors, weight, slant, underline and
strike-through are translated; nil means none of them is set."
  (declare (ftype (function (list) (or null string)))
           (important-return-value t))
  (let* ((faces (remq 'default faces))
         (attr (lambda (a) (t--font-lock-face-attribute faces a)))
         (fg (t--font-lock-color (funcall attr :foreground)))
         (bg (t--font-lock-color (funcall attr :background)))
         (weight (cdr (assq (funcall attr :weight) t--font-lock-css-weights)))
         (italic (memq (funcall attr :slant) '(italic oblique)))
         (lines (delq nil (list (and (funcall attr :underline) "underline")
                                (and (funcall attr :strike-through)
                                     "line-through"))))
         (decls (delq nil
                      (list (and fg (format "color: %s;" fg))
                            (and bg (format "background-color: %s;" bg))
                            (and weight (format "font-weight: %d;" weight))
                            (and italic "font-style: italic;")
                            (and lines (format "text-decoration: %s;"
                                               (string-join lines " ")))))))
    (and decls (string-join decls " "))))

(defun t--font-lock-face-class (prop table fallback)
  "Return the token CLASS for the face property PROP.

TABLE is the (FACE . SLUG) alist and FALLBACK one of `inherit',
`inline' or `none' (see `org-w3ctr-fontify-face-fallback').  The
faces of PROP are tried in order, each through
`org-w3ctr--font-lock-face-slug', following `:inherit' unless
FALLBACK is `none'; the first slug found is the CLASS.  If none is
found, the `inline' FALLBACK gives (style . CSS) from
`org-w3ctr--font-lock-inline-style', and the others nil."
  (declare (ftype (function (t list symbol) t))
           (important-return-value t))
  (let ((faces (t--font-lock-normalize-face prop)))
    (or (seq-some (lambda (f)
                    (t--font-lock-face-slug f table (not (eq fallback 'none))))
                  faces)
        (and (eq fallback 'inline)
             (when-let* ((css (t--font-lock-inline-style faces)))
               (cons 'style css))))))

(defun t--font-lock-collect (table fallback &optional state)
  "Return the current buffer's text as a list of (CLASS . TEXT) tokens.

The buffer must already be fontified (see `font-lock-ensure').  Start
a new token at each change in the `face' text property.  Resolve its
class with `org-w3ctr--font-lock-face-class' using TABLE and FALLBACK.
If STATE is non-nil and a run has no slug, count each face in that run
except `default' as a `missed-face' event in STATE.  Preserve point."
  (declare (ftype (function (list symbol &optional (or null hash-table))
                            list))
           (important-return-value t))
  (save-excursion
    (goto-char (point-min))
    (let (tokens)
      (while (not (eobp))
        (let* ((next (next-single-property-change
                      (point) 'face nil (point-max)))
               (text (buffer-substring-no-properties (point) next))
               (prop (get-text-property (point) 'face))
               (class (t--font-lock-face-class prop table fallback)))
          (when (and state (not (stringp class)))
            (dolist (face (t--font-lock-normalize-face prop))
              (unless (eq face 'default)
                (t--fontify-note state 'missed-face
                                 (if (symbolp face) face "(anonymous face)")))))
          (push (cons class text) tokens)
          (goto-char next)))
      (nreverse tokens))))

(defun t--font-lock-lang-mode (lang info)
  "Return the major mode the `font-lock' engine uses for LANG, or nil.

LANG is a language name as a string, and INFO the info plist.  The
entry for LANG in INFO's `:html-fontify-lang-alist' (see
`org-w3ctr--fontify-lang-entry') decides when it has a `:font-lock'
key (a nil value meaning no mode); otherwise `org-src-get-lang-mode'
does.  Reject symbols that are not callable with zero arguments, as
well as minor modes."
  (declare (ftype (function (string list) symbol))
           (important-return-value t))
  (let* ((entry (t--fontify-lang-entry lang info))
         (mode (if (plist-member entry :font-lock)
                   (plist-get entry :font-lock)
                 (org-src-get-lang-mode lang))))
    (and mode
         (symbolp mode)
         (functionp mode)
         (not (memq mode minor-mode-list))
         (not (boundp mode))
         (not (get mode 'variable-documentation))
         (eql (car (func-arity mode)) 0)
         mode)))

(defun t--font-lock-mode-init (mode run-hooks)
  "Enable MODE in the current buffer and return non-nil if usable.

When RUN-HOOKS is non-nil, run MODE's hooks; otherwise delay them.
Disable undo in the buffer.  Return nil when MODE is a tree-sitter
mode that attached no parser or signaled a missing-grammar error."
  (declare (ftype (function (symbol t) boolean))
           (important-return-value t))
  (let* ((ts-mode-p
          (lambda (sym)
            (and (symbolp sym)
                 (or (string-suffix-p "-ts-mode" (symbol-name sym))
                     (and (fboundp sym)
                          (let ((def (symbol-function sym)))
                            (and (symbolp def)
                                 (string-suffix-p "-ts-mode"
                                                  (symbol-name def)))))))))
         (ok (condition-case err
                 (progn
                   (if run-hooks
                       (funcall mode)
                     (delay-mode-hooks (funcall mode)))
                   t)
               (error
                (if (and (or (funcall ts-mode-p mode)
                             (funcall ts-mode-p major-mode))
                         (not (and (fboundp 'treesit-parser-list)
                                   (treesit-parser-list)))
                         (let ((case-fold-search t))
                           (string-match-p "tree-sitter"
                                           (error-message-string err))))
                    nil
                  (signal err))))))
    (buffer-disable-undo)
    (and ok
         (not (and (or (funcall ts-mode-p mode)
                       (funcall ts-mode-p major-mode))
                   (not (and (fboundp 'treesit-parser-list)
                             (treesit-parser-list))))))))

(defun t--font-lock-buffer (mode run-hooks)
  "Return a reusable buffer initialized in MODE, or nil to decline.

RUN-HOOKS selects whether MODE's hooks run.  The buffer is cached in
`org-w3ctr--font-lock-buffers'; a killed buffer is recreated, and a
buffer whose initialization fails or declines is killed immediately
without being cached."
  (declare (ftype (function (symbol t) (or null buffer)))
           (important-return-value t))
  (let* ((key (cons mode (and run-hooks t)))
         (entry (assoc key t--font-lock-buffers))
         (cached (cdr entry)))
    (if (buffer-live-p cached)
        cached
      (let ((new (generate-new-buffer
                  (format " *org-w3ctr-font-lock-%s*" mode) t))
            ok)
        (unwind-protect
            (with-current-buffer new
              (setq ok (t--font-lock-mode-init mode run-hooks)))
          (unless ok (kill-buffer new)))
        (when ok
          (if entry
              (setcdr entry new)
            (push (cons key new) t--font-lock-buffers))
          new)))))

(defun t--font-lock-in-buffer (mode run-hooks reuse fn)
  "Call FN in a clean buffer initialized with MODE, or return `:decline'.

RUN-HOOKS selects whether MODE's hooks run.  When REUSE is non-nil,
use the cached buffer from `org-w3ctr--font-lock-buffer' and wipe its
contents before and after calling FN.  Use a fresh temporary buffer
when reuse is disabled or a nested call needs the same cache entry."
  (declare (ftype (function (symbol t t function) t))
           (important-return-value t))
  (let ((key (and reuse (cons mode (and run-hooks t)))))
    (if (or (null key) (member key t--font-lock-busy))
        (with-temp-buffer
          (if (t--font-lock-mode-init mode run-hooks) (funcall fn) :decline))
      (let ((t--font-lock-busy (cons key t--font-lock-busy)))
        (if-let* ((buf (t--font-lock-buffer mode run-hooks)))
            (let ((reset (lambda ()
                           (when (buffer-live-p buf)
                             (with-current-buffer buf
                               (let ((inhibit-read-only t))
                                 (widen)
                                 (delete-all-overlays)
                                 (erase-buffer)
                                 (set-buffer-modified-p nil)))))))
              (with-current-buffer buf
                (unwind-protect
                    (progn (funcall reset) (funcall fn))
                  (funcall reset))))
          :decline)))))

(defun t-clear-fontify-buffers ()
  "Kill all reusable font-lock buffers.

The next export or call to `org-w3ctr-fontify-code' that needs one
initializes a fresh buffer with the current major mode settings."
  (interactive)
  (dolist (entry t--font-lock-buffers)
    (when (buffer-live-p (cdr entry))
      (kill-buffer (cdr entry))))
  (setq t--font-lock-buffers nil))

(defun t--font-lock-tokens (code lang info)
  "Fontify CODE (a string) in LANG's major mode and return its tokens.

LANG is a language name as a string, and INFO the info plist; INFO
supplies the mode (`org-w3ctr--font-lock-lang-mode'), face table,
`:html-fontify-face-fallback', `:html-fontify-run-mode-hooks',
`:html-fontify-reuse-buffer', and fontify state.  Mode messages and
warnings are silenced, and grammar auto-install is disabled.

Return the tokens of `org-w3ctr--font-lock-collect', or `:decline'
when LANG has no mode or its mode is a tree-sitter mode without a
grammar.  Signal `org-w3ctr-error' for an unknown
`:html-fontify-face-fallback' or malformed fontify options."
  (declare (ftype (function (string string list) (or list keyword)))
           (important-return-value t))
  (let ((fallback (t--pget info :html-fontify-face-fallback))
        (mode (t--font-lock-lang-mode lang info)))
    (unless (memq fallback '(inherit inline none))
      (t-error "Unknown fontify face fallback: %S" fallback))
    (if (not mode)
        :decline
      (let ((table (t--fontify-face-table info))
            (state (t--fontify-state info))
            (hooks (t--pget info :html-fontify-run-mode-hooks))
            (reuse (t--pget info :html-fontify-reuse-buffer))
            (inhibit-read-only t)
            (inhibit-message t)
            (warning-minimum-level :emergency)
            (treesit-auto-install-grammar 'never))
        (t--font-lock-in-buffer
         mode hooks reuse
         (lambda ()
           (insert (substring-no-properties code))
           (font-lock-ensure)
           (set-buffer-modified-p nil)
           (t--font-lock-collect table fallback state)))))))

;;;; Fontify Shiki engine

;; The `shiki' engine asks the jstools Node helper
;; (jstools/lib/highlight.js, Shiki with TextMate grammars) for the
;; tokens of a block.  The helper answers [TEXT, SLUG] pairs, never
;; HTML.  The slugs come from jstools/lib/slugs.json.  Cache the language
;; list on the connection so unknown languages can be declined locally.

;; Options:
;; - :html-fontify-shiki-timeout (`org-w3ctr-fontify-shiki-timeout')

(defconst t--shiki-unknown-language -32010
  "The JSON-RPC error code of the helper for a language it lacks.

It must match UNKNOWN_LANGUAGE in jstools/lib/highlight.js.")

(defun t--shiki-available-p (_info)
  "Return t when Shiki is available to the helper.  INFO is unused."
  (declare (ftype (function (list) boolean))
           (important-return-value t))
  (t--jstools-available-p "shiki"))

(defun t--shiki-lang (lang info)
  "Return the Shiki language name for LANG under INFO, or nil.

The `:shiki' key of LANG's entry in INFO's
`:html-fontify-lang-alist' (see `org-w3ctr--fontify-lang-entry')
wins when present; otherwise LANG itself is the name."
  (declare (ftype (function (string list) (or null string)))
           (important-return-value t))
  (let ((entry (t--fontify-lang-entry lang info)))
    (if (plist-member entry :shiki) (plist-get entry :shiki) lang)))

(defun t--shiki-languages (info)
  "Return the language names the helper accepts, as a list of strings.

Reuse the validated language list across exports on the same live
connection.  Use INFO's timeout for a fresh query.  Signal
`org-w3ctr-error' unless the reply contains a non-empty vector of
language names.  RPC errors propagate."
  (declare (ftype (function (list) list))
           (important-return-value t))
  (or (and (t--jrpc-live-connection t--jstools)
           (plist-get (t--jrpc--cache t--jstools) :shiki-languages))
      (let* ((reply (t--jcall t--jstools 'highlightLanguages nil
                              (t--pget info :html-fontify-shiki-timeout)))
             (names (plist-get reply :languages)))
        (unless (and (vectorp names) (> (length names) 0)
                     (seq-every-p #'stringp names))
          (t-error "Malformed highlightLanguages reply: %S" reply))
        (let ((languages (append names nil)))
          (setf (plist-get (t--jrpc--cache t--jstools) :shiki-languages)
                languages)
          languages))))

(defun t--shiki-pairs (pairs info)
  "Return the helper's PAIRS as a list of (CLASS . TEXT) tokens.

PAIRS is the decoded `tokens' array: [TEXT SLUG] vectors, SLUG a
string or nil.  A slug that INFO's face tables do not know becomes
nil and is counted as `unknown-slug' in the fontify state.  Signal
`org-w3ctr-error' when PAIRS is malformed."
  (declare (ftype (function (t list) list))
           (important-return-value t))
  (unless (vectorp pairs)
    (t-error "Malformed highlight reply: %S" pairs))
  (let ((slugs (t--fontify-slugs info))
        (state (t--fontify-state info)))
    (mapcar (lambda (pair)
              (unless (and (vectorp pair) (= (length pair) 2)
                           (stringp (aref pair 0))
                           (or (null (aref pair 1)) (stringp (aref pair 1))))
                (t-error "Malformed highlight token: %S" pair))
              (let ((slug (aref pair 1)))
                (when (and slug (not (member slug slugs)))
                  (t--fontify-note state 'unknown-slug slug)
                  (setq slug nil))
                (cons slug (aref pair 0))))
            pairs)))

(defun t--shiki-tokens (code lang info)
  "Fontify CODE (a string) in LANG with the `shiki' engine.

LANG is a language name as a string, mapped by `org-w3ctr--shiki-lang'.
INFO is the info plist.  Return the tokens of `org-w3ctr--shiki-pairs',
or `:decline' when the helper does not know the language (checked
against `org-w3ctr--shiki-languages', and again by its error code).
Signal `org-w3ctr-error', with the whole reply, when the reply has no
`:tokens' vector.  Other errors, a timeout among them, propagate: the
dispatcher counts them as failures."
  (declare (ftype (function (string string list) (or list keyword)))
           (important-return-value t))
  (let ((name (t--shiki-lang lang info)))
    (if (not (and name (member name (t--shiki-languages info))))
        :decline
      (let ((reply (condition-case err
                       (t--jcall t--jstools 'highlight
                                 (list :code code :lang name)
                                 (t--pget info :html-fontify-shiki-timeout))
                     (jsonrpc-error
                      (if (eql (alist-get 'jsonrpc-error-code (cdr err))
                               t--shiki-unknown-language)
                          :decline
                        (signal err))))))
        (cond
         ((eq reply :decline) :decline)
         ((vectorp (plist-get reply :tokens))
          (t--shiki-pairs (plist-get reply :tokens) info))
         (t (t-error "Malformed highlight reply: %S" reply)))))))

;;;; Fontify dispatcher

;; Resolves a block's method (`:fontify' header or
;; `:html-fontify-method') into an engine chain that includes `plain',
;; and tries them in order until one returns tokens.  Unavailable or
;; failing engines break for the rest of the export; if all decline,
;; `:html-fontify-unknown-language' decides.

;; Options:
;; - :html-fontify-method (`org-w3ctr-fontify-method')
;; - :html-fontify-on-error (`org-w3ctr-fontify-on-error')
;; - :html-fontify-unknown-language (`org-w3ctr-fontify-unknown-language')
;; Global only: `org-w3ctr-fontify-engines'.

(defun t--plain-tokens (code _lang _info)
  "Return CODE as a single classless token for the `plain' engine.

An empty CODE gives no token.  LANG and INFO are ignored."
  (declare (ftype (function (string t t) list))
           (pure t) (important-return-value t))
  (and (not (string-empty-p code)) (list (cons nil code))))

(defun t--client-tokens (code lang info)
  "Return CODE as a single classless token for the `client' engine.

Record LANG in INFO's `:html-client-fontify-langs' (deduplicated, in
first-seen order) so `org-w3ctr--build-head' injects client-side
highlighting assets.  An empty CODE gives no token."
  (declare (ftype (function (string t list) list))
           (important-return-value t))
  (when (and (not (string-empty-p code)) info (stringp lang))
    (let ((langs (t--pget info :html-client-fontify-langs)))
      (unless (member lang langs)
        (t--pput info :html-client-fontify-langs
                 (append langs (list lang))))))
  (t--plain-tokens code lang info))

(defun t--fontify-engine (name)
  "Return the plist of the engine NAME in `org-w3ctr-fontify-engines'.

Return nil when no engine has that NAME.  Signal `org-w3ctr-error'
unless `org-w3ctr-fontify-engines' is a list, or when NAME's entry
is not a property list with distinct keys among `:fontify',
`:available' and `:hint', the first two functions and `:hint' nil
or a string (a blank string gives no hint)."
  (declare (ftype (function (t) list))
           (important-return-value t))
  (unless (proper-list-p t-fontify-engines)
    (t-error "Fontify engines must be a list: %S" t-fontify-engines))
  (when-let* (((t--fontify-symbol-p name))
              (entry (assq name t-fontify-engines)))
    (let ((plist (cdr entry)))
      (unless (t--fontify-engine-plist-p plist t)
        (t-error "Malformed fontify engine: %S" entry))
      plist)))

(defun t--fontify-chain (method)
  "Return the engine chain for the fontify METHOD.

METHOD is nil (no highlighting, so just `plain'), an engine name, or
a list of distinct engine names tried in order; `plain' is appended
unless listed.  Signal `org-w3ctr-error' for unknown or duplicate
names, naming the offending value, and when `org-w3ctr-fontify-engines'
has no `plain' engine."
  (declare (ftype (function (t) list))
           (important-return-value t))
  (let ((names (cond ((null method) nil)
                     ((symbolp method) (list method))
                     ((and (consp method) (proper-list-p method)) method)
                     (t (t-error "Unknown fontify method: %S" method))))
        seen)
    (dolist (name names)
      (unless (t--fontify-engine name)
        (t-error "Unknown fontify method: %S" name))
      (when (memq name seen)
        (t-error "Duplicate fontify engine: %s" name))
      (push name seen))
    (unless (t--fontify-engine 'plain)
      (t-error "Missing required fontify engine: plain"))
    (if (memq 'plain names) names (append names '(plain)))))

(defun t--fontify-line (element)
  "Return ELEMENT's starting line when it belongs to the current buffer.
Use `:post-affiliated' when present (for source blocks with affiliated
keywords) and `:begin' otherwise.  Return nil when unavailable."
  (declare (ftype (function (t) (or null integer)))
           (important-return-value t))
  (and element
       (t--node-line-number
        element (or (org-element-property :post-affiliated element)
                    (org-element-property :begin element)))))

(defun t--fontify-where (lang element)
  "Describe the code being fontified, for messages.

LANG is its language and ELEMENT its block or inline block, or nil."
  (declare (ftype (function (t t) string))
           (important-return-value t))
  (let ((line (t--fontify-line element)))
    (format "the %s code%s" lang (if line (format " at line %d" line) ""))))

(defun t--fontify-read-method (value element)
  "Read VALUE, the `:fontify' header argument of ELEMENT, as a method.

VALUE must be the text of exactly one Lisp object: nil, an engine
name or a parenthesized list of them.  It is only read, never
evaluated.  Signal `org-w3ctr-error' (with ELEMENT's line when
available) otherwise."
  (declare (ftype (function (t t) t))
           (important-return-value t))
  (let* ((text (and (stringp value) (t--trim value)))
         (read (and text (not (string-empty-p text))
                    (ignore-errors (read-from-string text)))))
    (unless (and read (= (cdr read) (length text)))
      (let ((line (t--fontify-line element)))
        (t-error "Invalid :fontify value %S%s"
                 value (if line (format " at line %d" line) ""))))
    (car read)))

(defun t--fontify-chain-for (element info)
  "Return the engine chain for ELEMENT under INFO, the info plist.

ELEMENT's opening-line `:fontify' parameter, when present, gives the
method (see `org-w3ctr--fontify-read-method'); otherwise INFO's
`:html-fontify-method' does.  Parameters are parsed without evaluating
Lisp, and duplicate `:fontify' parameters signal `org-w3ctr-error'.
The method goes through `org-w3ctr--fontify-chain'; an error about a
block's own method gets the block's line when available."
  (declare (ftype (function (t list) list))
           (important-return-value t))
  (let* ((params (and element (org-element-property :parameters element)))
         (cells (and params
                     (seq-filter (lambda (cell) (eq (car cell) :fontify))
                                 (org-babel-parse-header-arguments params t)))))
    (cond
     ((null cells)
      (t--fontify-chain (t--pget info :html-fontify-method)))
     ((cdr cells)
      (let ((line (t--fontify-line element)))
        (t-error "Duplicate :fontify parameter%s"
                 (if line (format " at line %d" line) ""))))
     (t
      (let ((method (t--fontify-read-method (cdar cells) element)))
        (condition-case err
            (t--fontify-chain method)
          (t-error
           (if-let* ((line (t--fontify-line element)))
               (t-error "%s at line %d" (cadr err) line)
             (signal err)))))))))

(defun t--fontify-policy (key choices info)
  "Validate KEY against CHOICES in INFO and return its value.

KEY is a property in the info plist INFO, and CHOICES a list of
symbols checked with `memq'.  Signal `org-w3ctr-error' when the
value is not in CHOICES."
  (declare (ftype (function (symbol list list) symbol))
           (important-return-value t))
  (let ((value (t--pget info key)))
    (unless (memq value choices)
      (t-error "Unknown value for %s: %S" key value))
    value))

(defun t--fontify-check-options (info)
  "Check the fontify options of INFO, the info plist; return nil.

The policies, the face fallback, `:html-fontify-shiki-timeout' (nil or
a finite positive number), the face tables (`org-w3ctr--fontify-face-table')
and the language alist (`org-w3ctr--fontify-lang-entry') must be
well-formed; signal `org-w3ctr-error' otherwise.  The engines read
these options too, but an error inside an engine counts as its
failure, which the default policy only warns about."
  (declare (ftype (function (list) null)))
  (let ((timeout (t--pget info :html-fontify-shiki-timeout)))
    (unless (or (null timeout) (t--shiki-timeout-p timeout))
      (t-error "Invalid value for :html-fontify-shiki-timeout: %S" timeout)))
  (ignore (t--fontify-policy :html-fontify-on-error
                             '(error warn silent) info)
          (t--fontify-policy :html-fontify-unknown-language
                             '(error warn plain) info)
          (t--fontify-policy :html-fontify-face-fallback
                             '(inherit inline none) info)
          (t--fontify-face-table info)
          (t--fontify-lang-entry nil info)))

(defun t--fontify-failure (engine err lang element info)
  "Handle the failure ERR of ENGINE on LANG code in ELEMENT.

ERR is the error condition.  Count it in INFO's fontify state and
break ENGINE for the rest of the export, then follow INFO's
`:html-fontify-on-error': signal, warn once per engine, or stay
silent."
  (declare (ftype (function (symbol t t t list) null)))
  (let* ((state (t--fontify-state info))
         (policy (t--fontify-policy :html-fontify-on-error
                                    '(error warn silent) info))
         (why (if (eq (car err) 't-error) (cadr err)
                (error-message-string err)))
         (msg (format "Fontify engine %s failed on %s: %s"
                      engine (t--fontify-where lang element) why)))
    (t--fontify-note state 'failure engine)
    (puthash (cons 'broken engine) t state)
    (pcase policy
      ('error (t-error "%s" msg))
      ('warn (when (= 1 (t--fontify-note state 'warned (cons 'failure engine)))
               (display-warning 'ox-w3ctr msg))))
    nil))

(defun t--fontify-unavailable (engine info)
  "Handle ENGINE, whose `:available' function returned nil.

Count it in INFO's fontify state and break it for the rest of the
export, then follow INFO's `:html-fontify-on-error': signal, warn
once per engine, or stay silent.  The message adds the engine's
`:hint', if any."
  (declare (ftype (function (symbol list) null)))
  (let* ((state (t--fontify-state info))
         (policy (t--fontify-policy :html-fontify-on-error
                                    '(error warn silent) info))
         (hint (t--nw-p (plist-get (t--fontify-engine engine) :hint)))
         (msg (format "Fontify engine %s is unavailable%s"
                      engine (if hint (concat ": " hint) ""))))
    (t--fontify-note state 'unavailable engine)
    (puthash (cons 'broken engine) t state)
    (pcase policy
      ('error (t-error "%s" msg))
      ('warn (when (= 1 (t--fontify-note state 'warned
                                         (cons 'unavailable engine)))
               (display-warning 'ox-w3ctr msg))))
    nil))

(defun t--fontify-unknown (lang element info)
  "Handle LANG, which every engine declined, in ELEMENT.

Count it in INFO's fontify state, then follow INFO's
`:html-fontify-unknown-language': signal, warn once per language,
or carry on."
  (declare (ftype (function (t t list) null)))
  (let ((state (t--fontify-state info))
        (policy (t--fontify-policy :html-fontify-unknown-language
                                   '(error warn plain) info))
        (msg (format "No fontify engine handles %s"
                     (t--fontify-where lang element))))
    (t--fontify-note state 'unknown-language lang)
    (pcase policy
      ('error (t-error "%s" msg))
      ('warn (when (= 1 (t--fontify-note state 'warned (cons 'language lang)))
               (display-warning 'ox-w3ctr msg))))
    nil))

(defun t--fontify-dispatch (code lang chain info element &optional numbered)
  "Fontify CODE in LANG along CHAIN until an engine returns tokens.

CODE and LANG are strings, CHAIN a list of engine names, INFO the
info plist (whose fontify options the caller has already checked via
`org-w3ctr--fontify-check-options'), and ELEMENT the block (or nil)
for messages.  When NUMBERED is non-nil, signal `org-w3ctr-error' if
dispatch reaches the `client' engine, before invoking it or mutating
client state.

Skip any engine already broken in INFO's fontify state.  Otherwise
handle an `:available' nil via `org-w3ctr--fontify-unavailable', a
`:decline' by passing, and an error (from `:available', `:fontify',
or `org-w3ctr--fontify-check-tokens') via `org-w3ctr--fontify-failure'.

Call `org-w3ctr--fontify-unknown' when every non-`plain' engine that
was tried declined, and count each step in INFO's fontify state.
Return (ENGINE . TOKENS), falling back to `plain' if none succeeds."
  (declare (ftype (function (string string list list t &optional boolean) cons))
           (important-return-value t))
  (let ((state (t--fontify-state info))
        (tried 0) (declined 0) result)
    (while (and chain (not result))
      (let* ((name (pop chain))
             (engine (t--fontify-engine name)))
        (unless (gethash (cons 'broken name) state)
          (when (and numbered (eq name 'client))
            (t-error
             (concat "Line numbers are not supported with the `client' "
                     "fontify engine for %s")
             (t--fontify-where lang element)))
          (let ((tokens
                 (condition-case err
                     (if (not (funcall (plist-get engine :available) info))
                         :unavailable
                       (let ((out (funcall (plist-get engine :fontify)
                                           code lang info)))
                         (if (eq out :decline) out
                           (t--fontify-check-tokens out code name info))))
                   (error (t--fontify-failure name err lang element info)
                          :failed))))
            ;; TRIED counts the engines other than `plain' that were
            ;; available, whether they fontified, declined or failed.
            (unless (or (eq name 'plain) (eq tokens :unavailable))
              (setq tried (1+ tried)))
            (pcase tokens
              (:unavailable (t--fontify-unavailable name info))
              (:decline (setq declined (1+ declined))
                        (t--fontify-note state 'decline name))
              (:failed nil)
              (_ (t--fontify-note state 'engine name)
                 (setq result (cons name tokens))))))))
    ;; A winner other than `plain', or a failure, makes TRIED exceed
    ;; DECLINED; so equality means only `plain', if anything, took it.
    (when (and (> tried 0) (= tried declined))
      (t--fontify-unknown lang element info))
    (or result (cons 'plain (t--plain-tokens code lang info)))))

;;;; Code references

;; See (info "(org)Literal Examples")
;; A `(ref:NAME)' label at the end of a code line is a link target for
;; `[[(NAME)]]'.  As in ox-html, the label text is removed from the code
;; and only its position is kept: ox-w3ctr does not implement the `-r'
;; and `-k' switches, so labels are always removed and links always show
;; the label.  The link points at the id of the block that defines the
;; label, not at a per-label anchor, so the block is the addressable
;; unit.

(defun t--coderef-regexp (element)
  "Return the regexp matching ELEMENT's code-reference labels.

Group 1 matches the line-end marker with surrounding spaces and tabs.
Group 3 captures the label name used in the code-reference index.

The format is ELEMENT's own `-l' switch when it has one, and
`org-coderef-label-format' otherwise.  It must be a string containing
exactly one literal `%s' placeholder; signal `org-w3ctr-error'
otherwise.  Never consult the element at point:
`org-src-coderef-format' does, which leaks one block's format into
another when the point happens to sit in a block with `-l'."
  (declare (ftype (function (t) string))
           (important-return-value t))
  (let* ((fmt (or (org-element-property :label-fmt element)
                  org-coderef-label-format))
         (pos (and (stringp fmt) (string-search "%s" fmt)))
         (case-fold-search nil))
    (unless (and pos (not (string-search "%s" fmt (+ pos 2))))
      (let ((line (t--fontify-line element)))
        (t-error "Invalid code reference label format: %S%s" fmt
                 (if line (format " at line %d" line) ""))))
    (org-src-coderef-regexp fmt)))

(defconst t--coderef-label-regexp "\\`[-a-zA-Z0-9_]+\\'"
  "Regular expression matching a valid code-reference label.

Definitions and links use the same label syntax: ASCII letters,
digits, underscores, and hyphens.  Each label identifies its block.")

(defun t--coderef-definition-line (block label)
  "Return the first source line defining LABEL in BLOCK, if available.
Search only the body in the current buffer.  A filter may have changed
the block value, so its line offsets need not match the source."
  (declare (ftype (function (t string) (or null integer)))
           (important-return-value t))
  (let ((beg (org-element-property :post-affiliated block))
        (end (org-element-property :end block)))
    (when (and (eq (org-element-property :buffer block) (current-buffer))
               (integerp beg) (integerp end)
               (<= (point-min) beg end (point-max)))
      (save-excursion
        (goto-char end)
        (skip-chars-backward " \t\r\n" beg)
        (let ((limit (line-beginning-position))
              (regexp (t--coderef-regexp block))
              (case-fold-search nil)
              found)
          (goto-char beg)
          (forward-line 1)
          (while (and (not found) (< (point) limit)
                      (re-search-forward regexp limit t))
            (when (equal label (match-string-no-properties 3))
              (setq found (line-number-at-pos))))
          found)))))

(defun t--coderef-where (node &optional label)
  "Return a line suffix for NODE, or an empty string if unavailable.
For LABEL use its first definition in NODE.  Otherwise use NODE's
opening line, after any affiliated keywords."
  (declare (ftype (function (t &optional string) string))
           (important-return-value t))
  (let ((line (if label (t--coderef-definition-line node label)
                (t--fontify-line node))))
    (if line (format " at line %d" line) "")))

(defun t--match-coderef-label (line regexp &optional element)
  "Return the code-reference label in LINE matching REGEXP, or nil.
On success, leave the match data for removing group 1 from LINE.
Signal `org-w3ctr-error' for an invalid label.  When supplied, use
block ELEMENT to locate the definition in the source."
  (declare (ftype (function (string string &optional t) (or null string)))
           (important-return-value t))
  (let ((case-fold-search nil))
    (when (string-match regexp line)
      (let ((label (match-string 3 line)))
        (unless (string-match-p t--coderef-label-regexp label)
          (t-error "Invalid code reference label: %s%s" label
                   (if element (t--coderef-where element label) "")))
        label))))

(defun t--normalize-code-newlines (code)
  "Return CODE with each CRLF or lone CR replaced by LF."
  (declare (ftype (function (string) string))
           (pure t) (important-return-value t))
  (if (string-search "\r" code)
      (replace-regexp-in-string "\r\n?" "\n" code t t)
    code))

(defun t--code-text (element)
  "Return the code text of source or example block ELEMENT.

Remove code-reference labels at line ends and the final newline.
Remove common indentation unless ELEMENT preserves it (for example,
with `-i').  Use ELEMENT's label format and signal `org-w3ctr-error'
for an invalid label."
  (declare (ftype (function (t) string))
           (important-return-value t))
  (let* ((value (t--normalize-code-newlines
                 (or (org-element-property :value element) "")))
         (regexp (t--coderef-regexp element))
         (stripped (mapconcat (lambda (line)
                                (if (t--match-coderef-label line regexp element)
                                    (replace-match "" nil nil line 1)
                                  line))
                              (split-string value "\n") "\n"))
         (code (if (org-src-preserve-indentation-p element)
                   stripped
                 (org-remove-indentation stripped))))
    (replace-regexp-in-string "\n\\'" "" code)))

(defun t--coderef-labels (element)
  "Return the code-reference labels defined in ELEMENT, in order.

ELEMENT is a `src-block' or an `example-block'.  A label that occurs
on several lines is returned once.  The label format is ELEMENT's own
\(see `org-w3ctr--coderef-regexp').  Signal `org-w3ctr-error' when a
label does not match `org-w3ctr--coderef-label-regexp'."
  (declare (ftype (function (t) list))
           (important-return-value t))
  (let ((regexp (t--coderef-regexp element))
        (value (t--normalize-code-newlines
                (or (org-element-property :value element) "")))
        labels)
    (dolist (line (split-string value "\n"))
      (when-let* ((label (t--match-coderef-label line regexp element)))
        (push label labels)))
    (delete-dups (nreverse labels))))

(defun t--coderef-table (info)
  "Return the hash table mapping code-reference labels in INFO to blocks.

Scan example and source blocks in the body and referenced footnote
definitions.  Cache the result in INFO under `:html-coderef-cache'.
Signal `org-w3ctr-error' when two blocks define the same label."
  (declare (ftype (function (list) hash-table))
           (important-return-value t))
  (or (and info (t--pget info :html-coderef-cache))
      (let ((table (make-hash-table :test #'equal)))
        (dolist (root (t--document-body-roots info))
          (org-element-map root '(example-block src-block)
            (lambda (block)
              (dolist (label (and (t--link-destination-visible-p block info)
                                  (t--coderef-labels block)))
                (when-let* ((first (gethash label table)))
                  (let ((where (t--coderef-where first label)))
                    (t-error "Duplicate code reference label: %s%s%s"
                             label (t--coderef-where block label)
                             (if (string-empty-p where) ""
                               (concat " (first defined" where ")")))))
                (puthash label block table)))
            info nil '(footnote-definition footnote-reference)))
        (when info (t--pput info :html-coderef-cache table))
        table)))

(defun t--coderef-block (label info)
  "Return the block in INFO that defines code-reference LABEL.

Search the index built by `org-w3ctr--coderef-table' and return nil
when no block defines LABEL.  Building the index signals `org-w3ctr-error'
if any two blocks define the same label.  INFO is the info plist."
  (declare (ftype (function (string list) t))
           (important-return-value t))
  (gethash label (t--coderef-table info)))

;;;; Example Block

;; See (info "(org)Literal Examples")
;; W3C's `.example' drives the box and its "Example N" counter; user
;; attributes replace it (write `[example foo]' to keep it).  Captions
;; use an unstyled <span> so W3C's figure counter is not triggered.

(defun t--block-line-offset (element info)
  "Return the line-number offset before source or example ELEMENT in INFO.

INFO is the export options plist.  Return nil when ELEMENT is not
numbered.  Like `org-export-get-loc', except an empty numbered block
contributes zero lines rather than one (since `org-count-lines' returns
1 on \"\").  Signal `org-w3ctr-error' if ELEMENT requests continued
numbering and cannot be found in the export parse tree."
  (declare (ftype (function (t list) (or null integer)))
           (important-return-value t))
  (pcase (org-element-property :number-lines element)
    (`(new . ,n) n)
    (`(continued . ,n)
     (let ((loc 0))
       (or (org-element-map (t--pget info :parse-tree) '(src-block example-block)
             (lambda (el)
               (if (eq el element) (+ loc n)
                 (when-let* ((linum (org-element-property :number-lines el)))
                   (let* ((val (t--normalize-code-newlines
                                (or (org-element-property :value el) "")))
                          (lines (if (string-empty-p val) 0
                                   (org-count-lines val))))
                     (pcase linum
                       (`(new . ,m) (setq loc (+ m lines)))
                       (`(continued . ,m) (setq loc (+ loc m lines))))))
                 nil))
             info 'first-match)
           (let ((line (t--fontify-line element)))
             (t-error "Cannot locate +n block in parse tree%s"
                      (if line (format " at line %d" line) ""))))))))

(defun t--example-block-pre (block info)
  "Render example BLOCK as a <pre> element using export plist INFO.

For a numbered block, wrap each source line in a span.  A blank line
or a line containing only a code-reference label still counts."
  (declare (ftype (function (t list) string))
           (important-return-value t))
  (let* ((offset (t--block-line-offset block info))
         (attrs (if (null offset) ""
                  (concat " class=\"line-numbers\""
                          (unless (zerop offset)
                            (format " style=\"counter-reset: line %d\""
                                    offset))))))
    (if (length> (org-element-property :value block) 0)
        (let ((code (t--code-text block)))
          (format "<pre%s>\n%s\n</pre>" attrs
                  (if offset
                      (t--fontify-render-lines (list (cons nil code)))
                    (t--encode-plain-text code))))
      (format "<pre%s></pre>" attrs))))

(defun t-example-block (example-block _contents info)
  "Transcode an EXAMPLE-BLOCK element from Org to HTML.
CONTENTS is nil.  INFO is the info plist.

Return a <div> containing the HTML-escaped code in a <pre> element.
Strip code-reference labels and remove common indentation unless the
block preserves it (for example, with `-i').  A missing `:value' gives
an empty body.  For numbered blocks, wrap each code line in a <span>.

The <div> defaults to class=\"example\" unless the block supplies HTML
attributes.  Named blocks and blocks defining code references qualify
for an automatic id.  A non-blank caption appears in an unstyled <span>
before <pre>."
  (declare (ftype (function (t t list) string))
           (important-return-value t))
  (let* ((labels (t--coderef-labels example-block))
         (_ (when (and labels info (t--pget info :parse-tree))
              (t--coderef-table info)))
         (attrs (if (or (org-element-property :attr__ example-block)
                        (org-element-property :attr_html example-block))
                    (t--parse-element-attrs example-block)
                  '(("class" . "example"))))
         (html-attrs (t--format-ir-attrs attrs example-block info (not labels)))
         (pre (t--example-block-pre example-block info))
         (caption (when-let* ((cap (org-export-get-caption example-block)))
                    (t--nw-trim (org-export-data cap info)))))
    (format "<div%s>\n%s%s\n</div>" html-attrs
            (if caption (format "<span>%s</span>\n" caption) "")
            pre)))

;;;; Source Block

(defun t--fontify-default-info ()
  "Return a fresh plist of the current values of the fontify options.

It stands in for the info plist when `org-w3ctr-fontify-code' is
called outside an export: each `:html-fontify-' key of the back-end's
options gets the value of its variable.  The list is built fresh each
time so callers may store `:html-fontify-state' in it."
  (declare (ftype (function () list))
           (important-return-value t))
  (let (plist)
    (dolist (option (org-export-backend-options
                     (org-export-get-backend 'w3ctr)))
      (when (string-prefix-p ":html-fontify-" (symbol-name (car option)))
        (push (car option) plist)
        (push (symbol-value (nth 3 option)) plist)))
    (nreverse plist)))

(defun t--fontify-code (code lang info element &optional numbered)
  "Fontify CODE for LANG under INFO and ELEMENT, returning (ENGINE . HTML).

Internal workhorse for `org-w3ctr-fontify-code', `org-w3ctr-src-block',
and `org-w3ctr-inline-src-block'.  ENGINE is the symbol that identifies
the engine that produced the tokens (for example `font-lock', `client', or
`plain'), and HTML is the rendered inner markup.  When NUMBERED is
non-nil, wrap each line in `<span class=\"line\">' via
`org-w3ctr--fontify-render-lines' and signal `org-w3ctr-error' if the
`client' engine was selected."
  (declare (ftype (function (string (or null string) list t &optional boolean)
                            (cons symbol string)))
           (important-return-value t))
  (let ((code (t--normalize-code-newlines code))
        (chain (t--fontify-chain-for element info)))
    (t--fontify-check-options info)
    (if (or (string-empty-p code) (null lang))
        (cons 'plain
              (if numbered
                  (t--fontify-render-lines (list (cons nil code)))
                (t--encode-plain-text code)))
      (let* ((res (t--fontify-dispatch code lang chain info element numbered))
             (tokens (t--fontify-merge (cdr res))))
        (cons (car res) (if numbered (t--fontify-render-lines tokens)
                          (t--fontify-render tokens)))))))

(defun t-fontify-code (code lang &optional info element)
  "Return CODE fontified for LANG as bare HTML without a <code> tag.

CODE is a string and LANG a language name as a string, or nil.  The
result mixes HTML-escaped plain text with <span class=\"tok-SLUG\">
or inline <span style=\"...\"> runs; callers wrap it in <code> as
appropriate.

With nil INFO, use the current values of the `org-w3ctr-fontify-*'
options.  Otherwise INFO supplies the export's fontify settings in
full.  ELEMENT, when non-nil, is the source block or inline source
block: its `:fontify' header argument overrides the method and its
line appears in messages.

An empty CODE or a nil LANG is only HTML-escaped, while options and
the method are still checked.  Signal `org-w3ctr-error' on invalid
options or methods.  A failed or unavailable engine follows
`:html-fontify-on-error'.  A decline tries the next engine.  When
every available engine tried before `plain' declines, and at least
one was tried, `:html-fontify-unknown-language' applies."
  (declare (ftype (function (string (or null string) &optional list t)
                            string))
           (important-return-value t))
  (cdr (t--fontify-code code lang (or info (t--fontify-default-info)) element)))

(defun t--src-block-code (block info)
  "Render source BLOCK as a <code> element using export plist INFO.

Include the language class, line numbering, and client highlighting
attribute when applicable."
  (declare (ftype (function (t list) string))
           (important-return-value t))
  (let* ((lang (org-element-property :language block))
         (offset (t--block-line-offset block info))
         ;; Cleaning a blank or label-only line leaves an empty string.
         (numbered (and offset (length> (org-element-property :value block) 0)))
         (res (t--fontify-code (t--code-text block) lang info block numbered))
         (classes (delq nil (list (when lang (concat "language-" lang))
                                  (when offset "line-numbers"))))
         (style (when (and offset (not (zerop offset)))
                  (format "counter-reset: line %d" offset)))
         (attrs `(("class" . ,(and classes (string-join classes " ")))
                  ("style" . ,style)
                  ("data-fontify" . ,(when (eq (car res) 'client) "client")))))
    (format "<code%s>%s</code>" (t--format-attrs attrs) (cdr res))))

(defun t-src-block (src-block _contents info)
  "Transcode a SRC-BLOCK element from Org to HTML.
CONTENTS is nil.  INFO is the info plist.

Return a <div><pre><code>...</code></pre></div> string, with the
block's attributes and id on the <div>.  A block with a non-blank
caption adds the caption in an unstyled <span>, and its <div> carries
class=\"example\" unless the author supplies attributes.  The opening
line parameter `:self-link t' links to the <div> id.  The default is
`:self-link nil'.  The `client' engine adds `data-fontify=\"client\"' to <code>."
  (declare (ftype (function (t t list) string))
           (important-return-value t))
  (let* ((labels (t--coderef-labels src-block))
         (_ (when (and labels info (t--pget info :parse-tree))
              (t--coderef-table info)))
         (code (t--src-block-code src-block info))
         (caption (when-let* ((cap (org-export-get-caption src-block)))
                    (t--nw-trim (org-export-data cap info))))
         (named-only (not (or caption labels)))
         (attrs (t--element-attrs src-block info named-only))
         (link (t--block-self-link src-block info "source block" named-only)))
    (format "<div%s%s>\n%s%s<pre>%s</pre></div>"
            attrs
            (if (and caption
                     (not (org-element-property :attr__ src-block))
                     (not (org-element-property :attr_html src-block)))
                " class=\"example\""
              "")
            link (if caption (format "<span>%s</span>\n" caption) "") code)))

(defun t-inline-src-block (inline-src-block _contents info)
  "Transcode an INLINE-SRC-BLOCK object from Org to HTML.
CONTENTS is nil.  INFO is the info plist.

Wrap the HTML from `org-w3ctr--fontify-code' in a single <code>
element.  Add class=\"language-LANG\" when the block has a language
and data-fontify=\"client\" when the client engine handled it.
A missing `:value' gives an empty body."
  (declare (ftype (function (t t list) string))
           (important-return-value t))
  (let* ((lang (org-element-property :language inline-src-block))
         (code (or (org-element-property :value inline-src-block) ""))
         (res (t--fontify-code code lang info inline-src-block))
         (attrs `(("class" . ,(when lang (concat "language-" lang)))
                  ("data-fontify" . ,(when (eq (car res) 'client) "client")))))
    (format "<code%s>%s</code>" (t--format-attrs attrs) (cdr res))))

;;; Objects

;;;; Entity

;; See (info "(org)Special Symbols")
(defun t-entity (entity _contents _info)
  "Transcode an ENTITY object from Org to HTML.

CONTENTS is nil.  INFO is the info plist.

Return ENTITY's `:html' string (for example, \"&alpha;\"), with a
missing `:html' defaulting to \"\"."
  (declare (ftype (function (t t t) string))
           (pure t) (important-return-value t))
  (or (org-element-property :html entity) ""))

;;;; Line Break

;; See (info "(org)Paragraphs")
(defun t-line-break (_line-break _contents _info)
  "Transcode a LINE-BREAK object from Org to HTML.

CONTENTS is nil.  INFO is the info plist.

Return \"<br>\\n\"."
  (declare (ftype (function (t t t) string))
           (pure t) (important-return-value t))
  "<br>\n")

;;;; Target

;; See (info "(org)Internal Links")
(defun t-target (target _contents info)
  "Transcode a TARGET object from Org to HTML.

CONTENTS is nil.  INFO is the info plist.

Return an empty <span> element carrying TARGET's reference
\(`org-w3ctr--reference', attribute-escaped) as its id."
  (declare (ftype (function (t t list) string))
           (important-return-value t))
  (format "<span id=\"%s\"></span>"
          (t--encode-plain-text* (t--reference target info))))

;;;; Radio Target

;; See (info "(org)Radio Targets")
(defun t-radio-target (radio-target text info)
  "Transcode a RADIO-TARGET object from Org to HTML.

TEXT is the target text (nil becomes \"\").  INFO is the info plist.

Return a <span> element carrying RADIO-TARGET's reference
\(`org-w3ctr--reference', attribute-escaped) as its id and TEXT as
its content."
  (declare (ftype (function (t (or null string) list) string))
           (important-return-value t))
  (format "<span id=\"%s\">%s</span>"
          (t--encode-plain-text* (t--reference radio-target info))
          (or text "")))

;;;; Statistics Cookie

;; See (info "(org)Checkboxes")
(defun t-statistics-cookie (statistics-cookie _contents _info)
  "Transcode a STATISTICS-COOKIE object from Org to HTML.

CONTENTS is nil.  INFO is the info plist.

Return STATISTICS-COOKIE's `:value' wrapped in <code>, with a missing
`:value' defaulting to \"\"."
  (declare (ftype (function (t t t) string))
           (pure t) (important-return-value t))
  (format "<code>%s</code>"
          (or (org-element-property :value statistics-cookie) "")))

;;;; Subscript

;; See (info "(org)Subscripts and Superscripts")
(defun t-subscript (_subscript contents _info)
  "Transcode a SUBSCRIPT object from Org to HTML.

CONTENTS is the subscript text (nil becomes \"\").  INFO is the info
plist.

Return CONTENTS wrapped in a <sub> element."
  (declare (ftype (function (t (or null string) t) string))
           (pure t) (important-return-value t))
  (format "<sub>%s</sub>" (or contents "")))

;;;; Superscript

;; See (info "(org)Subscripts and Superscripts")
(defun t-superscript (_superscript contents _info)
  "Transcode a SUPERSCRIPT object from Org to HTML.

CONTENTS is the superscript text (nil becomes \"\").  INFO is the info
plist.

Return CONTENTS wrapped in a <sup> element."
  (declare (ftype (function (t (or null string) t) string))
           (pure t) (important-return-value t))
  (format "<sup>%s</sup>" (or contents "")))

;;;; Markup texts

;; See (info "(org)Emphasis and Monospace")
;; Options:
;; - :html-text-markup-alist (`org-w3ctr-text-markup-alist')

(defun t--wrap-markup (name text info)
  "Wrap HTML-encoded TEXT for markup type NAME using INFO.
Insert the prefix and suffix from `:html-text-markup-alist' verbatim.
Return TEXT for a missing or nil wrapper.  Signal `org-w3ctr-error'
if the option is not a proper list or the selected wrapper is not
a pair of strings."
  (declare (ftype (function (symbol string list) string))
           (important-return-value t))
  (let ((alist (t--pget info :html-text-markup-alist)))
    (unless (proper-list-p alist)
      (t-error "Invalid :html-text-markup-alist (expected a list): %S"
               alist))
    (let ((wrapper (cdr (assq name alist))))
      (cond ((null wrapper) text)
            ((and (consp wrapper)
                  (stringp (car wrapper))
                  (stringp (cdr wrapper)))
             (concat (car wrapper) text (cdr wrapper)))
            (t (t-error "Invalid :html-text-markup-alist wrapper for %s: %S"
                        name wrapper))))))

(defun t-bold (_bold contents info)
  "Transcode BOLD from Org to HTML.

CONTENTS is the bold text (nil becomes \"\").  INFO is the info plist.

Return the formatted text."
  (declare (ftype (function (t (or null string) list) string))
           (important-return-value t))
  (t--wrap-markup 'bold (or contents "") info))

(defun t-italic (_italic contents info)
  "Transcode ITALIC from Org to HTML.

CONTENTS is the italic text (nil becomes \"\").  INFO is the info
plist.

Return the formatted text."
  (declare (ftype (function (t (or null string) list) string))
           (important-return-value t))
  (t--wrap-markup 'italic (or contents "") info))

(defun t-underline (_underline contents info)
  "Transcode UNDERLINE from Org to HTML.

CONTENTS is the underlined text (nil becomes \"\").  INFO is the info
plist.

Return the formatted text."
  (declare (ftype (function (t (or null string) list) string))
           (important-return-value t))
  (t--wrap-markup 'underline (or contents "") info))

(defun t-verbatim (verbatim _contents info)
  "Transcode VERBATIM from Org to HTML.

CONTENTS is nil.  INFO is the info plist.

Return VERBATIM's HTML-encoded `:value' (defaulting to \"\") wrapped
in its configured HTML wrapper."
  (declare (ftype (function (t t list) string))
           (important-return-value t))
  (t--wrap-markup
   'verbatim (t--encode-plain-text (or (org-element-property :value verbatim) ""))
   info))

(defun t-code (code _contents info)
  "Transcode CODE from Org to HTML.

CONTENTS is nil.  INFO is the info plist.

Return CODE's HTML-encoded `:value' (defaulting to \"\") wrapped in
its configured HTML wrapper."
  (declare (ftype (function (t t list) string))
           (important-return-value t))
  (t--wrap-markup
   'code (t--encode-plain-text (or (org-element-property :value code) "")) info))

(defun t-strike-through (_strike-through contents info)
  "Transcode STRIKE-THROUGH from Org to HTML.

CONTENTS is the struck-through text (nil becomes \"\").  INFO is the
info plist.

Return the formatted text."
  (declare (ftype (function (t (or null string) list) string))
           (important-return-value t))
  (t--wrap-markup 'strike-through (or contents "") info))

;;;; Plain Text

;; Options:
;; - :with-smart-quotes    (`org-export-with-smart-quotes')
;; - :with-special-strings (`org-export-with-special-strings')
;; - :preserve-breaks      (`org-export-preserve-breaks')

(defun t--convert-special-strings (string)
  "Convert special characters in STRING to HTML."
  (declare (ftype (function (string) string))
           (pure t) (important-return-value t))
  ;; `\-' and `...' are literals, so `string-replace' needs no copy
  ;; when STRING holds none of them.  `"\\-"' here is the literal
  ;; form of the `"\\\\-"' regexp in `org-html-special-string-regexps'
  ;; (the regexp layer is gone).  The dash rules need a regexp for
  ;; the `[^-]' lookahead; `---' must run before `--', or a
  ;; three-hyphen run becomes `-&#x2013;'.
  ;; FIXME: Decide whether dashes before an Org object should convert.
  ;; In See--[[url][there]], the link ends the preceding text fragment,
  ;; so its trailing -- stays literal just as it does at paragraph end.
  (string-replace
   "..." "&#x2026;"
   (replace-regexp-in-string
    "--\\([^-]\\)" "&#x2013;\\1"
    (replace-regexp-in-string
     "---\\([^-]\\)" "&#x2014;\\1"
     (string-replace "\\-" "&#x00ad;" string) t)
    t)))

(defun t-plain-text (text info)
  "Transcode a TEXT string from Org to HTML.

TEXT is the plain text content.  INFO is the info plist.

Encode HTML entities, activate smart quotes when enabled, convert
special strings when enabled, and preserve line breaks when enabled.
Return the transcoded string."
  (declare (ftype (function (string list) string))
           (important-return-value t))
  (let ((output (t--encode-plain-text text)))
    ;; Org uses the original string to find quote context in the parse tree.
    (when (and (t--pget info :with-smart-quotes) (string-match-p "['\"]" text))
      (setq output (org-export-activate-smart-quotes
                    output :html info text)))
    ;; Handle special strings.
    (when (t--pget info :with-special-strings)
      (setq output (t--convert-special-strings output)))
    ;; Handle break preservation if required.
    (when (t--pget info :preserve-breaks)
      (setq output
            (replace-regexp-in-string
             "\\(\\\\\\\\\\)?[ \t]*\n"
             "<br>\n" output t t)))
    output))

;;;; Timestamp

;; See (info "(org)Timestamps")
;; Options:
;; - :html-timezone                  (`org-w3ctr-timezone')
;; - :html-export-timezone           (`org-w3ctr-export-timezone')
;; - :html-timestamp-formats         (`org-w3ctr-timestamp-formats')
;; - :html-timestamp-format-function (`org-w3ctr-timestamp-format-function')

(defun t--timezone-to-offset (zone)
  "Parse the time zone string ZONE as an offset in seconds east of UTC.

Use the designators accepted by `org-w3ctr-timezone', ignoring case
and surrounding whitespace.  Return 0 for UTC, the symbol `local'
for a floating time, or nil for an unrecognized string."
  (declare (ftype (function (string) (or fixnum symbol)))
           (pure t) (important-return-value t))
  (let ((case-fold-search t)
        (zone (t--trim zone)))
    (save-match-data
      (when (string-match t-timezone-regex zone)
        (cond
         ((match-beginning 1)
          (* 3600 (string-to-number (match-string 1 zone))))
         ((match-beginning 2)
          (let ((hhmm (string-to-number zone)))
            (+ (* 3600 (/ hhmm 100))
               (* 60 (% hhmm 100)))))
         ((string-equal-ignore-case zone "local") 'local)
         (t 0))))))

(defun t--read-timezone (info &optional targetp)
  "Read the source time zone from INFO, or the export zone if TARGETP.

Return the offset in seconds east of UTC, `local' for a floating
zone, or nil if the selected option is unset.  Cache the parsed
value of a string in INFO under the same key.

Signal `org-w3ctr-error' for an invalid value.  Integer offsets must
be whole minutes from -43200 to +50400 seconds inclusive."
  (declare (ftype (function (list &optional boolean) (or fixnum symbol)))
           (important-return-value t))
  (let* ((value (if targetp (t--pget info :html-export-timezone)
                  (t--pget info :html-timezone)))
         (parsed (and (stringp value) (t--timezone-to-offset value))))
    (cond
     (parsed (if targetp (t--pput info :html-export-timezone parsed)
               (t--pput info :html-timezone parsed)))
     ((memq value '(nil local)) value)
     ((and (fixnump value) (<= -43200 value 50400) (zerop (% value 60))) value)
     (t (t-error "Invalid %s format: %s"
                 (if targetp "export timezone" "timezone") value)))))

(defun t--resolve-timezones (info &optional notime)
  "Return the effective target offset and clock shift for INFO.

For fixed zones, return (OFFSET . DELTA) in seconds, where OFFSET is
the target offset east of UTC and DELTA is target minus source.
An unset target inherits the source.  A floating target gives (local . 0).

Signal `org-w3ctr-error' if the source is unset or either zone is
invalid.  A floating source with a fixed target also signals this
error, except when NOTIME is non-nil: a date-only attribute then
uses (local . 0)."
  (declare (ftype (function (list &optional boolean) cons))
           (important-return-value t))
  (let* ((source (or (t--read-timezone info)
                     (t-error "Invalid timezone: nil")))
         (target (or (t--read-timezone info t) source)))
    (cond
     ((eq target 'local) (cons 'local 0))
     ((fixnump source) (cons target (- target source)))
     (notime (cons 'local 0))
     (t (t-error "Cannot convert a floating source time to fixed offset %s"
                 target)))))

(defun t--datetime-format-string (offset)
  "Return a `format-time-string' format for an HTML datetime at OFFSET.

OFFSET is `local' for a floating time or a whole-minute offset in
seconds east of UTC.  The format is %FT%R followed by the literal
offset suffix: empty for `local', Z for zero, or a signed offset
such as +05:45."
  (declare (ftype (function ((or fixnum symbol)) string))
           (pure t) (important-return-value t))
  (cond
   ((eq offset 'local) "%FT%R")
   ((zerop offset) "%FT%RZ")
   (t (let ((minutes (/ (abs offset) 60)))
        (format "%%FT%%R%s%02d:%02d"
                (if (< offset 0) "-" "+")
                (/ minutes 60) (% minutes 60))))))

(defun t--format-datetime-value (time info)
  "Format the source clock time TIME as an HTML datetime under INFO.

TIME is an Emacs time value holding the source calendar and clock
fields encoded in UTC.  For example, noon is encoded as 12:00 UTC even when
the source zone is +08:00.  With UTC as the target, it renders as
04:00 with a Z suffix.  A floating target keeps the source clock time
and omits the suffix.  The result has minute precision.

Signal `org-w3ctr-error' if the zones in INFO cannot be resolved or
TIME cannot be converted or formatted."
  (declare (ftype (function (t list) string))
           (important-return-value t))
  (pcase-let* ((`(,offset . ,delta) (t--resolve-timezones info))
               (fmt (t--datetime-format-string offset)))
    (condition-case nil
        (format-time-string fmt (time-add time delta) t)
      (error (t-error "Invalid time value: %s" time)))))

(defun t--encode-timestamp (timestamp end zone)
  "Encode the start of TIMESTAMP in ZONE, or its end when END is non-nil.

Return an Emacs time value.  ZONE is t for UTC or a fixed offset in
seconds east of UTC.  A date without a clock time is encoded at
midnight in ZONE.

If `encode-time' signals \"Invalid time specification\", signal
`org-w3ctr-error' with the original timestamp text.  Propagate other
errors unchanged."
  (declare (ftype (function (t boolean t) t)) (important-return-value t))
  (let* ((properties (if end
                         '(:minute-end :hour-end :day-end :month-end :year-end)
                       '(:minute-start :hour-start :day-start :month-start
                                       :year-start)))
         (fields (mapcar (lambda (property)
                           (or (org-element-property property timestamp) 0))
                         properties)))
    (condition-case err
        (encode-time `(0 ,@fields nil -1 ,zone))
      (error
       (if (equal err '(error "Invalid time specification"))
           (t-error "Invalid timestamp: %s"
                    (org-element-property :raw-value timestamp))
         (signal err))))))

(defun t--timestamp-datetime-attr (timestamp info &optional end)
  "Return the HTML datetime attribute for TIMESTAMP under INFO.

Use the start of TIMESTAMP by default, or its end when END is non-nil.
The returned string includes the leading space and the quoted value.

Format a timed endpoint in the export time zone.  For a date-only
endpoint, validate the time zone options and use the source year,
month and day directly."
  (declare (ftype (function (t list &optional boolean) string))
           (important-return-value t))
  (if (org-element-property (if end :hour-end :hour-start) timestamp)
      (format " datetime=\"%s\""
              (t--format-datetime-value
               (t--encode-timestamp timestamp end t) info))
    ;; Validate and cache the zones even though the date needs no conversion.
    (ignore (t--resolve-timezones info t))
    (format " datetime=\"%04d-%02d-%02d\""
            (org-element-property (if end :year-end :year-start) timestamp)
            (org-element-property (if end :month-end :month-start) timestamp)
            (org-element-property (if end :day-end :day-start) timestamp))))

(defun t--prepare-timestamp-format (fmt offset timestamp)
  "Prepare FMT for displaying TIMESTAMP at source OFFSET in seconds.

For a nonzero OFFSET, expand %Z to a UTC name with a numeric offset.
For a floating time (nil OFFSET), signal `org-w3ctr-error' if FMT
requires a zone or an instant.  Preserve escaped percent signs."
  (declare (ftype (function (string (or null fixnum) t) string))
           (important-return-value t))
  (if (eql offset 0) fmt
    (let ((case-fold-search nil))
      (replace-regexp-in-string
       (rx "%" (group (* (any "_^#+0-"))) (group (* digit))
           (group (? (any "EO"))) (group (or (seq (* ":") "z") (any "%sZ"))))
       (lambda (directive)
         (let ((conversion (match-string 4 directive)))
           (cond
            ((equal conversion "%") directive)
            ((null offset)
             (t-error
              "Format %s requires a source offset for floating timestamp %s"
              directive (org-element-property :raw-value timestamp)))
            ((equal conversion "Z")
             ;; Apply flags to UTC and reserve six columns for %:z.
             ;; The UTC name is constant, so any instant will do.
             (let ((flags (match-string 1 directive))
                   (width (string-to-number (match-string 2 directive)))
                   (modifier (match-string 3 directive)))
               (concat (format-time-string
                        (format "%%%s%d%sZ" flags (max 0 (- width 6)) modifier)
                        0 '(0 "UTC"))
                       "%:z")))
            (t directive))))
       fmt t t))))

(defun t--format-timestamp-endpoint (timestamp fmt end offset)
  "Format TIMESTAMP with FMT at source OFFSET, using end fields if END.

OFFSET is in seconds east of UTC, or nil for a floating wall-clock
time.  Signal `org-w3ctr-error' if FMT needs an unspecified offset."
  (declare (ftype (function (t string boolean (or null fixnum)) string))
           (important-return-value t))
  (let* ((format (t--prepare-timestamp-format fmt offset timestamp))
         (zone (or offset 0))
         (time (t--encode-timestamp timestamp end zone)))
    (format-time-string format time (if (zerop zone) '(0 "UTC") zone))))

(defun t--format-timestamp-endpoints (timestamp fmt &optional end-fmt offset)
  "Format TIMESTAMP with FMT into one or two strings.

Use END-FMT (defaulting to FMT) for a range's end.  OFFSET is the
source offset in seconds or nil for floating time.
Signal `org-w3ctr-error' on an unknown timestamp type."
  (declare (ftype (function (t string &optional (or null string)
                               (or null fixnum)) list))
           (important-return-value t))
  (let ((type (org-element-property :type timestamp)))
    (pcase type
      ((or `active `inactive)
       (list (t--format-timestamp-endpoint timestamp fmt nil offset)))
      ((or `active-range `inactive-range)
       (list (t--format-timestamp-endpoint timestamp fmt nil offset)
             (t--format-timestamp-endpoint
              timestamp (or end-fmt fmt) t offset)))
      (_ (t-error "Unknown timestamp type: %s" type)))))

(defun t--timestamp-org-suffix (timestamp)
  "Return the Org repeater and warning text for TIMESTAMP.

Include the repeater deadline when present.  The result begins with a
space if nonempty and excludes the closing timestamp bracket."
  (declare (ftype (function (t) string)) (important-return-value t))
  (let ((interval
         (lambda (prefix value-key unit-key)
           (when-let* ((value (org-element-property value-key timestamp)))
             (let ((unit (org-element-property unit-key timestamp)))
               (format "%s%d%c" prefix value (aref (symbol-name unit) 0)))))))
    (concat
     (funcall interval
              (pcase (org-element-property :repeater-type timestamp)
                ('cumulate " +") ('catch-up " ++") ('restart " .+"))
              :repeater-value :repeater-unit)
     (funcall interval "/" :repeater-deadline-value :repeater-deadline-unit)
     (funcall interval
              (if (eq (org-element-property :warning-type timestamp) 'first)
                  " --" " -")
              :warning-value :warning-unit))))

(defun t--timestamp-org-text-parts (timestamp offset)
  "Render TIMESTAMP as Org syntax using source OFFSET in seconds.

A nil OFFSET denotes floating time.  Preserve Org's brackets, time
ranges, repeaters and warning periods.
Return a separate string for each endpoint of a date range, repeating
the parsed repeater and warning on both ends as Org does."
  (declare (ftype (function (t (or null fixnum)) list))
           (important-return-value t))
  (let* ((inactive (memq (org-element-property :type timestamp)
                         '(inactive inactive-range)))
         (range (org-element-property :range-type timestamp))
         (suffix (t--timestamp-org-suffix timestamp))
         (endpoint
          (lambda (end)
            (concat
             (if inactive "[" "<")
             (t--format-timestamp-endpoint
              timestamp (org-time-stamp-format
                         (org-element-property
                          (if end :hour-end :hour-start) timestamp)
                         'no-brackets)
              end offset)
             (when (eq range 'timerange)
               (format "-%02d:%02d" (org-element-property :hour-end timestamp)
                       (org-element-property :minute-end timestamp)))
             suffix (if inactive "]" ">")))))
    (if (eq range 'daterange)
        (list (funcall endpoint nil) (funcall endpoint t))
      (list (funcall endpoint nil)))))

(defun t--timestamp-split-range (timestamp text)
  "Return TIMESTAMP's display TEXT as a list of one or two strings.

For a range with two bracketed endpoints, split at the double hyphen
between them, keeping each endpoint's brackets.  Otherwise return a
one-element list containing TEXT."
  (declare (ftype (function (t string) list))
           (pure t) (important-return-value t))
  (if-let* (((memq (org-element-property :type timestamp)
                   '(active-range inactive-range)))
            (pos (string-match-p (rx (any "]>") "--" (any "[<")) text)))
      (list (substring text 0 (1+ pos)) (substring text (+ pos 3)))
    (list text)))

(defun t--checked-timestamp-formats (info)
  "Return the validated timestamp formats from INFO.

Signal `org-w3ctr-error' with the option value if it is malformed."
  (declare (ftype (function (list) t)) (important-return-value t))
  (let ((formats (t--pget info :html-timestamp-formats)))
    (unless (t--timestamp-formats-p formats)
      (t-error "Invalid timestamp formats: %s" formats))
    formats))

(defun t--timestamp-text-parts (timestamp fmts &optional offset)
  "Return a list of display strings for non-diary TIMESTAMP using FMTS.

FMTS is a validated value of `org-w3ctr-timestamp-formats'.
Use the source text for `raw'.  For nil, use Org syntax unless
`org-display-custom-times' selects `org-timestamp-custom-formats'.
With a format pair, choose the date or date-time format per endpoint.
OFFSET is the source offset in seconds east of UTC, or nil for
floating time.

A single timestamp produces one string.  Two bracketed endpoints
produce two strings.  A clock range within one pair of brackets
produces one string in raw or Org syntax, and two with a format pair."
  (declare (ftype (function (t t &optional (or null fixnum)) list))
           (important-return-value t))
  (cond
   ((eq fmts 'raw)
    (t--timestamp-split-range
     timestamp (or (org-element-property :raw-value timestamp) "")))
   ((and (null fmts) (not org-display-custom-times))
    (t--timestamp-org-text-parts timestamp offset))
   (t
    (let ((formats (or fmts org-timestamp-custom-formats)))
      (t--format-timestamp-endpoints
       timestamp
       (if (org-element-property :hour-start timestamp)
           (cdr formats) (car formats))
       (if (org-element-property :hour-end timestamp)
           (cdr formats) (car formats))
       offset)))))

(defun t--timestamp-clock-range-error (raw range-type)
  "Return the clock range error in timestamp text RAW, or nil if valid.

For a RANGE-TYPE of `daterange', reject a clock range in either
endpoint.  Otherwise check the end clock of each written time range."
  (declare (ftype (function (string symbol) (or null string)))
           (pure t) (important-return-value t))
  (let ((clock-range (rx (repeat 1 2 digit) ":" (= 2 digit) "-"
                         (group (repeat 1 2 digit)) ":" (group (= 2 digit)))))
    (if (eq range-type 'daterange)
        (when (string-match-p clock-range raw)
          "Clock range inside a date range")
      (save-match-data
        (let ((pattern (concat (rx blank) clock-range))
              (pos 0)
              reason)
          (while (and (not reason) (string-match pattern raw pos))
            (unless (and (< (string-to-number (match-string 1 raw)) 24)
                         (< (string-to-number (match-string 2 raw)) 60))
              (setq reason "Invalid timestamp"))
            (setq pos (match-end 0)))
          reason)))))

(defun t--check-timestamp (timestamp)
  "Check the dates and clock times of parsed non-diary TIMESTAMP.

Check both endpoints of a range.  Inspect the source text for invalid
end times that Org can discard and for clock ranges nested in date
ranges.

Return nil on success.  Signal `org-w3ctr-error' with the original
timestamp text and, when available, its source line."
  (declare (ftype (function (t) null)))
  (let* ((raw (org-element-property :raw-value timestamp))
         (invalid
          (lambda (&optional reason)
            (let ((line (t--node-line-number
                         timestamp (org-element-property :begin timestamp))))
              (t-error "%s%s: %s" (or reason "Invalid timestamp")
                       (if line (format " at line %d" line) "") raw)))))
    (dolist (end (if (memq (org-element-property :type timestamp)
                           '(active-range inactive-range))
                     '(nil t) '(nil)))
      (let ((year (org-element-property
                   (if end :year-end :year-start) timestamp))
            (month (org-element-property
                    (if end :month-end :month-start) timestamp))
            (day (org-element-property
                  (if end :day-end :day-start) timestamp))
            (hour (org-element-property
                   (if end :hour-end :hour-start) timestamp))
            (minute (org-element-property
                     (if end :minute-end :minute-start) timestamp)))
        (unless (and (> year 0) (<= 1 month 12)
                     (<= 1 day (date-days-in-month year month))
                     (or (null hour) (<= 0 hour 23))
                     (or (null minute) (<= 0 minute 59)))
          (funcall invalid))))
    (when-let* (raw (reason (t--timestamp-clock-range-error
                             raw
                             (org-element-property :range-type timestamp))))
      (funcall invalid reason))))

(defun t-timestamp-default-format-function (timestamp info)
  "Render TIMESTAMP as HTML using the export options in INFO.

Use `org-w3ctr-timestamp-formats' for the visible text.  Render diary
timestamps as text.  For ordinary timestamps, wrap each display part
in a <time> element.  A clock range displayed as one part uses its
start for the datetime attribute.  Join two elements with an en dash
when `:with-special-strings' is non-nil, or with \"--\" otherwise.

A date-only endpoint keeps its source calendar date.  A timed endpoint
uses the export time zone for its datetime attribute.

Signal `org-w3ctr-error' for invalid timestamp formats, invalid dates
or clock times, or a clock range nested in a date range.

This is the default value of `org-w3ctr-timestamp-format-function'."
  (declare (ftype (function (t list) string))
           (important-return-value t))
  (let* ((formats (t--checked-timestamp-formats info))
         (raw (eq formats 'raw))
         (render-text (if raw #'t--encode-plain-text
                        (lambda (text) (t-plain-text text info)))))
    (if (eq (org-element-property :type timestamp) 'diary)
        (funcall render-text
                 (if raw (or (org-element-property :raw-value timestamp) "")
                   (org-element-timestamp-interpreter timestamp :nothing)))
      (t--check-timestamp timestamp)
      ;; Org can fill a date-only end with the starting clock time.
      ;; Consult the endpoint itself before choosing its attribute and
      ;; display formats.  Keep the parsed tree intact for other users.
      (when-let* (((eq (org-element-property :range-type timestamp)
                       'daterange))
                  ((org-element-property :hour-end timestamp))
                  (raw-text (org-element-property :raw-value timestamp))
                  (end-text
                   (cadr (t--timestamp-split-range timestamp raw-text)))
                  ((null
                    (decoded-time-hour (org-parse-time-string end-text t)))))
        (setq timestamp (org-element-copy timestamp))
        (org-element-put-property timestamp :hour-end nil)
        (org-element-put-property timestamp :minute-end nil))
      ;; Formatting the first attribute validates and caches both timezones
      ;; before the display formatter uses the source offset.
      (let* ((start-attr (t--timestamp-datetime-attr timestamp info))
             (source (t--pget info :html-timezone))
             (parts (t--timestamp-text-parts timestamp formats
                                             (and (fixnump source) source))))
        (concat "<time" start-attr ">"
                (funcall render-text (car parts)) "</time>"
                (when (cdr parts)
                  (concat (if (t--pget info :with-special-strings)
                              "&#x2013;" "--")
                          "<time" (t--timestamp-datetime-attr timestamp info t)
                          ">"
                          (funcall render-text (cadr parts)) "</time>")))))))

(defun t-timestamp (timestamp _contents info)
  "Transcode TIMESTAMP to HTML using the formatter in INFO.

CONTENTS is ignored.  Call `:html-timestamp-format-function' with
TIMESTAMP and INFO and return its string directly as HTML.  An empty
string omits the timestamp.

Signal `org-w3ctr-error' if the formatter is not a function or its
return value is not a string."
  (declare (ftype (function (t t list) string))
           (important-return-value t))
  (let ((fun (t--pget info :html-timestamp-format-function)))
    (unless (functionp fun)
      (t-error "Invalid timestamp format function: %S" fun))
    (let ((out (funcall fun timestamp info)))
      (unless (stringp out)
        (t-error "Timestamp format function returned a non-string: %S" out))
      out)))

;;;; Link

;; See (info "(org)Hyperlinks") and (info "(org)Images")
;; Options:
;; - :html-link-org-files-as-html  (`org-w3ctr-link-org-files-as-html')
;; - :html-inline-images           (`org-w3ctr-inline-images')
;; - :html-inline-image-rules      (`org-w3ctr-inline-image-rules')
;; - :html-extension               (`org-w3ctr-extension')
;; - :html-external-link-function (`org-w3ctr-external-link-function')

(defun t--link-image-p (link info)
  "Return non-nil when LINK should be exported as an inline image.

INFO is the info plist.  It must enable `:html-inline-images'.
LINK must have no description and match `:html-inline-image-rules'
as checked by `org-export-inline-image-p'."
  (declare (ftype (function (t list) t))
           (important-return-value t))
  (and (t--pget info :html-inline-images)
       (org-export-inline-image-p
        link (t--pget info :html-inline-image-rules))))

(defun t--format-image (source &optional attrs)
  "Return an <img> element for image URL SOURCE, with IR alist ATTRS.

When ATTRS has no `alt' entry, default to \"\" (the decorative-image
marker, rather than leaking a file name or URI tail).  An `alt' entry
in ATTRS replaces that default (a nil value omits `alt', matching
ox-html).  ATTRS, the <img> half from `org-w3ctr--split-img-attrs',
follows `src'.  Both `src' and attribute values are attribute-escaped."
  (declare (ftype (function (string &optional list) string))
           (pure t) (important-return-value t))
  (format "<img%s>"
          (t--format-attrs
           (cons (cons "src" source)
                 (if (assoc "alt" attrs) attrs
                   (cons '("alt" . "") attrs))))))

(defun t--html-file-suffix (extension)
  "Return the file name suffix for the HTML EXTENSION override.
Nil uses `org-w3ctr-extension', defaulting to \"html\".  Add a leading
dot only for a non-empty extension.  Signal `org-w3ctr-error' if the
resolved extension fails `org-w3ctr--extension-p'."
  (declare (ftype (function (t) string)) (important-return-value t))
  (let ((ext (or extension t-extension "html")))
    (unless (t--extension-p ext)
      (cond ((not (stringp ext))
             (t-error "Invalid :html-extension: %S" ext))
            ((string-prefix-p "." ext)
             (t-error "Invalid :html-extension (no leading dot): %S" ext))
            (t (t-error "Invalid :html-extension (slash, backslash or NUL): %S" ext))))
    (if (string-empty-p ext) "" (concat "." ext))))

(defun t--link-org-files-as-html (raw-path info)
  "Rewrite a \".org\" extension in RAW-PATH to INFO's `:html-extension'.

Rewrite only when `:html-link-org-files-as-html' in INFO is non-nil
and RAW-PATH ends with a \".org\" extension, ignoring case.
Return RAW-PATH otherwise."
  (declare (ftype (function (string list) string))
           (important-return-value t))
  (if (and (t--pget info :html-link-org-files-as-html)
           (string-suffix-p ".org" raw-path t)
           (file-name-extension raw-path))
      (concat (file-name-sans-extension raw-path)
              (t--html-file-suffix (t--pget info :html-extension)))
    raw-path))

(defun t-external-link-default-function (type raw-path path option _info)
  "Default resolver for cross-file links with a target fragment.

TYPE is `file' or `id', RAW-PATH is the target Org file path, PATH is
the converted HTML path, OPTION is the search option (for `file') or
Org ID (for `id'), and INFO is the info plist.

For a `file' link with a \"#CUSTOM_ID\" search option, validate the ID
and append it to PATH as a URL-encoded fragment.  Signal
`org-w3ctr-error' for an invalid ID, any other `file' search option,
or a cross-file `id' link."
  (declare (ftype (function (symbol string string string list) string))
           (important-return-value t))
  (cond
   ((and (eq type 'file) (string-prefix-p "#" option))
    (let ((id (t--check-id (substring option 1) "CUSTOM_ID")))
      (concat path "#" (t--encode-fragment id))))
   ((eq type 'file)
    (t-error
     (concat "Cross-file link %s::%s requires a `#custom-id' fragment "
             "or a custom `org-w3ctr-external-link-function'")
     raw-path option))
   (t
    (t-error
     (concat "Cross-file id: link %s (%s) requires a `#custom-id' file "
             "link or a custom `org-w3ctr-external-link-function'")
     option raw-path))))

(defun t--resolve-external-link (type raw-path path option info)
  "Return the URL resolved by `org-w3ctr-external-link-function'.
Pass TYPE, RAW-PATH, PATH, OPTION and INFO to the resolver.
Signal `org-w3ctr-error' if the resolver is not a function or its
result is not a string."
  (declare (ftype (function (symbol string string string list) string))
           (important-return-value t))
  (let ((resolver (t--pget info :html-external-link-function)))
    (unless (functionp resolver)
      (t-error "Invalid :html-external-link-function: %S" resolver))
    (let ((href (funcall resolver type raw-path path option info)))
      (unless (stringp href)
        (t-error "External link resolver returned %S for %s; expected a URL string"
                 href (if (eq type 'file) (concat "file:" raw-path "::" option)
                        (format "id:%s (%s)" option raw-path))))
      href)))

(defconst t--file-url-path-chars
  (let ((chars (copy-sequence url-path-allowed-chars)))
    (aset chars ?% nil)
    chars)
  "Allowed URI bytes in a literal file path.")

(defun t--file-link-url (filename info)
  "Return the URL for literal file name FILENAME under INFO.
Rewrite the Org extension before encoding the file path.  Keep the
scheme and authority of absolute file URLs.  Encode colons in
relative paths so they cannot introduce a scheme."
  (declare (ftype (function (string list) string))
           (important-return-value t))
  (let ((url (t--link-org-files-as-html (org-export-file-uri filename) info)))
    (if (file-name-absolute-p filename)
        (let ((start (or (string-search "/" url (length "file://"))
                         (length url))))
          (concat (substring url 0 start)
                  (url-hexify-string (substring url start)
                                     t--file-url-path-chars)))
      (string-replace ":" "%3A" (url-hexify-string url t--file-url-path-chars)))))

(defun t--link-path (link info)
  "Return the URL string for LINK under INFO.

INFO is the info plist.  A file link keeps a relative path or becomes
a \"file://\" URI (see `org-export-file-uri'), with its \".org\"
extension rewritten to `:html-extension' (default \"html\") when
requested.  Percent-encode the file path before passing it to
`:html-external-link-function' to resolve a search option.  Other
link types get their \"TYPE:\" prefix and URL encoding."
  (declare (ftype (function (t list) string))
           (important-return-value t))
  (let ((type (org-element-property :type link))
        (raw-path (org-element-property :path link)))
    (if (not (string= "file" type))
        (url-encode-url (concat type ":" raw-path))
      ;; ox-html's `:html-link-home' / `:html-link-use-abs-url'
      ;; rewriting is deliberately omitted.
      (let* ((rel-path (org-export-file-relative-name-maybe
                        raw-path (t--pget info :base-directory)))
             (path (t--file-link-url rel-path info))
             (option (org-element-property :search-option link)))
        (if (not option)
            path
          (t--resolve-external-link 'file raw-path path option info))))))

(defun t--check-link-description (link info)
  "Signal `org-w3ctr-error' for invalid content in LINK's description.
Use the first snippet or image conflict recorded in export INFO.
Return nil when no conflict was recorded."
  (declare (ftype (function (t list) null)))
  (when-let* ((entry (assq link (t--pget info :html-link-description-errors))))
    (let* ((snippet (cadr entry))
           (source (or snippet link))
           (line (t--node-line-number source (org-element-property :begin source))))
      (t-error "%s%s: Invalid %s in link description for %S"
               (if snippet "@@d snippet" "Image")
               (if line (format " at line %d" line) "")
               (caddr entry) (org-element-property :raw-link link)))))

(defun t--link-radio (link desc info)
  "Transcode a radio link LINK with description DESC.

DESC is the transcoded description, or nil.  INFO is the info plist.
Return an <a> element pointing to the resolved target, or DESC (\"\"
when nil) if the target was not exported."
  (declare (ftype (function (t (or null string) list) string))
           (important-return-value t))
  (let ((destination (org-export-resolve-radio-link link info)))
    (if (not (and destination (t--link-destination-visible-p destination info)))
        (or desc "")
      (t--check-link-description link info)
      (format "<a href=\"#%s\">%s</a>"
              (t--encode-fragment (t--reference destination info))
              (or desc "")))))

(defun t--link-target (destination desc info)
  "Transcode a link to a local DESTINATION with HTML description DESC.

INFO is the export plist.  Signal `org-w3ctr-error' when DESC is nil
or blank, or when DESTINATION is hidden or emits no id."
  (declare (ftype (function (t (or null string) list) string))
           (important-return-value t))
  ;; Org can resolve names on nodes that never reach a transcoder.
  ;; Check before allocating an ID in the reference registry.
  (let* ((visible (and (org-export-transcoder destination info)
                       (t--link-destination-visible-p destination info)))
         (id (and visible (t--element-id destination info t))))
    (unless id
      (let ((line (t--node-line-number
                   destination (org-element-property :begin destination))))
        (t-error (if visible "Link target %s%s has no id"
                   "Cannot link to unexported %s%s")
                 (org-element-type destination)
                 (if line (format " at line %d" line) ""))))
    (unless (t--nw-p desc)
      (t-error "Link to %s #%s requires a description"
               (org-element-type destination) id))
    (format "<a href=\"#%s\">%s</a>"
            (t--encode-fragment id)
            desc)))

(defun t--headline-id-tables (info)
  "Return an alist of headline indexes keyed by `:ID' and `:CUSTOM_ID'.

Build both hash tables on first use and cache them in INFO.  Each
maps a property value to the first exported headline with that value."
  (declare (ftype (function (list) list)) (important-return-value t))
  (or (t--pget info :html-headline-id-tables)
      (let ((tables (list (cons :ID (make-hash-table :test #'equal))
                          (cons :CUSTOM_ID (make-hash-table :test #'equal)))))
        (org-element-map (t--pget info :parse-tree) 'headline
          (lambda (headline)
            (dolist (entry tables)
              (when-let* ((value (org-element-property (car entry) headline))
                          ((not (gethash value (cdr entry)))))
                (puthash value headline (cdr entry)))))
          info)
        (when info (t--pput info :html-headline-id-tables tables))
        tables)))

;; FIXME: Upstream `org-export-resolve-id-link' puts `:ID' and
;; `:CUSTOM_ID' into the same `:id-local-cache' table and also falls
;; back to `:id-alist' for `custom-id' links.  Report upstream and
;; remove this workaround once fixed.
(defun t--resolve-id-link (link info)
  "Resolve an \"id\" or \"custom-id\" LINK in INFO.

Match `:CUSTOM_ID' for \"custom-id\" links, and `:ID' (falling back
to `:id-alist' for cross-file targets) for \"id\" links.  Signal
`org-link-broken' if no match is found."
  (declare (ftype (function (t list) t))
           (important-return-value t))
  (let* ((type (org-element-property :type link))
         (id (org-element-property :path link))
         (prop (if (string= type "custom-id") :CUSTOM_ID :ID)))
    (or (gethash id (alist-get prop (t--headline-id-tables info)))
        (and (string= type "id")
             (cdr (assoc id (t--pget info :id-alist))))
        (signal 'org-link-broken (list id)))))

(defun t--link-dispatch (link desc info)
  "Transcode LINK resolved through its ID, custom ID or fuzzy target.

DESC is the link description, or nil.  INFO is the info plist."
  (declare (ftype (function (t (or null string) list) string))
           (important-return-value t))
  (let* ((type (org-element-property :type link))
         (destination (if (string= type "fuzzy")
                          (org-export-resolve-fuzzy-link link info)
                        (t--resolve-id-link link info))))
    (pcase (org-element-type destination)
      (`plain-text
       ;; Cross-file id: link: destination is the target file path.
       ;; Delegate to `:html-external-link-function'.
       (let* ((rel-path (org-export-file-relative-name-maybe
                         destination (t--pget info :base-directory)))
              (path (t--file-link-url rel-path info))
              (href (t--resolve-external-link
                     'id destination path (org-element-property :path link) info)))
         (format "<a href=\"%s\">%s</a>"
                 (t--encode-plain-text* href)
                 (or desc (t--encode-plain-text destination)))))
      (_ (t--link-target destination desc info)))))

(defun t--link-coderef (label desc info &optional link)
  "Transcode the code-reference link [[(LABEL)]].

Use INFO to find the block that defines LABEL.  All labels in that
block link to its HTML id.

Use the nonblank HTML description DESC verbatim as the link text.
When the caller passes nil for an absent or blank description,
display LABEL.

Signal `org-w3ctr-error' if LABEL is invalid, no block defines it,
or the defining block has no id.  When supplied, LINK provides the
source position for errors."
  (declare (ftype (function (string (or null string) list &optional t) string))
           (important-return-value t))
  (unless (string-match-p t--coderef-label-regexp label)
    (t-error "Invalid code reference label: %s%s" label (t--coderef-where link)))
  (let ((block (or (t--coderef-block label info)
                   (t-error "No example or source block defines (ref:%s)%s"
                            label (t--coderef-where link)))))
    (let ((id (or (t--element-id block info)
                  (let ((where (t--coderef-where block)))
                    (t-error "Code reference %s%s is in a block with no id%s"
                             label (t--coderef-where link)
                             (if (string-empty-p where) ""
                               (concat " (block" where ")")))))))
      (format "<a href=\"#%s\" class=\"coderef\">%s</a>"
              (t--encode-fragment id) (or desc label)))))

(defun t--link-external (path desc)
  "Transcode an external or file link with URL PATH and description DESC.

DESC is the already transcoded HTML description, or nil.
When DESC is nil, HTML-escaped PATH doubles as the description; PATH
itself is attribute-escaped for `href'."
  (declare (ftype (function (string (or null string)) string))
           (pure t) (important-return-value t))
  (format "<a href=\"%s\">%s</a>"
          (t--encode-plain-text* path)
          (or desc (t--encode-plain-text path))))

(defun t--link-img-attrs (link info)
  "Return the <img> attributes for LINK in a standalone image paragraph.

Use INFO to determine whether the paragraph is a standalone image.
For a clickable image, LINK is the inner image link.  Record any
interactive image attributes against the outer link for validation.
Return nil for an inline image in ordinary text."
  (declare (ftype (function (t list) list))
           (important-return-value t))
  (when-let* ((paragraph (org-element-lineage link '(paragraph)))
              (_ (t-standalone-image-p paragraph info))
              (attrs (car (t--standalone-img-attrs paragraph))))
    (when-let* ((outer (org-element-parent link))
                (_ (org-element-type-p outer 'link))
                (problem (t--link-element-problem "img" attrs)))
      (t--record-link-problem outer problem info))
    attrs))

(defun t-link (link desc info)
  "Transcode a LINK object from Org to HTML.

DESC is the transcoded description or nil.  Treat a blank description
as absent.  INFO is the info plist.

Return a custom protocol's result when it handles LINK, an <img> for
an inline image, or an <a> for an ordinary link.  For an unexported
radio target, return the description or an empty string.
Signal `org-w3ctr-error' if a structured snippet or image would
place an anchor, interactive content or tabindex inside a link.
Org handles unresolved internal links according to `:with-broken-links'."
  (declare (ftype (function (t (or null string) list) string))
           (important-return-value t))
  (let ((type (org-element-property :type link))
        (desc (t--nw-p desc)))
    (cond
     ;; Link type is handled by a special function.
     ((org-export-custom-protocol-maybe link desc 'w3ctr info))
     ;; Image file.
     ((t--link-image-p link info)
      (t--format-image (t--link-path link info)
                       (t--link-img-attrs link info)))
     ;; Radio target.
     ((string= type "radio")
      (t--link-radio link desc info))
     (t
      ;; Resolve first so Org retains its policy for broken links.
      (prog1
          (cond
           ((member type '("custom-id" "fuzzy" "id"))
            (t--link-dispatch link desc info))
           ((string= type "coderef")
            (t--link-coderef (org-element-property :path link) desc info link))
           (t (t--link-external (t--link-path link info) desc)))
        (when desc (t--check-link-description link info)))))))

;;; Headline and Section

;;;; Section

;; Malformed headline levels (e.g., ** before *) are exported as-is,
;; matching ox-html.
(defun t-section (section contents info)
  "Transcode a SECTION element from Org to HTML.

CONTENTS holds the contents of the section and INFO is the
export options plist.

A section inside a headline returns CONTENTS as-is.  The zeroth
section, the one outside any headline, returns nil and stores
CONTENTS in the `:zeroth-section-output' key of INFO, so the
template can place it before the table of contents."
  (declare (ftype (function (t (or null string) list) (or null string)))
           (important-return-value t))
  (if (org-element-lineage section 'headline)
      contents
    (t--pput info :zeroth-section-output contents)
    nil))

;;;; Todo

;; Options:
;; - `org-done-keywords'
;; - :with-todo-keywords (`org-export-with-todo-keywords')
;; - :html-todo-kwd-class-prefix (`org-w3ctr-todo-kwd-class-prefix')
;; - :html-todo-format-function (`org-w3ctr-todo-format-function')

(defun t--fix-class-name (kwd)
  "Turn KWD into a valid CSS class name fragment.

Replace any character outside ASCII letters, digits, and \"_\"
with \"_\"."
  (declare (ftype (function (string) string))
           (pure t) (important-return-value t))
  (replace-regexp-in-string "[^a-zA-Z0-9_]" "_" kwd nil t))

(defvar t--todo-type nil
  "Parsed TODO type of the headline being formatted, either `todo' or `done'.
Nil outside headline formatting.")

(defun t-todo-default-format-function (todo info)
  "Format the transcoded TODO keyword as a <span> using export INFO.

Use the headline's parsed TODO type for the status class.  When called
without a headline type, recognize done keywords in `org-done-keywords'."
  (declare (ftype (function (string list) string))
           (important-return-value t))
  (let* ((donep (if t--todo-type
                    (eq t--todo-type 'done)
                  (or (member todo org-done-keywords)
                      (seq-some (lambda (kwd)
                                  (equal todo (t--encode-plain-text kwd)))
                                org-done-keywords))))
         (class (concat (if donep "done " "todo ")
                        (t--pget info :html-todo-kwd-class-prefix)
                        (t--fix-class-name todo))))
    (format "<span class=\"%s\">%s</span>" (t--encode-plain-text* class) todo)))

(defun t--todo (todo todo-type info)
  "Format the transcoded keyword TODO of type TODO-TYPE using INFO.

Return HTML, or nil when TODO is absent or the formatter omits it.
Signal `org-w3ctr-error' for an invalid formatter or return value."
  (declare (ftype (function ((or null string) symbol list) (or null string)))
           (important-return-value t))
  (when todo
    (let ((formatter (t--pget info :html-todo-format-function))
          (t--todo-type todo-type))
      (unless (functionp formatter)
        (t-error "Invalid :html-todo-format-function for %S: %S" todo formatter))
      (let ((html (funcall formatter todo info)))
        (unless (string-or-null-p html)
          (t-error "TODO formatter for %S returned %S; expected HTML or nil"
                   todo html))
        html))))

;;;; Priority

;; Options:
;; - :with-priority (`org-export-with-priority')
;; - :html-priority-format-function (`org-w3ctr-priority-format-function')

(defun t-priority-default-format-function (priority _info)
  "Render PRIORITY in brackets inside a <span> of class \"priority\".

PRIORITY is an integer representing a number from 0 to 64 or a letter
from A to Z.  Return nil for a nil PRIORITY.  Signal `org-w3ctr-error'
for an invalid value.  INFO is the unused export plist."
  (declare (ftype (function ((or null fixnum) list) (or null string)))
           (important-return-value t))
  (when priority
    (unless (org-priority-valid-value-p priority t)
      (t-error "Invalid priority value: %S" priority))
    (format "<span class=\"priority\">[%s]</span>"
            (org-priority-to-string priority))))

(defun t--priority (priority info)
  "Format PRIORITY into HTML.

Use the formatter in INFO.  Return nil when PRIORITY is absent or the
formatter omits it.  Signal `org-w3ctr-error' for an invalid formatter
or return value."
  (declare (ftype (function ((or null fixnum) list) (or null string)))
           (important-return-value t))
  (when priority
    (let ((formatter (t--pget info :html-priority-format-function)))
      (unless (functionp formatter)
        (t-error "Invalid :html-priority-format-function for %S: %S"
                 priority formatter))
      (let ((html (funcall formatter priority info)))
        (unless (string-or-null-p html)
          (t-error "Priority formatter for %S returned %S; expected HTML or nil"
                   priority html))
        html))))

;;;; Tags

;; Options:
;; - :with-tags (`org-export-with-tags')
;; - :html-tags-format-function (`org-w3ctr-tags-format-function')
;; - :html-tag-class-prefix (`org-w3ctr-tag-class-prefix')

(defun t-tags-default-format-function (tags info)
  "Render the raw strings in TAGS as a <span> of class \"tag\".

Use `:html-tag-class-prefix' from INFO for each tag's class.  Keep
the tags in order and separate them with nonbreaking spaces.
Return nil when TAGS is empty."
  (declare (ftype (function (list list) (or null string)))
           (important-return-value t))
  (when tags
    (let ((prefix (t--pget info :html-tag-class-prefix)))
      (format "<span class=\"tag\">%s</span>"
              (mapconcat
               (lambda (tag)
                 (format "<span class=\"%s\">%s</span>"
                         (t--encode-plain-text*
                          (concat prefix (t--fix-class-name tag)))
                         (t--encode-plain-text tag)))
               tags "&#xa0;")))))

(defun t--tags (tags info)
  "Format TAGS into HTML.

TAGS is a list of raw tag strings.  Use the formatter in INFO.
Return nil when TAGS is empty or the formatter omits the tags.
Signal `org-w3ctr-error' for an invalid formatter or return value."
  (declare (ftype (function (list list) (or null string)))
           (important-return-value t))
  (when tags
    (let ((formatter (t--pget info :html-tags-format-function)))
      (unless (functionp formatter)
        (t-error "Invalid :html-tags-format-function for %S: %S" tags formatter))
      (let ((html (funcall formatter tags info)))
        (unless (string-or-null-p html)
          (t-error "Tags formatter for %S returned %S; expected HTML or nil"
                   tags html))
        html))))

;;;; Headline

;; Options:
;; - :html-headline-format-function (`org-w3ctr-headline-format-function')
;; - :html-toplevel-hlevel (`org-w3ctr-toplevel-hlevel')
;; - :html-honor-ox-headline-levels (`org-w3ctr-honor-ox-headline-levels')
;; - :html-container (`org-w3ctr-container-element')
;; - :html-self-link-headlines (`org-w3ctr-self-link-headlines')
;; - :html-heading-format-function (`org-w3ctr-heading-format-function')
;; - :headline-levels (`org-export-headline-levels')
;; - :headline-offset (internal)
;; - :section-numbers (`org-export-with-section-numbers')
;; - `org-footnote-section'

(defun t-headline-default-format-function
    (todo todo-type priority text tags info)
  "Format a headline from its todo, priority, text, and tags.

See `org-w3ctr-headline-format-function' for details and the
description of TODO, TODO-TYPE, PRIORITY, TEXT, TAGS, and INFO
arguments."
  (declare (ftype (function ((or null string) symbol
                             (or null fixnum) (or null string) list list)
                            string))
           (important-return-value t))
  (let ((todo (t--nw-p (t--todo todo todo-type info)))
        (priority (t--nw-p (t--priority priority info)))
        (tags (t--nw-p (t--tags tags info))))
    (concat todo (and todo " ")
            priority (and priority " ")
            text (and tags "&#xa0;&#xa0;&#xa0;") tags)))

(defun t--build-bare-headline (headline text info)
  "Build the inner HTML content of HEADLINE from TEXT and INFO.

HEADLINE is the headline element and TEXT its already-exported title.
Extract the TODO keyword, its type, priority, and tags from HEADLINE,
then call the function in `:html-headline-format-function' with
`(TODO TODO-TYPE PRIORITY TEXT TAGS INFO)'.  Return the formatted HTML
string that function returns.  Signal `org-w3ctr-error' for an invalid
formatter or non-string return value."
  (declare (ftype (function (t string list) string))
           (important-return-value t))
  (let* ((todo (and-let* (((t--pget info :with-todo-keywords))
                          (kwd (org-element-property :todo-keyword headline)))
                 (org-export-data kwd info)))
         (todo-type (and todo (org-element-property :todo-type headline)))
         (priority (and (t--pget info :with-priority)
                        (org-element-property :priority headline)))
         (with-tags (t--pget info :with-tags))
         (tags (and with-tags
                    (not (and (eq with-tags 'not-in-toc)
                              (eq (t--pget info :back-end) t--toc-entry-backend)))
                    (org-export-get-tags headline info)))
         (formatter (t--pget info :html-headline-format-function)))
    (unless (functionp formatter)
      (t-error "Invalid :html-headline-format-function: %S" formatter))
    (let ((html (funcall formatter todo todo-type priority text tags info)))
      (unless (stringp html)
        (t-error "Headline formatter returned %S; expected HTML string" html))
      html)))

(defun t--build-base-headline (headline info)
  "Build a standard headline string for the document body.

HEADLINE is the headline element and INFO is the info plist.  Extract
the main title from HEADLINE, format it for export, and pass it to
`org-w3ctr--build-bare-headline' to be combined with other components
like TODO keywords and tags."
  (declare (ftype (function (t list) string))
           (important-return-value t))
  (let ((text (org-export-data
               (org-element-property :title headline) info)))
    (t--build-bare-headline headline text info)))

(defun t--get-headline-hlevel (headline info)
  "Calculate the absolute HTML heading level for HEADLINE.

HEADLINE is the headline element and INFO is the info plist.  Compute
the final HTML heading level based on HEADLINE's relative level within
the Org document and the value of `:html-toplevel-hlevel'.  The formula
used is:
  (relative + top-level - 1).

Signal `org-w3ctr-error' when `:html-toplevel-hlevel' is not an
integer between 2 and 6."
  (declare (ftype (function (t list) fixnum))
           (important-return-value t))
  (let ((top-level (t--pget info :html-toplevel-hlevel))
        (relative (org-export-get-relative-level headline info)))
    (unless (and (integerp top-level) (<= 2 top-level 6))
      (t-error "Invalid HTML top level: %S" top-level))
    (+ relative top-level -1)))

(defun t--low-level-headline-p (headline info)
  "Return t if HEADLINE should be rendered as a low-level list item.

HEADLINE is the headline element and INFO is the info plist.  A
headline is low-level when its h-level exceeds 6, keeping the output
within <h2>-<h6>.  When `:html-honor-ox-headline-levels' is non-nil,
`org-export-low-level-p' also applies, so a headline whose relative
level exceeds `:headline-levels' is low-level too: that option can move
the cutoff earlier but never past h6.  Return nil otherwise."
  (declare (ftype (function (t list) boolean))
           (important-return-value t))
  (let ((hlevel (t--get-headline-hlevel headline info)))
    (if (or (> hlevel 6)
            (and (t--pget info :html-honor-ox-headline-levels)
                 (org-export-low-level-p headline info)))
        t)))

(defun t--headline-class (value)
  "Validate and normalize a headline CSS class attribute VALUE.

VALUE is a string of whitespace-separated CSS class names, or nil.
Return the class names joined by single spaces, or nil when VALUE is
nil or whitespace-only.  Signal `org-w3ctr-error' when any token is
not a valid unescaped CSS identifier."
  (declare (ftype (function ((or null string)) (or null string)))
           (important-return-value t))
  (when value
    (when-let* ((tokens (split-string value "[ \t\n\f\r]+" t)))
      (dolist (tok tokens)
        (unless (string-match-p
                 "\\`\\(?:--\\|-?[[:alpha:]_]\\)[[:alnum:]_-]*\\'"
                 tok)
          (t-error "Invalid CSS class name %S in %S" tok value)))
      (mapconcat #'identity tokens " "))))

(defun t--low-level-list-boundary-p (headline numberedp step info)
  "Return t if HEADLINE starts or ends a low-level list.

NUMBEREDP is non-nil for an ordered list.  STEP finds the previous
or next exportable sibling given a headline and the export plist INFO.
Skip footnote sections, which produce no list items.  Only a visible
sibling at the same level with matching numbering shares the list."
  (declare (ftype (function (t t function list) boolean))
           (important-return-value t))
  (let ((sibling (funcall step headline info)))
    (while (and (org-element-type-p sibling 'headline)
                (org-element-property :footnote-section-p sibling))
      (setq sibling (funcall step sibling info)))
    (or (not (org-element-type-p sibling 'headline))
        (not (eql (org-element-property :level headline)
                  (org-element-property :level sibling)))
        (and (xor numberedp (org-export-numbered-headline-p sibling info)) t))))

(defun t--build-low-level-headline (headline contents info)
  "Transcode a low-level headline into an HTML list item (`<li>').

HEADLINE is the headline element, CONTENTS its transcoded contents,
and INFO the info plist.  Render headlines that are too deep to become
standard <hN> tags.  Consecutive visible siblings at the same level
with the same numbering kind share an `<ol>' or `<ul>'.  Footnote
sections do not interrupt a list.

The list type (`<ol>' vs. `<ul>') is determined by whether section
numbering is active.  The reference id and `:HTML_CONTAINER_CLASS:'
become attributes of the `<li>'; when `:HTML_HEADLINE_CLASS:' is set,
the headline text is wrapped in a `<span>' with that class."
  (declare (ftype (function (t (or null string) list) string))
           (important-return-value t))
  (let* ((numberedp (org-export-numbered-headline-p headline info))
         (tag (if numberedp "ol" "ul"))
         (openp (t--low-level-list-boundary-p
                 headline numberedp #'org-export-get-previous-element info))
         (closep (t--low-level-list-boundary-p
                  headline numberedp #'org-export-get-next-element info))
         (text (t--build-base-headline headline info))
         (id (t--encode-plain-text* (t--reference headline info)))
         (c-cls (t--headline-class
                 (org-element-property :HTML_CONTAINER_CLASS headline)))
         (h-cls (t--headline-class
                 (org-element-property :HTML_HEADLINE_CLASS headline))))
    (concat
     (and openp (format "<%s>\n" tag))
     (format "<li id=\"%s\"%s>" id
             (or (and c-cls (format " class=\"%s\"" c-cls)) ""))
     (if h-cls (format "<span class=\"%s\">%s</span>" h-cls text) text)
     (when-let* ((c (t--nw-trim contents))) (concat "<br>\n" c "\n"))
     "</li>\n"
     (and closep (format "</%s>\n" tag)))))

(defun t--headline-container (headline info)
  "Return the HTML container tag name for HEADLINE.

HEADLINE is the headline element, INFO the export plist.  Return
HEADLINE's `:HTML_CONTAINER:' property when set, else the
`:html-container' option from INFO, else \"div\".  Signal
`org-w3ctr-error' for a tag that `org-w3ctr-container-element'
does not support."
  (declare (ftype (function (t list) string))
           (important-return-value t))
  (let ((tag (or (org-element-property :HTML_CONTAINER headline)
                 (t--pget info :html-container)
                 "div")))
    (unless (t--headline-container-tag-p tag)
      (let ((line (t--node-line-number
                   headline (org-element-property :begin headline))))
        (t-error "Invalid HTML container tag: %S%s" tag
                 (if line (format " at line %d" line) ""))))
    tag))

(defun t--headline-self-link (id info)
  "Return the self-link for the headline identified by ID.

INFO is the export plist.  Return an `<a class=\"self-link\">' element
pointing to ID when the `:html-self-link-headlines' option in INFO is
non-nil, else nil."
  (declare (ftype (function (string list) (or null string)))
           (important-return-value t))
  (when (t--pget info :html-self-link-headlines)
    ;; The <a> is empty, so aria-label gives it an accessible
    ;; name for screen readers (WCAG 2.4.4/4.1.2).
    (format (concat "<a class=\"self-link\" href=\"#%s\""
                    " aria-label=\"Link to this section\"></a>")
            (t--encode-fragment id))))

(defun t--headline-secno (headline info)
  "Return the section number for HEADLINE as an HTML span.

HEADLINE is the headline element, INFO the export plist.  When the
headline is numbered, return `<span class=\"secno\">' holding its
dotted section number (for example, \"1.1. \"), else nil."
  (declare (ftype (function (t list) (or null string)))
           (important-return-value t))
  (when-let* (((org-export-numbered-headline-p headline info))
              (numbers (org-export-get-headline-number headline info)))
    (format "<span class=\"secno\">%s. </span>"
            (mapconcat #'number-to-string numbers "."))))

(defun t-heading-default-format-function (headline title h id class info)
  "Return the heading element with class \"heading\", section number and self-link.

See `org-w3ctr-heading-format-function' for the descriptions of
HEADLINE, TITLE, H, ID, CLASS, and INFO."
  (declare (ftype (function (t string string string (or null string) list)
                            string))
           (important-return-value t))
  (let* ((secno (t--headline-secno headline info))
         (self-link (t--headline-self-link id info))
         (class (t--headline-class class))
         (classes (cond ((null class) "heading")
                        ((member "heading" (split-string class)) class)
                        (t (concat "heading " class)))))
    (format "<%s class=\"%s\">%s%s%s</%s>\n"
            h classes (or secno "") title (or self-link "") h)))

(defun t--build-normal-headline (headline contents info)
  "Build HTML for a standard headline and its section.

HEADLINE is the headline element, CONTENTS its transcoded contents,
and INFO the info plist.  Format a regular headline, which is not a
footnote or a low-level headline treated as a list item.  The heading
block is built by the function in `:html-heading-format-function'.
Signal `org-w3ctr-error' for an invalid formatter or non-string return
value."
  (declare (ftype (function (t (or null string) list) string))
           (important-return-value t))
  (let* ((h (format "h%d" (min 6 (t--get-headline-hlevel headline info))))
         (text (t--build-base-headline headline info))
         (id (t--reference headline info))
         (c (t--headline-container headline info))
         (c-cls (t--headline-class
                 (org-element-property :HTML_CONTAINER_CLASS headline)))
         (h-cls (t--headline-class
                 (org-element-property :HTML_HEADLINE_CLASS headline)))
         (formatter (t--pget info :html-heading-format-function)))
    (unless (functionp formatter)
      (t-error "Invalid :html-heading-format-function: %S" formatter))
    (let ((heading (funcall formatter headline text h id h-cls info)))
      (unless (stringp heading)
        (t-error "Heading formatter returned %S; expected HTML string" heading))
      (format "<%s id=\"%s\"%s>\n%s%s</%s>\n"
              c (t--encode-plain-text* id)
              (or (and c-cls (format " class=\"%s\"" c-cls)) "")
              heading
              (or contents "") c))))

(defun t-headline (headline contents info)
  "Transcode a HEADLINE element from Org to HTML.

CONTENTS holds the contents of the headline.  INFO is the info plist.
Return nil for footnote sections; otherwise return the headline as a
low-level list item or a normal section."
  (declare (ftype (function (t (or null string) list) (or null string)))
           (important-return-value t))
  (unless (org-element-property :footnote-section-p headline)
    (if (t--low-level-headline-p headline info)
        ;; This is a deep sub-tree: export it as a list item.
        (t--build-low-level-headline headline contents info)
      ;; Normal headline.  Export it as a section.
      (t--build-normal-headline headline contents info))))

;;; Template and Inner Template

;;;; <meta> tags export.

;; Options:
;; - :time-stamp-file (`org-export-time-stamp-file')
;; - :html-viewport (`org-w3ctr-viewport')
;; - :html-meta-tags (`org-w3ctr-meta-tags')
;; - :author #+AUTHOR: (`user-full-name')
;; - :with-author (`org-export-with-author')
;; - :title #+TITLE:
;; - :description #+DESCRIPTION:
;; - :keywords #+KEYWORDS:

(defun t--build-meta-entry (label identity &optional content)
  "Build a <meta> tag from LABEL, IDENTITY, and optional CONTENT.

Construct a tag of the form <meta LABEL=\"IDENTITY\">, or, when
CONTENT is non-nil, <meta LABEL=\"IDENTITY\" content=\"CONTENT\">.
Both IDENTITY and CONTENT are HTML-attribute escaped.  LABEL is not
escaped; callers pass a literal attribute name."
  (declare (ftype (function (string string &optional (or null string))
                            string))
           (pure t) (important-return-value t))
  (concat
   (format "<meta %s=\"%s\"" label (t--encode-plain-text* identity))
   (when content
     (format " content=\"%s\"" (t--encode-plain-text* content)))
   ">\n"))

(defun t--get-info-file-timestamp (info)
  "Return the file timestamp string from the INFO plist.

INFO is the info plist.  When `:time-stamp-file' is non-nil, return
the current UTC timestamp in ISO 8601 format (YYYY-MM-DDThh:mmZ);
otherwise return nil."
  (declare (ftype (function (list) (or null string)))
           (important-return-value t))
  (when (t--pget info :time-stamp-file)
    (format-time-string "%FT%RZ" nil t)))

(defun t--build-viewport-options (info)
  "Build the viewport <meta> tag from `:html-viewport'.

INFO is the info plist.  Validate that `:html-viewport' is a proper
list of (KEY VALUE) pairs, where KEY passes `org-w3ctr--viewport-key'
and VALUE is a string or nil.  Keep entries whose VALUE is
non-whitespace, format them as key=value pairs separated by commas,
and return nil when nothing remains.  Signal `org-w3ctr-error' for
malformed options."
  (declare (ftype (function (list) (or null string)))
           (important-return-value t))
  (let ((viewport (t--pget info :html-viewport))
        opts)
    (unless (proper-list-p viewport)
      (t-error "Invalid :html-viewport option: %S" viewport))
    (dolist (entry viewport)
      (unless (and (proper-list-p entry) (length= entry 2))
        (t-error "Invalid :html-viewport entry: %S" entry))
      (let* ((k (car entry))
             (v (cadr entry))
             (key (t--viewport-key k)))
        (unless key
          (t-error "Invalid :html-viewport key: %S" k))
        (unless (string-or-null-p v)
          (t-error "Invalid :html-viewport value for %s: %S" key v))
        (when-let* ((val (t--nw-trim v)))
          (push (format "%s=%s" key val) opts))))
    (when opts
      (t--build-meta-entry
       "name" "viewport"
       (mapconcat #'identity (nreverse opts) ", ")))))

(defun t--get-info-title-raw (info)
  "Return the title from the INFO plist as plain text.

INFO is the info plist.  Return `:title' interpreted, trimmed, and
escaped as plain text; return a left-to-right mark (invisible) when
`:title' is absent, empty, or whitespace."
  (declare (ftype (function (list) string))
           (important-return-value t))
  ;; HTML always needs <title>, so just ignore :with-title.
  (if-let* ((title (t--pget info :title))
            (str0 (org-element-interpret-data title))
            (str (t--nw-trim str0))
            (text (t-plain-text str info)))
      ;; Set title to an invisible character instead of
      ;; leaving it empty, which is invalid.
      text "&lrm;"))

(defun t--get-info-author (info)
  "Return the trimmed author name from export INFO, or nil.
Return nil when author export is disabled or the name is absent or
blank.  Signal `org-w3ctr-error' if the supplied name is not a string."
  (declare (ftype (function (list) (or null string)))
           (important-return-value t))
  (when (t--pget info :with-author)
    (let ((name (t--pget info :author)))
      (unless (string-or-null-p name)
        (t-error "Invalid :author value: %S" name))
      (t--nw-trim name))))

(defun t-meta-tags-default (info)
  "Return the default meta tag entries for export INFO.

The first three entries describe the author, description and keywords.
Each is nil when omitted.  The last entry names the generator.
See `org-w3ctr-meta-tags' for the entry format."
  (declare (ftype (function (list) list))
           (important-return-value t))
  (list
   (when-let* ((author (t--get-info-author info)))
     (list "name" "author" author))
   (when-let* ((desc (t--nw-trim (t--pget info :description))))
     (list "name" "description" desc))
   (when-let* ((keyw (t--nw-trim (t--pget info :keywords))))
     (list "name" "keywords" keyw))
   '("name" "generator" "Org Mode")))

(defun t--build-meta-tags (info)
  "Build the HTML <meta> tags from `:html-meta-tags'.

INFO is the info plist.  Evaluate `:html-meta-tags' (calling it with
INFO when it is a function), validate each non-nil (LABEL IDENTITY
&optional CONTENT) entry, and build one <meta> tag per entry.  Signal
`org-w3ctr-error' for an invalid option or entry."
  (declare (ftype (function (list) string))
           (important-return-value t))
  (let* ((spec (t--pget info :html-meta-tags))
         (entries (cond ((functionp spec) (funcall spec info))
                        ((proper-list-p spec) spec)
                        (t (t-error "Invalid :html-meta-tags option: %S"
                                    spec)))))
    (unless (proper-list-p entries)
      (t-error "Meta tags function returned a non-list: %S" entries))
    (mapconcat
     (lambda (entry)
       (unless (and (proper-list-p entry) (<= 2 (length entry) 3))
         (t-error "Invalid :html-meta-tags entry: %S" entry))
       (pcase-let ((`(,label ,identity ,content) entry))
         (unless (and (stringp label) (stringp identity)
                      (string-or-null-p content))
           (t-error "Invalid :html-meta-tags entry: %S" entry))
         (let ((name (t--check-attr-name label)))
           (when (equal name "id")
             (t-error "Unsupported meta attribute id in %S" entry))
           (when (and (equal name "content") content)
             (t-error "Duplicate meta content attribute in %S" entry))
           (t--build-meta-entry name identity content))))
     (remq nil entries))))

(defun t--build-meta-info (info)
  "Return the head meta block for the exported document.

INFO is the info plist.  Return the export-timestamp comment (when
`:time-stamp-file' is set), the charset, the viewport (when
`:html-viewport' is set), the title, and the tags from
`:html-meta-tags'."
  (declare (ftype (function (list) string))
           (important-return-value t))
  (concat
   ;; timestamp
   (when-let* ((ts (t--get-info-file-timestamp info)))
     (format "<!-- %s -->\n" ts))
   ;; charset
   (t--build-meta-entry "charset" "utf-8")
   ;; viewport
   (t--build-viewport-options info)
   ;; title
   (format "<title>%s</title>\n" (t--get-info-title-raw info))
   ;; meta tags
   (t--build-meta-tags info)))

;;;; Math config

;; Options:
;; - :with-latex (`org-w3ctr-with-latex')
;; - :html-mathjax-config (`org-w3ctr-mathjax-config')
;; - :html-math-head-function (`org-w3ctr-math-head-function')
;; - :html-math-head (internal)

(defun t-math-head-default-function (info)
  "Return the math setup for the <head>, by default.

INFO is the info plist.  Return the MathJax configuration for
`mathjax' mode (or its legacy alias t), the RPC-supplied `:html-math-head'
for `mathml-by-mathjax' and `svg-by-mathjax' modes, or an empty string
otherwise."
  (declare (ftype (function (list) string))
           (important-return-value t))
  (pcase (t--pget info :with-latex)
    ((or `mathjax `t) (or (t--pget info :html-mathjax-config) ""))
    ((or `mathml-by-mathjax `svg-by-mathjax)
     (or (t--pget info :html-math-head) ""))
    (_ "")))

(defun t--build-math-config (info)
  "Return the math setup to insert into <head>.

Call the required `:html-math-head-function' with the INFO plist.
Return its HTML string or nil.  Signal `org-w3ctr-error' for an
invalid function or any other result."
  (declare (ftype (function (list) (or null string)))
           (important-return-value t))
  (let ((fun (t--pget info :html-math-head-function)))
    (unless (functionp fun)
      (t-error "Invalid :html-math-head-function: %S" fun))
    (let ((out (funcall fun info)))
      (unless (string-or-null-p out)
        (t-error "Math head function returned a non-string: %S" out))
      out)))

;;;; Rest of <head>

;; Options:
;; - :html-head (`org-w3ctr-head')
;; - :html-head-extra (`org-w3ctr-head-extra')
;; - :html-head-include-style (`org-w3ctr-head-include-style')
;; - :with-latex (`org-w3ctr-with-latex')
;; - :html-math-count (internal)
;; - :html-fontify-client-config (`org-w3ctr-fontify-client-config')
;; - :html-fontify-client-head-function (`org-w3ctr-fontify-client-head-function')
;; - :html-client-fontify-langs (internal)

(defun t--use-default-style-p (info)
  "Return non-nil if the export includes the default CSS style.

INFO is the info plist."
  (declare (ftype (function (list) boolean))
           (important-return-value t))
  (t--pget info :html-head-include-style))

(defun t--has-math-p (info)
  "Return non-nil if the export emitted any LaTeX math in INFO.

INFO is the info plist.  Check that `:with-latex' is non-nil and
`:html-math-count' (incremented by `org-w3ctr--format-latex') is
positive."
  (declare (ftype (function (list) boolean))
           (important-return-value t))
  (and (t--pget info :with-latex)
       (let ((n (t--pget info :html-math-count)))
         (and (integerp n) (> n 0)))))

(defun t--normalize-string-or-function (input &rest args)
  "Normalize INPUT, whether a string or a function.

INPUT is a string, nil, or a function called with ARGS.  Apply INPUT
when it is a function, then normalize the result with
`org-element-normalize-string'.  Return nil when INPUT is nil or the
function returns nil.  Signal `org-w3ctr-error' when INPUT is neither
nil, a string, nor a function, or when the function returns a value
other than a string or nil."
  (declare (ftype (function (t &rest t) (or null string)))
           (important-return-value t))
  (let ((s (cond ((functionp input)
                  (let ((r (apply input args)))
                    (unless (string-or-null-p r)
                      (t-error "Invalid head content: %S" r))
                    r))
                 ((string-or-null-p input) input)
                 (t (t-error "Invalid head content: %S" input)))))
    (org-element-normalize-string s)))

(defvar t--fontify-client-config-cache nil
  "Cached contents of the bundled client-side highlighting fragment.")

(defun t-fontify-client-head-default-function (info)
  "Return the client-side highlighting setup for <head> using INFO.
Use a non-blank `:html-fontify-client-config' verbatim.  A blank value
loads and caches the bundled HTML fragment.  A nil value returns \"\"."
  (declare (ftype (function (list) string))
           (important-return-value t))
  (let ((config (t--pget info :html-fontify-client-config)))
    (cond
     ((null config) "")
     ((not (stringp config))
      (t-error "Invalid client highlighting setup: %S" config))
     ((t--nw-p config) config)
     (t (or t--fontify-client-config-cache
            (setq t--fontify-client-config-cache
                  (t--load-file (file-name-concat
                                 t--dir "assets" "highlight-client.html"))))))))

(defun t--build-fontify-client-head (info)
  "Return the client-side highlighting setup to insert into <head>.

Call the required `:html-fontify-client-head-function' with INFO.
Return its HTML string or nil.  Signal `org-w3ctr-error' for an
invalid function or any other result."
  (declare (ftype (function (list) (or null string)))
           (important-return-value t))
  (let ((fun (t--pget info :html-fontify-client-head-function)))
    (unless (functionp fun)
      (t-error "Invalid :html-fontify-client-head-function: %S" fun))
    (let ((out (funcall fun info)))
      (unless (string-or-null-p out)
        (t-error "Client fontify head function returned a non-string: %S" out))
      out)))

(defun t--build-head (info)
  "Return the <head>...</head> block of the HTML output.

INFO is the info plist.  Return the <meta> block, the default style,
the math configuration, the client-side highlighting setup (when any
block used the `client' engine), the user's `:html-head' and
`:html-head-extra' contents, and any custom-element scripts from
`org-w3ctr--special-block-head', wrapped in a <head> element."
  (declare (ftype (function (list) string))
           (important-return-value t))
  (concat
   "<head>\n"
   ;; <meta>
   (t--build-meta-info info)
   ;; <style>
   (when (t--use-default-style-p info)
     (org-element-normalize-string (t--load-css info)))
   ;; Mathjax or MathML config.
   (when (t--has-math-p info)
     (org-element-normalize-string (t--build-math-config info)))
   ;; Client-side code highlighting config.
   (when (t--pget info :html-client-fontify-langs)
     (org-element-normalize-string (t--build-fontify-client-head info)))
   ;; User defined <head> contents
   (t--normalize-string-or-function (t--pget info :html-head) info)
   (t--normalize-string-or-function (t--pget info :html-head-extra) info)
   ;; Custom element scripts come last, so that an import map given in
   ;; the user's <head> contents precedes them.
   (org-element-normalize-string (t--special-block-head info))
   "</head>\n"))

;;;; Navbar

;; Options:
;; - :html-link-navbar (`org-w3ctr-link-navbar')
;; - :html-navbar-objects, :html-navbar-source (internal)
;; - :html-navbar-format-function (`org-w3ctr-navbar-format-function')
;; - :html-link-up (`org-w3ctr-link-up')
;; - :html-link-home (`org-w3ctr-link-home')
;; - :html-home/up-format (`org-w3ctr-home/up-format')

;; The legacy home/up bar fills in when the navbar yields no links.

(defun t--format-home/up (fmt up home)
  "Apply the home/up format string FMT to link URLs UP and HOME.

Insert UP and HOME verbatim (no HTML escaping) as the first and
second arguments to `format'.  Signal `org-w3ctr-error' when FMT is
not a string or `format' rejects it."
  (declare (ftype (function (t string string) string))
           (important-return-value t))
  (unless (stringp fmt)
    (t-error "Invalid :html-home/up-format: %S" fmt))
  (condition-case err
      (format fmt up home)
    (error (t-error "Invalid :html-home/up-format: %s"
                    (error-message-string err)))))

(defun t--format-legacy-navbar (info)
  "Format the legacy Home/Up navigation bar from INFO.

INFO is the export options plist.  Read `:html-link-up',
`:html-link-home', and `:html-home/up-format'; when only one link is
set, both slots use it.  Return the formatted bar ending in a
newline, or nil when both links are missing or blank.  Signal
`org-w3ctr-error' for a non-nil, non-string link value."
  (declare (ftype (function (list) (or null string)))
           (important-return-value t))
  (let ((raw-up (t--pget info :html-link-up))
        (raw-home (t--pget info :html-link-home)))
    (unless (string-or-null-p raw-up)
      (t-error "Invalid :html-link-up: %S" raw-up))
    (unless (string-or-null-p raw-home)
      (t-error "Invalid :html-link-home: %S" raw-home))
    (let ((link-up (t--nw-trim raw-up))
          (link-home (t--nw-trim raw-home)))
      (when (or link-up link-home)
        (let ((fmt (t--pget info :html-home/up-format)))
          (prog1
              (org-element-normalize-string
               (t--format-home/up fmt (or link-up link-home)
                                  (or link-home link-up)))
            (when (equal fmt t--default-home/up-format)
              (t--register-id 'navbar "navbar" info))))))))

(defun t--wrap-navbar (links)
  "Wrap LINKS in a <nav id=\"navbar\"> element ending in a newline.

Trim surrounding whitespace from LINKS while preserving internal
newlines."
  (declare (ftype (function (string) string))
           (pure t) (important-return-value t))
  (concat "<nav id=\"navbar\">" (t--prepend-newline (t--trim links))
          "\n</nav>\n"))

(defun t--format-navbar-vector (pairs)
  "Build the navbar HTML from vector PAIRS of (URL . NAME) conses.

Insert URL and NAME verbatim, without HTML escaping.  Return \"\"
when PAIRS is empty.  Signal `org-w3ctr-error' when any entry is not
a cons of two strings."
  (declare (ftype (function (vector) string))
           (important-return-value t))
  (if (equal pairs []) ""
    (let ((valid-p (lambda (x) (and (stringp (car-safe x))
                                    (stringp (cdr-safe x))))))
      (unless (seq-every-p valid-p pairs)
        (t-error "Invalid navbar vector: %S" pairs))
      (t--wrap-navbar
       (mapconcat
        (pcase-lambda (`(,link . ,name))
          (format "<a href=\"%s\">%s</a>" link name))
        pairs "\n")))))

(defun t--format-navbar-list (elements info)
  "Build the navbar HTML from Org ELEMENTS using INFO.

Transcode each element with `org-export-data' and keep non-blank
results.  Return the wrapped navbar, or \"\" when nothing remains."
  (declare (ftype (function (list list) string))
           (important-return-value t))
  (if (null elements) ""
    (let* ((t--metadata-info info)
           (rendered (mapcar (lambda (x) (org-export-data x info)) elements))
           (kept (delq nil (mapcar #'t--nw-trim rendered))))
      (if (null kept) "" (t--wrap-navbar (string-join kept "\n"))))))

(defun t--copy-navbar-objects (value)
  "Copy the list of parsed navbar objects in VALUE for one export.
Signal `org-w3ctr-error' for invalid input, including URL/name pairs
supplied as a list instead of a vector."
  (declare (ftype (function (cons) list)) (important-return-value t))
  (unless (and (proper-list-p value)
               (seq-every-p
                (lambda (obj)
                  (or (stringp obj)
                      (and (org-element-type-p obj org-element-all-objects)
                           (proper-list-p obj) (consp (cdr obj))
                           (plistp (cadr obj)))))
                value))
    (t-error (concat "Invalid :html-link-navbar list: %S.  "
                     "Use a vector for (URL . NAME) pairs")
             value))
  (condition-case err
      (org-element-copy value t)
    (error (t-error "Cannot copy :html-link-navbar %S: %s"
                    value (error-message-string err)))))

(defun t--prepare-navbar (info)
  "Prepare the navigation bar in INFO for the default formatter.
Reuse Org's parsed objects while the keyword is unchanged.  Apply the same
interpretation settings to Org text and objects supplied by Lisp.
Skip body-only exports and disabled navbars.  Leave vectors and nil
alone.  Custom navbar formatters receive the option unchanged.
Return nil."
  (declare (ftype (function (list) null)))
  (let ((value (t--pget info :html-link-navbar))
        (parsed (t--pget info :html-navbar-objects)))
    (cond
     ((or (null (t--pget info :html-navbar-format-function))
          (memq 'body-only (t--pget info :export-options))) nil)
     ((and parsed (equal value (t--pget info :html-navbar-source)))
      (t--pput info :html-link-navbar parsed))
     ((or (stringp value) (consp value))
      ;; Org already processed parsed keywords before the formatter.
      ;; This pass mutates the nodes, so never give it the caller's list.
      (let ((objects (if (stringp value)
                         (org-element-parse-secondary-string
                          value (org-element-restriction 'keyword))
                       (t--copy-navbar-objects value))))
        (org-export--remove-uninterpreted-data objects info)
        (t--pput info :html-link-navbar objects)))))
  nil)

(defun t-navbar-default-format-function (info)
  "Generate the navbar HTML from the export options INFO.

INFO is the export options plist.  Prepare `:html-link-navbar' first
\(a string is parsed and a list is copied and cleaned), then render it
as a vector of (URL . NAME) string conses or a list of Org elements
from HTML_LINK_NAVBAR wrapped in <nav id=\"navbar\">.  When it yields
no links, fall back to `org-w3ctr--format-legacy-navbar', or return
\"\" if that is empty too.  Signal `org-w3ctr-error' on invalid option
types or malformed list and vector entries."
  (declare (ftype (function (list) string))
           (important-return-value t))
  (t--prepare-navbar info)
  (let* ((links (t--pget info :html-link-navbar))
         (nav (pcase links
                ((pred vectorp) (t--format-navbar-vector links))
                ((pred proper-list-p) (t--format-navbar-list links info))
                (other (t-error "Invalid navbar type: %S" other)))))
    ;; Empty result, whatever the reason: the legacy home/up bar.
    (if (string-empty-p nav)
        (or (t--format-legacy-navbar info) "")
      (prog1 nav (t--register-id 'navbar "navbar" info)))))

;;;; CC license badges

;; Options:
;; - :html-use-cc-badges (`org-w3ctr-use-cc-badges')
;; - :html-license (`org-w3ctr-public-license')
;; - :html-license-format-function (`org-w3ctr-license-format-function')
;; - :html-cc-badges-format-function (`org-w3ctr-cc-badges-format-function')
;; - :with-author (`org-export-with-author')
;; - :author #+AUTHOR: (`user-full-name')

(defvar t--cc-svg-cache (make-hash-table :test 'equal)
  "Cache of base64-encoded SVG icons, keyed by icon name.

Keys are icon name strings (the shipped set is cc, by, nc, nd,
sa, zero, and pdm); values are the base64-encoded contents of
assets/<name>.svg.  `org-w3ctr--load-cc-svg-once' fills entries
in on demand.")

(defun t--load-cc-svg (name)
  "Load the icon SVG file NAME and return it base64-encoded.

NAME is an icon name; the file is assets/<NAME>.svg under the
package directory.  Return its contents as a base64 string with
no line breaks.  Signal `org-w3ctr-error' when the file does not
exist."
  (declare (ftype (function (string) string))
           (important-return-value t))
  ;; Base64 needs bytes, and `org-w3ctr--load-file' decodes UTF-8, so
  ;; encode the string back to UTF-8 to get a unibyte string.
  (base64-encode-string
   (encode-coding-string
    (t--load-file (file-name-concat t--dir "assets" (concat name ".svg")))
    'utf-8)
   t))

(defun t--load-cc-svg-once (name)
  "Return the base64 SVG of the icon NAME, reading it at most once.

Like `org-w3ctr--load-cc-svg', but consult `org-w3ctr--cc-svg-cache'
first: NAME is read from disk on the first call and served from
the cache afterwards."
  (declare (ftype (function (string) string))
           (important-return-value t))
  (with-memoization (gethash name t--cc-svg-cache)
    (t--load-cc-svg name)))

(defun t--cc-icon-alt (name)
  "Return the alt text for the badge icon NAME.

NAME is an icon name; the alt text is its standard abbreviation:
most names simply uppercase (by becomes BY), while zero becomes
CC0."
  (declare (ftype (function (string) string))
           (pure t) (important-return-value t))
  (if (equal name "zero") "CC0" (upcase name)))

(defun t--build-cc-img (name base64)
  "Build an HTML img tag for the badge icon NAME with BASE64 SVG.

NAME is an icon name as in `org-w3ctr--cc-icon-names': the alt
attribute carries its standard abbreviation from
`org-w3ctr--cc-icon-alt' (BY, NC, SA, and CC0 for zero).  BASE64
is the icon's base64 SVG, as returned by
`org-w3ctr--load-cc-svg-once'.  Return the tag as a string.

The inline sizing style is the CC license chooser's (see the
chooser at https://chooser-beta.creativecommons.org/) minus its
!important: an exported document has no hostile host stylesheet
to guard against, and the !important would block user styling."
  (declare (ftype (function (string string) string))
           (pure t) (important-return-value t))
  (format "<img style=\"height:1.4em;margin-left:0.2em;\
vertical-align:text-bottom;\" src=\"data:image/svg+xml;base64,%s\" \
alt=\"%s\">" base64 (t--cc-icon-alt name)))

(defun t--cc-icon-names (license)
  "Return the icon file names for LICENSE, or nil when it has none.

LICENSE is a license symbol as in `org-w3ctr-public-license-alist'.
A CC license icon set is named after its components: for example
`cc-by-nc-sa-4.0' takes the icons cc, by, nc, and sa.  The two
public-domain tools carry their own icons; other entries, and
non-symbol values, have none."
  (declare (ftype (function (t) list))
           (pure t) (important-return-value t))
  (and (symbolp license)
       (pcase license
         ('cc0 '("cc" "zero"))
         ('public-domain-mark '("pdm"))
         ((pred (lambda (s) (string-prefix-p "cc" (symbol-name s))))
          (split-string (symbol-name license) "[0-9.-]" t))
         (_ nil))))

(defun t-cc-badges-default-format-function (license _info)
  "Build the HTML img tags for the icons of LICENSE.

LICENSE is a license symbol; the file names come from
`org-w3ctr--cc-icon-names'.  INFO is the export options plist,
unused here.  Return the img tags concatenated, or the empty
string when LICENSE has no icons."
  (declare (ftype (function (t list) string))
           (important-return-value t))
  (let ((f (lambda (x) (t--build-cc-img x (t--load-cc-svg-once x)))))
    (mapconcat f (t--cc-icon-names license))))

(defun t-license-default-format-function (info)
  "Generate the license line from the export options INFO.

INFO is the export options plist.  Read the license from
`:html-license' and describe it as its kind demands: a CC license
is \"licensed under\", CC0 is dedicated to the public domain, and
the Public Domain Mark marks a work as being in the public domain.

The author comes from `org-w3ctr--get-info-author' and the badge icons
from the `:html-cc-badges-format-function' hook when
`:html-use-cc-badges' is non-nil.  Return the line as a string.
Signal `org-w3ctr-error' for an unknown license."
  (declare (ftype (function (list) string))
           (important-return-value t))
  (let ((license (t--pget info :html-license)))
    (pcase (cdr (assq license t-public-license-alist))
      ('nil (t-error "Unknown license: %S" license))
      (`(,name) name)
      (`(,name ,link)
       (let ((tag (if (null link) name
                    (format "<a href=\"%s\">%s</a>" link name))))
         (concat
          "This work"
          (when-let* ((author (t--get-info-author info)))
            ;; Keep client MathJax from interpreting a literal name.
            (concat " by <span class=\"mathjax_ignore\">"
                    (t--encode-plain-text author) "</span>"))
          (pcase license
            ('cc0 (concat " is dedicated to the public domain under " tag))
            ('public-domain-mark
             (concat " is marked as being in the public domain (" tag ")"))
            (_ (concat " is licensed under " tag)))
          (when (t--pget info :html-use-cc-badges)
            (let ((fn (t--pget info :html-cc-badges-format-function)))
              (unless (functionp fn)
                (t-error "Invalid :html-cc-badges-format-function: %S" fn))
              (let ((badges (funcall fn license info)))
                (unless (string-or-null-p badges)
                  (t-error "CC badges formatter returned %S; expected HTML or nil"
                           badges))
                (when (and badges (not (string-empty-p badges)))
                  (concat " " badges))))))))
      (_ (t-error "Internal error")))))

(defun t-format-public-license (info)
  "Generate the license line from the export options INFO.

INFO is the export options plist.  This is the stable entry for
the license line: it calls the `:html-license-format-function'
hook, whose default is `org-w3ctr-license-default-format-function'
and which receives INFO.  Return its result as a string.  Signal
`org-w3ctr-error' for an invalid formatter or non-string return value."
  (declare (ftype (function (list) string))
           (important-return-value t))
  (let ((fn (t--pget info :html-license-format-function)))
    (unless (functionp fn)
      (t-error "Invalid :html-license-format-function: %S" fn))
    (let ((out (funcall fn info)))
      (unless (stringp out)
        (t-error "License formatter returned %S; expected HTML string" out))
      out)))

;;;; Preamble and Postamble

;; Options:
;; - :html-include-preamble (html-preamble)
;; - :html-preamble (`org-w3ctr-preamble')
;; - :html-include-postamble (html-postamble)
;; - :html-postamble (`org-w3ctr-postamble')
;; - :with-date (`org-export-with-date')
;; - :date #+DATE:
;; - :with-creator (`org-export-with-creator')
;; - :creator (`org-w3ctr-creator-string')
;; - :input-file (internal)

(defun t--build-pre/postamble (type info)
  "Return the preamble or postamble of TYPE for export INFO.
TYPE is `preamble' or `postamble'.  When its document switch is on,
call the configured function with INFO and normalize its HTML to end
in a newline.  Return the empty string when the switch is off, the
function is nil, or the result is nil or blank.
Signal `org-w3ctr-error' for an invalid TYPE, option, or result."
  (declare (ftype (function (symbol list) string))
           (important-return-value t))
  (let ((fun (pcase type
               ('preamble (and (t--pget info :html-include-preamble)
                               (t--pget info :html-preamble)))
               ('postamble (and (t--pget info :html-include-postamble)
                                (t--pget info :html-postamble)))
               (_ (t-error "Invalid pre/postamble type: %S" type)))))
    (when (and fun (not (functionp fun)))
      (t-error "Invalid %s: %S" type fun))
    (let ((html (and fun (funcall fun info))))
      (unless (string-or-null-p html)
        (t-error "Invalid %s result: %S" type html))
      (if (t--nw-p html) (org-element-normalize-string html) ""))))

(defun t--get-info-date (info)
  "Return the document date from INFO, rendered by the back end.

INFO is the export options plist.  The date is the single Org timestamp
in the `:date' option, rendered by `org-w3ctr-timestamp'; return nil
when `:date' is missing, malformed, or holds more than one timestamp."
  (declare (ftype (function (list) (or null string)))
           (important-return-value t))
  (when-let* ((date (t--pget info :date))
              (_ (and (proper-list-p date) (null (cdr date))))
              (_ (org-element-type-p (car date) 'timestamp)))
    (t-timestamp (car date) nil info)))

(defun t--get-info-mtime (info)
  "Return the input file's modification time as an ISO UTC string.

INFO is the export options plist.  Return the modification time
of the `:input-file', formatted as %FT%RZ (ISO 8601, UTC), or nil
when there is no input file or it cannot be stat'ed."
  (declare (ftype (function (list) (or null string)))
           (important-return-value t))
  (and-let* ((file (t--pget info :input-file))
             (time (file-attribute-modification-time
                    (file-attributes file))))
    (format-time-string "%FT%RZ" time t)))

(defun t-preamble-default-function (info)
  "Return the default HTML preamble for export INFO.

The <details> element includes the publication date when `:with-date'
is non-nil in INFO and the creator when `:with-creator' is non-nil.
Missing dates and blank creator strings show \"[Not Specified]\" in
enabled rows.  Always include the last modification time and license."
  (declare (ftype (function (list) string))
           (important-return-value t))
  (concat
   "<details open>\n"
   "<summary>More details about this document</summary>\n"
   "<dl>\n"
   (when (t--pget info :with-date)
     (concat "<dt>Drafting to Completion / Publication:</dt> <dd>"
             (or (t--get-info-date info) "[Not Specified]")
             "</dd>\n"))
   ;; Modification time.
   "<dt>Date of last modification:</dt> <dd>"
   (or (t--get-info-mtime info) "[Not Specified]")
   "</dd>\n"
   (when (t--pget info :with-creator)
     (let ((creator (t--pget info :creator)))
       (unless (string-or-null-p creator)
         (t-error "Invalid :creator: %S" creator))
       (concat "<dt>Creation Tools:</dt> <dd>"
               (or (t--nw-trim creator) "[Not Specified]")
               "</dd>\n")))
   ;; License.
   "<dt>Public License:</dt> <dd>"
   (t-format-public-license info)
   "</dd>\n"
   "</dl>\n"
   "</details>\n"
   "<hr>"))

(defun t-postamble-default-function (info)
  "Return the back-to-top link for the postamble, registering its ID in INFO."
  (declare (ftype (function (list) string))
           (important-return-value t))
  (format (concat "<p role=\"navigation\" id=\"%s\">"
                  "<a href=\"#title\"><abbr title=\"Back to Top\">\u2191"
                  "</abbr></a></p>\n")
          (t--register-id 'back-to-top "back-to-top" info)))

;;;; TOC entry formatting

(defun t--toc-headline-secno (headline info)
  "Return the section number of HEADLINE as an HTML span, or nil.

HEADLINE is a headline element and INFO the export options plist.
The span holds the headline number, dotted between levels.  Return
nil when HEADLINE is unnumbered."
  (declare (ftype (function (t list) (or null string)))
           (important-return-value t))
  (when-let* (((org-export-numbered-headline-p headline info))
              (numbers (org-export-get-headline-number headline info)))
    (format "<span class=\"secno\">%s</span>"
            (mapconcat #'number-to-string numbers "."))))

(defun t--build-toc-headline (headline info)
  "Build a headline string for the Table of Contents.

HEADLINE is the headline element and INFO is the info plist, which
`org-w3ctr--build-toc' has put in TOC-entry state: `:back-end' and
`:translate-alist' carry the TOC-entry backend and `:exported-data' is
a fresh hash.  Retrieve HEADLINE's alternative title, falling back to
the regular title when none is set, format it for export against that
same INFO, and pass it to `org-w3ctr--build-bare-headline' for final
assembly."
  (declare (ftype (function (t list) string))
           (important-return-value t))
  ;; FIXME: The default TOC entry backend turns links into text, so an
  ;; inline image in a headline title becomes its file name in the TOC.
  ;; Upstream `org-html--format-toc-headline' (3ea1682731, "Generate
  ;; images in TOC for HTML export") overrides the link transcoder to
  ;; render such images with `org-html-link'.  Decide whether to follow
  ;; it; for W3C TR output the text is likely preferable.
  (let ((text (org-export-data
               (org-export-get-alt-title headline info) info)))
    (t--build-bare-headline headline text info)))

(defun t-toc-headline-default-format-function (headline info)
  "Format the table of contents entry for HEADLINE.

This is the default of `org-w3ctr-toc-headline-format-function',
the counterpart of ox-html's `org-html--format-toc-headline'.

HEADLINE is a headline element and INFO the export options plist.
The entry is an anchor to HEADLINE's reference, holding the
section number from `org-w3ctr--toc-headline-secno' and the
headline text from `org-w3ctr--build-toc-headline'.  Low-level
headlines get no section number."
  (declare (ftype (function (t list) string))
           (important-return-value t))
  (format "<a href=\"#%s\">%s</a>"
          (t--encode-fragment (t--reference headline info))
          (concat (and (not (t--low-level-headline-p headline info))
                       (t--toc-headline-secno headline info))
                  (let ((t--toc-link-context (cons info "ALT_TITLE")))
                    (t--build-toc-headline headline info)))))

;;;; Template

;; Options:
;; - :language (`org-export-default-language')
;; - :with-title (`org-export-with-title')
;; - :title #+TITLE:
;; - :subtitle #+SUBTITLE:
;; - :html-navbar-format-function (`org-w3ctr-navbar-format-function')
;; - :html-logo (`org-w3ctr-logo')
;; - :html-logo-objects, :html-logo-source (internal)
;; - :html-logo-format-function (`org-w3ctr-logo-format-function')
;; - :html-include-fixup-js (`org-w3ctr-include-fixup-js')
;; - :html-fixup-js (`org-w3ctr-fixup-js')
;; - :zeroth-section-output (internal)

(defconst t--mjx-defs-path-regexp
  (concat "[ \t\n]*\\(<path id=\"\\(MJX-[0-9]+-"
          "\\([^\"]+\\)\\)\"[^>]*>\\(?:</path>\\)?\\)")
  "Match one MathJax glyph <path> element inside a <defs> block.")

(defun t--parse-mjx-defs (inner)
  "Return (ID SUFFIX PATH) triples if INNER holds only MathJax glyph paths.
Return nil when INNER is empty or contains anything else."
  (declare (ftype (function (string) list))
           (pure t) (important-return-value t))
  (let ((case-fold-search nil)
        (len (length inner))
        (pos 0)
        glyphs)
    (while (and (< pos len)
                (string-match t--mjx-defs-path-regexp inner pos)
                (= (match-beginning 0) pos))
      (push (list (match-string 2 inner)
                  (match-string 3 inner)
                  (match-string 1 inner))
            glyphs)
      (setq pos (match-end 0)))
    (when (and glyphs (not (string-match-p "[^ \t\n]" inner pos)))
      (nreverse glyphs))))

(defun t--rewrite-mjx-hrefs (beg end aliases)
  "Rewrite MathJax `href=\"#MJX-...\"' references in [BEG, END) using ALIASES.
Leave point at the end of the rewritten region."
  (declare (ftype (function (integer integer hash-table) t)))
  (when (save-excursion
          (goto-char beg)
          (search-forward "href=\"#MJX-" end t))
    (let ((case-fold-search nil)
          (end-mark (copy-marker end)))
      (unwind-protect
          (progn
            (goto-char beg)
            (while (re-search-forward
                    "href=\"#\\(MJX-[0-9]+-[^\"]+\\)\"" end-mark t)
              (when-let* ((alias (gethash (match-string 1) aliases)))
                (replace-match alias t t nil 1)))
            (goto-char end-mark))
        (set-marker end-mark nil)))))

(defun t--hoist-svg-defs (html)
  "Hoist and deduplicate MathJax SVG <defs> blocks in HTML.

Scan HTML for <defs> blocks consisting solely of MathJax glyph paths
\(`id=\"MJX-N-...\"').  When two or more such blocks are present,
normalize their `MJX-N-' prefixes to `MJX-0-', deduplicate paths in
first-seen order, remove the per-formula <defs>, rewrite `href=\"#MJX-N-'
references to `href=\"#MJX-0-', and prepend a single hidden <svg>
holding the shared <defs>.  Leave non-MathJax <defs> untouched, and
return HTML unchanged when fewer than two MathJax <defs> blocks exist."
  (declare (ftype (function (string) string))
           (important-return-value t))
  (let ((seen (make-hash-table :test #'equal))
        (aliases (make-hash-table :test #'equal))
        (count 0)
        glyphs)
    (with-temp-buffer
      (insert html)
      ;; Pass 1: collect and remove MathJax-only <defs> blocks.
      (goto-char (point-min))
      (while (let ((case-fold-search t))
               (re-search-forward t--latex-markup-regexp nil t))
        (let* ((beg (match-beginning 0))
               (end (point))
               (name (match-string-no-properties 1))
               (token (downcase (or name (match-string-no-properties 0)))))
          (if (not (and (equal name "defs") (= (- end beg) 6)))
              (t--skip-html-opaque token)
            (when (let ((case-fold-search nil))
                    (search-forward "</defs>" nil t))
              (when-let* ((defs-end (point))
                          (parsed (t--parse-mjx-defs
                                   (buffer-substring-no-properties
                                    end (match-beginning 0)))))
                (setq count (1+ count))
                (pcase-dolist (`(,id ,suffix ,path) parsed)
                  (puthash id (concat "MJX-0-" suffix) aliases)
                  (unless (gethash suffix seen)
                    (puthash suffix t seen)
                    (push (replace-regexp-in-string
                           "\\`<path id=\"MJX-[0-9]+-"
                           "<path id=\"MJX-0-" path t t)
                          glyphs)))
                (delete-region beg defs-end))))))
      (if (< count 2)
          html
        ;; Pass 2: rewrite glyph references in non-opaque tags.
        (goto-char (point-min))
        (while (let ((case-fold-search t))
                 (re-search-forward t--latex-markup-regexp nil t))
          (let* ((beg (match-beginning 0))
                 (end (point))
                 (name (match-string-no-properties 1))
                 (token (downcase (or name (match-string-no-properties 0)))))
            (when name
              (t--rewrite-mjx-hrefs beg end aliases))
            (t--skip-html-opaque token)))
        (goto-char (point-min))
        (insert "<svg aria-hidden=\"true\" width=\"0\" height=\"0\" "
                "style=\"position:absolute;overflow:hidden\"><defs>")
        (dolist (g (nreverse glyphs))
          (insert g))
        (insert "</defs></svg>\n")
        (buffer-string)))))

(defun t--latex-finalize-body (body info)
  "Apply document-wide math setup to the complete HTML BODY using INFO.
Register surviving server-side equation ids and hoist repeated SVG
glyphs, or prepend the TeX setup for client MathJax.  Signal
`org-w3ctr-error' if an equation id conflicts with another HTML id."
  (declare (ftype (function (string list) string)) (important-return-value t))
  (if (not (t--has-math-p info)) body
    (pcase (t--pget info :with-latex)
      ((or 'svg-by-mathjax 'mathml-by-mathjax)
       (let* ((seen (make-hash-table :test #'equal))
              (html (t--latex-equation-targets body 'finalize seen)))
         ;; A copy may spell the same id with different HTML entities.
         ;; Use the original MathJax attribute as each row's distinct
         ;; owner, and its decoded value as the global HTML id.
         (when-let* ((targets (t--pget info :html-latex-targets)))
           (maphash (lambda (id number)
                      (when (gethash (number-to-string number) seen)
                        (t--register-id id (xml-substitute-special id) info)))
                    targets))
         (if (eq (t--pget info :with-latex) 'svg-by-mathjax)
             (t--hoist-svg-defs html)
           html)))
      ((or 'mathjax 't)
       (if-let* ((tex (t--nw-p (t--pget info :html-latex-preamble))))
           (progn
             (when (string-search "\\)" tex)
               (t-error
                "#+HTML_LATEX preamble must not contain \\) in client MathJax mode"))
             (concat "<div hidden>\\(\n"
                     (t--encode-plain-text tex)
                     "\n\\)</div>\n" body))
         body))
      (_ body))))

(defun t-inner-template (contents info)
  "Build the document body from the transcoded CONTENTS and INFO.

INFO is the export options plist.  The body is the zeroth section
\(the content before the first headline, stored by
`org-w3ctr-section' in the `:zeroth-section-output' key of INFO),
then the table of contents, the CONTENTS wrapped in a <main>
element, and the footnote section.  For body-only exports, finalize
the math markup here."
  (declare (ftype (function ((or null string) list) string))
           (important-return-value t))
  ;; See also `org-html-inner-template'.
  (let ((body (concat
               (t--pget info :zeroth-section-output)
               (t--build-table-of-contents info)
               "<main>\n"
               contents
               "</main>\n"
               (t--footnote-section info))))
    (if (memq 'body-only (t--pget info :export-options))
        (t--latex-finalize-body body info)
      body)))

(defun t--logo-image-link (objects info)
  "Return the single image link in the parsed logo OBJECTS.
Use the inline image rules in INFO.  For a clickable image, expand
the image description on a copy of the outer link.
Signal `org-w3ctr-error' for any other content."
  (declare (ftype (function (list list) list)) (important-return-value t))
  (let* ((nodes (seq-remove (lambda (obj) (and (stringp obj) (not (t--nw-p obj))))
                            objects))
         (link (and (length= nodes 1) (org-element-type-p (car nodes) 'link)
                    (car nodes))))
    ;; Expand on a copy so a caller can reuse the original Org objects.
    (when (and link (org-element-contents link))
      (setq link (org-element-copy link t))
      (t--expand-image-links link info))
    (unless (and link (t-inline-image-p link info))
      (t-error "Invalid HTML_LOGO: expected one image link, got %s"
               (or (ignore-errors (org-element-interpret-data objects))
                   objects)))
    link))

(defconst t--logo-drive-path-regexp
  (rx string-start (any "A-Za-z") ":"
      (or "\\" (seq "/" (or string-end (not (any "/"))))))
  "Match a drive path prefix, excluding URLs such as x://host/logo.svg.")

(defun t--logo-source-p (src)
  "Return non-nil if SRC is a bare image URL or file path.
Recognize absolute URLs, image data URLs, Windows drive paths, paths
with a directory, and image file names.  A path with spaces can use
Org bracket link syntax."
  (declare (ftype (function (string) t)) (pure t) (important-return-value t))
  (let ((case-fold-search t)
        (drive (string-match-p t--logo-drive-path-regexp src)))
    (and (not (string-match-p (rx (or space (any "<>") "[[")) src))
         (or drive
             (not (string-match-p (rx (any "\\")) src)))
         (or drive
             (string-match-p (rx string-start
                                 (or (seq alpha (* (any alnum "+.-")) "://")
                                     "data:image/"))
                             src)
             (and (not (string-match-p (rx string-start alpha (* (any alnum "+.-")) ":")
                                       src))
                  (or (string-match-p (rx string-start (* (any alnum "._~-")) "/") src)
                      (string-match-p t-inline-image-path-regexp src)))))))

(defun t--render-logo-link (link info)
  "Render the validated logo LINK as an image using export INFO.
The same link may already be cached as an ordinary link in the body.
Use a fresh cache for the logo and restore both settings on exit."
  (declare (ftype (function (t list) string)) (important-return-value t))
  (let ((images (t--pget info :html-inline-images))
        (cache (t--pget info :exported-data)))
    (unwind-protect
        (progn
          (t--pput info :html-inline-images t)
          (t--pput info :exported-data (make-hash-table :test 'eq))
          (t--trim (org-export-data link info)))
      (t--pput info :exported-data cache)
      (t--pput info :html-inline-images images))))

(defun t-logo-default-format-function (info)
  "Return the header logo HTML for export INFO, or \"\".

Read `:html-logo' from INFO.  Reuse Org's parsed HTML_LOGO objects
while the keyword is unchanged, so links are translated only once.
Render a bare image source directly.  For Org syntax, export the single
image link or clickable image.  A nil or blank value omits the logo.

Wrap a non-blank result in `<div class=\"logo\">...</div>\\n'.  Signal
`org-w3ctr-error' for invalid logo input."
  (declare (ftype (function (list) string))
           (important-return-value t))
  (let* ((value (t--pget info :html-logo))
         (parsed (and (equal value (t--pget info :html-logo-source))
                      (t--pget info :html-logo-objects)))
         (logo (if parsed
                   (t--nw-trim (org-element-interpret-data parsed))
                 (if (stringp value) (t--nw-trim value) value)))
         (body
          (cond
           ((null logo) "")
           ((and (stringp logo) (t--logo-source-p logo))
            (t--format-image
             (if (string-match-p t--logo-drive-path-regexp logo)
                 (concat "file:///"
                         (url-hexify-string (string-replace "\\" "/" logo)
                                            t--file-url-path-chars))
               logo)))
           ((or (stringp logo) (proper-list-p logo))
            (let ((objects (or parsed
                               (if (stringp logo)
                                   (org-element-parse-secondary-string
                                    logo (org-element-restriction 'keyword))
                                 logo))))
              (t--render-logo-link (t--logo-image-link objects info) info)))
           (t (t-error "Invalid :html-logo value: %S" logo)))))
    (if (string-empty-p body) ""
      (format "<div class=\"logo\">\n%s\n</div>\n" body))))

(defun t--build-title (info)
  "Build the HTML for the document title and subtitle.

INFO is the export options plist.  Return an <h1 id=\"title\">
holding the title and, when the subtitle is non-blank, a
<p id=\"w3c-state\"> holding it; return nil when `:with-title' is
nil.  An absent or blank title renders as a left-to-right mark:
invisible, but it keeps the heading anchor alive."
  (declare (ftype (function (list) (or null string)))
           (important-return-value t))
  (when (t--pget info :with-title)
    (let ((t--metadata-info info)
          (title (t--pget info :title))
          (subtitle (t--pget info :subtitle)))
      (concat
       (format "<h1 id=\"%s\">" (t--register-id 'title "title" info))
       (let ((tit (org-export-data title info)))
         (or (t--nw-p tit) "&lrm;"))
       "</h1>\n"
       ;; The subtitle rides in the W3C state line (id=\"w3c-state\"): a
       ;; real TR idiom, styled by the stylesheet's #w3c-state rule.
       (let ((sub (org-export-data subtitle info)))
         (when (t--nw-p sub)
           (format "<p id=\"%s\">%s</p>\n"
                   (t--register-id 'w3c-state "w3c-state" info)
                   sub)))))))

(defvar t--fixup-js-cache nil
  "Cached fixup JavaScript loaded from `assets/fixup.js'.

`org-w3ctr--load-fixup-js' stores the wrapped file contents here so
that repeated exports do not re-read the file; `org-w3ctr-clear-js'
resets it.")

(defun t--load-fixup-js ()
  "Return the fixup JavaScript for HTML export.

Return the cached `org-w3ctr--fixup-js-cache' when it is a
non-whitespace string.  Otherwise read `assets/fixup.js' from the
package directory with `org-w3ctr--load-file', wrap its contents in a
<script> element, store the result in the cache, and return it."
  (declare (ftype (function () string))
           (important-return-value t))
  (or (t--nw-p t--fixup-js-cache)
      (setq t--fixup-js-cache
            (format "<script>\n%s\n</script>\n"
                    (t--load-file
                     (file-name-concat t--dir "assets" "fixup.js"))))))

(defun t-clear-js ()
  "Clear the cached fixup script and client-side highlighting setup.

The next export that uses either bundled asset reads it from disk."
  (interactive)
  (setq t--fixup-js-cache nil
        t--fontify-client-config-cache nil))

(defun t--call-template-hook (option info)
  "Call the optional template hook OPTION in INFO, returning HTML or \"\".
Return \"\" when OPTION is nil or the hook returns nil.  Signal
`org-w3ctr-error' for a non-function hook or a non-string result."
  (declare (ftype (function (symbol list) string))
           (important-return-value t))
  (if-let* ((fun (t--pget info option)))
      (progn
        (unless (functionp fun)
          (t-error "Invalid %s: %S" option fun))
        (let ((out (funcall fun info)))
          (unless (string-or-null-p out)
            (t-error "%s returned %S; expected HTML or nil" option out))
          (or out "")))
    ""))

(defun t-template-1 (contents info)
  "Assemble the full HTML document around CONTENTS for INFO.

INFO is the export options plist.  Return the document as a
string: the doctype, an <html> element in the `:language'
language, the <head> from `org-w3ctr--build-head', and a <body>
holding, in order, the navbar from `:html-navbar-format-function',
a <div class=\"head\"> with the title and the preamble, CONTENTS,
the postamble, and (when `:html-include-fixup-js' is non-nil) the
fixup script.

Build the <body> components before <head> so that LaTeX math in
the visible title or subtitle increments `:html-math-count' before
`org-w3ctr--build-head' checks `org-w3ctr--has-math-p'."
  (declare (ftype (function ((or null string) list) string))
           (important-return-value t))
  (let ((body
         (concat
          ;; The navbar and logo hooks double as switches.  Nil omits them.
          (t--call-template-hook :html-navbar-format-function info)
          ;; Logo, title and preamble in the head block.  When
          ;; `:with-title' is nil, keep an invisible `#title' heading so
          ;; the back-to-top anchor still resolves.
          (format "<div class=\"head\">\n%s%s%s</div>\n"
                  (t--call-template-hook :html-logo-format-function info)
                  (or (t--build-title info)
                      (format "<h1 id=\"%s\">&lrm;</h1>\n"
                              (t--register-id 'title "title" info)))
                  (t--build-pre/postamble 'preamble info))
          contents
          ;; Postamble.
          (t--build-pre/postamble 'postamble info)
          ;; The fixup script, unless switched off: the document's own, else
          ;; the shipped default.
          (when (t--pget info :html-include-fixup-js)
            (let ((fixup (t--pget info :html-fixup-js)))
              (unless (string-or-null-p fixup)
                (t-error "Invalid :html-fixup-js: %S" fixup))
              (org-element-normalize-string
               (or (t--nw-p fixup)
                   (t--load-fixup-js)))))
          ;; Closing document.
          "</body>\n</html>")))
    (concat
     "<!DOCTYPE html>\n"
     (format "<html lang=\"%s\">\n"
             (t--encode-plain-text* (or (t--pget info :language) "")))
     (t--build-head info)
     "<body>\n"
     (t--latex-finalize-body body info))))

(defun t-template (contents info)
  "Assemble the complete document for CONTENTS and INFO.

This is the outer template Org calls: the document from
`org-w3ctr-template-1', after which the OINFO caches drop whatever
the export left in them.  CONTENTS is the transcoded body string
and INFO the export options plist."
  (declare (ftype (function ((or null string) list) string))
           (important-return-value t))
  (unwind-protect (t-template-1 contents info)
    (static-when t--oinfo-cache-p (t--oinfo-cleanup))))

;;;; Filter Functions

(defun t--check-boolean-option (name value)
  "Check VALUE for the #+OPTIONS switch NAME.
Signal `org-w3ctr-error' unless VALUE is t or nil."
  (declare (ftype (function (string t) null)))
  (unless (booleanp value)
    (t-error "Invalid #+OPTIONS: %s:%S (expected t or nil)" name value)))

(defun t--check-inline-image-rules (rules)
  "Validate inline image RULES before parsing the document.
Nil selects Org's default rules.  Otherwise RULES must be an alist
of link type strings paired with valid regular expressions.
Signal `org-w3ctr-error' on invalid input."
  (declare (ftype (function (t) null)))
  (unless (proper-list-p rules)
    (t-error "Invalid :html-inline-image-rules (expected a list): %S" rules))
  (dolist (rule rules)
    (unless (and (consp rule) (stringp (car rule)) (stringp (cdr rule)))
      (t-error "Invalid :html-inline-image-rules entry: %S" rule))
    (condition-case err
        (ignore (string-match-p (cdr rule) ""))
      (invalid-regexp
       (t-error "Invalid :html-inline-image-rules regexp in %S (%s)"
                rule (error-message-string err))))))

(defun t--check-text-markup-keys (alist)
  "Check the markup types in ALIST once per export.
Signal `org-w3ctr-error' for a malformed list or an unknown or
repeated type.  `org-w3ctr--wrap-markup' checks each selected wrapper."
  (declare (ftype (function (t) null)))
  (unless (proper-list-p alist)
    (t-error "Invalid :html-text-markup-alist (expected a list): %S" alist))
  (let (seen)
    (dolist (entry alist)
      (unless (memq (car-safe entry) t--text-markup-types)
        (t-error "Invalid :html-text-markup-alist entry: %S" entry))
      (when (memq (car entry) seen)
        (t-error "Duplicate :html-text-markup-alist key: %S" (car entry)))
      (push (car entry) seen))))

(defun t-options-filter (info _backend)
  "Check export options and record parsed keyword sources in INFO.
BACKEND is unused.  Return INFO.  Signal `org-w3ctr-error' for invalid
switches, image rules or markup keys even when unused.
Clear cached reads before user filters can change INFO in place."
  (declare (ftype (function (list symbol) list)))
  (unwind-protect
      (progn
        (t--check-boolean-option "html-inline-images"
                                 (t--pget info :html-inline-images))
        (t--check-boolean-option "html-self-link-headlines"
                                 (t--pget info :html-self-link-headlines))
        (t--check-boolean-option "html-style"
                                 (t--pget info :html-head-include-style))
        (t--check-boolean-option "cc-badges"
                                 (t--pget info :html-use-cc-badges))
        (t--check-boolean-option "html-preamble"
                                 (t--pget info :html-include-preamble))
        (t--check-boolean-option "html-postamble"
                                 (t--pget info :html-include-postamble))
        (t--check-boolean-option "fixup-js"
                                 (t--pget info :html-include-fixup-js))
        (t--check-inline-image-rules (t--pget info :html-inline-image-rules))
        (t--check-text-markup-keys (t--pget info :html-text-markup-alist))
        ;; Org parses these keywords before running filters.  Remember
        ;; which text the objects belong to before user filters run.
        (when (t--pget info :html-navbar-objects)
          (t--pput info :html-navbar-source
                   (copy-sequence (t--pget info :html-link-navbar))))
        (when (t--pget info :html-logo-objects)
          (t--pput info :html-logo-source
                   (copy-sequence (t--pget info :html-logo))))
        info)
    ;; Org runs backend filters first.  A user's `plist-put' preserves
    ;; INFO's identity, so the parse-tree filter could hit a stale value.
    (static-when t--oinfo-cache-p (t--oinfo-cleanup))))

(defun t-image-link-filter (data _backend info)
  "Insert image links inside link descriptions in DATA.
BACKEND is unused.  INFO is the info plist.

This is the backend's `:filter-parse-tree' filter.  When
`:html-inline-images' is enabled, expand descriptions matching
`:html-inline-image-rules' after parsing the candidate link and
applying `:expand-links' to its file path.
Return DATA."
  (declare (ftype (function (t t list) t))
           (important-return-value t))
  (if (t--pget info :html-inline-images)
      (t--expand-image-links data info (t--pget info :expand-links))
    data))

(defun t-strip-zero-width-space (text _backend _info)
  "Return TEXT with all zero-width spaces (U+200B) removed.

Add this optional filter to `org-export-filter-plain-text-functions'
to remove spaces used as Org markup boundaries after parsing.
Other characters, including zero-width joiners, are preserved.
BACKEND and INFO are unused."
  (declare (ftype (function (string t list) string))
           (pure t) (important-return-value t))
  (string-replace "\u200b" "" text))

(defun t--check-id-fragments (info)
  "Check the final set of HTML IDs registered in INFO.
Signal `org-w3ctr-error' if a literal ID would intercept a URL fragment
intended for another element."
  (declare (ftype (function (list) null)))
  (when-let* ((cache (t--pget info :html-reference-cache)))
    ;; HTML tries the literal fragment before percent-decoding it.
    (maphash (lambda (_datum id)
               (let ((fragment (t--encode-fragment id)))
                 (when (and (not (equal fragment id))
                            (gethash fragment (cdr cache)))
                   (t-error "HTML id %S shadows the URL fragment of %S"
                            fragment id))))
             (car cache))))

(defun t-final-function (contents _backend info)
  "Check ID fragments and return HTML CONTENTS, optionally indented.
BACKEND is unused.  INFO is the export options plist.

This final output filter runs for full and body-only exports.
Indent when `:html-indent' is non-nil.  Clear the OINFO caches
even if checking or indentation fails."
  (declare (ftype (function (string t list) string))
           (important-return-value t))
  (unwind-protect
      (progn
        (t--check-id-fragments info)
        (if (not (t--pget info :html-indent))
            (substring-no-properties contents)
          (with-temp-buffer
            (insert contents)
            (delay-mode-hooks (html-mode))
            (indent-region (point-min) (point-max))
            (buffer-substring-no-properties (point-min) (point-max)))))
    (static-when t--oinfo-cache-p (t--oinfo-cleanup))))

;;; End-user functions

;;;###autoload
(defun t-export-as-html
    (&optional async subtreep visible-only body-only ext-plist)
  "Export the current buffer to an HTML buffer using UTF-8 and LF.

Pass ASYNC, SUBTREEP, VISIBLE-ONLY, BODY-ONLY and EXT-PLIST to
`org-export-to-buffer'.  Org controls Babel processing through
`org-export-use-babel'."
  (interactive)
  (org-export-to-buffer 'w3ctr "*Org w3ctr HTML Export*"
    async subtreep visible-only body-only ext-plist
    (lambda ()
      (set-auto-mode t)
      (setq buffer-file-coding-system 'utf-8-unix))))

;;;###autoload
(defun t-convert-region-to-html ()
  "Assume the current region has Org syntax, and convert it to HTML.

This can be used in any buffer.  For example, you can write an
itemized list in Org syntax in an HTML buffer and use this command
to convert it."
  (interactive)
  (org-export-replace-region-by 'w3ctr))

(defun t--file-extension (plist)
  "Return the HTML file extension for PLIST, with a leading dot.

PLIST is the caller's override ext-plist, not the export INFO; its
`:html-extension' wins over `org-w3ctr-extension', and \"html\" is
the last resort.
Return the empty string (no dot) when the resolved extension is
empty."
  (declare (ftype (function (list) string))
           (important-return-value t))
  (t--html-file-suffix (plist-get plist :html-extension)))

;;;###autoload
(defun t-export-to-html
    (&optional async subtreep visible-only body-only ext-plist)
  "Export the current buffer to an HTML file using UTF-8 and LF.

Use the extension from `org-w3ctr--file-extension'.  Pass ASYNC,
SUBTREEP, VISIBLE-ONLY, BODY-ONLY and EXT-PLIST to `org-export-to-file'.
For asynchronous export, include the resolved extension in EXT-PLIST
so links use the same suffix as the output file.
Org controls Babel processing through `org-export-use-babel'.
Signal `org-w3ctr-error' if the output would overwrite the source."
  (interactive)
  (let* ((extension (t--file-extension ext-plist))
         (file (org-export-output-file-name extension subtreep))
         (source (buffer-file-name (buffer-base-buffer)))
         (org-export-coding-system 'utf-8-unix))
    ;; Org appends the extension again on collision.  For an empty
    ;; extension this still names the source, even on async export.
    (when (and source (or (equal (expand-file-name file) source)
                          (file-equal-p file source)))
      (t-error "Refusing to overwrite the Org source: %s" source))
    (when async
      (setq ext-plist
            (org-combine-plists
             ext-plist (list :html-extension (string-remove-prefix "." extension)))))
    (org-export-to-file 'w3ctr file
      async subtreep visible-only body-only ext-plist)))

(provide 'ox-w3ctr)

;; Local variables:
;; read-symbol-shorthands: (("t-" . "org-w3ctr-"))
;; coding: utf-8-unix
;; indent-tabs-mode: nil
;; fill-column: 72
;; End:
