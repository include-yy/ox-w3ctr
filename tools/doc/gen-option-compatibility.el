;;; gen-option-compatibility.el --- Compare Org HTML backends -*- lexical-binding: t; -*-

;; From the repository root in a fresh batch process:
;;   emacs --batch -L . -l tools/doc/gen-option-compatibility.el
;;   emacs --batch -L . -l tools/doc/gen-option-compatibility.el -- --check
;;
;; The backends supply the interface data.  Keep the judgments below
;; explicit so that a new or removed key requires review.

(setq load-prefer-newer t)
(require 'ox-html)
(load "ox-w3ctr.el" nil t)

(defconst w3opt--contracts
  '((:html-footnote-wrapper checked "A pair of raw HTML strings wraps the reference. Replaces the single HTML format string.")
    (:html-footnote-separator caller "Raw separator between adjacent references. No file keyword.")
    (:html-footnote-section-title caller "Escaped text for the heading of the references section. No section template.")
    (:html-checkbox-type checked "Choices are `unicode`, `ascii`, `html`. Checked when a checkbox occurs.")
    (:html-special-block-alist checked "Validate registry entries and duplicate names. Handlers may supply complete output.")
    (:html-special-block-head-function hook "Called with SPECS and INFO only for used registry entries. May return nil to omit the head fragment.")
    (:with-latex checked "Both accept `nil`, `verbatim`, `mathjax` and `t`. Also supports server SVG, MathML and `custom`. No HTML preview-process selection.")
    (:html-latex-preamble raw "Shared by client and server MathJax. Client mode rejects `\\)` in the preamble.")
    (:html-math-custom-format-function hook "Custom math receives FRAG and INFO. The renderer may return nil to omit a fragment.")
    (:html-fontify-faces checked "Validate face names and lowercase slug syntax.")
    (:html-fontify-extra-faces checked "Same shape as the base table. Earlier extra entries take precedence.")
    (:html-fontify-lang-alist checked "Validate language names, property lists and engine-specific values.")
    (:html-fontify-face-fallback checked "One of `inherit`, `inline` or `none`.")
    (:html-fontify-run-mode-hooks caller "Boolean for major-mode initialization.")
    (:html-fontify-reuse-buffer caller "Boolean for reuse of highlighting buffers.")
    (:html-fontify-shiki-timeout checked "Finite positive number of seconds or `nil` for the RPC default.")
    (:html-fontify-method checked "Registered engine, ordered list of distinct engines or `nil`. Engine names exclude booleans and keywords. The block parameter `:fontify` overrides the file setting.")
    (:html-fontify-on-error checked "On engine failure choose `error`, `warn` or `silent`.")
    (:html-fontify-unknown-language checked "For unknown languages choose `error`, `warn` or `plain`.")
    (:html-fontify-client-config checked "String or `nil`. Blank selects the bundled client fragment. Nil suppresses it.")
    (:html-fontify-client-head-function hook "Client highlighter setup. Called only for client-side languages.")
    (:html-text-markup-alist checked "Use literal [prefix and suffix pairs](#inline-markup). The options filter rejects unknown and repeated keys. A missing or nil wrapper leaves text unwrapped. Defaults use `<s>` and `<u>`.")
    (:html-timezone checked "Source timezone for timestamps. Validate the designator when resolving the offset.")
    (:html-export-timezone checked "Target timezone for exported dates. Nil uses the source setting.")
    (:html-timestamp-formats checked "Raw Org text, nil, or a pair of date and date-time formats.")
    (:html-timestamp-format-function hook "A required formatter receives TIMESTAMP and INFO and returns a string.")
    (:html-link-org-files-as-html caller "Rewrite the .org extension in file links. No document switch.")
    (:html-inline-images flag "On by default. Nil renders body images as links and suppresses figures. The header logo is independent.")
    (:html-inline-image-rules checked "The options filter checks every link type and regexp pair before parsing, even when images are disabled. Different default extensions. Nil selects Org's default rule.")
    (:html-extension checked "Reject a leading dot, slash, backslash or NUL. Internal dots are allowed. Nil keeps the configured extension. An empty string removes the suffix from output names and rewritten .org links.")
    (:html-external-link-function hook "Resolve file search options and cross-file IDs from TYPE, RAW-PATH, PATH, OPTION and INFO.")
    (:html-todo-kwd-class-prefix caller "Class prefix for TODO keywords. No document switch.")
    (:html-todo-format-function hook "Format a TODO keyword separately from the rest of the headline.")
    (:html-priority-format-function hook "Format a validated priority value.")
    (:html-tags-format-function hook "Format headline tags after visibility filtering.")
    (:html-tag-class-prefix caller "Class prefix for tags. No document switch.")
    (:html-headline-format-function hook "Format the bare title, including TODO, priority and tags. See the HTML formatter migration below.")
    (:html-toplevel-hlevel checked "Integer from 2 through 6. Checked by headline and TOC builders.")
    (:html-honor-ox-headline-levels caller "Also apply Org's headline depth cutoff. Levels beyond h6 always become list items.")
    (:html-container checked "Accept section, article, aside, nav, div, blockquote, figure, fieldset, search or an ASCII custom element name. Nil selects div. The inner template supplies main. A per-heading HTML_CONTAINER property overrides the option.")
    (:html-self-link-headlines flag "On by default in W3CTR and off by default in HTML. Nil removes heading self-links while preserving IDs and TOC links.")
    (:html-heading-format-function hook "Build the outer heading from HEADLINE, TITLE, level, ID, class and INFO.")
    (:html-viewport checked "Validate the list, entry shape, keys and values before building the viewport meta tag. Keyword and boolean keys are rejected.")
    (:html-meta-tags checked "Accept a list or an INFO function producing meta entries. Check entries when building the head.")
    (:author checked "Overrides Org's parsed AUTHOR with space-joined text. Requires a string or nil when authors are enabled.")
    (:description raw "Description metadata. Repeated lines join with newlines.")
    (:keywords raw "Keyword metadata. Repeated lines join with spaces.")
    (:html-mathjax-config caller "Client MathJax setup as raw head content. No HTML_MATHJAX option parser.")
    (:html-math-head-function hook "Select math setup when math is present. Server renderers supply their own head fragment.")
    (:html-head checked "Raw head content or an INFO function. Checks the input type and result.")
    (:html-head-extra checked "Same contract as HTML_HEAD. Both precede special-block scripts.")
    (:html-head-include-style flag "Same `html-style` switch, different plist key and stylesheet.")
    (:html-link-home raw "Legacy navigation URL. Nil or a string; a non-nil non-string value signals an error when the bar is built. Does not rewrite file links.")
    (:html-link-up raw "Legacy navigation URL. Nil or a string; a non-nil non-string value signals an error when the bar is built. If only one URL is supplied, the legacy bar uses it twice.")
    (:html-home/up-format checked "Format string with UP then HOME. Format errors become package errors. Only used on the legacy path.")
    (:html-link-navbar checked "Org text, parsed Org objects, a vector of URL/name string pairs or nil. Use a vector for pairs. The default formatter parses strings and copies lists; custom formatters receive the value unchanged; body-only exports and disabled navbars skip preparation.")
    (:html-navbar-objects internal "The default formatter reuses Org's parsed keyword unless a filter changes :html-link-navbar. Supply :html-link-navbar from Lisp.")
    (:html-navbar-format-function hook "An INFO function or nil. Nil as the option or the function result omits the entire navigation bar.")
    (:html-use-cc-badges flag "Whether the default license formatter includes badges for applicable licenses.")
    (:html-license checked "The default license formatter looks up the symbol in the license table. Nil is a registered choice.")
    (:html-license-format-function hook "Render the license row in the default preamble.")
    (:html-cc-badges-format-function hook "Render badges for LICENSE and INFO. Returning nil or an empty string omits the icons.")
    (:html-include-preamble flag "Allow the configured preamble function to run. Nil suppresses the preamble.")
    (:html-preamble hook "INFO function or nil, set in Lisp. No HTML_PREAMBLE keyword or language template.")
    (:html-include-postamble flag "Allow the configured postamble function to run. Nil suppresses the postamble.")
    (:html-postamble hook "INFO function or nil, set in Lisp. No HTML_POSTAMBLE keyword, auto mode or language template.")
    (:creator raw "With `creator:t`, the default preamble inserts the creator string as HTML. Nil and blank strings display `[Not Specified]`.")
    (:html-toc-element checked "Only `ul` or `ol` for the TOC list.")
    (:html-toc-title checked "Plain text for the automatic TOC heading. HTML markup is escaped.")
    (:html-toc-headline-format-function hook "Render a TOC entry using the temporary TOC backend.")
    (:html-logo checked "A source string or an Org image link, including a linked image. The HTML_LOGO keyword expands Org macros. Literal Windows drive paths become percent-encoded file URIs. The default renderer ignores the body image switch.")
    (:html-logo-objects internal "The default formatter reuses Org's parsed keyword unless a filter changes :html-logo. Supply :html-logo from Lisp.")
    (:html-logo-format-function hook "An INFO function or nil. Nil as the option or the function result omits the logo.")
    (:html-include-fixup-js flag "Include the W3C fixup script at the end of the body.")
    (:html-fixup-js raw "Raw script fragment. Nil or a string; blank selects the bundled script when enabled, and a non-nil non-string value signals an error when emitted.")
    (:subtitle delegated "Secondary Org string parsed by Org and exported with the title.")
    (:html-indent caller "Run HTML mode indentation on the final output. No document switch."))
  "Review notes by W3CTR key, with the current validation boundary.")

(defconst w3opt--migration
  '(("The document shell emits HTML5. There is no doctype, XML declaration or fancy-mode selector."
     :html-doctype :html-html5-fancy :html-xml-declaration)
    ("No general shell or div mapping. Use the specific container and heading options where applicable."
     :html-content-class :html-divs)
    ("No absolute-URL switch. Home and up configure navigation only."
     :html-link-use-abs-url)
    ("Use the optional `:base-directory` in the export plist. There is no matching file keyword."
     :html-base-directory)
    ("Select a math mode with `tex:`. Client setup uses `:html-mathjax-config` and `:html-math-head-function`. No direct mapping."
     :html-mathjax :html-mathjax-options :html-mathjax-template)
    ("No equivalent image-generation or equation-reference template option."
     :html-latex-image-options :html-equation-reference-format)
    ("Use `#+HTML_LATEX:` for MathJax definitions. Keep LaTeX package imports in `#+LATEX_HEADER:`."
     :latex-header)
    ("The same `html-style:` switch maps to `:html-head-include-style`."
     :html-head-include-default-style)
    ("The W3C fixup script has its own `fixup-js:` switch. It serves a different purpose."
     :html-head-include-scripts)
    ("Use explicit CUSTOM_ID and NAME. ID generation and collision checks are backend policies."
     :html-allow-name-attribute-in-anchors :html-prefer-user-labels)
    ("Replace the reference format with `:html-footnote-wrapper`, a prefix/suffix pair."
     :html-footnote-format)
    ("Set `:html-footnote-section-title` for the heading only. The section structure is fixed."
     :html-footnotes-section)
    ("No matching formatter hook."
     :html-format-drawer-function :html-format-inlinetask-function)
    ("Use `:html-headline-format-function` for title contents. Check its six arguments and the separate outer heading hook."
     :html-format-headline-function)
    ("No built-in InfoJS integration."
     :html-infojs-options :html-infojs-template :html-use-infojs :infojs-opt)
    ("Timestamp rendering and preamble metadata are separate. No single metadata format option."
     :html-metadata-timestamp-format)
    ("Use an INFO function for the corresponding preamble or postamble."
     :html-postamble-format :html-preamble-format)
    ("No configurable table template. Explicit attributes can change attributes, not table structure."
     :html-table-align-individual-fields :html-table-caption-above
     :html-table-data-tags :html-table-header-tags
     :html-table-use-header-tags-for-first-column :html-table-attributes
     :html-table-row-open-tag :html-table-row-close-tag)
    ("Add a validation link in a custom postamble if needed."
     :html-validation-link)
    ("No matching wrap-lines switch. Source rendering and highlighting have their own controls."
     :html-wrap-src-lines)
    ("No built-in Klipse integration. Client highlighting does not execute the example."
     :html-klipsify-src :html-klipse-css :html-klipse-js :html-klipse-selection-script))
  "Migration notes followed by the HTML-only keys each note covers.")

(defun w3opt--check-keys (label keys reviewed)
  "Check that KEYS and REVIEWED agree for LABEL, without duplicates."
  (let ((missing (seq-difference keys reviewed))
        (stale (seq-difference reviewed keys)))
    (unless (and (not missing) (not stale)
                 (= (length keys) (length (delete-dups (copy-sequence keys))))
                 (= (length reviewed) (length (delete-dups (copy-sequence reviewed)))))
      (error "%s: missing %S, stale %S (also check duplicate keys)"
             label missing stale))))

(defun w3opt--code (value)
  "Return VALUE as inline code in a Markdown table cell."
  (let ((print-escape-newlines t))
    (concat "`" (replace-regexp-in-string "|" "\\|" (prin1-to-string value) t t) "`")))

(defun w3opt--default (entry)
  "Show the declared default in ENTRY and short, stable values."
  (let ((source (nth 3 entry)))
    (if (and (symbolp source) (not (booleanp source)) (boundp source)
             (not (memq source '(user-full-name org-w3ctr-creator-string
                                                org-html-creator-string))))
        (let ((value (symbol-value source)))
          (if (or (symbolp value) (numberp value)
                  (and (stringp value) (< (length value) 40)
                       (not (string-match-p "[\n`]" value)))
                  (eq source 'org-w3ctr-footnote-wrapper))
              (concat (w3opt--code source) " → " (w3opt--code value))
            (w3opt--code source)))
      (w3opt--code source))))

(defun w3opt--input (entry)
  "Describe the keyword, switch and handling of repeated input in ENTRY."
  (let ((keyword (nth 1 entry)) (switch (nth 2 entry)) (behavior (nth 4 entry)))
    (if (or keyword switch)
        (string-join
         (delq nil (list (and keyword (format "`#+%s:`" keyword))
                         (and switch (format "`%s:`" switch))
                         (and behavior (w3opt--code behavior))))
         " ")
      "—")))

(defun w3opt--reader-lines ()
  "Index the first option table of the generated INFO contract."
  (with-temp-buffer
    (insert-file-contents "doc/info-contract.md")
    (goto-char (point-min))
    (let ((end (save-excursion (re-search-forward "^## 2\\. "))) lines)
      (while (re-search-forward "^| `\\(:[^`]+\\)` |" end t)
        (push (cons (intern (match-string 1)) (line-number-at-pos)) lines))
      lines)))

(defun w3opt--generate ()
  "Build the option comparison from both registered backends."
  (let* ((w (org-export-backend-options (org-export-get-backend 'w3ctr)))
         (h (org-export-backend-options (org-export-get-backend 'html)))
         (wk (mapcar #'car w))
         (hk (mapcar #'car h))
         (shared (seq-filter (lambda (k) (memq k hk)) wk))
         (only-h (seq-difference hk wk))
         (readers (w3opt--reader-lines))
         (defaults (mapcar (lambda (e) (nth 3 e)) w))
         (other-custom
          (seq-remove (lambda (s) (memq s defaults))
                      (mapcar #'car (get 'org-export-w3ctr 'custom-group))))
         (changed-input
          (seq-filter (lambda (k)
                        (not (equal (w3opt--input (assq k w))
                                    (w3opt--input (assq k h)))))
                      shared))
         (overrides (seq-filter (lambda (k) (assq k org-export-options-alist)) wk)))
    (w3opt--check-keys "W3CTR" wk (mapcar #'car w3opt--contracts))
    (w3opt--check-keys "HTML" hk (append shared (apply #'append (mapcar #'cdr w3opt--migration))))
    (w3opt--check-keys "INFO contract" wk (mapcar #'car readers))
    (with-temp-buffer
      (insert (format "## Backend declarations\n\nW3CTR declares **%d** keys and HTML declares **%d**. "
                      (length wk) (length hk))
              (format "**%d** keys share a name, **%d** occur only in W3CTR's list and **%d** only in HTML's list.\n\n"
                      (length shared) (- (length wk) (length shared)) (length only-h))
              (format "Of the shared keys, **%d** have different document inputs or parsing rules.\n\n"
                      (length changed-input))
              (format "W3CTR declares %d file keywords and %d switches. %d keys have neither.\n\n"
                      (length (delete-dups (delq nil (mapcar #'cadr w))))
                      (seq-count #'caddr w)
                      (seq-count (lambda (e) (not (or (cadr e) (caddr e)))) w))
              "The following Custom settings have no backend option entry.\n\n"
              (mapconcat #'w3opt--code (sort other-custom #'string<) ", ") ".\n\n"
              "W3CTR overrides these global Org declarations. A backend may inherit a global key even when it has no local entry.\n\n"
              "| Key | Org input | Org default | W3CTR input | W3CTR default |\n|---|---|---|---|---|\n")
      (dolist (key overrides)
        (let ((org (assq key org-export-options-alist)) (entry (assq key w)))
          (insert (format "| `%s` | %s | %s | %s | %s |\n" key
                          (w3opt--input org) (w3opt--code (nth 3 org))
                          (w3opt--input entry) (w3opt--default entry)))))
      (insert "\n## Shared keys\n\n"
              "Compare the document inputs before reusing an HTML file. See the W3CTR inventory below for value and output differences.\n\n"
              "| Key | HTML input | W3CTR input | HTML default | W3CTR default |\n|---|---|---|---|---|\n")
      (dolist (key shared)
        (let ((html (assq key h)) (entry (assq key w)))
          (insert (format "| `%s` | %s | %s | %s | %s |\n" key
                          (w3opt--input html) (w3opt--input entry)
                          (w3opt--default html) (w3opt--default entry)))))
      (insert "\n## W3CTR inventory\n\n"
              "Keys link to their readers in the INFO contract. The table follows backend registration order.\n\n"
              "| Key | Document input | Default | Handling | Contract and migration notes |\n|---|---|---|---|---|\n")
      (dolist (entry w)
        (let* ((key (car entry))
               (note (assq key w3opt--contracts))
               (handling (if (eq (cadr note) 'hook)
                             (if (eq (get (nth 3 entry) 'custom-type) 'function)
                                 "required hook" "optional hook")
                           (cadr note))))
          (insert (format "| [`%s`](info-contract.md#L%d) | %s | %s | %s | %s |\n"
                          key (alist-get key readers) (w3opt--input entry)
                          (w3opt--default entry) handling (nth 2 note)))))
      (insert "\n## HTML-only declarations\n\n"
              "These keys have no same-name W3CTR declaration. An alternative may cover only part of the HTML behavior.\n\n"
              "| HTML key | HTML input | HTML default | Migration |\n|---|---|---|---|\n")
      (dolist (key only-h)
        (let ((html (assq key h))
              (note (seq-find (lambda (group) (memq key (cdr group))) w3opt--migration)))
          (insert (format "| `%s` | %s | %s | %s |\n" key
                          (w3opt--input html) (w3opt--default html) (car note)))))
      (insert "\n")
      (buffer-string))))

(let ((file "doc/option-compatibility.md")
      (generated (w3opt--generate))
      (coding-system-for-write 'utf-8-unix))
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (search-forward "<!-- BEGIN GENERATED -->\n")
    (let* ((start (point))
           (end (progn (search-forward "<!-- END GENERATED -->") (match-beginning 0))))
      (cond ((equal generated (buffer-substring-no-properties start end))
             (princ "OPTION-COMPATIBILITY-OK\n"))
            ((member "--check" command-line-args-left)
             (princ "OPTION-COMPATIBILITY-DRIFT\n")
             (kill-emacs 1))
            (t
             (delete-region start end)
             (goto-char start)
             (insert generated)
             (write-region (point-min) (point-max) file nil 'silent)
             (princ "Updated doc/option-compatibility.md\n"))))))

;;; gen-option-compatibility.el ends here
