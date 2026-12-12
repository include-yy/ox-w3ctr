;;; check-user-docs.el --- Check documented W3CTR options -*- lexical-binding: t; -*-

;;; Commentary:

;; From the repository root, run Emacs with --batch -L . -l tools/doc/check-user-docs.el.
;; Use backticks or Org verbatim markup for option names.  Write a
;; switch with a trailing colon and a scalar default as NAME (default VALUE),
;; marking NAME and VALUE separately.  Read option values as data only.

;;; Code:

(require 'ox)
(require 'seq)
(require 'wid-edit)
(setq load-prefer-newer t)
(require 'ox-w3ctr)
(let ((command-line-args-left '("--check")))
  (load "tools/doc/gen-info-contract.el" nil t)
  (load "tools/doc/gen-option-compatibility.el" nil t))

(defconst w3docs--files
  '(("README.md" "html-inline-images:" "html-self-link-headlines:"
     "html-preamble:" "html-postamble:" "date:" "creator:")
    ("doc/fontify.org" "org-w3ctr-fontify-method" "org-w3ctr-fontify-run-mode-hooks"
     "org-w3ctr-fontify-face-fallback" "org-w3ctr-fontify-shiki-timeout"
     "org-w3ctr-fontify-on-error" "org-w3ctr-fontify-unknown-language")
    ("doc/lisp-export.org" "org-w3ctr-allow-eval")
    ("doc/element-spec.org" ":html-checkbox-type" ":with-latex" ":html-container"
     ":html-toplevel-hlevel" ":html-honor-ox-headline-levels" ":html-toc-element"))
  "Documents and required default declarations, without duplicating values.")

(defconst w3docs--options
  (append (org-export-get-all-options 'w3ctr) org-export-options-alist)
  "Option entries in Org's lookup order, with W3CTR overrides first.")

(defconst w3docs--keywords
  (append (delq nil (mapcar #'cadr w3docs--options))
          org-element-affiliated-keywords
          '("ATTR__" "ATTR_HTML" "BEGIN" "END" "OPTIONS" "H" "HTML" "D" "E" "TOC"))
  "Declared keywords plus Org syntax and W3CTR body directives.")

(defconst w3docs--private-keys
  (with-temp-buffer
    (insert-file-contents "doc/info-contract.md")
    (search-forward "Private Runtime Slots")
    (let ((end (save-excursion (search-forward "<!-- END GENERATED -->"))) keys)
      (while (re-search-forward "^| `\\(:[^`]+\\)` |" end t)
        (push (match-string 1) keys))
      keys))
  "Internal INFO entries from the checked inventory.")

(defun w3docs--switch (name)
  "Return the option declaration for switch NAME or report an error."
  (declare (ftype (function (string) list)) (important-return-value t))
  (or (seq-find (lambda (entry)
                  (and (nth 2 entry) (string-equal-ignore-case name (nth 2 entry))))
                w3docs--options)
      (error "Unknown #+OPTIONS switch %s" name)))

(defun w3docs--default (name shown)
  "Check the scalar default SHOWN for NAME against the loaded declarations."
  (declare (ftype (function (string string) null)))
  (let* ((source (cond ((string-suffix-p ":" name)
                        (nth 3 (w3docs--switch (substring name 0 -1))))
                       ((string-prefix-p ":" name)
                        (nth 3 (or (assq (intern-soft name) w3docs--options)
                                   (error "Unknown INFO option %s" name))))
                       (t (or (intern-soft name) (error "Unknown variable %s" name)))))
         (value (if (booleanp source) source (default-value source))))
    (unless (equal shown (format "%s" value))
      (error "%s default is %S, documented as %s" name value shown))))

(defun w3docs--options-line (text)
  "Validate the switches in TEXT without evaluation and return their count."
  (declare (ftype (function (string) integer)))
  (let ((pos 0) (count 0))
    (while (string-match "[^ \t]" text pos)
      (setq pos (match-beginning 0))
      (unless (eq pos (string-match "\\([^ \t]+?\\):" text pos))
        (error "Expected SWITCH:VALUE at %s" (substring text pos)))
      (let* ((name (match-string 1 text))
             (start (match-end 0))
             (entry (w3docs--switch name))
             (source (nth 3 entry))
             (type (if (booleanp source) 'boolean (get source 'custom-type)))
             (read-value
              (if (or (= start (length text)) (memq (aref text start) '(?\s ?\t)))
                  (error "Missing value immediately after %s:" name)
                (condition-case nil (read-from-string text start)
                  (error (error "Malformed value for %s: %s" name (substring text start))))))
             (value (car read-value)))
        (setq pos (cdr read-value))
        (when (and (< pos (length text)) (not (memq (aref text pos) '(?\s ?\t))))
          (error "Unexpected text after %s: %s" name (substring text pos)))
        (when (and type (not (widget-apply (widget-convert type) :match value)))
          (error "Invalid value for %s: %S" name value))
        (when (eq (car entry) :html-fontify-method)
          (ignore (org-w3ctr--fontify-chain value)))
        (incf count)))
    count))

(defun w3docs--references (file)
  "Validate the names and examples in FILE's buffer and return their count."
  (declare (ftype (function (string) integer)))
  (let ((refs 0) (case-fold-search nil))
    (goto-char (point-min))
    ;; Word boundaries also work next to Org's verbatim delimiters.
    (while (re-search-forward "\\borg-\\(?:w3ctr\\|export\\)-[a-zA-Z0-9_/-]+" nil t)
      (let* ((name (match-string 0))
             (symbol (intern-soft name)))
        (unless (and symbol (or (boundp symbol) (fboundp symbol)
                                (get symbol 'error-conditions)))
          (error "Unknown Lisp name %s" name))
        (incf refs)))
    (goto-char (point-min))
    (while (re-search-forward "[`=]\\(:[a-zA-Z][a-zA-Z0-9_/-]*\\)\\(?:[`=]\\|[ \t]\\)" nil t)
      (let ((key (match-string 1)))
        (unless (or (assq (intern-soft key) w3docs--options)
                    (member key w3docs--private-keys)
                    ;; Attribute, header and engine vocabulary outside INFO.
                    (member key '(":self-link" ":fontify" ":id" ":available"
                                  ":hint" ":decline" ":inherit")))
          (error "Unknown INFO key %s" key))
        (incf refs)))
    (goto-char (point-min))
    (while (re-search-forward "#\\+\\([a-zA-Z0-9_/-]+\\)\\(?:\\[.*?\\]\\)?:" nil t)
      (let ((name (upcase (match-string 1))))
        (unless (or (member name w3docs--keywords)
                    ;; The migration note names the old ox-latex keyword.
                    (and (equal file "README.md") (equal name "LATEX")
                         (eq (char-before (match-beginning 0)) ?`)
                         (eq (char-after) ?`)))
          (error "Unknown document keyword #+%s:" name))
        (incf refs)))
    (goto-char (point-min))
    (let ((case-fold-search t)
          (org-w3ctr-fontify-engines org-w3ctr-fontify-engines))
      ;; Accept tutorial engines only after their explicit registration.
      ;; The placeholders validate names without running example code.
      (while (re-search-forward
              (concat "(add-to-list 'org-w3ctr-fontify-engines[ \t\n]+'(\\([-a-z0-9]+\\) "
                      "\\|#\\+OPTIONS:[ \t]+\\([^`=\n]+\\)") nil t)
        (if-let* ((engine (match-string 1)))
            (push (list (intern engine) :fontify #'ignore :available #'always)
                  org-w3ctr-fontify-engines)
          (incf refs (w3docs--options-line (match-string 2))))))
    (goto-char (point-min))
    (while (re-search-forward "[`=]\\([a-zA-Z][a-zA-Z0-9-]*:[^`= \t\n]*\\)[`=]" nil t)
      (let ((token (match-string 1)))
        (if (string-suffix-p ":" token)
            (ignore (w3docs--switch (substring token 0 -1)))
          (w3docs--options-line token))
        (incf refs)))
    refs))

(defun w3docs--wrappers ()
  "Check default markup tags in the element spec against both wrapper ends."
  (declare (ftype (function () integer)))
  (let ((types '(bold italic underline verbatim code strike-through)))
    (dolist (type types)
      (goto-char (point-min))
      (unless (re-search-forward (format "^:CUSTOM_ID: el-%s$" type) nil t)
        (error "Missing markup entry for %s" type))
      (let ((end (save-excursion (re-search-forward "^\\*+ " nil t))))
        (unless (re-search-forward " is =\\([a-z0-9]+\\)=" end t)
          (error "Missing default tag for %s" type))
        (let ((tag (match-string 1))
              (wrapper (alist-get type org-w3ctr-text-markup-alist)))
          (unless (equal wrapper (cons (format "<%s>" tag) (format "</%s>" tag)))
            (error "Default wrapper for %s is %S, documented as <%s>"
                   type wrapper tag)))))
    (length types)))

(defun w3docs--scan (file)
  "Check FILE in the current buffer and return reference and default counts."
  (declare (ftype (function (string) list)) (important-return-value t))
  (let ((case-fold-search nil) defaults)
    (condition-case err
        (let ((refs (w3docs--references file)))
          ;; The highlighting guide's policy table lists the default first.
          (goto-char (point-min))
          (while (re-search-forward
                  (concat "[`=]\\([^`= \t\n]+\\)[`=][ \t\n]+"
                          "(default [`=]\\([^`= \t\n]+\\)[`=])"
                          "\\|^|[^|\n]+| =\\(org-w3ctr-[a-z-]+\\)= +| =\\([^=\n]+\\)=")
                  nil t)
            (let ((name (or (match-string 1) (match-string 3)))
                  (value (or (match-string 2) (match-string 4))))
              (w3docs--default name value)
              (push name defaults)))
          (dolist (required (cdr (assoc file w3docs--files)))
            (unless (member required defaults)
              (error "Missing default declaration for %s" required)))
          (list refs (+ (length defaults)
                        (if (equal file "doc/element-spec.org") (w3docs--wrappers) 0))))
      (error (error "%s:%d: %s" file (line-number-at-pos) (error-message-string err))))))

(condition-case err
    (progn
      (dolist (file (mapcar #'car w3docs--files))
        (with-temp-buffer
          (insert-file-contents file)
          (pcase-let ((`(,refs ,defaults) (w3docs--scan file)))
            (princ (format "DOC %s references=%d defaults=%d\n" file refs defaults)))))
      (princ "USER-DOCS-OK\n"))
  (error
   (princ (format "USER-DOCS-DRIFT %s\n" (error-message-string err)))
   (kill-emacs 1)))

;;; check-user-docs.el ends here
