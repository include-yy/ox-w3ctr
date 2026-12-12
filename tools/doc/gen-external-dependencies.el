;;; gen-external-dependencies.el --- Audit source references -*- lexical-binding: t; -*-

;; Run from the repository root in a fresh batch Emacs.
;;   emacs --batch -L . -l tools/doc/gen-external-dependencies.el
;;   emacs --batch -L . -l tools/doc/gen-external-dependencies.el -- --check
;;
;; Read unexpanded forms so an upstream macro's implementation is not
;; counted as a direct dependency.  The walker covers this file's syntax.
;; Check the raw Org tokens independently when adding new forms.

(setq org-export-backends nil)
(load "ox-w3ctr.el" nil t)
(when (or (featurep 'ox-html) (featurep 'ox-latex))
  (error "Run in a fresh Emacs without ox-html or ox-latex"))

(defvar w3dep-rows nil)
(defvar w3dep-decls nil)
(defvar w3dep-raw (make-hash-table :test #'eq))

(defun w3dep-external (s)
  "Test whether S is a symbol outside package and keyword namespaces."
  (and (symbolp s) s (not (eq s t)) (not (keywordp s))
       (not (string-prefix-p "org-w3ctr-" (symbol-name s)))
       (not (eq s 'org-export-w3ctr))))

(defun w3dep-raw-walk (x)
  "Record raw Org symbols in X, including data and binding positions."
  (cond ((consp x) (w3dep-raw-walk (car x)) (w3dep-raw-walk (cdr x)))
        ((vectorp x) (mapc #'w3dep-raw-walk x))
        ((and (symbol-with-pos-p x) (w3dep-external x))
         (when (string-prefix-p "org-" (symbol-name x))
           (puthash (bare-symbol x) t w3dep-raw)))))

(defun w3dep-mark (x role)
  "Record X as ROLE, preserving its source line."
  (when (and (symbol-with-pos-p x) (w3dep-external x))
    (push (list (bare-symbol x) role (line-number-at-pos (symbol-with-pos-pos x)))
          w3dep-rows)))

(defun w3dep-var (s role)
  "Record S under ROLE when it is a special variable."
  (when (and (w3dep-external s) (special-variable-p (bare-symbol s)))
    (w3dep-mark s role)))

(defun w3dep-pattern (p)
  "Visit executable parts of pcase pattern P, skipping bindings."
  (when (consp p)
    (cond ((eq (car p) 'pred)
           (if (symbolp (cadr p)) (w3dep-mark (cadr p) 'predicate)
             (w3dep-walk (cadr p))))
          ((eq (car p) 'guard) (w3dep-walk (cadr p)))
          ((not (eq (car p) 'quote))
           (w3dep-pattern (car p)) (w3dep-pattern (cdr p))))))

(defun w3dep-bq (x)
  "Visit unquoted expressions within backquote template X."
  (when (consp x)
    (if (memq (car x) '(\, \,@)) (w3dep-walk (cadr x))
      (w3dep-bq (car x)) (w3dep-bq (cdr x)))))

(defun w3dep-walk (x)
  "Visit source form X before macro expansion."
  (if (symbolp x) (w3dep-var x 'variable)
    (when (consp x)
      (let ((op (car x)) (a (cdr x)))
        (unless (symbolp op) (error "Unexpected head %S" op))
        (w3dep-mark op 'call)
        (cond
         ((eq op 'quote) nil)
         ((eq op '\`) (w3dep-bq (car a)))
         ((eq op 'function)
          (if (symbolp (car a)) (w3dep-mark (car a) 'function-ref) (w3dep-walk (car a))))
         ((memq op '(defun defsubst define-inline defvar defconst
                           defcustom defgroup oclosure-define))
          (let ((owner (bare-symbol (car a))))
            (when (eq op 'defvar) (w3dep-mark (car a) 'declaration))
            (when (eq op 'defgroup)
              (w3dep-mark (cadr (plist-get (cdddr a) :group)) 'custom-group))
            (when (eq owner 'org-w3ctr-fontify-engines)
              (dolist (pair (cadr (cadr a)))
                (w3dep-mark (plist-get (cdr pair) :available) 'callback)
                (w3dep-mark (plist-get (cdr pair) :fontify) 'callback)))
            (when (eq owner 'org-w3ctr-fontify-faces)
              (dolist (pair (cadr (cadr a))) (w3dep-mark (car pair) 'face)))
            (when (eq owner 'org-w3ctr-fontify-lang-alist)
              (dolist (entry (cadr (cadr a)))
                (w3dep-mark (plist-get (cdr entry) :font-lock) 'mode-default)))
            (unless (eq op 'oclosure-define)
              (mapc #'w3dep-walk (if (memq op '(defun defsubst define-inline))
                                     (cddr a) (cdr a))))))
         ((eq op 'declare)
          (dolist (d a) (push (bare-symbol (car d)) w3dep-decls)))
         ((eq op 'org-export-define-backend)
          (dolist (entry (nth 2 (cadr (plist-get (cddr a) :menu-entry))))
            (when (consp (nth 2 entry)) (w3dep-walk (nth 2 entry))))
          (dolist (entry (cadr (plist-get (cddr a) :options-alist)))
            (w3dep-mark (nth 3 entry) 'option-default)))
         ((memq op '(lambda pcase-lambda inline-letevals rx-let))
          (mapc #'w3dep-walk (cdr a)))
         ((eq op 'oclosure-lambda)
          (dolist (b (cdar a)) (w3dep-walk (cadr b)))
          (mapc #'w3dep-walk (cddr a)))
         ((eq op 'rx) nil)
         ((memq op '(let let* if-let* when-let* and-let* pcase-let pcase-let*))
          (dolist (b (car a))
            (cond ((symbolp b) (w3dep-var b 'binding))
                  ((and (null (cdr b)) (not (memq op '(let let*)))) (w3dep-walk (car b)))
                  (t (w3dep-var (car b) 'binding) (w3dep-walk (cadr b)))))
          (mapc #'w3dep-walk (cdr a)))
         ((memq op '(dolist pcase-dolist dotimes))
          (mapc #'w3dep-walk (cdar a)) (mapc #'w3dep-walk (cdr a)))
         ((eq op 'cond) (dolist (b a) (mapc #'w3dep-walk b)))
         ((eq op 'pcase)
          (w3dep-walk (car a))
          (dolist (b (cdr a)) (w3dep-pattern (car b)) (mapc #'w3dep-walk (cdr b))))
         ((eq op 'condition-case)
          (w3dep-walk (cadr a))
          (dolist (b (cddr a))
            (dolist (s (ensure-list (car b))) (w3dep-mark s 'condition))
            (mapc #'w3dep-walk (cdr b))))
         ((memq op '(setq setq-local))
          (while a (w3dep-var (pop a) 'write) (w3dep-walk (pop a))))
         (t
          (when (eq op 'make-hash-table)
            (let ((test (plist-get a :test)))
              (when (eq (car-safe test) 'quote) (w3dep-mark (cadr test) 'function-ref))))
          (when (and (memq op '(signal make-instance fboundp require))
                     (eq (car-safe (car a)) 'quote))
            (w3dep-mark (cadar a) (cdr (assq op '((signal . condition) (make-instance . class)
                                                  (fboundp . probe) (require . feature))))))
          (mapc #'w3dep-walk a)))))))

(with-temp-buffer
  (set-syntax-table emacs-lisp-mode-syntax-table)
  (insert-file-contents "ox-w3ctr.el")
  (goto-char (point-min))
  (re-search-forward "read-symbol-shorthands:[ \t]*")
  (let ((read-symbol-shorthands (read (current-buffer)))
        (symbols-with-pos-enabled t))
    (goto-char (point-min))
    (while (progn (forward-comment (point-max)) (not (eobp)))
      (let ((x (read-positioning-symbols (current-buffer))))
        (w3dep-raw-walk x)
        (w3dep-walk x)))))

(defun w3dep-kind (role)
  "Return the namespace for a source ROLE."
  (cond ((memq role '(variable binding write declaration option-default)) 'variable)
        ((memq role '(call predicate callback function-ref probe)) 'function)
        (t role)))

(defun w3dep-lib (s kind)
  "Return the defining library of S in namespace KIND, if recorded."
  (let ((file (symbol-file s (if (eq kind 'variable) 'defvar 'defun))))
    (if file
        (file-name-sans-extension
         (file-name-nondirectory (string-remove-suffix ".gz" file)))
      "No Lisp file")))

(defun w3dep-names (symbols)
  "Format SYMBOLS in alphabetical order as Markdown code."
  (mapconcat (lambda (s) (format "`%s`" s))
             (sort (copy-sequence symbols) #'string<) ", "))

(defun w3dep-generate ()
  "Generate Markdown tables from the classified source references."
  (let ((unclassified (copy-hash-table w3dep-raw))
        (seen (make-hash-table :test #'equal))
        (libs (make-hash-table :test #'equal))
        (org (make-hash-table :test #'equal))
        (totals (make-hash-table))
        extra requires autoloads)
    (pcase-dolist (`(,s ,role ,line) (reverse w3dep-rows))
      (let* ((kind (w3dep-kind role))
             (key (cons kind s))
             (api (memq kind '(function variable))))
        (when (and api (gethash s w3dep-raw))
          (push line (gethash key org)))
        (unless (gethash key seen)
          (puthash key t seen)
          (remhash s unclassified)
          (cond
           (api
            (when (and (eq kind 'function) (not (fboundp s))
                       (not (eq role 'probe)))
              (error "Unresolved function %s at line %d" s line))
            (when (and (eq kind 'function) (autoloadp (symbol-function s)))
              (push s autoloads))
            (incf (gethash kind totals 0))
            (push s (gethash (cons (w3dep-lib s kind) kind) libs)))
           ((eq kind 'feature) (push s requires))
           (t (push s (alist-get kind extra)))))))
    (when (> (hash-table-count unclassified) 0)
      (error "Review unclassified Org symbols: %S" (hash-table-keys unclassified)))
    (with-temp-buffer
      (insert (format "The source uses **%d functions, macros and special forms** and **%d variables**.\n"
                      (gethash 'function totals) (gethash 'variable totals)))
      (insert (format "Of these, **%d** belong to Org.\n\n" (hash-table-count org)))
      (insert "Explicit requires are " (w3dep-names requires) ".\n\n")
      (insert "Functions still autoloaded with default backends disabled are "
              (if autoloads (w3dep-names autoloads) "none") ".\n\n")
      (insert "## Org interfaces\n\n"
              "Counts include function values and availability checks. "
              "Line numbers link to the first occurrence.\n\n"
              "| Library | Symbol | Kind | Uses | Line |\n|---|---|---|---:|---:|\n")
      (dolist (key (sort (hash-table-keys org)
                         (lambda (a b)
                           (if (eq (cdr a) (cdr b)) (string< (car a) (car b))
                             (string< (cdr a) (cdr b))))))
        (let* ((s (cdr key)) (kind (car key))
               (lines (gethash key org))
               (start (apply #'min lines)))
          (insert (format "| `%s` | `%s` | %s | %d | [%d](../ox-w3ctr.el#L%d) |\n"
                          (w3dep-lib s kind) s kind (length lines) start start))))
      (insert "\n## All external functions and variables\n\n"
              "The function column includes macros, special forms and callbacks. "
              "Emacs reports no Lisp file for many built-ins.\n\n"
              "| Library | Count | Functions | Variables |\n|---|---:|---|---|\n")
      (dolist (lib (sort (delete-dups (mapcar #'car (hash-table-keys libs))) #'string<))
        (let ((fs (gethash (cons lib 'function) libs))
              (vs (gethash (cons lib 'variable) libs)))
          (insert (format "| %s | %d | %s | %s |\n" lib (+ (length fs) (length vs))
                          (w3dep-names fs) (w3dep-names vs)))))
      (insert "\n## Other references\n\n")
      (dolist (entry (nreverse extra))
        (insert (format "- `%s` — %s\n" (car entry) (w3dep-names (cdr entry)))))
      (insert "\n## Declaration attributes\n\n")
      (dolist (attr (sort (delete-dups (copy-sequence w3dep-decls)) #'string<))
        (insert (format "- `%s` — %d\n" attr (seq-count (lambda (x) (eq attr x)) w3dep-decls))))
      (insert "\n")
      (buffer-string))))

(let* ((file "doc/external-dependencies.md")
       (text (w3dep-generate))
       (coding-system-for-write 'utf-8-unix))
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (search-forward "<!-- BEGIN GENERATED -->\n")
    (let* ((start (point))
           (end (progn (search-forward "<!-- END GENERATED -->") (match-beginning 0))))
      (cond ((equal text (buffer-substring-no-properties start end))
             (princ "EXTERNAL-DEPENDENCIES-OK\n"))
            ((member "--check" command-line-args-left)
             (princ "EXTERNAL-DEPENDENCIES-DRIFT\n")
             (kill-emacs 1))
            (t
             (delete-region start end)
             (goto-char start)
             (insert text)
             (write-region (point-min) (point-max) file nil 'silent)
             (princ "Updated doc/external-dependencies.md\n"))))))

;;; gen-external-dependencies.el ends here
