;;; gen-info-contract.el --- Generate/check doc/info-contract.md -*- lexical-binding:t -*-

;; Usage (from repo root):
;;   emacs --batch -L . -l tools/doc/gen-info-contract.el            # regenerate
;;   emacs --batch -L . -l tools/doc/gen-info-contract.el -- --check # verify no drift

;;; Code:

(setq load-prefer-newer t)
(require 'ox)
(require 'ox-w3ctr)

(defconst ox-w3ctr-doc--upstream-ox-options
  '(:select-tags :exclude-tags :expand-links
    :with-archived-trees :with-clocks :with-drawers
    :with-emphasize :with-entities :with-fixed-width
    :with-footnotes :with-inlinetasks :with-planning
    :with-properties :with-special-rows :with-statistics-cookies
    :with-sub-superscript :with-tables :with-tasks
    :with-timestamps
    :headline-levels :section-numbers :with-broken-links
    :with-cite-processors :cite-export)
  "Global `ox.el' options handled upstream by `ox.el' or `oc.el'.")

(defconst ox-w3ctr-doc--framework-keys
  '(:back-end :base-directory :export-options :exported-data
    :id-alist :input-file :parse-tree :translate-alist)
  "Non-option `ox.el' / `ext-plist' keys touched by `ox-w3ctr.el'.")

(defun ox-w3ctr-doc--record (table key fn)
  "Record FN under keyword KEY in hash TABLE."
  (when (keywordp key)
    (let ((cur (gethash key table)))
      (unless (memq fn cur)
        (puthash key (cons fn cur) table)))))

(defun ox-w3ctr-doc--walk (form fn readers writers)
  "Walk FORM inside FN, populating READERS and WRITERS hash tables."
  (when (consp form)
    (let ((head (car form)))
      (cond
       ((eq head 'quote) nil)
       ((and (eq head 'org-w3ctr--pget) (keywordp (nth 2 form)))
        (ox-w3ctr-doc--record readers (nth 2 form) fn)
        (dolist (sub (cdr form))
          (ox-w3ctr-doc--walk sub fn readers writers)))
       ((and (eq head 'org-w3ctr--pput) (keywordp (nth 2 form)))
        (ox-w3ctr-doc--record writers (nth 2 form) fn)
        (dolist (sub (cdr form))
          (ox-w3ctr-doc--walk sub fn readers writers)))
       ((and (memq head '(org-w3ctr--fontify-policy
                          org-w3ctr--call-template-hook))
             (keywordp (nth 1 form)))
        (ox-w3ctr-doc--record readers (nth 1 form) fn)
        (dolist (sub (cdr form))
          (ox-w3ctr-doc--walk sub fn readers writers)))
       (t
        (ox-w3ctr-doc--walk head fn readers writers)
        (ox-w3ctr-doc--walk (cdr form) fn readers writers))))))

(defun ox-w3ctr-doc--scan-accesses (file)
  "Scan FILE for `info' reads and writes.
Return (READERS . WRITERS), each an alist of (KEY . (FN ...))."
  (let ((readers (make-hash-table :test #'eq))
        (writers (make-hash-table :test #'eq)))
    (with-temp-buffer
      (setq-local read-symbol-shorthands '(("t-" . "org-w3ctr-")))
      (insert-file-contents file)
      (goto-char (point-min))
      (condition-case nil
          (while t
            (let ((form (read (current-buffer))))
              (when (and (consp form)
                         (memq (car form) '(defun defsubst define-inline defmacro)))
                (ox-w3ctr-doc--walk (cdddr form) (cadr form) readers writers))))
        (end-of-file nil)))
    (let ((to-alist
           (lambda (tbl)
             (let (acc)
               (maphash (lambda (k v)
                          (push (cons k (sort (copy-sequence v)
                                              (lambda (a b)
                                                (string< (symbol-name a)
                                                         (symbol-name b)))))
                                acc))
                        tbl)
               (sort acc (lambda (a b)
                           (string< (symbol-name (car a))
                                    (symbol-name (car b)))))))))
      (cons (funcall to-alist readers)
            (funcall to-alist writers)))))

(defun ox-w3ctr-doc--fmt-fns (fns)
  "Format list of function symbols FNS for a Markdown table cell."
  (if (null fns)
      "—"
    (mapconcat (lambda (fn) (format "`%s`" fn)) fns ", ")))

(defun ox-w3ctr-doc--fmt-val (v)
  "Format an option metadata value V for a Markdown table cell."
  (cond
   ((null v) "—")
   ((stringp v) (format "`%s`" (replace-regexp-in-string "|" "\\\\|" v)))
   (t (format "`%S`" v))))

(defun ox-w3ctr-doc--generate-body ()
  "Generate the Markdown body for `doc/info-contract.md'."
  (let* ((accesses (ox-w3ctr-doc--scan-accesses "ox-w3ctr.el"))
         (readers (car accesses))
         (writers (cdr accesses))
         (oinfo-props (and (boundp 'org-w3ctr--oinfo-cache-props)
                           org-w3ctr--oinfo-cache-props))
         (backend (org-export-get-backend 'w3ctr))
         (w3-opts (org-export-backend-options backend))
         (w3-keys (mapcar #'car w3-opts))
         (ox-opts (sort (copy-sequence org-export-options-alist)
                        (lambda (a b)
                          (string< (symbol-name (car a))
                                   (symbol-name (car b))))))
         (ox-keys (mapcar #'car ox-opts))
         (all-touched (sort (delete-dups (append (mapcar #'car readers)
                                                 (mapcar #'car writers)))
                            (lambda (a b)
                              (string< (symbol-name a) (symbol-name b)))))
         (dead-w3 nil)
         (ox-direct nil)
         (ox-unread nil)
         (private-keys nil))
    (dolist (entry w3-opts)
      (unless (assq (car entry) readers)
        (push (car entry) dead-w3)))
    (dolist (entry ox-opts)
      (let ((k (car entry)))
        (cond
         ((assq k readers) (push entry ox-direct))
         ((memq k ox-w3ctr-doc--upstream-ox-options) nil)
         (t (push entry ox-unread)))))
    (setq ox-direct (nreverse ox-direct)
          ox-unread (nreverse ox-unread))
    (dolist (k all-touched)
      (unless (or (memq k ox-keys)
                  (memq k w3-keys)
                  (memq k ox-w3ctr-doc--framework-keys))
        (push k private-keys)))
    (setq private-keys (nreverse private-keys))
    (with-temp-buffer
      ;; Section 1: ox-w3ctr :options-alist
      (insert (format "## 1. `ox-w3ctr` Back-End Options (`:options-alist`, %d keys)\n\n"
                      (length w3-opts)))
      (insert (format "Dead options (0 readers): **%d**.\n\n" (length dead-w3)))
      (when dead-w3
        (insert (format "Unread: %s\n\n"
                        (mapconcat (lambda (k) (format "`%s`" k))
                                   (nreverse dead-w3) ", "))))
      (insert "| Key | Keyword | `#+OPTIONS` | Default | Behavior | OINFO | Readers |\n")
      (insert "|---|---|---|---|---|---|---|\n")
      (dolist (entry w3-opts)
        (let* ((k (nth 0 entry))
               (kw (nth 1 entry))
               (opt (nth 2 entry))
               (def (nth 3 entry))
               (beh (nth 4 entry))
               (in-oinfo (if (memq k oinfo-props) "yes" "—"))
               (rds (cdr (assq k readers))))
          (insert (format "| `%s` | %s | %s | %s | %s | %s | %s |\n"
                          k
                          (ox-w3ctr-doc--fmt-val kw)
                          (ox-w3ctr-doc--fmt-val opt)
                          (ox-w3ctr-doc--fmt-val def)
                          (ox-w3ctr-doc--fmt-val beh)
                          in-oinfo
                          (ox-w3ctr-doc--fmt-fns rds)))))
      (insert "\n")
      ;; Section 2: ox.el global options
      (insert (format "## 2. `ox.el` Global Options (`org-export-options-alist`, %d keys)\n\n"
                      (length ox-opts)))
      (insert (format "### 2.1 Read directly by `ox-w3ctr` (%d keys)\n\n"
                      (length ox-direct)))
      (insert "| Key | Keyword | `#+OPTIONS` | Overridden | OINFO | Readers |\n")
      (insert "|---|---|---|---|---|---|\n")
      (dolist (entry ox-direct)
        (let* ((k (nth 0 entry))
               (kw (nth 1 entry))
               (opt (nth 2 entry))
               (ovr (if (memq k w3-keys) "yes" "no"))
               (in-oinfo (if (memq k oinfo-props) "yes" "—"))
               (rds (cdr (assq k readers))))
          (insert (format "| `%s` | %s | %s | %s | %s | %s |\n"
                          k
                          (ox-w3ctr-doc--fmt-val kw)
                          (ox-w3ctr-doc--fmt-val opt)
                          ovr
                          in-oinfo
                          (ox-w3ctr-doc--fmt-fns rds)))))
      (insert "\n")
      (let (upstream)
        (dolist (k ox-w3ctr-doc--upstream-ox-options)
          (when (memq k ox-keys) (push k upstream)))
        (insert (format "### 2.2 Handled upstream by `ox.el` / `oc.el` (%d keys)\n\n"
                        (length upstream)))
        (insert (mapconcat (lambda (k) (format "`%s`" k))
                           (sort upstream
                                 (lambda (a b)
                                   (string< (symbol-name a) (symbol-name b))))
                           ", "))
        (insert "\n\n"))
      (insert (format "### 2.3 Unread / ignored by `ox-w3ctr` (%d keys)\n\n"
                      (length ox-unread)))
      (insert "| Key | Keyword | `#+OPTIONS` |\n")
      (insert "|---|---|---|\n")
      (dolist (entry ox-unread)
        (insert (format "| `%s` | %s | %s |\n"
                        (nth 0 entry)
                        (ox-w3ctr-doc--fmt-val (nth 1 entry))
                        (ox-w3ctr-doc--fmt-val (nth 2 entry)))))
      (insert "\n")
      ;; Section 3: framework keys touched by ox-w3ctr
      (insert (format "## 3. `ox.el` / `ext-plist` Framework Keys Touched by `ox-w3ctr` (%d keys)\n\n"
                      (length ox-w3ctr-doc--framework-keys)))
      (insert "| Key | OINFO | Readers | Writers |\n")
      (insert "|---|---|---|---|\n")
      (dolist (k ox-w3ctr-doc--framework-keys)
        (insert (format "| `%s` | %s | %s | %s |\n"
                        k
                        (if (memq k oinfo-props) "yes" "—")
                        (ox-w3ctr-doc--fmt-fns (cdr (assq k readers)))
                        (ox-w3ctr-doc--fmt-fns (cdr (assq k writers))))))
      (insert "\n")
      ;; Section 4: private runtime slots
      (insert (format "## 4. `ox-w3ctr` Private Runtime Slots (%d keys)\n\n"
                      (length private-keys)))
      (insert "| Key | OINFO | Readers | Writers |\n")
      (insert "|---|---|---|---|\n")
      (dolist (k private-keys)
        (insert (format "| `%s` | %s | %s | %s |\n"
                        k
                        (if (memq k oinfo-props) "yes" "—")
                        (ox-w3ctr-doc--fmt-fns (cdr (assq k readers)))
                        (ox-w3ctr-doc--fmt-fns (cdr (assq k writers))))))
      (buffer-string))))

(defun ox-w3ctr-doc--splice (doc-file generated)
  "Return DOC-FILE contents with the GENERATED block spliced between markers."
  (let ((begin-marker "<!-- BEGIN GENERATED -->\n")
        (end-marker "<!-- END GENERATED -->"))
    (with-temp-buffer
      (insert-file-contents doc-file)
      (goto-char (point-min))
      (unless (search-forward begin-marker nil t)
        (error "Missing %s in %s" (string-trim begin-marker) doc-file))
      (let ((start (point)))
        (unless (search-forward end-marker nil t)
          (error "Missing %s in %s" end-marker doc-file))
        (delete-region start (match-beginning 0))
        (goto-char start)
        (insert generated))
      (buffer-string))))

(let* ((check-only (member "--check" command-line-args-left))
       (doc-file "doc/info-contract.md")
       (generated (ox-w3ctr-doc--generate-body))
       (updated (ox-w3ctr-doc--splice doc-file generated))
       (current (with-temp-buffer
                  (insert-file-contents doc-file)
                  (buffer-string))))
  (if check-only
      (if (string= current updated)
          (princ "INFO-CONTRACT-OK\n")
        (princ "INFO-CONTRACT-DRIFT: run `emacs --batch -L . -l tools/doc/gen-info-contract.el`\n")
        (kill-emacs 1))
    (let ((coding-system-for-write 'utf-8-unix))
      (with-temp-file doc-file
        (insert updated)))
    (princ (format "Updated %s\n" doc-file))))

;;; gen-info-contract.el ends here
