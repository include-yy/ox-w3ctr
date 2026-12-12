;;; verify-corpus.el --- Hash and validate every corpus export in one pass  -*- lexical-binding: t; -*-
;;
;;; Commentary:

;; Usage: from a build directory of ox-w3ctr, with this skill's scripts
;; directory on the load path (the full recipe is in references/harness.md):
;;
;;   Emacs arguments: --batch -L . -L .agents/skills/ox-w3ctr-verify/scripts -l verify-corpus
;;
;; Set DRAFTS to a directory of trusted Org documents.  Export uses the
;; same Org settings as verify-oinfo.el.
;;
;; Export each DRAFTS/*/index.org once.  Check the original HTML with
;; the same independent validator as the Element Spec.  Normalize only
;; for the comparison hash.  Report every failing document and exit
;; unsuccessfully for any failure, including an empty corpus.

;;; Code:

(setq enable-local-variables nil system-time-locale "C")
(require 'ox-w3ctr)
(require 'seq)
(require 'env-md)
(require 'w3ctr-html-check
         (expand-file-name "../../../../doc/w3ctr-html-check.el"
                           (file-name-directory load-file-name)))

(defvar vc-html-only nil
  "Non-nil for the verify-html entry point, which also accepts DOC.")

(defconst vc-ts-regexp
  "[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}T[0-9]\\{2\\}:[0-9]\\{2\\}Z"
  "The export-timestamp comment's ISO time.")
(defconst vc-ref-regexp "org[0-9a-f]\\{4,\\}"
  "Org's random reference ids: `org' plus hex digits (7 or 8 in practice).")

(defun vc-refs (s)
  "Count reference patterns in S for comparison diagnostics."
  (declare (ftype (function (string) integer)) (important-return-value t))
  (let ((n 0) (pos 0))
    (while (string-match vc-ref-regexp s pos)
      (setq n (1+ n) pos (match-end 0)))
    n))

(defun vc-docs ()
  "Return the requested document or every readable DRAFTS/*/index.org."
  (declare (ftype (function () list)) (important-return-value t))
  (if-let* ((one (and vc-html-only (getenv "DOC"))))
      (list (expand-file-name one))
    (let ((drafts (or (getenv "DRAFTS") (env-md-value "Drafts")
                      (error "Set DRAFTS to the corpus directory"))))
      (seq-filter #'file-readable-p
                  (mapcar (lambda (d) (expand-file-name "index.org" d))
                          (directory-files drafts t "\\`[0-9]"))))))

(defun vc-norm (s)
  "Hide the export timestamp and Org's random reference ids in S.

Backslashes are doubled on purpose: inside a Lisp string an invalid escape
such as \\{ drops the backslash and the interval then silently matches a
literal brace instead of four or more hex digits."
  (declare (ftype (function (string) string)) (important-return-value t))
  (replace-regexp-in-string
   vc-ref-regexp "ORGREF"
   (replace-regexp-in-string vc-ts-regexp "TIMESTAMP" s t t)))

(defun vc-export (file)
  "Export FILE in its own buffer, leaving the document on disk unchanged."
  (declare (ftype (function (string) string)) (important-return-value t))
  (unless (and (file-regular-p file) (file-readable-p file))
    (error "Unreadable Org document %s" file))
  (let ((buf (find-file-noselect file)))
    (unwind-protect
        (with-current-buffer buf (org-export-as 'w3ctr))
      (kill-buffer buf))))

(let* ((docs (vc-docs))
       (t0 (float-time))
       (n 0) (errs 0) (len 0) (bad-parse 0) (dup-docs 0)
       (unresolved-docs 0) (unresolved 0) (nested 0) (ids 0) (links 0))
  (unless docs (error "No readable index.org files in the corpus"))
  (dolist (doc docs)
    (condition-case err
        (let* ((name (if vc-html-only doc
                       (file-name-nondirectory
                        (directory-file-name (file-name-directory doc)))))
               (html (vc-export doc))
               (result (condition-case problem
                           (w3ctr-html-check html)
                         (error
                          (setq bad-parse (1+ bad-parse))
                          (princ (format "PARSE %s %s\n" name (error-message-string problem)))
                          nil)))
               (dups (plist-get result :duplicates))
               (unres (plist-get result :unresolved))
               (issues (plist-get result :nesting)))
          (setq n (1+ n) len (+ len (length html)))
          (unless vc-html-only
            (princ (format "BATCH %s hash=%s norm=%s refs=%d len=%d\n"
                           name (md5 html) (md5 (vc-norm html)) (vc-refs html)
                           (length html))))
          (when result
            (setq ids (+ ids (hash-table-count (plist-get result :ids)))
                  links (+ links (plist-get result :links))))
          (when dups
            (setq dup-docs (1+ dup-docs))
            (princ (format "DUPID %s %S\n" name (seq-take dups 3))))
          (when unres
            (setq unresolved-docs (1+ unresolved-docs)
                  unresolved (+ unresolved (length unres)))
            (princ (format "UNRESOLVED %s n=%d %S\n"
                           name (length unres) (seq-take unres 4))))
          (when issues
            (setq nested (1+ nested))
            (princ (format "NESTING %s n=%d %S\n"
                           name (length issues) (seq-take issues 4)))))
      (error (setq errs (1+ errs))
             (princ (format "ERROR %s %S\n" doc err)))))
  (princ (format (concat "RESULT %s: flavor=%s docs=%d errors=%d parse-errors=%d"
                         " dup-id-docs=%d unresolved-docs=%d unresolved-links=%d"
                         " nesting-docs=%d ids=%d links=%d len=%d secs=%.3f\n")
                 (if vc-html-only "verify-html" "verify-corpus") (or (getenv "OINFO") "?")
                 n errs bad-parse dup-docs unresolved-docs unresolved nested ids links len
                 (- (float-time) t0)))
  (unless (zerop (+ errs bad-parse dup-docs unresolved-docs nested))
    (kill-emacs 1)))

;;; verify-corpus.el ends here
