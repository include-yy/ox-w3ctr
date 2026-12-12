;;; verify-html.el --- Check a document or corpus without hashes -*- lexical-binding: t; -*-

;;; Commentary:

;; Set DOC for one Org file, or DRAFTS for a corpus.  From the repo root:
;;   Emacs arguments: --batch -L . -L .agents/skills/ox-w3ctr-verify/scripts -l verify-html
;; Always check original HTML.  Exit unsuccessfully for any violation.

;;; Code:

(defvar vc-html-only)
(let ((vc-html-only t))
  (load "verify-corpus.el" nil t))

;;; verify-html.el ends here
