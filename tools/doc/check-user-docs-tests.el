;;; check-user-docs-tests.el --- Drift tests for the user guides -*- lexical-binding: t; -*-

;;; Commentary:

;; From the repository root, use Emacs arguments
;;   --batch -L . -l tools/doc/check-user-docs-tests.el -f ert-run-tests-batch-and-exit
;; Only edit temporary buffers.  Each test starts with the checked documents.

;;; Code:

(require 'ert)
(load "tools/doc/check-user-docs.el" nil t)
(declare-function w3docs--scan "check-user-docs" (file))
(declare-function w3docs--options-line "check-user-docs" (text))

(ert-deftest w3docs-check-real-edits ()
  "Detect deliberate changes to defaults, symbols, keywords and examples."
  (pcase-dolist
      (`(,file ,original ,replacement ,diagnostic)
       '(("README.md" "`html-inline-images:` (default `t`)"
          "`html-inline-images:` (default `nil`)" "html-inline-images: default")
         ("README.md" "\n#+HTML_LATEX:" "\n#+LATEX:" "Unknown document keyword #+LATEX:")
         ("README.md" "html-self-link-headlines:nil" "html-self-link-headline:nil"
          "Unknown #+OPTIONS switch html-self-link-headline")
         ("README.md" "creator:t" "creator:typo" "Invalid value for creator")
         ("doc/fontify.org" "=org-w3ctr-fontify-faces=" "=org-w3ctr-fontify-facez="
          "Unknown Lisp name org-w3ctr-fontify-facez")
         ("doc/fontify.org" "(default =font-lock=)" "(default =plain=)"
          "org-w3ctr-fontify-method default")
         ("doc/fontify.org" "=warn=, =error=, =silent=" "=silent=, =error=, =warn="
          "org-w3ctr-fontify-on-error default")
         ("doc/fontify.org" "fontify:(font-lock shiki)" "fontify:(font-lock shikx)"
          "Unknown fontify method")
         ("doc/lisp-export.org" "(default =nil=)" "(default =t=)"
          "org-w3ctr-allow-eval default")
         ("doc/lisp-export.org" "#+CAPTION[Versions]:" "#+CAPTINO[Versions]:"
          "Unknown document keyword #+CAPTINO:")
         ("doc/element-spec.org" "=:with-drawers=" "=:with-drawerz=" "Unknown INFO key")
         ("doc/element-spec.org" "tex:mathjax" "tex:magic" "Invalid value for tex")
         ("doc/element-spec.org" "(default =section=)" "(default =article=)"
          ":html-container default")
         ("doc/element-spec.org" "is =b=." "is =strong=." "Default wrapper for bold")
         ("doc/element-spec.org" "(default =unicode=)" "" "Missing default declaration")))
    (ert-info ((format "%s: %s -> %s" file original replacement))
      (with-temp-buffer
        (insert-file-contents file)
        (let ((case-fold-search nil))
          (should (search-forward original nil t))
          (replace-match replacement t t))
        (let ((message (error-message-string (should-error (w3docs--scan file)))))
          (should (string-prefix-p (concat file ":") message))
          (should (string-search diagnostic message)))))))

(ert-deftest w3docs-check-source-drift ()
  "Detect changes to live defaults even when the guides are untouched."
  (pcase-dolist
      (`(,file ,variable ,value ,diagnostic)
       '(("README.md" org-w3ctr-inline-images nil "html-inline-images: default")
         ("doc/element-spec.org" org-w3ctr-text-markup-alist nil "Default wrapper")))
    (with-temp-buffer
      (insert-file-contents file)
      (let ((old (default-value variable)))
        (unwind-protect
            (progn
              (set-default variable value)
              (should (string-search
                       diagnostic (error-message-string (should-error (w3docs--scan file))))))
          (set-default variable old))))))

(ert-deftest w3docs-check-options ()
  "Check inherited and overridden switches, without evaluating examples."
  (should (= 4 (w3docs--options-line "toc:2 ^:{} tex:mathml-by-mathjax fontify:(plain shiki)")))
  (dolist (bad '("fontify: nil" "tex:" "tex:custom)" "html-preamble:0"
                 "fontify:(shiki shiki)" "fontify:(shout plain)"))
    (ert-info (bad) (should-error (w3docs--options-line bad))))
  (with-temp-buffer
    (insert "Example\n#+OPTIONS: toc:2 typo:t\n")
    (should (string-prefix-p
             "sample:2: Unknown #+OPTIONS switch typo"
             (error-message-string (should-error (w3docs--scan "sample")))))))

;;; check-user-docs-tests.el ends here
