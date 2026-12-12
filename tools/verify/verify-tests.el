;;; verify-tests.el --- Regression tests for verification scripts -*- lexical-binding: t; -*-

;; From the repository root, run Emacs with
;;   --batch -L . -L tools/verify -l verify-tests -f ert-run-tests-batch-and-exit

(require 'ert)
(require 'cl-lib)
(setq load-prefer-newer t)
(require 'ox-w3ctr)

(defvar micro-doc)
(defvar micro-n)
(defvar micro-info)
(declare-function micro-measure "bench-oinfo" (info key))

(defun w3verify--output (script)
  "Run SCRIPT in tools/verify and return its printed output."
  (with-temp-buffer
    (let ((file (expand-file-name script "tools/verify")))
      (insert-file-contents file)
      (with-output-to-string (eval-buffer nil standard-output file)))))

(ert-deftest w3verify-benchmark ()
  "Exercise the real benchmark on a repository document without timing thresholds."
  (let* ((micro-doc (expand-file-name "doc/lisp-export.org"))
         (micro-n 10000)
         (micro-info nil)
         (output (w3verify--output "bench-oinfo.el")))
    (should (string-search "MICRO-REAL :html-extension " output))
    (when org-w3ctr--oinfo-cache-p
      (should (string-search " ratio=" output)))
    (should-not (advice-member-p 'micro-capture 'org-w3ctr-template))
    ;; A value equal to the missing key must not count as a plist entry.
    (should (string-search "Missing INFO key"
                           (error-message-string
                            (should-error (micro-measure '(:title :absent) :absent)))))
    (when org-w3ctr--oinfo-cache-p
      (should (string-search "Uncached INFO key"
                             (error-message-string
                              (should-error (micro-measure '(:other nil) :other)))))
      (let ((org-w3ctr--oinfo-cache-alist '((:title . ignore))))
        (should (string-search "OINFO value differs"
                               (error-message-string
                                (should-error (micro-measure '(:title "A") :title)))))))))

(ert-deftest w3verify-benchmark-missing-document ()
  "Reject a missing corpus document before Emacs can create an empty buffer."
  (let ((micro-doc (expand-file-name "missing.org" "ox-w3ctr.el")))
    (should (string-search "Unreadable benchmark document"
                           (error-message-string
                            (should-error (w3verify--output "bench-oinfo.el")))))
    (should-not (advice-member-p 'micro-capture 'org-w3ctr-template))))

(ert-deftest w3verify-e2e-normalization ()
  "Fail before calling Node if the TeX normalizer returns nil."
  (cl-letf (((symbol-function 'org-w3ctr--normalize-latex) #'ignore))
    (should (string-search "Expected normalized TeX"
                           (error-message-string (should-error (w3verify--output "e2e.el")))))))

(ert-deftest w3verify-e2e-live ()
  "Exercise both MathJax formats and a full export with the Node helper."
  (skip-unless (org-w3ctr--jstools-available-p "mathjax"))
  (let ((output (w3verify--output "e2e.el")))
    (should (string-search (format "norm = %S" "\\(x^2\\)") output))
    (should (string-search "<msup>" output))
    (should (string-search "<svg " output))
    (should (string-search "e2e has <math: t" output))))

;;; verify-tests.el ends here
