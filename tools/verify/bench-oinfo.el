;;; bench-oinfo.el --- Measure the OINFO cache against `plist-get'  -*- lexical-binding: t; -*-
;;
;; From the repository root (see tools/README.md for separate builds):
;;
;;   DRAFTS=/path/to/drafts/ OINFO=on \
;;     emacs --batch -L . -L tools/verify -l bench-oinfo
;;
;; Exports one document to capture a real INFO plist, then times,
;; for a few keys, `plist-get' on that plist and — when the cache is built in
;; — `(funcall 'oclosure info)': funcall on the closure *symbol*, which is
;; what an inlined `org-w3ctr--pget' call compiles into.  The pair index
;; shows how far `plist-get' has to walk, which is what decides the outcome.

(require 'ox-w3ctr)
(require 'benchmark)
(require 'env-md)

(defvar micro-n 1000000)
(defvar micro-doc
  (expand-file-name "2025-01-19-monads/index.org"
                    (or (getenv "DRAFTS")
                        (env-md-value "Drafts"))))
(defvar micro-info nil)

(defun micro-capture (_contents info)
  "Remember the first INFO plist an export passes to the template."
  (unless micro-info (setq micro-info info)))

(defun micro-time (thunk)
  "Return the best of three timings of THUNK (MICRO-N iterations each)."
  (let (times)
    (dotimes (_ 3) (push (car (benchmark-run 1 (funcall thunk))) times))
    (apply #'min times)))

(defun micro-measure (info key)
  "Print the `plist-get' and (if built in) cache timings for KEY in INFO."
  (let* ((tail (or (plist-member info key) (error "Missing INFO key %S" key)))
         (pair (/ (- (length info) (length tail)) 2))
         (sym (when org-w3ctr--oinfo-cache-p
                (or (alist-get key org-w3ctr--oinfo-cache-alist)
                    (error "Uncached INFO key %S" key)))))
    ;; Warm the closure and check its result before timing either lookup.
    (when (and sym (not (eq (funcall sym info) (cadr tail))))
      (error "OINFO value differs from INFO for %S" key))
    (let ((plist (micro-time (lambda () (dotimes (_ micro-n) (plist-get info key)))))
          (cached (when sym
                    (micro-time (lambda () (dotimes (_ micro-n) (funcall sym info)))))))
      (princ (format "MICRO-REAL %-32s pair#%-4d plist=%.4f%s\n"
                     key pair plist
                     (if cached
                         (format " oclosure=%.4f ratio=%.2f" cached (/ cached plist))
                       " oclosure=n/a (cache off)"))))))

(unless (and (file-regular-p micro-doc) (file-readable-p micro-doc))
  (error "Unreadable benchmark document %s" micro-doc))
(advice-add 'org-w3ctr-template :before #'micro-capture)
(unwind-protect
    (let ((buf (find-file-noselect micro-doc)))
      (unwind-protect
          (with-current-buffer buf (org-export-as 'w3ctr))
        (kill-buffer buf)))
  (advice-remove 'org-w3ctr-template #'micro-capture))

(princ (format "MICRO-REAL flavor=%s cache-p=%S plist-pairs=%d\n"
               (or (getenv "OINFO") "?")
               (and (bound-and-true-p org-w3ctr--oinfo-cache-p) t)
               (/ (length micro-info) 2)))
(dolist (key '(:title :with-latex :preserve-breaks :html-extension
               :html-timezone :html-inline-image-rules))
  (micro-measure micro-info key))
