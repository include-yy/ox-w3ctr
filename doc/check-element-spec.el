;;; check-element-spec.el --- Export and check the element spec -*- lexical-binding: t; -*-

;;; Commentary:

;; From the repository root, start Emacs with libxml support and pass
;;   --batch -L . -l doc/check-element-spec.el
;; The checked HTML goes to scratch/_demos/element-spec.html.
;; This checks coverage and structure.  Run ERT for behavior and errors.

;;; Code:

(setq load-prefer-newer t)
(require 'dom)
(require 'seq)
(require 'url-util)
(require 'ox-w3ctr)
(load "ox-w3ctr-tests.el" nil t)

(defun w3spec--export (entries)
  "Export the specification, checking that every function in ENTRIES runs."
  (declare (ftype (function (list) string)) (important-return-value t))
  (let ((org-export-use-babel nil)
        (org-w3ctr-allow-eval nil)
        (seen (make-hash-table :test #'eq))
        hooks html)
    (unwind-protect
        (progn
          (dolist (entry entries)
            (let* ((fn (cdr entry))
                   (record (lambda (&rest _) (puthash fn t seen))))
              (unless (equal (symbol-name fn) (format "org-w3ctr-%s" (car entry)))
                (error "Unexpected transcoder for %s: %s" (car entry) fn))
              (unless (ert-test-boundp fn)
                (error "Missing primary ERT test for %s" fn))
              (advice-add fn :before record)
              (push (cons fn record) hooks)))
          (with-temp-buffer
            (insert-file-contents "doc/element-spec.org")
            (org-mode)
            (setq html (org-export-as 'w3ctr))))
      (dolist (hook hooks)
        (advice-remove (car hook) (cdr hook))))
    (dolist (entry entries)
      (unless (gethash (cdr entry) seen)
        (error "No live example exercised %s" (cdr entry))))
    html))

(defun w3spec--check (html entries)
  "Check the rendered HTML against the registered back-end ENTRIES."
  (declare (ftype (function (string list) null)))
  (unless (libxml-available-p)
    (error "Checking the rendered specification requires Emacs with libxml"))
  (let* ((tree (with-temp-buffer
                 (insert html)
                 (libxml-parse-html-region (point-min) (point-max))))
         (ids (make-hash-table :test #'equal))
         (groups '((center-block . "greater-elements")
                   (export-block . "lesser-elements")
                   (entity . "objects")
                   (section . "headline-and-template")))
         (expected (mapcar #'car entries)))
    (dolist (node (dom-by-id tree "."))
      (let ((id (dom-attr node 'id)))
        (when (gethash id ids) (error "Duplicate HTML id %s" id))
        (puthash id node ids)))
    ;; A description list can absorb a following ordered example while
    ;; still exercising both the item and plain-list transcoders.
    (let* ((item (gethash "el-item" ids))
           (ordered (car (dom-by-tag item 'ol)))
           (first (car (dom-by-tag ordered 'li))))
      (unless (and first (equal (dom-attr first 'value) "4"))
        (error "The ordered example must start at four")))
    (dolist (pair '(("sample-table" . "Cell roles")
                    ("sample-source" . "Addition")
                    ("sample-example" . "sample-step")))
      (let ((href (concat "#" (car pair))))
        (unless (seq-some (lambda (a)
                            (and (equal (dom-attr a 'href) href)
                                 (equal (dom-text a) (cdr pair))))
                          (dom-by-tag tree 'a))
          (error "Missing example link %s to %s" (cdr pair) href))))
    (let ((toc (gethash "toc" ids)))
      (unless toc (error "Missing table of contents"))
      (let ((links (mapcar (lambda (a) (dom-attr a 'href)) (dom-by-tag toc 'a))))
        (dolist (entry entries)
          (unless (member (format "#el-%s" (car entry)) links)
            (error "TOC omits %s" (car entry))))))
    (dolist (a (dom-by-tag tree 'a))
      (let ((href (dom-attr a 'href)))
        (when (and href (string-prefix-p "#" href)
                   (not (gethash (url-unhex-string (substring href 1)) ids)))
          (error "Unresolved link %s" href))))
    ;; Check the actual outline, including group boundaries.  Keep the
    ;; back-end as the single source of the element list.
    (dolist (node (dom-by-tag (car (dom-by-tag tree 'main)) 'section))
      (let ((id (dom-attr node 'id)))
        (cond
         ((and groups (equal id (cdar groups)))
          (unless (eq (car expected) (caar groups))
            (error "Misplaced group %s before %s" id (car expected)))
          (pop groups))
         ((and expected (equal id (format "el-%s" (car expected))))
          (let ((title (car (dom-by-tag node 'h3)))
                (terms (mapcar #'dom-text (dom-by-tag node 'dt))))
            (unless (and title (member (symbol-name (car expected))
                                       (dom-children title)))
              (error "Incorrect heading for %s" id))
            (unless (and (member "Input" terms) (member "Output" terms))
              (error "Missing input or output contract for %s" id)))
          (pop expected))
         (t (error "Unexpected section %S, expected %s" id (car expected))))))
    (when (or expected groups)
      (error "Missing sections %S or groups %S" expected groups))))

(let* ((entries (org-export-backend-transcoders (org-export-get-backend 'w3ctr)))
       (html (w3spec--export entries))
       (out "scratch/_demos/element-spec.html")
       (coding-system-for-write 'utf-8-unix))
  (w3spec--check html entries)
  (make-directory (file-name-directory out) t)
  (with-temp-file out (insert html))
  (princ (format "ELEMENT-SPEC-OK %d transcoders, %s\n" (length entries) out)))

;;; check-element-spec.el ends here
