;;; verify-metamorphic.el --- Compare repeated W3CTR exports -*- lexical-binding: t; -*-

;;; Commentary:

;; Run in a fresh batch Emacs with the repository and this directory
;; on the load path.  Set DOC for one file, DOC and OTHER_DOC for a
;; directed pair, or DRAFTS for a complete corpus.  See references/harness.md.
;; All exports run in one process.  Compare the UTF-8 bytes as emitted.

;;; Code:

(setq load-prefer-newer t)
(require 'ox-w3ctr)
(require 'env-md)

(defconst w3m--output-root
  (expand-file-name "../../../../scratch/build/metamorphic/"
                    (file-name-directory load-file-name))
  "Directory for pairs of differing exports.")

(defun w3m--file (name)
  "Return the absolute path of a readable regular file NAME."
  (declare (ftype (function (string) string)) (important-return-value t))
  (let ((file (expand-file-name name)))
    (unless (and (file-regular-p file) (file-readable-p file))
      (error "Unreadable Org document %s" file))
    file))

(defun w3m--pairs ()
  "Return (A . B) pairs for this invocation, with nil B for a single file."
  (declare (ftype (function () list)) (important-return-value t))
  (let ((doc (getenv "DOC"))
        (other (getenv "OTHER_DOC")))
    (cond
     (doc
      (let ((a (w3m--file doc))
            (b (and other (w3m--file other))))
        (when (and b (file-equal-p a b)) (error "DOC and OTHER_DOC must differ"))
        (list (cons a b))))
     (other (error "OTHER_DOC requires DOC"))
     (t
      (let ((root (or (getenv "DRAFTS") (env-md-value "Drafts")
                      (error "Set DOC or DRAFTS")))
            files)
        (dolist (dir (directory-files root t "^[^.]"))
          (when (and (not (string-equal-ignore-case
                           (file-name-nondirectory dir) "node_modules"))
                     (file-directory-p dir))
            (let ((file (expand-file-name "index.org" dir)))
              (when (file-exists-p file) (push (w3m--file file) files)))))
        (unless files (error "No index.org files in %s" root))
        (setq files (nreverse files))
        ;; Rotate the sorted list by one, without modifying its tail.
        (let ((next (and (cdr files) (append (cdr files) (list (car files))))))
          (mapcar (lambda (a)
                    (let ((b (pop next)))
                      (when (and b (file-equal-p a b))
                        (error "Same document in a pair: %s and %s" a b))
                      (cons a b)))
                  files)))))))

(defun w3m--render ()
  "Export the current buffer to UTF-8 bytes, suppressing only the time stamp."
  (declare (ftype (function () string)) (important-return-value t))
  ;; File-local OPTIONS can override the export plist.  Set the switch
  ;; after Org has merged them, before the header is constructed.
  (let ((options (list :filter-options
                       (list (lambda (info _backend)
                               (org-w3ctr--pput info :time-stamp-file nil)
                               info)))))
    (encode-coding-string (org-export-as 'w3ctr nil nil nil options) 'utf-8-unix)))

(defun w3m--export (file &optional fast)
  "Visit FILE normally, or read it without Org mode when FAST is non-nil.
Return the exported bytes.  Discard only buffers created here."
  (declare (ftype (function (string &optional boolean) string))
           (important-return-value t))
  (if fast
      (with-temp-buffer
        (insert-file-contents file)
        (let ((buffer-file-name file)
              (default-directory (file-name-directory file)))
          (w3m--render)))
    (when (find-buffer-visiting file) (error "Already visiting %s" file))
    (let ((buf (find-file-noselect file)))
      (unwind-protect
          (with-current-buffer buf
            (unless (derived-mode-p 'org-mode)
              (error "Expected Org mode for %s" file))
            (w3m--render))
        (kill-buffer buf)))))

(defun w3m--save (kind expected actual)
  "Save EXPECTED and ACTUAL bytes for comparison KIND in a fresh directory."
  (declare (ftype (function (string string string) string))
           (important-return-value t))
  (make-directory w3m--output-root t)
  (let ((dir (make-temp-file (expand-file-name (concat kind "-") w3m--output-root) t))
        (coding-system-for-write 'no-conversion))
    (write-region expected nil (expand-file-name "expected.html" dir) nil 'silent)
    (write-region actual nil (expand-file-name "actual.html" dir) nil 'silent)
    dir))

(defun w3m--compare (kind expected actual)
  "Compare EXPECTED and ACTUAL bytes for KIND and return t on equality."
  (declare (ftype (function (string string string) boolean))
           (important-return-value t))
  (if (equal expected actual) t
    (princ (format "MISMATCH %s byte=%d expected=%d actual=%d dir=%S\n"
                   kind (1- (abs (compare-strings expected nil nil actual nil nil)))
                   (length expected) (length actual)
                   (w3m--save kind expected actual)))
    nil))

(defun w3m--run ()
  "Run the selected comparisons, returning nil on any failure."
  (declare (ftype (function () boolean)) (important-return-value t))
  (let* ((enable-local-variables nil) (enable-local-eval nil)
         (org-inhibit-startup t) (org-export-use-babel nil)
         (org-w3ctr-allow-eval nil) (system-time-locale "C")
         (pairs (w3m--pairs)) (start (float-time))
         (aa 0) (aba 0) (fast 0) (diffs 0) (errors 0)
         (render (lambda (file stage)
                   (condition-case err
                       (w3m--export file (eq stage 'fast))
                     (error
                      (incf errors)
                      (princ (format "ERROR %s %s\n" stage (error-message-string err)))
                      nil)))))
    (pcase-dolist (`(,a . ,b) pairs)
      (princ (format "CASE A=%S B=%S\n" a b))
      (when-let* ((first (funcall render a 'baseline))
                  (second (funcall render a 'repeat)))
        (if (w3m--compare "repeat" first second) (incf aa) (incf diffs))
        (when b
          ;; Even a failed B can poison the next A.  Count the error and
          ;; still check recovery against the immediately preceding A.
          (funcall render b 'B)
          (when-let* ((after (funcall render a 'after-B)))
            (if (w3m--compare "after-B" second after) (incf aba) (incf diffs))))
        (when-let* ((raw (funcall render a 'fast)))
          (if (w3m--compare "fast" first raw) (incf fast) (incf diffs)))))
    (princ (format (concat "RESULT verify-metamorphic: docs=%d repeat=%d after-B=%d"
                           " fast=%d mismatches=%d errors=%d secs=%.3f\n")
                   (length pairs) aa aba fast diffs errors (- (float-time) start)))
    (zerop (+ diffs errors))))

(unless noninteractive (user-error "Run verify-metamorphic in batch mode"))
(unless (w3m--run) (kill-emacs 1))

;;; verify-metamorphic.el ends here
