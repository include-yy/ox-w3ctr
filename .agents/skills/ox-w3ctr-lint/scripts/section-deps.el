;;; section-deps.el --- Check section dependencies -*- lexical-binding: t; -*-

;; Usage: emacs --batch -Q -l section-deps.el -- [ox-w3ctr.el]
;; Read source without loading it.  A node is a (part . section) pair,
;; including a nil section for definitions directly under a part.
;; A section may only depend on earlier sections.  Record a witness for
;; each edge.  Registration tables, Custom callbacks and Org's dynamic
;; dispatch are entry points.

(defun w3sec--collect (form section emit)
  "Pass definitions in FORM and their SECTION to EMIT."
  (pcase (car-safe form)
    ((or 'eval-and-compile 'eval-when-compile 'progn)
     (dolist (sub (cdr form)) (w3sec--collect sub section emit)))
    ((or 'defun 'defsubst 'define-inline 'defmacro 'defconst 'defcustom 'defvar)
     ;; A bare defvar declares a special variable.  Its value may be
     ;; defined in a different section.
     (when (cddr form)
       (funcall emit (bare-symbol (cadr form)) section form)))))

(defun w3sec--read (file emit)
  "Read FILE with symbol positions and pass each definition to EMIT."
  (with-temp-buffer
    (set-syntax-table emacs-lisp-mode-syntax-table)
    (insert-file-contents file)
    (goto-char (point-min))
    (let ((read-symbol-shorthands
           (when (re-search-forward "^;; read-symbol-shorthands:[ \t]*" nil t)
             (read (current-buffer))))
          (symbols-with-pos-enabled t)
          part section)
      (goto-char (point-min))
      (while (not (eobp))
        ;; Look for headings only between forms, never inside strings.
        (let ((start (point)))
          (forward-comment (point-max))
          (let ((end (point)))
            (goto-char start)
            (while (re-search-forward "^\\(;;;;?\\) \\(.+\\)$" end t)
              (if (= (length (match-string 1)) 3)
                  (setq part (match-string 2) section nil)
                (setq section (match-string 2))))
            (goto-char end)))
        (unless (eobp)
          (w3sec--collect (read-positioning-symbols (current-buffer))
                          (cons part section) emit))))))

(defun w3sec--walk (x emit)
  "Pass source references in expression X to EMIT.
Retain function values, including the tabulated list comparator in
a vector and the quoted TOC transcoder.  Ignore literal data and
condition names, which can share a name with a function."
  (cond
   ((symbol-with-pos-p x) (funcall emit x))
   ((vectorp x) (mapc (lambda (item) (w3sec--walk item emit)) x))
   ((consp x)
    (pcase (car x)
      ((or 'quote 'declare) nil)
      ('condition-case
       (w3sec--walk (nth 2 x) emit)
       (dolist (handler (cdddr x))
         (dolist (body (cdr handler)) (w3sec--walk body emit))))
      ('org-export-toc-entry-backend
       (dolist (arg (cdr x))
         (if (and (eq (car-safe arg) 'quote) (consp (cadr arg)))
             (w3sec--walk (cdr (cadr arg)) emit)
           (w3sec--walk arg emit))))
      (_ (while (consp x)
           (w3sec--walk (pop x) emit))
         (when x (w3sec--walk x emit)))))))

(defun w3sec--graph (file)
  "Return (GRAPH . ORDER) for FILE, with one witness per section edge.
ORDER lists sections in the order of their definitions in the source."
  (let ((owners (make-hash-table :test #'eq))
        (variables (make-hash-table :test #'eq))
        (graph (make-hash-table :test #'equal))
        (pairs (make-hash-table :test #'equal))
        definitions order)
    (w3sec--read
     file
     (lambda (name section form)
       (puthash name section owners)
       (when (memq (bare-symbol (car form)) '(defconst defvar defcustom))
         (puthash name t variables))
       (unless (equal section (car order))
         (when (member section order)
           (error "Repeated section in %s: %S" file section))
         (push section order)
         (puthash section nil graph))
       (push (cons name form) definitions)))
    (unless (> (hash-table-count graph) 1)
      (error "No section graph found in %s" file))
    (let ((symbols-with-pos-enabled t))
      (pcase-dolist (`(,name . ,form) (nreverse definitions))
        (let* ((from (gethash name owners))
               (custom (eq (car form) 'defcustom))
               (emit
                (lambda (ref)
                  (let* ((target (bare-symbol ref))
                         (to (gethash target owners)))
                    (when (and to (or (not custom) (gethash target variables)))
                      (puthash (cons name target) t pairs)
                      (unless (or (equal from to) (assoc to (gethash from graph)))
                        (push (list to name target (symbol-with-pos-pos ref))
                              (gethash from graph))))))))
          (dolist (x (if (memq (car form) '(defun defsubst define-inline defmacro))
                         (cdddr form)
                       (cddr form)))
            (w3sec--walk x emit)))))
    (princ (format "%d sections, %d cross-section edges, %d distinct symbol pairs\n"
                   (length order)
                   (apply #'+ (mapcar (lambda (s) (length (gethash s graph))) order))
                   (hash-table-count pairs)))
    (cons graph (nreverse order))))

(defun w3sec--out-of-order (graph order)
  "Return edges in GRAPH whose targets come later in ORDER."
  (let ((earlier (make-hash-table :test #'equal)) violations)
    (dolist (from order)
      (dolist (edge (gethash from graph))
        (unless (gethash (car edge) earlier)
          (push (cons from edge) violations)))
      (puthash from t earlier))
    (nreverse violations)))

(defun w3sec--visit (node graph visited path)
  "Visit NODE in GRAPH, tracking VISITED nodes and the current PATH.
Return a list of edges witnessing a cycle, or nil."
  (pcase (gethash node visited)
    ('done nil)
    ('active
     (let (cycle)
       (while (not (equal (caar path) node))
         (push (pop path) cycle))
       (cons (car path) cycle)))
    (_
     (puthash node 'active visited)
     (let ((edges (gethash node graph)) cycle)
       (while (and edges (not cycle))
         (let ((edge (pop edges)))
           (setq cycle (w3sec--visit (car edge) graph visited
                                     (cons (cons node edge) path)))))
       (puthash node 'done visited)
       cycle))))

(defun w3sec--label (section)
  "Format SECTION with its enclosing part."
  (string-join (delq nil (list (car section) (cdr section))) " / "))

(defun w3sec--report (label file edges)
  "Print LABEL and witnesses for EDGES in FILE in the current buffer."
  (princ (concat label "\n"))
  (pcase-dolist (`(,from ,to ,owner ,target ,pos) edges)
    (princ (format "%s:%d: %s -> %s (%s -> %s)\n"
                   file (line-number-at-pos pos)
                   (w3sec--label from) (w3sec--label to) owner target))))

(pcase-let* ((file (or (cadr (member "--" command-line-args-left)) "ox-w3ctr.el"))
             (`(,graph . ,order) (w3sec--graph file))
             (violations (w3sec--out-of-order graph order)))
  (if (null violations)
      (princ "SECTION-DEPS-OK\n")
    ;; A cycle must contain at least one edge to a later section.
    ;; Keep the complete cycle diagnostic for this special case.
    (with-temp-buffer
      (insert-file-contents file)
      (let ((visited (make-hash-table :test #'equal)) cycle)
        (dolist (node order)
          (unless cycle (setq cycle (w3sec--visit node graph visited nil))))
        (when cycle (w3sec--report "SECTION-CYCLE" file cycle)))
      (w3sec--report "SECTION-ORDER" file violations))
    (kill-emacs 1)))

;;; section-deps.el ends here
