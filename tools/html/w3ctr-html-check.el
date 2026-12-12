;;; w3ctr-html-check.el --- Inspect serialized W3CTR HTML -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with Emacs arguments
;;   --batch -Q -l tools/html/w3ctr-html-check.el -f w3ctr-html-check-batch FILE...
;; No Org, exporter functions, browser or external validator is needed.
;; Check W3CTR's explicit end tags and selected content models.  This is
;; not a general HTML conformance checker.  It never runs page scripts.

;;; Code:

(require 'dom)
(require 'seq)
(require 'url-util)

(defconst w3h--void
  '(area base br col embed hr img input link meta param source track wbr)
  "HTML void elements that need no end tag in the serialized document.")

(defconst w3h--tag
  (rx "<" (group (? "/")) (group alpha (* (any "a-zA-Z0-9_.:-")))
      (* (or (not (any "\"'<>")) (seq "\"" (* (not "\"")) "\"")
             (seq "'" (* (not "'")) "'")))
      ">")
  "Match a complete tag, including quoted attributes containing >.")

(defun w3h--outline (html)
  "Parse the explicit tag structure of HTML before HTML error recovery.
Project only tag names and source offsets into XML.  The HTML parser
handles the real attributes, text and character references."
  (declare (ftype (function (string) list)) (important-return-value t))
  (with-temp-buffer
    (insert "<document>")
    (let ((case-fold-search t) (pos 0))
      (while (string-match (rx "<" (group (or "!--" "![CDATA[" alpha
                                              (any "/!?")))) html pos)
        (let ((start (match-beginning 0)) (token (match-string 1 html)) end)
          (pcase token
            ((or "!--" "![CDATA[" "!" "?")
             (let ((stop (pcase token ("!--" "-->") ("![CDATA[" "]]>") (_ ">"))))
               (when-let* ((at (string-search stop html (match-end 0))))
                 (setq end (+ at (length stop))))))
            (_
             (unless (eq (string-match w3h--tag html start) start)
               (error "Malformed HTML tag at offset %d" start))
             (let* ((tag (downcase (match-string 2 html)))
                    (closing (equal (match-string 1 html) "/"))
                    (void (memq (intern-soft tag) w3h--void)))
               (setq end (match-end 0))
               (cond
                (closing (insert "</" tag ">"))
                (void (insert "<" tag " pos=\"" (number-to-string start) "\"/>"))
                ((eq (aref html (- end 2)) ?/)
                 (insert "<" tag " closed=\"yes\" pos=\"" (number-to-string start) "\"/>"))
                (t
                 (insert "<" tag " pos=\"" (number-to-string start) "\">")
                 (when (member tag '("script" "style" "title" "textarea"
                                     "iframe" "xmp" "noembed" "noframes"))
                   (setq end (string-match (concat "</" tag "[ \t\n\r\f]*>") html end))))))))
          (unless end (error "Unterminated HTML markup at offset %d" start))
          (setq pos end))))
    (insert "</document>")
    (or (libxml-parse-xml-region (point-min) (point-max))
        (error "Unbalanced HTML tags in the export"))))

(defconst w3h--phrasing-parents
  '(p span h1 h2 h3 h4 h5 h6 b strong i em code s u sub sup pre label
      small abbr cite mark time bdi bdo kbd samp var q)
  "Elements whose text must not contain block-level markup.")

(defconst w3h--blocks
  '( address article aside blockquote details dialog div dl dt dd fieldset
     figure figcaption footer form h1 h2 h3 h4 h5 h6 header hgroup hr li
     main menu nav ol p pre search section table tbody thead tfoot tr td th ul)
  "Block-level tags to detect in phrasing contexts.")

(defun w3h--nesting (node parents)
  "Return nesting violations in XML outline NODE under PARENTS.
PARENTS contains the closest tag first.  The current buffer holds
the original HTML for line numbers."
  (declare (ftype (function (list list) list)) (important-return-value t))
  (let* ((tag (dom-tag node))
         (parent (car parents))
         (conflict
          (cond
           ((and (memq tag '(a form)) (memq tag parents)) tag)
           ((and (memq tag w3h--blocks)
                 (not (and (memq tag '(div hr)) (memq 'select parents))))
            (seq-find (lambda (p) (memq p w3h--phrasing-parents)) parents))))
         (invalid
          (pcase tag
            ('li (not (memq parent '(ul ol menu))))
            ((or 'td 'th) (not (eq parent 'tr)))
            ('tr (not (memq parent '(table thead tbody tfoot))))
            ((or 'thead 'tbody 'tfoot 'caption 'colgroup) (not (eq parent 'table)))
            (_ (and (memq parent '(ol ul menu)) (not (memq tag '(script template)))))))
         issues)
    (when (or conflict invalid
              (and (dom-attr node 'closed) (not (memq tag '(math svg)))))
      (let ((line (line-number-at-pos (1+ (string-to-number (dom-attr node 'pos))))))
        (push (if (or conflict invalid)
                  (format "<%s> inside <%s> at HTML line %d" tag (or conflict parent) line)
                (format "Self-closing <%s> at HTML line %d" tag line))
              issues)))
    (unless (memq tag '(svg math))
      (let ((path (unless (eq tag 'template) (cons tag parents))))
        (dolist (child (dom-children node))
          (setq issues (nconc (w3h--nesting child path) issues)))))
    issues))

(defun w3h--interactive-p (node)
  "Return non-nil if NODE creates interactive content inside a link."
  (declare (ftype (function (list) t)) (important-return-value t))
  (or (dom-attr node 'tabindex)
      (pcase (dom-tag node)
        ((or 'a 'button 'details 'embed 'iframe 'label 'select 'textarea) t)
        ('input (not (equal (downcase (or (dom-attr node 'type) "")) "hidden")))
        ((or 'audio 'video) (dom-attr node 'controls))
        ('img (or (dom-attr node 'usemap) (dom-attr node 'controls)))
        ((or 'use 'link) nil)
        (_ (or (dom-attr node 'href) (dom-attr node 'xlink:href))))))

(defun w3h--fragment (value)
  "Decode percent escapes in fragment VALUE once, as UTF-8."
  (declare (ftype (function (string) string)) (important-return-value t))
  (decode-coding-string (url-unhex-string (encode-coding-string value 'utf-8))
                        'utf-8))

(defun w3ctr-html-check (html)
  "Inspect HTML independently of the exporter and return a result plist.
:tree is the HTML DOM, :ids maps each ID to its first element, and
:links counts nonempty same-document fragment references.  The lists
:duplicates, :unresolved and :nesting describe any violations.
Signal an error if either parser is unavailable or fails."
  (declare (ftype (function (string) list)) (important-return-value t))
  (unless (and (fboundp 'libxml-available-p) (libxml-available-p))
    (error "Emacs needs libxml support to check HTML"))
  (let* ((outline (w3h--outline html))
         nesting
         (tree (with-temp-buffer
                 (insert html)
                 (setq nesting (w3h--nesting outline nil))
                 (or (libxml-parse-html-region (point-min) (point-max))
                     (error "Cannot parse the exported HTML"))))
         (ids (make-hash-table :test #'equal))
         (pending (list (cons tree nil)))
         links duplicates unresolved)
    ;; Visit each element once.  Template contents belong to another tree.
    (while pending
      (pcase-let* ((`(,node . ,inside) (pop pending))
                   (tag (dom-tag node))
                   (id (dom-attr node 'id)))
        (when id
          (if (gethash id ids) (push id duplicates) (puthash id node ids)))
        (dolist (key '(href xlink:href))
          (let ((ref (dom-attr node key)))
            (when (and ref (string-prefix-p "#" ref) (> (length ref) 1))
              (push (substring ref 1) links))))
        (when (and inside (w3h--interactive-p node))
          (push (format "Interactive <%s> inside <a>" tag) nesting))
        (unless (memq tag '(template textarea title script style iframe xmp noembed noframes))
          (dolist (child (reverse (dom-children node)))
            (when (consp child)
              (push (cons child (or inside (eq tag 'a))) pending))))))
    (dolist (ref links)
      (unless (gethash ref ids)
        (let ((target (w3h--fragment ref)))
          (unless (gethash target ids) (push target unresolved)))))
    (list :tree tree :ids ids :links (length links)
          :duplicates (delete-dups duplicates)
          :unresolved (delete-dups unresolved)
          :nesting (nreverse nesting))))

(defun w3ctr-html-assert (html)
  "Return the checked DOM of HTML or signal an error on any violation."
  (declare (ftype (function (string) list)))
  (let ((result (w3ctr-html-check html)))
    (dolist (key '(:duplicates :unresolved :nesting))
      (when-let* ((issues (plist-get result key)))
        (error "HTML %s %S" key (seq-take issues 4))))
    (plist-get result :tree)))

(defun w3ctr-html-check-batch ()
  "Check the UTF-8 HTML files remaining on the command line."
  (declare (ftype (function () null)))
  (unless command-line-args-left (error "Supply at least one HTML file"))
  (while command-line-args-left
    (let ((file (pop command-line-args-left))
          (coding-system-for-read 'utf-8))
      (condition-case err
          (with-temp-buffer
            (insert-file-contents file)
            (w3ctr-html-assert (buffer-string))
            (princ (format "HTML-OK %s\n" file)))
        (error (error "%s: %s" file (error-message-string err)))))))

(provide 'w3ctr-html-check)
;;; w3ctr-html-check.el ends here
