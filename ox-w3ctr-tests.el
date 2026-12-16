;;; -*- lexical-binding:t; no-byte-compile:t; -*-

(require 'ert)
(require 'cl-lib)
(require 'dom)
(require 'xml)
(require 'ox-w3ctr)

;; Org's error messages quote with `...'; keep it as backticks so the
;; tests match whether they run under --batch or an interactive Emacs.
(setq text-quoting-style 'grave)

;;; Test helper functions
(defun $c (&rest args) "concat" (apply #'concat args))
(defun $s (a) "should" (should a))
(defun $n (a) "should-not" (should-not a))
(defun $q (a b) "should-eq" (should (eq a b)))
(defun $l (a b) "should-equal" (should (equal a b)))
(defun $nq (a b) "should-not-eq" (should-not (eq a b)))
(defun $nl (a b) "should-not-equal" (should-not (equal a b)))
(defmacro $e! (exp &optional type)
  "should-error, optionally checking error TYPE."
  (if type
      `(should-error ,exp :type ,type)
    `(should-error ,exp)))
(defmacro $e!l (exp val)
  "should-error-equal"
  `(should (equal (should-error ,exp) ,val)))
(defmacro $it (f &rest body)
  "Bind function to symbol `it'."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'it) ',f))
     ,@body))

(defvar t-test-values nil
  "A list to store return values during testing.")
(defun t-advice-return-value (result)
  "Advice function to save and return RESULT.
Pushes RESULT onto `org-w3ctr-test-values' and returns RESULT.
Text properties are stripped from string results."
  (prog1 result
    (push (if (not (stringp result)) result
            (substring-no-properties result))
          t-test-values)))
(defun t-check-element-values (fn pairs &optional body-only plist)
  "Check that FN returns the expected values when exporting.

FN is a function to advise.  PAIRS is a list of the form
((INPUT . EXPECTED) ...).  INPUT is a string of Org markup to be
exported.  EXPECTED is a list of expected return values from FN, in
reverse call order (`org-w3ctr-test-values' is push-accumulated).
BODY-ONLY and PLIST are optional arguments passed to
`org-export-string-as'.

Advice is installed on FN and removed in an `unwind-protect',
so a `signal' or `should-error' in any test case will not leak
the advice onto subsequent tests."
  (advice-add fn :filter-return #'t-advice-return-value)
  (unwind-protect
      (dolist (test pairs t)
        (let (t-test-values)
          (ignore (org-export-string-as
                   (car test) 'w3ctr body-only plist))
          (unless (equal t-test-values (cdr test))
            (ert-fail (list :input (car test)
                            :expected (cdr test)
                            :actual t-test-values)))))
    (advice-remove fn #'t-advice-return-value)))

(defun t-parse (type)
  "Return every element of TYPE in the current buffer."
  (org-element-map (org-element-parse-buffer) type #'identity))

(defun t-parse1 (type)
  "Return the first element of TYPE in the current buffer, or nil."
  (car (t-parse type)))

(defun t-get-parsed-elements (str type)
  "Parse STR as an Org buffer and return a list of elements of TYPE.

STR is a string containing Org content.  TYPE is an Org element type
symbol (for example `headline' or `paragraph')."
  (with-temp-buffer
    (save-excursion (insert str))
    (t-parse type)))

(defun t-get-element (str type)
  "Parse STR and return its first element of TYPE, or nil."
  (with-temp-buffer
    (save-excursion (insert str))
    (t-parse1 type)))

;;;; `org-w3ctr-check-element-values'

(ert-deftest t-check-element-values ()
  "Tests for `org-w3ctr-check-element-values'.
It catches FN's return values through the advice, compares them to
EXPECTED, signals `ert-test-failed' with the input/expected/actual on a
mismatch, and removes the advice in either case."
  (let ((in "#+begin_quote\n123\n#+end_quote")
        (out "<blockquote>\n<p>123</p>\n</blockquote>"))
    ;; A matching case passes and returns t.
    ($q (t-check-element-values #'t-quote-block (list (cons in (list out)))) t)
    ($n (advice-member-p #'t-advice-return-value 't-quote-block))
    ;; EXPECTED is in reverse call order: `org-w3ctr-test-values' is
    ;; push-accumulated, so two blocks come back as (SECOND FIRST).
    ($q (t-check-element-values
         #'t-quote-block
         (list (cons ($c "#+begin_quote\n1\n#+end_quote\n\n"
                         "#+begin_quote\n2\n#+end_quote")
                     (list "<blockquote>\n<p>2</p>\n</blockquote>"
                           "<blockquote>\n<p>1</p>\n</blockquote>"))))
        t)
    ($n (advice-member-p #'t-advice-return-value 't-quote-block))
    ;; A mismatch signals `ert-test-failed' with the diagnostic data.
    (let* ((err (should-error
                 (t-check-element-values #'t-quote-block
                                         (list (cons in (list "WRONG"))))))
           (data (cadr err)))
      ($q (car err) 'ert-test-failed)
      ($l (plist-get data :input) in)
      ($l (plist-get data :expected) '("WRONG"))
      ($l (plist-get data :actual) (list out)))
    ;; The advice must not leak after the failure either.
    ($n (advice-member-p #'t-advice-return-value 't-quote-block))))

;;; Fundamental utilities

(ert-deftest t-error ()
  "Tests for `org-w3ctr-error'."
  ($e!l (t-error "Hello world") '(org-w3ctr-error "Hello world"))
  ($e!l (t-error "Bad value: %s (%d)" "foo" 42)
        '(org-w3ctr-error "Bad value: foo (42)"))
  ($e!l (signal '(t-error 1)) '(t-error 1)))

;;; User Configuration Variables.

;;;; Item and Plain Lists

(ert-deftest t-checkbox-types ()
  "Tests for `org-w3ctr-checkbox-types'."
  ;; The registry has exactly the three documented types, each with
  ;; exactly the three states and non-empty string markup.
  ($l (mapcar #'car t-checkbox-types) '(unicode ascii html))
  (require 'cus-edit)
  (let ((widget (widget-convert (custom-variable-type 't-checkbox-type)))
        (safe-fn (get 't-checkbox-type 'safe-local-variable)))
    ($s (functionp safe-fn))
    ($n (funcall safe-fn 'bogus))
    (dolist (entry t-checkbox-types)
      ($s (widget-apply widget :match (car entry)))
      ($s (funcall safe-fn (car entry)))
      ($l (mapcar #'car (cdr entry)) '(on off trans))
      (dolist (state (cdr entry))
        ($s (stringp (cdr state)))
        ($s (> (length (cdr state)) 0))))))

;;;; Special Block

(ert-deftest t--custom-element-name-p ()
  "Tests for `org-w3ctr--custom-element-name-p'."
  (dolist (s '("my-card" "x-" "a-b-c" "a1-b.c_d"))
    ($q (t--custom-element-name-p s) t))
  (let ((case-fold-search t))
    (dolist (s '("card" "-card" "1-card" "My-card" "MY-CARD" "my card" ""
                 "a-b\n" "é-card"
                 "annotation-xml" "color-profile" "font-face"
                 "font-face-src" "font-face-uri" "font-face-format"
                 "font-face-name" "missing-glyph"))
      ($n (t--custom-element-name-p s)))))

(ert-deftest t-special-block-alist ()
  "Tests for `:html-special-block-alist'."
  (t-check-element-values
   #'t-special-block
   '(;; listed custom element: the element itself, no class added
     ("#+begin_my-card\nhello\n#+end_my-card"
      "<my-card>\n<p>hello</p>\n</my-card>")
     ("#+begin_my-card\n#+end_my-card" "<my-card></my-card>")
     ;; attributes as for other elements
     ("#+name: nm\n#+attr__: [x]\n#+begin_my-card\nhello\n#+end_my-card"
      "<my-card id=\"nm\" class=\"x\">\n<p>hello</p>\n</my-card>")
     ;; unlisted types are unaffected
     ("#+begin_foo-bar\nhello\n#+end_foo-bar"
      "<div class=\"foo-bar\">\n<p>hello</p>\n</div>"))
   nil (list :html-special-block-alist '(("my-card"))))
  ;; :handler: arbitrary name (no hyphen), receives attrs/contents/params/info.
  (let* ((seen nil)
         (handler (lambda (attrs contents params _info)
                    (setq seen (list attrs params))
                    (format "<details%s><summary>%s</summary>\n%s</details>"
                            attrs (or params "Spoiler") contents)))
         (alist `(("spoiler" :handler ,handler)
                  ("note" :handler ,(lambda (_a c _p _i)
                                      (concat "<aside>" c "</aside>"))))))
    ($s (string-search
         "<details id=\"sp\"><summary>Answer</summary>\n<p>hidden</p>\n</details>"
         (org-export-string-as
          "#+name: sp\n#+begin_spoiler Answer\nhidden\n#+end_spoiler"
          'w3ctr t (list :html-special-block-alist alist))))
    ($l seen '(" id=\"sp\"" "Answer"))
    ;; A handler may override a built-in block type.
    ($s (string-search
         "<aside><p>hi</p>\n</aside>"
         (org-export-string-as
          "#+begin_note\nhi\n#+end_note"
          'w3ctr t (list :html-special-block-alist alist)))))
  ;; The handler owns its HTML and receives the original parameters.
  (let ((opts (list :html-special-block-alist
                    (list (list "note" :handler
                                (lambda (_attrs _contents params _info)
                                  (concat "handler got " params)))))))
    ($s (string-search "handler got :self-link t"
                       (org-export-string-as "#+begin_note :self-link t\n#+end_note"
                                             'w3ctr t opts))))
  ;; The template precedes the link, and a transform replaces only the body.
  (let* ((opts (list :html-special-block-alist
                     (list (list "my-card" :template "<template></template>"
                                 :transform (lambda (&rest _) "body")))))
         (out (org-export-string-as
               "#+name: c\n#+begin_my-card :self-link t\n#+end_my-card"
               'w3ctr t opts)))
    ($s (string-search
         ($c "<my-card id=\"c\">\n<template></template>\n"
             "<a class=\"self-link\" href=\"#c\" aria-label=\"my-card block\"></a>\n"
             "body</my-card>") out)))
  ;; Plist :handler supports non-hyphenated names and on-demand <head> assets.
  (let* ((alist `(("callout"
                   :handler ,(lambda (attrs c params _i)
                               (format "<aside%s data-kind=\"%s\">%s</aside>"
                                       attrs (or params "info") c))
                   :css ("base.css" "callout.css")
                   :src "callout.js")))
         (out (org-export-string-as
               "#+begin_callout tip\nhi\n#+end_callout" 'w3ctr nil
               (list :html-special-block-alist alist))))
    ($s (< (string-search "href=\"base.css\"" out)
           (string-search "href=\"callout.css\"" out)
           (string-search "src=\"callout.js\"" out)
           (string-search "</head>" out)
           (string-search "<aside data-kind=\"tip\"><p>hi</p>\n</aside>" out))))
  ;; Handler returning non-string signals `org-w3ctr-error'.
  ($e!l (org-export-string-as
         "#+begin_spoiler\nx\n#+end_spoiler" 'w3ctr t
         (list :html-special-block-alist
               `(("spoiler" :handler ,(lambda (_a _c _p _i) 123)))))
        '(org-w3ctr-error
          "Special block handler for spoiler must return a string, got 123"))
  ;; a plist entry that is not a valid custom element name signals
  ($e!l (org-export-string-as
         "#+begin_card\nx\n#+end_card" 'w3ctr t
         (list :html-special-block-alist '(("card"))))
        '(org-w3ctr-error "Invalid custom element name: card"))
  ($e!l (org-export-string-as
         "#+begin_My-Card\nx\n#+end_My-Card" 'w3ctr t
         (list :html-special-block-alist '(("My-Card"))))
        '(org-w3ctr-error "Invalid custom element name: My-Card"))
  ;; Malformed registry entries signal during export (even when no
  ;; special block is used on a full export, via the <head> scan).
  ($e!l (org-export-string-as
         "#+begin_x-old\nhi\n#+end_x-old" 'w3ctr t
         '(:html-special-block-alist ("x-old")))
        '(org-w3ctr-error
          "Malformed special block registry entry: \"x-old\""))
  ($e!l (org-export-string-as "hello" 'w3ctr nil
                              '(:html-special-block-alist (42)))
        '(org-w3ctr-error "Malformed special block registry entry: 42")))

;;;; Fontify token IR

(ert-deftest t--fontify-plist-p ()
  "Tests for `org-w3ctr--fontify-plist-p'."
  ($q (t--fontify-plist-p nil) t)
  ($q (t--fontify-plist-p '(:a 1 :b nil)) t)
  ($q (t--fontify-plist-p '(:a 1) '(:a :b)) t)
  (dolist (bad '((:a) (:a 1 :b) (a 1) ("a" 1) (:a 1 :a 2) (:a . 1) x 1))
    ($n (t--fontify-plist-p bad)))
  ;; With KEYS, any other key is rejected.
  ($n (t--fontify-plist-p '(:a 1 :c 2) '(:a :b))))

(ert-deftest t-fontify-faces ()
  "Check both face tables when matching saved values and editing fields."
  (require 'cus-edit)
  (dolist (option '(t-fontify-faces t-fontify-extra-faces))
    (let* ((type (custom-variable-type option))
           (widget (widget-convert type))
           (value '((my-face . "k") (other-face . "k")))
           (case-fold-search t))
      ($s (widget-apply widget :match nil))
      ($s (widget-apply widget :match value))
      (dolist (bad '((nil . "k") (t . "k") (:face . "k") ("face" . "k")
                     (face . "") (face . "K") (face . "2a") (face . "a_b")
                     (face . "k\n") (face . k)))
        ($n (widget-apply widget :match (list bad))))
      (with-temp-buffer
        (let* ((root (widget-create type :value value))
               (rows (car (widget-get root :children)))
               (entry (cadr (widget-get rows :children)))
               (fields (widget-get entry :children))
               (face (car fields))
               (slug (cadr fields)))
          (widget-setup)
          ($n (widget-apply root :validate))
          ($l (widget-value root) value)
          (widget-value-set face :bad)
          ($q (widget-apply root :validate) face)
          (widget-value-set face 'future-mode-face)
          (widget-value-set slug "Bad")
          ($q (widget-apply root :validate) slug)
          (widget-value-set slug "k2-a")
          ($n (widget-apply root :validate))
          ($l (widget-value root) '((my-face . "k") (future-mode-face . "k2-a"))))))))

(ert-deftest t-fontify-lang-alist ()
  "Validate language names and properties without closing the key set."
  (require 'cus-edit)
  (let* ((type (custom-variable-type 't-fontify-lang-alist))
         (widget (widget-convert type)))
    (dolist (value '(nil (("c")) (("c" :font-lock nil :shiki nil))
                         (("c" :font-lock future-mode) ("c" :shiki "cpp"))
                         (("c" :my-engine (custom value)))))
      ($s (widget-apply widget :match value))
      (with-temp-buffer
        (let ((root (widget-create type :value value)))
          (widget-setup)
          ($n (widget-apply root :validate))
          ($l (widget-value root) value))))
    (dolist (bad '(("") (" \t") (c :font-lock c-mode) ("c" :shiki)
                   ("c" mode nil) ("c" :extra nil :extra t)
                   ("c" :font-lock "c-mode") ("c" :font-lock t) ("c" :font-lock :kw)
                   ("c" :shiki bash) ("c" :shiki "   ") ("c" . bad)))
      ($n (widget-apply widget :match (list bad))))))

(ert-deftest t-fontify-lang-alist-edit ()
  "Validate edited plist fields after their Lisp expressions parse."
  (require 'cus-edit)
  (with-temp-buffer
    (let* ((type (custom-variable-type 't-fontify-lang-alist))
           (root (widget-create type :value '(("json" :font-lock js-json-mode :shiki "json"))))
           (rows (car (widget-get root :children)))
           (fields (widget-get (car (widget-get rows :children)) :children))
           (lang (car fields))
           (props (cadr fields))
           (pairs (widget-get (car (widget-get props :children)) :children))
           (mode (cadr (widget-get (car pairs) :children)))
           (key (car (widget-get (cadr pairs) :children)))
           (name (cadr (widget-get (cadr pairs) :children))))
      (widget-setup)
      (widget-value-set lang "  ")
      ($q (widget-apply root :validate) lang)
      (widget-value-set lang "conf")
      (widget-apply mode :value-set "(")
      ($q (widget-apply root :validate) mode)
      (widget-value-set mode t)
      ($q (widget-apply root :validate) props)
      (widget-value-set mode 'future-mode)
      (widget-value-set name " ")
      ($q (widget-apply root :validate) props)
      (widget-value-set name "ini")
      (widget-value-set key :font-lock)
      ($q (widget-apply root :validate) props)
      (widget-value-set key :my-engine)
      ($n (widget-apply root :validate))
      ($l (widget-value root) '(("conf" :font-lock future-mode :my-engine "ini"))))))

;;;; Fontify stylesheet

(ert-deftest t-fontify-palette ()
  "Customize and CSS generation agree on the palette's structure."
  (require 'cus-edit)
  (let* ((type (custom-variable-type 't-fontify-palette))
         (widget (widget-convert type))
         (entry '("custom-1" :dark "#eeeeee" :style (italic bold) :light "#111111"))
         (case-fold-search t))
    (dolist (value (list (list entry) t-fontify-palette))
      ($s (widget-apply widget :match value))
      (with-temp-buffer
        (let ((root (widget-create type :value value)))
          (widget-setup)
          ($n (widget-apply root :validate))
          ($l (widget-value root) value))))
    (dolist (bad (list nil (list entry (copy-tree entry)) (cons entry 'tail)
                       '(("K" :light "#111111" :dark "#eeeeee"))
                       '(("k" :light "#111111"))
                       '(("k" :light "#111111" :dark "#EEEEEE"))
                       '(("k" :light "#111111" :dark "#eeeeee" :extra nil))
                       '(("k" :light "#111111" :dark "#eeeeee" :style (unknown)))
                       '(("k" :light "#111111" :dark "#eeeeee" :dark "#bbbbbb"))))
      ($n (widget-apply widget :match bad))
      ($e! (t--fontify-stylesheet bad) 'org-w3ctr-error))))

(ert-deftest t-fontify-palette-edit ()
  "Validate colour edits, duplicate slugs and removal of the last row."
  (require 'cus-edit)
  (with-temp-buffer
    (let* ((type (custom-variable-type 't-fontify-palette))
           (value '(("a" :light "#111111" :dark "#eeeeee")
                    ("b" :light "#333333" :dark "#bbbbbb")))
           (root (widget-create type :value value))
           (rows (car (widget-get root :children)))
           (fields (widget-get (cadr (widget-get rows :children)) :children))
           (slug (car fields))
           (props (cadr fields))
           (pairs (car (widget-get props :children)))
           (light (cadr (widget-get (car (widget-get pairs :children)) :children))))
      (widget-setup)
      (widget-value-set light "#AABBCC")
      ($q (widget-apply root :validate) props)
      (widget-value-set light "#aabbcc")
      (widget-value-set slug "Bad")
      ($q (widget-apply root :validate) slug)
      (widget-value-set slug "a")
      ($s (widget-apply root :validate))
      (widget-value-set slug "new")
      ($n (widget-apply root :validate))
      (dotimes (_ 2)
        (widget-apply rows :delete-at (car (widget-get rows :children))))
      ($n (widget-value root))
      ($s (widget-apply root :validate)))))

;;;; Fontify Shiki engine

(ert-deftest t-fontify-shiki-timeout ()
  "Customize and file-local settings accept nil or finite positive seconds."
  (require 'cus-edit)
  (let* ((type (custom-variable-type 't-fontify-shiki-timeout))
         (widget (widget-convert type))
         (safe (get 't-fontify-shiki-timeout 'safe-local-variable)))
    (dolist (value '(nil 0.5 10))
      ($s (widget-apply widget :match value))
      ($s (funcall safe value)))
    (dolist (value '(0 -1 "10" 1.0e+INF -1.0e+INF 0.0e+NaN))
      ($n (widget-apply widget :match value))
      ($n (funcall safe value)))
    (with-temp-buffer
      (let* ((root (widget-create type :value 10))
             (field (car (widget-get root :children))))
        (widget-setup)
        (widget-apply field :value-set "1.0e+INF")
        ($q (widget-apply root :validate) field)
        (widget-apply field :value-set "0.5")
        ($n (widget-apply root :validate))
        ($l (widget-value root) 0.5)))))

;;;; Fontify dispatcher

(ert-deftest t-fontify-method ()
  "Check engine names and order without requiring registration."
  (require 'cus-edit)
  (let* ((type (custom-variable-type 't-fontify-method))
         (widget (widget-convert type))
         (safe (get 't-fontify-method 'safe-local-variable)))
    (dolist (value '(nil plain my-engine (shiki my-engine plain) (plain font-lock)))
      ($s (widget-apply widget :match value))
      ($s (funcall safe value)))
    (dolist (bad '(t :x (:x) (font-lock nil) (t) (shiki . plain) "shiki" (42)
                     (plain plain) (my-engine shiki my-engine)))
      ($n (widget-apply widget :match bad))
      ($n (funcall safe bad)))
    (with-temp-buffer
      (let* ((root (widget-create type :value '(shiki font-lock)))
             (chain (car (widget-get root :children)))
             (second (cadr (widget-get chain :children))))
        (widget-setup)
        (widget-apply second :value-set "(")
        ($q (widget-apply root :validate) second)
        (widget-value-set second 'shiki)
        ($s (widget-apply root :validate))
        (widget-value-set second 'future-engine)
        ($n (widget-apply root :validate))
        ($l (widget-value root) '(shiki future-engine))))))

(ert-deftest t-fontify-engines ()
  "Validate engine properties and defer callback lookup until export."
  (require 'cus-edit)
  (let* ((type (custom-variable-type 't-fontify-engines))
         (widget (widget-convert type))
         (value '((future :fontify future-tokens :available future-ready :hint ""))))
    ($s (widget-apply widget :match value))
    ($s (widget-apply widget :match '((e :fontify (lambda (_c _l _i) nil)
                                         :available always :hint nil))))
    ;; Registration may precede loading the code that defines the callback.
    (let* ((name (make-symbol "future-tokens"))
           (entry (list 'future :fontify name :available 'always))
           (t-fontify-engines (list entry)))
      ($s (widget-apply widget :match t-fontify-engines))
      ($e! (t--fontify-engine 'future) 'org-w3ctr-error)
      (cl-letf (((symbol-function name) #'ignore))
        ($q (t--fontify-engine 'future) (cdr entry))))
    (dolist (name '(nil t :x "x" my-engine))
      (let ((entry (list name :available 'always :fontify 'ignore)))
        ($q (and (widget-apply widget :match (list entry)) t)
            (eq name 'my-engine))))
    (dolist (entry '((e) (e :fontify ignore) (e :available always)
                     (e :fontify nil :available always)
                     (e :fontify "ignore" :available always)
                     (e :fontify ignore :available t)
                     (e :fontify ignore :available :kw)
                     (e :fontify ignore :available always :hint 1)
                     (e :fontify ignore :available always :oops nil)
                     (e :fontify ignore :available always :fontify ignore)))
      ($n (widget-apply widget :match (list entry))))
    (with-temp-buffer
      (let* ((root (widget-create type :value value))
             (rows (car (widget-get root :children)))
             (fields (widget-get (car (widget-get rows :children)) :children))
             (props (cadr fields))
             (pairs (car (widget-get props :children)))
             (key (car (widget-get (car (widget-get pairs :children)) :children))))
        (widget-setup)
        ($n (widget-apply root :validate))
        ($l (widget-value root) value)
        (widget-value-set key :fontfy)
        ($q (widget-apply root :validate) props)
        (widget-value-set key :fontify)
        ($n (widget-apply root :validate))))))

;;;; Markup texts

(ert-deftest t-text-markup-alist ()
  "Offer each markup type once, with an optional pair of literal strings."
  (require 'cus-edit)
  (let* ((type (custom-variable-type 't-text-markup-alist))
         (widget (widget-convert type)))
    (dolist (value (list nil t-text-markup-alist '((bold . ("[" . "]")) (italic))))
      (with-temp-buffer
        (let ((root (widget-create type :value value)))
          (widget-setup)
          ($s (widget-apply widget :match value))
          ($n (widget-apply root :validate))
          ($l (widget-value root) value))))
    ($s (widget-apply widget :match '((verbatim) (bold))))
    (dolist (bad '(((blod)) ((bold) (bold . ("[" . "]")))
                   ((bold . "<b>%s</b>")) ((bold . ("[" "]")))))
      ($n (widget-apply widget :match bad)))))

;;;; Timestamp

(ert-deftest t-timezone-edit ()
  "Validate edits in both time zone fields while preserving their text."
  (require 'cus-edit)
  (dolist (option '(t-timezone t-export-timezone))
    (let* ((type (custom-variable-type option))
           (widget (widget-convert type))
           (safe (get option 'safe-local-variable)))
      ($q (and (widget-apply widget :match nil) t) (eq option 't-export-timezone))
      (with-temp-buffer
        (let* ((root (widget-create type :value "local"))
               (field (if (eq option 't-timezone) root
                        (car (widget-get root :children)))))
          (widget-setup)
          (dolist (bad '("UTC+20" "+1401" ""))
            ($n (widget-apply widget :match bad))
            ($n (funcall safe bad))
            (widget-value-set field bad)
            ($q (widget-apply root :validate) field))
          (dolist (good '("  utc+8 " "-0330" "local"))
            ($s (widget-apply widget :match good))
            ($s (funcall safe good))
            (widget-value-set field good)
            ($n (widget-apply root :validate))
            ($l (widget-value root) good)))))))

(ert-deftest t-timezone-custom-set ()
  "Custom `:set' for `org-w3ctr-timezone' and `org-w3ctr-export-timezone'."
  (let ((orig-tz (default-value 't-timezone))
        (orig-extz (default-value 't-export-timezone))
        (set-tz (get 't-timezone 'custom-set))
        (set-extz (get 't-export-timezone 'custom-set)))
    (unwind-protect
        (with-temp-buffer
          ;; Even with a buffer-local binding active, `:set' updates the
          ;; default value.
          (setq-local t-timezone "local" t-export-timezone nil)
          (funcall set-tz 't-timezone "UTC+8")
          ($l (default-value 't-timezone) "UTC+8")
          (funcall set-tz 't-timezone "  UTC+8  ")
          ($l (default-value 't-timezone) "  UTC+8  ")
          (funcall set-extz 't-export-timezone " -0500 ")
          ($l (default-value 't-export-timezone) " -0500 ")
          (funcall set-extz 't-export-timezone nil)
          ($n (default-value 't-export-timezone))
          (dolist (bad '(nil local 42 "WTF"))
            ($e! (funcall set-tz 't-timezone bad)))
          (dolist (bad '(local 42 "WTF"))
            ($e! (funcall set-extz 't-export-timezone bad))))
      (set-default 't-timezone orig-tz)
      (set-default 't-export-timezone orig-extz))))

;;;; Headline

(ert-deftest t--headline-container-tag-p ()
  "Tests for `org-w3ctr--headline-container-tag-p'."
  (require 'cus-edit)
  (let ((safe (get 't-container-element 'safe-local-variable))
        (widget (widget-convert (custom-variable-type 't-container-element))))
    ;; Nil requests the div fallback and is not itself a tag.
    ($n (t--headline-container-tag-p nil))
    ($s (funcall safe nil))
    ($s (widget-apply widget :match nil))
    (dolist (case-fold-search '(nil t))
      (dolist (tag '("section" "article" "aside" "nav" "div" "DIV" "Nav"
                     "blockquote" "figure" "fieldset" "search" "Figure"
                     "x-card" "a-b.c_d"))
        ($q (t--headline-container-tag-p tag) t)
        ($s (funcall safe tag))
        ($s (widget-apply widget :match tag)))
      (dolist (tag '("img" "BR" "main" "p" "span" "h3" "script" "table"
                     "header" "footer" "details" "dialog" "form" "Header"
                     "body" "html" "unknown" "font-face" "My-card" ""
                     " div" "1bad" div 42))
        ($n (t--headline-container-tag-p tag))
        ($n (funcall safe tag))
        ($n (widget-apply widget :match tag))))))

;;;; <meta>

(ert-deftest t--viewport-key ()
  "Tests for `org-w3ctr--viewport-key'."
  ($l (t--viewport-key 'width) "width")
  ($l (t--viewport-key " initial-scale ") "initial-scale")
  ($n (t--viewport-key nil))
  ($n (t--viewport-key :width))
  ($n (t--viewport-key t))
  ($n (t--viewport-key ""))
  ($n (t--viewport-key "  "))
  ($n (t--viewport-key "a,b"))
  ($n (t--viewport-key "a=b"))
  ($n (t--viewport-key "a b")))

(ert-deftest t-viewport ()
  "Customize accepts viewport entries in any order, including the old default."
  (require 'cus-edit)
  (let ((widget (widget-convert (custom-variable-type 't-viewport))))
    (dolist (value '(nil
                     ((width "device-width"))
                     ((initial-scale "1") (width "device-width"))
                     (("viewport-fit" "cover") (width nil))
                     ((width "device-width") (initial-scale "1")
                      (minimum-scale "") (maximum-scale "") (user-scalable ""))))
      (should (widget-apply widget :match value)))
    (dolist (bad `(((width)) ((width . "1")) ((nil "1"))
                   ((,(intern "") "1")) (("" "1")) (("   " "1"))
                   (("a,b" "1")) (("a=b" "1")) (("a b" "1"))
                   ((:width "1")) ((t "1"))
                   ((width "1" "2")) ((initial-scale 1))))
      (should-not (widget-apply widget :match bad)))))

(ert-deftest t-viewport-edit-key ()
  "Reject an invalid key edited in place and accept its correction."
  (require 'cus-edit)
  (pcase-dolist (`(,initial ,invalid ,fixed)
                 '((width (:width t nil) height)
                   ("width" ("" "  " "a b" "a,b" "a=b") " viewport-fit ")))
    (with-temp-buffer
      (let* ((type (custom-variable-type 't-viewport))
             (widget (widget-create type :value `((initial-scale "1") (,initial nil))))
             (entry (cadr (widget-get widget :children)))
             (choice (car (widget-get entry :children)))
             (field (car (widget-get choice :children))))
        (widget-setup)
        ($n (widget-apply widget :validate))
        (dolist (key invalid)
          (widget-value-set field key)
          (widget-setup)
          ($q (widget-apply widget :validate) field)
          ($s (string-search "viewport" (widget-get field :error))))
        (widget-value-set field fixed)
        (widget-setup)
        ($n (widget-apply widget :validate))
        ($l (widget-value widget) `((initial-scale "1") (,fixed nil)))))))

(ert-deftest t-meta-tags ()
  "Customize preserves nil entries in both generated and literal tag lists."
  (require 'cus-edit)
  (let ((type (custom-variable-type 't-meta-tags)))
    (dolist (value (list (t-meta-tags-default nil)
                         '(("name" "author" "Alice") nil ("name" "example" nil))))
      (with-temp-buffer
        (let ((widget (widget-create type :value value)))
          (widget-setup)
          (should (widget-apply widget :match value))
          (should-not (widget-apply widget :validate))
          ($l (widget-value widget) value))))
    (let ((widget (widget-convert type)))
      ($s (widget-apply widget :match '(("name" "example"))))
      ($s (widget-apply widget :match #'t-meta-tags-default))
      ($n (widget-apply widget :match '(("name" 42)))))))

;;;; Pre/Postamble

(ert-deftest t-creator-string ()
  "Allow nil for the default preamble's missing creator placeholder."
  (require 'cus-edit)
  (let ((widget (widget-convert (custom-variable-type 't-creator-string)))
        (t-creator-string nil))
    ($s (widget-apply widget :match nil))
    ($s (widget-apply widget :match "<i>Emacs</i>"))
    ($n (widget-apply widget :match 42))
    ($s (string-search "<dt>Creation Tools:</dt> <dd>[Not Specified]</dd>"
                       (org-export-string-as "#+OPTIONS: creator:t\nBody." 'w3ctr)))))

;;; Basic utilities

;;;; OINFO helpers

(defun t--oinfo-oget (prop)
  "Return the oclosure object for cached property PROP, or nil.
Return nil when PROP has no entry in `org-w3ctr--oinfo-cache-alist'."
  (when-let* ((f (alist-get prop t--oinfo-cache-alist)))
    (symbol-function f)))

(defun t-test-oinfo-oclosure (key)
  "Return the name of the test-only caching oclosure for property KEY.

It is deliberately distinct from `org-w3ctr--oinfo-oclosure', so that
the closures these tests install can never replace a real one."
  (intern ($c "org-w3ctr--oinfo-test" (symbol-name key))))

(defmacro t-test-oinfo-cache (keys &rest body)
  "Run BODY with a throwaway OINFO cache for the property keys KEYS.

Binds `org-w3ctr--oinfo-cache-props' and `org-w3ctr--oinfo-cache-alist'
to closures named by `org-w3ctr-test-oinfo-oclosure', and removes those
names again when BODY exits: `fset' is not undone by `dlet'.

Inside BODY, `eval' invokes the runtime definitions of
`org-w3ctr--pget'/`org-w3ctr--pput' (which consult the bound
`org-w3ctr--oinfo-cache-alist'); to exercise their `define-inline'
compiler-macro expansions under this throwaway cache, use `byte-compile'
or `macroexpand-all'."
  (declare (indent 1))
  `(dlet ((org-w3ctr--oinfo-cache-props ,keys)
          (org-w3ctr--oinfo-cache-alist nil))
     (let (names)
       (unwind-protect
           (progn
             (dolist (a org-w3ctr--oinfo-cache-props)
               (let ((name (t-test-oinfo-oclosure a)))
                 (fset name (org-w3ctr--make-cache-oclosure a))
                 (push (cons a name) org-w3ctr--oinfo-cache-alist)
                 (push name names)))
             ,@body)
         (dolist (name names)
           (when (fboundp name) (fmakunbound name)))))))

;; Directly under its subject.

(ert-deftest t-test-oinfo-cache-macro ()
  "Smoke test for the `org-w3ctr-test-oinfo-cache' test helper macro.
Verifies setup, body evaluation, cleanup, and restore of throwaway
closures, and that both the read and the write go through them."
  (skip-unless t--oinfo-cache-p)
  (let ((sym (t-test-oinfo-oclosure :test-x))
        (alist t--oinfo-cache-alist))
    ;; Before: the symbol must not be a function.
    ($n (fboundp sym))
    (t-test-oinfo-cache '(:test-x)
      ;; Inside: cache alist is populated and callable.
      ($l (mapcar #'car t--oinfo-cache-alist) '(:test-x))
      ($q (cdr (assq :test-x t--oinfo-cache-alist)) sym)
      ($s (fboundp sym))
      ($l (eval '(t--pget (list :test-x 42) :test-x)) 42)
      ($l (t--oinfo--cnt (symbol-function sym)) 1)
      ;; A write updates both the closure and the plist (write-through).
      (dlet ((info (list :test-x 1)))
        ($l (eval '(t--pput info :test-x 'NEW)) 'NEW)
        ($q (eval '(t--pget info :test-x)) 'NEW)
        ($q (plist-get info :test-x) 'NEW)
        ($q (t--oinfo--val (symbol-function sym)) 'NEW)))
    ;; After: the symbol is unbound and the real alist is restored.
    ($n (fboundp sym))
    ($q t--oinfo-cache-alist alist))
  ;; The `unwind-protect' cleanup also runs when BODY signals.
  (let ((sym (t-test-oinfo-oclosure :boom))
        (alist t--oinfo-cache-alist))
    ($e! (t-test-oinfo-cache '(:boom)
           ($s (fboundp sym))
           (error "boom")))
    ($n (fboundp sym))
    ($q t--oinfo-cache-alist alist)))

(ert-deftest t--make-cache-oclosure ()
  "Tests for `org-w3ctr--make-cache-oclosure'."
  (let ((info '(:a 1 :b 2 :c 3))
        (info2 '(:a 3 :b 2 :c 1))
        (info3 (list :x 99))
        (oa (t--make-cache-oclosure :a))
        (ob (t--make-cache-oclosure :b))
        (od (t--make-cache-oclosure :z)))
    ;; initial state
    ($l (t--oinfo--cnt oa) 0)
    ($n (t--oinfo--pid oa))
    ($n (t--oinfo--val oa))
    ;; first lookup: correct value, pid/val set, cnt=1
    ($l (funcall oa info) 1)
    ($q (t--oinfo--pid oa) info)
    ($l (t--oinfo--val oa) 1)
    ($l (t--oinfo--cnt oa) 1)
    ;; independent keys
    ($l (funcall ob info) 2)
    ($l (t--oinfo--cnt ob) 1)
    ;; cache hit: same plist, cnt increments
    ($l (funcall oa info) 1)
    ($l (t--oinfo--cnt oa) 2)
    ;; cache miss: different plist, value updates
    ($l (funcall oa info2) 3)
    ($q (t--oinfo--pid oa) info2)
    ($l (t--oinfo--val oa) 3)
    ;; key absent: val is nil, pid still set, cnt increments
    ($n (funcall od info3))
    ($q (t--oinfo--pid od) info3)
    ($n (t--oinfo--val od))
    ($l (t--oinfo--cnt od) 1)
    ;; same plist: a hit on the cached nil, not a re-read.  Mutating the
    ;; plist proves it -- a miss would return the new value.
    ($n (funcall od info3))
    ($l (t--oinfo--cnt od) 2)
    (plist-put info3 :z 'present)
    ($n (funcall od info3))
    ($l (t--oinfo--cnt od) 3)))

;;;; OINFO structural checks

(ert-deftest t--oinfo-switch-is-compile-time ()
  "Check the compiled read and write paths for every OINFO key."
  ;; `macroexpand-all' runs the compiler macros.  Neither switch should
  ;; reach the expanded call, even when the cache is disabled.
  (dolist (key t--oinfo-cache-props)
    (dolist (form `((t--pget info ,key)
                    (t--pput info ,key v)))
      (ert-info ((format "Expanding %S" form))
        (let ((symbols (flatten-tree (macroexpand-all form))))
          ($n (memq 'org-w3ctr-oinfo-enabled symbols))
          ($n (memq 'org-w3ctr--oinfo-cache-p symbols))
          ($l (and (memq (t--oinfo-oclosure key) symbols) t)
              t--oinfo-cache-p))))))

(ert-deftest t--oinfo-props-are-looked-up ()
  "Static check: every cached OINFO key is looked up via `org-w3ctr--pget'.
Every `org-w3ctr--oinfo-cache-props' key must appear as a literal
second argument to `org-w3ctr--pget' in the source file."
  (let* ((build (symbol-file 'org-w3ctr--pget 'defun))
         (source (and build ($c (file-name-sans-extension build) ".el"))))
    (skip-unless (and source (file-readable-p source)))
    (with-temp-buffer
      (insert-file-contents source)
      (dolist (key t--oinfo-cache-props)
        (goto-char (point-min))
        ($s (re-search-forward
             (format "[(]t--pget[ \t\n]+[^ \t\n()]+[ \t\n]+%s[ \t\n]*[)]"
                     (regexp-quote (symbol-name key)))
             nil t))))))

(ert-deftest t--oinfo-props-go-through-pget ()
  "Static check: no cached OINFO key bypasses `org-w3ctr--pget'/`org-w3ctr--pput'.
No `org-w3ctr--oinfo-cache-props' key may be read or written with a
literal `plist-get', `plist-put' or `setf (plist-get ...)' in the
source file.  Only literal keys are checked: a computed key cannot be
seen here."
  (let* ((build (symbol-file 'org-w3ctr--pget 'defun))
         (source (and build ($c (file-name-sans-extension build) ".el"))))
    (skip-unless (and source (file-readable-p source)))
    (with-temp-buffer
      (insert-file-contents source)
      ;; Parse comments and strings with the Lisp syntax table.
      (emacs-lisp-mode)
      (let ((offenders nil)
            (patterns
             '("[(]plist-get[ \t\n]+[^ \t\n()]+[ \t\n]+%s[ \t\n]*[)]"
               "[(]plist-put[ \t\n]+[^ \t\n()]+[ \t\n]+%s\\_>"
               "[(]setf[ \t\n]+[(]plist-get[ \t\n]+[^ \t\n()]+[ \t\n]+%s[ \t\n]*[)]"))
            (samples '("(plist-get my-info :k)"
                       "(plist-put my-info :k v)"
                       "(setf (plist-get my-info :k) v)")))
        ;; Self-check: a pattern that misses its own sample is dead.
        (dolist (pair (cl-mapcar #'cons patterns samples))
          ($s (string-match-p (format (car pair) ":k") (cdr pair))))
        ;; Legitimate reads of a non-INFO plist (ext-plist).
        (let ((allowed '(("t--file-extension" . :html-extension))))
          (dolist (key t--oinfo-cache-props)
            (dolist (pat patterns)
              (goto-char (point-min))
              (while (re-search-forward
                      (format pat (regexp-quote (symbol-name key))) nil t)
                (let ((fn (save-excursion
                            (beginning-of-defun)
                            (when (looking-at "([a-z-]+ \\([^ \t\n()]+\\)")
                              (match-string 1)))))
                  (unless (member (cons fn key) allowed)
                    (push (format "%s in %s at line %d"
                                  key fn (line-number-at-pos))
                          offenders)))))))
        ($n offenders)))))

(ert-deftest t--oinfo-test-namespace ()
  "The names the tests generate can never replace a production closure."
  (dolist (key t--oinfo-cache-props)
    ($nq (t-test-oinfo-oclosure key) (t--oinfo-oclosure key))))

(ert-deftest t-test-oinfo-cache-guarded ()
  "Static check: every throwaway-cache test is guarded by `skip-unless'.
`org-w3ctr-test-oinfo-cache' only makes sense when the cache is on, so
a test that uses it must also `skip-unless' `org-w3ctr--oinfo-cache-p';
otherwise its cached assertions fail in the nil build."
  (let* ((build (symbol-file 'org-w3ctr-test-oinfo-cache 'defun))
         (source (and build ($c (file-name-sans-extension build) ".el")))
         ;; Built so this file does not itself match the pattern below.
         (use ($c "(t-test-oinfo" "-cache\\_>"))
         (guard "skip-unless t--oinfo-cache-p"))
    (skip-unless (and source (file-readable-p source)))
    (with-temp-buffer
      (insert-file-contents source)
      (let (starts)
        (goto-char (point-min))
        (while (re-search-forward
                "^[ \t]*(ert-deftest[ \t]+\\([^ \t\n()]+\\)" nil t)
          (push (cons (match-string 1) (match-beginning 0)) starts))
        (let ((offenders nil)
              (last (point-max)))
          ;; `starts' is collected back-to-front, so walking it as is
          ;; goes from the end of the file: each test's body then spans
          ;; its start to the next test's start, and the last test's
          ;; body extends to the end of the file.
          (dolist (cell starts)
            (let ((name (car cell))
                  (beg (cdr cell)))
              (let ((body (buffer-substring-no-properties beg last)))
                (when (and (string-match-p use body)
                           (not (string-match-p guard body)))
                  (push name offenders)))
              (setq last beg)))
          ($n (nreverse offenders)))))))

(ert-deftest t--oinfo-oclosure-names ()
  "The closure symbol is the struct name followed by the keyword."
  ($q (t--oinfo-oclosure :title) 'org-w3ctr--oinfo:title)
  (let ((syms (mapcar #'t--oinfo-oclosure t--oinfo-cache-props)))
    (dolist (sym syms)
      ($s (symbolp sym))
      ($s (string-prefix-p "org-w3ctr--oinfo:" (symbol-name sym))))
    ($l (length (cl-remove-duplicates syms :test #'eq))
        (length t--oinfo-cache-props))))

(ert-deftest t--oinfo-cache-alist-matches-props ()
  "Structural check: OINFO cache alist matches cached property keys.
`org-w3ctr--oinfo-cache-alist' keys match `org-w3ctr--oinfo-cache-props',
and each entry points to a live oclosure with the correct key."
  (if (not t--oinfo-cache-p)
      ($n t--oinfo-cache-alist)
    (let ((keys (mapcar #'car t--oinfo-cache-alist)))
      ($n (cl-set-difference keys t--oinfo-cache-props))
      ($n (cl-set-difference t--oinfo-cache-props keys)))
    (pcase-dolist (`(,key . ,name) t--oinfo-cache-alist)
      ($l name (t--oinfo-oclosure key))
      ($s (functionp (symbol-function name)))
      ($l (t--oinfo--key (symbol-function name)) key))))

(ert-deftest t--oinfo-cache-props-invariants ()
  "Every cached property is a keyword, with no duplicates.
A non-keyword or a duplicate would break the naming in
`org-w3ctr--oinfo-oclosure' and the alist built from it."
  ($s (cl-every #'keywordp t--oinfo-cache-props))
  ($l (length t--oinfo-cache-props)
      (length (delete-dups (copy-sequence t--oinfo-cache-props)))))

;;;; OINFO reading and writing

(ert-deftest t--oinfo-pget ()
  "Tests for `org-w3ctr--pget'."
  (skip-unless t--oinfo-cache-p)
  (t-test-oinfo-cache '(:a :b)
    (dlet ((info '(:a 1 :b 2 :c 3)))
      ($l (eval '(t--pget info :a)) 1)
      ($l (t--oinfo--cnt (t--oinfo-oget :a)) 1)
      ($l (eval '(t--pget info :b)) 2)
      ($l (t--oinfo--cnt (t--oinfo-oget :b)) 1)
      ($l (eval '(t--pget info :c)) 3)
      ($n (alist-get :c t--oinfo-cache-alist))
      ;; cached key absent from plist: nil, cnt increments
      ($n (eval '(t--pget (list :x 1) :a)))
      ($l (t--oinfo--cnt (t--oinfo-oget :a)) 2)
      ;; non-cached key absent from plist: nil
      ($n (eval '(t--pget (list :x 1) :d))))))

(ert-deftest t--oinfo-pget-nil-info ()
  "`org-w3ctr--pget'/`org-w3ctr--pput' tolerate a nil INFO plist.
A cached key written for nil INFO is read back from the cache, since
nil is `eq' to itself, so the write is invisible to `plist-get'."
  (skip-unless t--oinfo-cache-p)
  (t-test-oinfo-cache '(:a)
    ;; a non-cached key behaves like `plist-get' on nil, and is not cached
    ($n (eval '(t--pget nil :none)))
    ($n (alist-get :none t--oinfo-cache-alist))
    ;; a cached key is held by the oclosure, not the plist
    ($l (eval '(t--pput nil :a 5)) 5)
    ($l (eval '(t--pget nil :a)) 5)
    (t--oinfo-cleanup)
    ($n (eval '(t--pget nil :a)))))

(ert-deftest t--oinfo-pput ()
  "Tests for `org-w3ctr--pput'."
  (skip-unless t--oinfo-cache-p)
  (t-test-oinfo-cache '(:a)
    (dlet ((info (list :a 1 :c 3)))
      ;; cached key: write-through to both oclosure and plist
      ($l (eval '(t--pput info :a 2)) 2)
      ($l (eval '(t--pget info :a)) 2)
      ($l (t--oinfo--val (t--oinfo-oget :a)) 2)
      ($l (plist-get info :a) 2)
      ;; non-cached key: plist-put, returns VALUE
      ($l (eval '(t--pput info :c 4)) 4)
      ($l (eval '(t--pget info :c)) 4)
      ($l (plist-get info :c) 4))
    ;; single evaluation of VALUE when inlined (cached and non-cached)
    (let ((put-a (byte-compile '(lambda (info f) (t--pput info :a (funcall f)))))
          (put-c (byte-compile '(lambda (info f) (t--pput info :c (funcall f)))))
          (info (list :a 1 :c 3))
          (val 1))
      ($l (funcall put-a info (lambda () (cl-incf val))) 2)
      ($l val 2)
      ($l (t--oinfo--val (t--oinfo-oget :a)) 2)
      ($l (plist-get info :a) 2)
      ($l (funcall put-c info (lambda () (cl-incf val))) 3)
      ($l val 3)
      ($l (plist-get info :c) 3))
    ;; hygiene: caller variables named `o' must not be captured when inlined
    (let ((set-v (byte-compile '(lambda (info o) (t--pput info :a o))))
          (set-i (byte-compile '(lambda (o v) (t--pput o :a v))))
          (p (list :a 0)))
      ($l (funcall set-v p 'val-o) 'val-o)
      ($l (t--oinfo--val (t--oinfo-oget :a)) 'val-o)
      ($l (funcall set-i p 'val-i) 'val-i)
      ($q (t--oinfo--pid (t--oinfo-oget :a)) p)
      ($l (t--oinfo--val (t--oinfo-oget :a)) 'val-i))))

(ert-deftest t--oinfo-pput-value-evaluation-order ()
  "`org-w3ctr--pput' evaluates VALUE before updating the oclosure.
VALUE can safely read from INFO (including the same PROP) without
seeing a stale cached value, and a signal during VALUE evaluation
leaves the cache unchanged."
  (skip-unless t--oinfo-cache-p)
  (t-test-oinfo-cache '(:a)
    (let ((get-a (byte-compile '(lambda (info) (t--pget info :a))))
          (put-read (byte-compile
                     '(lambda (info)
                        (t--pput info :a
                                 (format "seen=%s" (t--pget info :a))))))
          (put-err (byte-compile
                    '(lambda (info) (t--pput info :a (error "boom")))))
          (info-a (list :a "A"))
          (info-b (list :a "B")))
      ;; Prime the cache with info-a.
      ($l (funcall get-a info-a) "A")
      ;; VALUE reads the same key of a different INFO.
      ($l (funcall put-read info-b) "seen=B")
      ($l (funcall get-a info-b) "seen=B")
      ;; Cleanup before the error test.
      (t--oinfo-cleanup)
      ($l (funcall get-a info-a) "A")
      ;; VALUE signals: the cache must not be half-updated.
      ($e! (funcall put-err info-b) 'error)
      ;; The oclosure should still hold info-a, unchanged: the signal
      ;; fires during VALUE evaluation, before the pid slot is written.
      ($q (t--oinfo--pid (t--oinfo-oget :a)) info-a)
      ;; Reading info-b must return its written value "seen=B", not a stale "A".
      ($l (funcall get-a info-b) "seen=B"))))

(ert-deftest t--oinfo-non-inlined-call ()
  "A variable KEY falls back to the non-inlined cache lookup.
`org-w3ctr--pget'/`org-w3ctr--pput' cannot inline a non-literal key, so
they run their function definitions and look KEY up in
`org-w3ctr--oinfo-cache-alist' at run time, updating both the oclosure
and the plist."
  (skip-unless t--oinfo-cache-p)
  (unwind-protect
      (let* ((key (car t--oinfo-cache-props))
             (info (list key 1))
             (o (t--oinfo-oget key))
             (get-fn (byte-compile '(lambda (i k) (t--pget i k))))
             (put-fn (byte-compile '(lambda (i k v) (t--pput i k v)))))
        ;; a cached read matches `plist-get' before any write
        ($l (t--pget info key) (plist-get info key))
        ;; a cached write updates both the oclosure and the plist
        (t--pput info key 'NEW)
        ($q (t--pget info key) 'NEW)
        ($q (t--oinfo--val o) 'NEW)
        ($q (plist-get info key) 'NEW)
        ;; a non-cached key goes through the plist
        (t--pput info :plain 2)
        ($l (t--pget info :plain) 2)
        ($l (plist-get info :plain) 2)
        ;; byte-compiled variable key also falls back to runtime lookup
        ($q (funcall get-fn info key) 'NEW)
        ($q (funcall put-fn info key 'COMPILED) 'COMPILED)
        ($q (funcall get-fn info key) 'COMPILED)
        ($q (t--oinfo--val o) 'COMPILED)
        ($q (plist-get info key) 'COMPILED))
    ;; do not leave the real oclosure holding this test's plist
    (t--oinfo-cleanup)))

(ert-deftest t--oinfo-cache-is-per-plist ()
  "A copy of the plist is a cache miss: oclosures compare with `eq'.
`plist-get' works on any plist with matching keys, but the cache
uses object identity, so an equal but distinct plist is a miss."
  (skip-unless t--oinfo-cache-p)
  (t-test-oinfo-cache '(:a)
    (dlet ((info (list :a 1))
           (twin nil))
      ($l (eval '(t--pget info :a)) 1)
      (setq twin (copy-sequence info))
      ($nq twin info)
      ($l twin info)
      ($l (eval '(t--pget twin :a)) 1)
      ($q (t--oinfo--pid (t--oinfo-oget :a)) twin))))

(ert-deftest t--oinfo-mutation-is-invisible ()
  "Changing the plist object in place does not reach the cache."
  (skip-unless t--oinfo-cache-p)
  (t-test-oinfo-cache '(:a)
    (dlet ((info (list :a 1)))
      ($l (eval '(t--pget info :a)) 1)
      (plist-put info :a 99)
      ($l (plist-get info :a) 99)
      ($l (eval '(t--pget info :a)) 1))))

(ert-deftest t--oinfo-pput-survives-eviction ()
  "A written value survives eviction by another plist or cleanup.
`org-w3ctr--pput' writes through to INFO, so reading a different plist
or running `org-w3ctr--oinfo-cleanup' evicts the cache slot without
losing the outer export's written value."
  (skip-unless t--oinfo-cache-p)
  (t-test-oinfo-cache '(:a)
    (dlet ((info (list :a 1))
           (twin nil))
      (setq twin (copy-sequence info))
      ($l (eval '(t--pput info :a 2)) 2)
      ($l (eval '(t--pget info :a)) 2)
      ($l (eval '(t--pget twin :a)) 1)
      ($q (t--oinfo--pid (t--oinfo-oget :a)) twin)
      ($l (eval '(t--pget info :a)) 2)
      (t--oinfo-cleanup)
      ($l (eval '(t--pget info :a)) 2))))

(ert-deftest t--oinfo-plain-flavor ()
  "Tests for `org-w3ctr--pget'/`org-w3ctr--pput' with the cache off."
  (skip-when t--oinfo-cache-p)
  (let ((get-fn (byte-compile '(lambda (info) (t--pget info :title))))
        (put-fn (byte-compile '(lambda (info v) (t--pput info :title v))))
        (info (list :title 1)))
    ($l (funcall get-fn info) 1)
    ($l (funcall put-fn info 2) 2)
    ($l (plist-get info :title) 2)
    ($l (funcall get-fn info) 2)))

;;;; OINFO cleanup and statistics

(ert-deftest t--oinfo-cleanup ()
  "Tests for `org-w3ctr--oinfo-cleanup'."
  (skip-unless t--oinfo-cache-p)
  (t-test-oinfo-cache '(:a :b)
    (dlet ((info '(:a 1 :b 2)))
      ($l (eval '(t--pget info :a)) 1)
      ($l (eval '(t--pget info :b)) 2)
      ($q (t--oinfo--pid (t--oinfo-oget :a)) info)
      ($q (t--oinfo--pid (t--oinfo-oget :b)) info)
      ($l (t--oinfo--val (t--oinfo-oget :a)) 1)
      ($l (t--oinfo--val (t--oinfo-oget :b)) 2)
      ($l (t--oinfo--cnt (t--oinfo-oget :a)) 1)
      ($l (t--oinfo--cnt (t--oinfo-oget :b)) 1)
      (t--oinfo-cleanup)
      ($n (t--oinfo--pid (t--oinfo-oget :a)))
      ($n (t--oinfo--pid (t--oinfo-oget :b)))
      ($n (t--oinfo--val (t--oinfo-oget :a)))
      ($n (t--oinfo--val (t--oinfo-oget :b)))
      ($l (t--oinfo--cnt (t--oinfo-oget :a)) 1)
      ($l (t--oinfo--cnt (t--oinfo-oget :b)) 1))))

(ert-deftest t-oinfo-cleanup-before-export ()
  "Tests for `org-w3ctr-oinfo-cleanup-before-export'."
  (skip-unless t--oinfo-cache-p)
  (t-test-oinfo-cache '(:a)
    (dlet ((info (list :a 1)))
      ($l (eval '(t--pget info :a)) 1)
      ($q (t--oinfo--pid (t--oinfo-oget :a)) info)
      ;; Hook functions get arbitrary arguments; all are ignored, and
      ;; nothing is returned.
      ($n (t-oinfo-cleanup-before-export 'w3ctr 'extra))
      ($n (t--oinfo--pid (t--oinfo-oget :a)))
      ($n (t--oinfo--val (t--oinfo-oget :a))))))

(defun t-test-row-count ()
  "Return the lookup count shown on the current statistics row."
  (get-text-property 0 'count (aref (tabulated-list-get-entry) 1)))

(ert-deftest t-collect-oinfo-statistics ()
  "Tests for `org-w3ctr-collect-oinfo-statistics'."
  (skip-unless t--oinfo-cache-p)
  (unwind-protect
      (save-window-excursion
        (t-test-oinfo-cache '(:a :b)
          (dlet ((info '(:a 1 :b 2)))
            ;; Give :a the higher count so descending sort must reorder it
            ;; ahead of :b (`push' puts :b before :a in the raw alist).
            ($l (eval '(t--pget info :a)) 1)
            ($l (eval '(t--pget info :a)) 1)
            ($l (eval '(t--pget info :b)) 2)
            (t-collect-oinfo-statistics)
            (with-current-buffer "*ox-w3ctr-oinfo*"
              ;; Check that buffer uses tabulated-list-mode
              ($l major-mode 'tabulated-list-mode)
              ($s (functionp tabulated-list-entries))
              ;; Check rendered rows: sorted by count descending.
              (goto-char (point-min))
              ($l (tabulated-list-get-id) :a)
              ($l (aref (tabulated-list-get-entry) 0) ":a")
              ($l (t-test-row-count)
                  2)
              (forward-line 1)
              ($l (tabulated-list-get-id) :b)
              ($l (aref (tabulated-list-get-entry) 0) ":b")
              ($l (t-test-row-count)
                  1)
              (forward-line 1)
              ($s (eobp))))))
    (when (get-buffer "*ox-w3ctr-oinfo*")
      (kill-buffer "*ox-w3ctr-oinfo*"))))

(ert-deftest t-collect-oinfo-statistics-revert ()
  "Tests for refreshing the buffer of `org-w3ctr-collect-oinfo-statistics'."
  ;; `tabulated-list-entries' is a 0-arg function so `revert-buffer'
  ;; rebuilds the listing from live counters rather than keeping stale rows.
  (skip-unless t--oinfo-cache-p)
  (unwind-protect
      (save-window-excursion
        (t-test-oinfo-cache '(:a :b)
          (dlet ((info '(:a 1 :b 2)))
            ($l (eval '(t--pget info :a)) 1)
            (t-collect-oinfo-statistics)
            ;; more traffic after the listing was built: :b overtakes :a
            ($l (eval '(t--pget info :b)) 2)
            ($l (eval '(t--pget info :b)) 2)
            ($l (eval '(t--pget info :b)) 2)
            (with-current-buffer "*ox-w3ctr-oinfo*"
              (revert-buffer)
              ;; the rendered rows reflect fresh counts: :b (3) ahead of :a (1)
              (goto-char (point-min))
              ($l (tabulated-list-get-id) :b)
              ($l (string-trim (aref (tabulated-list-get-entry) 1)) "3")
              ($l (t-test-row-count)
                  3)
              (forward-line 1)
              ($l (tabulated-list-get-id) :a)
              ($l (t-test-row-count)
                  1)))))
    (when (get-buffer "*ox-w3ctr-oinfo*")
      (kill-buffer "*ox-w3ctr-oinfo*"))))

(ert-deftest t--oinfo-compare-count ()
  "Tests for `org-w3ctr--oinfo-compare-count'."
  (let ((entry (lambda (n)
                 (list n (vector (format "%d" n)
                                 (propertize (format "%d" n) 'count n))))))
    ($s (t--oinfo-compare-count (funcall entry 1) (funcall entry 2)))
    ($n (t--oinfo-compare-count (funcall entry 2) (funcall entry 1)))
    ($n (t--oinfo-compare-count (funcall entry 2) (funcall entry 2)))
    ;; numeric order, not lexicographic ("2" vs "10")
    ($s (t--oinfo-compare-count (funcall entry 2) (funcall entry 10)))
    ($n (t--oinfo-compare-count (funcall entry 10) (funcall entry 2)))))

(ert-deftest t-clear-oinfo-statistics ()
  "Tests for `org-w3ctr-clear-oinfo-statistics'."
  (skip-unless t--oinfo-cache-p)
  (t-test-oinfo-cache '(:a :b)
    (dlet ((info '(:a 1 :b 2)))
      ($l (eval '(t--pget info :a)) 1)
      ($l (eval '(t--pget info :a)) 1)
      ($l (eval '(t--pget info :b)) 2)
      ($l (t--oinfo--cnt (t--oinfo-oget :a)) 2)
      (t-clear-oinfo-statistics)
      ($l (t--oinfo--cnt (t--oinfo-oget :a)) 0)
      ($l (t--oinfo--cnt (t--oinfo-oget :b)) 0)
      ($n (t--oinfo--pid (t--oinfo-oget :a)))
      ($n (t--oinfo--val (t--oinfo-oget :a)))
      ($l (eval '(t--pget info :a)) 1)
      ($l (t--oinfo--cnt (t--oinfo-oget :a)) 1))))

;;;; String helpers

(ert-deftest t--nw-p ()
  "Tests for `org-w3ctr--nw-p'."
  ($l (t--nw-p "123") "123")
  ($l (t--nw-p " 1") " 1")
  ($l (t--nw-p "\t\r\n2") "\t\r\n2")
  ($n (t--nw-p ""))
  ($n (t--nw-p "\t\s\r\n"))
  ($n (t--nw-p nil))
  ($n (t--nw-p 0))
  ;; \f and NBSP are content, not whitespace
  ($l (t--nw-p "\f") "\f")
  ($l (t--nw-p "\u00a0") "\u00a0"))

(ert-deftest t--2str ()
  "Tests for `org-w3ctr--2str'."
  ($n (t--2str nil))
  ($l (t--2str 1) "1")
  ($l (t--2str 114.514) "114.514")
  ($l (t--2str ?a) "97")
  ($l (t--2str 'hello) "hello")
  ($l (t--2str :foo) ":foo")
  ($l (t--2str 'has\ space) "has space")
  ($l (t--2str 'has\#) "has#")
  ($l (t--2str "string") "string")
  ($l (t--2str "") "")
  ($l (t--2str t) "t")
  ($n (t--2str '(a b)))
  ($n (t--2str [1])))

(ert-deftest t--2str-float-output-format ()
  "Keep float precision independent of compile-time and run-time settings."
  (dolist (fmt '(nil "%.2f"))
    (let* ((float-output-format fmt)
           (convert (byte-compile
                     '(lambda (x) (list (t--2str 0.12345) (t--2str x))))))
      (dolist (float-output-format '(nil "%.2f"))
        ($l (funcall convert 0.12345) '("0.12345" "0.12345")))))
  (let ((float-output-format "%.2f"))
    ($s (string-search "data-ratio=\"0.12345\""
                       (org-export-string-as
                        "#+attr__: (data-ratio 0.12345)\nExample." 'w3ctr t)))))

(ert-deftest t--trim ()
  "Tests for `org-w3ctr--trim'."
  ($l (t--trim "") "")
  ($l (t--trim "   ") "")
  ($l (t--trim "123") "123")
  ($l (t--trim " 123") "123")
  ($l (t--trim " 123 ") "123")
  ($l (t--trim "  123  ") "123")
  ($l (t--trim "\t123\t") "123")
  ;; \r is whitespace as well, not content
  ($l (t--trim " \r\n123 \r\n") "123")
  ;; \f and NBSP are content, as for `org-w3ctr--nw-p'
  ($l (t--trim "\f123\f") "\f123\f")
  ($l (t--trim "\u00a0123\u00a0") "\u00a0123\u00a0")
  ($l (t--trim "  123\n 456\n") "123\n 456"))

(ert-deftest t--nw-trim ()
  "Tests for `org-w3ctr--nw-trim'."
  ($n (t--nw-trim ""))
  ($n (t--nw-trim " "))
  ($l (t--nw-trim " 1 ") "1")
  ($l (t--nw-trim "234\n") "234")
  ;; composed whitespace classes: space, \t, \r, \n all go
  ($l (t--nw-trim "\t\r\n x \r\n\t") "x")
  ($n (t--nw-trim 1))
  ($n (t--nw-trim 'hello))
  ($n (t--nw-trim nil)))

(ert-deftest t--prepend-newline ()
  "Tests for `org-w3ctr--prepend-newline'."
  ($l (t--prepend-newline nil) "")
  ($l (t--prepend-newline "") "")
  ;; Any non-empty string gets a newline, including whitespace-only strings.
  ($l (t--prepend-newline " ") "\n ")
  ($l (t--prepend-newline "abc") "\nabc")
  ($l (t--prepend-newline 123) "")
  ($l (t--prepend-newline '(1 2)) ""))

(ert-deftest t--make-string ()
  "Tests for `org-w3ctr--make-string'."
  ($l (t--make-string 1 "a") "a")
  ($l (t--make-string 2 "a") "aa")
  ($l (t--make-string 3 "a") "aaa")
  ($l (t--make-string 2 "ab") "abab")
  ($l (t--make-string 0 "a") "")
  ($l (t--make-string -1 "a") "")
  ($l (t--make-string 100 "") ""))

;;;; HTML escaping

(ert-deftest t--encode-plain-text ()
  "Tests for `org-w3ctr--encode-plain-text'."
  ($l (t--encode-plain-text "") "")
  ($l (t--encode-plain-text "hello world") "hello world")
  ($l (t--encode-plain-text "&") "&amp;")
  ($l (t--encode-plain-text "<") "&lt;")
  ($l (t--encode-plain-text ">") "&gt;")
  ($l (t--encode-plain-text "<&>") "&lt;&amp;&gt;")
  ;; existing entities are escaped again -- blind, not smart, escaping
  ($l (t--encode-plain-text "&amp;") "&amp;amp;")
  ;; quotes pass through: only the * variant escapes them
  ($l (t--encode-plain-text "\"'") "\"'")
  ($l (t--encode-plain-text "a&b&c<div>") "a&amp;b&amp;c&lt;div&gt;"))

(ert-deftest t--encode-plain-text* ()
  "Tests for `org-w3ctr--encode-plain-text*'."
  ;; non-special text is kept as is
  ($l (t--encode-plain-text* "123") "123")
  ($l (t--encode-plain-text* "&<>'\"") "&amp;&lt;&gt;&apos;&quot;")
  ;; existing entities are escaped again -- blind, not smart, escaping
  ($l (t--encode-plain-text* "&amp;") "&amp;amp;"))

(ert-deftest t--attribute-escaping-roundtrip ()
  "Attribute escaping is safe and reversible on every short string.
Exhaustive over a, space, &, <, >, \" and ' up to length 2 (57 strings)
plus pre-formed entities: no sampling and no iteration count to tune --
every failure of a per-character substitution shows up in a short
string.  Per string: no raw specials, every `&' starts an entity, and
decoding returns the input."
  (let* ((entity-re "&\\(?:amp\\|lt\\|gt\\|apos\\|quot\\);")
         (entity-map '(("&amp;" . "&") ("&lt;" . "<") ("&gt;" . ">")
                       ("&apos;" . "'") ("&quot;" . "\"")))
         (chars (append "a &<>\"'" nil))
         (decode (lambda (s)
                   (replace-regexp-in-string
                    entity-re (lambda (m) (cdr (assoc m entity-map))) s t t)))
         (check (lambda (s)
                  (let ((b (t--encode-plain-text* s)))
                    ;; attribute-safe
                    ($n (string-match-p "[<>'\"]" b))
                    ;; every & starts an entity: strip them, none may remain
                    ($n (string-match-p
                         "&" (replace-regexp-in-string entity-re "" b t t)))
                    ($l (funcall decode b) s)))))
    ;; the decoder is a fixture: prove it on a known pair first
    ($l (funcall decode "&amp;lt;") "&lt;")
    (funcall check "")
    (funcall check "&amp;")
    (funcall check "&amp;lt;")
    (dolist (c1 chars)
      (funcall check (string c1))
      (dolist (c2 chars)
        (funcall check (string c1 c2))))))

;;;; HTML attributes

(ert-deftest t--check-attr-name ()
  "Tests for `org-w3ctr--check-attr-name'."
  ($l (t--check-attr-name 'id) "id")
  ($l (t--check-attr-name 'DATA-Foo) "data-foo")
  ($l (t--check-attr-name "aria-label") "aria-label")
  ($l (t--check-attr-name "xml:lang") "xml:lang")
  ($l (t--check-attr-name "_x.1") "_x.1")
  ($l (t--check-attr-name "@click") "@click")
  ($l (t--check-attr-name '@click) "@click")
  ($l (t--check-attr-name ":class") ":class")
  ($l (t--check-attr-name "1abc") "1abc")
  ($l (t--check-attr-name "-x") "-x")
  ($l (t--check-attr-name ":id") ":id")
  ($l (t--check-attr-name :id) ":id")
  ($l (t--check-attr-name :ID) ":id")
  ($l (t--check-attr-name "data-é") "data-é")
  ($l (t--check-attr-name "属性") "属性")
  ($l (t--check-attr-name "ÉA") "Éa")
  ($l (t--check-attr-name "a\u00a0b") "a\u00a0b")
  ;; Only ASCII letters are lowercased; the case table must not fold
  ;; other characters such as the Kelvin sign.
  (let ((table (copy-case-table (current-case-table))))
    (aset table ?\u212a ?k)
    (with-case-table table
      (dolist (case-fold-search '(nil t))
        ($l (t--check-attr-name "ARIA-Label") "aria-label")
        ($l (t--check-attr-name "data-\u212a") "data-\u212a"))))
  (dolist (bad '(nil "" "  " 123 "<" "a<b" "<x>" "a b" "a=b" [x] (a)
                     "a/b" "a\"b" "a'b" "a\nb" "a\n" "\na"))
    ($e! (t--check-attr-name bad) 'org-w3ctr-error))
  (dolist (bad (list (string #x7f) (string #x80) (string #x9f)
                     (string #xfdd0) (string #xfdef) (string #xfffe)
                     (string #xffff) (string #x1fffe) (string #x10ffff)))
    ($e! (t--check-attr-name bad) 'org-w3ctr-error)))

(ert-deftest t--parse-attr-sexps ()
  "Tests for `org-w3ctr--parse-attr-sexps'."
  ($n (t--parse-attr-sexps nil))
  ($n (t--parse-attr-sexps '(nil)))
  ($n (t--parse-attr-sexps '([] [])))
  ($l (t--parse-attr-sexps '([nim zig] (id yy 123) open))
      '(("class" . "nim zig") ("id" . "yy123") ("open" . t)))
  ($l (t--parse-attr-sexps '(("disabled") (FOO) (data-A "v")))
      '(("disabled" . t) ("foo" . t) ("data-a" . "v")))
  ($l (t--parse-attr-sexps '((open "") (test this th&t <=>)))
      '(("open" . "") ("test" . "thisth&t<=>")))
  ;; Single nil argument explicitly omits the attribute; quoted "nil" is text.
  ($l (t--parse-attr-sexps '((id nil) (open nil) (foo "nil")))
      '(("id" . nil) ("open" . nil) ("foo" . "nil")))
  ($l (t--parse-attr-sexps '([1 2])) '(("class" . "1 2")))
  ($l (t--parse-attr-sexps '((@click "open") (":class" "x") ("1abc" "y")
                             ("x-bind:[class]" "red")))
      '(("@click" . "open") (":class" . "x") ("1abc" . "y")
        ("x-bind:[class]" . "red")))
  ($l (t--parse-attr-sexps '((:id foo) (:open)))
      '((":id" . "foo") (":open" . t)))
  ;; Invalid structure, names, values, and duplicates signal
  ;; `org-w3ctr-error'; the message is part of the contract.
  (dolist (c '((not-a-list "Invalid attribute list: not-a-list")
               ((a . b) "Invalid attribute list: (a . b)")
               (((a . b)) "Invalid attribute entry: (a . b)")
               ((123) "Invalid HTML attribute name: 123")
               (((nil 1)) "Invalid HTML attribute name: nil")
               ((("<x>" v)) "Invalid HTML attribute name: \"<x>\"")
               (([a nil b]) "Invalid class token: nil")
               (([[]]) "Invalid class token: []")
               (((open a nil)) "Invalid attribute value for open: nil")
               (((open nil nil)) "Invalid attribute value for open: nil")
               (((foo [bar] baz)) "Invalid attribute value for foo: [bar]")
               (([a] (class b)) "Duplicate HTML attribute: class")
               (((id 1) (ID 2)) "Duplicate HTML attribute: id")))
    ($e!l (t--parse-attr-sexps (car c)) (list 'org-w3ctr-error (cadr c)))))

(ert-deftest t--parse-attr-plist ()
  "Tests for `org-w3ctr--parse-attr-plist'."
  ($n (t--parse-attr-plist nil))
  ($l (t--parse-attr-plist '(:a nil)) '(("a" . nil)))
  ($l (t--parse-attr-plist '(:a "1" :B "2"))
      '(("a" . "1") ("b" . "2")))
  ($l (t--parse-attr-plist '(open "open" :null nil :class "x"))
      '(("open" . "open") ("null" . nil) ("class" . "x")))
  ;; Malformed plists, invalid names/values, and duplicates signal.
  ($e!l (t--parse-attr-plist 'not-a-list)
        '(org-w3ctr-error "Invalid attribute plist: not-a-list"))
  ($e!l (t--parse-attr-plist '(:a . "1"))
        '(org-w3ctr-error "Invalid attribute plist: (:a . \"1\")"))
  ($e!l (t--parse-attr-plist '(:a "1" :b))
        '(org-w3ctr-error "Odd-length attribute plist: (:a \"1\" :b)"))
  ($e!l (t--parse-attr-plist '(nil "v"))
        '(org-w3ctr-error "Invalid HTML attribute name: nil"))
  ($e!l (t--parse-attr-plist (list (intern ":") "v"))
        '(org-w3ctr-error "Invalid HTML attribute name: :"))
  ($e!l (t--parse-attr-plist '("orphan" "v"))
        '(org-w3ctr-error "Invalid HTML attribute name: \"orphan\""))
  ($e!l (t--parse-attr-plist '(:<x> "v"))
        '(org-w3ctr-error "Invalid HTML attribute name: :<x>"))
  ($e!l (t--parse-attr-plist '(:a 1))
        '(org-w3ctr-error "Invalid attribute value for a: 1"))
  ($e!l (t--parse-attr-plist '(:class "a" :class "b"))
        '(org-w3ctr-error "Duplicate HTML attribute: class"))
  ($e!l (t--parse-attr-plist '(:class "a" :CLASS "b"))
        '(org-w3ctr-error "Duplicate HTML attribute: class")))

(ert-deftest t--parse-element-attrs ()
  "Tests for `org-w3ctr--parse-element-attrs'."
  ($n (t--parse-element-attrs (t-get-element "plain" 'paragraph)))
  ;; Multiple #+attr__: lines join with spaces.
  ($l (t--parse-element-attrs
       (t-get-element "#+attr__: [a b]\n#+attr__: (id x)\np" 'paragraph))
      '(("class" . "a b") ("id" . "x")))
  ;; Empty or whitespace-only #+attr__: shadows #+attr_html:.
  ($n (t--parse-element-attrs
       (t-get-element "#+attr__:\n#+attr_html: :class a\np" 'paragraph)))
  ($n (t--parse-element-attrs
       (t-get-element "#+attr__:   \n#+attr_html: :class a\np" 'paragraph)))
  ($n (t--parse-element-attrs
       (t-get-element "#+attr__: ()\n#+attr_html: :class a\np" 'paragraph)))
  ($n (t--parse-element-attrs
       (t-get-element "#+attr__: nil\n#+attr_html: :class a\np" 'paragraph)))
  ;; Without #+attr__:, falls back to #+attr_html:.
  ($l (t--parse-element-attrs
       (t-get-element "#+attr_html: :class a :id 1\np" 'paragraph))
      '(("class" . "a") ("id" . "1")))
  ($l (t--parse-element-attrs
       (t-get-element "#+attr_html: :1abc foo\np" 'paragraph))
      '(("1abc" . "foo")))
  ($l (t--parse-element-attrs
       (t-get-element "#+attr__: (\"@click\" \"open\") (\":class\" \"x\")\np"
                      'paragraph))
      '(("@click" . "open") (":class" . "x")))
  ;; Malformed Lisp syntax signals with #+attr__: (no extra colon).
  ($e!l (t--parse-element-attrs
         (t-get-element "#+attr__: (unclosed\np" 'paragraph))
        '(org-w3ctr-error "Invalid attribute #+attr__: (unclosed"))
  ($e!l (t--parse-element-attrs
         (t-get-element "#+attr__: (a 1)) (b 2)\np" 'paragraph))
        '(org-w3ctr-error "Invalid attribute #+attr__: (a 1)) (b 2)"))
  ($e!l (t--parse-element-attrs
         (t-get-element "#+attr__: a . b\np" 'paragraph))
        '(org-w3ctr-error "Invalid attribute #+attr__: a . b"))
  ;; Inline `;' comments are rejected (the reader consumes the closing `)').
  ($e!l (t--parse-element-attrs
         (t-get-element "#+attr__: [a] ; comment\np" 'paragraph))
        '(org-w3ctr-error "Invalid attribute #+attr__: [a] ; comment"))
  ;; A keyword key in #+attr__: keeps its leading colon.
  ($l (t--parse-element-attrs
       (t-get-element "#+attr__: (:id foo)\np" 'paragraph))
      '((":id" . "foo"))))

(ert-deftest t--format-attrs ()
  "Tests for `org-w3ctr--format-attrs'."
  ($l (t--format-attrs nil) "")
  ($l (t--format-attrs '(("id" . nil))) "")
  ($l (t--format-attrs '(("id" . nil) ("class" . "a"))) " class=\"a\"")
  ($l (t--format-attrs '(("open" . t) ("id" . "x"))) " open id=\"x\"")
  ($l (t--format-attrs '(("data-tt" . "a < b & c > \"'")))
      " data-tt=\"a &lt; b &amp; c &gt; &quot;&apos;\"")
  ($l (t--format-attrs '(("empty" . ""))) " empty=\"\""))

;;;; Files and source positions

(ert-deftest t--load-file ()
  "Tests for `org-w3ctr--load-file'."
  (let ((file (make-temp-file "ox-w3ctr-load-"))
        (empty (make-temp-file "ox-w3ctr-empty-"))
        (content "a\u2191b\nline2"))
    (unwind-protect
        (progn
          (let ((coding-system-for-write 'utf-8))
            (write-region content nil file nil 'silent))
          ($l (t--load-file file) content)
          ;; decoded as UTF-8 regardless of the ambient coding: drop the
          ;; internal utf-8 binding and this line goes red
          (let ((coding-system-for-read 'iso-latin-1))
            ($l (t--load-file file) content))
          ($l (t--load-file empty) "")
          ;; standard line-ending conversion: CRLF and lone CR files read
          ;; back with LF
          (let ((coding-system-for-write 'binary))
            (write-region "a\r\nb\r\n" nil file nil 'silent))
          ($l (t--load-file file) "a\nb\n")
          (let ((coding-system-for-write 'binary))
            (write-region "a\rb\r" nil file nil 'silent))
          ($l (t--load-file file) "a\nb\n"))
      (delete-file file)
      (delete-file empty))))

(ert-deftest t--load-file-missing ()
  "Missing files and directories signal `org-w3ctr-error' with the name."
  (dolist (file '("no-such-dir/no-such-file" "."))
    (let ((msg (cadr ($e! (t--load-file file) 'org-w3ctr-error))))
      ($s (string-search "Cannot read" msg))
      ($s (string-search file msg)))))

(ert-deftest t--load-file-read-error ()
  "Report the file and cause when reading it fails."
  (let ((file (make-temp-file "ox-w3ctr-read-")))
    (unwind-protect
        (cl-letf (((symbol-function 'insert-file-contents)
                   (lambda (&rest _) (signal 'file-missing '("File vanished")))))
          (let ((msg (cadr ($e! (t--load-file file) 'org-w3ctr-error))))
            ($s (string-search file msg))
            ($s (string-search "File vanished" msg))))
      (delete-file file))))

(ert-deftest t--node-line-number ()
  "Tests for `org-w3ctr--node-line-number'."
  (with-temp-buffer
    (org-mode)
    (insert "First\nSecond")
    (let ((node (t-parse1 'paragraph)))
      ($l (t--node-line-number node (point-min)) 1)
      ($l (t--node-line-number node (point-max)) 2)
      (dolist (pos (list nil "3" 0 (1+ (point-max))))
        ($n (t--node-line-number node pos)))
      (save-restriction
        (goto-char (point-min))
        (forward-line 1)
        (narrow-to-region (point) (point-max))
        ($n (t--node-line-number node 1))
        ($l (t--node-line-number node (point-min)) 2))
      (with-temp-buffer
        ($n (t--node-line-number node (point-min)))))))

;;;; References

(ert-deftest t--reference-cache ()
  "Tests for `org-w3ctr--reference-cache'."
  ($n (t--reference-cache nil))
  (let* ((info (list :foo 1))
         (cache (t--reference-cache info)))
    ($s (consp cache))
    ($s (hash-table-p (car cache)))
    ($s (hash-table-p (cdr cache)))
    ;; BY-DATUM is keyed by identity, BY-ID by string value.
    ($q (hash-table-test (car cache)) 'eq)
    ($q (hash-table-test (cdr cache)) 'equal)
    ($nq (car cache) (cdr cache))
    ;; Repeated calls return the exact same cons.
    ($q (t--reference-cache info) cache)))

(ert-deftest t--reference-cache-nested-export ()
  "A nested export keeps its own ids and preserves the outer registry."
  (let* ((inner nil)
         (org-export-filter-paragraph-functions
          (list (lambda (text _backend _info)
                  (let ((org-export-filter-paragraph-functions nil))
                    (setq inner (org-export-string-as
                                 "#+name: shared\nInner" 'w3ctr t)))
                  text))))
    ($e!l (org-export-string-as
           "#+name: shared\nFirst\n\n#+name: shared\nSecond" 'w3ctr t)
          '(org-w3ctr-error "Duplicate HTML id \"shared\""))
    ($s (string-search "<p id=\"shared\">Inner</p>" inner))))

(ert-deftest t--encode-fragment ()
  "Tests for `org-w3ctr--encode-fragment'."
  ($l (t--encode-fragment "sec-1._~") "sec-1._~")
  ($l (t--encode-fragment "x%41") "x%2541")
  ($l (t--encode-fragment "A:#中") "A%3A%23%E4%B8%AD"))

(ert-deftest t--register-id ()
  "Tests for `org-w3ctr--register-id'."
  (let ((e1 (t-get-element "a" 'paragraph))
        (e2 (t-get-element "b" 'paragraph))
        (info (list :foo 1)))
    ($l (t--register-id e1 "dup" info) "dup")
    ;; Same element re-registering its own id is allowed.
    ($l (t--register-id e1 "dup" info) "dup")
    ;; A different element claiming the same id signals `org-w3ctr-error'.
    ($e!l (t--register-id e2 "dup" info)
          '(org-w3ctr-error "Duplicate HTML id \"dup\""))
    ;; Re-registering the same element under a new id clears its stale
    ;; reverse entry so the old id can be claimed without false conflicts.
    ($l (t--register-id e1 "renamed" info) "renamed")
    (let ((cache (t--reference-cache info)))
      ($l (gethash e1 (car cache)) "renamed")
      ($q (gethash "renamed" (cdr cache)) e1)
      ($n (gethash "dup" (cdr cache))))
    ($l (t--register-id e2 "dup" info) "dup")
    ;; Failed claim does not clobber the claimant's existing mapping.
    ($e!l (t--register-id e2 "renamed" info)
          '(org-w3ctr-error "Duplicate HTML id \"renamed\""))
    (let ((cache (t--reference-cache info)))
      ($l (gethash e2 (car cache)) "dup")
      ($q (gethash "dup" (cdr cache)) e2))
    ;; Nil INFO is a no-op.
    ($l (t--register-id e2 "dup" nil) "dup")))

(ert-deftest t--reference-key ()
  "Tests for `org-w3ctr--reference-key'."
  ;; Headline key includes the ancestor headline chain.
  (with-temp-buffer
    (insert "* A\n** Notes\n* B\n** Notes\n")
    (org-mode)
    (let* ((tree (org-element-parse-buffer))
           (notes (org-element-map tree 'headline
                    (lambda (h)
                      (and (equal (org-element-property :raw-value h) "Notes")
                           h)))))
      ($l (length notes) 2)
      ($l (t--reference-key (nth 0 notes)) "headline\0A\0Notes")
      ($l (t--reference-key (nth 1 notes)) "headline\0B\0Notes")))
  ;; Targets and radio-targets use their type and `:value'.
  ($l (t--reference-key (t-get-element "<<中文>>" 'target)) "target\0中文")
  ($l (t--reference-key (t-get-element "<<<中文>>>" 'radio-target))
      "radio-target\0中文")
  ;; Other elements: TYPE, CAPTION and body, NUL-separated.  Generated
  ;; ids derive from these strings, so the exact format is part of the
  ;; id-stability contract.
  ($l (t--reference-key (t-get-element "hello" 'paragraph))
      "paragraph\0\0hello\n")
  ($nl (t--reference-key (t-get-element "hello" 'paragraph))
       (t--reference-key (t-get-element "world" 'paragraph)))
  ;; Src blocks include caption and value: each alone changes the key.
  ($l (t--reference-key
       (t-get-element "#+caption: One\n#+begin_src text\nx\n#+end_src"
                      'src-block))
      "src-block\0One\0x\n")
  ($nl (t--reference-key
        (t-get-element "#+caption: One\n#+begin_src text\nx\n#+end_src"
                       'src-block))
       (t--reference-key
        (t-get-element "#+caption: Two\n#+begin_src text\nx\n#+end_src"
                       'src-block)))
  ($nl (t--reference-key
        (t-get-element "#+caption: One\n#+begin_src text\nx\n#+end_src"
                       'src-block))
       (t--reference-key
        (t-get-element "#+caption: One\n#+begin_src text\ny\n#+end_src"
                       'src-block)))
  ;; No caption leaves its slot empty.
  ($l (t--reference-key
       (t-get-element "#+begin_src text\nx\n#+end_src" 'src-block))
      "src-block\0\0x\n"))

(ert-deftest t--hash-reference ()
  "Tests for `org-w3ctr--hash-reference'."
  (let ((h0 (t--hash-reference "headline\0Intro" 0))
        (h1 (t--hash-reference "headline\0Intro" 1)))
    ($s (string-match-p "\\`org[0-9a-f]\\{8\\}\\'" h0))
    ($s (string-match-p "\\`org[0-9a-f]\\{8\\}\\'" h1))
    ;; Deterministic for the same key and salt.
    ($l (t--hash-reference "headline\0Intro" 0) h0)
    ;; Salting changes the hash.
    ($nl h0 h1)
    ;; Pinned vectors, computed independently (Python `hashlib.sha1'):
    ;; SHA-1 of KEY (salt 0) or NUL SALT NUL KEY (salt > 0), first 8 hex digits.
    ;; A published id changes if the algorithm, encoding or salt layout does.
    ($l h0 "orga1bf80af")
    ($l h1 "orgdd5d642d")
    ;; Salted key cannot collide with a child headline whose title is the salt.
    ($nl h1 (t--hash-reference "headline\0Intro\0001" 0)))
  ;; Non-ASCII keys are UTF-8 encoded without error.
  ($l (t--hash-reference "target\0中文目标" 0) "org106b1103")
  ;; End-to-end stability: adding a digit-titled subheading under the first
  ;; "Intro" must not perturb the second "Intro"'s salted id.
  (let ((without-sub (org-export-string-as "* Intro\n* Intro\n" 'w3ctr t))
        (with-sub (org-export-string-as "* Intro\n** 1\n* Intro\n" 'w3ctr t)))
    ($s (string-search "id=\"orgdd5d642d\"" without-sub))
    ($s (string-search "id=\"orgdd5d642d\"" with-sub))))

(ert-deftest t--get-reference ()
  "Tests for `org-w3ctr--get-reference'."
  (let ((para (t-get-element "hello" 'paragraph))
        (other (t-get-element "world" 'paragraph))
        (info (list :foo 1)))
    (let ((ref (t--get-reference para info)))
      ($s (string-match-p "\\`org[0-9a-f]\\{8\\}\\'" ref))
      ;; Same DATUM + same INFO -> same reference (cached).
      ($l (t--get-reference para info) ref)
      ;; The cache records both datum->id and id->datum.
      (let ((cache (t--pget info :html-reference-cache)))
        ($s (consp cache))
        ($l (gethash para (car cache)) ref)
        ($q (gethash ref (cdr cache)) para))
      ;; Deterministic across exports: a fresh INFO produces the same id.
      ($l (t--get-reference para (list :foo 1)) ref))
    ;; A different datum gets a different reference.
    ($nl (t--get-reference para info) (t--get-reference other info)))
  ;; Duplicate identical elements in the same INFO are disambiguated by salt.
  (let* ((p1 (t-get-element "same" 'paragraph))
         (p2 (t-get-element "same" 'paragraph))
         (p3 (t-get-element "same" 'paragraph))
         (info (list :foo 1))
         (id1 (t--get-reference p1 info))
         (id2 (t--get-reference p2 info))
         (id3 (t--get-reference p3 info))
         (owners (cdr (t--pget info :html-reference-cache)))
         (key (t--reference-key p1)))
    ($nl id1 id2)
    ($l id1 (t--hash-reference key 0))
    ($l id2 (t--hash-reference key 1))
    ;; The third element must skip both occupied ids.
    ($l id3 (t--hash-reference key 2))
    ($q (gethash id1 owners) p1)
    ($q (gethash id2 owners) p2)
    ($q (gethash id3 owners) p3)
    ;; Subsequent lookups stay cached.
    ($l (t--get-reference p1 info) id1)
    ($l (t--get-reference p2 info) id2)
    ($l (t--get-reference p3 info) id3))
  ;; If an explicit element already owns the initial hash, salt avoids it.
  (let* ((p (t-get-element "collide" 'paragraph))
         (other (t-get-element "blocker" 'paragraph))
         (key (t--reference-key p))
         (taken (t--hash-reference key 0))
         (info (list :foo 1)))
    (t--register-id other taken info)
    ($l (t--get-reference p info) (t--hash-reference key 1))))

(ert-deftest t--get-reference-deterministic-export ()
  "Two full exports of unnamed elements produce byte-identical HTML."
  (let* ((src ($c "* A\n** Notes\n* B\n** Notes\n"
                  "** Notes\n<<中文目标>> [[中文目标][link]]\n"))
         (out1 (org-export-string-as src 'w3ctr t))
         (out2 (org-export-string-as src 'w3ctr t)))
    ($l out1 out2)
    ;; The non-ASCII target uses its pinned SHA-1 fallback id.
    ($s (string-search "id=\"org106b1103\"" out1))
    ;; All three "Notes" headings got distinct orgXXXXXXXX ids.
    (let ((ids nil)
          (pos 0))
      (while (string-match "id=\"\\(org[0-9a-f]\\{8\\}\\)\"" out1 pos)
        (push (match-string 1 out1) ids)
        (setq pos (match-end 0)))
      ;; 5 headings (A, B, three Notes) plus the target, so at least 6.
      ($s (>= (length ids) 6))
      ($l (length ids) (length (delete-dups (copy-sequence ids)))))))

(ert-deftest t--target-reference ()
  "Tests for `org-w3ctr--target-reference'."
  (dolist (name '("foo" "my-tag_1" "Foo-1" "x"))
    ($l (t--target-reference (t-get-element (format "<<%s>>" name) 'target) nil)
        name))
  ($l (t--target-reference (t-get-element "<<<bar>>>" 'radio-target) nil)
      "org9c07752c")
  (dolist (name '("my target" "123" "foo.bar" "中文" "" 123 "foo\n<s>"))
    (let ((target `(target (:value ,name))))
      ($l (t--target-reference target nil)
          (t--hash-reference (t--reference-key target) 0)))))

(ert-deftest t--target-reference-retry ()
  "A failed HTML ID claim must leave the Org target name available."
  (let ((info (list :test t))
        (first (t-get-element "<<taken>>" 'target))
        (retry (t-get-element "<<taken>>" 'target)))
    (t--register-id 'other "taken" info)
    ($e!l (t--target-reference first info)
          '(org-w3ctr-error "Duplicate HTML id \"taken\""))
    (t--register-id 'other "moved" info)
    ($l (t--target-reference retry info) "taken")
    ($e! (t--target-reference first info) 'org-w3ctr-error)))

(ert-deftest t--target-reference-ascii ()
  "Only ASCII target names qualify for literal IDs, even with case folding."
  (let ((table (copy-case-table (current-case-table)))
        (target '(target (:value "\u212aey"))))
    (aset table ?\u212a ?k)
    (with-case-table table
      (dolist (case-fold-search '(nil t))
        ($l (t--target-reference target nil) "orgf30a4b0b")))))

(ert-deftest t--check-id ()
  "Tests for `org-w3ctr--check-id'."
  ($l (t--check-id "my-id" "CUSTOM_ID") "my-id")
  ($l (t--check-id "1" "CUSTOM_ID") "1")
  ($l (t--check-id "sec:1.2" "CUSTOM_ID") "sec:1.2")
  ;; HTML parsing replaces NUL with U+FFFD.  U+FFFD itself is a valid id character.
  ($l (t--check-id "a\ufffdb" "id") "a\ufffdb")
  ($l (t--check-id "a\u00a0b" "id") "a\u00a0b")
  ($l (t--check-id "a=b#c%d?e" "id") "a=b#c%d?e")
  ($l (t--check-id "a\"b'c<d>e&f" "id") "a\"b'c<d>e&f")
  ($e!l (t--check-id "a b" "CUSTOM_ID")
        '(org-w3ctr-error "Invalid CUSTOM_ID value: \"a b\""))
  (dolist (bad '("" "a\0b" "a b" "a\tb" "a\nb" "a\fb" "a\rb" nil 123))
    ($e! (t--check-id bad "CUSTOM_ID") 'org-w3ctr-error)))

(ert-deftest t--reference ()
  "Tests for `org-w3ctr--reference'."
  ;; CUSTOM_ID always wins (including over ID).
  (let ((h (t-get-element
            "* H\n:PROPERTIES:\n:CUSTOM_ID: my-id\n:ID: other-id\n:END:"
            'headline)))
    ($l (t--reference h (list :foo 1)) "my-id"))
  ;; Malformed CUSTOM_ID / NAME / ID signal org-w3ctr-error.
  (let ((h (t-get-element "* H\n:PROPERTIES:\n:CUSTOM_ID: a b\n:END:"
                          'headline)))
    ($e!l (t--reference h (list :foo 1))
          '(org-w3ctr-error "Invalid CUSTOM_ID value: \"a b\"")))
  (let ((para (t-get-element "#+name: a b\nhello" 'paragraph)))
    ($e!l (t--reference para (list :foo 1))
          '(org-w3ctr-error "Invalid NAME value: \"a b\"")))
  (let ((h (t-get-element "* H\n:PROPERTIES:\n:ID: a b\n:END:"
                          'headline)))
    ($e!l (t--reference h (list :foo 1))
          '(org-w3ctr-error "Invalid ID value: \"a b\"")))
  (let ((h (t-get-element "* H\n:PROPERTIES:\n:ID: a&b\n:END:"
                          'headline)))
    ($l (t--reference h (list :foo 1)) "ID-a&b"))
  ;; NAME wins over ID when both are present.
  ($l (t--reference '(paragraph (:name "my-name" :ID "my-uid")) (list :foo 1))
      "my-name")
  ;; A target's value is the reference when identifier-shaped, and
  ;; falls back to a deterministic hash otherwise.
  ($l (t--reference (t-get-element "<<foo>>" 'target) (list :foo 1)) "foo")
  ($l (t--reference (t-get-element "<<123>>" 'target) (list :foo 1))
      (t--hash-reference "target\000123" 0))
  ;; NAME is used verbatim as the HTML id.
  (let ((para (t-get-element "#+name: my-name\nhello" 'paragraph)))
    ($l (t--reference para (list :foo 1)) "my-name")
    ($l (t--reference para (list :foo 1) t) "my-name"))
  ;; ID property gets the "ID-" prefix.
  (let ((h (t-get-element "* H\n:PROPERTIES:\n:ID: my-uid\n:END:" 'headline)))
    ($l (t--reference h (list :foo 1)) "ID-my-uid"))
  ;; named-only + no name + not headline -> nil.
  (let ((para (t-get-element "hello" 'paragraph)))
    ($n (t--reference para (list :foo 1) t)))
  ;; named-only + :ID on a non-headline element also qualifies.
  ($l (t--reference '(paragraph (:ID "p-uid")) (list :foo 1) t) "ID-p-uid")
  ;; Headlines, radio targets and targets are exempt from named-only.
  ($s (string-match-p "\\`org[0-9a-f]\\{8\\}\\'"
                      (t--reference (t-get-element "* H" 'headline)
                                    (list :foo 1) t)))
  ($l (t--reference (t-get-element "<<foo>>" 'target) (list :foo 1) t) "foo")
  ($l (t--reference (t-get-element "<<<bar>>>" 'radio-target) (list :foo 1) t)
      "org9c07752c")
  ;; Duplicate explicit IDs across distinct elements signal `org-w3ctr-error'.
  ($e!l (org-export-string-as
         ($c "* A\n:PROPERTIES:\n:CUSTOM_ID: dup\n:END:\n"
             "* B\n:PROPERTIES:\n:CUSTOM_ID: dup\n:END:\n")
         'w3ctr t)
        '(org-w3ctr-error "Duplicate HTML id \"dup\""))
  ($e!l (org-export-string-as
         "* A\n:PROPERTIES:\n:CUSTOM_ID: dup\n:END:\n\n<<dup>>\n"
         'w3ctr t)
        '(org-w3ctr-error "Duplicate HTML id \"dup\""))
  ($e!l (org-export-string-as
         "#+name: dup\nfoo\n\n#+attr__: (id dup)\nbar\n"
         'w3ctr t)
        '(org-w3ctr-error "Duplicate HTML id \"dup\"")))

(ert-deftest t--reference-named-results ()
  "Give named results a reachable ID distinct from the source block's name."
  (let ((org-export-use-babel nil)
        (link "[[calc][result]]\n\n"))
    (dolist (body '(": 42" "| 42 |" "42" "[[file:plot.png]]"))
      (let ((result ($c "#+RESULTS: calc\n" body "\n\n")))
        (dolist (src (list ($c link result) ($c result link)))
          (let ((out (org-export-string-as src 'w3ctr t)))
            ($s (string-match "href=\"#\\(org[0-9a-f]\\{8\\}\\)\"" out))
            ($s (string-search (format " id=\"%s\"" (match-string 1 out)) out))))))
    (let ((out (org-export-string-as
                ($c "#+name: calc\n#+begin_src text\nx\n#+end_src\n\n"
                    "#+RESULTS: calc\n: 42")
                'w3ctr t '(:html-fontify-method nil))))
      ($s (string-search "id=\"calc\"" out))
      ($s (string-match-p "<pre id=\"org[0-9a-f]\\{8\\}\">" out)))
    ($n (string-search " id=\"" (org-export-string-as "#+RESULTS:\n: 42" 'w3ctr t)))
    (let ((out (org-export-string-as
                ($c link "#+attr__: (id explicit)\n#+RESULTS: calc\n: 42")
                'w3ctr t)))
      ($s (string-search "href=\"#explicit\"" out))
      ($s (string-search "<pre id=\"explicit\">" out)))
    ($e! (org-export-string-as
          ($c link "#+attr__: (id nil)\n#+RESULTS: calc\n: 42") 'w3ctr t)
         'org-w3ctr-error)))

(ert-deftest t--reference-duplicate-target-names ()
  "Reject duplicate names across both kinds of Org target."
  (dolist (source '("<<same>>\n\n<<same>>"
                    "<<<same>>>\n\n<<<same>>>"
                    "<<same>>\n\n<<<same>>>"
                    "<<<same>>>\n\n<<same>>"))
    ($e!l (org-export-string-as source 'w3ctr t)
          '(org-w3ctr-error "Duplicate Org target name \"same\" at line 3")))
  ($e!l (org-export-string-as "<<two words>>\n\n<<two words>>" 'w3ctr t)
        '(org-w3ctr-error "Duplicate Org target name \"two words\" at line 3"))
  ;; Names are compared as Org target search cells compare them: case and
  ;; whitespace are ignored.
  (dolist (case '(("<<Foo>>\n\n<<foo>>" "foo")
                  ("<<<Foo>>>\n\n<<foo>>" "foo")
                  ("<<two  words>>\n\n<<two words>>" "two words")
                  ("<<<two  words>>>\n\n<<<two words>>>" "two words")
                  ("<<TWO WORDS>>\n\n<<two words>>" "two words")))
    ($e!l (org-export-string-as (car case) 'w3ctr t)
          (list 'org-w3ctr-error
                (format "Duplicate Org target name %S at line 3" (cadr case))))))

(ert-deftest t--explicit-id ()
  "Tests for `org-w3ctr--explicit-id'."
  (let ((el1 (t-get-element "one" 'paragraph))
        (el2 (t-get-element "two" 'paragraph))
        (info (list :dummy 1)))
    ;; nil suppresses an automatic id without registering anything.
    ($n (t--explicit-id '("id" . nil) el1 info))
    ($n (t--pget info :html-reference-cache))
    ;; Valid string is validated, registered, and returned.
    ($l (t--explicit-id '("id" . "custom") el1 info) "custom")
    ($l (gethash el1 (car (t--pget info :html-reference-cache))) "custom")
    ;; Re-registering the same id on the same element succeeds; another signals.
    ($l (t--explicit-id '("id" . "custom") el1 info) "custom")
    ($e!l (t--explicit-id '("id" . "custom") el2 info)
          '(org-w3ctr-error "Duplicate HTML id \"custom\""))
    ;; Boolean, empty, and whitespace values signal.
    (dolist (bad '(t "" "  " "a b"))
      ($e!l (t--explicit-id (cons "id" bad) el2 info)
            `(org-w3ctr-error ,(format "Invalid id value: %S" bad))))
    ;; Other characters are valid IDs.
    ($l (t--explicit-id '("id" . "a&b") el2 info) "a&b")))

(ert-deftest t--element-id ()
  "Tests for `org-w3ctr--element-id'."
  (let* ((id-of (lambda (src type &optional named-only)
                  (t--element-id (t-get-element src type)
                                 (list :dummy 1) named-only)))
         (ex (lambda (hdr &optional named-only)
               (funcall id-of
                        ($c hdr "#+begin_example\nx\n#+end_example")
                        'example-block named-only))))
    ;; The reference is the name.
    ($l (funcall ex "#+name: nm\n") "nm")
    ;; An explicit id in `:attr__' wins over the reference (case-insensitive,
    ;; concatenating multiple parts) and short-circuits `org-w3ctr--reference'.
    ($l (funcall ex "#+name: nm\n#+attr__: (id custom)\n") "custom")
    ($l (funcall ex "#+name: a b\n#+attr__: (ID foo - bar)\n") "foo-bar")
    ;; Explicit id is registered in the cache; a duplicate signals an error.
    (let ((fresh (list :dummy 1))
          (el (t-get-element
               "#+attr__: (id x)\n#+begin_example\nx\n#+end_example"
               'example-block)))
      ($l (t--element-id el fresh) "x")
      ($l (gethash el (car (t--pget fresh :html-reference-cache))) "x")
      ($e!l (t--element-id
             (t-get-element
              "#+attr__: (id x)\n#+begin_example\ny\n#+end_example"
              'example-block)
             fresh)
            '(org-w3ctr-error "Duplicate HTML id \"x\"")))
    ;; `:attr__' without `(id ...)' falls back to the reference and still
    ;; shadows `:attr_html'.
    ($l (funcall ex "#+name: nm\n#+attr__: [foo]\n#+attr_html: :id ignored\n")
        "nm")
    ;; `(id nil)' suppresses the id; boolean, empty, or invalid ids signal.
    ($n (funcall ex "#+name: nm\n#+attr__: (id nil)\n"))
    (dolist (attr '("(id)" "id" "(id \"\")" "(id \"  \")" "(id \"a b\")"))
      ($e! (funcall ex ($c "#+name: nm\n#+attr__: " attr "\n"))
           'org-w3ctr-error))
    ;; Explicit `:id' in `:attr_html' wins; `:id' / `:id nil' suppresses it;
    ;; an empty string signals.
    ($l (funcall ex "#+name: nm\n#+attr_html: :id custom\n") "custom")
    ($n (funcall ex "#+name: nm\n#+attr_html: :id\n"))
    ($n (funcall ex "#+name: nm\n#+attr_html: :id nil\n"))
    ($e! (funcall ex "#+name: nm\n#+attr_html: :id \"\"\n") 'org-w3ctr-error)
    ;; Elements whose transcoders never emit an id return nil.
    ($n (funcall id-of "#+name: e\n#+begin_export html\nx\n#+end_export"
                 'export-block))
    ($n (funcall id-of "#+name: l\n\\begin{equation}\nx\n\\end{equation}"
                 'latex-environment))
    ($n (funcall id-of "#+name: d\n#+begin: foo\nx\n#+end:" 'dynamic-block))
    ($n (funcall id-of "#+name: k\n#+html: <hr>" 'keyword))
    ($n (t--element-id '(table (:type table.el :name "tbl")) (list :dummy 1)))
    ($l (t--element-id '(table (:type org :name "tbl")) (list :dummy 1)) "tbl")
    ;; Headlines and targets delegate directly to `org-w3ctr--reference',
    ;; ignoring any `:attr__' / `:attr_html'.
    ($l (t--element-id '(headline (:CUSTOM_ID "cid" :attr__ ("(id ignored)")))
                       (list :dummy 1))
        "cid")
    ($l (funcall id-of "* H\n:PROPERTIES:\n:CUSTOM_ID: cid2\n:END:" 'headline)
        "cid2")
    ($l (funcall id-of "<<tgt>>" 'target) "tgt")
    ($l (funcall id-of "<<<rtgt>>>" 'radio-target) "org293c9264")
    ;; NAMED-ONLY: anonymous element without explicit id returns nil; with
    ;; NAMED-ONLY nil it receives a generated hash id.
    ($n (funcall ex "" t))
    ($l (funcall ex "#+attr__: (id ex1)\n" t) "ex1")
    ($s (string-match-p "\\`org[0-9a-f]\\{8\\}\\'" (funcall ex "")))))

(ert-deftest t--element-id-matches-transcoders ()
  "Drift check: `org-w3ctr--element-id' agrees with every block transcoder.
Every nameable element type registered in the `w3ctr' backend is exported
with `#+name: probe-id', and `org-w3ctr--element-id' must predict whether
`id=\"probe-id\"' actually appears in the HTML.  Any new backend transcoder
must be classified here so the exclusion list cannot drift silently."
  (let* ((samples
          '((center-block . "#+begin_center\nx\n#+end_center")
            (drawer . ":D:\nx\n:END:")
            (dynamic-block . "#+begin: foo\nx\n#+end:")
            (example-block . "#+begin_example\nx\n#+end_example")
            (export-block . "#+begin_export html\n<p>x</p>\n#+end_export")
            (fixed-width . ": x")
            (horizontal-rule . "-----")
            (keyword . "#+html: <hr>")
            (latex-environment . "\\begin{equation}\nx=1\n\\end{equation}")
            (paragraph . "x")
            (plain-list . "- x")
            (quote-block . "#+begin_quote\nx\n#+end_quote")
            (special-block . "#+begin_note\nx\n#+end_note")
            (src-block . "#+begin_src text\nx\n#+end_src")
            (table . "| a |")
            (verse-block . "#+begin_verse\nx\n#+end_verse")))
         (non-samples
          '(;; Structural, special-id, and inline types.
            headline target radio-target section item table-row table-cell
            inner-template template
            bold code entity export-snippet footnote-reference inline-src-block
            italic latex-fragment line-break link plain-text statistics-cookie
            strike-through subscript superscript timestamp underline verbatim))
         (backend-types (mapcar #'car (org-export-backend-transcoders
                                       (org-export-get-backend 'w3ctr))))
         (classified (append (mapcar #'car samples) non-samples)))
    ;; Every backend transcoder is accounted for.
    ($n (cl-set-difference backend-types classified))
    ($n (cl-set-difference classified backend-types))
    ;; For each nameable element, predicted id presence matches exported HTML.
    (let ((opts '(:with-drawers t :with-latex verbatim)))
      (pcase-dolist (`(,type . ,body) samples)
        (let* ((src ($c "#+name: probe-id\n" body))
               (el (t-get-element src type))
               (predicted (equal (t--element-id el (list :dummy 1) t)
                                 "probe-id"))
               (html (org-export-string-as src 'w3ctr t opts))
               (emitted (not (null (string-search "id=\"probe-id\"" html)))))
          ($l (cons type predicted) (cons type emitted)))))))

(ert-deftest t--block-self-link ()
  "Tests for `org-w3ctr--block-self-link'."
  (dolist (kind '("src text" "note" "my-card"))
    (let* ((end (car (split-string kind)))
           (opts '(:html-fontify-method nil :html-special-block-alist (("my-card"))))
           (doc (format "\n#+name: n\n#+attr__: (id nil)\n#+begin_%s %%s\nx\n#+end_%s"
                        kind end)))
      (dolist (param '("" ":self-link nil"))
        ($n (string-search "self-link" (org-export-string-as
                                        (format doc param) 'w3ctr t opts))))
      (dolist (param '(":self-link" ":self-link T" ":self-link 1"
                       ":self-link yes" ":self-link no"))
        (let ((err (should-error (org-export-string-as
                                  (format doc param) 'w3ctr t opts)
                                 :type 'org-w3ctr-error)))
          ($s (string-search "Invalid :self-link value" (cadr err)))
          ($s (string-search "at line 4" (cadr err)))))
      ($e!l (org-export-string-as (format doc ":self-link t") 'w3ctr t opts)
            '(org-w3ctr-error ":self-link t requires a block id at line 4")))))

;;;; Element attributes

(ert-deftest t--format-ir-attrs ()
  "Tests for `org-w3ctr--format-ir-attrs'."
  (let ((named (t-get-element "#+name: 1\ntest" 'paragraph))
        (plain (t-get-element "test" 'paragraph))
        (info (list :dummy 1)))
    ;; A named element gets its id first; NAMED-ONLY t allows that.
    ($l (t--format-ir-attrs '(("class" . "a")) named info t)
        " id=\"1\" class=\"a\"")
    ($l (t--format-ir-attrs nil named info t) " id=\"1\"")
    ;; An explicit id in ATTRS suppresses the automatic one and registers it.
    (let ((fresh (list :dummy 1)))
      ($l (t--format-ir-attrs '(("id" . "x")) named fresh t) " id=\"x\"")
      ($l (gethash named (car (t--pget fresh :html-reference-cache))) "x"))
    ;; `("id" . nil)' suppresses the id cleanly without emitting an attribute.
    ($l (t--format-ir-attrs '(("id" . nil) ("class" . "a"))
                            named (list :dummy 1) t)
        " class=\"a\"")
    ;; Invalid explicit ids (boolean, empty, whitespace) signal.
    (dolist (bad '(t "" "  " "a b"))
      ($e! (t--format-ir-attrs (list (cons "id" bad))
                               named (list :dummy 1) t)
           'org-w3ctr-error))
    ;; Other characters are valid and attribute-escaped.
    ($l (t--format-ir-attrs '(("id" . "a&b")) named (list :dummy 1) t)
        " id=\"a&amp;b\"")
    ;; An unnamed element with NAMED-ONLY t gets no id; with nil it gets a hash.
    ($l (t--format-ir-attrs '(("class" . "a")) plain info t) " class=\"a\"")
    ($l (t--format-ir-attrs nil plain info t) "")
    ($s (string-match-p "\\` id=\"org[0-9a-f]\\{8\\}\" class=\"a\"\\'"
                        (t--format-ir-attrs '(("class" . "a"))
                                            plain (list :dummy 1))))))

(ert-deftest t--element-attrs ()
  "Tests for `org-w3ctr--element-attrs'."
  (t-check-element-values
   #'t--element-attrs
   '(("#+attr__:\n#+attr_html: :class a\ntest" "")
     ("#+attr__:  \n#+attr_html: :class a\ntest" "")
     ("#+attr_html: :class a\ntest" " class=\"a\"")
     ("#+name: 1\n#+attr__:\ntest" " id=\"1\"")
     ("#+name: 1\n#+attr__: [data] (style {a:b})\ntest"
      " id=\"1\" class=\"data\" style=\"{a:b}\"")
     ("#+name: 1\n#+attr__: []\ntest" " id=\"1\"")
     ("#+name: auto\n#+attr__: [foo] (id \"custom\")\ntest"
      " class=\"foo\" id=\"custom\"")
     ("#+name: auto\n#+attr__: (ID \"custom\")\ntest" " id=\"custom\"")
     ;; `(id nil)' explicitly suppresses the auto id in #+attr__:.
     ("#+name: 1\n#+attr__: (id nil) [data]\ntest" " class=\"data\"")
     ;; #+attr_html: gets id prepended symmetrically with #+attr__:.
     ("#+name: 1\n#+attr_html: :class data\ntest"
      " id=\"1\" class=\"data\"")
     ;; `:id nil' explicitly suppresses the auto id.
     ("#+name: 1\n#+attr_html: :id nil :class data\ntest"
      " class=\"data\"")
     ("#+name: 1\n#+attr_html: :id 2 :class data two\ntest"
      " id=\"2\" class=\"data two\"")
     ("#+name: 1\n#+attr__: (id 2)\n#+attr_html: :id 3\ntest"
      " id=\"2\"")))
  ;; named-only = nil mints an id on both branches; explicit id skips it.
  (let ((el-__ (t-get-element "#+attr__: [foo]\ntest" 'paragraph))
        (el-html (t-get-element "#+attr_html: :class foo\ntest" 'paragraph))
        (info (list :dummy 1)))
    ($s (string-match-p "\\` id=\"org[0-9a-f]\\{8\\}\" class=\"foo\"\\'"
                        (t--element-attrs el-__ info)))
    ($s (string-match-p "\\` id=\"org[0-9a-f]\\{8\\}\" class=\"foo\"\\'"
                        (t--element-attrs el-html info))))
  (let* ((el (t-get-element "#+attr__: (id \"x\")\ntest" 'paragraph))
         (info (list :dummy 1)))
    ($l (t--element-attrs el info) " id=\"x\"")
    ($l (gethash el (car (t--pget info :html-reference-cache))) "x"))
  ;; Duplicate attributes and invalid explicit ids signal `org-w3ctr-error'.
  ($e! (t--element-attrs
        (t-get-element "#+attr_html: :class a :class b\ntest" 'paragraph)
        nil)
       'org-w3ctr-error)
  (dolist (src '("#+name: 1\n#+attr__: id\ntest"
                 "#+name: 1\n#+attr__: (id)\ntest"
                 "#+name: 1\n#+attr__: (id . nil)\ntest"
                 "#+name: 1\n#+attr__: (id \"\")\ntest"
                 "#+name: 1\n#+attr__: (id \"foo bar\")\ntest"
                 "#+name: 1\n#+attr_html: :id \"\"\ntest"))
    ($e! (t--element-attrs (t-get-element src 'paragraph) (list :dummy 1) t)
         'org-w3ctr-error)))

;;;; Image recognition

(ert-deftest t-inline-image-path-regexp ()
  "Tests for `org-w3ctr-inline-image-path-regexp'."
  (let ((case-fold-search t))
    (dolist (p '("img.png" "img.PNG" "img.jpeg" "img.jpg" "img.jfif"
                 "img.gif" "img.svg" "img.webp" "img.avif" "img.jxl"
                 "img.bmp" "img.ico" "img.apng"
                 "img.png?x=1" "img.png#frag"))
      ($s (string-match-p t-inline-image-path-regexp p)))
    (dolist (p '("img.png.txt" "img.tiff" "img.heic" "img.jp2"
                 "article?name=a.png" "article#demo.svg"))
      ($n (string-match-p t-inline-image-path-regexp p)))))

(ert-deftest t-inline-image-rules ()
  "Check default image recognition on direct links and link descriptions."
  (pcase-dolist
      (`(,path ,imagep ,url)
       '(("https://example.org/article?name=a.png" nil)
         ("http://example.org/article#demo.svg" nil)
         ("https://example.org?next=/a.png" nil)
         ("https://example.png" nil)
         ("https://example.org/a.PNG?size=1#top" t)
         ("http://example.org/a.svg#demo" t)
         ("file:a.png#b" nil "a.png%23b")
         ("file:a.png?b" nil "a.png%3Fb")
         ("file:a#b.png" t "a%23b.png")
         ("file:a?b.png" t "a%3Fb.png")
         ("file:a.png::#target" t "a.png#target")))
    (let* ((dest (or url path))
           (img (format "<img src=\"%s\" alt=\"\">" dest))
           (direct (org-export-string-as (format "[[%s]]" path) 'w3ctr t))
           (linked (org-export-string-as
                    (format "[[https://outer.org][%s]]" path) 'w3ctr t)))
      (should (string-search (if imagep img (format "<a href=\"%s\">" dest))
                             direct))
      (should (string-search (format "<a href=\"https://outer.org\">%s</a>"
                                     (if imagep img path))
                             linked))
      (dolist (html (list direct linked))
        (should (eq imagep (and (string-search "<figure>" html) t))))))
  ;; A custom rule can still select a resource by its query string.
  (let ((out (org-export-string-as
              "[[https://example.org/image?id=42]]" 'w3ctr t
              '(:html-inline-image-rules (("https" . "[?]id=42\\'"))))))
    ($s (string-search "<img src=\"https://example.org/image?id=42\"" out)))
  ;; An explicit nil selects Org's rules instead of the W3CTR defaults.
  (let* ((org-export-default-inline-image-rule '(("file" . "\\.custom\\'")))
         (out (org-export-string-as "[[file:a.custom]]" 'w3ctr t
                                    '(:html-inline-image-rules nil))))
    ($s (string-search "<img src=\"a.custom\"" out))))

(ert-deftest t--sole-image-link-p ()
  "Tests for `org-w3ctr--sole-image-link-p'."
  (let ((img-p (lambda (l)
                 (string-suffix-p ".png" (org-element-property :path l)))))
    (cl-flet ((objs (s) (org-element-contents (t-get-element s 'paragraph))))
      ($s (t--sole-image-link-p (objs "[[file:a.png]]") img-p))
      ($s (t--sole-image-link-p (objs "  [[file:a.png]] \t") img-p))
      ;; Non-blank text, another object, zero links, two links, or a
      ;; non-image link all fail.
      ($n (t--sole-image-link-p (objs "[[file:a.png]] trailing text") img-p))
      ($n (t--sole-image-link-p (objs "*b* [[file:a.png]]") img-p))
      ($n (t--sole-image-link-p
           (objs "text [[file:a.png]]")
           (lambda (_) (ert-fail "Reached link after disqualifying text"))))
      ($n (t--sole-image-link-p nil img-p))
      ($n (t--sole-image-link-p (objs "[[file:a.png]] [[file:b.png]]") img-p))
      ($n (t--sole-image-link-p (objs "[[file:a.txt]]") img-p)))))

(ert-deftest t--parse-image-link ()
  "Tests for `org-w3ctr--parse-image-link'."
  ($n (t--parse-image-link "plain text"))
  ($n (t--parse-image-link "file:a.png extra"))
  ($n (t--parse-image-link "<file:a.png>tail"))
  ($l (org-element-property :path (t--parse-image-link "<file:a b.png>"))
      "a b.png"))

(ert-deftest t--expand-image-links-syntax-table ()
  "Keep the final character of a URL accepted by the Org syntax table."
  ;; In a fundamental-mode buffer the parser drops the final middle dot.
  (let* ((url "https://img.org/a.png?x=val\u00b7")
         (html (org-export-string-as
                (format "[[%s]]\n\n[[https://example.org][%s]]" url url) 'w3ctr t))
         (img "<img src=\"https://img.org/a.png?x=val%C2%B7\" alt=\"\">"))
    ($s (string-search ($c "<figure>\n" img "\n</figure>") html))
    ($s (string-search ($c "<a href=\"https://example.org\">" img "</a>") html))))

(ert-deftest t--expand-image-links-translation ()
  "Apply the buffer-local link translation before testing the image rules."
  (with-temp-buffer
    (org-mode)
    (setq-local org-link-translation-function
                (lambda (type path)
                  (when (equal type "file")
                    (cons type (concat "assets/" path ".png")))))
    (insert "[[file:icon]]\n\n[[https://example.org][file:icon]]")
    (let ((html (org-export-as 'w3ctr nil nil t))
          (img "<img src=\"assets/icon.png\" alt=\"\">"))
      ($s (string-search ($c "<figure>\n" img "\n</figure>") html))
      ($s (string-search ($c "<a href=\"https://example.org\">" img "</a>") html)))))

(ert-deftest t--expand-image-links-paths ()
  "Recognize the same clickable image paths in body text and logos."
  (pcase-dolist (`(,path ,src)
                 '(("brand_v2.svg" "brand_v2.svg")
                   ("brand^2.svg" "brand%5E2.svg")
                   ("brand_{v_2}.svg" "brand_%7Bv_2%7D.svg")))
    (let* ((link (format "[[https://example.org][file:%s]]" path))
           (markup (format "<a href=\"https://example.org\"><img src=\"%s\" alt=\"\"></a>"
                           src))
           (html (org-export-string-as
                  ($c "#+HTML_LOGO: " link "\n\n" link) 'w3ctr nil
                  '(:html-head-include-style nil :html-include-fixup-js nil))))
      ($s (string-search ($c "<div class=\"logo\">\n" markup "\n</div>") html))
      ($s (string-search ($c "<figure>\n" markup "\n</figure>") html)))))

(ert-deftest t--expand-image-links-markup ()
  "Do not reinterpret markup as an image path, even inside a subscript."
  (dolist (path '("a\\(x\\).svg" "a@@html:X@@.svg"
                  "a_{@@html:X@@}.svg" "a_{*bold*}.svg"))
    (let* ((link (format "[[https://example.org][file:%s]]" path))
           (html (org-export-string-as link 'w3ctr t)))
      ($n (string-search "<img " html))
      ($s (string-search "<p><a href=\"https://example.org\">file:" html))
      ($e! (org-export-string-as ($c "#+HTML_LOGO: " link "\n\nBody.") 'w3ctr)
           'org-w3ctr-error))))

(ert-deftest t--link-description-image-p ()
  "Tests for `org-w3ctr--link-description-image-p'."
  (let ((rules '(("file" . "\\.png\\'"))))
    (with-temp-buffer
      (org-mode)
      (insert "[[https://example.com][file:a.png]]\n"
              "[[https://example.com][file:a.txt]]\n")
      (let ((tree (org-element-parse-buffer)))
        (t--expand-image-links tree (list :html-inline-image-rules rules))
        (let ((links (org-element-map tree 'link #'identity nil nil 'link)))
          ($s (t--link-description-image-p (nth 0 links) rules))
          ;; Recheck the expanded PNG link with a rule that rejects it.
          ($n (t--link-description-image-p (nth 0 links)
                                           '(("file" . "\\.txt\\'"))))
          ($n (t--link-description-image-p (nth 1 links) rules)))))))

(ert-deftest t-inline-image-p ()
  "Tests for `org-w3ctr-inline-image-p'."
  (let* ((info '(:html-inline-image-rules (("file" . "\\.png\\'"))))
         (p (lambda (s) (t-inline-image-p (t-get-element s 'link) info))))
    ($s (funcall p "[[file:img.png]]"))
    ($s (funcall p "[[file:img.png][]]"))
    ($n (funcall p "[[file:img.png][ ]]"))
    ($n (funcall p "[[https://example.com][ ]]"))
    ($n (funcall p "[[https://example.com][  x  ]]"))
    ($n (funcall p "[[https://example.com][]]"))
    ;; Description = white space + exactly one image link.
    ($s (with-temp-buffer
          (org-mode)
          (insert "[[https://example.com][file:img.png]]")
          (let ((tree (org-element-parse-buffer)))
            (t--expand-image-links tree info)
            (let ((link (car (org-element-map tree 'link #'identity))))
              (apply #'org-element-set-contents link " " (org-element-contents link))
              (t-inline-image-p link info)))))))

(ert-deftest t-standalone-image-p ()
  "Tests for `org-w3ctr-standalone-image-p'."
  (let ((info '( :html-inline-images t
                 :html-inline-image-rules (("file" . "\\.png\\'")))))
    (with-temp-buffer
      (org-mode)
      (insert "[[file:a.png]]\n\ntext [[file:b.png]]\n\n"
              "[[https://example.com][file:c.png]]\n")
      (let* ((tree (t--expand-image-links (org-element-parse-buffer) info))
             (paragraphs (org-element-map tree 'paragraph #'identity))
             (outer-links (org-element-map tree 'link #'identity nil nil 'link))
             (inner (car (org-element-contents (nth 2 outer-links)))))
        ;; Both the paragraph and its sole link qualify.
        ($s (t-standalone-image-p (nth 0 paragraphs) info))
        ($s (t-standalone-image-p (nth 0 outer-links) info))
        ($n (t-standalone-image-p (nth 1 paragraphs) info))
        ($n (t-standalone-image-p (nth 1 outer-links) info))
        ;; Clickable image: paragraph and outer link qualify, inner does not.
        ($s (t-standalone-image-p (nth 2 paragraphs) info))
        ($s (t-standalone-image-p (nth 2 outer-links) info))
        ($n (t-standalone-image-p inner info))
        ;; PREDICATE receives the containing paragraph and gates the result.
        ($s (t-standalone-image-p (nth 0 outer-links) info
                                  (lambda (p) (eq p (nth 0 paragraphs)))))
        ($n (t-standalone-image-p (nth 0 outer-links) info #'ignore))
        ;; Disabled `:html-inline-images' turns standalone detection off.
        ($n (t-standalone-image-p (nth 0 paragraphs)
                                  (cons :html-inline-images (cons nil info))))
        ;; Non-paragraph/link elements return nil.
        ($n (t-standalone-image-p tree info))))))

;;;; Image attributes

(ert-deftest t--img-attr-names ()
  "Tests for `org-w3ctr--img-attr-names'."
  ;; Drift check: the routing list is pinned here.  Change it only with
  ;; the WHATWG source (img and obsolete sections) in hand.
  ($l t--img-attr-names
      '("alt" "srcset" "sizes" "crossorigin" "usemap" "ismap" "controls"
        "width" "height" "referrerpolicy" "decoding" "loading"
        "fetchpriority"
        "align" "border" "hspace" "vspace" "name" "longdesc" "lowsrc"
        "datasrc" "datafld"))
  ;; `src' is never routed to the <img>: the link owns the URL.
  ($n (member "src" t--img-attr-names)))

(ert-deftest t--split-img-attrs ()
  "Tests for `org-w3ctr--split-img-attrs'."
  ($l (t--split-img-attrs nil) '(nil . nil))
  ;; Every image name goes to the <img> half, alone.
  (dolist (name t--img-attr-names)
    ($l (t--split-img-attrs (list (cons name "v")))
        (cons (list (cons name "v")) nil)))
  ;; Global names stay on the <figure> half, alone.
  (dolist (name '("class" "id" "style" "title" "lang" "dir" "data-x"
                  "aria-label" "onclick"))
    ($l (t--split-img-attrs (list (cons name "v")))
        (cons nil (list (cons name "v")))))
  ;; Input order holds within each half; nil and t values pass through.
  ($l (t--split-img-attrs
       '(("class" . "a") ("width" . "48") ("ismap" . t)
         ("id" . "x") ("alt" . "y") ("loading" . nil)))
      '((("width" . "48") ("ismap" . t) ("alt" . "y") ("loading" . nil))
        . (("class" . "a") ("id" . "x")))))

(ert-deftest t--check-img-attrs ()
  "Tests for `org-w3ctr--check-img-attrs'."
  (let ((para (t-get-element "test" 'paragraph)))
    ;; Historical image names are kept, not rejected.
    ($l (t--check-img-attrs '(("alt" . "a") ("border" . "0")) para)
        '(("alt" . "a") ("border" . "0")))
    ($l (t--check-img-attrs nil para) nil))
  ;; `src' is rejected with its offending value and source line.
  (with-temp-buffer
    (insert "#+attr_html: :src b.png\n[[file:a.png]]")
    (let ((para (t-parse1 'paragraph)))
      ($e!l (t--check-img-attrs '(("src" . "b.png")) para)
            (list 'org-w3ctr-error
                  ($c "Image attribute :src (\"b.png\") is not allowed "
                      "at line 1; the link sets the image URL, "
                      "so write another link instead")))
      ;; A node from another buffer must not report a line here.
      (with-temp-buffer
        (insert "unrelated buffer content\nline 2\n")
        ($e!l (t--check-img-attrs '(("src" . "b.png")) para)
              (list 'org-w3ctr-error
                    ($c "Image attribute :src (\"b.png\") is not allowed; "
                        "the link sets the image URL, "
                        "so write another link instead")))))))

(ert-deftest t--standalone-img-attrs ()
  "Tests for `org-w3ctr--standalone-img-attrs'."
  ($l (t--standalone-img-attrs
       (t-get-element
        "#+attr_html: :alt Tile :width 48 :class foo\n[[./1.png]]"
        'paragraph))
      '((("alt" . "Tile") ("width" . "48")) . (("class" . "foo"))))
  ($l (t--standalone-img-attrs
       (t-get-element
        "#+attr__: [foo] (alt \"Tile\") ismap\n[[./1.png]]"
        'paragraph))
      '((("alt" . "Tile") ("ismap" . t)) . (("class" . "foo"))))
  ($e! (t--standalone-img-attrs
        (t-get-element "#+attr_html: :src b.png\n[[./1.png]]" 'paragraph))
       'org-w3ctr-error))

;;;; Default CSS export.

(ert-deftest t-style-file-custom-set ()
  "Tests for `org-w3ctr-style-file' custom setter."
  (let ((setter (get 't-style-file 'custom-set))
        (orig t-style-file)
        (orig-cache t--style-cache))
    (unwind-protect
        (progn
          (setq t--style-cache "cached")
          (funcall setter 't-style-file nil)
          ($n t-style-file)
          ($n t--style-cache)
          (setq t--style-cache "cached")
          (funcall setter 't-style-file orig)
          ($l t-style-file orig)
          ($n t--style-cache)
          ;; Reject bad paths before changing the option or its cache.
          (let ((cached (cons orig "<style>cached</style>"))
                (missing (expand-file-name "no-such-style.css" t--dir)))
            (setq t--style-cache cached)
            ($e! (funcall setter 't-style-file "relative/style.css"))
            ($e! (funcall setter 't-style-file 42))
            ($l t-style-file orig)
            ($q t--style-cache cached)
            ;; The file system is checked when exporting, not when setting.
            (funcall setter 't-style-file missing)
            ($l t-style-file missing)
            ($n t--style-cache)
            (funcall setter 't-style-file orig)
            ($l t-style-file orig)
            ($n t--style-cache)))
      (setq t-style-file orig
            t--style-cache orig-cache))))

(ert-deftest t--load-css ()
  "Tests for `org-w3ctr--load-css'."
  (let ((t-style nil) (t-style-file nil) (t--style-cache nil))
    ($q (t--load-css nil) nil))
  (let ((t-style "123") (t--style-cache nil))
    ($l (t--load-css nil) "123"))
  (let ((t-style "")
        (t-style-file nil)
        (t--style-cache nil))
    ($l (t--load-css nil) nil))
  (let ((t-style "    \t")
        (t-style-file nil)
        (t--style-cache nil))
    ($l (t--load-css nil) nil))
  ;; user CSS takes precedence over the cache
  (let ((t-style "user") (t--style-cache (cons t-style-file "cached")))
    ($l (t--load-css nil) "user"))
  ;; nil style file ignores a stale cache
  (let ((t-style nil) (t-style-file nil)
        (t--style-cache (cons "/old.css" "<style>old</style>")))
    ($q (t--load-css nil) nil))
  ;; a matching cache entry is returned without touching `org-w3ctr--load-file'
  (let ((t-style nil)
        (t--style-cache (cons t-style-file "<style>cached</style>")))
    ($l (t--load-css nil) "<style>cached</style>"))
  ;; a mismatched cache entry reloads the current style file
  (cl-letf (((symbol-function 't--load-file) #'identity)
            (t-style "")
            (t--style-cache (cons "/other.css" "<style>old</style>")))
    (let ((expected (format "<style>\n%s\n</style>\n" t-style-file)))
      ($l (t--load-css nil) expected)
      ($l t--style-cache (cons t-style-file expected)))))

(ert-deftest t--load-css-absolute-path ()
  "Reject relative CSS paths before reading a file or reusing cached CSS."
  (let ((default-directory t--dir)
        (t-style " ")
        (t-style-file "assets/style.css"))
    (dolist (cache (list nil (cons t-style-file "<style>stale</style>")))
      (let ((t--style-cache cache))
        (let ((msg (cadr ($e! (t--load-css nil) 'org-w3ctr-error))))
          ($s (string-search "absolute" msg))
          ($s (string-search t-style-file msg)))
        ($q t--style-cache cache)))
    ;; An unused fallback must not block an explicit style.
    (let ((t-style "<style>body { color: red }</style>"))
      ($l (t--load-css nil) t-style))))

(ert-deftest t--load-css-expanded-path ()
  "Cache equivalent paths together and distinguish Windows drive roots."
  (let* ((windows (eq system-type 'windows-nt))
         (default-directory (if windows "c:/" "/"))
         (t-style nil)
         (t-style-file "/assets/./style.css")
         (t--style-cache nil)
         (reads nil))
    (cl-letf (((symbol-function 't--load-file)
               (lambda (file) (push file reads) file)))
      (let* ((file (if windows "c:/assets/style.css" "/assets/style.css"))
             (css (format "<style>\n%s\n</style>\n" file)))
        ($l (t--load-css nil) css)
        (let ((t-style-file file))
          ($l (t--load-css nil) css))
        ($l reads (list file))
        (when windows
          ;; The same drive-less absolute path now denotes another file.
          (let ((default-directory "d:/"))
            ($l (t--load-css nil) "<style>\nd:/assets/style.css\n</style>\n")
            ($l reads (list "d:/assets/style.css" file))))))))

(ert-deftest t--load-css-non-string-style ()
  "Reject a non-nil, non-string style before using the fallback file."
  (let ((t-style 42)
        (t-style-file (expand-file-name "assets/style.css" t--dir))
        (t--style-cache nil))
    ($e!l (t--load-css nil)
          '(org-w3ctr-error "Invalid org-w3ctr-style: 42"))))

(ert-deftest t-clear-css ()
  "Tests for `org-w3ctr-clear-css'."
  (let ((t--style-cache (cons "/a.css" "<style>x</style>")))
    (t-clear-css)
    ($q t--style-cache nil)))

;;;; JSON-RPC

(ert-deftest t--jrpc-make ()
  "Tests for `org-w3ctr--jrpc-make'."
  (let ((client (t--jrpc-make "test" '("true") nil '(test-method))))
    ($s (functionp client))
    ($l (t--jrpc--name client) "test")
    ($n (t--jrpc--conn client))
    ($n (t--jrpc--cache client))
    ($l (t--jrpc--timeout client) 10.0)
    ($l (t--jrpc--command client) '("true"))
    ($l (t--jrpc--methods client) '(test-method))
    ;; callable directly as documented: (METHOD PARAMS &optional TIMEOUT)
    (let (sent)
      (cl-letf (((symbol-function 'jsonrpc-request)
                 (lambda (&rest args) (setq sent args) "RESULT")))
        ($l (funcall client 'test-method '(:fragment "x")) "RESULT")
        ;; the conn slot is forwarded as is
        ($l sent '(nil test-method (:fragment "x") :timeout 10.0))
        ($l (funcall client 'test-method '(:fragment "x") 3) "RESULT")
        ($l sent '(nil test-method (:fragment "x") :timeout 3)))))
  ;; the TIMEOUT argument seeds the slot
  ($l (t--jrpc--timeout (t--jrpc-make "x" '("true") 3.5)) 3.5))

(ert-deftest t--jrpc-connect ()
  "Tests for `org-w3ctr--jrpc-connect'."
  ;; The `:process' factory's wiring is checked on a real connection,
  ;; with `make-process' replaced by a pipe process, so no child is
  ;; spawned: the factory must hand jsonrpc's `*NAME stderr*' buffer
  ;; to `make-process' as :stderr, under the exact name the coupling
  ;; needs.  The subprocess test in jstools/test/rpc.test.js checks
  ;; that the helper sends console diagnostics to stderr.
  (let* ((name "ox-w3ctr-test-jrpc")
         (command (list "some-server" "--arg"))
         (args nil)
         (stderr-name nil)
         (pipe-buffer nil)
         (conn nil)
         (proc nil))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'make-process)
                     (lambda (&rest a)
                       (setq args a
                             stderr-name
                             (let ((b (plist-get a :stderr)))
                               (and (bufferp b) (buffer-name b))))
                       (let ((p (make-pipe-process :name name :noquery t)))
                         ;; record proc immediately so unwind-protect cleans
                         ;; it up even if `make-instance' signals before
                         ;; returning
                         (setq proc p
                               pipe-buffer (process-buffer p))
                         p))))
            (setq conn (t--jrpc-connect name command)))
          (setq proc (jsonrpc--process conn))
          ($s (cl-typep conn 'jsonrpc-process-connection))
          ($s (process-live-p proc))
          ;; The factory passes the argv on ...
          ($l (plist-get args :command) command)
          ($q (plist-get args :connection-type) 'pipe)
          ($q (plist-get args :name) name)
          ($q (plist-get args :noquery) t)
          ($l (plist-get args :coding) 'binary)
          ;; ... and hands over jsonrpc's stderr buffer as :stderr,
          ;; under the exact name the coupling needs -- the "bad
          ;; coupling" jsonrpc.el flags with a FIXME.  jsonrpc renames
          ;; the buffer right after the factory returns, so the name is
          ;; recorded inside the stub.
          ($l stderr-name (format "*%s stderr*" name))
          ($q (plist-get args :stderr) (jsonrpc-stderr-buffer conn)))
      (when (process-live-p proc) (delete-process proc))
      (dolist (b (list (and conn (jsonrpc-stderr-buffer conn))
                       (and proc (process-buffer proc))
                       pipe-buffer
                       (get-buffer (format "*%s events*" name))
                       (get-buffer (format "*%s stderr*" name))
                       (get-buffer (format " *%s stderr*" name))
                       (get-buffer (format " *%s output*" name))))
        (when (buffer-live-p b) (kill-buffer b)))))
  ;; If jsonrpc ever stops creating `*NAME stderr*' before invoking
  ;; `:process', fail loudly instead of merging stderr into stdout.
  (unwind-protect
      (cl-letf (((symbol-function 'get-buffer) (lambda (_) nil))
                ((symbol-function 'make-process)
                 (lambda (&rest _) (error "unexpected make-process"))))
        ($e!l (t--jrpc-connect "ox-w3ctr-no-stderr" '("some-server"))
              '(org-w3ctr-error
                "Missing jsonrpc stderr buffer for ox-w3ctr-no-stderr")))
    (dolist (b '("*ox-w3ctr-no-stderr stderr*"
                 " *ox-w3ctr-no-stderr stderr*"
                 "*ox-w3ctr-no-stderr events*"))
      (when (get-buffer b) (kill-buffer b)))))

(ert-deftest t--jrpc-connect-start-failure ()
  "A failed launch releases its stderr pipe and preserves existing buffers."
  (dolist (collision '(nil t))
    (let* ((name (make-temp-name "ox-w3ctr-test-launch-"))
           (stderr-name (format "*%s stderr*" name))
           (events-name (format "*%s events*" name))
           (existing (and collision (generate-new-buffer stderr-name)))
           (failure (list 'file-error "Cannot start server"))
           stderr pipe)
      (unwind-protect
          (cl-letf (((symbol-function 'make-process)
                     (lambda (&rest args)
                       ;; Simulate failure after Emacs opens the stderr pipe.
                       (setq stderr (plist-get args :stderr)
                             pipe (make-pipe-process :name name :buffer stderr
                                                     :noquery t))
                       (signal failure))))
            (dotimes (_ 2)
              ($q ($e! (t--jrpc-connect name '("server")) 'file-error) failure)
              ($s (processp pipe))
              ($nq stderr existing)
              ($n (process-live-p pipe))
              ($n (buffer-live-p stderr))
              ($q (get-buffer stderr-name) existing)
              ($n (get-buffer events-name))))
        (when (process-live-p pipe) (delete-process pipe))
        (dolist (b (list stderr existing (get-buffer (concat stderr-name "<2>"))
                         (get-buffer events-name)))
          (when (buffer-live-p b) (kill-buffer b)))))))

(ert-deftest t--jrpc-shutdown ()
  "Tests for `org-w3ctr--jrpc-shutdown'."
  ;; Even if the pipe closes before EOF, jsonrpc still owns cleanup.
  (dolist (status '(live closed dead))
    (let ((client (t--jrpc-make "test" '("true"))) steps)
      (setf (t--jrpc--conn client) 'conn
            (t--jrpc--cache client) '(:ready t))
      (cl-letf (((symbol-function 'jsonrpc-running-p)
                 (lambda (_) (not (eq status 'dead))))
                ((symbol-function 'jsonrpc--process) (lambda (_) 'proc))
                ((symbol-function 'process-send-eof)
                 (lambda (proc)
                   (push (list 'eof proc) steps)
                   (when (eq status 'closed) (error "Broken pipe"))))
                ((symbol-function 'jsonrpc-shutdown)
                 (lambda (&rest args) (push args steps))))
        ($n (t--jrpc-shutdown client))
        ($l (nreverse steps) (if (eq status 'dead) '((conn t))
                               '((eof proc) (conn t))))
        ($n (t--jrpc--cache client))
        ($n (t--jrpc--conn client)))))
  ;; no connection: nothing is shut down
  (let ((client (t--jrpc-make "test" '("true")))
        (calls 0))
    (cl-letf (((symbol-function 'jsonrpc-shutdown)
               (lambda (&rest _) (setq calls (1+ calls)))))
      (t--jrpc-shutdown client)
      ($l calls 0)
      ($n (t--jrpc--cache client))
      ($n (t--jrpc--conn client))))
  ;; a failing shutdown is swallowed and the slot is still cleared
  (let ((client (t--jrpc-make "test" '("true"))))
    (setf (t--jrpc--conn client) 'conn
          (t--jrpc--cache client) '(:ready t))
    (cl-letf (((symbol-function 'jsonrpc-running-p) #'ignore)
              ((symbol-function 'jsonrpc-shutdown)
               (lambda (&rest _) (error "boom"))))
      (t--jrpc-shutdown client)
      ($n (t--jrpc--cache client))
      ($n (t--jrpc--conn client)))))

(ert-deftest t--jrpc-ensure ()
  "Tests for `org-w3ctr--jrpc-ensure'."
  ;; a live connection is reused, nothing is started
  (let ((client (t--jrpc-make "test" '("true")))
        (connects 0))
    (setf (t--jrpc--conn client) 'live)
    (cl-letf (((symbol-function 'jsonrpc-running-p) (lambda (_conn) t))
              ((symbol-function 't--jrpc-connect)
               (lambda (&rest _) (setq connects (1+ connects)) 'fresh)))
      ($q (t--jrpc-ensure client) 'live)
      ($l connects 0)))
  ;; a dead one is shut down and replaced once
  (let ((client (t--jrpc-make "test" '("true")))
        (connects 0)
        shut)
    (setf (t--jrpc--conn client) 'dead)
    (cl-letf (((symbol-function 'jsonrpc-running-p) (lambda (_conn) nil))
              ((symbol-function 'jsonrpc-shutdown)
               (lambda (_conn &rest _) (setq shut t)))
              ((symbol-function 't--jrpc-connect)
               (lambda (name command)
                 (setq connects (1+ connects))
                 (list name command))))
      ($l (t--jrpc-ensure client) '("test" ("true")))
      ($s shut)
      ($l connects 1)
      ($l (t--jrpc--conn client) '("test" ("true")))))
  ;; an absent connection is built once, without consulting its liveness
  (let ((client (t--jrpc-make "test" '("true")))
        (connects 0))
    (cl-letf (((symbol-function 'jsonrpc-running-p)
               (lambda (&rest _) (error "should not run")))
              ((symbol-function 't--jrpc-connect)
               (lambda (name command)
                 (setq connects (1+ connects))
                 (list name command))))
      ($l (t--jrpc-ensure client) '("test" ("true")))
      ($l connects 1)
      ($l (t--jrpc--conn client) '("test" ("true"))))))

(ert-deftest t--jcall ()
  "Tests for `org-w3ctr--jcall'."
  (let ((client (t--jrpc-make "test" '("true") nil '(test-method))) sent)
    (setf (t--jrpc--conn client) 'conn)
    (cl-letf (((symbol-function 'jsonrpc-running-p) (lambda (_conn) t))
              ((symbol-function 'jsonrpc-request)
               (lambda (conn method params &rest args)
                 (setq sent (list conn method params args))
                 "RESULT")))
      ;; a method in the table is forwarded with the default timeout
      ($l (t--jcall client 'test-method '(:fragment "x")) "RESULT")
      ($l sent '(conn test-method (:fragment "x") (:timeout 10.0)))
      ;; the TIMEOUT argument overrides the slot
      (setq sent nil)
      (t--jcall client 'test-method '(:fragment "x") 3)
      ($l sent '(conn test-method (:fragment "x") (:timeout 3)))
      ;; a method outside the table signals and sends nothing
      (setq sent nil)
      ($e!l (t--jcall client 'other-method '(:fragment "x"))
            '(org-w3ctr-error "Unknown RPC method for test: other-method"))
      ($n sent)))
  ;; a nil METHODS accepts any method
  (let ((client (t--jrpc-make "test" '("true"))) sent)
    (setf (t--jrpc--conn client) 'conn)
    (cl-letf (((symbol-function 'jsonrpc-running-p) (lambda (_conn) t))
              ((symbol-function 'jsonrpc-request)
               (lambda (&rest args) (setq sent args) "RESULT")))
      ($l (t--jcall client 'anything '(:x 1)) "RESULT")
      ($l sent '(conn anything (:x 1) :timeout 10.0))))
  ;; an unknown method is rejected before launching a server
  (let ((client (t--jrpc-make "test" '("true") nil '(test-method))))
    (cl-letf (((symbol-function 't--jrpc-connect)
               (lambda (&rest _) (error "unexpected connect"))))
      ($e!l (t--jcall client 'other-method '(:fragment "x"))
            '(org-w3ctr-error "Unknown RPC method for test: other-method"))))
  ;; the connection is built before the call when it is not there
  (let ((client (t--jrpc-make "test" '("true") nil '(test-method))) sent)
    (cl-letf (((symbol-function 'jsonrpc-running-p) (lambda (_conn) nil))
              ((symbol-function 'jsonrpc-shutdown) (lambda (&rest _) nil))
              ((symbol-function 't--jrpc-connect) (lambda (_n _c) 'fresh))
              ((symbol-function 'jsonrpc-request)
               (lambda (conn method params &rest args)
                 (setq sent (list conn method params args))
                 "RESULT")))
      ($l (t--jcall client 'test-method '(:fragment "x")) "RESULT")
      ($l sent '(fresh test-method (:fragment "x") (:timeout 10.0)))))
  ;; remote errors and timeouts propagate as `jsonrpc-error' unchanged
  (let ((client (t--jrpc-make "test" '("true") nil '(test-method))))
    (setf (t--jrpc--conn client) 'conn)
    (cl-letf (((symbol-function 'jsonrpc-running-p) (lambda (_conn) t))
              ((symbol-function 'jsonrpc-request)
               (lambda (&rest _)
                 (signal 'jsonrpc-error
                         '("timeout" (jsonrpc-error-code . -32000))))))
      ($e!l (t--jcall client 'test-method '(:fragment "x"))
            '(jsonrpc-error "timeout" (jsonrpc-error-code . -32000))))))

(ert-deftest t--jstools-methods-drift ()
  "Static check: exposed jstools methods match jstools/index.js.
Every method in `org-w3ctr--jstools-methods' must have a matching
uncommented `server.addMethod' call in jstools/index.js, and vice
versa (excluding the test-only `echo' and `add' methods)."
  (let ((file (file-name-concat t--dir "jstools/index.js"))
        (re "^[ \t]*server\\.addMethod([ \t]*['\"]\\([^'\"]+\\)['\"]")
        (test-only '(echo add)))
    (skip-unless (file-readable-p file))
    (let* ((source (with-temp-buffer
                     (insert-file-contents file)
                     (buffer-string)))
           (implemented
            (let ((i 0) names)
              (while (string-match re source i)
                (push (intern (match-string 1 source)) names)
                (setq i (match-end 0)))
              (nreverse names)))
           (prod (seq-remove (lambda (m) (memq m test-only)) implemented)))
      ($s implemented)
      (dolist (method t--jstools-methods)
        ($s (memq method implemented)))
      (dolist (method prod)
        ($s (memq method t--jstools-methods))))))

(ert-deftest t--jstools ()
  "Tests for `org-w3ctr--jstools'."
  ($l (t--jrpc--name t--jstools) "ox-w3ctr-jstools")
  ($l (t--jrpc--methods t--jstools) t--jstools-methods)
  ($l (t--jrpc--timeout t--jstools) 10.0)
  ($l (car (t--jrpc--command t--jstools)) "node")
  ($l (cadr (t--jrpc--command t--jstools))
      (file-name-concat t--dir "jstools" "index.js"))
  ($l (cddr (t--jrpc--command t--jstools)) '("--timeout" "30000")))

(ert-deftest t--jstools-available-p ()
  "Tests for `org-w3ctr--jstools-available-p'."
  (let* ((tmp (make-temp-file "ox-w3ctr-jstools" t))
         (script (file-name-concat tmp "index.js"))
         (modules (file-name-concat tmp "node_modules"))
         (mathjax (file-name-concat modules "mathjax"))
         (shiki (file-name-concat modules "shiki"))
         (t--jstools (t--jrpc-make "test-available" (list "node" script))))
    (unwind-protect
        (cl-letf (((symbol-function 'executable-find)
                   (lambda (name &rest _) (and (equal name "node") "node")))
                  ((symbol-function 'jsonrpc-running-p)
                   (lambda (conn) (and (eq conn 'live) '(run)))))
          (write-region "" nil script nil 'silent)
          ($n (t--jstools-available-p))
          (make-directory modules)
          ($q (t--jstools-available-p) t)
          ($n (t--jstools-available-p "mathjax"))
          (make-directory mathjax)
          ($q (t--jstools-available-p "mathjax") t)
          ;; A live helper needs no executable lookup, but it may have
          ;; only one of the two engines installed.
          (setf (t--jrpc--conn t--jstools) 'live)
          (cl-letf (((symbol-function 'executable-find)
                     (lambda (&rest _) (ert-fail "Unnecessary executable lookup"))))
            ($q (t--jstools-available-p) t)
            ($q (t--jstools-available-p "mathjax") t)
            ($n (t--jstools-available-p "shiki"))
            (delete-directory mathjax)
            (make-directory shiki)
            ($n (t--jstools-available-p "mathjax"))
            ($q (t--jstools-available-p "shiki") t))
          ;; A dead connection needs all startup conditions again.
          (setf (t--jrpc--conn t--jstools) 'dead)
          ($q (t--jstools-available-p) t)
          ($q (t--jstools-available-p "shiki") t)
          (cl-letf (((symbol-function 'executable-find) #'ignore))
            ($n (t--jstools-available-p))
            ($n (t--jstools-available-p "shiki")))
          (delete-file script)
          ($n (t--jstools-available-p))
          ($n (t--jstools-available-p "shiki")))
      (delete-directory tmp t))))

(ert-deftest t-show-jstools-events ()
  "Tests for `org-w3ctr-show-jstools-events'."
  (let* ((t--jstools (t--jrpc-make "test-events" nil))
         (conn (make-instance 'jsonrpc-connection :name "ox-w3ctr-test-events"))
         (log (jsonrpc-events-buffer conn)))
    (unwind-protect
        (save-window-excursion
          (cl-letf (((symbol-function 't--jrpc-connect)
                     (lambda (&rest _) (ert-fail "Viewing started a helper")))
                    ((symbol-function 'jsonrpc-running-p) #'ignore))
            ($e! (t-show-jstools-events) 'user-error)
            ;; An idle exit leaves the last connection's log readable.
            (setf (t--jrpc--conn t--jstools) conn)
            (t-show-jstools-events)
            ($q (current-buffer) log)
            ($q (t--jrpc--conn t--jstools) conn)))
      (kill-buffer log))))

(ert-deftest t-launch-jstools ()
  "Tests for `org-w3ctr-launch-jstools'."
  ;; Only the wiring is checked (a smoke test): the command shuts down
  ;; and re-ensures the jstools client in order.
  (let (steps)
    (cl-letf (((symbol-function 't--jrpc-shutdown)
               (lambda (client) (push (cons 'shutdown client) steps) nil))
              ((symbol-function 't--jrpc-ensure)
               (lambda (client) (push (cons 'ensure client) steps) 'new)))
      (t-launch-jstools)
      ($l (nreverse steps)
          (list (cons 'shutdown t--jstools)
                (cons 'ensure t--jstools))))))

;;; Greater elements

;;;; Center Block

(ert-deftest t-center-block ()
  "Tests for `org-w3ctr-center-block'."
  (t-check-element-values
   #'t-center-block
   '(;; default: centering style
     ("#+begin_center\n#+end_center"
      "<div style=\"text-align:center;\"></div>")
     ("#+begin_center\n123\n#+end_center"
      "<div style=\"text-align:center;\">\n<p>123</p>\n</div>")
     ;; attr__ or attr_html: generic div, no centering
     ("#+attr__: [my-class]\n#+begin_center\nhello\n#+end_center"
      "<div class=\"my-class\">\n<p>hello</p>\n</div>")
     ("#+attr_html: :class foo\n#+begin_center\nhello\n#+end_center"
      "<div class=\"foo\">\n<p>hello</p>\n</div>")
     ;; presence alone (even empty) drops centering
     ("#+attr__:\n#+begin_center\nhello\n#+end_center"
      "<div>\n<p>hello</p>\n</div>")
     ("#+attr_html:\n#+begin_center\nhello\n#+end_center"
      "<div>\n<p>hello</p>\n</div>")
     ;; empty contents and user attrs compose: a bare <div>
     ("#+attr__:\n#+begin_center\n#+end_center"
      "<div></div>")
     ;; an explicit id is an attribute too: kept, centering dropped
     ("#+attr__: (id custom)\n#+begin_center\nhello\n#+end_center"
      "<div id=\"custom\">\n<p>hello</p>\n</div>")
     ;; captions are dropped
     ("#+caption: A centered block\n#+begin_center\nhello\n#+end_center"
      "<div style=\"text-align:center;\">\n<p>hello</p>\n</div>")))
  ;; #+name: without attr__ keeps centering; with attr__ keeps id and
  ;; drops centering.  This batch exports body-only (the first ran a
  ;; full export), so both export paths are exercised.
  (t-check-element-values
   #'t-center-block
   '(("#+name: my-block\n#+begin_center\nhello\n#+end_center"
      "<div id=\"my-block\" style=\"text-align:center;\">\n<p>hello</p>\n</div>")
     ("#+name: my-block\n#+attr__: [box]\n#+begin_center\nhello\n#+end_center"
      "<div id=\"my-block\" class=\"box\">\n<p>hello</p>\n</div>"))
   t)
  ;; Invalid attributes propagate `org-w3ctr-error' out of the export.
  ($e! (org-export-string-as
        "#+attr__: (id \"a b\")\n#+begin_center\nx\n#+end_center" 'w3ctr t)
       'org-w3ctr-error))

;;;; Drawer

(ert-deftest t-drawer ()
  "Tests for `org-w3ctr-drawer'."
  (t-check-element-values
   #'t-drawer
   '((":hello:\n:end:"
      "<details><summary>hello</summary></details>")
     ("#+caption: what can i say\n:test:\n:end:"
      "<details><summary>what can i say</summary></details>")
     ;; caption markup is exported, not escaped
     ("#+caption: *bold* text\n:test:\n:end:"
      "<details><summary><b>bold</b> text</summary></details>")
     ("#+name: id\n#+attr__: [example]\n:h:\n:end:"
      "<details id=\"id\" class=\"example\"><summary>h</summary></details>")
     ("#+attr__: (open)\n:h:\n:end:"
      "<details open><summary>h</summary></details>")
     ;; attr_html is honoured like attr__
     ("#+attr_html: :class foo\n:test:\n:end:"
      "<details class=\"foo\"><summary>test</summary></details>")
     (":try-this:\n=int a = 1;=\n:end:"
      "<details><summary>try-this</summary>\n<p><code>\
int a = 1;</code></p>\n</details>")
     ("#+CAPTION:\n:test:\n:end:"
      "<details><summary>test</summary></details>")
     ("#+caption: \n:test:\n:end:"
      "<details><summary>test</summary></details>")
     ("#+caption:         \t\n:test:\n:end:"
      "<details><summary>test</summary></details>")))
  ;; Supply the name directly to exercise text escaping at the HTML boundary.
  (let ((drawer (t-get-element ":test:\nx\n:end:" 'drawer)))
    (org-element-put-property drawer :drawer-name "A & <B>")
    ($l (t-drawer drawer nil nil)
        "<details><summary>A &amp; &lt;B&gt;</summary></details>")))

;;;; Dynamic Block

(ert-deftest t-dynamic-block ()
  "Tests for `org-w3ctr-dynamic-block'."
  (t-check-element-values
   #'t-dynamic-block
   '(("#+begin: hello\n123\n#+end:" "<p>123</p>\n")
     ("#+begin: nothing\n#+end:" "")
     ;; Pass-through: user attributes and names are ignored alike.
     ("#+attr__: [foo]\n#+begin: hello\n123\n#+end:" "<p>123</p>\n")
     ("#+name: nm\n#+begin: hello\n123\n#+end:" "<p>123</p>\n"))))

;;;; Footnote

(ert-deftest t--footnote-named-label ()
  "Tests for `org-w3ctr--footnote-named-label'."
  ($l (t--footnote-named-label "name") "name")
  ($l (t--footnote-named-label "1a") "1a")
  ($n (t--footnote-named-label "42"))
  ($n (t--footnote-named-label ""))
  ($n (t--footnote-named-label nil)))

(ert-deftest t--footnote-id ()
  "Tests for `org-w3ctr--footnote-id'."
  ($l (t--footnote-id "name") "fn-name")
  ($l (t--footnote-id 3) "fn-3"))

(ert-deftest t--footnote-wrap ()
  "Tests for `org-w3ctr--footnote-wrap'."
  ($l (t--footnote-wrap "1" '(:html-footnote-wrapper ("[" . "]"))) "[1]")
  ($l (t--footnote-wrap 2 '(:html-footnote-wrapper ("[" . "]"))) "[2]")
  ($l (t--footnote-wrap "a" '(:html-footnote-wrapper ("<sup>" . "</sup>")))
      "<sup>a</sup>")
  ($l (t--footnote-wrap "1" '(:html-footnote-wrapper ("" . ""))) "1")
  ;; Literal percent signs are not interpreted as format directives.
  ($l (t--footnote-wrap "1" '(:html-footnote-wrapper ("%" . "%s"))) "%1%s")
  ;; Malformed wrappers signal `org-w3ctr-error'.
  (dolist (bad '(nil "[%s]" ("[") ("[" . 1) (1 . "]") ("[" "]")))
    ($e! (t--footnote-wrap "1" (list :html-footnote-wrapper bad))
         'org-w3ctr-error)))

(ert-deftest t-footnote-reference ()
  "Tests for `org-w3ctr-footnote-reference'."
  ;; A named reference with an empty separator needs neither tree lookup.
  (let ((ref (t-get-element "A[fn:note]." 'footnote-reference))
        (info '(:html-footnote-wrapper ("[" . "]") :html-footnote-separator "")))
    (cl-letf (((symbol-function 'org-export-get-footnote-number)
               (lambda (&rest _) (ert-fail "Unexpected footnote number lookup")))
              ((symbol-function 'org-export-get-previous-element)
               (lambda (&rest _) (ert-fail "Unexpected previous element lookup"))))
      ($l (t-footnote-reference ref nil info)
          "[<a href=\"#fn-note\">note</a>]")))
  (t-check-element-values
   #'t-footnote-reference
   '(("A[fn:1].\n\n[fn:1] The definition." "[<a href=\"#fn-1\">1</a>]")
     ("A[fn:name].\n\n[fn:name] The definition."
      "[<a href=\"#fn-name\">name</a>]")
     ("A[fn::text]." "[<a href=\"#fn-1\">1</a>]")
     ;; Non-consecutive footnotes get no separator.
     ("A[fn:1] B[fn:2].\n\n[fn:1] one.\n\n[fn:2] two."
      "[<a href=\"#fn-2\">2</a>]" "[<a href=\"#fn-1\">1</a>]")
     ;; No separator by default (values are in reverse
     ;; call order, as in the other `org-w3ctr-check-element-values' tests).
     ("A[fn:1][fn:2].\n\n[fn:1] one.\n\n[fn:2] two."
      "[<a href=\"#fn-2\">2</a>]" "[<a href=\"#fn-1\">1</a>]")
     ;; Repeated reference reuses the same number and anchor.
     ("A[fn:1] B[fn:1].\n\n[fn:1] one."
      "[<a href=\"#fn-1\">1</a>]" "[<a href=\"#fn-1\">1</a>]")
     ;; Anonymous footnote before [fn:1] renumbers [fn:1] to 2.
     ("A[fn::anon] B[fn:1].\n\n[fn:1] named-num."
      "[<a href=\"#fn-2\">2</a>]" "[<a href=\"#fn-1\">1</a>]"))
   t '(:with-latex verbatim))
  ;; a custom reference wrapper is read from INFO
  (t-check-element-values
   #'t-footnote-reference
   '(("A[fn:1].\n\n[fn:1] one."
      "<sup><a href=\"#fn-1\">1</a></sup>"))
   t '(:with-latex verbatim :html-footnote-wrapper ("<sup>" . "</sup>")))
  ;; Org appends source whitespace after transcoding each reference.
  (let ((html (org-export-string-as
               "A[fn::one][fn::two] [fn::three], [fn::four]." 'w3ctr t
               '(:html-footnote-separator " | "))))
    ($s (string-search
         ($c "<p>A[<a href=\"#fn-1\">1</a>] | [<a href=\"#fn-2\">2</a>] "
             "[<a href=\"#fn-3\">3</a>], [<a href=\"#fn-4\">4</a>].</p>")
         html))))

(ert-deftest t-footnote-reference-fragment ()
  "Encode repeated footnote fragments once and keep the label and ID literal."
  (let ((html (org-export-string-as
               "A[fn:中文%41] B[fn:中文%41].\n\n[fn:中文%41] Note."
               'w3ctr t '(:html-footnote-wrapper ("[" . "]"))))
        (ref "[<a href=\"#fn-%E4%B8%AD%E6%96%87%2541\">中文%41</a>]"))
    ($s (string-search ($c "A" ref " B" ref) html))
    ($s (string-search "<dt id=\"fn-中文%41\">[中文%41]</dt>" html))))

(ert-deftest t--footnote-definition ()
  "Tests for `org-w3ctr--footnote-definition'."
  (cl-letf (((symbol-function 'org-export-data)
             (lambda (data _info)
               (if (stringp data) data
                 (let ((text (string-trim-right
                              (org-element-interpret-data data))))
                   (format "<p>%s</p>" text))))))
    (cl-flet ((p (s) (t-get-element s 'paragraph)))
      (let ((info (list :html-footnote-wrapper '("[" . "]"))))
        ;; Numbered footnote with paragraph
        ($l (t--footnote-definition (list 1 nil (p "The definition.")) info)
            ($c "<dt id=\"fn-1\">[1]</dt>\n"
                "<dd>\n<p>The definition.</p>\n</dd>"))
        ;; Named footnote with paragraph
        ($l (t--footnote-definition (list 1 "name" (p "The definition.")) info)
            ($c "<dt id=\"fn-name\">[name]</dt>\n"
                "<dd>\n<p>The definition.</p>\n</dd>"))
        ;; Purely numeric label uses number
        ($l (t--footnote-definition (list 3 "1" (p "Text.")) info)
            ($c "<dt id=\"fn-3\">[3]</dt>\n"
                "<dd>\n<p>Text.</p>\n</dd>"))
        ;; Inline definition (no paragraph wrapper, just string)
        ($l (t--footnote-definition (list 1 "name" "text")
                                    (list :html-footnote-wrapper '("[" . "]")))
            ($c "<dt id=\"fn-name\">[name]</dt>\n"
                "<dd>\ntext\n</dd>"))
        ;; Whitespace trimming on string
        ($l (t--footnote-definition (list 1 nil "\n  text  \n")
                                    (list :html-footnote-wrapper '("[" . "]")))
            ($c "<dt id=\"fn-1\">[1]</dt>\n"
                "<dd>\ntext\n</dd>"))
        ;; Custom footnote wrapper
        ($l (t--footnote-definition
             (list 1 nil "text")
             (list :html-footnote-wrapper '("<sup>" . "</sup>")))
            ($c "<dt id=\"fn-1\"><sup>1</sup></dt>\n"
                "<dd>\ntext\n</dd>"))))))

(ert-deftest t--footnote-definitions-per-export ()
  "Math, component assets and the footnote section share one collection."
  (let ((collect (symbol-function 'org-export-collect-footnote-definitions))
        (options '( :with-latex mathml-by-mathjax
                    :html-special-block-alist (("x-note" :css "note.css"))))
        (calls 0))
    (cl-letf (((symbol-function 'org-export-collect-footnote-definitions)
               (lambda (&rest args)
                 (setq calls (1+ calls))
                 (apply collect args)))
              ((symbol-function 't--render-math-document)
               (lambda (entries _mode _info)
                 (make-vector (length entries) "<math></math>"))))
      (let ((html (org-export-string-as
                   "Math \\(x\\)[fn:n].\n\n[fn:n] Note.\n\n#+begin_x-note\nN\n#+end_x-note"
                   'w3ctr nil options)))
        ($s (string-search "id=\"fn-n\"" html))
        ($s (string-search "href=\"note.css\"" html))
        ($l calls 1))
      (let ((html (org-export-string-as "Math \\(y\\)." 'w3ctr nil options)))
        ($n (string-search "id=\"references\"" html))
        ($n (string-search "href=\"note.css\"" html))
        ($l calls 2)))))

(ert-deftest t--link-destination-visible-p ()
  "Tests for `org-w3ctr--link-destination-visible-p'."
  (with-temp-buffer
    (let ((org-footnote-section "Footnotes"))
      (insert "See[fn:b].\n\n* Footnotes\n[fn:a] Same.\n[fn:b] Same.\n")
      (org-mode)
      (let* ((tree (org-element-parse-buffer))
             (info (list :parse-tree tree))
             (notes (org-element-map tree 'footnote-definition #'identity)))
        ;; Identical text in another note does not make a body visible.
        ($l (length notes) 2)
        ($n (t--link-destination-visible-p (car (org-element-contents (car notes))) info))
        ($s (t--link-destination-visible-p (car (org-element-contents (cadr notes))) info))
        ($n (t--link-destination-visible-p (cadr notes) info))))))

(ert-deftest t--footnote-section ()
  "Tests for `org-w3ctr--footnote-section'."
  (t-check-element-values
   #'t--footnote-section
   `(("A[fn:1].\n\n[fn:1] The definition."
      ,($c "<section id=\"references\">\n<h2>References</h2>\n<dl>\n"
           "<dt id=\"fn-1\">[1]</dt>\n"
           "<dd>\n<p>The definition.</p>\n</dd>\n"
           "</dl>\n</section>\n"))
     ("A[fn:name].\n\n[fn:name] The definition."
      ,($c "<section id=\"references\">\n<h2>References</h2>\n<dl>\n"
           "<dt id=\"fn-name\">[name]</dt>\n"
           "<dd>\n<p>The definition.</p>\n</dd>\n"
           "</dl>\n</section>\n"))
     ("A[fn:name:text]."
      ,($c "<section id=\"references\">\n<h2>References</h2>\n<dl>\n"
           "<dt id=\"fn-name\">[name]</dt>\n<dd>\ntext\n</dd>\n"
           "</dl>\n</section>\n"))
     ("A[fn::text]."
      ,($c "<section id=\"references\">\n<h2>References</h2>\n<dl>\n"
           "<dt id=\"fn-1\">[1]</dt>\n<dd>\ntext\n</dd>\n"
           "</dl>\n</section>\n"))
     ("A[fn:1] B[fn:2].\n\n[fn:1] one.\n\n[fn:2] two."
      ,($c "<section id=\"references\">\n<h2>References</h2>\n<dl>\n"
           "<dt id=\"fn-1\">[1]</dt>\n"
           "<dd>\n<p>one.</p>\n</dd>\n"
           "<dt id=\"fn-2\">[2]</dt>\n"
           "<dd>\n<p>two.</p>\n</dd>\n"
           "</dl>\n</section>\n"))
     ;; An anonymous footnote followed by [fn:1] must not collide on fn-1.
     ("A[fn::anon] B[fn:1].\n\n[fn:1] named-num."
      ,($c "<section id=\"references\">\n<h2>References</h2>\n<dl>\n"
           "<dt id=\"fn-1\">[1]</dt>\n"
           "<dd>\nanon\n</dd>\n"
           "<dt id=\"fn-2\">[2]</dt>\n"
           "<dd>\n<p>named-num.</p>\n</dd>\n"
           "</dl>\n</section>\n"))
     ;; no footnotes: the section is nil, not an empty one
     ("Just text." nil))
   nil '(:with-latex verbatim))
  ;; Custom section title
  (t-check-element-values
   #'t--footnote-section
   `(("A[fn:1].\n\n[fn:1] The definition."
      ,($c "<section id=\"references\">\n"
           "<h2>Notes on &lt;code&gt; &amp; examples</h2>\n<dl>\n"
           "<dt id=\"fn-1\">[1]</dt>\n"
           "<dd>\n<p>The definition.</p>\n</dd>\n"
           "</dl>\n</section>\n")))
   nil '(:with-latex verbatim
                     :html-footnote-section-title "Notes on <code> & examples"))
  ;; A nil section title falls back to `org-w3ctr-footnote-section-title'
  (let ((t-footnote-section-title "Notes & sources"))
    (t-check-element-values
     #'t--footnote-section
     `(("A[fn:1].\n\n[fn:1] The definition."
        ,($c "<section id=\"references\">\n<h2>Notes &amp; sources</h2>\n<dl>\n"
             "<dt id=\"fn-1\">[1]</dt>\n"
             "<dd>\n<p>The definition.</p>\n</dd>\n"
             "</dl>\n</section>\n")))
     nil '(:with-latex verbatim :html-footnote-section-title nil))))

;;;; Item

(ert-deftest t--format-checkbox ()
  "Tests for `org-w3ctr--format-checkbox'."
  (let ((info '(:html-checkbox-type unicode)))
    ($l (t--format-checkbox 'off info) "&#x2610; ")
    ($l (t--format-checkbox 'on info) "&#x2611; ")
    ($l (t--format-checkbox 'trans info) "&#x2612; ")
    ($l (t--format-checkbox nil info) "")
    ($l (t--format-checkbox 'test info) "")
    ($l (t--format-checkbox "on" info) ""))
  (let ((info '(:html-checkbox-type ascii)))
    ($l (t--format-checkbox 'off info) "<code>[&#xa0;]</code> ")
    ($l (t--format-checkbox 'on info) "<code>[X]</code> ")
    ($l (t--format-checkbox 'trans info) "<code>[-]</code> "))
  (let ((info '(:html-checkbox-type html)))
    ($l (t--format-checkbox 'off info) "<input type=\"checkbox\"> ")
    ($l (t--format-checkbox 'on info) "<input type=\"checkbox\" checked> ")
    ($l (t--format-checkbox 'trans info) "<input type=\"checkbox\"> "))
  ;; An unknown or missing checkbox type signals; nil checkbox returns "".
  (let ((info '(:html-checkbox-type bogus)))
    ($e!l (t--format-checkbox 'on info)
          '(org-w3ctr-error "Unknown checkbox type: bogus"))
    ($e!l (t--format-checkbox 'unknown info)
          '(org-w3ctr-error "Unknown checkbox type: bogus"))
    ($l (t--format-checkbox nil info) ""))
  ($e!l (t--format-checkbox 'on nil)
        '(org-w3ctr-error "Unknown checkbox type: nil")))

(ert-deftest t--splice-item-prefix ()
  "Tests for `org-w3ctr--splice-item-prefix'."
  ($l (t--splice-item-prefix "" nil) "")
  ($l (t--splice-item-prefix "" "<p>a</p>") "<p>a</p>")
  ($l (t--splice-item-prefix "&#x2610; " nil) "&#x2610; ")
  ($l (t--splice-item-prefix "&#x2610; " "") "&#x2610; ")
  ($l (t--splice-item-prefix "&#x2610; " "123") "&#x2610; 123")
  ;; leading <p> (bare or with attributes) gets the checkbox inside
  ($l (t--splice-item-prefix "&#x2610; " "<p>a</p>\n\n<p>b</p>")
      "<p>&#x2610; a</p>\n\n<p>b</p>")
  ($l (t--splice-item-prefix "&#x2610; " "<p id=\"x\" class=\"hi\">a</p>")
      "<p id=\"x\" class=\"hi\">&#x2610; a</p>")
  ($l (t--splice-item-prefix "&#x2610; " "<p title='a\">b' class=\"x\">Text</p>")
      "<p title='a\">b' class=\"x\">&#x2610; Text</p>")
  ;; tags that merely start with `<p' (like `<pre>') are not matched
  ($l (t--splice-item-prefix "&#x2610; " "<pre>a</pre>")
      "&#x2610; <pre>a</pre>")
  ;; a <p> after leading text is not spliced (must anchor at string start)
  ($l (t--splice-item-prefix "&#x2610; " "foo <p>a</p>")
      "&#x2610; foo <p>a</p>")
  ;; case-sensitive: uppercase <P> is not spliced under case-fold-search
  (let ((case-fold-search t))
    ($l (t--splice-item-prefix "&#x2610; " "<P>a</P>")
        "&#x2610; <P>a</P>"))
  ;; preserves caller's match data
  (let ((s "outer-match"))
    (string-match "\\(outer\\)-\\(match\\)" s)
    ($l (t--splice-item-prefix "&#x2610; " "<p>a</p>") "<p>&#x2610; a</p>")
    ($l (match-string 1 s) "outer")
    ($l (match-string 2 s) "match")))

(ert-deftest t--format-list-item ()
  "Tests for `org-w3ctr--format-list-item'."
  ($l (t--format-list-item nil nil nil) "<li></li>")
  ($l (t--format-list-item "\t\r\n " nil nil) "<li></li>")
  ($l (t--format-list-item " 123 " nil nil) "<li>123</li>")
  ($l (t--format-list-item "123" nil nil 0) "<li value=\"0\">123</li>")
  (let ((info '(:html-checkbox-type unicode)))
    ($l (t--format-list-item "123" 'on info 10)
        "<li value=\"10\">&#x2611; 123</li>")
    ($l (t--format-list-item nil 'off info)
        "<li>&#x2610; </li>")
    ($l (t--format-list-item "<p>a</p>\n\n<p>b</p>" 'off info)
        "<li><p>&#x2610; a</p>\n\n<p>b</p></li>")))

(ert-deftest t--format-descriptive-item ()
  "Tests for `org-w3ctr--format-descriptive-item'."
  ($l (t--format-descriptive-item "" nil nil nil)
      "<dt></dt><dd></dd>")
  ($l (t--format-descriptive-item " " nil nil nil)
      "<dt></dt><dd></dd>")
  ($l (t--format-descriptive-item "\r\n\t " nil nil nil)
      "<dt></dt><dd></dd>")
  ;; nil contents: a bare list bullet exports as an empty element
  ($l (t--format-descriptive-item nil nil nil nil)
      "<dt></dt><dd></dd>")
  ($l (t--format-descriptive-item "123" nil nil nil)
      "<dt></dt><dd>123</dd>")
  ($l (t--format-descriptive-item " 123 " nil nil nil)
      "<dt></dt><dd>123</dd>")
  ($l (t--format-descriptive-item " 123 " nil nil "ONE")
      "<dt>ONE</dt><dd>123</dd>")
  ($l (t--format-descriptive-item " 123 " nil nil "THREE ")
      "<dt>THREE </dt><dd>123</dd>")
  (let ((info '(:html-checkbox-type unicode)))
    ($l (t--format-descriptive-item "123" 'off info nil)
        "<dt>&#x2610; </dt><dd>123</dd>")
    ($l (t--format-descriptive-item "123" 'on info nil)
        "<dt>&#x2611; </dt><dd>123</dd>")
    ($l (t--format-descriptive-item "123" 'trans info nil)
        "<dt>&#x2612; </dt><dd>123</dd>")
    ($l (t--format-descriptive-item "123" 'trans info " test ")
        "<dt>&#x2612;  test </dt><dd>123</dd>")))

(ert-deftest t-item-unordered ()
  "Tests for `org-w3ctr-item' unordered clause."
  (t-check-element-values
   #'t-item
   '(("- 123" "<li>123</li>")
     ("- hello \n 123" "<li>hello \n123</li>")
     ("- hello \n\n123" "<li>hello</li>")
     ("- hello \n\n 123" "<li><p>hello</p>\n\n<p>123</p></li>")
     ("- hello \n\n     \t123" "<li><p>hello</p>\n\n<p>123</p></li>")
     ("- [ ] 123" "<li>&#x2610; 123</li>")
     ("- [ ] @@html:<p title=\"a>b\">Text</p>@@"
      "<li><p title=\"a>b\">&#x2610; Text</p></li>")
     ("- [ ] @@html:<p\tclass='note'>Text</p>@@"
      "<li><p\tclass='note'>&#x2610; Text</p></li>")
     ("- [X] 123" "<li>&#x2611; 123</li>")
     ("- [ ] 123   \n 234" "<li>&#x2610; 123   \n234</li>")
     ("- [ ] 123 \n\n234" "<li>&#x2610; 123</li>")
     ("- [ ] 123 \n\n 234" "<li><p>&#x2610; 123</p>\n\n<p>234</p></li>")
     ("- [ ] [@1] 123" "<li>&#x2610; [@1] 123</li>")
     ("- [ ] [@1]123" "<li>&#x2610; [@1]123</li>")
     ("- [@2] 123" "<li>123</li>")
     ("- [@1]123"  "<li>123</li>")
     ("- [@a] 123" "<li>123</li>")
     ("- [@1] [ ] 123" "<li>&#x2610; 123</li>")
     ("- [@a] [ ] 123" "<li>&#x2610; 123</li>")
     ("- [@pp] [ ] 123" "<li>[@pp] [ ] 123</li>")
     ;; zero width space
     ("- [\u200b@1] [ ] 123" "<li>[\u200b@1] [ ] 123</li>")
     ("- a\n- b :: c" "<li>b :: c</li>" "<li>a</li>")
     ("- a\n- b ::" "<li>b ::</li>" "<li>a</li>")
     ("- a\n- [X] *term* :: first\n\n  second"
      "<li><p>&#x2611; <b>term</b> :: first</p>\n\n<p>second</p></li>"
      "<li>a</li>"))
   nil '(:html-checkbox-type unicode)))

(ert-deftest t-item-ordered ()
  "Tests for `org-w3ctr-item' ordered clause."
  (t-check-element-values
   #'t-item
   '(("1. 123" "<li>123</li>")
     ("1. [ ] [@1] 123" "<li>&#x2610; [@1] 123</li>")
     ("1. [ ] [@1]123" "<li>&#x2610; [@1]123</li>")
     ("1. [@2] 123" "<li value=\"2\">123</li>")
     ("1. [@1]123"  "<li value=\"1\">123</li>")
     ("1. [@a] 123" "<li value=\"1\">123</li>")
     ("1. [@1] [ ] 123" "<li value=\"1\">&#x2610; 123</li>")
     ("1. [@a] [ ] 123" "<li value=\"1\">&#x2610; 123</li>")
     ("1. [@z] [ ] 123" "<li value=\"26\">&#x2610; 123</li>")
     ("1. [@pp] [ ] 123" "<li>[@pp] [ ] 123</li>")
     ;; zero width space
     ("1. [\u200b@1] [ ] 123" "<li>[\u200b@1] [ ] 123</li>"))
   nil '(:html-checkbox-type unicode)))

(ert-deftest t-item-descriptive ()
  "Tests for `org-w3ctr-item' descriptive clause."
  (t-check-element-values
   #'t-item
   '(("- 123 :: tag" "<dt>123</dt><dd>tag</dd>")
     ("- *bold* tag :: x" "<dt><b>bold</b> tag</dt><dd>x</dd>")
     ("- hello :: test \n 123" "<dt>hello</dt><dd>test \n123</dd>")
     ("- hello :: \n\n123" "<dt>hello</dt><dd></dd>")
     ("- hello :: \n\n 123" "<dt>hello</dt><dd>123</dd>")
     ("- hello :: \n\n  123" "<dt>hello</dt><dd>123</dd>")
     ("- hello :: \n\n\n  123" "<dt>hello</dt><dd></dd>")
     ("- hello :: \n\n     \t123" "<dt>hello</dt><dd>123</dd>")
     ("- hello :: world 123" "<dt>hello</dt><dd>world 123</dd>")
     ("- h :: w \n123" "<dt>h</dt><dd>w</dd>")
     ("- h :: w \n 123" "<dt>h</dt><dd>w \n123</dd>")
     ("- h :: w \n\n123" "<dt>h</dt><dd>w</dd>")
     ("- h :: w \n\n 123" "<dt>h</dt><dd><p>w</p>\n\n<p>123</p></dd>")
     ("- h :: w \n\n 123\n 456" "<dt>h</dt><dd><p>w</p>\n\n<p>123\n456</p></dd>")
     ("- [ ] 123 :: 456" "<dt>&#x2610; 123</dt><dd>456</dd>")
     ("- [X] 123 ::" "<dt>&#x2611; 123</dt><dd></dd>")
     ("- [ ] 123 ::  \n 234" "<dt>&#x2610; 123</dt><dd>234</dd>")
     ("- [ ] 123 :: \n\n234" "<dt>&#x2610; 123</dt><dd></dd>")
     ("- [ ] 123 :: \n\n 234" "<dt>&#x2610; 123</dt><dd>234</dd>")
     ("- [ ] [@1] 123 ::" "<dt>&#x2610; [@1] 123</dt><dd></dd>")
     ("- [ ] [@1]123 ::" "<dt>&#x2610; [@1]123</dt><dd></dd>")
     ("- [@2] 123 ::" "<dt>123</dt><dd></dd>")
     ("- [@1]123 ::"  "<dt>123</dt><dd></dd>")
     ("- [@1]123::" "<li>123::</li>")
     ("- [@a] 123 ::" "<dt>123</dt><dd></dd>")
     ("- [@1] [ ] 123 ::" "<dt>&#x2610; 123</dt><dd></dd>")
     ("- [@a] [ ] 123 :: 456" "<dt>&#x2610; 123</dt><dd>456</dd>")
     ("- [@pp] [ ] :: 123" "<dt>[@pp] [ ]</dt><dd>123</dd>")
     ;; zero width space
     ("- [\u200b@1] [ ] 123 :: " "<dt>[\u200b@1] [ ] 123</dt><dd></dd>")
     ("- a ::" "<dt>a</dt><dd></dd>")
     ("- :: 3" "<li>:: 3</li>")
     ("- a :: b\n- c" "<dt></dt><dd>c</dd>"
      "<dt>a</dt><dd>b</dd>"))
   nil '(:html-checkbox-type unicode)))

(ert-deftest t-item ()
  "Tests for `org-w3ctr-item'."
  ($e!l (t-item nil "123" nil)
        '(org-w3ctr-error "Unknown list item type: nil")))

;;;; Plain List

(ert-deftest t-plain-list ()
  "Tests for `org-w3ctr-plain-list'."
  (t-check-element-values
   #'t-plain-list
   '(("- 123" "<ul>\n<li>123</li>\n</ul>")
     ("1. 123" "<ol>\n<li>123</li>\n</ol>")
     ("- x :: y" "<dl>\n<dt>x</dt><dd>y</dd>\n</dl>")
     ("#+name: test\n#+attr__: (data-test \"a joke\")\n- x"
      "<ul id=\"test\" data-test=\"a joke\">\n<li>x</li>\n</ul>")
     ("#+attr_html: :class foo\n- x"
      "<ul class=\"foo\">\n<li>x</li>\n</ul>")
     ("1. 123\n   - 2 3 4"
      "<ol>\n<li>123\n<ul>\n<li>2 3 4</li>\n</ul></li>\n</ol>"
      "<ul>\n<li>2 3 4</li>\n</ul>")))
  ;; nil CONTENTS (e.g. from `org-export-with-backend') is empty.
  ($l (t-plain-list (t-get-element "- 123" 'plain-list)
                    nil nil)
      "<ul>\n</ul>")
  ($e!l (t-plain-list nil "123" nil)
        '(org-w3ctr-error "Unknown HTML list type: nil")))

;;;; Quote Block

(ert-deftest t-quote-block ()
  "Tests for `org-w3ctr-quote-block'."
  (t-check-element-values
   #'t-quote-block
   '(("#+begin_quote\n#+end_quote" "<blockquote></blockquote>")
     ("#+begin_quote\n123\n#+end_quote"
      "<blockquote>\n<p>123</p>\n</blockquote>")
     ("#+attr__: [test]\n#+BEGIN_QUOTE\n456\n#+END_QUOTE"
      "<blockquote class=\"test\">\n<p>456</p>\n</blockquote>")
     ("#+attr_html: :class test\n#+begin_quote\n456\n#+end_quote"
      "<blockquote class=\"test\">\n<p>456</p>\n</blockquote>")
     ("#+begin_quote\n\n\n#+end_quote" "<blockquote>\n\n</blockquote>")
     ("#+name: excerpt\n#+attr_html: :cite https://example.org/?a=1&b=2\n\
#+begin_quote\nFirst *claim*.\n\n- second\n#+end_quote"
      "<blockquote id=\"excerpt\" cite=\"https://example.org/?a=1&amp;b=2\">\n\
<p>First <b>claim</b>.</p>\n\n<ul>\n<li>second</li>\n</ul>\n</blockquote>")
     ;; captions are dropped
     ("#+caption: A quote\n#+begin_quote\n456\n#+end_quote"
      "<blockquote>\n<p>456</p>\n</blockquote>")
     ;; a named block gets its name as id
     ("#+name: quote\n#+begin_quote\n456\n#+end_quote"
      "<blockquote id=\"quote\">\n<p>456</p>\n</blockquote>"))))

;;;; Special Block

(ert-deftest t-html5-elements ()
  "Tests for `org-w3ctr-html5-elements'."
  ;; The list is the compatibility target: it must stay identical to
  ;; ox-html's.
  (require 'ox-html)
  ($l t-html5-elements org-html-html5-elements))

(ert-deftest t--special-block-builtin ()
  "Tests for `org-w3ctr--special-block-builtin'."
  (t-check-element-values
   #'t--special-block-builtin
   `(;; an HTML5 element keeps its name
     ("#+begin_section\nhello\n#+end_section"
      "<section>\n<p>hello</p>\n</section>")
     ("#+begin_section\n#+end_section"
      "<section></section>")
     ;; any other type becomes a <div class="TYPE">
     ("#+begin_foo\nhello\n#+end_foo"
      "<div class=\"foo\">\n<p>hello</p>\n</div>")
     ;; special characters in the type are escaped in class="..."
     ("#+begin_a&b\nhello\n#+end_a&b"
      "<div class=\"a&amp;b\">\n<p>hello</p>\n</div>")
     ;; user attributes replace the type class
     ("#+attr__: [bar]\n#+begin_foo\nhello\n#+end_foo"
      "<div class=\"bar\">\n<p>hello</p>\n</div>")
     ;; an empty #+attr__: gives a plain <div>
     ("#+attr__:\n#+begin_div\nhello\n#+end_div"
      "<div>\n<p>hello</p>\n</div>")
     ;; Opt in on the opening line, independently of the CSS class.
     ("#+name: n1\n#+begin_note :self-link t\nhello\n#+end_note"
      ,($c "<div id=\"n1\" class=\"note\">\n"
           "<a class=\"self-link\" href=\"#n1\" "
           "aria-label=\"note block\"></a>\n"
           "<p>hello</p>\n</div>"))
     ("#+attr__: (id i1) [compact]\n#+begin_issue :self-link t\nbug\n#+end_issue"
      ,($c "<div id=\"i1\" class=\"compact\">\n"
           "<a class=\"self-link\" href=\"#i1\" "
           "aria-label=\"issue block\"></a>\n"
           "<p>bug</p>\n</div>"))
     ("#+attr_html: :id n\n#+begin_note\nhi\n#+end_note"
      "<div id=\"n\">\n<p>hi</p>\n</div>")
     ("#+name: n\n#+attr__: [footnote]\n#+begin_note\nhi\n#+end_note"
      "<div id=\"n\" class=\"footnote\">\n<p>hi</p>\n</div>")
     ("#+name: n3\n#+begin_note\nhi\n#+end_note"
      "<div id=\"n3\" class=\"note\">\n<p>hi</p>\n</div>")
     ("#+name: s\n#+begin_section :self-link t\n#+end_section"
      ,($c "<section id=\"s\">\n<a class=\"self-link\" href=\"#s\" "
           "aria-label=\"section block\"></a>\n</section>"))
     ;; An empty named note still formats cleanly.
     ("#+name: n2\n#+begin_note :self-link t\n#+end_note"
      ,($c "<div id=\"n2\" class=\"note\">\n"
           "<a class=\"self-link\" href=\"#n2\" "
           "aria-label=\"note block\"></a>\n</div>"))
     ;; unnamed note / suppressed id / other named blocks get no self-link
     ("#+begin_note\nhello\n#+end_note"
      "<div class=\"note\">\n<p>hello</p>\n</div>")
     (,($c "#+name: n3\n#+attr_html: :id nil :class note\n"
           "#+begin_note\nhi\n#+end_note")
      "<div class=\"note\">\n<p>hi</p>\n</div>")
     ("#+name: f1\n#+begin_foo\nhello\n#+end_foo"
      "<div id=\"f1\" class=\"foo\">\n<p>hello</p>\n</div>"))))

(ert-deftest t--special-block-validate-entry ()
  "Tests for `org-w3ctr--special-block-validate-entry'."
  ($l (t--special-block-validate-entry '("x-demo" :custom 1)) "x-demo")
  ;; Not a cons, empty/non-string car, or non-plist cdr (including bare
  ;; function): signals.
  ($e!l (t--special-block-validate-entry "a-b")
        '(org-w3ctr-error
          "Malformed special block registry entry: \"a-b\""))
  ($e!l (t--special-block-validate-entry 42)
        '(org-w3ctr-error "Malformed special block registry entry: 42"))
  ($e!l (t--special-block-validate-entry '(42 :src "x.js"))
        '(org-w3ctr-error
          "Malformed special block registry entry: (42 :src \"x.js\")"))
  ($e!l (t--special-block-validate-entry '("" :src "x.js"))
        '(org-w3ctr-error
          "Malformed special block registry entry: (\"\" :src \"x.js\")"))
  ($e!l (t--special-block-validate-entry '("a-b" . "x.js"))
        '(org-w3ctr-error
          "Malformed special block registry entry: (\"a-b\" . \"x.js\")"))
  ($e!l (t--special-block-validate-entry `("spoiler" . ,#'identity))
        '(org-w3ctr-error
          "Malformed special block registry entry: (\"spoiler\" . identity)"))
  ($e!l (t--special-block-validate-entry '("a-b" :src))
        '(org-w3ctr-error
          "Malformed special block registry entry: (\"a-b\" :src)"))
  ;; A custom element needs a valid name.
  ($e!l (t--special-block-validate-entry '("card"))
        '(org-w3ctr-error "Invalid custom element name: card"))
  ($e!l (t--special-block-validate-entry '("My-Card"))
        '(org-w3ctr-error "Invalid custom element name: My-Card"))
  ;; Non-function :transform or :handler signals.
  ($e!l (t--special-block-validate-entry '("a-b" :transform 42))
        '(org-w3ctr-error "Invalid :transform for a-b: 42"))
  ($e!l (t--special-block-validate-entry '("callout" :handler 42))
        '(org-w3ctr-error "Invalid :handler for callout: 42"))
  ;; :handler cannot be combined with :template or :transform.
  ($e!l (t--special-block-validate-entry
         `("callout" :handler ,(lambda (_a c _p _i) c) :template "<t/>"))
        '(org-w3ctr-error
          ":handler cannot be combined with :template or :transform for callout"))
  ($e!l (t--special-block-validate-entry
         `("callout" :handler ,(lambda (_a c _p _i) c)
           :transform ,(lambda (c _p _i) c)))
        '(org-w3ctr-error
          ":handler cannot be combined with :template or :transform for callout"))
  ;; A blank :template is absent for the handler conflict check.
  (dolist (tpl '("" "  \n"))
    ($l (t--special-block-validate-entry
         `("callout" :handler ,(lambda (_a c _p _i) c) :template ,tpl))
        "callout"))
  ($e!l (t--special-block-validate-entry
         `("callout" :handler ,(lambda (_a c _p _i) c) :template 42))
        '(org-w3ctr-error "Invalid :template for callout: 42"))
  ;; Built-in asset/template keys reject non-strings (and bad lists).
  ($e!l (t--special-block-validate-entry '("a-b" :template 42))
        '(org-w3ctr-error "Invalid :template for a-b: 42"))
  ($e!l (t--special-block-validate-entry '("a-b" :style ("x")))
        '(org-w3ctr-error "Invalid :style for a-b: (\"x\")"))
  ($e!l (t--special-block-validate-entry '("a-b" :script foo))
        '(org-w3ctr-error "Invalid :script for a-b: foo"))
  ($e!l (t--special-block-validate-entry '("a-b" :css 42))
        '(org-w3ctr-error "Invalid :css for a-b: 42"))
  ($e!l (t--special-block-validate-entry '("a-b" :css ("a.css" 2)))
        '(org-w3ctr-error "Invalid :css for a-b: (\"a.css\" 2)"))
  ($e!l (t--special-block-validate-entry '("a-b" :src ("a.js" . "b.js")))
        '(org-w3ctr-error "Invalid :src for a-b: (\"a.js\" . \"b.js\")"))
  ($e!l (t--special-block-validate-entry
         '("a-b" :src "one.js" :style nil :src "two.js"))
        '(org-w3ctr-error "Duplicate key :src for special block a-b"))
  ($e!l (t--special-block-validate-entry
         '("a-b" :custom 1 :custom nil))
        '(org-w3ctr-error "Duplicate key :custom for special block a-b")))

(ert-deftest t--special-block-validate-registry ()
  "Tests for `org-w3ctr--special-block-validate-registry'."
  ($n (t--special-block-validate-registry nil))
  ($n (t--special-block-validate-registry
       `(("a-b")
         ("c-d" :src "x.js" :css ("a.css" "b.css"))
         ("spoiler" :handler ,(lambda (_a c _p _i) c))
         ("callout" :handler ,(lambda (_a c _p _i) c)
          :css "c.css" :src ("1.js" "2.js"))
         ("e-f" :transform ,(lambda (c _p _i) c)
          :template "<template></template>" :style "e-f{}" :script "x()"))))
  ;; Non-proper-list registry signals.
  ($e!l (t--special-block-validate-registry "a-b")
        '(org-w3ctr-error "Malformed special block registry: \"a-b\""))
  ($e!l (t--special-block-validate-registry '(("a-b") . bad))
        '(org-w3ctr-error
          "Malformed special block registry: ((\"a-b\") . bad)"))
  ($e!l (t--special-block-validate-registry '(("card")))
        '(org-w3ctr-error "Invalid custom element name: card"))
  ($n (t--special-block-validate-registry '(("a-b" :custom 1) ("x-y" :custom 2))))
  ;; Duplicate names signal (even across custom element and handler).
  ($e!l (t--special-block-validate-registry
         '(("a-b" :src "1.js") ("a-b" :src "2.js")))
        '(org-w3ctr-error "Duplicate special block entry: a-b"))
  ($e!l (t--special-block-validate-registry
         `(("a-b" :src "1.js") ("a-b" :handler ,(lambda (_a c _p _i) c))))
        '(org-w3ctr-error "Duplicate special block entry: a-b"))
  ;; With INFO, a validated registry is cached (eq): mutating it in
  ;; place does not re-validate, while passing a different registry
  ;; invalidates the cache and validates the new one.
  (let* ((reg (list (list "a-b" :src "x.js")))
         (info (list :html-special-block-alist reg)))
    ($n (t--special-block-validate-registry reg info))
    ($q (t--pget info :html-special-block-registry-checked) reg)
    ;; Divergence check: corrupt entry in place; cache skips re-check.
    (setcar (car reg) "bad")
    ($n (t--special-block-validate-registry reg info))
    ;; A different registry object on the same INFO is validated fresh.
    ($e!l (t--special-block-validate-registry '(("bad")) info)
          '(org-w3ctr-error "Invalid custom element name: bad"))))

(ert-deftest t--special-block-custom-template ()
  "Tests for the :template key of custom elements."
  (let ((tpl "<template shadowrootmode=\"open\"><slot></slot></template>"))
    (t-check-element-values
     #'t-special-block
     `(("#+begin_x-tpl\nhello\n#+end_x-tpl"
        ,($c "<x-tpl>\n" tpl "\n<p>hello</p>\n</x-tpl>"))
       ;; empty block: the template alone
       ("#+begin_x-tpl\n#+end_x-tpl"
        ,($c "<x-tpl>\n" tpl "\n</x-tpl>"))
       ;; entries without :template are unchanged
       ("#+begin_x-plain\nhello\n#+end_x-plain"
        "<x-plain>\n<p>hello</p>\n</x-plain>"))
     nil `(:html-special-block-alist
           (("x-tpl" :template ,tpl :src "x.js") ("x-plain")))))
  ;; :template and :src coexist: template in the body, script in <head>
  (let* ((tpl "<template shadowrootmode=\"closed\"></template>")
         (out (org-export-string-as
               "#+begin_x-tpl\nhi\n#+end_x-tpl" 'w3ctr nil
               `(:html-special-block-alist
                 (("x-tpl" :template ,tpl :src "x.js"))))))
    ($s (< (string-search "src=\"x.js\"" out)
           (string-search "</head>" out)
           (string-search "shadowrootmode=\"closed\"" out)))))

(ert-deftest t--special-block-custom ()
  "Tests for `org-w3ctr--special-block-custom'."
  (let* ((mk (lambda (type &optional params)
               (t-get-element (format "#+begin_%s%s\nhi\n#+end_%s"
                                      type (if params (concat " " params) "")
                                      type)
                              'special-block)))
         (tpl "<template shadowrootmode=\"open\"></template>")
         (info (list :foo 1)))
    ;; no :template: the contents follow the opening tag directly
    ($l (t--special-block-custom (funcall mk "my-card") "<p>hi</p>\n"
                                 info '("my-card"))
        "<my-card>\n<p>hi</p>\n</my-card>")
    ;; a :template is normalized and inserted before the contents
    ($l (t--special-block-custom
         (funcall mk "my-card") "<p>hi</p>\n" info
         `("my-card" :template ,tpl))
        ($c "<my-card>\n" tpl "\n<p>hi</p>\n</my-card>"))
    ;; a blank :template is ignored
    ($l (t--special-block-custom
         (funcall mk "my-card") "<p>hi</p>\n" info
         '("my-card" :template "  \n"))
        "<my-card>\n<p>hi</p>\n</my-card>")
    ;; :transform preprocesses inner HTML with (contents params info)
    ($l (t--special-block-custom
         (funcall mk "my-card" ":title Hi") "<p>hi</p>\n" info
         `("my-card"
           :template ,tpl
           :transform ,(lambda (c p _i)
                         (format "<span slot=\"t\">%s</span>\n%s" p c))))
        ($c "<my-card>\n" tpl "\n<span slot=\"t\">:title Hi</span>\n"
            "<p>hi</p>\n</my-card>"))
    ;; :transform returning a non-string signals `org-w3ctr-error'
    ($e!l (t--special-block-custom
           (funcall mk "my-card") "<p>hi</p>\n" info
           `("my-card" :transform ,(lambda (_c _p _i) 42)))
          '(org-w3ctr-error ":transform for my-card must return a string, got 42"))))

(ert-deftest t-special-block ()
  "Tests for `org-w3ctr-special-block'."
  ;; The case-sensitive type match is ox-html's behavior, kept for
  ;; compatibility.
  (t-check-element-values
   #'t-special-block
   '(;; listed type: the element itself
     ("#+begin_section\nhello\n#+end_section"
      "<section>\n<p>hello</p>\n</section>")
     ;; other type: a <div> carrying the type as class
     ("#+begin_foo\nhello\n#+end_foo"
      "<div class=\"foo\">\n<p>hello</p>\n</div>")
     ("#+begin_foo\n#+end_foo" "<div class=\"foo\"></div>")
     ;; case-sensitive, as in ox-html
     ("#+begin_SECTION\nhello\n#+end_SECTION"
      "<div class=\"SECTION\">\n<p>hello</p>\n</div>")
     ;; user attributes (#+attr_html: or #+attr__:): full control,
     ;; no class added, as for center blocks
     ("#+attr_html: :class bar\n#+begin_foo\nhello\n#+end_foo"
      "<div class=\"bar\">\n<p>hello</p>\n</div>")
     ("#+attr_html: :class bar\n#+begin_section\nhello\n#+end_section"
      "<section class=\"bar\">\n<p>hello</p>\n</section>")
     ("#+attr__: [bar]\n#+begin_foo\nhello\n#+end_foo"
      "<div class=\"bar\">\n<p>hello</p>\n</div>")
     ;; an empty #+attr__: gives a plain <div>
     ("#+attr__:\n#+begin_div\nhello\n#+end_div"
      "<div>\n<p>hello</p>\n</div>")
     ("#+attr__: [bar]\n#+begin_section\nhello\n#+end_section"
      "<section class=\"bar\">\n<p>hello</p>\n</section>")
     ;; named blocks get an id, unless one is given explicitly
     ("#+name: nm\n#+begin_foo\nhello\n#+end_foo"
      "<div id=\"nm\" class=\"foo\">\n<p>hello</p>\n</div>")
     ("#+name: nm\n#+attr_html: :id own\n#+begin_foo\nhello\n#+end_foo"
      "<div id=\"own\">\n<p>hello</p>\n</div>")
     ("#+name: nm\n#+attr__: [bar]\n#+begin_aside\nhello\n#+end_aside"
      "<aside id=\"nm\" class=\"bar\">\n<p>hello</p>\n</aside>"))))

(ert-deftest t--special-block-used-elements ()
  "Tests for `org-w3ctr--special-block-used-elements'."
  ;; Entries come back in registry order, without duplicates; the
  ;; registry is validated even when nothing matches.
  (let* ((fn (lambda (_a c _p _i) c))
         (registry `(("x-one" :src "one.js")
                     ("callout" :handler ,fn :css "callout.css")
                     ("x-two" :tag "t")
                     ("x-unused")))
         (tree (with-temp-buffer
                 (insert ($c "#+begin_x-two\nb\n#+end_x-two\n"
                             "#+begin_callout\nc\n#+end_callout\n"
                             "#+begin_x-one\na\n#+end_x-one\n"
                             "#+begin_x-two\nc\n#+end_x-two\n"))
                 (org-mode)
                 (org-element-parse-buffer)))
         (info (list :parse-tree tree
                     :html-special-block-alist registry)))
    ($l (t--special-block-used-elements info)
        `(("x-one" :src "one.js")
          ("callout" :handler ,fn :css "callout.css")
          ("x-two" :tag "t"))))
  ;; no registry: nothing to report
  ($n (t--special-block-used-elements
       (list :html-special-block-alist nil)))
  ;; a malformed registry signals even with no matching block
  ($e!l (t--special-block-used-elements
         (list :html-special-block-alist '(42)))
        '(org-w3ctr-error "Malformed special block registry entry: 42")))

(ert-deftest t--special-block-head-entry ()
  "Tests for `org-w3ctr--special-block-head-entry'."
  ;; The result is (MARKUP . SEEN); a :src already in SEEN is skipped.
  (let ((r (t--special-block-head-entry '("a-b" :src "a.js") nil)))
    ($l (car r) "<script type=\"module\" src=\"a.js\"></script>\n")
    ($l (cdr r) '("a.js")))
  (let ((r (t--special-block-head-entry '("a-b" :script "x()") nil)))
    ($l (car r) "<script type=\"module\">\nx()\n</script>\n")
    ($n (cdr r)))
  (let ((r (t--special-block-head-entry '("a-b" :src "a.js") '("a.js"))))
    ($l (car r) "")
    ($l (cdr r) '("a.js")))
  (let ((r (t--special-block-head-entry '("a-b") nil)))
    ($l (car r) "")
    ($n (cdr r)))
  ;; blank :src and :script values are ignored
  (let ((r (t--special-block-head-entry '("a-b" :src "  " :script "\n") nil)))
    ($l (car r) "")
    ($n (cdr r)))
  ;; trailing newline in :script does not add a blank line before </script>
  (let ((r (t--special-block-head-entry '("a-b" :script "x()\n") nil)))
    ($l (car r) "<script type=\"module\">\nx()\n</script>\n")
    ($n (cdr r)))
  ;; :css and :style for CSS-only / Light DOM components; :css is deduped
  ;; separately from :src.
  (let ((r (t--special-block-head-entry
            '("a-b" :css "a.css" :style "a-b { color: red; }") nil)))
    ($l (car r) ($c "<link rel=\"stylesheet\" href=\"a.css\">\n"
                    "<style>\na-b { color: red; }\n</style>\n"))
    ($l (cdr r) '((:css . "a.css"))))
  (let ((r (t--special-block-head-entry
            '("a-b" :css "a.css") '((:css . "a.css")))))
    ($l (car r) "")
    ($l (cdr r) '((:css . "a.css"))))
  (let ((r (t--special-block-head-entry
            '("a-b" :css "  " :style "\n") nil)))
    ($l (car r) "")
    ($n (cdr r)))
  ;; :css and :src accept lists of URLs, skipping blanks and duplicates.
  (let ((r (t--special-block-head-entry
            '("a-b" :css ("a.css" " " "b.css" "a.css")
              :src ("1.js" "2.js" "1.js"))
            nil)))
    ($l (car r) ($c "<link rel=\"stylesheet\" href=\"a.css\">\n"
                    "<link rel=\"stylesheet\" href=\"b.css\">\n"
                    "<script type=\"module\" src=\"1.js\"></script>\n"
                    "<script type=\"module\" src=\"2.js\"></script>\n"))
    ($l (cdr r) '("2.js" "1.js" (:css . "b.css") (:css . "a.css")))))

(ert-deftest t-special-block-head-default-function ()
  "Tests for `org-w3ctr-special-block-head-default-function'."
  ($l (t-special-block-head-default-function
       '(("a-b" :src "js/a.js")) nil)
      "<script type=\"module\" src=\"js/a.js\"></script>\n")
  ($l (t-special-block-head-default-function
       '(("a-b" :script "x()")) nil)
      "<script type=\"module\">\nx()\n</script>\n")
  ;; :src is escaped for the attribute
  ($l (t-special-block-head-default-function
       '(("a-b" :src "a.js?x=1&y=\"2\"")) nil)
      ($c "<script type=\"module\" src=\"a.js?x=1&amp;y=&quot;2&quot;\">"
          "</script>\n"))
  ;; a shared :src is emitted once, at its first entry
  ($l (t-special-block-head-default-function
       '(("a-b" :src "all.js") ("c-d" :src "c.js") ("e-f" :src "all.js"))
       nil)
      ($c "<script type=\"module\" src=\"all.js\"></script>\n"
          "<script type=\"module\" src=\"c.js\"></script>\n"))
  ;; The same URL can supply both a stylesheet and a module.
  ($l (t-special-block-head-default-function
       '(("a-b" :css "shared") ("c-d" :src "shared")) nil)
      ($c "<link rel=\"stylesheet\" href=\"shared\">\n"
          "<script type=\"module\" src=\"shared\"></script>\n"))
  ;; deduplication does not touch :script
  ($l (t-special-block-head-default-function
       '(("a-b" :src "all.js" :script "a()")
         ("c-d" :src "all.js" :script "c()"))
       nil)
      ($c "<script type=\"module\" src=\"all.js\"></script>\n"
          "<script type=\"module\">\na()\n</script>\n"
          "<script type=\"module\">\nc()\n</script>\n"))
  ;; a shared :css is emitted once and escaped; styles precede scripts
  ($l (t-special-block-head-default-function
       '(("a-b" :css "c.css?x=1&y=2" :style "a-b{}" :src "a.js")
         ("c-d" :css "c.css?x=1&y=2" :style "c-d{}"))
       nil)
      ($c "<link rel=\"stylesheet\" href=\"c.css?x=1&amp;y=2\">\n"
          "<style>\na-b{}\n</style>\n"
          "<script type=\"module\" src=\"a.js\"></script>\n"
          "<style>\nc-d{}\n</style>\n"))
  ;; entries without known keys produce nothing
  ($n (t-special-block-head-default-function '(("a-b")) nil))
  ($n (t-special-block-head-default-function
       '(("a-b" :template "<template></template>")) nil)))

(ert-deftest t--special-block-head ()
  "Tests for `org-w3ctr--special-block-head'."
  (let ((registry '(("x-one" :src "one.js")
                    ("x-two" :src "two.js")
                    ("x-unused" :src "unused.js")))
        (doc ($c "#+begin_x-two\nb\n#+end_x-two\n\n"
                 "#+begin_x-one\na\n#+end_x-one\n\n"
                 "#+begin_x-two\nc\n#+end_x-two\n")))
    (cl-flet ((head (str &optional plist)
                (let ((out (org-export-string-as
                            str 'w3ctr nil
                            (append plist
                                    (list :html-special-block-alist
                                          registry)))))
                  (substring out 0 (string-search "</head>" out))))
              (srcs (s)
                (let ((pos 0) res)
                  (while (string-match "src=\"[a-z]+\\.js\"" s pos)
                    (push (match-string 0 s) res)
                    (setq pos (match-end 0)))
                  (nreverse res))))
      ;; used entries, registry order, no duplicates, unused skipped
      (let ((h (head doc)))
        ($l (srcs h) '("src=\"one.js\"" "src=\"two.js\"")))
      ;; blocks in a :noexport: subtree do not count
      ($n (string-search
           "one.js"
           (head "* a :noexport:\n#+begin_x-one\na\n#+end_x-one\n")))
      ;; no registered element used: nothing added and hook is not called
      ($n (string-search "<script type=\"module\"" (head "hello")))
      (let ((called nil))
        (head "hello" (list :html-special-block-head-function
                            (lambda (_specs _info)
                              (setq called t) "<!-- x -->")))
        ($n called))
      ;; Check the hook before calling it, but only if a block needs it.
      (head "hello" '(:html-special-block-head-function 13))
      ($e!l (head doc '(:html-special-block-head-function 13))
            '(org-w3ctr-error "Invalid :html-special-block-head-function: 13"))
      ($e!l (head doc (list :html-special-block-head-function
                            (lambda (_specs _info) (error "Head failed"))))
            '(error "Head failed"))
      ;; a custom hook returning nil adds nothing
      ($n (string-search "<script type=\"module\""
                         (head doc (list :html-special-block-head-function
                                         (lambda (_specs _info) nil)))))
      ;; the hook receives the used entries and its result is inserted
      (let ((h (head doc
                     (list :html-special-block-head-function
                           (lambda (specs _info)
                             (format "<!-- %s -->"
                                     (mapconcat #'car specs " ")))))))
        ($s (string-search "<!-- x-one x-two -->\n" h)))
      ;; after the user's own <head> contents
      (let ((h (head doc '(:html-head "<!-- user -->"))))
        ($s (< (string-search "<!-- user -->" h)
               (string-search "one.js" h))))
      ($e!l (head doc '(:html-special-block-head-function nil))
            '(org-w3ctr-error "Invalid :html-special-block-head-function: nil"))
      ;; a custom hook returning non-string non-nil signals `org-w3ctr-error'
      ($e!l (head doc (list :html-special-block-head-function
                            (lambda (_specs _info) 42)))
            '(org-w3ctr-error
              "Special block head function returned a non-string: 42")))
    ;; body-only exports have no <head>
    ($n (string-search
         "one.js"
         (org-export-string-as
          doc 'w3ctr t
          (list :html-special-block-alist registry))))))

(ert-deftest t--special-block-head-footnotes ()
  "Load component assets only when the body or a referenced note uses them."
  (let ((block "#+begin_x-note\nContent\n#+end_x-note\n")
        (options '(:html-special-block-alist
                   (("x-note" :css "note.css" :src "note.js")))))
    (dolist (case '(("Text." nil 0)
                    ("See[fn:a]." nil 1)
                    ("Text." t 1)
                    ("See[fn:a]." t 2)))
      (pcase-let ((`(,text ,body-block ,count) case))
        (let* ((doc (concat text "\n\n" (when body-block block)
                            "\n[fn:a] A note.\n\n" block))
               (html (org-export-string-as doc 'w3ctr nil options)))
          (with-temp-buffer
            (insert html)
            (goto-char (point-min))
            (let ((end (search-forward "</head>"))
                  (assets (if (zerop count) 0 1)))
              ($l (count-matches "<x-note>" end (point-max)) count)
              ($l (count-matches "href=\"note\\.css\"" (point-min) end) assets)
              ($l (count-matches "src=\"note\\.js\"" (point-min) end) assets))))))))

;;;; Table

(ert-deftest t--table-column-alignments ()
  "Tests for `org-w3ctr--table-column-alignments'."
  (let* ((table (t-get-element
                 "| <l5> | <c> | <r10> | <5> |\n| <r> | <5> | | |\n| <L> | | | |"
                 'table))
         (case-fold-search t)
         (s "outer-match"))
    (string-match "\\(outer\\)-\\(match\\)" s)
    (let ((alignments (t--table-column-alignments table nil)))
      ($l (mapcar (lambda (column) (gethash column alignments)) '(0 1 2 3))
          '(right center right nil)))
    ($l (match-string 1 s) "outer")
    ($l (match-string 2 s) "match")))

(ert-deftest t--table-cell-align ()
  "Tests for `org-w3ctr--table-cell-align'."
  (let ((cells (t-get-parsed-elements "| <l> | <r> |\n| a | b |" 'table-cell)))
    ($l (mapcar (lambda (cell) (t--table-cell-align cell nil)) cells)
        '(left right left right))))

(ert-deftest t--table-cell-align-memo ()
  "Collect alignments once per table, including tables without cookies."
  (let* ((info (list :html-table-align-cache nil))
         (plain (t-get-parsed-elements "| a | b |\n| c | d |" 'table-cell))
         (ragged (t-get-parsed-elements
                  "| <l> | |\n| a | b |\n| | | <r> |\n| c | d | e |"
                  'table-cell))
         (collect (symbol-function 't--table-column-alignments))
         calls)
    (cl-letf (((symbol-function 't--table-column-alignments)
               (lambda (table info)
                 (push table calls)
                 (funcall collect table info))))
      ($q (t--table-cell-align (nth 2 ragged) info) 'left)
      ($l (mapcar (lambda (cell) (t--table-cell-align cell info)) plain)
          '(nil nil nil nil))
      ;; Column 2 was collected even though the first lookup was for column 0.
      (org-element-set-contents (nth 6 ragged) "<c>")
      ($q (t--table-cell-align (nth 9 ragged) info) 'right)
      ($l calls (list (org-export-get-parent-table (car plain))
                      (org-export-get-parent-table (car ragged)))))))

(ert-deftest t--table-widest-row-data-cells ()
  "Tests for `org-w3ctr--table-widest-row-data-cells'."
  (cl-flet ((cells (doc)
              (mapcar #'org-element-contents
                      (t--table-widest-row-data-cells
                       (t-get-element doc 'table) nil))))
    ($l (cells "| a | b |\n|---+---|\n| 1 | 2 |") '(("a") ("b")))
    ;; a leading rule row is skipped
    ($l (cells "|---+---|\n| a | b |") '(("a") ("b")))
    ;; a special column is dropped
    ($l (cells "| ! | a | b | c |\n|   | 1 | 2 |") '(("1") ("2")))
    ;; a rule-only table has no data cells
    ($n (cells "|---|"))))

(ert-deftest t--table-column-specs ()
  "Tests for `org-w3ctr--table-column-specs'."
  (cl-flet ((specs (doc)
              (t--table-column-specs (t-get-element doc 'table) nil)))
    ;; a table without markers is one group spanning every column
    ($l (specs "| a | b |") "\n<colgroup span=\"2\"></colgroup>")
    ;; a `/' row marks the group boundaries
    ($l (specs "| / | < | > | < | > |\n|   | a | b | c | d |")
        "\n<colgroup span=\"2\"></colgroup>\n<colgroup span=\"2\"></colgroup>")
    ;; `<>' marks a single-column group
    ($l (specs "| / | <> | < | > |\n|   | a | b | c |")
        "\n<colgroup span=\"1\"></colgroup>\n<colgroup span=\"2\"></colgroup>")
    ;; a rule-only table emits no <colgroup>
    ($l (specs "|---|") "")))

(ert-deftest t--table.el-table-merged-cell ()
  "A merged table.el cell keeps its text and span through Org export."
  (skip-unless (libxml-available-p))
  (let* ((source (string-join '("+-----+-----+"
                                "| Both      |"
                                "+-----+-----+"
                                "| A   | B   |"
                                "+-----+-----+") "\n"))
         (padding "[ \t\r\n\u00a0]+")
         (tree (with-temp-buffer
                 (insert (org-export-string-as source 'w3ctr t))
                 (libxml-parse-html-region (point-min) (point-max)))))
    (cl-flet ((cell-data (cell)
                (list (string-trim (dom-text cell) padding padding)
                      (dom-attr cell 'colspan))))
      ($l (mapcar (lambda (row) (mapcar #'cell-data (dom-non-text-children row)))
                  (dom-by-tag tree 'tr))
          '((("Both" "2")) (("A" nil) ("B" nil)))))))

(ert-deftest t-table-cell ()
  "Tests for `org-w3ctr-table-cell'."
  (cl-flet ((cell (doc n contents &optional info)
              (t-table-cell (nth n (t-get-parsed-elements doc 'table-cell))
                            contents
                            (or info (list :html-table-align-cache nil)))))
    ;; a header cell carries scope="col"
    ($l (cell "| Name |\n|------|\n| foo |" 0 "Name")
        "\n<th scope=\"col\">Name</th>")
    ;; a data cell
    ($l (cell "| a |" 0 "a") "\n<td>a</td>")
    ;; an alignment cookie adds the inline style, header or data
    ($l (cell "| <l> |\n| a |" 1 "a")
        "\n<td style=\"text-align:left\">a</td>")
    ($l (cell "| <l> | <r> |\n| Name | Val |\n|------+-----|\n| foo | bar |"
              2 "Name")
        "\n<th scope=\"col\" style=\"text-align:left\">Name</th>")
    ;; empty or whitespace-only cell becomes &nbsp;; nil is bare cell
    ($l (cell "| |" 0 "") "\n<td>&#xa0;</td>")
    ($l (cell "| |" 0 "  \t ") "\n<td>&#xa0;</td>")
    ($l (cell "| |" 0 nil) "\n<td>&#xa0;</td>")))

(ert-deftest t-table-row ()
  "Tests for `org-w3ctr-table-row'."
  (cl-flet ((row (doc n contents)
              (t-table-row (nth n (t-get-parsed-elements doc 'table-row))
                           contents nil)))
    ;; a header row opens <thead>
    ($l (row "| a | b |\n|---+---|\n| 1 | 2 |" 0
             "<th scope=\"col\">a</th><th scope=\"col\">b</th>")
        ($c "<thead>\n<tr>"
            "<th scope=\"col\">a</th><th scope=\"col\">b</th>"
            "\n</tr>\n</thead>"))
    ;; a rule row returns nil
    ($n (row "| a | b |\n|---+---|\n| 1 | 2 |" 1 ""))
    ;; nil CONTENTS is concat-safe: the row skeleton remains
    ($l (row "| a | b |\n|---+---|\n| 1 | 2 |" 2 nil)
        "<tbody>\n<tr>\n</tr>\n</tbody>")
    ;; a body row carries <tbody>
    ($l (row "| a | b |\n|---+---|\n| 1 | 2 |" 2 "<td>1</td><td>2</td>")
        "<tbody>\n<tr><td>1</td><td>2</td>\n</tr>\n</tbody>")
    ;; multi-row body: only the first row opens its group, only the last
    ;; one closes it; middle rows get neither
    ($l (row "| a |\n|---|\n| 1 |\n| 2 |\n| 3 |" 2 "<td>1</td>")
        "<tbody>\n<tr><td>1</td>\n</tr>")
    ($l (row "| a |\n|---|\n| 1 |\n| 2 |\n| 3 |" 3 "<td>2</td>")
        "<tr><td>2</td>\n</tr>")
    ($l (row "| a |\n|---|\n| 1 |\n| 2 |\n| 3 |" 4 "<td>3</td>")
        "<tr><td>3</td>\n</tr>\n</tbody>")
    ;; multiple tbody groups: a second rule starts a new <tbody>
    ($l (row "| a |\n|---|\n| 1 |\n|---|\n| 2 |" 4 "<td>2</td>")
        "<tbody>\n<tr><td>2</td>\n</tr>\n</tbody>")
    ;; without a header the body still opens and closes
    ($l (row "| a | b |" 0 "<td>a</td><td>b</td>")
        "<tbody>\n<tr><td>a</td><td>b</td>\n</tr>\n</tbody>")))

(ert-deftest t-table ()
  "Tests for `org-w3ctr-table'."
  (t-check-element-values
   #'t-table
   `(;; no caption, one column group
     ("| a | b |"
      ,($c "<table>\n<colgroup span=\"2\"></colgroup>"
           "\n<tbody>\n<tr>\n<td>a</td>\n<td>b</td>\n</tr>\n</tbody>"
           "\n</table>"))
     ;; a rule makes the first row a header
     ("| a | b |\n|---+---|\n| 1 | 2 |"
      ,($c "<table>\n<colgroup span=\"2\"></colgroup>"
           "\n<thead>\n<tr>"
           "\n<th scope=\"col\">a</th>\n<th scope=\"col\">b</th>"
           "\n</tr>\n</thead>"
           "\n<tbody>\n<tr>\n<td>1</td>\n<td>2</td>\n</tr>\n</tbody>"
           "\n</table>"))
     ;; Both rows before the rule belong to a single header group.
     ("| Group |\n| Column |\n|--------|\n| Data |"
      ,($c "<table>\n<colgroup span=\"1\"></colgroup>\n<thead>"
           "\n<tr>\n<th scope=\"col\">Group</th>\n</tr>"
           "\n<tr>\n<th scope=\"col\">Column</th>\n</tr>"
           "\n</thead>\n<tbody>\n<tr>\n<td>Data</td>\n</tr>"
           "\n</tbody>\n</table>"))
     ;; a name becomes the id; the caption comes first (markup exported)
     ("#+name: t\n#+caption: *Bold* and /italic/\n| a |"
      ,($c "<table id=\"t\">\n<caption><b>Bold</b> and <i>italic</i></caption>"
           "\n<colgroup span=\"1\"></colgroup>"
           "\n<tbody>\n<tr>\n<td>a</td>\n</tr>\n</tbody>"
           "\n</table>"))
     ;; alignment cookies style the data cells
     ("| <l> | <r> |\n| a | b |"
      ,($c "<table>\n<colgroup span=\"2\"></colgroup>"
           "\n<tbody>\n<tr>"
           "\n<td style=\"text-align:left\">a</td>"
           "\n<td style=\"text-align:right\">b</td>"
           "\n</tr>\n</tbody>\n</table>"))
     ;; attr_html and attr__ are honoured
     ("#+attr_html: :class data\n| a |"
      ,($c "<table class=\"data\">\n<colgroup span=\"1\"></colgroup>"
           "\n<tbody>\n<tr>\n<td>a</td>\n</tr>\n</tbody>"
           "\n</table>"))
     ("#+attr__: [data]\n| a |"
      ,($c "<table class=\"data\">\n<colgroup span=\"1\"></colgroup>"
           "\n<tbody>\n<tr>\n<td>a</td>\n</tr>\n</tbody>"
           "\n</table>"))
     ;; Both column groups extend over the table even when the first row is short.
     ("| / | < | > | < | > |\n|   | a | b |\n|   | x | y | z | w |"
      ,($c "<table>"
           "\n<colgroup span=\"2\"></colgroup>"
           "\n<colgroup span=\"2\"></colgroup>"
           "\n<tbody>\n<tr>"
           "\n<td>a</td>\n<td>b</td>\n</tr>\n<tr>"
           "\n<td>x</td>\n<td>y</td>\n<td>z</td>\n<td>w</td>"
           "\n</tr>\n</tbody>\n</table>"))
     ;; multi-row tbody has no blank lines between rows
     ("| a |\n| b |\n| c |"
      ,($c "<table>\n<colgroup span=\"1\"></colgroup>"
           "\n<tbody>"
           "\n<tr>\n<td>a</td>\n</tr>"
           "\n<tr>\n<td>b</td>\n</tr>"
           "\n<tr>\n<td>c</td>\n</tr>"
           "\n</tbody>\n</table>"))))
  ;; Direct nil CONTENTS (ox itself sends "" here) emits no rows.
  ($l (t-table (t-get-element "| a |" 'table) nil nil)
      "<table>\n<colgroup span=\"1\"></colgroup></table>"))

;;; Lesser elements

;;;; TOC requests

(ert-deftest t--toc-list-type ()
  "Tests for `org-w3ctr--toc-list-type'."
  ($q (t--toc-list-type "tables") 'table)
  ($q (t--toc-list-type "Tables") 'table)
  ($q (t--toc-list-type "  \tTABLES\n\r") 'table)
  ($q (t--toc-list-type "listings") 'src-block)
  ($q (t--toc-list-type "\tLISTINGS\n") 'src-block)
  ;; Independent of the current buffer's syntax table (e.g. `\n').
  (with-temp-buffer
    (emacs-lisp-mode)
    ($q (t--toc-list-type "tables\n") 'table)
    ($q (t--toc-list-type "listings\n") 'src-block))
  (dolist (val '("" "tables extra" "listings 2" "headlines" "nothing"))
    ($n (t--toc-list-type val))))

(ert-deftest t--toc-headline-request ()
  "Tests for `org-w3ctr--toc-headline-request'."
  (let ((case-fold-search nil)
        (info (list :back-end 'w3ctr)))
    ($n (t--toc-headline-request 'kw "headlinesfoo" info))
    ($l (t--toc-headline-request 'kw "headlines" info) '(nil nil))
    ($l (t--toc-headline-request 'kw "  HEADLINES 12 local" info) '(12 kw))
    ;; Digits in a quoted target do not set depth.  The target wins
    ;; over local and is resolved in the caller's export context.
    (cl-letf (((symbol-function 'org-export-resolve-link)
               (lambda (path context)
                 ($q context info)
                 ($l path "Section 3")
                 'target)))
      ($l (t--toc-headline-request 'kw "headlines local :target \"Section 3\"" info)
          '(nil target)))))

(ert-deftest t--visible-index-entries ()
  "Tests for `org-w3ctr--visible-index-entries'."
  (with-temp-buffer
    (let ((org-footnote-section "Notes"))
      (insert "* A\n* Notes\n** Hidden\n* B\n")
      (org-mode)
      (let* ((tree (org-element-parse-buffer))
             (entries (org-element-map tree 'headline #'identity))
             (kept (t--visible-index-entries entries (list :parse-tree tree))))
        ($l (length kept) 2)
        ($q (car kept) (car entries))
        ($q (cadr kept) (nth 3 entries))))))

;;;; LaTeX rendering

(ert-deftest t-math-custom-default-format-function ()
  "Tests for `org-w3ctr-math-custom-default-format-function'."
  ($l (t-math-custom-default-format-function "\\(a<b>c & d\\)" nil)
      "\\(a&lt;b&gt;c &amp; d\\)"))

(ert-deftest t--split-latex ()
  "Tests for `org-w3ctr--split-latex'."
  ($l (t--split-latex "$x$") '("x" . inline))
  ($l (t--split-latex "$$x$$") '("x" . display))
  ($l (t--split-latex "\\(x\\)") '("x" . inline))
  ($l (t--split-latex "\\[x\\]") '("x" . display))
  ($l (t--split-latex "$$$$") '("" . display))
  ($l (t--split-latex "\\(\\)") '("" . inline))
  ($l (t--split-latex "\\[\\]") '("" . display))
  ;; an environment containing inner \(...\) stays intact with KIND nil
  (let ((env ($c "\\begin{equation}\n"
                 "\\text{if } \\(x\\) \\text{ then } y\n"
                 "\\end{equation}")))
    ($l (t--split-latex env) (cons env nil)))
  ;; bare TeX commands and malformed delimiters return KIND nil
  ($l (t--split-latex "\\foo{bar}") '("\\foo{bar}" . nil))
  (dolist (s '("" "$" "$$" "$$$" "$x" "$$x" "$$x$" "$x$$"
               "x$" "x$$" "\\(" "\\["))
    ($l (t--split-latex s) (cons s nil))))

(ert-deftest t--normalize-latex ()
  "Tests for `org-w3ctr--normalize-latex'."
  ($l (t--normalize-latex '("x" . inline)) "\\(x\\)")
  ($l (t--normalize-latex '("\na+b\n" . display)) "\\[\na+b\n\\]")
  ($l (t--normalize-latex '("\\begin{align}x\\end{align}"))
      "\\begin{align}x\\end{align}"))

(ert-deftest t--latex-kind ()
  "Tests for `org-w3ctr--latex-kind'."
  (pcase-dolist (`(,frag ,env ,expected)
                 '(("$x$" t inline) ("$$x$$" nil display)
                   ("\\(\\ref{x}\\)" nil inline)
                   ("\\begin{align}x\\end{align}" t display)
                   ("\\ref{x}" nil reference)
                   ("\\eqref{x}" nil reference)
                   ("\\REF{x}" nil nil) ("\\Users" nil nil)
                   ("\\(\\)" nil nil) ("\\[ \t\\]" t nil) ("" t nil)))
    ($q (t--latex-kind (t--split-latex frag) env) expected)))

(ert-deftest t--latex-document-entry ()
  "Tests for `org-w3ctr--latex-document-entry'."
  (let (locations)
    (cl-letf (((symbol-function 't--render-math-document)
               (lambda (entries _mode _info)
                 (push (mapcar (lambda (e) (cons (plist-get e :tex)
                                                 (plist-get e :line)))
                               entries)
                       locations)
                 (vconcat (mapcar #'car (car locations))))))
      (org-export-string-as
       (concat "\n\n\n\n#+TITLE: T \\(title\\)\n"
               "#+SUBTITLE: S \\(sub\\)\n"
               "#+HTML_LINK_NAVBAR: N \\(nav\\)\n"
               "Body \\(body\\).\n\n#+CAPTION: C \\(cap\\)\n| x |\n\n"
               "#+NAME: eq1\n\\begin{equation}\nx=1\n\\end{equation}\n")
       'w3ctr nil '(:with-latex mathml-by-mathjax)))
    ;; Metadata positions refer to Org's parser buffer; environments
    ;; report `:post-affiliated' rather than affiliated keywords.
    ($l (nreverse locations)
        '((("body" . 8) ("cap" . 10)
           ("\\begin{equation}\nx=1\n\\end{equation}\n" . 14))
          (("nav")) (("title")) (("sub"))))))

(ert-deftest t--latex-nodes ()
  "Tests for `org-w3ctr--latex-nodes'."
  (with-temp-buffer
    (insert "Before \\(a\\).\n\n"
            "* Heading[fn:: \\(hfn\\)] \\(head\\)\n"
            "#+CAPTION[\\(short\\)]: *Table \\(long\\)*\n"
            "| \\(cell\\) |\n\n"
            "#+CAPTION: \\(ignored\\)\nOrdinary paragraph.\n\n"
            "#+CAPTION: \\(figure\\)\n[[file:image.png]]\n\n"
            "After \\(b\\).")
    (org-mode)
    (let* ((root (org-element-parse-buffer))
           (info (list :parse-tree root :html-inline-images t
                       :html-inline-image-rules t-inline-image-rules)))
      ;; Inline footnotes in headline titles stay deferred to the
      ;; footnote-root pass, not collected inline before body math.
      ($l (mapcar (lambda (node) (org-element-property :value node))
                  (t--latex-nodes root info))
          '("\\(a\\)" "\\(head\\)" "\\(long\\)" "\\(cell\\)"
            "\\(figure\\)" "\\(b\\)")))))

(ert-deftest t--render-math-document ()
  "Tests for `org-w3ctr--render-math-document'."
  (let ((t--jstools (t--jrpc-make "test-math" nil))
        (entries [(:tex "x" :display :json-false)]))
    (cl-letf (((symbol-function 't--jstools-available-p)
               (lambda (_) nil))
              ((symbol-function 't--jcall)
               (lambda (&rest _) (ert-fail "Unexpected RPC"))))
      ($e!l (t--render-math-document entries 'mathml-by-mathjax nil)
            '(org-w3ctr-error "Server-side MathJax is unavailable")))
    (cl-letf (((symbol-function 't--jstools-available-p)
               (lambda (_) t))
              ((symbol-function 't--jcall)
               (lambda (&rest _)
                 (signal 'jsonrpc-error
                         '((jsonrpc-error-message . "Invalid TeX"))))))
      ($e!l (t--render-math-document entries 'mathml-by-mathjax nil)
            '(org-w3ctr-error "MathJax document failed: Invalid TeX")))
    (cl-letf (((symbol-function 't--jstools-available-p)
               (lambda (_) t))
              ((symbol-function 't--jcall)
               (lambda (&rest _)
                 (signal 'jsonrpc-error
                         '((jsonrpc-error-code . -32603))))))
      (let ((err ($e! (t--render-math-document
                       entries 'mathml-by-mathjax nil)
                      'org-w3ctr-error)))
        ($s (string-prefix-p "MathJax document failed: " (cadr err)))
        ($s (string-search "-32603" (cadr err)))))
    (dolist (bad '(nil 42 [] ["a"] (:items [] :head "")
                       (:items ["a" "b"] :head "") (:items [42] :head "")
                       (:items ["a"]) (:items ["a"] :head 42)))
      (cl-letf (((symbol-function 't--jstools-available-p)
                 (lambda (_) t))
                ((symbol-function 't--jcall) (lambda (&rest _) bad)))
        ($e!l (t--render-math-document entries 'svg-by-mathjax nil)
              (list 'org-w3ctr-error
                    (format "Invalid MathJax document response: %S"
                            bad)))))
    ($n (t--jrpc--cache t--jstools))
    ;; A valid response returns the rendered items and stores :html-math-head.
    (let ((info (list :html-latex-preamble "")))
      (cl-letf (((symbol-function 't--jstools-available-p) (lambda (_) t))
                ((symbol-function 't--jcall)
                 (lambda (&rest _)
                   '(:items ["<svg/>"] :head "<style>.m{}</style>\n"))))
        ($l (t--render-math-document entries 'svg-by-mathjax info) ["<svg/>"])
        ($l (plist-get info :html-math-head) "<style>.m{}</style>\n")))
    ;; The timeout grows with the batch and caps at twelve times the base.
    (let ((t--jstools (t--jrpc-make "test-math" nil 10))
          timeouts)
      (cl-letf (((symbol-function 't--jstools-available-p) (lambda (_) t))
                ((symbol-function 't--jcall)
                 (lambda (_client _method params &optional timeout)
                   (push timeout timeouts)
                   (list :items
                         (make-vector (length (plist-get params :entries)) "ok")
                         :head ""))))
        (dolist (count '(1 200 2000))
          (t--render-math-document (make-vector count (aref entries 0))
                                   'mathml-by-mathjax nil)))
      (pcase-let ((`(,small ,medium ,large) (nreverse timeouts)))
        ($s (< small medium 120))
        ($s (= large 120))))
    ;; A synthetic TOC keyword with nil `:value' must not crash.
    ($n (t--latex-index-contents
         (list (list 'org-data nil (org-element-create 'keyword '(:key "TOC"))))
         nil))))

(ert-deftest t--latex-target-tag ()
  "Tests for `org-w3ctr--latex-target-tag'."
  (let ((numbers (make-hash-table :test #'equal))
        (seen (make-hash-table :test #'equal))
        (plain "<mtd id=\"mjx-eqn:a\">")
        (marked "<mtd id=\"mjx-eqn:a\" data-org-eqtarget=\"1\">"))
    ;; Reusing an id in the same batch must reuse its marker number.
    ($l (t--latex-target-tag plain 'mark numbers) marked)
    ($l (t--latex-target-tag plain 'mark numbers) marked)
    ($l (t--latex-target-tag "<g id='mjx-eqn:A'/>" 'mark numbers)
        "<g id='mjx-eqn:A' data-org-eqtarget=\"2\"/>")
    ($l (t--latex-target-tag plain 'finalize seen) plain)
    ($l (t--latex-target-tag "<g data-org-eqtarget='1'>" 'finalize seen)
        "<g>")
    ($l (t--latex-target-tag marked 'finalize seen) plain)
    ($l (t--latex-target-tag
         (concat "<g DATA-ORG-EQTARGET='1' title='a > b'"
                 " ID = 'mjx-eqn&#58;a'/>")
         'finalize seen)
        "<g title='a > b'/>")
    ($l (t--latex-target-tag "<g id=mjx-eqn:A data-org-eqtarget=2>"
                             'finalize seen)
        "<g id=mjx-eqn:A>")
    ;; Unquoted attributes on self-closing tags keep trailing `/'.
    ($l (t--latex-target-tag "<g id=mjx-eqn:a/b data-org-eqtarget=3/>"
                             'finalize seen)
        "<g id=mjx-eqn:a/b/>")
    ($l (t--latex-target-tag marked 'omit nil) "<mtd>")
    ($l (t--latex-target-tag plain 'omit nil) "<mtd>")))

(ert-deftest t--latex-equation-targets ()
  "Tests for `org-w3ctr--latex-equation-targets'."
  (let* ((numbers (make-hash-table :test #'equal))
         (plain "<mtd id=\"mjx-eqn:x\">")
         (marked "<mtd id=\"mjx-eqn:x\" data-org-eqtarget=\"1\">")
         (opaque (concat "<!-- " marked " -->"
                         "<script>const s='" marked "';</script>"
                         "<style>/* " marked " */</style>"
                         "<textarea>" marked "</textarea>"
                         "<![CDATA[" marked "]]>"
                         "<span title='" marked "'></span>"))
         (literal " text id=\"mjx-eqn:x\" data-org-eqtarget=\"1\" "))
    ($l (t--latex-equation-targets (concat literal plain) 'mark numbers)
        (concat literal marked))
    ($l (t--latex-equation-targets
         (concat opaque literal plain marked marked) 'finalize)
        (concat opaque literal plain plain "<mtd>"))
    ;; Direct rendering can return an equation ID without an internal marker.
    ($l (t--latex-equation-targets
         "<math id=\"ordinary\"><mi id=\"mjx-eqn:x\">x</mi></math>" 'omit)
        "<math id=\"ordinary\"><mi>x</mi></math>")
    ($l (t--latex-equation-targets
         (concat "<svg><title/>" marked "</svg>") 'omit)
        "<svg><title/><mtd></svg>")))

(ert-deftest t--latex-equation-targets-numbered-copies ()
  "Number targets across the batch and keep the first emitted copy."
  (let* ((numbers (make-hash-table :test #'equal))
         (rows (t--latex-equation-targets
                (concat "<mtd id='mjx-eqn:ab'></mtd>"
                        "<mtd id='mjx-eqn:cd'></mtd>")
                'mark numbers))
         (other (t--latex-equation-targets
                 "<g id='mjx-eqn:e'/>" 'mark numbers))
         (encoded-id "mjx-eqn&colon;a&#98;")
         (copy (string-replace "mjx-eqn:ab" encoded-id rows)))
    ($s (string-search "data-org-eqtarget=\"1\"" rows))
    ($s (string-search "data-org-eqtarget=\"2\"" rows))
    ($s (string-search "data-org-eqtarget=\"3\"" other))
    ($l (t--latex-equation-targets copy 'omit)
        "<mtd></mtd><mtd></mtd>")
    (dolist (order (list (list rows copy) (list copy rows)))
      (let ((out (t--latex-equation-targets
                  (apply #'concat other order) 'finalize))
            (first (if (equal (car order) rows)
                       "mjx-eqn:ab"
                     encoded-id)))
        ($l out (concat "<g id='mjx-eqn:e'/>"
                        "<mtd id='" first "'></mtd>"
                        "<mtd id='mjx-eqn:cd'></mtd>"
                        "<mtd></mtd><mtd></mtd>"))))))

(ert-deftest t--latex-document-cache-nested-export ()
  "Batch the body with its notes and render each metadata formula separately."
  (let (requests nested)
    (cl-letf (((symbol-function 't--jstools-available-p)
               (lambda (&rest _) t))
              ((symbol-function 't--jcall)
               (lambda (_client method params &optional _timeout)
                 ($q method 'renderMathDocument)
                 (let* ((prefix (plist-get params :preamble))
                        (inputs (mapcar (lambda (e) (plist-get e :tex))
                                        (plist-get params :entries))))
                   (push (cons prefix inputs) requests)
                   (list :items
                         (vconcat (mapcar
                                   (lambda (s) (concat "[" prefix ":" s "]"))
                                   inputs))
                         :head "")))))
      (let ((org-export-filter-latex-fragment-functions
             (list (lambda (html _backend _info)
                     ;; A nested export from the title still batches its body.
                     (when (and (not nested) (equal html "[outer:a]"))
                       (let ((org-export-filter-latex-fragment-functions
                              nil))
                         (setq nested
                               (org-export-string-as
                                "#+HTML_LATEX: inner\nText \\(x\\) and \\(y\\)."
                                'w3ctr t
                                '(:with-latex mathml-by-mathjax)))))
                     html))))
        (let ((outer
               (org-export-string-as
                (concat
                 "#+HTML_LINK_NAVBAR: "
                 "[[https://example.org][Go \\(n\\)]]\n"
                 "#+TITLE: Title \\(a\\)\n"
                 "#+SUBTITLE: \\(s\\)\n"
                 "#+AUTHOR: Writer \\(w\\)\n"
                 "#+LATEX: \\clearpage\n"
                 "#+HTML_LATEX: outer\n"
                 "* Heading \\(b\\)\n"
                 ":PROPERTIES:\n:CUSTOM_ID: h\n:END:\n"
                 "Text \\(x\\)[fn:n].\n\n"
                 "[fn:n] Used \\(c\\).\n\n"
                 "[fn:unused] Ignored \\(d\\).")
                'w3ctr nil
                '( :with-latex mathml-by-mathjax :with-author t
                   :html-license cc-by-4.0))))
          ($s (string-search "Go [outer:n]</a>" outer))
          ($s (string-search "Title [outer:a]" outer))
          ($s (string-search "Text [outer:x]" outer))
          ($s (string-search "Used [outer:c]" outer))
          ($s (string-search "Text [inner:x] and [inner:y]" nested))
          ($l (reverse requests)
              '(("outer" "b" "x" "c") ("outer" "n") ("outer" "a")
                ("inner" "x" "y") ("outer" "s")))))
      (org-export-string-as
       "#+HTML_LATEX: unused\nPath C:\\Users\\hello." 'w3ctr t
       '(:with-latex mathml-by-mathjax))
      (org-export-string-as
       "#+OPTIONS: title:nil\n#+TITLE: \\(z\\)\nText."
       'w3ctr nil
       '(:with-latex mathml-by-mathjax
                     :html-postamble nil))
      (let ((err ($e! (org-export-string-as
                       "#+OPTIONS: title:nil\n#+TITLE: \\(z\\)\nText."
                       'w3ctr nil
                       (list :with-latex 'mathml-by-mathjax
                             :html-postamble
                             (lambda (i)
                               (org-export-data (t--pget i :title) i))))
                      'org-w3ctr-error)))
        ($s (string-search "outside the document math scan"
                           (cadr err))))
      ($l (length requests) 5))))

(ert-deftest t-latex-client-document-setup ()
  "Put repeated #+HTML_LATEX lines before client-side math in the title."
  (let* ((doc (concat "#+TITLE: \\(\\myR\\)\n"
                      "#+HTML_LATEX: \\newcommand{\\myR}{R}\n"
                      "#+LATEX: \\clearpage\n"
                      "#+HTML_LATEX: % <&"))
         (html (org-export-string-as
                doc 'w3ctr nil '(:with-latex mathjax))))
    ($s (< (string-search "<body>" html)
           (string-search
            (concat "<div hidden>\\(\n\\newcommand{\\myR}{R}\n"
                    "% &lt;&amp;\n\\)</div>")
            html)
           (string-search "<h1 id=\"title\">\\(\\myR\\)</h1>" html))))
  (let ((html (org-export-string-as "#+HTML_LATEX: unused\nText." 'w3ctr nil
                                    '(:with-latex mathjax))))
    ($n (string-search t-mathjax-config html))
    ($n (string-search "<div hidden>" html)))
  ;; Raw LaTeX for ox-latex supplies no MathJax setup on its own.
  (let ((html (org-export-string-as "#+LATEX: \\clearpage\nText \\(x\\)."
                                    'w3ctr t '(:with-latex mathjax))))
    ($n (string-search "<div hidden>" html))
    ($n (string-search "\\clearpage" html)))
  ;; Client mode rejects `\)' in #+HTML_LATEX: (it closes the wrapper).
  ($e!l (org-export-string-as
         "#+HTML_LATEX: % note \\)\n#+HTML_LATEX: \\newcommand{\\R}{R}\nBody \\(\\R\\)."
         'w3ctr nil '(:with-latex mathjax))
        '(org-w3ctr-error
          "#+HTML_LATEX preamble must not contain \\) in client MathJax mode")))

(defmacro t-test-with-jstools (package &rest body)
  "Run BODY with a private jstools client for PACKAGE and clean it up."
  (declare (indent 1) (debug (form body)))
  `(let* ((name (make-temp-name "ox-w3ctr-test-jstools-"))
          (t--jstools (t--jrpc-make
                       name (t--jrpc--command t--jstools)
                       (t--jrpc--timeout t--jstools)
                       (t--jrpc--methods t--jstools))))
     (skip-unless (t--jstools-available-p ,package))
     (unwind-protect
         (progn ,@body)
       (t--jrpc-shutdown t--jstools)
       (dolist (pattern '("*%s events*" "*%s stderr*"
                          " *%s stderr*" " *%s output*"))
         (when-let* ((buffer (get-buffer (format pattern name))))
           (kill-buffer buffer))))))

(ert-deftest t--latex-document-cache-short-captions ()
  "Send short-caption math to MathJax only for the requested list."
  (t-test-with-jstools "mathjax"
    (dolist (case '(("tables" "listings" "| x |")
                    ("listings" "tables"
                     "#+begin_src text\nx\n#+end_src")))
      (pcase-let* ((`(,requested ,other ,block) case)
                   (doc (concat "Body \\(x\\).\n\n"
                                "#+CAPTION[\\eqref{missing}]: "
                                "Visible caption\n"
                                block "\n"))
                   (info '(:with-latex mathml-by-mathjax)))
        (dolist (prefix (list "" (format "#+TOC: %s\n" other)))
          ($s (string-search "Visible caption"
                             (org-export-string-as
                              (concat prefix doc) 'w3ctr t info))))
        ($s (string-search
             "unresolved equation reference"
             (error-message-string
              ($e! (org-export-string-as
                    (concat doc "#+TOC: " requested "\n")
                    'w3ctr t info)
                   'org-w3ctr-error))))))))

(ert-deftest t--latex-document-cache-short-caption-target ()
  "Reject a rendered equation target in a table's index-only short caption."
  (let ((doc (concat "#+TOC: tables\n#+NAME: sample\n"
                     "#+CAPTION[Short \\(x\\)]: Full caption\n| a |\n"))
        (opts '(:with-latex mathml-by-mathjax))
        (markup "<math><mi>x</mi></math>"))
    (cl-letf (((symbol-function 't--render-math-document)
               (lambda (entries _mode _info)
                 ($l (mapcar (lambda (e) (plist-get e :tex)) entries) '("x"))
                 (vector markup))))
      ($s (string-search (concat "<a href=\"#sample\">Short " markup "</a>")
                         (org-export-string-as doc 'w3ctr t opts)))
      (setq markup "<math id=\"mjx-eqn:x\"><mi>x</mi></math>")
      (let ((err ($e! (org-export-string-as doc 'w3ctr t opts)
                      'org-w3ctr-error)))
        ($s (string-match-p "Equation target in index-only math.*: x\\'"
                            (cadr err)))))))

(ert-deftest t--latex-document-cache-index-labels ()
  "Reject equation targets, but allow math and references in indexes."
  (t-test-with-jstools "mathjax"
    (let ((body (concat "\n\\begin{equation}\n"
                        "x=1\\label{body}\n\\end{equation}\n"))
          (labeled "x\\tag{T}\\label{only}"))
      (dolist (mode '(mathml-by-mathjax svg-by-mathjax))
        (let ((opts (list :with-latex mode :with-toc nil)))
          (dolist (template
                   (list (concat
                          "#+TOC: headlines\n* Plain\n"
                          ":PROPERTIES:\n"
                          ":CUSTOM_ID: h\n"
                          ":ALT_TITLE: %s\n:END:\n")
                         "#+TOC: tables\n#+CAPTION[%s]: Full\n| x |\n"
                         (concat
                          "#+TOC: listings\n#+CAPTION[%s]: Full\n"
                          "#+begin_src text\nx\n#+end_src\n")))
            (let* ((src (format template "\\(u+v\\) See \\eqref{body}"))
                   (html (org-export-string-as
                          (concat src body) 'w3ctr nil opts)))
              ($s (string-match-p "See[ \n]+(1)" html))
              ($s (string-search "id=\"mjx-eqn:body\"" html)))
            ;; A target is illegal even with no references.  A tag alone
            ;; can generate a target.
            (dolist (case (list (list labeled "")
                                (list labeled "\nSee \\eqref{only}.")
                                (list "x\\tag{T}" "")))
              (pcase-let* ((`(,tex ,suffix) case)
                           (field (format
                                   template (concat "$$" tex "$$")))
                           (doc (concat field body suffix))
                           (err ($e! (org-export-string-as
                                      doc 'w3ctr nil opts)
                                     'org-w3ctr-error)))
                ($s (string-search "Equation target in index-only math"
                                   (cadr err)))
                ($s (string-search tex (cadr err)))))))))))

(ert-deftest t--latex-document-cache-hidden-index-math ()
  "Skip index-only math in hidden headings and unused footnotes."
  (let ((org-footnote-section "Footnotes")
        (doc ($c "#+TOC: tables\n#+TOC: listings\n\nBody \\(z\\).\n"
                 "* Footnotes\n[fn:n] Text.\n\n"
                 "#+caption[\\(t\\)]: Table\n| a |\n\n"
                 "#+caption[\\(s\\)]: Code\n#+begin_src text\nx\n#+end_src\n"
                 "** Hidden\n:PROPERTIES:\n:ALT_TITLE: \\(h\\)\n:END:\n"))
        seen)
    (cl-letf (((symbol-function 't--render-math-document)
               (lambda (entries _mode _info)
                 (mapc (lambda (entry) (push (plist-get entry :tex) seen)) entries)
                 (make-vector (length entries) "<math></math>"))))
      (org-export-string-as doc 'w3ctr t '(:with-latex mathml-by-mathjax :with-toc t))
      ($l seen '("z")))))

(ert-deftest t--latex-document-cache-alt-title-visibility ()
  "Use ALT_TITLE only for headings in an automatic or explicit TOC."
  (t-test-with-jstools "mathjax"
    (let* ((doc (concat "* First\n:PROPERTIES:\n"
                        ":CUSTOM_ID: one\n:END:\n"
                        "** Nested\n:PROPERTIES:\n:CUSTOM_ID: two\n"
                        ":ALT_TITLE: \\eqref{missing}\n:END:\n"
                        "Body \\(x\\).\n"))
           (opts '(:with-latex mathml-by-mathjax)))
      (dolist (request '("#+OPTIONS: toc:nil" "#+OPTIONS: toc:1"
                         "#+OPTIONS: toc:nil\n#+TOC: headlines 1"))
        ($s (string-search "Body " (org-export-string-as
                                    (concat request "\n" doc)
                                    'w3ctr nil opts))))
      (let ((local (concat "#+OPTIONS: toc:nil\n" doc
                           "* Other\n:PROPERTIES:\n"
                           ":CUSTOM_ID: other\n:END:\n"
                           "#+TOC: headlines local\n"
                           "** Child\n:PROPERTIES:\n:CUSTOM_ID: child\n"
                           ":ALT_TITLE: Local \\(y\\)\n:END:\n")))
        ($s (string-search
             "Local <math"
             (org-export-string-as local 'w3ctr nil opts))))
      (dolist (request '("#+OPTIONS: toc:t"
                         "#+OPTIONS: toc:nil\n#+TOC: headlines 2"))
        ($s (string-search "unresolved equation reference"
                           (error-message-string
                            ($e! (org-export-string-as
                                  (concat request "\n" doc)
                                  'w3ctr nil opts)
                                 'org-w3ctr-error))))))))

(ert-deftest t--latex-document-cache-table-el-caption ()
  "Scan only the caption displayed in the table.el index."
  (t-test-with-jstools "mathjax"
    (let ((table "+-----+-----+\n| a   | b   |\n+-----+-----+\n")
          (full ": Hidden \\eqref{missing}\n")
          (opts '(:with-latex mathml-by-mathjax)))
      (dolist (index '("" "#+TOC: listings\n"))
        ($s (string-search "Body " (org-export-string-as
                                    (concat index "Body \\(x\\).\n\n"
                                            "#+CAPTION" full table)
                                    'w3ctr t opts))))
      (let ((src (concat
                  "#+TOC: tables\n#+CAPTION[Short \\(x\\)]"
                  full table)))
        ($s (string-search "Short <math"
                           (org-export-string-as src 'w3ctr t opts))))
      ($s (string-search "unresolved equation reference"
                         (error-message-string
                          ($e! (org-export-string-as
                                (concat
                                 "#+TOC: tables\n#+CAPTION" full table)
                                'w3ctr t opts)
                               'org-w3ctr-error)))))))

(ert-deftest t--latex-document-cache-metadata ()
  "Keep template formulas independent of body labels and each other."
  (t-test-with-jstools "mathjax"
    (let ((body "\\begin{equation}\nx=1 \\label{energy}\n\\end{equation}")
          (hidden "#+HTML_LINK_NAVBAR: \\eqref{missing}\nBody \\(x\\).")
          (t-head-include-style nil)
          (t-include-fixup-js nil))
      (dolist (mode '(mathml-by-mathjax svg-by-mathjax))
        (let ((opts (list :with-latex mode)))
          (dolist (field '("TITLE" "SUBTITLE" "HTML_LINK_NAVBAR"))
            (let ((ref (format "#+%s: See \\eqref{energy}\n%s" field body))
                  (tag (format "#+%s: $$x\\tag{T}\\label{tagged}$$\nText." field)))
              ($s (string-search "unresolved equation reference"
                                 (cadr ($e! (org-export-string-as ref 'w3ctr nil opts)
                                            'org-w3ctr-error))))
              ($s (string-search "Equation target in metadata"
                                 (cadr ($e! (org-export-string-as tag 'w3ctr nil opts)
                                            'org-w3ctr-error))))))
          ;; A definition in one fragment cannot leak into the next.
          ($s (string-search
               "Undefined control sequence"
               (cadr ($e! (org-export-string-as
                           "#+TITLE: \\(\\newcommand{\\localx}{x}1\\) \\(\\localx\\)\nText."
                           'w3ctr nil opts)
                          'org-w3ctr-error))))
          (let ((t-link-navbar "See \\eqref{energy}"))
            ($e! (org-export-string-as body 'w3ctr nil opts) 'org-w3ctr-error))
          ($s (string-search "Body " (org-export-string-as hidden 'w3ctr t opts)))
          (dolist (renderer '(nil (lambda (_i) "<nav>Custom</nav>")))
            ($s (string-search
                 "Body " (org-export-string-as
                          hidden 'w3ctr nil
                          (cons :html-navbar-format-function
                                (cons renderer opts)))))))))))

(ert-deftest t--latex-document-cache-live ()
  "Resolve a forward reference and reuse title math via the helper."
  (t-test-with-jstools "mathjax"
    (let ((doc (concat
                "#+TITLE: Doc \\(\\docmark\\)\n"
                "Before \\eqref{energy}.\n"
                "#+HTML_LATEX: \\newcommand{\\docmark}{X}\n"
                "* Heading \\ref{energy}\n"
                ":PROPERTIES:\n:CUSTOM_ID: sec\n:END:\n"
                "\\begin{equation}\n"
                "\\docmark=1 \\label{energy}\n"
                "\\end{equation}")))
      (dolist (mode '(mathml-by-mathjax svg-by-mathjax))
        (let ((html (org-export-string-as
                     doc 'w3ctr nil
                     (list :with-latex mode
                           :html-postamble
                           (lambda (i)
                             (org-export-data (t--pget i :title) i))))))
          ($s (string-search
               "Before <a href=\"#mjx-eqn%3Aenergy\">(1)</a>." html))
          ($s (string-search "id=\"mjx-eqn:energy\"" html))
          ;; Rendering an inline title last must keep the display style.
          ($s (string-search (if (eq mode 'svg-by-mathjax)
                                 ".math-display {" "math[display=\"block\"] {")
                             html))
          (with-temp-buffer
            (insert html)
            ($l (count-matches (if (eq mode 'svg-by-mathjax)
                                   "Doc <svg" "Doc <math")
                               (point-min) (point-max))
                2))
          ($s (string-search "Heading 1</a>" html))
          ($s (string-search "Undefined control sequence"
                             (error-message-string
                              ($e! (org-export-string-as
                                    "Text \\(\\docmark\\)." 'w3ctr t
                                    (list :with-latex mode))
                                   'org-w3ctr-error)))))))))

(ert-deftest t--latex-document-cache-copied-target ()
  "Keep a copied equation target on the visible heading only."
  (skip-unless (libxml-available-p))
  (t-test-with-jstools "mathjax"
    (let ((doc (concat "#+OPTIONS: toc:t\nSee \\eqref{proof}.\n"
                       "* Result $$x\\tag{A}\\label{proof}$$\n"
                       ":PROPERTIES:\n"
                       ":CUSTOM_ID: result\n:END:\nText."))
          (id "mjx-eqn:proof")
          (postamble
           (lambda (info)
             (let* ((head (org-element-map
                              (t--pget info :parse-tree) 'headline
                            #'identity nil t))
                    (copy (substring-no-properties
                           (org-export-data
                            (org-element-property :title head) info))))
               ;; The callback sees the id before finalization.
               ($s (with-temp-buffer
                     (insert copy)
                     (dom-by-id
                      (libxml-parse-html-region (point-min) (point-max))
                      "^mjx-eqn:proof$")))
               (concat "<footer>"
                       (string-replace
                        "mjx-eqn:proof" "mjx-eqn:pro&#111;f" copy)
                       "</footer>")))))
      (dolist (mode '(mathml-by-mathjax svg-by-mathjax))
        (let* ((html (org-export-string-as
                      doc 'w3ctr nil
                      (list :with-latex mode
                            :html-postamble postamble)))
               (tree (with-temp-buffer
                       (insert html)
                       (libxml-parse-html-region (point-min)
                                                 (point-max))))
               (targets (dom-by-id tree (concat "^" id "$")))
               (link (seq-find (lambda (a) (equal (dom-text a) "(A)"))
                               (dom-by-tag tree 'a))))
          ($l (length targets) 1)
          ($l (url-unhex-string (dom-attr link 'href)) (concat "#" id))
          ($s (seq-some (lambda (h)
                          (memq (car targets) (dom-by-id h ".")))
                        (dom-by-tag tree 'h2)))
          ($s (string-search
               "Result" (dom-texts (car (dom-by-tag tree 'footer)))))
          ($n (string-search "data-org-eqtarget" html)))))))

(ert-deftest t--latex-custom-output ()
  "Tests for `org-w3ctr--latex-custom-output'."
  ($e!l (t--latex-custom-output "x" '(:html-math-custom-format-function 13))
        '(org-w3ctr-error "Invalid :html-math-custom-format-function: 13"))
  ;; A callable renderer's own error must reach the caller unchanged.
  ($e!l (t--latex-custom-output
         "x" (list :html-math-custom-format-function
                   (lambda (_frag _info) (error "Math failed"))))
        '(error "Math failed")))

(ert-deftest t--format-latex ()
  "Tests for `org-w3ctr--format-latex'."
  ;; nil and verbatim return nil: ox.el handles both modes before the
  ;; back-end runs.  Org prunes math under nil and expands it into
  ;; plain text under `verbatim'.  Direct calls exercise both cases.
  ($n (t--format-latex "$x$" nil nil))
  ($n (t--format-latex "$x$" 'verbatim nil))
  ;; Only the seven supported modes are safe file-local values.
  (let ((pred (get 't-with-latex 'safe-local-variable)))
    (dolist (v '(nil verbatim mathjax t mathml-by-mathjax
                     svg-by-mathjax custom))
      ($s (funcall pred v)))
    ($n (funcall pred 'bogus)))
  ;; mathjax normalizes the delimiters and HTML-escapes <, >, & for
  ;; client-side MathJax, and the legacy t alias behaves the same
  ($l (t--format-latex "$x$" 'mathjax nil) "\\(x\\)")
  ($l (t--format-latex "$x$" t nil) "\\(x\\)")
  ($l (t--format-latex "$a < b > c & d$" 'mathjax nil)
      "\\(a &lt; b &gt; c &amp; d\\)")
  ;; custom calls the format function on the fragment and INFO
  (let* (got
         (renderer (lambda (f i) (setq got (list f i)) "<M>"))
         (info (list :html-math-custom-format-function renderer)))
    ($l (t--format-latex "$a<b$" 'custom info) "<M>")
    ($l got (list "$a<b$" info)))
  ;; A custom nil or blank result does not increment the math count.
  (let ((info (list :html-math-custom-format-function
                    (lambda (_f _i) nil))))
    ($n (t--format-latex "$x$" 'custom info))
    ($n (t--pget info :html-math-count)))
  (let ((info (list :html-math-custom-format-function
                    (lambda (_f _i) "  "))))
    ($l (t--format-latex "$x$" 'custom info) "  ")
    ($n (t--pget info :html-math-count)))
  ($e!l (t--format-latex "$a<b$" 'custom nil)
        '(org-w3ctr-error "Invalid :html-math-custom-format-function: nil"))
  ($l (t--format-latex "$a<b$" 'custom
                       (list :html-math-custom-format-function
                             #'t-math-custom-default-format-function))
      "$a&lt;b$")
  (let ((info (list :html-math-custom-format-function
                    (lambda (_f _i) 42))))
    ($e!l (t--format-latex "$x$" 'custom info)
          '(org-w3ctr-error
            "Custom LaTeX renderer returned a non-string: 42")))
  ;; Without a parse tree, render an independent one-entry document.
  (cl-flet ((request (mode frag &optional display)
              (let ((info (list :html-latex-preamble "setup")) got)
                (cl-letf (((symbol-function 't--jstools-available-p)
                           (lambda (_) t))
                          ((symbol-function 't--jcall)
                           (lambda (client method params _timeout)
                             ($q client t--jstools)
                             ($q method 'renderMathDocument)
                             (setq got params)
                             '(:items ["<M>"] :head ""))))
                  ($l (t--format-latex frag mode info display) "<M>"))
                got)))
    ($l (request 'mathml-by-mathjax "$a < b$" t)
        '(:format "mathml" :preamble "setup"
                  :entries [(:tex "a < b" :display :json-false
                                  :reference :json-false :line nil)]))
    ($l (request 'svg-by-mathjax
                 "\\begin{equation}\nx=1\n\\end{equation}" t)
        '(:format "svg" :preamble "setup"
                  :entries
                  [(:tex "\\begin{equation}\nx=1\n\\end{equation}"
                         :display t :reference :json-false
                         :line nil)])))
  ;; any other mode signals org-w3ctr-error
  ($e!l (t--format-latex "$x$" 'bogus nil)
        '(org-w3ctr-error "Unknown LaTeX mode: bogus")))

(ert-deftest t--format-latex-math-count ()
  "Count rendered math, excluding plain text and failed RPCs."
  ;; Bare commands and blank delimiters are plain text.  They bypass
  ;; the renderers and leave the math count unchanged.
  (let* (called
         (info (list :with-latex 'mathjax
                     :html-math-custom-format-function
                     (lambda (_f _i) (setq called t) "<C>"))))
    (cl-letf (((symbol-function 't--jstools-available-p) (lambda (_) t))
              ((symbol-function 't--jcall)
               (lambda (&rest _) (setq called t) '(:items ["<M>"] :head ""))))
      ($l (t--format-latex "\\eqref{x}" 'custom info) "\\eqref{x}")
      ($l (t--format-latex "\\Users" 'mathjax info) "\\Users")
      ($l (t--format-latex "\\cmd{a < b}" 'mathml-by-mathjax info)
          "\\cmd{a &lt; b}")
      ($l (t--format-latex "\\cmd{a & b}" 'svg-by-mathjax info)
          "\\cmd{a &amp; b}")
      ($l (t--format-latex "\\cmd{a < b}" 'custom info)
          "\\cmd{a &lt; b}")
      ($l (t--format-latex "\\(\\)" 'mathjax info) "\\(\\)")
      ($l (t--format-latex "\\[  \\]" 'mathml-by-mathjax info)
          "\\[  \\]")
      ($l (t--format-latex "$$$$" 'svg-by-mathjax info) "$$$$")
      ($l (t--format-latex "\\(\\)" 'custom info) "\\(\\)")
      ($l (t--format-latex "  " 'custom info t) "  ")
      ($n called)
      ($n (t--pget info :html-math-count))
      ;; Count both fragments and environments.
      ($l (t--format-latex "$x$" 'mathjax info) "\\(x\\)")
      ($l (t--pget info :html-math-count) 1)
      ($l (t--format-latex "$x$" 'mathml-by-mathjax info) "<M>")
      ($l (t--pget info :html-math-count) 2)
      ($l (t--format-latex "\\begin{equation}\nx=1\n\\end{equation}"
                           'svg-by-mathjax info t)
          "<M>")
      ($l (t--pget info :html-math-count) 3)
      ($l (t--format-latex "$x$" 'custom info) "<C>")
      ($l (t--pget info :html-math-count) 4)
      ($l (t--format-latex "\\begin{equation}\nx=1\n\\end{equation}"
                           'custom info t)
          "<C>")
      ($l (t--pget info :html-math-count) 5)))
  ;; An RPC error does not increment `:html-math-count'.
  (let ((info (list :with-latex 'svg-by-mathjax)))
    (cl-letf (((symbol-function 't--jstools-available-p) (lambda (_) t))
              ((symbol-function 't--jcall) (lambda (&rest _) 42)))
      ($e!l (t--format-latex "$x$" 'svg-by-mathjax info)
            '(org-w3ctr-error "Invalid MathJax document response: 42"))
      ($n (t--pget info :html-math-count)))))

;;;; TOC entry backend

(ert-deftest t--toc-latex-fragment ()
  "Tests for `org-w3ctr--toc-latex-fragment'."
  ($l (t--toc-latex-fragment '(latex-fragment nil) nil
                             '(:with-latex svg-by-mathjax))
      "")
  ;; Delimited server math strips SVG <a> wrappers and MathML hrefs
  ;; while preserving <use xlink:href> and literal text.
  (let* ((frag '(latex-fragment (:value "\\(\\eqref{eq1}\\)")))
         (svg ($c "<svg><g><a href=\"#mjx-eqn%3Aeq1\">"
                  "<use xlink:href=\"#MJX-1-A\"></use></a></g></svg>"))
         (mml ($c "<math><mrow href=\"#mjx-eqn%3Aeq1\">"
                  "<mtext>href=\"keep\"</mtext></mrow></math>"))
         (cache (make-hash-table :test #'eq)))
    (puthash frag svg cache)
    ($l (t--toc-latex-fragment frag nil
                               (list :with-latex 'svg-by-mathjax
                                     :parse-tree '(org-data nil)
                                     :html-latex-cache cache))
        "<svg><g><use xlink:href=\"#MJX-1-A\"></use></g></svg>")
    (puthash frag mml cache)
    ($l (t--toc-latex-fragment frag nil
                               (list :with-latex 'mathml-by-mathjax
                                     :parse-tree '(org-data nil)
                                     :html-latex-cache cache))
        "<math><mrow><mtext>href=\"keep\"</mtext></mrow></math>")))

(ert-deftest t--toc-entry-channel-assumptions ()
  "The TOC-entry swap in `org-w3ctr--build-toc' leans on ox.el internals.

Guard the cheap properties the swap relies on, so an Org version bump
that changes them fails here instead of corrupting a TOC silently."
  ;; Org reads the three swapped slots directly from INFO.  Keep them
  ;; uncached so both Org and the TOC renderer see the same values
  ;; throughout the temporary backend switch.
  ($n (memq :back-end t--oinfo-cache-props))
  ($n (memq :translate-alist t--oinfo-cache-props))
  ($n (memq :exported-data t--oinfo-cache-props))
  ;; The TOC-entry backend is unnamed, so filters get nil -- the same
  ;; as through `org-export-data-with-backend'.
  ($n (org-export-backend-name t--toc-entry-backend))
  ;; Its full table puts the overrides before the inherited transcoders,
  ;; which `org-export-transcoder' picks with `assq'.  The link override
  ;; is a compiled function here, not a symbol, so check it is a function
  ;; and not the w3ctr link transcoder.
  ($s (functionp (cdr (assq 'link t--toc-entry-translate-alist))))
  ($nq (cdr (assq 'link t--toc-entry-translate-alist)) 't-link)
  ($l (cdr (assq 'footnote-reference t--toc-entry-translate-alist))
      'ignore)
  ($l (cdr (assq 'target t--toc-entry-translate-alist))
      'ignore)
  ($s (functionp (cdr (assq 'radio-target t--toc-entry-translate-alist))))
  ;; The w3ctr transcoders still follow the overrides.
  ($l (cdr (assq 'plain-text t--toc-entry-translate-alist))
      't-plain-text))

;;;; TOC assembly

(ert-deftest t--get-info-toc-element ()
  "Tests for `org-w3ctr--get-info-toc-element'."
  ($l (t--get-info-toc-element '(:html-toc-element ul)) "ul")
  ($l (t--get-info-toc-element '(:html-toc-element ol)) "ol")
  ($e! (t--get-info-toc-element '(:html-toc-element dl)) 'org-w3ctr-error))

(ert-deftest t--toc-alist-to-text ()
  "Tests for `org-w3ctr--toc-alist-to-text'."
  (let ((info '(:html-toc-element ul)))
    ;; A flat list at the top level.
    ($l (t--toc-alist-to-text '(("a" . 1) ("b" . 1)) info t)
        "\n<ul class=\"toc\">\n<li>a</li>\n<li>b</li>\n</ul>\n")
    ;; Entering a deeper level nests a list.
    ($l (t--toc-alist-to-text '(("a" . 1) ("b" . 2)) info t)
        ($c "\n<ul class=\"toc\">\n<li>a\n<ul class=\"toc\">\n<li>b"
            "</li>\n</ul>\n</li>\n</ul>\n"))
    ;; Leaving a level closes it before the entry.
    ($l (t--toc-alist-to-text '(("a" . 1) ("b" . 2) ("c" . 1)) info t)
        ($c "\n<ul class=\"toc\">\n<li>a\n<ul class=\"toc\">\n<li>b"
            "</li>\n</ul>\n</li>\n<li>c</li>\n</ul>\n"))
    ;; The two cases of Org commit 332695e85, where the scope semantics
    ;; was fixed upstream.
    ($l (t--toc-alist-to-text '(("1" . 1) ("1.1" . 2) ("2" . 1)) info t)
        ($c "\n<ul class=\"toc\">\n<li>1\n<ul class=\"toc\">\n"
            "<li>1.1</li>\n</ul>\n</li>\n<li>2</li>\n</ul>\n"))
    ;; A first entry below the top level wraps in empty lists.
    ($l (t--toc-alist-to-text '(("1" . 2) ("1.1" . 3) ("2" . 1)) info t)
        ($c "\n<ul class=\"toc\">\n<li>\n<ul class=\"toc\">\n<li>1\n"
            "<ul class=\"toc\">\n<li>1.1</li>\n</ul>\n</li>\n</ul>\n"
            "</li>\n<li>2</li>\n</ul>\n"))
    ;; Without top, the shallowest entry's level sets the base depth.
    ($l (t--toc-alist-to-text '(("a" . 3)) info)
        "\n<ul class=\"toc\">\n<li>a</li>\n</ul>\n")
    ;; A later entry shallower than the first stays balanced.
    ($l (t--toc-alist-to-text '(("Deep" . 3) ("Shallow" . 2)) info)
        ($c "\n<ul class=\"toc\">\n<li>\n<ul class=\"toc\">\n"
            "<li>Deep</li>\n</ul>\n</li>\n<li>Shallow</li>\n</ul>\n"))))

(ert-deftest t--build-toc ()
  "Tests for `org-w3ctr--build-toc'."
  (cl-letf (((symbol-function 'org-export-collect-headlines)
             (lambda (_i _d &optional _s) '(h1 h2)))
            ((symbol-function 'org-export-get-relative-level)
             (lambda (h _i) (if (eq h 'h1) 1 2))))
    ($l (t--build-toc 2 (list :html-toc-element 'ul
                              :html-toc-headline-format-function
                              (lambda (h _i) (symbol-name h))))
        ($c "\n<ul class=\"toc\">\n<li>h1\n<ul class=\"toc\">\n<li>h2"
            "</li>\n</ul>\n</li>\n</ul>\n")))
  ;; No headline in range, no table.
  (cl-letf (((symbol-function 'org-export-collect-headlines)
             (lambda (_i _d &optional _s) nil)))
    ($n (t--build-toc 2 (list :html-toc-element 'ul))))
  ;; A formatter is required only when there are entries.
  (cl-letf (((symbol-function 'org-export-collect-headlines)
             (lambda (_i _d &optional _s) '(h1)))
            ((symbol-function 'org-export-get-relative-level)
             (lambda (_h _i) 1)))
    ($e!l (t--build-toc 2 (list :html-toc-element 'ul))
          '(org-w3ctr-error "Invalid :html-toc-headline-format-function: nil"))
    ($l (t--build-toc 2 (list :html-toc-element 'ul
                              :html-toc-headline-format-function
                              (lambda (h _i) (format "HOOK %s" h))))
        "\n<ul class=\"toc\">\n<li>HOOK h1</li>\n</ul>\n"))
  ;; SCOPE also shifts the nesting start: a scoped table begins one
  ;; level below its first entry, a full one at level zero.
  (cl-letf (((symbol-function 'org-export-collect-headlines)
             (lambda (_i _d &optional _s) '(h1)))
            ((symbol-function 'org-export-get-relative-level)
             (lambda (_h _i) 2)))
    (let ((info (list :html-toc-element 'ul
                      :html-toc-headline-format-function
                      (lambda (h _i) (symbol-name h)))))
      ($l (t--build-toc 2 info)
          ($c "\n<ul class=\"toc\">\n<li>\n<ul class=\"toc\">\n"
              "<li>h1</li>\n</ul>\n</li>\n</ul>\n"))
      ($l (t--build-toc 2 info 'scope-el)
          "\n<ul class=\"toc\">\n<li>h1</li>\n</ul>\n"))
    ;; Invalid hook or non-string entry result signals org-w3ctr-error.
    ($e! (t--build-toc 2 (list :html-toc-element 'ul
                               :html-toc-headline-format-function "bad"))
         'org-w3ctr-error)
    ($e! (t--build-toc 2 (list :html-toc-element 'ul
                               :html-toc-headline-format-function
                               (lambda (_h _i) nil)))
         'org-w3ctr-error)
    ($e! (t--build-toc 2 (list :html-toc-element 'ul
                               :html-toc-headline-format-function
                               (lambda (_h _i) 42)))
         'org-w3ctr-error)))

(ert-deftest t--build-toc-footnote-section ()
  "Omit descendants of a suppressed footnote heading from both TOCs."
  (let* ((org-footnote-section "Footnotes")
         (doc ($c "#+TOC: headlines\n* Footnotes\n** Hidden\n"
                  ":PROPERTIES:\n:CUSTOM_ID: hidden\n:END:\nBody."))
         (html (org-export-string-as doc 'w3ctr t '(:with-toc t))))
    ($n (string-search "class=\"toc\"" html))
    ($n (string-search "#hidden" html))))

(ert-deftest t--build-toc-restores-channel-slots ()
  "`org-w3ctr--build-toc' restores the swapped channel slots."
  (with-temp-buffer
    (insert "* One\n")
    (org-mode)
    (let* ((env (org-export-get-environment 'w3ctr))
           (tree (org-element-parse-buffer))
           (backend (org-export-get-backend 'w3ctr))
           (alist (org-export-get-all-transcoders 'w3ctr))
           (make-info
            (lambda ()
              (org-combine-plists
               env
               (list :parse-tree tree
                     :back-end backend
                     :translate-alist alist
                     :exported-data (make-hash-table :test 'eq)
                     :internal-references nil)))))
      ;; Normal return: the three slots come back unchanged.
      (let* ((info (funcall make-info))
             (hash (plist-get info :exported-data)))
        (t--build-toc 1 info)
        ($q (plist-get info :back-end) backend)
        ($q (plist-get info :translate-alist) alist)
        ($q (plist-get info :exported-data) hash))
      ;; A signal mid-loop still restores them.
      (let* ((info (funcall make-info))
             (hash (plist-get info :exported-data)))
        (plist-put info :html-toc-headline-format-function
                   (lambda (_h _i) (error "boom")))
        ($e! (t--build-toc 1 info))
        ($q (plist-get info :back-end) backend)
        ($q (plist-get info :translate-alist) alist)
        ($q (plist-get info :exported-data) hash)))))

(ert-deftest t--build-toc-keeps-oinfo-pid ()
  "`org-w3ctr--build-toc' keeps INFO's identity, so OINFO pids stay put.

A title rendered for the TOC reads cached keys through the same INFO
plist, so the cache hits and the oclosure's pid does not flip."
  (skip-unless t--oinfo-cache-p)
  (with-temp-buffer
    (insert "* One\n")
    (org-mode)
    (let* ((info (org-combine-plists
                  (org-export-get-environment 'w3ctr)
                  (list :parse-tree (org-element-parse-buffer)
                        :back-end (org-export-get-backend 'w3ctr)
                        :translate-alist (org-export-get-all-transcoders 'w3ctr)
                        :exported-data (make-hash-table :test 'eq)
                        :internal-references nil)))
           (o (t--oinfo-oget :with-smart-quotes)))
      (t--pget info :with-smart-quotes)
      ($q (t--oinfo--pid o) info)
      (t--build-toc 1 info)
      ($q (t--oinfo--pid o) info))))

(ert-deftest t--build-table-of-contents ()
  "Tests for `org-w3ctr--build-table-of-contents'."
  (let (seen)
    (cl-letf (((symbol-function 't--build-toc)
               (lambda (d _i &optional _s) (setq seen d) "TOC")))
      ;; The depth comes from :with-toc; t passes nil (unlimited).
      ($l (t--build-table-of-contents
           '( :with-toc 2 :html-toplevel-hlevel 3
              :html-toc-title "Table of Contents"))
          "<nav id=\"toc\">\n<h3>Table of Contents</h3>TOC</nav>\n")
      ($l seen 2)
      ($l (t--build-table-of-contents
           '(:with-toc t :html-toplevel-hlevel 2 :html-toc-title "TOC"))
          "<nav id=\"toc\">\n<h2>TOC</h2>TOC</nav>\n")
      ($n seen)
      ;; Invalid :html-toplevel-hlevel signals org-w3ctr-error.
      ($e! (t--build-table-of-contents
            '(:with-toc 2 :html-toplevel-hlevel 1))
           'org-w3ctr-error)))
  ;; A missing title falls back to `org-w3ctr-toc-title'.
  (cl-letf (((symbol-function 't--build-toc)
             (lambda (_d _i &optional _s) "TOC")))
    ($l (t--build-table-of-contents '(:with-toc 2 :html-toplevel-hlevel 3))
        "<nav id=\"toc\">\n<h3>Table of Contents</h3>TOC</nav>\n"))
  ;; No entries, no block.
  (cl-letf (((symbol-function 't--build-toc) (lambda (_d _i &optional _s) nil)))
    ($n (t--build-table-of-contents
         '( :with-toc 2 :html-toplevel-hlevel 3
            :html-toc-title "Table of Contents"))))
  ;; A nil :with-toc means no table at all: the builder is not even
  ;; asked (its nil depth means "unlimited" instead).
  (cl-letf (((symbol-function 't--build-toc)
             (lambda (_d _i &optional _s) "TOC")))
    ($n (t--build-table-of-contents
         '( :with-toc nil :html-toplevel-hlevel 3
            :html-toc-title "Table of Contents")))))

(ert-deftest t--build-table-of-contents-title ()
  "Treat the TOC title as plain text without escaping entry HTML."
  (let ((doc "* Heading\n:PROPERTIES:\n:CUSTOM_ID: h\n:END:\n")
        (t-toc-title "A & B <code>"))
    (dolist (options '(nil (:html-toc-title "A & B <code>")))
      (let* ((t-toc-title (if options "Overridden" t-toc-title))
             (out (org-export-string-as
                   doc 'w3ctr t (append options '(:with-toc t :section-numbers nil)))))
        ($s (string-search "<h2>A &amp; B &lt;code&gt;</h2>" out))
        ($s (string-search "<a href=\"#h\">Heading</a>" out))))
    ($e!l (org-export-string-as doc 'w3ctr t '(:with-toc t :html-toc-title 42))
          '(org-w3ctr-error "Invalid :html-toc-title: 42"))))

(ert-deftest t--list-of-elements ()
  "Tests for `org-w3ctr--list-of-elements'."
  (cl-letf (((symbol-function 'org-export-get-caption)
             (lambda (_e &optional _s) "CAP"))
            ((symbol-function 'org-export-data) (lambda (c _i) c))
            ((symbol-function 't--element-id)
             (lambda (_e _i &optional _n) "id")))
    ($l (t--list-of-elements (lambda (_i) '(e1)) nil)
        "<ul class=\"index\">\n<li><a href=\"#id\">CAP</a></li>\n</ul>"))
  ;; Without a label the entry is plain text.
  (cl-letf (((symbol-function 'org-export-get-caption)
             (lambda (_e &optional _s) "CAP"))
            ((symbol-function 'org-export-data) (lambda (c _i) c))
            ((symbol-function 't--element-id)
             (lambda (_e _i &optional _n) nil)))
    ($l (t--list-of-elements (lambda (_i) '(e1)) nil)
        "<ul class=\"index\">\n<li>CAP</li>\n</ul>"))
  ;; The short caption wins over the full one.
  (cl-letf (((symbol-function 'org-export-get-caption)
             (lambda (_e &optional short) (if short "SHORT" "FULL")))
            ((symbol-function 'org-export-data) (lambda (c _i) c))
            ((symbol-function 't--element-id)
             (lambda (_e _i &optional _n) nil)))
    ($l (t--list-of-elements (lambda (_i) '(e1)) nil)
        "<ul class=\"index\">\n<li>SHORT</li>\n</ul>"))
  ;; Without a short caption, the full one is used.
  (cl-letf (((symbol-function 'org-export-get-caption)
             (lambda (_e &optional short) (unless short "FULL")))
            ((symbol-function 'org-export-data) (lambda (c _i) c))
            ((symbol-function 't--element-id)
             (lambda (_e _i &optional _n) nil)))
    ($l (t--list-of-elements (lambda (_i) '(e1)) nil)
        "<ul class=\"index\">\n<li>FULL</li>\n</ul>"))
  ;; No entries, no list.
  ($n (t--list-of-elements (lambda (_i) nil) nil))
  ;; End-to-end: a table with an explicit id attribute is linked in
  ;; #+TOC: tables, matching the id on <table>.
  (let ((out (org-export-string-as
              "#+TOC: tables\n\n#+caption: My Table\n#+attr__: (id tbl1)\n| a |"
              'w3ctr t)))
    ($s (string-match-p "<li><a href=\"#tbl1\">My Table</a></li>" out))
    ($s (string-match-p "<table id=\"tbl1\">" out))))

(ert-deftest t--list-of-elements-fragment-links ()
  "Encode fragments in heading self-links, the TOC and both block indexes."
  (let* ((org-export-use-babel nil)
         (doc (concat "#+OPTIONS: toc:nil num:nil\n"
                      "#+TOC: headlines\n#+TOC: tables\n#+TOC: listings\n"
                      "* Heading\n:PROPERTIES:\n:CUSTOM_ID: h%41\u00e9\n:END:\n"
                      "#+caption: Table\n#+attr_html: :id t%41\u00e9\n| a |\n\n"
                      "#+caption: Listing\n#+attr_html: :id s%41\u00e9\n"
                      "#+begin_src text\na\n#+end_src\n\n"
                      "#+caption: Anonymous\n#+begin_src text\nb\n#+end_src\n"))
         (opts '(:html-fontify-method nil :html-self-link-headlines t))
         (out (org-export-string-as doc 'w3ctr t opts)))
    (dolist (markup '("id=\"h%41\u00e9\"" "id=\"t%41\u00e9\"" "id=\"s%41\u00e9\""
                      "<a class=\"self-link\" href=\"#h%2541%C3%A9\""
                      "<li><a href=\"#h%2541%C3%A9\">Heading</a></li>"
                      "<li><a href=\"#t%2541%C3%A9\">Table</a></li>"
                      "<li><a href=\"#s%2541%C3%A9\">Listing</a></li>"
                      "<li>Anonymous</li>"))
      ($s (string-search markup out)))))

(ert-deftest t--list-of-elements-footnotes ()
  "Index tables and listings only in footnote bodies that appear."
  (let ((org-footnote-section "Footnotes")
        (org-export-use-babel nil)
        (opts '(:html-fontify-method nil :with-toc nil)))
    (dolist (entry '("| a |" "#+begin_src text\nx\n#+end_src"))
      (dolist (used '(nil t))
        (let* ((doc ($c "#+TOC: tables\n#+TOC: listings\n\n"
                        (and used "See[fn:n].\n\n")
                        "* Footnotes\n[fn:n] Note.\n\n"
                        "#+name: sample\n#+caption: Sample\n" entry))
               (html (org-export-string-as doc 'w3ctr t opts)))
          (if used
              (progn
                ($s (string-search "<a href=\"#sample\">Sample</a>" html))
                ($s (string-search "id=\"sample\"" html)))
            ($n (string-search "class=\"index\"" html))
            ($n (string-search "Sample" html))))))))

(ert-deftest t--list-of-elements-math ()
  "Index links flatten reference text and leave equation ids in the caption."
  (let ((doc (concat "#+TOC: tables\n#+TOC: listings\n"
                     "#+NAME: tbl\n#+CAPTION: Ref \\eqref{x}\n| a |\n\n"
                     "#+NAME: src\n#+CAPTION: Eq \\(x\\)\n"
                     "#+begin_src text\na\n#+end_src")))
    (cl-letf (((symbol-function 't--render-math-document)
               (lambda (entries _mode _info)
                 (vconcat
                  (mapcar (lambda (entry)
                            (if (eq t (plist-get entry :reference))
                                "<a href=\"#mjx-eqn:x\">(1)</a>"
                              "<math id=\"mjx-eqn:x\">x</math>"))
                          entries)))))
      (let ((html (org-export-string-as doc 'w3ctr nil '(:with-latex mathml-by-mathjax))))
        ($s (string-search "<a href=\"#tbl\">Ref (1)</a>" html))
        ($s (string-search "<a href=\"#src\">Eq <math>x</math></a>" html))
        ($s (string-search "<caption>Ref <a href=\"#mjx-eqn:x\">(1)</a></caption>" html))
        ($s (string-search "<math id=\"mjx-eqn:x\">x</math>" html))))))

(ert-deftest t--list-of-listings ()
  "Tests for `org-w3ctr--list-of-listings'."
  (let (seen)
    (cl-letf (((symbol-function 't--list-of-elements)
               (lambda (fn _i) (setq seen fn) "X")))
      ($l (t--list-of-listings nil) "X")
      ($q seen #'org-export-collect-listings))))

(ert-deftest t--list-of-tables ()
  "Tests for `org-w3ctr--list-of-tables'."
  (let (seen)
    (cl-letf (((symbol-function 't--list-of-elements)
               (lambda (fn _i) (setq seen fn) "X")))
      ($l (t--list-of-tables nil) "X")
      ($q seen #'org-export-collect-tables))))

(ert-deftest t--keyword-toc ()
  "Tests for `org-w3ctr--keyword-toc'."
  (cl-letf (((symbol-function 't--list-of-tables) (lambda (_i) "TABLES"))
            ((symbol-function 't--list-of-listings) (lambda (_i) "LISTINGS"))
            ((symbol-function 't--build-toc)
             (lambda (d _i &optional s) (format "TOC %S %S" d s))))
    ($l (t--keyword-toc nil "tables" nil) "TABLES")
    ($l (t--keyword-toc nil "listings" nil) "LISTINGS")
    ($l (t--keyword-toc nil "headlines" nil) "TOC nil nil")
    ($l (t--keyword-toc nil "headlines 3" nil) "TOC 3 nil")
    ;; Case is not significant for the list kinds or "headlines".
    ($l (t--keyword-toc nil "Tables" nil) "TABLES")
    ($l (t--keyword-toc nil "HEADLINES 2" nil) "TOC 2 nil")
    ;; :target resolves the link; local scopes to KEYWORD.
    (cl-letf (((symbol-function 'org-export-resolve-link)
               (lambda (l _i) (format "RESOLVED %s" l))))
      ($l (t--keyword-toc 'kw "headlines 2 :target \"file:foo.org\"" nil)
          "TOC 2 \"RESOLVED file:foo.org\"")
      ($l (t--keyword-toc 'kw "headlines :target file:foo.org" nil)
          "TOC nil \"RESOLVED file:foo.org\"")
      ($l (t--keyword-toc 'kw "headlines local" nil) "TOC nil kw")
      ;; The depth is the number right after "headlines", not any
      ;; number in the value (a :target path may carry some).
      ($l (t--keyword-toc nil "headlines :target \"report-2.org\"" nil)
          "TOC nil \"RESOLVED report-2.org\"")
      ;; A :target takes precedence over local.
      ($l (t--keyword-toc 'kw "headlines local :target \"x\"" nil)
          "TOC nil \"RESOLVED x\""))
    ;; No match (including prefix-only "headlinesfoo"), no output.
    ($n (t--keyword-toc nil "headlinesfoo" nil))
    ($n (t--keyword-toc nil "nothing" nil))))

;;;; Export Block

(ert-deftest t--sexp2html-tag ()
  "Tests for `org-w3ctr--sexp2html-tag'."
  ($l (t--sexp2html-tag 'div) "div")
  ($l (t--sexp2html-tag 'DIV) "div")
  ($l (t--sexp2html-tag 'H2) "h2")
  ($l (t--sexp2html-tag 'my-card) "my-card")
  ($e!l (t--sexp2html-tag :div)
        '(org-w3ctr-error "Invalid S-expression tag: :div"))
  (dolist (tag (list '1abc 'My\ Tag 'x/y 'x>y 'p=1 'a&b (intern "a\x01b")))
    ($e! (t--sexp2html-tag tag) 'org-w3ctr-error))
  ($e!l (t--sexp2html-tag nil)
        '(org-w3ctr-error "Invalid S-expression tag: nil"))
  ($e! (t--sexp2html-tag 1.5) 'org-w3ctr-error)
  ($e! (t--sexp2html-tag "div") 'org-w3ctr-error))

(ert-deftest t--sexp2html-attrs ()
  "Tests for `org-w3ctr--sexp2html-attrs'."
  ($n (t--sexp2html-attrs nil))
  ($n (t--sexp2html-attrs t))
  ($l (t--sexp2html-attrs '((id x))) '(("id" . "x")))
  ($l (t--sexp2html-attrs '(open)) '(("open" . t)))
  ;; anything but nil, t, or a proper list signals, message pinned on
  ;; the first
  ($e!l (t--sexp2html-attrs "text")
        '(org-w3ctr-error "Invalid S-expression attribute list: \"text\""))
  ($e! (t--sexp2html-attrs 5) 'org-w3ctr-error)
  ($e! (t--sexp2html-attrs [1 2]) 'org-w3ctr-error)
  ($e! (t--sexp2html-attrs '(a . b)) 'org-w3ctr-error)
  ($e! (t--sexp2html-attrs '((a . b))) 'org-w3ctr-error))

(ert-deftest t--link-element-problem ()
  "Tests for `org-w3ctr--link-element-problem'."
  (dolist (tag '("a" "button" "details" "embed" "iframe" "input" "label"
                 "select" "textarea"))
    ($l (t--link-element-problem tag nil) (format "<%s>" tag)))
  (dolist (tag '("audio" "video" "img"))
    ($n (t--link-element-problem tag '(("controls"))))
    ($l (t--link-element-problem tag '(("controls" . t)))
        (format "<%s> with controls" tag)))
  ($l (t--link-element-problem "img" '(("usemap" . "#map"))) "<img> with usemap")
  ($l (t--link-element-problem "input" '(("type" . t))) "<input>")
  ($n (t--link-element-problem "input" '(("type" . "HIDDEN"))))
  (dolist (value '(t "" "0" "-1"))
    ($l (t--link-element-problem "span" (list (cons "tabindex" value)))
        "<span> with tabindex")))

(ert-deftest t--inline-data-element-p ()
  "Tests for `org-w3ctr--inline-data-element-p'."
  (let ((root '(snippet)))
    (dolist (tag '("a" "code" "em" "img" "math" "span" "svg" "x-note"))
      ($s (t--inline-data-element-p tag nil root)))
    (dolist (tag '("div" "h1" "li" "nav" "p" "pre" "table" "annotation-xml"))
      ($n (t--inline-data-element-p tag nil root)))
    (dolist (rel '(nil t "" "  " "icon" "next stylesheet"))
      ($n (t--inline-data-element-p "link" (list (cons "rel" rel)) root)))
    ($s (t--inline-data-element-p "link" '(("rel" . "Preload\tSTYLESHEET")) root))
    ($s (t--inline-data-element-p "area" nil '("i" "map" snippet)))
    ($n (t--inline-data-element-p "area" nil '("i" snippet)))
    ($n (t--inline-data-element-p "track" nil '("picture" snippet)))
    ($s (t--inline-data-element-p "option" nil '("div" "optgroup" "select" snippet)))
    ($n (t--inline-data-element-p "optgroup" nil '("optgroup" "select" snippet)))
    ($s (t--inline-data-element-p "legend" nil '("optgroup" "select" snippet)))
    ($n (t--inline-data-element-p "selectedcontent" nil '("button" snippet)))))

(ert-deftest t--sexp2html ()
  "Tests for `org-w3ctr--sexp2html'."
  ($l (t--sexp2html nil) "")
  ;; Basic tag with no attributes
  ($l (t--sexp2html '(p () "123")) "<p>123</p>")
  ($l (t--sexp2html '(p t "123")) "<p>123</p>")
  ;; Tag with attributes
  ($l (t--sexp2html '(a ((href "https://example.com")) "link"))
      "<a href=\"https://example.com\">link</a>")
  ($l (t--sexp2html '(img ((src "../" "1.jpg") (alt "../1.jpg"))))
      "<img src=\"../1.jpg\" alt=\"../1.jpg\">")
  ;; Nested tags
  ($l (t--sexp2html '(div () (p () "Hello") (p () "World")))
      "<div><p>Hello</p><p>World</p></div>")
  ;; Symbol as tag name
  ($l (t--sexp2html '(my-tag () "content")) "<my-tag>content</my-tag>")
  (dolist (tag '(area base br col embed hr img input
                      link meta param source track wbr))
    ($l (t--sexp2html (list tag nil)) (format "<%s>" tag)))
  ($l (t--sexp2html '(BR)) "<br>")
  (dolist (child '(nil "x" (nil)))
    ($e!l (t--sexp2html (list 'BR nil child))
          (list 'org-w3ctr-error
                (format "Void element <br> cannot have children: %S"
                        (list child)))))
  ;; Symbol and number as content
  ($l (t--sexp2html 'foo) "foo")
  ($l (t--sexp2html '(p () a<b)) "<p>a&lt;b</p>")
  ($l (t--sexp2html '(span () 42)) "<span>42</span>")
  ;; Mixed content (text and elements)
  ($l (t--sexp2html '(div () "Text " (span () "inside") " more text"))
      "<div>Text <span>inside</span> more text</div>")
  ($l (t--sexp2html '(p nil "A" nil "B")) "<p>AB</p>")
  (dolist (data '([1 2] (p nil "A" [1 2] "B")))
    ($e!l (t--sexp2html data)
          '(org-w3ctr-error "Unsupported S-expression node: [1 2]")))
  ;; Always downcase
  ($l (t--sexp2html '(DIV () "123")) "<div>123</div>")
  ;; Allow bare tags
  ($l (t--sexp2html '(p)) "<p></p>")
  ($l (t--sexp2html '(hr)) "<hr>")
  ;; Escape
  ($l (t--sexp2html '(p () "123<456>")) "<p>123&lt;456&gt;</p>")
  ($l (t--sexp2html '(p () (b () "a&b"))) "<p><b>a&amp;b</b></p>")
  ;; Tag and attribute validation errors propagate through the renderer.
  ($e!l (t--sexp2html '(nil))
        '(org-w3ctr-error "Invalid S-expression tag: nil"))
  ($e!l (t--sexp2html '(p "text"))
        '(org-w3ctr-error "Invalid S-expression attribute list: \"text\""))
  ;; Improper outer forms must signal `org-w3ctr-error', not crash or
  ;; iterate over string characters.
  ($e!l (t--sexp2html '(p . "hi"))
        '(org-w3ctr-error "Invalid S-expression form: (p . \"hi\")"))
  ($e!l (t--sexp2html '(p () . "hi"))
        '(org-w3ctr-error "Invalid S-expression form: (p nil . \"hi\")"))
  ($e! (t--sexp2html '(p () "a" . "b")) 'org-w3ctr-error))

(ert-deftest t--sexp2html-inline-data ()
  "Reject non-phrasing HTML throughout a snippet, before publishing IDs."
  (dolist (form '("(DIV)" "(p)" "(section)" "(h2)" "(details)" "(ul)"
                  "(hr)" "(table)" "(style)" "(unknown)" "(font-face)"
                  "(span nil (em nil (div)))" "(a nil (p))"
                  "(x-badge nil (div))" "(span nil (template nil (p)) (div))"))
    (let* ((doc (format "Intro.\nText @@d:%s@@ after." form))
           (msg (cadr ($e! (org-export-string-as doc 'w3ctr t) 'org-w3ctr-error))))
      (dolist (part '("@@d snippet at line 2" "phrasing" "#+D:" "LISP-DATA"))
        ($s (string-search part msg)))))
  (dolist (doc '("* Heading @@d:(div)@@\n"
                 "#+CAPTION: Bad @@d:(div)@@\n|a|\n"
                 "#+TOC: tables\n#+CAPTION[@@d:(div)@@]: Long\n|a|\n"
                 "[[https://example.org][@@d:(div)@@]]"
                 "@@D:(div)@@"))
    (let ((msg (cadr ($e! (org-export-string-as doc 'w3ctr t) 'org-w3ctr-error))))
      ($s (string-search "<div>" msg))))
  (let ((info (list :back-end 'w3ctr))
        (snippet (t-get-element "@@d:(i ((id free)) (p))@@" 'export-snippet)))
    ($e! (t-export-snippet snippet nil info) 'org-w3ctr-error)
    ($l (t--register-id 'other "free" info) "free"))
  ;; Both block entry points still accept the same non-phrasing form.
  (dolist (doc '("#+D: (div nil (p nil \"Text\"))\n"
                 "#+begin_export lisp-data\n(div nil (p nil \"Text\"))\n#+end_export\n"))
    ($s (string-search "<div><p>Text</p></div>"
                       (org-export-string-as doc 'w3ctr t))))
  ($s (string-search "<p>Text <x-badge><strong>OK</strong></x-badge> after.</p>"
                     (org-export-string-as
                      "Text @@d:(x-badge nil (STRONG nil \"OK\"))@@ after." 'w3ctr t))))

(ert-deftest t--sexp2html-inline-data-children ()
  "Allow specialized child elements only in the appropriate context."
  (dolist (form '("(area)" "(source)" "(track)" "(rt)" "(rp)" "(option)"
                  "(optgroup)" "(selectedcontent)" "(span nil (source))"
                  "(meta ((itemprop nil)))" "(link ((rel canonical)))"
                  "(link ((rel \"stylesheet canonical\")))"))
    ($e! (org-export-string-as (format "@@d:%s@@" form) 'w3ctr t)
         'org-w3ctr-error))
  (dolist (form '("(picture nil (source) (img))" "(video nil (source) (track))"
                  "(audio nil (track))" "(ruby nil \"x\" (rp) (rt nil \"y\"))"
                  "(select nil (optgroup nil (option nil \"x\")))"
                  "(select nil (button nil (selectedcontent)) (hr))"
                  "(datalist nil (option))" "(map nil (span nil (area)))"
                  "(link ((rel \"PRELOAD StyleSheet\")))" "(link ((itemprop x)))"
                  "(meta ((ITEMPROP x)))" "(svg nil (path))" "(math nil (mi nil x))"
                  "(template nil (section nil (p)))"))
    ($s (string-search (concat "<" (symbol-name (car (read form))))
                       (org-export-string-as (format "@@d:%s@@" form) 'w3ctr t)))))

(ert-deftest t--sexp2html-ids ()
  "Validate structured IDs and register each element across data entry points."
  (let ((head "* Heading\n:PROPERTIES:\n:CUSTOM_ID: taken\n:END:\n")
        (form "(span ((id first)) (b ((id taken)) \"X\"))"))
    (dolist (template '("#+begin_export lisp-data\n%s\n#+end_export\n"
                        "#+D: %s\n" "Text @@d:%s@@.\n"))
      (dolist (attrs '("((id \"a b\"))" "((id \"\"))" "(id)"))
        ($e! (org-export-string-as (format template (format "(i %s)" attrs))
                                   'w3ctr t)
             'org-w3ctr-error))
      (let ((doc (format template form)))
        (dolist (bad (list (concat doc "\n" head) (concat head "\n" doc)
                           (concat doc "\n" doc)
                           (format template "(span nil (i ((id x))) (b ((id x))))")))
          (let ((err ($e! (org-export-string-as bad 'w3ctr t) 'org-w3ctr-error)))
            ($s (string-search "Duplicate HTML id" (cadr err))))))
      ($s (string-search "<i>X</i>"
                         (org-export-string-as
                          (format template "(i ((id nil)) \"X\")") 'w3ctr t))))
    ;; Reading the same form twice creates fresh conses at the same positions.
    (let ((info (list :parse-tree nil))
          (source (org-element-create 'keyword (list :key "D" :value form))))
      (dotimes (_ 2)
        ($l (t-keyword source nil info)
            "<span id=\"first\"><b id=\"taken\">X</b></span>"))
      ;; A failed form must leave its other IDs available for a retry.
      ($e! (t--sexp2html '(i ((id free)) (b ((id taken)))) 'other info)
           'org-w3ctr-error)
      ($l (t--register-id 'unrelated "free" info) "free")
      (dolist (id '("first" "taken"))
        ($e! (t--register-id 'other id info) 'org-w3ctr-error)))))

(ert-deftest t--sexp2html-fragment-conflicts ()
  "Defer checking IDs in structured HTML until the final output filter."
  (dolist (pair '(("a:b" "a%3Ab") ("a%3Ab" "a:b")))
    (dolist (external '(nil t))
      (let ((info (list :test t)))
        (when external (t--register-id 'prior (car pair) info))
        (let ((html (t--sexp2html
                     `(div nil ,(unless external `(i ((id ,(car pair)))))
                           (b ((id ,(cadr pair)))))
                     'source info)))
          ($e!l (t-final-function html 'w3ctr info)
                '(org-w3ctr-error "HTML id \"a%3Ab\" shadows the URL fragment of \"a:b\"")))))))

(ert-deftest t--sexp2html-id-copies ()
  "Keep IDs in the body while preserving markup in TOCs and caption lists."
  (let ((doc (concat "#+OPTIONS: toc:nil num:nil\n#+TOC: headlines\n"
                     "#+TOC: tables\n#+TOC: listings\n"
                     "* Head @@d:(i ((id hpic)) \"H\")@@\n"
                     ":PROPERTIES:\n:CUSTOM_ID: sec\n:END:\n"
                     "#+name: tab\n#+caption: Table @@d:(i ((id tpic)) \"T\")@@\n| a |\n\n"
                     "#+name: src\n#+caption[Short @@d:(b ((id only)) \"S\")@@]: Long\n"
                     "#+begin_src text\nx\n#+end_src\n"
                     "* Next\n:PROPERTIES:\n:CUSTOM_ID: next\n"
                     ":ALT_TITLE: Alt @@d:(i ((id tpic)) \"A\")@@\n:END:\n"))
        (org-export-use-babel nil))
    (with-temp-buffer
      (insert (org-export-string-as doc 'w3ctr t '(:html-fontify-method nil)))
      (dolist (markup '("id=\"hpic\"" "id=\"tpic\"" "Head <i>H</i>"
                        "Table <i>T</i>" "Short <b>S</b>" "Alt <i>A</i>"))
        ($l (count-matches (regexp-quote markup) (point-min) (point-max)) 1))
      ($n (string-search "id=\"only\"" (buffer-string))))))

(ert-deftest t--sexp2html-toc-links ()
  "Check only the structured markup used in a heading's TOC link."
  (let* ((body "* See @@d:(span () (A ((href \"/\")) \"Home\"))@@\n")
         (props ":PROPERTIES:\n:CUSTOM_ID: sec\n")
         (doc (concat body props ":END:\n"))
         (opts '(:with-toc nil :section-numbers nil)))
    ($s (string-search "<a href=\"/\">Home</a>"
                       (org-export-string-as doc 'w3ctr t opts)))
    (dolist (source (list (concat "#+OPTIONS: toc:t\n" doc)
                          (concat "#+TOC: headlines\n" doc)
                          (concat "#+TOC: headlines\n* Visible\n" props
                                  ":ALT_TITLE: @@d:(a)@@\n:END:\n")))
      (let ((msg (cadr ($e! (org-export-string-as source 'w3ctr t opts)
                            'org-w3ctr-error))))
        ($s (string-search "@@d snippet" msg))
        ($s (string-search "line 2" msg))
        ($s (string-search "<a>" msg))
        ($s (string-search "ALT_TITLE" msg))))
    (let ((html (org-export-string-as
                 (concat "#+TOC: headlines\n" body props
                         ":ALT_TITLE: See Home\n:END:\n") 'w3ctr t opts)))
      ($s (string-search "<a href=\"#sec\">See Home</a>" html))
      ($s (string-search "<a href=\"/\">Home</a>" html)))
    ;; A custom formatter may choose not to wrap the title in a link.
    ($s (string-search
         "<li>See <span><a href=\"/\">Home</a></span></li>"
         (org-export-string-as
          doc 'w3ctr t
          (list :with-toc t :html-toc-headline-format-function
                (lambda (h i) (org-export-data (org-element-property :title h) i))))))))

(ert-deftest t--sexp2html-toc-link-context ()
  "Omitted attributes, template contents and other exports stay independent."
  (let* ((info (list :back-end t--toc-entry-backend))
         (other (copy-sequence info))
         (t--toc-link-context (cons info "ALT_TITLE")))
    ($l (t--sexp2html '(span ((tabindex nil)) (img ((usemap nil)))
                             (input ((type HiDdEn))) (video ((controls nil))))
                      nil info)
        "<span><img><input type=\"HiDdEn\"><video></video></span>")
    ($l (t--sexp2html '(template nil (button)) nil info)
        "<template><button></button></template>")
    ($e! (t--sexp2html '(i nil (template nil (button)) (button)) nil info)
         'org-w3ctr-error)
    ($l (t--sexp2html '(button) nil other) "<button></button>")))

(ert-deftest t--sexp2html-index-links ()
  "Validate the chosen caption only when the index links to its block."
  (let ((org-export-use-babel nil)
        (opts '(:with-toc nil :html-fontify-method nil))
        (button "@@d:(button () \"Go\")@@"))
    (pcase-dolist (`(,request ,block)
                   '(("#+TOC: tables\n" "| a |\n")
                     ("#+TOC: listings\n" "#+begin_src text\nx\n#+end_src\n")))
      (let ((caption (concat "#+CAPTION: " button "\n" block)))
        (dolist (prefix '("#+NAME: test\n" "#+attr_html: :id test\n"))
          (let ((msg (cadr ($e! (org-export-string-as
                                 (concat request prefix caption) 'w3ctr t opts)
                                'org-w3ctr-error))))
            ($s (string-search "<button>" msg))
            ($s (string-search "short caption" msg))))
        (dolist (prefix '("" "#+NAME: test\n#+attr__: (id nil)\n"))
          ($s (string-search
               "<li><button>Go</button></li>"
               (org-export-string-as (concat request prefix caption) 'w3ctr t opts))))
        (let ((html (org-export-string-as
                     (concat request "#+NAME: test\n#+CAPTION[Plain]: "
                             button "\n" block) 'w3ctr t opts)))
          ($s (string-search "<li><a href=\"#test\">Plain</a></li>" html))
          ($s (string-search "<button>Go</button>" html)))
        (let ((msg (cadr ($e! (org-export-string-as
                               (concat request "#+NAME: test\n"
                                       "#+CAPTION[@@d:(i ((TABINDEX -1)))@@]: Plain\n"
                                       block) 'w3ctr t opts)
                              'org-w3ctr-error))))
          ($s (string-search "tabindex" msg)))))))

(ert-deftest t--sexp2html-contract ()
  "A form renders to a string or signals only `org-w3ctr-error'.
Exhaustive over a small shape grammar: valid and invalid tags, every
attribute-list shape, and both valid and invalid children.
Anything else -- a leaked `wrong-type-argument', say
-- fails the test."
  (let ((tags '(t0 My\ Tag nil 1.5 "s"))
        (attrs '(nil t ((id a)) ((id "a b") (class c))
                     (open) [1] (a . b) ((a . b)) "s"))
        (children '("" "a&b<c" 42 foo
                    (nil ()) (t0 () (t0 ())) [1])))
    (dolist (tag tags)
      (dolist (a attrs)
        (dolist (c children)
          ($s (condition-case nil
                  (stringp (t--sexp2html (list tag a c)))
                (org-w3ctr-error t))))))))

(ert-deftest t--eval-lisp ()
  "Tests for `org-w3ctr--eval-lisp'."
  (with-temp-buffer
    (insert "\n#+begin_export emacs-lisp\nx\n#+end_export\n")
    (org-mode)
    (let ((el (t-parse1 'export-block))
          (t-allow-eval t))
      ;; TYPE `eval' reads, evals with lexical binding, and stringifies
      ($l (t--eval-lisp el "(+ 1 2)" 'eval "CTX") "3")
      ($l (t--eval-lisp el "'sym" 'eval "CTX") "sym")
      ;; the eval result is inserted raw, never HTML-escaped
      ($l (t--eval-lisp el "\"<b>a & b</b>\"" 'eval "CTX") "<b>a & b</b>")
      ($l (t--eval-lisp
           el "(let ((x 1)) (funcall (let ((x 2)) (lambda () x))))"
           'eval "CTX")
          "2")
      ;; a result that is not a scalar is ""
      ($l (t--eval-lisp el "nil" 'eval "CTX") "")
      ($l (t--eval-lisp el "'(1 2)" 'eval "CTX") "")
      ;; TYPE `sexp' renders through org-w3ctr--sexp2html
      ($l (t--eval-lisp el "(br)" 'sexp "CTX") "<br>")
      ($l (t--eval-lisp el "nil" 'sexp "CTX") "")
      ;; leading/trailing comments and whitespace around one form work;
      ;; trailing forms or syntax errors fail loudly
      ($l (t--eval-lisp el ";; note\n(+ 1 2)\n;; end\n" 'eval "CTX") "3")
      ($l (t--eval-lisp el ";; note\n(br) ; end" 'sexp "CTX") "<br>")
      ($e!l (t--eval-lisp el "(+ 1 2) (+ 3 4)" 'eval "CTX")
            '(org-w3ctr-error
              "CTX at line 2: Trailing content after Lisp form"))
      ($e!l (t--eval-lisp el "(+ 1 2) (broken" 'eval "CTX")
            '(org-w3ctr-error
              "CTX at line 2: Trailing content after Lisp form"))
      ($e!l (t--eval-lisp el "(br) )" 'sexp "CTX")
            '(org-w3ctr-error
              "CTX at line 2: Trailing content after Lisp form"))
      ;; blank, form-feed-only, or comment-only VALUE yields "" unread
      ($l (t--eval-lisp el "" 'eval "CTX") "")
      ($l (t--eval-lisp el "   \f  " 'sexp "CTX") "")
      ($l (t--eval-lisp el ";; commented out\n" 'sexp "CTX") "")
      ($l (t--eval-lisp el ";; commented out\n" 'eval "CTX") "")
      ;; errors carry CONTEXT and the line from ELEMENT
      ($e!l (t--eval-lisp el "(broken" 'eval "CTX")
            '(org-w3ctr-error "CTX at line 2: End of file during parsing"))
      ($e!l (t--eval-lisp el "(broken" 'sexp "CTX")
            '(org-w3ctr-error "CTX at line 2: End of file during parsing"))
      ;; an eval failure goes through error-message-string
      ($e!l (t--eval-lisp el "(error \"boom\")" 'eval "CTX")
            '(org-w3ctr-error "CTX at line 2: boom"))
      ;; a well-formed nested org-w3ctr-error keeps its clean message;
      ;; unusual payloads fall back to `error-message-string'
      ($e!l (t--eval-lisp
             el "(signal 'org-w3ctr-error (list \"inner\"))" 'eval "CTX")
            '(org-w3ctr-error "CTX at line 2: inner"))
      ($e!l (t--eval-lisp
             el "(signal 'org-w3ctr-error nil)" 'eval "CTX")
            '(org-w3ctr-error "CTX at line 2: ox-w3ctr-error"))
      ($e!l (t--eval-lisp
             el "(signal 'org-w3ctr-error '(\"a\" \"b\"))" 'eval "CTX")
            '(org-w3ctr-error "CTX at line 2: ox-w3ctr-error: \"a\", \"b\""))
      ($e!l (t--eval-lisp el "(123)" 'sexp "CTX")
            '(org-w3ctr-error
              "CTX at line 2: Invalid S-expression tag: 123"))
      ;; A synthetic element has no source line.
      ($e!l (t--eval-lisp '(export-block nil) "(broken" 'sexp "CTX")
            '(org-w3ctr-error "CTX: End of file during parsing"))
      ;; Evaluation restores buffer, point, and narrowing on both
      ;; normal return and error so later lines stay intact.
      (let ((orig (current-buffer))
            (other (generate-new-buffer " *ox-w3ctr-eval-leak*")))
        (unwind-protect
            (progn
              (goto-char (point-min))
              ($l (t--eval-lisp
                   el
                   (format
                    "(progn (narrow-to-region 1 2) (set-buffer %S) \"ok\")"
                    (buffer-name other))
                   'eval "CTX")
                  "ok")
              ($q (current-buffer) orig)
              ($l (point) (point-min))
              ($l (point-max) (1+ (buffer-size)))
              ($e!l (t--eval-lisp
                     el
                     (format
                      ($c "(progn (narrow-to-region 1 2) "
                          "(set-buffer %S) (error \"boom\"))")
                      (buffer-name other))
                     'eval "CTX")
                    '(org-w3ctr-error "CTX at line 2: boom"))
              ($q (current-buffer) orig)
              ($l (point) (point-min))
              ($l (point-max) (1+ (buffer-size))))
          (kill-buffer other)))
      ;; an unknown TYPE signals directly even when VALUE is blank
      ($e!l (t--eval-lisp el "" 'foo "CTX")
            '(org-w3ctr-error "Unknown Lisp handling type: foo")))))

(ert-deftest t--eval-lisp-eval-gate ()
  "Evaluation is off by default and behind `org-w3ctr-allow-eval'."
  ($n t-allow-eval)
  ($s (risky-local-variable-p 't-allow-eval))
  (let ((ran nil))
    (cl-letf (((symbol-function 'eval-probe)
               (lambda () (setq ran t) "")))
      (let* ((doc "#+begin_export emacs-lisp\n(eval-probe)\n#+end_export")
             (tail ($c " at line 1: Lisp evaluation is disabled; "
                       "set `org-w3ctr-allow-eval' to enable it"))
             (cases (list (cons "#+E: (eval-probe)" "#+E keyword")
                          (cons "x @@e:(eval-probe)@@" "@@e snippet")
                          (cons doc "EMACS-LISP block"))))
        ;; The three entry points all signal with the option name and
        ;; line context, and none runs the code.
        (pcase-dolist (`(,org . ,ctx) cases)
          ($e!l (org-export-string-as org 'w3ctr t)
                (list 'org-w3ctr-error ($c ctx tail))))
        ($n ran)
        ;; With the option on, each document exports and runs the probe.
        (let ((t-allow-eval t))
          (pcase-dolist (`(,org . ,_ctx) cases)
            (setq ran nil)
            (org-export-string-as org 'w3ctr t)
            ($s ran)))))
    ;; `sexp' values are data, not code, and are not gated; blank `eval'
    ;; values return "" before the gate, and non-blank ones fail at the
    ;; gate before `read'.
    (with-temp-buffer
      (insert "\n#+begin_export lisp-data\n(br)\n#+end_export")
      (org-mode)
      (let ((el (t-parse1 'export-block)))
        ($l (t--eval-lisp el "(br)" 'sexp "CTX") "<br>")
        ($l (t--eval-lisp el "   " 'eval "CTX") "")
        ($l (t--eval-lisp el ";; TODO\n" 'eval "CTX") "")
        ($l (t--eval-lisp el "\f" 'eval "CTX") "")
        ($e!l (t--eval-lisp el "(broken" 'eval "CTX")
              (list 'org-w3ctr-error
                    ($c "CTX at line 2: Lisp evaluation is disabled; "
                        "set `org-w3ctr-allow-eval' to enable it")))))))

(ert-deftest t-export-block ()
  "Tests for `org-w3ctr-export-block'."
  (let ((t-allow-eval t))
    (t-check-element-values
     #'t-export-block
     `(;; HTML
       ("#+begin_export html\nanythinghere\n#+end_export" "anythinghere\n")
       ("#+begin_export html\n#+end_export" "")
       ("#+begin_export html\n\n#+end_export" "\n")
       ;; An unclosed block is parsed as a paragraph.
       ("#+begin_export html\nunclosed")
       ;; The value is used as written: list indentation is kept (stripping
       ;; it would change a JS template literal or a multi-line Lisp string).
       ("- item\n  #+begin_export html\n  <p>x</p>\n  #+end_export"
        "  <p>x</p>\n")
       ;; CSS
       ("#+begin_export css\np {color: red;}\n#+end_export"
        "<style>\np {color: red;}\n</style>")
       ("#+begin_export css\n#+end_export" "<style></style>")
       ("#+begin_export css\n\n#+end_export" "<style>\n\n</style>")
       ("#+begin_export CSS\n.test {margin: auto;}\n#+end_export"
        "<style>\n.test {margin: auto;}\n</style>")
       ;; JS
       ("#+begin_export js\nlet f = x => x + 1;\n#+end_export"
        "<script>\nlet f = x => x + 1;\n</script>")
       ("#+begin_export js\n#+end_export" "<script></script>")
       ("#+begin_export js\n\n#+end_export" "<script>\n\n</script>")
       ("#+begin_export javascript\nlet f = x => x + 1;\n#+end_export"
        "<script>\nlet f = x => x + 1;\n</script>")
       ;; Elisp
       ("#+begin_export emacs-lisp\n(+ 1 2)\n#+end_export" "3")
       ("#+begin_export emacs-lisp\n#+end_export" "")
       ("#+begin_export elisp\n(+ 1 2)\n#+end_export" "3")
       ;; Lisp data
       ("#+begin_export lisp-data\n (p() \"123\")\n#+end_export"
        "<p>123</p>")
       ("#+begin_export lisp-data\n#+end_export" "")
       ("#+BEGIN_EXPORT lisp-data\n (br)\n#+END_EXPORT" "<br>")
       ;; Unsupported type
       ("#+begin_export wtf\n no exported\n#+end_export" "")
       ("#+begin_export\n not exported\n#+end_export" "")
       ;; Attributes, names, and captions are ignored
       (,($c "#+name: x\n#+attr__: [c]\n#+caption: Cap\n"
             "#+begin_export css\np{}\n#+end_export")
        "<style>\np{}\n</style>"))
     t)
    ;; A synthetic element with nil `:value' falls back to "".
    ($l (t-export-block '(export-block (:type "HTML")) nil nil) "")
    ;; A synthetic element must carry the parser-upcased `:type'; a
    ;; lowercase one is not matched (the parser upcases in real documents).
    ($l (t-export-block '(export-block (:type "html" :value "raw")) nil nil) "")
    ;; Error context labels for EMACS-LISP/ELISP and LISP-DATA blocks.
    ($e!l (org-export-string-as
           "#+begin_export emacs-lisp\n(broken\n#+end_export\n" 'w3ctr t)
          (list 'org-w3ctr-error
                ($c "EMACS-LISP block at line 1: "
                    "End of file during parsing")))
    ($e!l (org-export-string-as
           "#+begin_export elisp\n(broken\n#+end_export\n" 'w3ctr t)
          (list 'org-w3ctr-error
                ($c "EMACS-LISP block at line 1: "
                    "End of file during parsing")))
    ($e!l (org-export-string-as
           ($c "#+name: example\n#+caption: Caption\n"
               "#+begin_export lisp-data\n(broken\n"
               "#+end_export\n") 'w3ctr t)
          (list 'org-w3ctr-error
                ($c "LISP-DATA block at line 3: "
                    "End of file during parsing")))))

;;;; Export Snippet

(ert-deftest t-export-snippet ()
  "Tests for `org-w3ctr-export-snippet'."
  (let ((t-allow-eval t))
    (t-check-element-values
     #'t-export-snippet
     '(("@@h:<span>123</span>@@" "<span>123</span>")
       ("@@h:@@" "")
       ("@@html:<span>123</span>@@" "<span>123</span>")
       ("@@html:@@" "")
       ("@@e:@@" "")
       ("@@e:(+ 1 2)@@" "3")
       ("@@e:'(1 2 3)@@" "")
       ("@@d:@@" "")
       ;; Missing closing @@: not parsed as an export snippet.
       ("@@d:(span() \"nothing\")")
       ("@@d:(wbr)@@" "<wbr>")
       ;; the backend name is case-insensitive
       ("@@H:<span>123</span>@@" "<span>123</span>")
       ("@@HTML:<span>123</span>@@" "<span>123</span>")
       ("@@E:(+ 1 2)@@" "3")
       ("@@D:(wbr)@@" "<wbr>")
       ;; Otherwise
       ("@@wtf::hello@@" ""))
     t)
    (let ((html (org-export-string-as
                 "A@@d:(em nil \"x & y\")@@, @@e:(+ 1 2)@@." 'w3ctr t)))
      ($s (string-search "<p>A<em>x &amp; y</em>, 3.</p>" html)))
    ;; A synthetic snippet with nil/non-string `:back-end' or nil `:value'
    ;; falls back to "".
    ($l (t-export-snippet '(export-snippet (:value "x")) nil nil) "")
    ($l (t-export-snippet '(export-snippet (:back-end html :value "x")) nil nil)
        "")
    ($l (t-export-snippet '(export-snippet (:back-end "h")) nil nil) "")
    ;; Title snippets have positions relative to the title text.
    (dolist (backend '("e" "d"))
      ($e!l (org-export-string-as
             (format "\n\n\n\n#+TITLE: T @@%s:(broken@@\n\nBody." backend)
             'w3ctr)
            (list 'org-w3ctr-error
                  (format "@@%s snippet: End of file during parsing"
                          backend))))
    ;; Body snippets report their source line.
    ($e!l (org-export-string-as "@@e:(broken@@" 'w3ctr t)
          (list 'org-w3ctr-error
                "@@e snippet at line 1: End of file during parsing"))
    ($e!l (org-export-string-as "text\n@@d:(broken@@" 'w3ctr t)
          (list 'org-w3ctr-error
                "@@d snippet at line 2: End of file during parsing"))))

;;;; Fixed Width

(ert-deftest t-fixed-width ()
  "Tests for `org-w3ctr-fixed-width'."
  (t-check-element-values
   #'t-fixed-width
   '(;; A colon without a following space or newline is a paragraph.
     (":1")
     (":" "<pre></pre>")
     (":           " "<pre>          </pre>")
     ;; HTML consumes the first newline after <pre>, leaving three.
     (":\n:\n:\n:\n" "<pre>\n\n\n\n</pre>")
     (":  \n:" "<pre> \n</pre>")
     (": 1\n" "<pre>\n1\n</pre>")
     (": 1\n: 2\n" "<pre>\n1\n2\n</pre>")
     ;; leading spaces after the `: ' marker are content
     (":  1\n:  2\n:   3\n" "<pre>\n 1\n 2\n  3\n</pre>")
     (": 1\n: \n" "<pre>\n1\n\n</pre>")
     ("#+name: t\n#+attr__: [test]\n: 1\n : 2\n: 3"
      "<pre id=\"t\" class=\"test\">\n1\n2\n3\n</pre>")
     ;; `:attr_html' goes through the same attribute builder
     ("#+attr_html: :class foo\n: 1" "<pre class=\"foo\">\n1\n</pre>")
     ;; content is HTML-escaped via `org-w3ctr--encode-plain-text'
     ;; (quotes stay raw)
     (": <b>a & \"b\"</b>"
      "<pre>\n&lt;b&gt;a &amp; \"b\"&lt;/b&gt;\n</pre>")
     ;; a caption is dropped: fixed-width has no W3C caption home
     ("#+caption: Cap\n: 1" "<pre>\n1\n</pre>")
     ;; a blank value keeps its spaces, id attached
     ("#+name: t\n:  " "<pre id=\"t\"> </pre>"))
   t)
  ;; A named block gets its name as id, matching a link to it.
  (let ((out (org-export-string-as "[[t][go]]\n\n#+name: t\n: 1" 'w3ctr t)))
    ($s (string-match-p "href=\"#t\"" out))
    ($s (string-match-p "<pre id=\"t\">\n1\n</pre>" out)))
  ;; A synthetic element with nil `:value' falls back to "".
  ($l (t-fixed-width '(fixed-width nil) nil nil) "<pre></pre>"))

;;;; Horizontal Rule

(ert-deftest t-horizontal-rule ()
  "Tests for `org-w3ctr-horizontal-rule'."
  (t-check-element-values
   #'t-horizontal-rule
   '(;; Fewer than five hyphens is a paragraph, not a horizontal rule.
     ("----")
     ("-----" "<hr>")
     ("  -------  " "<hr>")
     ("#+attr__: [thick]\n-----" "<hr class=\"thick\">")
     ("#+attr_html: :class foo\n-----" "<hr class=\"foo\">")
     ("#+attr__: (id foo)\n-----" "<hr id=\"foo\">")
     ("#+name: nm\n-----" "<hr id=\"nm\">")
     ;; a caption is dropped: the rule has no caption home
     ("#+caption: Cap\n-----" "<hr>"))
   t)
  ;; A link to the Org name resolves to the rule's explicit HTML id.
  (let ((out (org-export-string-as
              "[[cut][go]]\n\n#+name: cut\n#+attr__: (id custom)\n-----" 'w3ctr t)))
    ($s (string-search "<a href=\"#custom\">go</a>" out))
    ($s (string-search "<hr id=\"custom\">" out))))

;;;; Keyword

(ert-deftest t-keyword ()
  "Tests for `org-w3ctr-keyword'."
  (let ((t-allow-eval t))
    (t-check-element-values
     #'t-keyword
     '(;; H
       ("#+h: " "")
       ("#+h: <p>123</p>" "<p>123</p>")
       ("#+h: <br>\n#+h: <br>" "<br>" "<br>")
       ;; HTML
       ("#+html: " "")
       ("#+html: <p>123</p>" "<p>123</p>")
       ;; the parser uppercases the key; uppercase input works alike
       ("#+HTML: <b>x</b>" "<b>x</b>")
       ;; E
       ("#+e: " "")
       ("#+e: (concat \"1\" nil \"2\")" "12")
       ;; D
       ("#+d: " "")
       ("#+d: (br)" "<br>")
       ("#+d: (p((data-x \"1\"))123)" "<p data-x=\"1\">123</p>")
       ;; Otherwise
       ("#+hello: world" nil)
       ;; TOC with a value that selects nothing passes the nil through
       ("#+TOC: garbage" nil))
     t)
    ;; A synthetic keyword with nil `:value' falls back to "".
    ($l (t-keyword '(keyword (:key "H")) nil nil) "")
    ;; A synthetic lowercase :key falls through (the parser upcases).
    ($n (t-keyword '(keyword (:key "h" :value "x")) nil nil))
    ;; Error handling: malformed Lisp signals `org-w3ctr-error' with line.
    ($e!l (org-export-string-as "#+e: (broken" 'w3ctr t)
          (list 'org-w3ctr-error
                "#+E keyword at line 1: End of file during parsing"))
    ($e!l (org-export-string-as "#+name: sample\n#+d: (broken" 'w3ctr t)
          (list 'org-w3ctr-error
                "#+D keyword at line 2: End of file during parsing"))
    ;; TOC delegates to `org-w3ctr--keyword-toc' with KEYWORD, VALUE, INFO.
    (let ((el (t-get-element "#+TOC: headlines 2" 'keyword))
          got)
      (cl-letf (((symbol-function 't--keyword-toc)
                 (lambda (k v i) (setq got (list k v i)) "TOC-OUT")))
        ($l (t-keyword el nil '(:k 1)) "TOC-OUT")
        ($l got (list el "headlines 2" '(:k 1)))))))

;;;; Verse Block

(ert-deftest t-verse-block ()
  "Tests for `org-w3ctr-verse-block'."
  (t-check-element-values
   #'t-verse-block
   '(("#+begin_verse\n#+end_verse" "<p></p>")
     ("#+BEGIN_VERSE\n#+END_VERSE" "<p></p>")
     ("#+begin_verse\n1  2  3\n#+end_verse" "<p>\n1  2  3<br>\n</p>")
     ;; an Org line break has already produced <br>; the newline must
     ;; not add a second one
     ("#+begin_verse\na\\\\\nb\n#+end_verse" "<p>\na<br>\nb<br>\n</p>")
     ;; trailing spaces and tabs before a newline are consumed
     ("#+begin_verse\na \t\nb\n#+end_verse" "<p>\na<br>\nb<br>\n</p>")
     ;; whitespace-only lines collapse to <br> (no leading nbsp)
     ("#+begin_verse\na\n   \nb\n#+end_verse"
      "<p>\na<br>\n<br>\nb<br>\n</p>")
     ("#+begin_verse\n 1\n  2\n \t 3\n#+end_verse"
      "<p>\n1<br>\n&#xa0;2<br>\n&#xa0;&#xa0;3<br>\n</p>")
     ("#+name: this\n#+begin_verse\n#+end_verse"
      "<p id=\"this\"></p>")
     ("#+attr__:[hi]\n#+begin_verse\n\n\n#+end_verse"
      "<p class=\"hi\">\n<br>\n<br>\n</p>")
     ;; `#+attr_html' is the fallback attribute syntax
     ("#+attr_html: :class foo\n#+begin_verse\na\n#+end_verse"
      "<p class=\"foo\">\na<br>\n</p>")
     ;; a caption is dropped: a verse block has no W3C caption home
     ("#+caption: Cap\n#+begin_verse\na\n#+end_verse"
      "<p>\na<br>\n</p>")
     ;; consecutive Org line breaks: one <br> each, none doubled
     ("#+begin_verse\na\\\\\n\\\\\nb\n#+end_verse"
      "<p>\na<br>\n<br>\nb<br>\n</p>")
     ;; a line break as the block's last line is absorbed too
     ("#+begin_verse\na\\\\\n#+end_verse" "<p>\na<br>\n</p>")
     ;; a raw <br> at line end (with or without trailing space/tab) is absorbed
     ("#+begin_verse\na@@h:<br>@@\nb\n#+end_verse" "<p>\na<br>\nb<br>\n</p>")
     ("#+begin_verse\na@@h:<br>@@ \t\nb\n#+end_verse"
      "<p>\na<br>\nb<br>\n</p>"))
   t)
  ;; A named verse block gets its name as id, matching a link to it.
  (let ((out (org-export-string-as
              "[[this][go]]\n\n#+name: this\n#+begin_verse\na\n#+end_verse"
              'w3ctr t)))
    ($s (string-match-p "href=\"#this\"" out))
    ($s (string-match-p "<p id=\"this\">\na<br>\n</p>" out)))
  ;; A synthetic element with nil CONTENTS falls back to "", and
  ;; content without a trailing newline keeps leading spaces without
  ;; adding a trailing <br>.
  ($l (t-verse-block '(verse-block nil) nil nil) "<p></p>")
  ($l (t-verse-block '(verse-block nil) "  a" nil) "<p>\n&#xa0;&#xa0;a</p>")
  ;; Uppercase <BR> is not absorbed even under `case-fold-search' = t,
  ;; and the inserted <br> stays lowercase.
  (let ((case-fold-search t))
    ($l (t-verse-block '(verse-block nil) "a<BR>\nb\n" nil)
        "<p>\na<BR><br>\nb<br>\n</p>")))

;;;; LaTeX

(ert-deftest t-latex-fragment ()
  "Tests for `org-w3ctr-latex-fragment'."
  ;; NB: for `verbatim', Org expands the fragment itself (ox.el) and
  ;; never calls the back-end transcoder, so only `mathjax' is tested.
  (t-check-element-values
   #'t-latex-fragment
   '(("$x^2$" "\\(x^2\\)")
     ("$$x^2$$" "\\[x^2\\]")
     ("\\(x\\)" "\\(x\\)")
     ("\\[x\\]" "\\[x\\]")
     ("$a < b & c$" "\\(a &lt; b &amp; c\\)"))
   t '(:with-latex mathjax))
  ;; under `tex:nil' ox.el prunes the fragment: no call at all
  (t-check-element-values
   #'t-latex-fragment
   '(("$x^2$"))
   t '(:with-latex nil))
  ;; the legacy t alias renders like mathjax end to end
  (t-check-element-values
   #'t-latex-fragment
   '(("$x^2$" "\\(x^2\\)"))
   t '(:with-latex t))
  ;; `custom' reaches the renderer with the fragment and INFO, pinning
  ;; both the MODE and the INFO passthrough, while a delimiter-less
  ;; fragment passes default-display = nil and stays plain escaped text
  (t-check-element-values
   #'t-latex-fragment
   '(("$x^2$" "<C>$x^2$</C>")
     ("\\foo{a < b}" "\\foo{a &lt; b}"))
   t (list :with-latex 'custom :html-math-custom-format-function
           (lambda (f _i) (format "<C>%s</C>" f))))
  ;; a nil :value (not parser-reachable) degrades to the empty string
  ($l (t-latex-fragment (org-element-create 'latex-fragment)
                        nil (list :with-latex 'mathjax))
      ""))

(ert-deftest t-latex-fragment-link-description ()
  "Keep the outer link and render the equation number in its description."
  (t-test-with-jstools "mathjax"
    (let ((doc ($c "[[https://example.org][see \\eqref{energy} or \\ref{energy}]]\n\n"
                   "[[https://example.org][math \\(\\eqref{energy}\\)]]\n\n"
                   "Outside \\eqref{energy}.\n\n"
                   "\\begin{equation}\nx=1 \\label{energy}\n\\end{equation}")))
      (dolist (mode '(mathml-by-mathjax svg-by-mathjax))
        (let* ((opts (list :with-latex mode))
               (html (org-export-string-as doc 'w3ctr t opts))
               (prefix "<p><a href=\"https://example.org\">math ")
               (start (string-search prefix html)))
          ($s (string-search "<a href=\"https://example.org\">see (1) or 1</a>" html))
          ($s (string-search "Outside <a href=\"#mjx-eqn%3Aenergy\">(1)</a>." html))
          ($s (string-search "id=\"mjx-eqn:energy\"" html))
          ($s start)
          (let* ((beg (+ start (length prefix)))
                 (end (string-search "</a></p>" html beg)))
            ($s end)
            (let ((math (substring html beg end)))
              ($n (string-search "<a " math))
              ($n (string-search "#mjx-eqn" math))
              (if (eq mode 'mathml-by-mathjax)
                  ($s (string-search "<mtext>(1)</mtext>" math))
                ($s (string-search "<use" math))
                ($s (string-search "xlink:href=\"#MJX-" math)))))
          (let ((err (should-error
                      (org-export-string-as
                       "[[https://example.org][see \\eqref{absent}]]" 'w3ctr t opts)
                      :type 'org-w3ctr-error)))
            ($s (string-search "unresolved equation reference" (cadr err)))
            ($s (string-search "absent" (cadr err)))))))))

(ert-deftest t-latex-environment ()
  "Tests for `org-w3ctr-latex-environment'."
  (t-check-element-values
   #'t-latex-environment
   `(("\\begin{equation}\nx=1\n\\end{equation}"
      "\\begin{equation}\nx=1\n\\end{equation}")
     ;; the value keeps its content but loses common indentation
     ("  \\begin{equation}\n  x=1\n  \\end{equation}"
      "\\begin{equation}\nx=1\n\\end{equation}")
     ;; attributes, names, and captions are ignored
     (,($c "#+name: eq1\n#+caption: Cap\n#+attr__: [cls]\n"
           "\\begin{equation}\nx=1\n\\end{equation}")
      "\\begin{equation}\nx=1\n\\end{equation}")
     ;; HTML special characters are escaped in mathjax mode
     ("\\begin{align}\na &< b\n\\end{align}"
      "\\begin{align}\na &amp;&lt; b\n\\end{align}"))
   t '(:with-latex mathjax))
  ;; under `tex:nil' ox.el prunes the environment: no call at all
  (t-check-element-values
   #'t-latex-environment
   '(("\\begin{equation}\nx=1\n\\end{equation}"))
   t '(:with-latex nil))
  ;; `custom' pins the MODE and INFO passthrough, as for the fragment
  (t-check-element-values
   #'t-latex-environment
   '(("\\begin{equation}\nx=1\n\\end{equation}"
      "<C>\\begin{equation}\nx=1\n\\end{equation}</C>"))
   t (list :with-latex 'custom :html-math-custom-format-function
           (lambda (f _i) (format "<C>%s</C>" f))))
  ;; a nil :value (not parser-reachable) degrades to the empty string
  ($l (t-latex-environment (org-element-create 'latex-environment)
                           nil (list :with-latex 'mathjax))
      ""))

;;;; Paragraph

(ert-deftest t--wrap-image ()
  "Tests for `org-w3ctr--wrap-image'."
  ($l (t--wrap-image "" "" "") "<figure>\n</figure>")
  ($l (t--wrap-image "hello" "" "")
      "<figure>\nhello\n</figure>")
  ($l (t--wrap-image "  hello \n " "  \n " "")
      "<figure>\nhello\n</figure>")
  ($l (t--wrap-image "hello" " abc" "")
      "<figure>\nhello\n<figcaption>abc</figcaption>\n</figure>")
  ;; ATTRS is inserted verbatim inside the tag; CAPTION is trimmed
  ($l (t--wrap-image "" "\ntest\n" " class=\"x\"")
      "<figure class=\"x\">\n<figcaption>test</figcaption>\n</figure>")
  ;; contents, caption and attrs together
  ($l (t--wrap-image "<img>" "cap" " id=\"i\"")
      "<figure id=\"i\">\n<img>\n<figcaption>cap</figcaption>\n</figure>"))

(ert-deftest t-paragraph ()
  "Tests for `org-w3ctr-paragraph'."
  (t-check-element-values
   #'t-paragraph
   `(("123" "<p>123</p>")
     ("123\n 234" "<p>123\n 234</p>")
     ;; trim
     ("    123" "<p>123</p>")
     ("123\n\t234" "<p>123\n\t234</p>")
     ;; two newline, two paragraph
     ("123\n\n234" "<p>234</p>" "<p>123</p>")
     ;; unordered list item's first object: bare when alone or followed
     ;; at most by a sub-list
     ("- 123 234" "123 234")
     ("- [ ] 123" "123")
     ("- 123\n 234" "123\n234")
     ("- 123\n  - sub" "sub" "123")
     ;; multi-block items keep <p> on the first paragraph too, even when
     ;; a sub-list immediately follows it, so `li > p:first-child' /
     ;; `dd > p:first-child' spacing works
     ("- 123\n  - sub\n\n  after" "<p>after</p>" "sub" "<p>123</p>")
     ("- 123\n\n   234" "<p>234</p>" "<p>123</p>")
     ("- term :: text\n\n  more" "<p>more</p>" "<p>text</p>")
     ;; a standalone image in a list item is still wrapped in <figure>
     ("- [[./1.png]]\n\n  after"
      "<p>after</p>"
      "<figure>\n<img src=\"./1.png\" alt=\"\">\n</figure>")
     ("-\n  #+attr_html: :class foo\n  [[./1.png]]"
      "<figure class=\"foo\">\n<img src=\"./1.png\" alt=\"\">\n</figure>")
     ;; single-paragraph list item with attributes gets <span>; in a
     ;; multi-paragraph item the first paragraph gets <p>
     ("-\n  #+attr__: [example]\n  123"
      "<span class=\"example\">123</span>")
     ("-\n  #+name: id\n  123\n\n  #+name: id2\n  456"
      "<p id=\"id2\">456</p>" "<p id=\"id\">123</p>")
     ;; standalone image
     ("[[./1.png]]"
      "<figure>\n<img src=\"./1.png\" alt=\"\">\n</figure>")
     ("  [[./1.png]]  "
      "<figure>\n<img src=\"./1.png\" alt=\"\">\n</figure>")
     ("#+name: id\n#+caption:cap\n[[./1.png]]"
      ,($c "<figure id=\"id\">\n<img src=\"./1.png\" alt=\"\">\n"
           "<figcaption>cap</figcaption>\n</figure>"))
     ("#+caption: *Bold*\n[[./1.png]]"
      ,($c "<figure>\n<img src=\"./1.png\" alt=\"\">\n"
           "<figcaption><b>Bold</b></figcaption>\n</figure>"))
     ;; empty caption
     ("#+caption: \n[[./1.png]]"
      "<figure>\n<img src=\"./1.png\" alt=\"\">\n</figure>")
     ("#+attr__:[sidefigure]\n[[./2.gif]]"
      ,($c "<figure class=\"sidefigure\">"
           "\n<img src=\"./2.gif\" alt=\"\">\n</figure>"))
     ("[[./1.png][name]]" "<p><a href=\"./1.png\">name</a></p>")
     ("[[https://example.com/1.jpg][file:1.jpg]]"
      ,($c "<figure>\n<a href=\"https://example.com/1.jpg\">"
           "<img src=\"1.jpg\" alt=\"\"></a>\n</figure>"))
     ;; `#+attr_html' applies to the <figure>, just like every other block
     ("#+attr_html: :class foo\n[[./1.png]]"
      "<figure class=\"foo\">\n<img src=\"./1.png\" alt=\"\">\n</figure>")
     ("#+attr_html: :class foo\n[[https://example.com/1.jpg][file:1.jpg]]"
      ,($c "<figure class=\"foo\">\n<a href=\"https://example.com/1.jpg\">"
           "<img src=\"1.jpg\" alt=\"\"></a>\n</figure>"))
     ;; image attributes go to the <img>; the rest stay on the <figure>
     ("#+name: id\n#+attr_html: :alt Tile :width 48 :class foo\n[[./1.png]]"
      ,($c "<figure id=\"id\" class=\"foo\">\n"
           "<img src=\"./1.png\" alt=\"Tile\" width=\"48\">\n</figure>"))
     ;; `#+attr__' splits the same way
     ("#+attr__: [foo] (alt \"Tile\") (width 48) ismap\n[[./1.png]]"
      ,($c "<figure class=\"foo\">\n"
           "<img src=\"./1.png\" alt=\"Tile\" width=\"48\" ismap>\n</figure>"))
     ;; historical image attributes stay on the <img>, unchanged
     ("#+attr_html: :border 0 :align center\n[[./1.png]]"
      ,($c "<figure>\n<img src=\"./1.png\" alt=\"\" border=\"0\" "
           "align=\"center\">\n</figure>"))
     (,($c "#+attr_html: :alt Tile :class foo\n"
           "[[https://example.com/1.jpg][file:1.jpg]]")
      ,($c "<figure class=\"foo\">\n<a href=\"https://example.com/1.jpg\">"
           "<img src=\"1.jpg\" alt=\"Tile\"></a>\n</figure>"))
     ;; in a non-standalone paragraph `:attr_html' stays on the <p>,
     ;; image attributes included
     ("#+attr_html: :width 4\n[[./1.png]] text"
      ,($c "<p width=\"4\"><img src=\"./1.png\" alt=\"\"> text</p>"))
     ;; in a non-standalone paragraph `:attr_html' stays on the <p>
     ("#+attr_html: :class foo\n[[./1.png]] [[./2.png]]"
      ,($c "<p class=\"foo\"><img src=\"./1.png\" alt=\"\"> "
           "<img src=\"./2.png\" alt=\"\"></p>"))
     ;; `#+attr__' takes priority over `#+attr_html' on <figure>
     (,($c "#+attr__: [bar]\n#+attr_html: :class foo\n"
           "[[https://example.com/1.jpg][file:1.jpg]]")
      ,($c "<figure class=\"bar\">\n"
           "<a href=\"https://example.com/1.jpg\">"
           "<img src=\"1.jpg\" alt=\"\"></a>\n</figure>"))
     ;; a caption on a regular paragraph is dropped
     ("#+caption: Cap\nregular text" "<p>regular text</p>"))
   t)
  ;; `:src' on a standalone image is rejected end to end, so the
  ;; paragraph path checks it too.
  ($e! (org-export-string-as "#+attr_html: :src b.png\n[[./1.png]]"
                             'w3ctr t '(:section-numbers nil))
       'org-w3ctr-error)
  ;; A data-URI standalone image can supply a real `:alt' end to end.
  (let ((saved-params (copy-sequence org-link-parameters)))
    (unwind-protect
        (progn
          (org-link-set-parameters "data")
          (t-check-element-values
           #'t-paragraph
           `((,($c "#+attr_html: :alt Embedded tile :width 48\n"
                   "[[data:image/png;base64,QUJD]]")
              ,($c "<figure>\n<img src=\"data:image/png;base64,QUJD\" "
                   "alt=\"Embedded tile\" width=\"48\">\n</figure>")))
           t '(:html-inline-image-rules (("data" . ".")))))
      (setq org-link-parameters saved-params)
      (org-link-make-regexps)))
  ;; When inline images are disabled, a sole image link stays a <p>, not
  ;; a <figure>.
  (t-check-element-values
   #'t-paragraph
   '(("[[./1.png]]" "<p><a href=\"./1.png\">./1.png</a></p>"))
   t '(:html-inline-images nil))
  ;; Math pruned under `tex:nil' leaves only the paragraph's attributes.
  (t-check-element-values
   #'t-paragraph
   '(("$x^2$" "")
     ("- $x^2$" "")
     ("#+attr__: [x]\n$x^2$" "<span class=\"x\"></span>"))
   t '(:with-latex nil)))

(ert-deftest t-paragraph-empty-anchor ()
  "Keep named and explicitly identified paragraphs addressable after pruning."
  (let ((html (org-export-string-as
               ($c "[[p][go]]\n\n#+name: p\n$x$\n\n"
                   "-\n  #+name: item\n  #+attr__: (id custom)\n  @@latex:x@@")
               'w3ctr t '(:with-latex nil))))
    ($s (string-search "<a href=\"#p\">go</a>" html))
    ($s (string-search "<span id=\"p\"></span>" html))
    ($s (string-search "<li><span id=\"custom\"></span></li>" html)))
  (t-check-element-values
   #'t-paragraph '(("#+name: p\n#+attr__: (id nil)\n@@latex:x@@" "")) t))

(ert-deftest t-paragraph-empty-attrs ()
  "Keep an empty span only when the paragraph has attributes to emit."
  (t-check-element-values
   #'t-paragraph
   '(("#+attr_html: :class hook :data-x 1\n@@html:@@"
      "<span class=\"hook\" data-x=\"1\"></span>")
     ("#+name: p\n#+attr_html: :class hook\n$x$"
      "<span id=\"p\" class=\"hook\"></span>")
     ("#+name: p\n#+attr__: (id nil) [hook]\n$x$"
      "<span class=\"hook\"></span>")
     ("#+attr__: (class nil)\n@@html:@@" "")
     ("@@html:@@" ""))
   t '(:with-latex nil)))

(ert-deftest t-paragraph-figure-attrs ()
  "Resolve a link to the figure's explicit id and split its image attributes."
  (let ((html (org-export-string-as
               ($c "[[pic][go]]\n\n#+name: pic\n#+caption: *Title*\n"
                   "#+attr__: (id shown) [sidefigure] (alt \"A&B\")\n[[file:img.png]]")
               'w3ctr t)))
    ($s (string-search "<a href=\"#shown\">go</a>" html))
    ($s (string-search
         ($c "<figure id=\"shown\" class=\"sidefigure\">\n"
             "<img src=\"img.png\" alt=\"A&amp;B\">\n"
             "<figcaption><b>Title</b></figcaption>\n</figure>")
         html))))

(ert-deftest t-paragraph-figure-custom-protocol ()
  "A protocol handler controls link contents while the paragraph keeps its figure."
  (let ((calls 0))
    (cl-letf (((symbol-function 'org-export-custom-protocol-maybe)
               (lambda (&rest _) (setq calls (1+ calls)) "Custom")))
      (let ((html (org-export-string-as "#+caption: Title\n[[file:a.png]]" 'w3ctr t)))
        ($s (string-search "<figure>\nCustom\n<figcaption>Title</figcaption>\n</figure>"
                           html))
        ($l calls 1)))))

;;;; Fontify token IR

(defun t-test-default-fontify-faces ()
  "Return the shipped face-to-slug table for tests of default highlighting."
  (eval (car (get 't-fontify-faces 'standard-value)) t))

(defun t-test-fontify-info (&rest plist)
  "Return a fresh INFO for the fontify functions.
PLIST comes first, so its keys win, then the current values of the
fontify options (`org-w3ctr--fontify-default-info').  The list is
fresh: the code under test may store its state in it."
  (append plist (t--fontify-default-info)))

(ert-deftest t--fontify-face-table ()
  "Tests for `org-w3ctr--fontify-face-table'."
  (let ((t-fontify-faces
         (eval (car (get 't-fontify-faces 'standard-value)) t))
        (t-fontify-extra-faces nil))
    ($l (t--fontify-face-table (t-test-fontify-info)) t-fontify-faces)
    ;; An extra entry comes first, so it shadows the default one; slugs
    ;; may contain digits and hyphens after the leading letter.
    (let ((table (t--fontify-face-table
                  (t-test-fontify-info :html-fontify-extra-faces
                                       '((font-lock-keyword-face . "kw")
                                         (my-face . "k2-a"))))))
      ($l (car table) '(font-lock-keyword-face . "kw"))
      ($l (cdr (assq 'font-lock-keyword-face table)) "kw")
      ($l (cdr (assq 'my-face table)) "k2-a"))
    ;; Malformed entries fail loudly; slugs are lowercase even under
    ;; `case-fold-search'.
    (let ((case-fold-search t))
      (dolist (bad '(("face" . "x") (nil . "x") (t . "x") (:kw . "x")
                     (foo . "") (foo . "K") (foo . "1a") (foo . "-a")
                     (foo . "a_b") (foo . "a\n") (foo . k) foo))
        ($e!l (t--fontify-face-table
               (t-test-fontify-info :html-fontify-extra-faces (list bad)))
              (list 'org-w3ctr-error
                    (format "Malformed fontify face entry: %S" bad)))))
    ($e!l (t--fontify-face-table (t-test-fontify-info :html-fontify-faces 'x))
          '(org-w3ctr-error "Fontify faces must be a list: x"))
    ($e!l (t--fontify-face-table
           (t-test-fontify-info :html-fontify-extra-faces 'x))
          '(org-w3ctr-error "Fontify extra faces must be a list: x"))
    ($e!l (t--fontify-face-table
           (t-test-fontify-info :html-fontify-extra-faces '((foo . "k") . bar)))
          '(org-w3ctr-error
            "Fontify extra faces must be a list: ((foo . \"k\") . bar)"))))

(ert-deftest t--fontify-face-table-cache ()
  "Validated face table is cached by `eq' in state and invalidated on change."
  (let* ((t--fontify-last-state nil)
         (extra (list (cons 'foo "k")))
         (info (t-test-fontify-info :html-fontify-extra-faces extra))
         (_state (t--fontify-state info))
         (t1 (t--fontify-face-table info))
         (t2 (t--fontify-face-table info)))
    ($q t1 t2)
    ;; Identical input lists reuse the table without revalidating it.
    (setcdr (car extra) "INVALID")
    ($q t1 (t--fontify-face-table info))
    (t--pput info :html-fontify-extra-faces (copy-tree extra))
    ($e!l (t--fontify-face-table info)
          '(org-w3ctr-error "Malformed fontify face entry: (foo . \"INVALID\")"))
    (t--pput info :html-fontify-extra-faces '((bar . "s")))
    (let ((t3 (t--fontify-face-table info)))
      ($nq t1 t3)
      ($l (car t3) '(bar . "s"))
      (t--pput info :html-fontify-faces '((baz . "z")))
      (let ((t4 (t--fontify-face-table info)))
        ($nq t3 t4)
        ($s (member '(baz . "z") t4))))))

(ert-deftest t--fontify-slugs ()
  "Tests for `org-w3ctr--fontify-slugs'."
  (let ((info (t-test-fontify-info
               :html-fontify-faces '((bold . "b") (italic . "i"))
               :html-fontify-extra-faces '((strong . "b") (custom . "extra")))))
    ($l (sort (copy-sequence (t--fontify-slugs info)) #'string<)
        '("b" "extra" "i"))))

(ert-deftest t--fontify-slugs-stylesheet ()
  "The shipped stylesheet has rules for exactly the default token slugs."
  (let* ((css (file-name-concat t--dir "assets" "style.css"))
         (faces (eval (car (get 't-fontify-faces 'standard-value)) t))
         (slugs (t--fontify-slugs
                 (t-test-fontify-info :html-fontify-faces faces
                                      :html-fontify-extra-faces nil))))
    (skip-unless (file-readable-p css))
    (with-temp-buffer
      (insert-file-contents css)
      (let ((case-fold-search nil)
            rules)
        (while (re-search-forward "^\\.tok-\\([a-z][a-z0-9-]*\\) {" nil t)
          (push (match-string 1) rules))
        ($l (sort (copy-sequence slugs) #'string<)
            (sort rules #'string<))))))

(ert-deftest t--fontify-slugs-cache ()
  "Slugs list is cached in an existing fontify state and invalidated on change."
  (let* ((t--fontify-last-state nil)
         (info (t-test-fontify-info :html-fontify-extra-faces '((foo . "zz"))))
         (_state (t--fontify-state info))
         (s1 (t--fontify-slugs info))
         (s2 (t--fontify-slugs info)))
    ($q s1 s2)
    (t--pput info :html-fontify-extra-faces '((bar . "yy")))
    (let ((s3 (t--fontify-slugs info)))
      ($nq s1 s3)
      ($s (member "yy" s3))
      ($n (member "zz" s3)))))

(ert-deftest t--fontify-lang-entry ()
  "Tests for `org-w3ctr--fontify-lang-entry'."
  (cl-flet ((entry (alist lang)
              (t--fontify-lang-entry
               lang (t-test-fontify-info :html-fontify-lang-alist alist))))
    ($l (entry '(("c" :font-lock c-mode) ("sh" :shiki "bash")) "sh")
        '(:shiki "bash"))
    ;; The first entry for LANG wins; an empty plist is an entry.
    ($l (entry '(("c" :font-lock c-mode) ("c" :font-lock nil)) "c")
        '(:font-lock c-mode))
    ($n (entry '(("c")) "c"))
    ($n (entry '(("c" :font-lock c-mode)) "sh"))
    ($n (entry nil "c"))
    ;; Every entry is checked, not only the one asked for.
    ;; Keys are distinct keywords, but any keyword will do.
    ($l (entry '(("c" :my-engine x)) "c") '(:my-engine x))
    ;; nil LANG validates the alist and returns nil.
    ($n (entry '(("c" :font-lock c-mode)) nil))
    ($e!l (entry '(("" :font-lock c-mode)) nil)
          '(org-w3ctr-error
            "Malformed fontify language entry: (\"\" :font-lock c-mode)"))
    ;; `:font-lock' is a non-keyword symbol other than t, `:shiki' nil or a
    ;; non-blank string, and LANG a non-blank string.
    ($l (entry '(("c" :font-lock nil :shiki nil)) "c")
        '(:font-lock nil :shiki nil))
    ($l (entry '(("c" :font-lock no-such-mode)) "c") '(:font-lock no-such-mode))
    (dolist (bad '(("c" . c-mode) ("c" :font-lock) (c :font-lock c-mode) "c"
                   ("" :font-lock c-mode) (" " :font-lock c-mode)
                   ("c" font-lock c-mode) ("c" :font-lock c-mode :font-lock nil)
                   ("c" :font-lock "c-mode") ("c" :font-lock t)
                   ("c" :font-lock :kw)
                   ("c" :shiki emacs-lisp) ("c" :shiki "")
                   ("c" :shiki " ") ("c" :shiki 1)))
      ($e!l (entry (list '("sh" :shiki "bash") bad) "sh")
            (list 'org-w3ctr-error
                  (format "Malformed fontify language entry: %S" bad))))
    ($e!l (entry 'x "c")
          '(org-w3ctr-error "Fontify language alist must be a list: x"))
    ($e!l (entry '(("c") . x) "c")
          '(org-w3ctr-error
            "Fontify language alist must be a list: ((\"c\") . x)"))))

(ert-deftest t--fontify-lang-entry-cache ()
  "Language alist validation is cached by `eq' in state and reset on swap."
  (let* ((t--fontify-last-state nil)
         (alist (copy-tree '(("c" :font-lock c-mode))))
         (info (t-test-fontify-info :html-fontify-lang-alist alist))
         (state (t--fontify-state info)))
    ($l (t--fontify-lang-entry "c" info) '(:font-lock c-mode))
    ($q (car (gethash '(cache . lang-alist) state)) alist)
    ;; Mutating ALIST in place keeps `eq', proving the cache skips validation.
    (setcar (car alist) "")
    ($n (t--fontify-lang-entry "c" info))
    (t--pput info :html-fontify-lang-alist '(("" :font-lock c-mode)))
    ($e!l (t--fontify-lang-entry "c" info)
          '(org-w3ctr-error
            "Malformed fontify language entry: (\"\" :font-lock c-mode)"))
    ;; A keyword value like `:miss' on an unpopulated cache still fails loudly.
    (remhash '(cache . lang-alist) state)
    (t--pput info :html-fontify-lang-alist :miss)
    ($e!l (t--fontify-lang-entry nil info)
          '(org-w3ctr-error "Fontify language alist must be a list: :miss"))))

(ert-deftest t--fontify-check-tokens ()
  "Tests for `org-w3ctr--fontify-check-tokens'."
  (let* ((faces (eval (car (get 't-fontify-faces 'standard-value)) t))
         (info (t-test-fontify-info :html-fontify-faces faces
                                    :html-fontify-extra-faces nil))
         (tokens '(("k" . "ab") (nil . "c") ((style . "color: red;") . "d"))))
    ;; Well-formed tokens come back as they are.
    ($q (t--fontify-check-tokens tokens "abcd" 'eng info) tokens)
    ($n (t--fontify-check-tokens nil "" 'eng info))
    ;; The shape of the list and of each token.
    ($e!l (t--fontify-check-tokens '(a . b) "x" 'eng info)
          '(org-w3ctr-error "Engine eng returned a non-list: (a . b)"))
    (dolist (bad '("x" (nil . "") (nil . 1) ("zz" . "a") (k . "a")
                   ((style . 1) . "a") ((style . "") . "a")
                   ((style . "  \t\n") . "a") ((style "x") . "a")
                   ((css . "x") . "a")))
      ($e!l (t--fontify-check-tokens (list bad) "a" 'eng info)
            (list 'org-w3ctr-error
                  (format "Engine eng returned a malformed token: %S" bad))))
    ;; The texts must give back the code exactly: no loss, no excess.
    (dolist (code '("abc" "a" "ab " "ba"))
      ($e!l (t--fontify-check-tokens '((nil . "ab")) code 'eng info)
            '(org-w3ctr-error
              "Engine eng returned tokens that do not add up to the code")))
    ($e!l (t--fontify-check-tokens nil "a" 'eng info)
          '(org-w3ctr-error
            "Engine eng returned tokens that do not add up to the code"))
    ;; Which slugs are known depends on INFO.
    (let ((extra (t-test-fontify-info
                  :html-fontify-faces faces
                  :html-fontify-extra-faces '((foo . "zz")))))
      ($l (t--fontify-check-tokens '(("zz" . "a")) "a" 'eng extra)
          '(("zz" . "a"))))))

(ert-deftest t--fontify-merge ()
  "Tests for `org-w3ctr--fontify-merge'."
  ($n (t--fontify-merge nil))
  (let* ((tokens (list '("k" . "a") '("k" . "b") '("k" . "c")
                       '(nil . "d") '(nil . "e")
                       '("k" . "f")
                       '((style . "x") . "g") '((style . "x") . "h")
                       '((style . "y") . "i")))
         (copy (copy-tree tokens)))
    ($l (t--fontify-merge tokens)
        '(("k" . "abc") (nil . "de") ("k" . "f")
          ((style . "x") . "gh") ((style . "y") . "i")))
    ;; The input is left alone.
    ($l tokens copy))
  ;; Long runs are joined in a single pass without argument-limit trouble.
  (let ((many (make-list 5000 '("k" . "x"))))
    ($l (t--fontify-merge many) (list (cons "k" (make-string 5000 ?x))))))

(ert-deftest t--fontify-render ()
  "Tests for `org-w3ctr--fontify-render'."
  ($l (t--fontify-render nil) "")
  ($l (t--fontify-render '((nil . "(") ("k" . "defun") (nil . " x)")))
      "(<span class=\"tok-k\">defun</span> x)")
  ;; Escaping happens here and only here.
  ($l (t--fontify-render '(("k" . "<&>") (nil . "<&>")))
      "<span class=\"tok-k\">&lt;&amp;&gt;</span>&lt;&amp;&gt;")
  ;; A whitespace-only run is never wrapped, whatever its class.
  ($l (t--fontify-render '(("k" . "  \n\t\r\f ")
                           ((style . "color: red;") . " \r\f\n\t")
                           ("c" . " ;c")))
      "  \n\t\r\f  \r\f\n\t<span class=\"tok-c\"> ;c</span>")
  ;; Adjacent runs of one class are not merged here.
  ($l (t--fontify-render '(("k" . "a") ("k" . "b")))
      "<span class=\"tok-k\">a</span><span class=\"tok-k\">b</span>")
  ;; An inline style is escaped as an attribute value (`&', `<', `>', `"', `'').
  ($l (t--fontify-render '(((style . "a&b<c>d\"e'f") . "<x>")))
      "<span style=\"a&amp;b&lt;c&gt;d&quot;e&apos;f\">&lt;x&gt;</span>"))

(ert-deftest t--fontify-render-roundtrip ()
  "Exhaustive sweep: rendering loses nothing and wraps the right runs."
  ;; Every string of length 1 to 3 over an alphabet of HTML-special
  ;; characters, quotes, a newline, a space and a letter is rendered
  ;; with no class and with a class; the result must be escaped,
  ;; stripping the span and decoding the three entities must give the
  ;; string back, and a span must appear exactly when there is a class
  ;; and the string is not all whitespace.
  (let* ((alphabet '("<" "&" ">" "\"" "'" "\n" " " "a"))
         (strings alphabet)
         (longest alphabet))
    ;; Extend the strings of the previous length by one character.
    (dotimes (_ 2)
      (setq longest (mapcan (lambda (s) (mapcar (lambda (c) ($c s c))
                                                alphabet))
                            longest)
            strings (append strings longest)))
    ($l (length strings) (+ 8 64 512))
    (dolist (text strings)
      (dolist (class '(nil "k"))
        (let* ((out (t--fontify-render (list (cons class text))))
               (open "<span class=\"tok-k\">")
               (wrapped (and (string-prefix-p open out)
                             (string-suffix-p "</span>" out)))
               (inner (if wrapped
                          (substring out (length open) (- (length "</span>")))
                        out)))
          ;; Escaped: no raw angle bracket, every `&' starts an entity.
          ;; (Decoding alone could not tell: unescaped text decodes to
          ;; itself.)
          ($n (string-match-p
               "[<>&]" (replace-regexp-in-string "&\\(?:amp\\|lt\\|gt\\);"
                                                 "" inner)))
          ($l (string-replace
               "&amp;" "&"
               (string-replace "&gt;" ">" (string-replace "&lt;" "<" inner)))
              text)
          ($l (and wrapped t)
              (and class (string-match-p "[^ \n]" text) t)))))))

(ert-deftest t--fontify-split-lines ()
  "Tests for `org-w3ctr--fontify-split-lines'."
  ($n (t--fontify-split-lines nil))
  ($l (t--fontify-split-lines '((nil . "abc")))
      '(((nil . "abc"))))
  ;; A multi-line token preserves its class on every line.
  ($l (t--fontify-split-lines '(("c" . "a\nb\nc")))
      '((("c" . "a")) (("c" . "b")) (("c" . "c"))))
  ;; Mixed tokens and blank lines.
  ($l (t--fontify-split-lines '(("k" . "if") (nil . " x\n\n") ("k" . "end")))
      '((("k" . "if") (nil . " x"))
        nil
        (("k" . "end"))))
  ;; Trailing newline produces a trailing empty line.
  ($l (t--fontify-split-lines '((nil . "a\n")))
      '(((nil . "a")) nil))
  ;; CRLF, standalone CR, and cross-token CR+LF split without stray CR.
  ($l (t--fontify-split-lines '(("c" . "a\r\nb\rc\nd")))
      '((("c" . "a")) (("c" . "b")) (("c" . "c")) (("c" . "d"))))
  ($l (t--fontify-split-lines '(("c" . "hi\r") (nil . "\n") ("k" . "y")))
      '((("c" . "hi")) (("k" . "y"))))
  ($l (t--fontify-split-lines '((nil . ""))) '(nil)))

(ert-deftest t--fontify-render-lines ()
  "Tests for `org-w3ctr--fontify-render-lines'."
  ($l (t--fontify-render-lines nil) "")
  ;; A literal tab and the highlighted tokens share one content box per line.
  ($l (t--fontify-render-lines '((nil . "\t") ("c" . "a\n<b>")))
      ($c (t-test-numbered-line "\t<span class=\"tok-c\">a</span>") "\n"
          (t-test-numbered-line "<span class=\"tok-c\">&lt;b&gt;</span>")))
  ($l (t--fontify-render-lines '((nil . "a\n\nb")))
      ($c (t-test-numbered-line "a") "\n" (t-test-numbered-line "") "\n"
          (t-test-numbered-line "b"))))

;;;; Fontify report

(ert-deftest t--fontify-state ()
  "Tests for `org-w3ctr--fontify-state'."
  (let ((t--fontify-last-state nil)
        (info (t-test-fontify-info)))
    (let ((state (t--fontify-state info)))
      ($s (hash-table-p state))
      ;; Keys are fresh (KIND . KEY) conses.
      ($q (hash-table-test state) 'equal)
      ;; Stored in INFO and published as the last state.
      ($q (t--pget info :html-fontify-state) state)
      ($q t--fontify-last-state state)
      ;; Later calls with the same INFO share it.
      ($q (t--fontify-state info) state)
      ;; Another export gets its own.
      ($nq (t--fontify-state (t-test-fontify-info)) state))
    ;; A nil or malformed INFO cannot hold state and fails loudly.
    (dolist (bad '(nil (:a) (:a . 1) x))
      ($e!l (t--fontify-state bad)
            '(org-w3ctr-error
              "Fontify state requires a non-empty info plist")))))

(ert-deftest t--fontify-note ()
  "Tests for `org-w3ctr--fontify-note'."
  (let ((state (make-hash-table :test #'equal)))
    ($l (t--fontify-note state 'engine 'font-lock) 1)
    ($l (t--fontify-note state 'engine 'font-lock) 2)
    ($l (t--fontify-note state 'decline 'font-lock) 1)
    ($l (gethash '(engine . font-lock) state) 2)))

(ert-deftest t--fontify-report-text ()
  "Tests for `org-w3ctr--fontify-report-text'."
  (let ((state (make-hash-table :test #'equal)))
    ($l (t--fontify-report-text state) "Nothing to report.\n")
    ;; Internal entries alone still produce an empty report.
    (puthash '(broken . boom) t state)
    (puthash '(cache . face-table) '(nil nil) state)
    ($l (t--fontify-report-text state) "Nothing to report.\n")
    (clrhash state)
    ;; Later sections are filled first: the order comes from
    ;; `org-w3ctr--fontify-report-sections', not from insertion.
    (t--fontify-note state 'unknown-slug "zz")
    (dotimes (_ 5) (t--fontify-note state 'missed-face 'foo))
    (dotimes (_ 2) (t--fontify-note state 'missed-face 'sh-quoted-exec))
    (dotimes (_ 2) (t--fontify-note state 'missed-face 'bold))
    (dotimes (_ 3) (t--fontify-note state 'engine 'font-lock))
    ;; Internal entries, with the non-count values a real export
    ;; stores, stay out of the report.
    (t--fontify-note state 'internal-marker 'x)
    (puthash '(broken . boom) t state)
    (puthash '(cache . lang-alist) '(nil . t) state)
    ;; Sections in their fixed order, rows by count then by name.
    ($l (t--fontify-report-text state)
        ($c "Blocks fontified, by engine\n"
            "     3  font-lock\n"
            "\n"
            "Faces without a slug (runs)\n"
            "     5  foo\n"
            "     2  bold\n"
            "     2  sh-quoted-exec\n"
            "\n"
            "Slugs an engine sent but no table knows\n"
            "     1  zz\n"))))

(ert-deftest t-show-fontify-report ()
  "Tests for `org-w3ctr-show-fontify-report'."
  (let ((t--fontify-last-state nil))
    ($e!l (t-show-fontify-report)
          '(user-error "No export has fontified code yet")))
  (let ((t--fontify-last-state (make-hash-table :test #'equal)))
    (t--fontify-note t--fontify-last-state 'engine 'font-lock)
    (with-temp-buffer
      (let ((report (current-buffer))
            (create (symbol-function 'get-buffer-create)))
        (cl-letf (((symbol-function 'get-buffer-create)
                   (lambda (name &optional inhibit-hooks)
                     (if (equal name "*ox-w3ctr fontify report*") report
                       (funcall create name inhibit-hooks)))))
          (save-window-excursion
            (t-show-fontify-report)
            ;; A second run replaces read-only text of the first even
            ;; when the report buffer is narrowed.
            (narrow-to-region (point-min) (point-min))
            (t--fontify-note t--fontify-last-state 'decline 'shiki)
            (t-show-fontify-report)
            ($q (current-buffer) report)
            ($l (buffer-string) (t--fontify-report-text t--fontify-last-state))
            ($s (derived-mode-p 'special-mode))
            ($s buffer-read-only)
            ($l (point) (point-min))
            ;; `g' (`revert-buffer') refreshes live from last state.
            (t--fontify-note t--fontify-last-state 'engine 'font-lock)
            (revert-buffer)
            ($l (buffer-string) (t--fontify-report-text t--fontify-last-state))
            ($l (point) (point-min))))))))

;;;; Fontify stylesheet

(ert-deftest t--fontify-stylesheet ()
  "Tests for `org-w3ctr--fontify-stylesheet'."
  ($l (t--fontify-stylesheet
       '(("k" :light "#111111" :dark "#eeeeee")
         ("c" :light "#222222" :dark "#dddddd" :style (italic bold))))
      ($c t--fontify-css-begin "\n"
          ":root {\n"
          "  --tok-k: light-dark(#111111, #eeeeee);\n"
          "  --tok-c: light-dark(#222222, #dddddd);\n"
          "}\n"
          ".tok-k { color: var(--tok-k); }\n"
          ".tok-c { color: var(--tok-c);"
          " font-weight: 700; font-style: italic; }\n"
          t--fontify-css-end "\n"))
  ;; Malformed entries fail loudly, also under `case-fold-search'.
  (let ((case-fold-search t))
    (dolist (bad '(("K" :light "#111111" :dark "#eeeeee")
                   ("k" :light "red" :dark "#eeeeee")
                   ("k" :light "#111111" :dark "#EEEEEE")
                   ("k" :light "#111111" :dark "#eeeee")
                   ("k" :light "#111111")
                   ("k" :light "#111111" :dark "#eeeeee" :style (underline))
                   ("k" :light "#111111" :dark "#eeeeee" :style bold)
                   ("k" :light "#111111" :dark "#eeeeee" :style (bold . italic))
                   (k :light "#111111" :dark "#eeeeee")
                   ("k" . :light)
                   "k"
                   ("k")
                   ("k" :light "#111111" :dark "#eeeeee" :style)
                   ("k" :light "#111111" :dark "#eeeeee" :styles (bold))
                   ("k" :light "#111111" :dark "#eeeeee" :light "#222222")
                   ("k" :light "#111111" :dark "#eeeeee"
                    :style (bold) :style (italic))))
      ($e!l (t--fontify-stylesheet (list bad))
            (list 'org-w3ctr-error
                  (format "Malformed fontify palette entry: %S" bad)))))
  ;; Slugs may carry digits and hyphens, keys come in any order, and
  ;; `:style' may be `(italic)' alone or `nil'.
  ($l (t--fontify-stylesheet '(("k2-a" :style (bold) :dark "#eeeeee"
                                :light "#111111")
                               ("i" :light "#222222" :dark "#dddddd"
                                :style (italic))
                               ("n" :light "#333333" :dark "#cccccc"
                                :style nil)))
      ($c t--fontify-css-begin "\n"
          ":root {\n"
          "  --tok-k2-a: light-dark(#111111, #eeeeee);\n"
          "  --tok-i: light-dark(#222222, #dddddd);\n"
          "  --tok-n: light-dark(#333333, #cccccc);\n"
          "}\n"
          ".tok-k2-a { color: var(--tok-k2-a); font-weight: 700; }\n"
          ".tok-i { color: var(--tok-i); font-style: italic; }\n"
          ".tok-n { color: var(--tok-n); }\n"
          t--fontify-css-end "\n"))
  ;; A slug defined twice is rejected, not emitted twice.
  ($e!l (t--fontify-stylesheet '(("k" :light "#111111" :dark "#eeeeee")
                                 ("c" :light "#222222" :dark "#dddddd")
                                 ("k" :light "#333333" :dark "#cccccc")))
        '(org-w3ctr-error "Duplicate fontify palette slug: \"k\""))
  ;; An empty, non-list or dotted palette signals `org-w3ctr-error'.
  ($e!l (t--fontify-stylesheet nil)
        '(org-w3ctr-error "Fontify palette must be a non-empty list: nil"))
  ($e!l (t--fontify-stylesheet 'x)
        '(org-w3ctr-error "Fontify palette must be a non-empty list: x"))
  ($e!l (t--fontify-stylesheet '(("k" :light "#111111" :dark "#eeeeee") . bad))
        (list 'org-w3ctr-error
              ($c "Fontify palette must be a non-empty list: "
                  "((\"k\" :light \"#111111\" :dark \"#eeeeee\") . bad)"))))

(defun t-test-css-theme-colours (property)
  "Read the light and dark values of PROPERTY from the stylesheet buffer."
  (goto-char (point-min))
  (let* ((colour (rx (or (seq "rgba(" (* (not (any "()"))) ")")
                         (+ (any "a-zA-Z0-9#")))))
         (decl (concat "^[ \t]*" (regexp-quote property) "[ \t]*:")))
    (unless (re-search-forward decl nil t)
      (ert-fail (format "Missing CSS property %s" property)))
    (unless (looking-at (rx (0+ space) "light-dark(" (0+ space)
                            (group (regexp colour)) (0+ space) "," (0+ space)
                            (group (regexp colour)) (0+ space) ");"))
      (ert-fail (format "Unsupported light-dark() value for %s" property)))
    (prog1 (list (match-string-no-properties 1) (match-string-no-properties 2))
      (when (re-search-forward decl nil t)
        (ert-fail (format "Multiple declarations of %s" property))))))

(defun t-test-css-background (colour &optional under)
  "Return sRGB channels for COLOUR composited over UNDER's sRGB channels.
Handle the named, hex and rgba() colours used by the shipped backgrounds."
  (pcase colour
    ("white" '(255 255 255))
    ("black" '(0 0 0))
    ((pred (string-match-p (rx string-start "#" (= 6 xdigit) string-end)))
     (mapcar (lambda (i) (string-to-number (substring colour i (+ i 2)) 16))
             '(1 3 5)))
    ((pred (string-match
            (rx string-start "rgba(" (* blank)
                (group (+ digit)) (* blank) "," (* blank)
                (group (+ digit)) (* blank) "," (* blank)
                (group (+ digit)) (* blank) "," (* blank)
                (group (or (+ digit) (seq (* digit) "." (+ digit))))
                (* blank) ")" string-end)))
     (pcase-let ((`(,r ,g ,b ,alpha)
                  (mapcar (lambda (i) (string-to-number (match-string i colour)))
                          '(1 2 3 4))))
       (unless (and (<= r 255) (<= g 255) (<= b 255) (<= 0 alpha 1)
                    (or under (= alpha 1)))
         (ert-fail (format "Invalid or unbacked CSS background %s" colour)))
       (seq-mapn (lambda (fg bg) (+ (* alpha fg) (* (- 1 alpha) bg)))
                 (list r g b) (or under '(0 0 0)))))
    (_ (ert-fail (format "Unsupported CSS background %s" colour)))))

(ert-deftest t--fontify-stylesheet-shipped ()
  "The shipped palette, the face table and the stylesheet agree."
  (let ((palette (eval (car (get 't-fontify-palette 'standard-value)) t))
        (faces (eval (car (get 't-fontify-faces 'standard-value)) t))
        (css (file-name-concat t--dir "assets" "style.css")))
    ;; Coverage: the palette has one entry per slug of the default
    ;; `org-w3ctr-fontify-faces'.
    ($l (sort (mapcar #'car palette) #'string<)
        (sort (delete-dups (mapcar #'cdr faces)) #'string<))
    ;; Numeric literals must stand apart from variables and constants.
    (dolist (theme '(:light :dark))
      (let ((number (plist-get (cdr (assoc "n" palette)) theme)))
        (dolist (slug '("v" "o"))
          (should-not (equal number (plist-get (cdr (assoc slug palette)) theme))))))
    ;; Contrast: every colour reaches the WCAG AA ratio 4.5 on every
    ;; background code is drawn on in that theme (light: the page, the
    ;; `pre > code' tint and that tint inside an `.example' box;
    ;; dark: the same three with the dark-theme values), computed here
    ;; from the WCAG formula rather than by the generator.
    (let* ((lin (lambda (c) (let ((c (/ c 255.0)))
                              (if (<= c 0.03928) (/ c 12.92)
                                (expt (/ (+ c 0.055) 1.055) 2.4)))))
           (lum (lambda (rgb)
                  (+ (* 0.2126 (funcall lin (nth 0 rgb)))
                     (* 0.7152 (funcall lin (nth 1 rgb)))
                     (* 0.0722 (funcall lin (nth 2 rgb))))))
           (ratio (lambda (a b)
                    (let ((la (funcall lum a)) (lb (funcall lum b)))
                      (/ (+ (max la lb) 0.05) (+ (min la lb) 0.05)))))
           (low nil))
      ;; Self-check of the formula: black on white is 21:1.
      ($s (< (abs (- (funcall ratio '(0 0 0) '(255 255 255)) 21)) 1e-9))
      (skip-unless (file-readable-p css))
      (with-temp-buffer
        (insert-file-contents css)
        (cl-mapc
         (lambda (theme page-colour example-colour tint)
           (let* ((page (t-test-css-background page-colour))
                  (example (t-test-css-background example-colour page))
                  (backgrounds (list (cons 'page page)
                                     (cons 'code (t-test-css-background tint page))
                                     (cons 'example-code (t-test-css-background tint example)))))
             (pcase-dolist (`(,slug . ,plist) palette)
               (let ((fg (t-test-css-background (plist-get plist theme))))
                 (pcase-dolist (`(,name . ,bg) backgrounds)
                   (let ((r (funcall ratio fg bg)))
                     (when (< r 4.5)
                       (push (format "%s %s on %s: %.2f" slug theme name r) low))))))))
         '(:light :dark)
         (t-test-css-theme-colours "--bg")
         (t-test-css-theme-colours "--example-bg")
         (t-test-css-theme-colours "--src-bg"))
        (should-not low)
        ;; The shipped token rules must also match the default palette.
        (let ((bounds (t--fontify-stylesheet-bounds)))
          ($l (buffer-substring-no-properties (car bounds) (cdr bounds))
              (t--fontify-stylesheet palette)))))))

(ert-deftest t--fontify-stylesheet-bounds ()
  "Tests for `org-w3ctr--fontify-stylesheet-bounds'."
  (with-temp-buffer
    (insert "a {}\n" t--fontify-css-begin "\nold\n"
            t--fontify-css-end "\nb {}\n")
    (goto-char 3)
    (let ((bounds (t--fontify-stylesheet-bounds)))
      ($l (buffer-substring (car bounds) (cdr bounds))
          ($c t--fontify-css-begin "\nold\n" t--fontify-css-end "\n"))
      ($l (point) 3)))
  (with-temp-buffer
    (insert "a {}\n")
    ($e!l (t--fontify-stylesheet-bounds)
          (list 'org-w3ctr-error
                (format "Expected one line %S, found 0" t--fontify-css-begin))))
  (with-temp-buffer
    (insert t--fontify-css-begin "\n" t--fontify-css-begin "\n"
            t--fontify-css-end "\n")
    ($e!l (t--fontify-stylesheet-bounds)
          (list 'org-w3ctr-error
                (format "Expected one line %S, found 2" t--fontify-css-begin))))
  ;; The closing marker is checked the same way.
  (dolist (tail (list "" ($c t--fontify-css-end "\n"
                             t--fontify-css-end "\n")))
    (with-temp-buffer
      (insert t--fontify-css-begin "\n" tail)
      ($e!l (t--fontify-stylesheet-bounds)
            (list 'org-w3ctr-error
                  (format "Expected one line %S, found %d"
                          t--fontify-css-end (if (equal tail "") 0 2))))))
  ;; A marker must fill its line, in its own case, even under
  ;; `case-fold-search'.
  (dolist (begin (list (downcase t--fontify-css-begin)
                       ($c " " t--fontify-css-begin)
                       ($c t--fontify-css-begin " x")))
    (with-temp-buffer
      (setq-local case-fold-search t)
      (insert begin "\n" t--fontify-css-end "\n")
      ($e!l (t--fontify-stylesheet-bounds)
            (list 'org-w3ctr-error
                  (format "Expected one line %S, found 0"
                          t--fontify-css-begin)))))
  (with-temp-buffer
    (insert t--fontify-css-end "\n" t--fontify-css-begin "\n")
    ($e!l (t--fontify-stylesheet-bounds)
          '(org-w3ctr-error "The fontify palette markers are out of order"))))

(ert-deftest t-fontify-update-stylesheet ()
  "Tests for `org-w3ctr-fontify-update-stylesheet'."
  (let* ((dir (make-temp-file "ox-w3ctr-css" t))
         (file (file-name-concat dir "a.css"))
         (t-fontify-palette '(("k" :light "#111111" :dark "#eeeeee")))
         ;; The input has CRLF line ends and a non-ASCII character; the
         ;; output must be UTF-8 with LF line ends.
         (write (lambda (f)
                  (let ((coding-system-for-write 'utf-8-dos))
                    (with-temp-file f
                      (insert "a {} /* \u00a7 */\n" t--fontify-css-begin
                              "\nstale\n" t--fontify-css-end "\nb {}\n")))))
         (bytes (lambda (f)
                  (with-temp-buffer
                    (set-buffer-multibyte nil)
                    (insert-file-contents-literally f)
                    (buffer-string))))
         (expected (encode-coding-string
                    ($c "a {} /* \u00a7 */\n"
                        (t--fontify-stylesheet t-fontify-palette)
                        "b {}\n")
                    'utf-8-unix)))
    (unwind-protect
        (progn
          (funcall write file)
          ;; The CSS cache is cleared.
          (let ((t--style-cache "cached"))
            ($l (t-fontify-update-stylesheet file) file)
            ($n t--style-cache))
          ($l (funcall bytes file) expected)
          ;; Without FILE, assets/style.css under `org-w3ctr--dir' is
          ;; written; the guard keeps the real stylesheet out of reach.
          (let ((t--dir dir)
                (default (file-name-concat dir "assets" "style.css")))
            (make-directory (file-name-directory default))
            (funcall write default)
            ($l (file-name-concat t--dir "assets" "style.css") default)
            (let ((t--style-cache nil))
              ($l (t-fontify-update-stylesheet) default))
            ($l (funcall bytes default) expected))
          ;; On error (bad palette or missing markers), keep file and cache.
          (let ((t--style-cache "keep")
                (t-fontify-palette nil))
            ($e! (t-fontify-update-stylesheet file) 'org-w3ctr-error)
            ($l t--style-cache "keep")
            ($l (funcall bytes file) expected))
          (let ((nomark (file-name-concat dir "nomark.css"))
                (t--style-cache "keep"))
            (with-temp-file nomark (insert "a {}\n"))
            (let ((before (funcall bytes nomark)))
              ($e! (t-fontify-update-stylesheet nomark) 'org-w3ctr-error)
              ($l t--style-cache "keep")
              ($l (funcall bytes nomark) before))))
      (delete-directory dir t))))

;;;; Fontify font-lock engine

(ert-deftest t--font-lock-normalize-face ()
  "Tests for `org-w3ctr--font-lock-normalize-face'."
  ($n (t--font-lock-normalize-face nil))
  ($l (t--font-lock-normalize-face 'bold) '(bold))
  ($l (t--font-lock-normalize-face '(quote bold)) '(bold))
  ($l (t--font-lock-normalize-face '(quote (:foreground "red")))
      '((:foreground "red")))
  ($l (t--font-lock-normalize-face '(:foreground "red")) '((:foreground "red")))
  ($l (t--font-lock-normalize-face '(a (:weight bold) b))
      '(a (:weight bold) b))
  ;; Nested lists are flattened, first face first, without mutating input.
  (let* ((nested (copy-tree '((a b) c)))
         (snap (copy-tree nested)))
    ($l (t--font-lock-normalize-face nested) '(a b c))
    ($l nested snap))
  ;; The legacy color pairs become anonymous faces.
  ($l (t--font-lock-normalize-face '(foreground-color . "red"))
      '((:foreground "red")))
  ($l (t--font-lock-normalize-face '(background-color . "red"))
      '((:background "red")))
  ;; Anything else is not a face.
  ($n (t--font-lock-normalize-face '(a . b)))
  ($n (t--font-lock-normalize-face '(:foreground . "red")))
  ($n (t--font-lock-normalize-face 3))
  ($n (t--font-lock-normalize-face "face"))
  ($n (t--font-lock-normalize-face t))
  ($n (t--font-lock-normalize-face :foreground))
  ($n (t--font-lock-normalize-face '(quote bold extra)))
  ($n (t--font-lock-normalize-face '(quote . bold)))
  ($n (t--font-lock-normalize-face '(quote)))
  ($n (t--font-lock-normalize-face '(foreground-color . 1)))
  ($n (t--font-lock-normalize-face '(background-color)))
  ($l (t--font-lock-normalize-face '(t bold :weight)) '(bold))
  ;; An odd-length plist is dropped whole, not mined for face names.
  ($n (t--font-lock-normalize-face '(:foreground)))
  ($n (t--font-lock-normalize-face '(:foreground "red" :weight)))
  ($n (t--font-lock-normalize-face '(:inherit bold :weight))))

(ert-deftest t--font-lock-face-slug ()
  "Tests for `org-w3ctr--font-lock-face-slug'."
  (let ((table '((font-lock-keyword-face . "k")
                 (font-lock-variable-name-face . "v"))))
    ($l (t--font-lock-face-slug 'font-lock-keyword-face table nil) "k")
    ;; An anonymous face follows its own `:inherit' only when INHERIT is t.
    ($l (t--font-lock-face-slug '(:inherit font-lock-keyword-face) table t) "k")
    ($n (t--font-lock-face-slug '(:inherit font-lock-keyword-face) table nil))
    ($l (t--font-lock-face-slug
         '(:inherit (no-such-face font-lock-keyword-face)) table t)
        "k")
    ($n (t--font-lock-face-slug 'no-such-face table t))
    ($n (t--font-lock-face-slug 'default table t))
    ;; An inheritance cycle ends instead of looping.
    (cl-letf (((symbol-function 'facep) (lambda (f) (memq f '(ta tb))))
              ((symbol-function 'face-attribute)
               (lambda (f _a &rest _) (if (eq f 'ta) 'tb 'ta))))
      ($n (t--font-lock-face-slug 'ta table t))))
  ;; Depth first: a's ancestor c is tried before a's sibling b.
  (cl-letf (((symbol-function 'facep) (lambda (f) (memq f '(a b c))))
            ((symbol-function 'face-attribute)
             (lambda (f _a &rest _) (if (eq f 'a) 'c 'unspecified))))
    ($l (t--font-lock-face-slug '(:inherit (a b)) '((b . "B") (c . "C")) t)
        "C"))
  ;; Face aliases are followed even when INHERIT is nil, and cycles end.
  (let ((table '((font-lock-keyword-face . "k")
                 (font-lock-variable-name-face . "v")
                 (t-test-direct-alias . "d"))))
    (unwind-protect
        (cl-letf (((symbol-function 'facep)
                   (lambda (face) (memq face '(t-test-use t-test-name))))
                  ((symbol-function 'face-attribute)
                   (lambda (face attr &rest _)
                     (if (eq attr :inherit)
                         (pcase face
                           ('t-test-use 't-test-name)
                           ('t-test-name 'font-lock-variable-name-face))
                       'unspecified))))
          ($l (t--font-lock-face-slug 't-test-use table t) "v")
          ($n (t--font-lock-face-slug 't-test-use table nil))
          (put 't-test-kw-alias 'face-alias 'font-lock-keyword-face)
          (put 't-test-direct-alias 'face-alias 'font-lock-keyword-face)
          (put 't-test-prop-alias 'face-alias 't-test-use)
          (put 't-test-cyc-a 'face-alias 't-test-cyc-b)
          (put 't-test-cyc-b 'face-alias 't-test-cyc-a)
          ($l (t--font-lock-face-slug 't-test-kw-alias table nil) "k")
          ($l (t--font-lock-face-slug 't-test-kw-alias table t) "k")
          ($l (t--font-lock-face-slug 't-test-direct-alias table t) "d")
          ($l (t--font-lock-face-slug 't-test-prop-alias table t) "v")
          ($n (t--font-lock-face-slug 't-test-prop-alias table nil))
          ($n (t--font-lock-face-slug 't-test-cyc-a table t)))
      (dolist (s '(t-test-kw-alias t-test-direct-alias t-test-prop-alias
                                   t-test-cyc-a t-test-cyc-b))
        (put s 'face-alias nil)))))

(ert-deftest t--font-lock-color ()
  "Tests for `org-w3ctr--font-lock-color'."
  ($l (t--font-lock-color "#1f5bff") "#1f5bff")
  ($l (t--font-lock-color "#1F5BFF") "#1f5bff")
  ($l (t--font-lock-color "#f0a") "#ff00aa")
  ;; Named colors keep their standard value even in batch.
  ($l (t--font-lock-color "Purple") "#a020f0")
  ($l (t--font-lock-color "Dark Blue") "#00008b")
  ($l (t--font-lock-color "black") "#000000")
  ($l (t--font-lock-color "white") "#ffffff")
  ($n (t--font-lock-color "unspecified-fg"))
  ($n (t--font-lock-color "unspecified-bg"))
  ($n (t--font-lock-color 'unspecified))
  ($n (t--font-lock-color "nosuchcolor"))
  ($n (t--font-lock-color nil)))

(ert-deftest t--font-lock-face-attribute ()
  "Tests for `org-w3ctr--font-lock-face-attribute'."
  ($l (t--font-lock-face-attribute '((:foreground "red") (:foreground "blue"))
                                   :foreground)
      "red")
  ($l (t--font-lock-face-attribute '((:weight bold) (:foreground "blue"))
                                   :foreground)
      "blue")
  ($l (t--font-lock-face-attribute
       '((:foreground unspecified) (:foreground "blue")) :foreground)
      "blue")
  ($l (t--font-lock-face-attribute '(no-such-face (:foreground "blue"))
                                   :foreground)
      "blue")
  (let ((faces '((t-test-heavy :weight bold)
                 (t-test-warning :inherit t-test-heavy)
                 (t-test-plain))))
    (cl-letf (((symbol-function 'facep) (lambda (face) (assq face faces)))
              ((symbol-function 'face-attribute)
               (lambda (face attr &rest _)
                 (or (plist-get (cdr (assq face faces)) attr) 'unspecified))))
      ($l (t--font-lock-face-attribute '(t-test-heavy) :weight) 'bold)
      ;; A symbol's value includes what it inherits (here from its parent).
      ($l (t--font-lock-face-attribute '(t-test-warning) :weight) 'bold)
      ($n (t--font-lock-face-attribute '(t-test-heavy) :foreground))
      ($n (t--font-lock-face-attribute nil :foreground))
      ;; An explicit nil suppresses decorations supplied by later faces.
      (dolist (attribute '(:underline :strike-through))
        (let ((lower (list attribute t)))
          ($q (t--font-lock-face-attribute (list '(:weight bold) lower) attribute) t)
          ($n (t--font-lock-face-attribute
               (list (list attribute nil) lower) attribute))))
      ;; Resolve anonymous face parents before later faces, guarding cycles.
      ($l (t--font-lock-face-attribute
           '((:weight unspecified :inherit (t-test-plain t-test-heavy)) (:weight light)) :weight)
          'bold)
      ($l (t--font-lock-face-attribute '((:weight light :inherit t-test-heavy)) :weight)
          'light)
      ($n (t--font-lock-face-attribute
           '((:underline nil :inherit (:underline t))) :underline))
      (let ((face (list :inherit nil)))
        (setf (cadr face) face)
        ($l (t--font-lock-face-attribute (list face 't-test-heavy) :weight) 'bold)))))

(ert-deftest t--font-lock-face-attribute-internal ()
  "Explicit `:inherit default' never leaks `default' or masks lower faces."
  (let ((orig-attr (symbol-function 'face-attribute))
        (orig-facep (symbol-function 'facep))
        seen-inherits)
    (cl-letf (((symbol-function 'facep)
               (lambda (f) (or (eq f 't-test-inherit-default)
                               (funcall orig-facep f))))
              ((symbol-function 'face-attribute)
               (lambda (face attribute &optional frame inherit)
                 (push inherit seen-inherits)
                 (cond
                  ((eq face 'default) "red")
                  ((eq face 't-test-inherit-default)
                   (if (eq attribute :inherit) 'default 'unspecified))
                  (t (funcall orig-attr face attribute frame inherit))))))
      ($n (t--font-lock-face-attribute '(t-test-inherit-default) :foreground))
      ($l (t--font-lock-face-attribute
           '(t-test-inherit-default (:foreground "blue")) :foreground)
          "blue")
      ($s (seq-every-p #'null seen-inherits)))))

(ert-deftest t--font-lock-inline-style ()
  "Tests for `org-w3ctr--font-lock-inline-style'."
  ($l (t--font-lock-inline-style
       '((:foreground "#ff0000" :background "white" :weight bold
                      :slant italic :underline t :strike-through t)))
      ($c "color: #ff0000; background-color: #ffffff; font-weight: 700;"
          " font-style: italic; text-decoration: underline line-through;"))
  ($l (t--font-lock-inline-style '((:weight semi-bold) (:slant oblique)))
      "font-weight: 600; font-style: italic;")
  (dolist (pair '((extralight . 200) (semilight . 350) (semibold . 600)
                  (demi . 600) (ultraheavy . 1000)))
    ($l (t--font-lock-inline-style (list (list :weight (car pair))))
        (format "font-weight: %d;" (cdr pair))))
  ($l (t--font-lock-inline-style '((:underline t)))
      "text-decoration: underline;")
  ($l (t--font-lock-inline-style '((:strike-through t)))
      "text-decoration: line-through;")
  ($l (t--font-lock-inline-style '((:underline (:style wave))))
      "text-decoration: underline;")
  ;; Nothing worth a declaration.
  ($n (t--font-lock-inline-style '((:weight normal :slant normal))))
  ($n (t--font-lock-inline-style '((:foreground "nosuchcolor"))))
  ($n (t--font-lock-inline-style '(default)))
  ($n (t--font-lock-inline-style nil))
  ;; The `default' face is ignored even when it has a colour.
  (let ((orig (symbol-function 'face-attribute)))
    (cl-letf (((symbol-function 'face-attribute)
               (lambda (face attribute &rest rest)
                 (if (and (eq face 'default) (eq attribute :foreground))
                     "red"
                   (apply orig face attribute rest)))))
      ($l (face-attribute 'default :foreground) "red")
      ($n (t--font-lock-inline-style '(default)))
      ($l (t--font-lock-inline-style '(default bold)) "font-weight: 700;"))))

(ert-deftest t--font-lock-face-class ()
  "Tests for `org-w3ctr--font-lock-face-class'."
  (let ((table (t-test-default-fontify-faces)))
    ($n (t--font-lock-face-class nil table 'inherit))
    ($n (t--font-lock-face-class 'default table 'inherit))
    ($l (t--font-lock-face-class 'font-lock-keyword-face table 'inherit) "k")
    ($l (t--font-lock-face-class '(font-lock-comment-face) table 'inherit) "c")
    ($l (t--font-lock-face-class 'css-property table 'inherit) "f")
    ;; A derived face takes its ancestor's slug, unless FALLBACK is none.
    ($l (t--font-lock-face-class 'font-lock-function-call-face table 'inherit)
        "f")
    ($n (t--font-lock-face-class 'font-lock-function-call-face table 'none))
    ;; Every face of a list is tried, the first one first.
    ($l (t--font-lock-face-class '(no-such-face font-lock-keyword-face)
                                 table 'inherit)
        "k")
    ($l (t--font-lock-face-class '(font-lock-string-face font-lock-keyword-face)
                                 table 'inherit)
        "s")
    ;; A face with no slug gets an inline style only under `inline',
    ;; while direct slugs and `:inherit' still win over inline styles.
    ($l (t--font-lock-face-class 'font-lock-keyword-face table 'inline) "k")
    ($l (t--font-lock-face-class 'font-lock-function-call-face table 'inline)
        "f")
    ($n (t--font-lock-face-class '(:foreground "red") table 'inherit))
    ($l (t--font-lock-face-class '(:foreground "red") table 'inline)
        '(style . "color: #ff0000;"))
    (dolist (face '(bold (:inherit bold)))
      ($l (t--font-lock-face-class face table 'inline)
          '(style . "font-weight: 700;")))
    ($n (t--font-lock-face-class '(:height 2.0) table 'inline))))

(ert-deftest t--font-lock-collect ()
  "Tests for `org-w3ctr--font-lock-collect'."
  (let ((table (t-test-default-fontify-faces)))
    (with-temp-buffer
      ($n (t--font-lock-collect table 'inherit))
      (insert "abc def;x")
      (put-text-property 1 4 'face 'font-lock-keyword-face)
      (put-text-property 8 10 'face 'font-lock-comment-face)
      (goto-char 3)
      ($l (t--font-lock-collect table 'inherit)
          '(("k" . "abc") (nil . " def") ("c" . ";x")))
      ($l (point) 3)
      ;; A face change cuts a token even when both sides share a class.
      (put-text-property 2 4 'face 'css-selector)
      ($l (t--font-lock-collect table 'inherit)
          '(("k" . "a") ("k" . "bc") (nil . " def") ("c" . ";x")))
      ;; Faces without a slug are counted in STATE; hits and `default' are not.
      (put-text-property 4 5 'face '(bold default))
      (put-text-property 5 6 'face '(:foreground "red"))
      (let ((state (make-hash-table :test #'equal)))
        ($l (t--font-lock-collect table 'inherit state)
            '(("k" . "a") ("k" . "bc") (nil . " ") (nil . "d") (nil . "ef")
              ("c" . ";x")))
        ($l (gethash '(missed-face . bold) state) 1)
        ($l (gethash '(missed-face . "(anonymous face)") state) 1)
        ($n (gethash '(missed-face . default) state))
        ($l (hash-table-count state) 2))
      ;; Under `inline' such a face gets a style, and is still counted.
      (let ((state (make-hash-table :test #'equal)))
        ($s (member '((style . "color: #ff0000;") . "d")
                    (t--font-lock-collect table 'inline state)))
        ($l (gethash '(missed-face . bold) state) 1)
        ($l (gethash '(missed-face . "(anonymous face)") state) 1)
        ($l (hash-table-count state) 2))
      ;; A face list that resolves to a slug does not record a missed face.
      (erase-buffer)
      (insert "x")
      (put-text-property 1 2 'face '(bold font-lock-keyword-face))
      (let ((state (make-hash-table :test #'equal)))
        ($l (t--font-lock-collect table 'inherit state) '(("k" . "x")))
        ($l (hash-table-count state) 0)))))

(ert-deftest t--font-lock-lang-mode ()
  "Tests for `org-w3ctr--font-lock-lang-mode'."
  (let ((info (t-test-fontify-info)))
    ($q (t--font-lock-lang-mode "emacs-lisp" info) 'emacs-lisp-mode)
    ;; The default `org-w3ctr-fontify-lang-alist' maps json.
    ($q (t--font-lock-lang-mode "json" info) 'js-json-mode)
    ($n (t--font-lock-lang-mode "no-such-lang" info)))
  (cl-flet ((with-alist (alist lang)
              (t--font-lock-lang-mode
               lang (t-test-fontify-info :html-fontify-lang-alist alist))))
    ;; An explicit nil turns the engine off for that language.
    ($n (with-alist '(("emacs-lisp" :font-lock nil)) "emacs-lisp"))
    ($q (with-alist '(("c" :font-lock fundamental-mode)) "c") 'fundamental-mode)
    ($n (with-alist '(("c" :font-lock no-such-mode)) "c"))
    ;; Macros, special forms, minor modes, and arg-taking helpers fail.
    ($n (with-alist '(("c" :font-lock when)) "c"))
    ($n (with-alist '(("c" :font-lock if)) "c"))
    ($n (with-alist '(("c" :font-lock electric-pair-mode)) "c"))
    ($n (with-alist '(("c" :font-lock font-lock-mode)) "c"))
    ($n (with-alist '(("c" :font-lock car)) "c"))
    ;; A malformed alist fails loudly.
    ($e!l (with-alist '(("c" . c-mode)) "c")
          (list 'org-w3ctr-error
                "Malformed fontify language entry: (\"c\" . c-mode)"))
    ;; An entry without :font-lock leaves the choice to Org.
    ($q (with-alist '(("c" :other x)) "c") 'c-mode)))

(ert-deftest t--font-lock-mode-init ()
  "Tests for `org-w3ctr--font-lock-mode-init'."
  (let* ((runs 0)
         (prog-mode-hook nil)
         (emacs-lisp-mode-hook (list (lambda () (setq runs (1+ runs))))))
    (with-temp-buffer
      ($s (t--font-lock-mode-init 'emacs-lisp-mode nil))
      ($l runs 0)
      ($q buffer-undo-list t))
    (with-temp-buffer
      ($s (t--font-lock-mode-init 'emacs-lisp-mode t))
      ($l runs 1)))
  (let ((parsers nil))
    (cl-letf (((symbol-function 't-test-fake-ts-mode) #'ignore)
              ((symbol-function 't-test-err-ts-mode)
               (lambda () (error "Tree-sitter for Fake isn't available")))
              ((symbol-function 't-test-boom-ts-mode)
               (lambda () (error "unrelated failure")))
              ((symbol-function 'treesit-parser-list)
               (lambda (&rest _) parsers)))
      (with-temp-buffer
        ($n (t--font-lock-mode-init 't-test-fake-ts-mode nil)))
      (with-temp-buffer
        ($n (t--font-lock-mode-init 't-test-err-ts-mode nil)))
      (with-temp-buffer
        ($e! (t--font-lock-mode-init 't-test-boom-ts-mode nil) 'error))
      (setq parsers '(parser))
      (with-temp-buffer
        ($s (t--font-lock-mode-init 't-test-fake-ts-mode nil))))))

(ert-deftest t--font-lock-buffer ()
  "Tests for `org-w3ctr--font-lock-buffer'."
  (let ((t--font-lock-buffers nil))
    (unwind-protect
        (let ((inits 0)
              (parsers nil))
          (cl-letf (((symbol-function 't-test-fake-mode)
                     (lambda () (setq inits (1+ inits))))
                    ((symbol-function 't-test-fake-ts-mode) #'ignore)
                    ((symbol-function 'treesit-parser-list)
                     (lambda (&rest _) parsers)))
            (let ((b1 (t--font-lock-buffer 't-test-fake-mode nil))
                  (b2 (t--font-lock-buffer 't-test-fake-mode nil))
                  ;; Distinct run-hooks settings keep separate buffers; any
                  ;; non-nil run-hooks normalizes to t.
                  (b3 (t--font-lock-buffer 't-test-fake-mode t))
                  (b3b (t--font-lock-buffer 't-test-fake-mode 'yes)))
              ($s (buffer-live-p b1))
              ($q b1 b2)
              ($nq b1 b3)
              ($q b3 b3b)
              ($l inits 2)
              ;; A killed buffer is recreated on the next request.
              (kill-buffer b1)
              (let ((b4 (t--font-lock-buffer 't-test-fake-mode nil)))
                ($s (buffer-live-p b4))
                ($nq b4 b1)
                ($l inits 3)
                ($l (length t--font-lock-buffers) 2)))
            ;; A declined tree-sitter mode kills its buffer and is not cached.
            (let ((before (length (buffer-list))))
              ($n (t--font-lock-buffer 't-test-fake-ts-mode nil))
              ($l (length (buffer-list)) before)
              ($n (assoc '(t-test-fake-ts-mode . nil) t--font-lock-buffers)))
            ;; A failing mode kills its temp buffer and leaves cache intact.
            (cl-letf (((symbol-function 't-test-bad-mode)
                       (lambda () (error "Boom"))))
              (let ((before (length (buffer-list))))
                ($e! (t--font-lock-buffer 't-test-bad-mode nil) 'error)
                ($l (length (buffer-list)) before)
                ($n (assoc '(t-test-bad-mode . nil) t--font-lock-buffers))))))
      (t-clear-fontify-buffers))))

(ert-deftest t--font-lock-in-buffer ()
  "Tests for `org-w3ctr--font-lock-in-buffer'."
  (let ((t--font-lock-buffers nil))
    (unwind-protect
        (let ((parsers nil))
          (cl-letf (((symbol-function 't-test-fake-ts-mode) #'ignore)
                    ((symbol-function 'treesit-parser-list)
                     (lambda (&rest _) parsers)))
            ;; Fresh buffer path creates nothing in the cache and declines
            ;; a parser-less tree-sitter mode.
            ($l (t--font-lock-in-buffer
                 'emacs-lisp-mode nil nil
                 (lambda () (insert "hi") (buffer-string)))
                "hi")
            ($n t--font-lock-buffers)
            ($q (t--font-lock-in-buffer 't-test-fake-ts-mode nil nil #'ignore)
                :decline)
            ($q (t--font-lock-in-buffer 't-test-fake-ts-mode nil t #'ignore)
                :decline)
            ;; Reuse path returns FN's value, resets dirty cached buffers
            ;; before calling FN, and wipes text, overlays and narrowing
            ;; even on error.
            ($l (t--font-lock-in-buffer
                 'emacs-lisp-mode nil t
                 (lambda () (insert "ok") (buffer-string)))
                "ok")
            (let ((buf (cdr (assoc '(emacs-lisp-mode . nil)
                                   t--font-lock-buffers))))
              (with-current-buffer buf
                (insert "dirty")
                (narrow-to-region 2 4))
              ($l (t--font-lock-in-buffer
                   'emacs-lisp-mode nil t
                   (lambda ()
                     ($l (buffer-size) 0)
                     ($n (buffer-narrowed-p))
                     "clean"))
                  "clean"))
            ($e! (t--font-lock-in-buffer
                  'emacs-lisp-mode nil t
                  (lambda ()
                    (insert "leftover")
                    (make-overlay 1 4)
                    (narrow-to-region 2 5)
                    (error "Boom")))
                 'error)
            (let ((buf (cdr (assoc '(emacs-lisp-mode . nil)
                                   t--font-lock-buffers))))
              ($s (buffer-live-p buf))
              (with-current-buffer buf
                ($l (buffer-size) 0)
                ($n (buffer-narrowed-p))
                ($n (overlays-in (point-min) (point-max)))
                ($n (buffer-modified-p))))
            ;; Switching buffers, read-only mode, or killing BUF in FN
            ;; never wipes another buffer or fails cleanup.
            (with-temp-buffer
              (let ((other (current-buffer)))
                (insert "keep")
                ($e! (t--font-lock-in-buffer
                      'emacs-lisp-mode nil t
                      (lambda ()
                        (insert "ro")
                        (setq buffer-read-only t)
                        (set-buffer other)
                        (error "Switched")))
                     'error)
                ($l (with-current-buffer other (buffer-string)) "keep")
                (let ((buf (cdr (assoc '(emacs-lisp-mode . nil)
                                       t--font-lock-buffers))))
                  (with-current-buffer buf
                    ($l (buffer-size) 0)))))
            ($e! (t--font-lock-in-buffer
                  'emacs-lisp-mode nil t
                  (lambda ()
                    (kill-buffer (current-buffer))
                    (error "Killed")))
                 'error)))
      (t-clear-fontify-buffers))))

(ert-deftest t--font-lock-in-buffer-reentrant ()
  "A nested call in the same mode leaves the outer buffer intact."
  (let ((t--font-lock-buffers nil) outer inner)
    (unwind-protect
        (progn
          (t--font-lock-in-buffer
           'emacs-lisp-mode nil t
           (lambda ()
             (setq outer (current-buffer))
             (insert "outer")
             (with-temp-buffer
               ($e! (t--font-lock-in-buffer
                     'emacs-lisp-mode nil t
                     (lambda ()
                       (setq inner (current-buffer))
                       (insert "inner")
                       (error "Nested failure")))
                    'error))
             ($l (buffer-string) "outer")))
          ($nq outer inner)
          ($n (buffer-live-p inner))
          ($q (t--font-lock-in-buffer 'emacs-lisp-mode nil t #'current-buffer)
              outer))
      (t-clear-fontify-buffers))))

(ert-deftest t-clear-fontify-buffers ()
  "Tests for `org-w3ctr-clear-fontify-buffers'."
  (let ((t--font-lock-buffers nil))
    (unwind-protect
        (let ((buf (t--font-lock-buffer 'emacs-lisp-mode nil)))
          ($s (buffer-live-p buf))
          ($s t--font-lock-buffers)
          (t-clear-fontify-buffers)
          ($n t--font-lock-buffers)
          ($n (buffer-live-p buf)))
      (t-clear-fontify-buffers))))

(ert-deftest t--font-lock-tokens ()
  "Tests for `org-w3ctr--font-lock-tokens'."
  (let ((t--fontify-last-state nil)
        (t-fontify-faces (t-test-default-fontify-faces))
        (t-fontify-extra-faces nil))
    (let* ((code "(defun foo () (message \"<s>\"))")
           (info (t-test-fontify-info))
           (tokens (t--font-lock-tokens code "emacs-lisp" info)))
      ($s (member '("k" . "defun") tokens))
      ($s (member '("s" . "\"<s>\"") tokens))
      ;; Raw text, not HTML: the tokens give the code back.
      ($l (mapconcat #'cdr tokens) code)
      ($q (t--fontify-check-tokens tokens code 'font-lock info) tokens)
      ($q (t--font-lock-tokens "x" "no-such-lang" info) :decline)
      ($n (t--font-lock-tokens "" "emacs-lisp" info)))
    ;; Caller text properties on CODE are stripped before fontification.
    ($l (t--font-lock-tokens
         (propertize "x" 'face 'font-lock-keyword-face) "plain-fund"
         (t-test-fontify-info
          :html-fontify-lang-alist '(("plain-fund"
                                      :font-lock fundamental-mode))))
        '((nil . "x")))
    ;; Mode hooks run only when asked to.
    (let* ((runs 0)
           (prog-mode-hook nil)
           (emacs-lisp-mode-hook
            (list (lambda () (setq runs (1+ runs))))))
      (ignore (t--font-lock-tokens "(a)" "emacs-lisp" (t-test-fontify-info)))
      ($l runs 0)
      (ignore (t--font-lock-tokens "(a)" "emacs-lisp"
                                   (t-test-fontify-info
                                    :html-fontify-run-mode-hooks t)))
      ($l runs 1))
    ;; Face fallback is validated even when the language would decline.
    (dolist (lang '("emacs-lisp" "no-such-lang"))
      ($e!l (t--font-lock-tokens "x" lang
                                 (t-test-fontify-info
                                  :html-fontify-face-fallback 'bogus))
            '(org-w3ctr-error "Unknown fontify face fallback: bogus")))))

(ert-deftest t--font-lock-tokens-reuse-and-treesit ()
  "Buffer reuse skips re-init and tree-sitter modes decline without a parser."
  (let ((t--fontify-last-state nil)
        (t--font-lock-buffers nil))
    (unwind-protect
        (progn
          ;; Reusing a mode buffer skips re-init and gives identical tokens.
          (let* ((code "(defun foo () (message \"<s>\"))")
                 (other "(let ((x 1)) \"hi\")")
                 (info (t-test-fontify-info))
                 (tokens (t--font-lock-tokens code "emacs-lisp" info))
                 (expected-other
                  (t--font-lock-tokens other "emacs-lisp" info))
                 (reinfo (t-test-fontify-info :html-fontify-reuse-buffer t))
                 (inits 0)
                 (orig (symbol-function 'emacs-lisp-mode)))
            (cl-letf (((symbol-function 'emacs-lisp-mode)
                       (lambda () (setq inits (1+ inits)) (funcall orig))))
              ($l (t--font-lock-tokens code "emacs-lisp" reinfo) tokens)
              ($l (t--font-lock-tokens other "emacs-lisp" reinfo)
                  expected-other)
              ($l inits 1))
            (let ((buf (cdr (assoc '(emacs-lisp-mode . nil)
                                   t--font-lock-buffers))))
              ($s (buffer-live-p buf))
              (with-current-buffer buf
                ($l (buffer-size) 0)
                ($n (buffer-narrowed-p))
                ($n (overlays-in (point-min) (point-max))))))
          ;; A tree-sitter mode declines without a parser and never offers
          ;; to install its grammar; with a parser, it fontifies.
          (let ((info (t-test-fontify-info
                       :html-fontify-lang-alist
                       '(("fake" :font-lock t-test-fake-ts-mode))))
                (install 'unset)
                (parsers nil))
            (cl-letf (((symbol-function 't-test-fake-ts-mode)
                       (lambda () (setq install treesit-auto-install-grammar)))
                      ((symbol-function 'treesit-parser-list)
                       (lambda (&rest _) parsers)))
              ($q (t--font-lock-tokens "x = 1" "fake" info) :decline)
              ($q install 'never)
              (setq parsers '(parser))
              ($l (t--font-lock-tokens "x = 1" "fake" info)
                  '((nil . "x = 1"))))))
      (t-clear-fontify-buffers))))

;;;; Fontify Shiki engine

(ert-deftest t--shiki-unknown-language ()
  "The unknown-language error code matches the helper's constant."
  (let ((file (file-name-concat t--dir "jstools" "lib" "highlight.js")))
    (skip-unless (file-readable-p file))
    (with-temp-buffer
      (insert-file-contents file)
      ($s (re-search-forward
           "export const UNKNOWN_LANGUAGE = \\(-[0-9]+\\)$" nil t))
      ($l (string-to-number (match-string 1)) t--shiki-unknown-language))))

(ert-deftest t--shiki-slugs-drift ()
  "Every slug of jstools/lib/slugs.json is a slug of the default faces."
  (let ((file (file-name-concat t--dir "jstools" "lib" "slugs.json"))
        (faces (eval (car (get 't-fontify-faces 'standard-value)) t)))
    (skip-unless (file-readable-p file))
    (let* ((json (with-temp-buffer
                   (insert-file-contents file)
                   (json-parse-buffer :object-type 'alist)))
           (rules (append (alist-get 'rules json) nil)))
      ($s rules)
      (dolist (rule rules)
        ($s (member (aref rule 1) (mapcar #'cdr faces)))))))

(ert-deftest t--shiki-available-p ()
  "Tests for `org-w3ctr--shiki-available-p'."
  ;; Without node on `exec-path' (and no live helper) it is unavailable.
  (cl-letf (((symbol-function 't--jrpc--conn) (lambda (_) nil)))
    (let ((exec-path nil))
      ($n (t--shiki-available-p nil)))
    ;; With node and entry script, it still needs `shiki' under node_modules.
    (let* ((tmp (make-temp-file "ox-w3ctr-shiki" t))
           (script (file-name-concat tmp "index.js")))
      (unwind-protect
          (cl-letf (((symbol-function 't--jrpc--command)
                     (lambda (_) (list "node" script)))
                    ((symbol-function 'executable-find)
                     (lambda (name &rest _) (and (equal name "node") "node"))))
            (write-region "" nil script nil 'silent)
            ($n (t--shiki-available-p nil))
            (make-directory
             (file-name-concat tmp "node_modules" "shiki") t)
            ($q (t--shiki-available-p nil) t))
        (delete-directory tmp t)))))

(ert-deftest t--shiki-lang ()
  "Tests for `org-w3ctr--shiki-lang'."
  ($l (t--shiki-lang "python" (t-test-fontify-info)) "python")
  (let ((info (t-test-fontify-info
               :html-fontify-lang-alist '(("el" :shiki "emacs-lisp")
                                          ("c" :shiki nil)
                                          ("sh" :font-lock sh-mode)))))
    ($l (t--shiki-lang "el" info) "emacs-lisp")
    ($n (t--shiki-lang "c" info))
    ($l (t--shiki-lang "sh" info) "sh"))
  ;; The alist is checked by `org-w3ctr--fontify-lang-entry'.
  ($e!l (t--shiki-lang "el" (t-test-fontify-info
                             :html-fontify-lang-alist
                             '(("el" :shiki emacs-lisp))))
        '(org-w3ctr-error
          "Malformed fontify language entry: (\"el\" :shiki emacs-lisp)")))

(ert-deftest t--shiki-languages ()
  "Tests for `org-w3ctr--shiki-languages'."
  (let ((t--fontify-last-state nil)
        (t--jstools (t--jrpc-make "test-shiki" nil))
        (calls 0))
    (cl-letf (((symbol-function 'jsonrpc-running-p) (lambda (c) (eq c 'live)))
              ((symbol-function 't--jcall)
               (lambda (client method params &optional timeout)
                 (setq calls (1+ calls))
                 ;; The client, the method and INFO's timeout go through.
                 ($q client t--jstools)
                 ($q method 'highlightLanguages)
                 ($n params)
                 ($l timeout 7)
                 (setf (t--jrpc--conn client) 'live)
                 '(:engine "shiki" :languages ["c" "python"]))))
      (let ((info (t-test-fontify-info :html-fontify-shiki-timeout 7)))
        ($l (t--shiki-languages info) '("c" "python"))
        ;; A fresh INFO reuses the same successful query.
        ($l (t--shiki-languages (t-test-fontify-info)) '("c" "python"))
        ($l calls 1)
        ($n (plist-member info :html-fontify-state))))
    (t--jrpc-shutdown t--jstools)
    ;; The whole reply is reported when `:languages' is not a non-empty
    ;; vector of strings, and neither a malformed reply nor an RPC error
    ;; populates the cache.
    (dolist (reply '((:languages [1 2]) (:languages ["c" 1]) (:languages 42)
                     (:languages t) (:languages []) (:languages ("c"))
                     (:other 1) 42))
      (let ((info (t-test-fontify-info))
            (n 0))
        (cl-letf (((symbol-function 't--jcall)
                   (lambda (&rest _) (setq n (1+ n)) reply)))
          ($e!l (t--shiki-languages info)
                (list 'org-w3ctr-error
                      (format "Malformed highlightLanguages reply: %S"
                              reply)))
          ($e!l (t--shiki-languages info)
                (list 'org-w3ctr-error
                      (format "Malformed highlightLanguages reply: %S"
                              reply)))
          ($l n 2))))
    (let ((info (t-test-fontify-info))
          (err '((jsonrpc-error-message . "Timed out")))
          (n 0))
      (cl-letf (((symbol-function 't--jcall)
                 (lambda (&rest _)
                   (setq n (1+ n))
                   (signal 'jsonrpc-error err))))
        ($e!l (t--shiki-languages info) (cons 'jsonrpc-error err))
        ($e!l (t--shiki-languages info) (cons 'jsonrpc-error err))
        ($l n 2)
        ($n (t--jrpc--cache t--jstools))))))

(ert-deftest t--shiki-languages-connection ()
  "Reuse engine information across documents only on the same live helper."
  (let* ((t--jstools (t--jrpc-make "test-shiki" '("node" "/test/index.js")))
         (entries [(:tex "x" :display :json-false)])
         (live 'first)
         (queries 0) (renders 0))
    (cl-letf (((symbol-function 'jsonrpc-running-p) (lambda (c) (eq c live)))
              ((symbol-function 'jsonrpc-shutdown) #'ignore)
              ((symbol-function 't--jrpc-connect) (lambda (&rest _) live))
              ((symbol-function 'jsonrpc-request)
               (lambda (conn method &rest _)
                 ($q conn live)
                 (pcase method
                   ('highlightLanguages
                    (setq queries (1+ queries))
                    (if (eq conn 'first)
                        '(:languages ["c"])
                      '(:languages ["python"])))
                   ('renderMathDocument
                    (setq renders (1+ renders))
                    '(:items ["<math/>"] :head "")))))
              ;; No package is discoverable on disk.  Only successfully
              ;; loaded engines can bypass this check.
              ((symbol-function 'file-directory-p) #'ignore))
      (let ((a (list :test 'a)) (b (list :test 'b)))
        ($l (t--shiki-languages a) '("c"))
        ($s (t--shiki-available-p b))
        ($n (t--jstools-available-p "mathjax"))
        ($l (t--shiki-languages b) '("c"))
        ($l queries 1)
        ;; Each document still needs a distinct render request.
        (cl-letf (((symbol-function 'file-directory-p) #'always))
          ($l (t--render-math-document entries 'mathml-by-mathjax a) ["<math/>"]))
        ($s (t--jstools-available-p "mathjax"))
        ($l (t--render-math-document entries 'mathml-by-mathjax b) ["<math/>"])
        ($l renders 2)
        ($l (t--shiki-languages b) '("c"))
        ($l queries 1)
        ;; An idle exit invalidates both entries even before reconnection.
        (setq live 'second)
        ($n (t--shiki-available-p a))
        ($n (t--jstools-available-p "mathjax"))
        ($l (t--shiki-languages a) '("python"))
        ($l queries 2)
        ($n (t--jstools-available-p "mathjax"))
        (t-launch-jstools)
        ($n (t--shiki-available-p a))
        ($l (t--shiki-languages a) '("python"))
        ($l queries 3)))))

(ert-deftest t--shiki-pairs ()
  "Tests for `org-w3ctr--shiki-pairs'."
  (let* ((t--fontify-last-state nil)
         (t-fontify-faces (t-test-default-fontify-faces))
         (t-fontify-extra-faces nil)
         (info (t-test-fontify-info)))
    ($l (t--shiki-pairs [["def" "k"] [" " nil] ["x" "zz"]] info)
        '(("k" . "def") (nil . " ") (nil . "x")))
    ;; The unknown slug was dropped, and counted.
    ($l (gethash '(unknown-slug . "zz") (t--fontify-state info)) 1)
    ;; Extra faces register valid slugs that are kept, not counted unknown.
    (let ((extra (t-test-fontify-info
                  :html-fontify-extra-faces '((foo . "zz")))))
      ($l (t--shiki-pairs [["x" "zz"]] extra) '(("zz" . "x")))
      ($n (gethash '(unknown-slug . "zz") (t--fontify-state extra))))
    ($n (t--shiki-pairs [] info))
    ($e!l (t--shiki-pairs '(("a" "k")) info)
          '(org-w3ctr-error "Malformed highlight reply: ((\"a\" \"k\"))"))
    (dolist (bad '(["a"] ["a" "k" "x"] [1 "k"] ["a" k] ("a" "k") nil))
      ($e!l (t--shiki-pairs (vector bad) info)
            (list 'org-w3ctr-error
                  (format "Malformed highlight token: %S" bad))))))

(ert-deftest t--shiki-tokens ()
  "Tests for `org-w3ctr--shiki-tokens'."
  (let* ((t--jstools (t--jrpc-make "test-tokens" nil))
         (t--fontify-last-state nil)
         (t-fontify-faces (t-test-default-fontify-faces))
         (t-fontify-extra-faces nil)
         (highlights 0)
         (reply '(:tokens [["x" "k"] [" = 1" nil]]))
         (jcall (lambda (client method params &optional timeout)
                  ;; The client and INFO's timeout go through.
                  ($q client t--jstools)
                  ($l timeout 7)
                  (pcase method
                    ('highlightLanguages
                     '(:languages ["python" "c" "other" "num"
                                   "badvec" "nilvec"]))
                    ('highlight
                     (setq highlights (1+ highlights))
                     (pcase (plist-get params :lang)
                       ("python" ($l (plist-get params :code) "x = 1")
                        reply)
                       ("other" '(:other 1))
                       ("num" 42)
                       ("badvec" '(:tokens (("x" "k"))))
                       ("nilvec" '(:tokens nil))
                       ("c" (signal 'jsonrpc-error
                                    `((jsonrpc-error-code
                                       . ,t--shiki-unknown-language))))))))))
    (cl-letf (((symbol-function 't--jcall) jcall))
      ;; `:shiki nil' short-circuits before even querying highlightLanguages.
      (let ((calls 0)
            (fresh (t-test-fontify-info
                    :html-fontify-lang-alist '(("off" :shiki nil)))))
        (cl-letf (((symbol-function 't--jcall)
                   (lambda (&rest _) (setq calls (1+ calls)) nil)))
          ($q (t--shiki-tokens "x" "off" fresh) :decline)
          ($l calls 0)))
      (let ((info (t-test-fontify-info
                   :html-fontify-shiki-timeout 7
                   :html-fontify-lang-alist '(("py" :shiki "python")
                                              ("off" :shiki nil)))))
        ($l (t--shiki-tokens "x = 1" "py" info) '(("k" . "x") (nil . " = 1")))
        ;; Declined locally: no highlight request at all.
        ($q (t--shiki-tokens "x" "rust" info) :decline)
        ($q (t--shiki-tokens "x" "off" info) :decline)
        ($l highlights 1)
        ;; Declined by the helper's error code.
        ($q (t--shiki-tokens "x" "c" info) :decline)
        ;; A reply without a `:tokens' vector is reported whole.
        ($e!l (t--shiki-tokens "x" "other" info)
              '(org-w3ctr-error "Malformed highlight reply: (:other 1)"))
        ($e!l (t--shiki-tokens "x" "num" info)
              '(org-w3ctr-error "Malformed highlight reply: 42"))
        ($e!l (t--shiki-tokens "x" "badvec" info)
              '(org-w3ctr-error
                "Malformed highlight reply: (:tokens ((\"x\" \"k\")))"))
        ($e!l (t--shiki-tokens "x" "nilvec" info)
              '(org-w3ctr-error "Malformed highlight reply: (:tokens nil)"))
        ;; Any other error propagates verbatim, including numeric error codes.
        (dolist (err '(((jsonrpc-error-message . "Timed out"))
                       ((jsonrpc-error-code . -32603)
                        (jsonrpc-error-message . "Internal error"))))
          (let ((t--fontify-last-state nil)
                (info (t-test-fontify-info
                       :html-fontify-lang-alist '(("python" :shiki "python")))))
            (cl-letf (((symbol-function 't--jcall)
                       (lambda (_client method &rest _)
                         (if (eq method 'highlightLanguages)
                             '(:languages ["python"])
                           (signal 'jsonrpc-error err)))))
              ($e!l (t--shiki-tokens "x" "python" info)
                    (cons 'jsonrpc-error err)))))))))

(ert-deftest t--shiki-tokens-live ()
  "The shiki engine against the real Node helper."
  (t-test-with-jstools "shiki"
    (let* ((t--fontify-last-state nil)
           (t-fontify-faces (t-test-default-fontify-faces))
           (t-fontify-extra-faces nil)
           (info (t-test-fontify-info
                  ;; Ensure font-lock declines YAML on every machine.
                  :html-fontify-lang-alist '(("yaml" :font-lock nil))))
           (code "def f(x):\r\n    return x + 1  # c\n")
           (tokens (t--shiki-tokens code "python" info)))
      ($l (mapconcat #'cdr tokens) code)
      ($s (member '("k" . "def") tokens))
      ($s (member '("op" . "+") tokens))
      ($q (t--fontify-check-tokens tokens code 'shiki info) tokens)
      ($q (t--shiki-tokens "x" "no-such-lang" info) :decline)
      ;; Through the dispatcher: font-lock declines YAML, shiki takes it.
      (let ((result (t--fontify-dispatch "a: 1\n" "yaml"
                                         '(font-lock shiki plain)
                                         info nil)))
        ($q (car result) 'shiki)
        ($s (member '("n" . "1") (cdr result))))
      ;; Check the final markup without depending on every TextMate scope.
      (let* ((org-export-use-babel nil)
             (org-coderef-label-format "(ref:%s)")
             (inline "print(\"<&> &amp;\", 42)")
             (doc (concat "#+begin_src python -n 7 -i\n"
                          "s = \"\"\"A<&>\n\tB\"\"\"\n\n(ref:only)\nprint(s)\n#+end_src\n\n"
                          "Before src_python{" inline "} after."))
             (opts '(:html-fontify-method shiki :html-fontify-on-error error))
             ;; This body-only fragment is also well-formed XML.
             (root (with-temp-buffer
                     (insert "<root>" (org-export-string-as doc 'w3ctr t opts) "</root>")
                     (car (xml-parse-region (point-min) (point-max)))))
             (blocks (dom-by-tag (car (dom-by-tag root 'pre)) 'code))
             (inlines (dom-by-tag (car (dom-by-tag root 'p)) 'code))
             (block (car blocks))
             (lines (dom-non-text-children block)))
        ($l (gethash '(engine . shiki) t--fontify-last-state) 2)
        ($l (length blocks) 1)
        ($l (dom-attr block 'style) "counter-reset: line 6")
        ($s (member "line-numbers" (split-string (dom-attr block 'class))))
        (dolist (line lines)
          ($l (dom-attr line 'class) "line")
          ($l (length (dom-non-text-children line)) 1)
          ($l (dom-attr (car (dom-non-text-children line)) 'class) "line-content"))
        ($l (mapcar (lambda (line) (dom-texts line "")) lines)
            '("s = \"\"\"A<&>" "\tB\"\"\"" "" "" "print(s)"))
        ($s (dom-by-class (nth 1 lines) "^tok-"))
        ($l (length inlines) 1)
        ($s (dom-by-class (car inlines) "^tok-"))
        ($l (dom-texts (car inlines) "") inline)))))

;;;; Fontify dispatcher

(defun t-test-fontify-stub (behavior &optional counter)
  "Return a stub engine function acting out BEHAVIOR.
BEHAVIOR is `tokens' (one token covering the code), `decline',
`error' (signal) or `bad' (tokens that do not match the code).
COUNTER, a cons cell, has its car incremented on every call."
  (lambda (code _lang _info)
    (when counter (setcar counter (1+ (car counter))))
    (pcase behavior
      ('tokens (list (cons nil code)))
      ('decline :decline)
      ('error (error "boom"))
      ('bad (list (cons nil "WRONG"))))))

(defun t-test-fontify-count (info kind key)
  "Return the (KIND . KEY) entry stored in INFO's fontify state."
  (gethash (cons kind key) (t--fontify-state info)))

(ert-deftest t--plain-tokens ()
  "Tests for `org-w3ctr--plain-tokens'."
  ($l (t--plain-tokens "<a>" "c" nil) '((nil . "<a>")))
  ($n (t--plain-tokens "" "c" nil)))

(ert-deftest t--client-tokens ()
  "Tests for `org-w3ctr--client-tokens'."
  (let ((info (list :html-fontify-method 'client)))
    ($l (t--client-tokens "<a>" "rust" info) '((nil . "<a>")))
    ($l (t--client-tokens "b" "zig" info) '((nil . "b")))
    ;; Duplicate languages and empty code are not recorded twice.
    ($l (t--client-tokens "c" "rust" info) '((nil . "c")))
    ($n (t--client-tokens "" "ocaml" info))
    ($l (t--pget info :html-client-fontify-langs) '("rust" "zig"))))

(ert-deftest t--fontify-engine ()
  "Tests for `org-w3ctr--fontify-engine'."
  (let ((t-fontify-engines (eval (car (get 't-fontify-engines 'standard-value)) t)))
    ($q (plist-get (t--fontify-engine 'font-lock) :fontify) 't--font-lock-tokens)
    ($q (plist-get (t--fontify-engine 'plain) :fontify) 't--plain-tokens)
    (let ((shiki (t--fontify-engine 'shiki)))
      ($q (plist-get shiki :fontify) 't--shiki-tokens)
      ($q (plist-get shiki :available) 't--shiki-available-p)
      ($s (stringp (plist-get shiki :hint))))
    ($n (t--fontify-engine 'no-such-engine))
    ($n (t--fontify-engine "font-lock")))
  ;; `:hint' may be nil or a string; a blank string is ignored.
  (let ((t-fontify-engines
         '((ok-nil :fontify ignore :available always :hint nil)
           (ok-str :fontify ignore :available always :hint "needs x")
           (ok-blank :fontify ignore :available always :hint "")
           (ok-ws :fontify ignore :available always :hint "  \t "))))
    ($l (t--fontify-engine 'ok-nil)
        '(:fontify ignore :available always :hint nil))
    ($l (t--fontify-engine 'ok-str)
        '(:fontify ignore :available always :hint "needs x"))
    ($l (t--fontify-engine 'ok-blank)
        '(:fontify ignore :available always :hint ""))
    ($l (t--fontify-engine 'ok-ws)
        '(:fontify ignore :available always :hint "  \t ")))
  ;; A malformed entry names the engine; only the entry asked for is
  ;; checked.
  (dolist (bad '((e) (e . bad) (e :available always) (e :fontify ignore)
                 (e :fontify 1 :available always)
                 (e :fontify ignore :available 1)
                 (e :fontify ignore :available always :hint x)
                 (e :fontify ignore :available always :avaliable always)
                 (e :fontify ignore :available always :fontify ignore)
                 (e :fontify ignore :available)))
    (let ((t-fontify-engines (list bad '(ok :fontify ignore
                                            :available always))))
      ($l (t--fontify-engine 'ok) '(:fontify ignore :available always))
      ($e!l (t--fontify-engine 'e)
            (list 'org-w3ctr-error
                  (format "Malformed fontify engine: %S" bad)))))
  (dolist (engines '(x ((ok :fontify ignore :available always) . x)))
    (let ((t-fontify-engines engines))
      ($e!l (t--fontify-engine 'ok)
            (list 'org-w3ctr-error
                  (format "Fontify engines must be a list: %S" engines))))))

(ert-deftest t--fontify-chain ()
  "Tests for `org-w3ctr--fontify-chain'."
  ($l (t--fontify-chain nil) '(plain))
  ($l (t--fontify-chain 'font-lock) '(font-lock plain))
  ($l (t--fontify-chain '(font-lock)) '(font-lock plain))
  ($l (t--fontify-chain 'plain) '(plain))
  ;; `plain' is only appended when absent.
  ($l (t--fontify-chain '(plain font-lock)) '(plain font-lock))
  ;; Unknown values name the offender.
  (dolist (case '((bogus . bogus) (t . t) ("font-lock" . "font-lock")
                  ((font-lock bogus) . bogus) ((font-lock nil) . nil)
                  ((font-lock . plain) . (font-lock . plain))))
    ($e!l (t--fontify-chain (car case))
          (list 'org-w3ctr-error
                (format "Unknown fontify method: %S" (cdr case)))))
  ;; Duplicate `:fontify' engines fail loudly.
  ($e!l (t--fontify-chain '(font-lock font-lock))
        '(org-w3ctr-error "Duplicate fontify engine: font-lock"))
  ;; Registering a reserved name must not make it a valid method.
  (let ((t-fontify-engines
         '((:x :available always :fontify ignore)
           (t :available always :fontify ignore)
           (nil :available always :fontify ignore)
           (my-engine :available always :fontify ignore)
           (plain :available always :fontify ignore))))
    ($l (t--fontify-chain nil) '(plain))
    ($l (t--fontify-chain 'my-engine) '(my-engine plain))
    (dolist (method '(:x (:x) t (t) (nil) (my-engine :x)))
      ($e! (t--fontify-chain method) 'org-w3ctr-error)))
  ;; Without a `plain' engine the registry is blamed, not the method.
  (let ((t-fontify-engines '((font-lock :fontify ignore :available always))))
    (dolist (method '(nil font-lock (font-lock)))
      ($e!l (t--fontify-chain method)
            '(org-w3ctr-error "Missing required fontify engine: plain")))
    ($e!l (t--fontify-chain 'bogus)
          '(org-w3ctr-error "Unknown fontify method: bogus"))))

(ert-deftest t--fontify-line ()
  "Tests for `org-w3ctr--fontify-line'."
  ($n (t--fontify-line nil))
  ($n (t--fontify-line '(src-block nil)))
  (with-temp-buffer
    (insert "a\nb\n#+name: blk\n#+begin_src c\nx\n#+end_src\n")
    (org-mode)
    ($l (t--fontify-line (t-parse1 'src-block)) 4)))

(ert-deftest t--fontify-where ()
  "Tests for `org-w3ctr--fontify-where'."
  ($l (t--fontify-where "python" nil) "the python code")
  (with-temp-buffer
    (insert "\n#+begin_src c\nx\n#+end_src\n")
    (org-mode)
    ($l (t--fontify-where "c" (t-parse1 'src-block)) "the c code at line 2")))

(ert-deftest t--fontify-read-method ()
  "Tests for `org-w3ctr--fontify-read-method'."
  ($n (t--fontify-read-method "nil" nil))
  ($q (t--fontify-read-method "font-lock" nil) 'font-lock)
  ($q (t--fontify-read-method "  font-lock " nil) 'font-lock)
  ($l (t--fontify-read-method "(shiki font-lock)" nil) '(shiki font-lock))
  ;; Read, never evaluated.
  ($l (t--fontify-read-method "(error \"x\")" nil) '(error "x"))
  ;; Exactly one object, or an error (with the line when available).
  (dolist (bad '("a b" "(" "" "  " 3 nil))
    ($e!l (t--fontify-read-method bad nil)
          (list 'org-w3ctr-error
                (format "Invalid :fontify value %S" bad))))
  (with-temp-buffer
    (insert "\n#+begin_src c\nx\n#+end_src\n")
    (org-mode)
    ($e!l (t--fontify-read-method "(" (t-parse1 'src-block))
          '(org-w3ctr-error "Invalid :fontify value \"(\" at line 2"))))

(ert-deftest t--fontify-chain-for ()
  "Tests for `org-w3ctr--fontify-chain-for'."
  (cl-flet ((el (header) (t-get-element
                          (format "#+begin_src emacs-lisp%s\nx\n#+end_src"
                                  header)
                          'src-block)))
    (let ((info (t-test-fontify-info :html-fontify-method 'font-lock)))
      ;; Without a header argument, INFO decides.
      ($l (t--fontify-chain-for nil info) '(font-lock plain))
      ($l (t--fontify-chain-for (el "") info) '(font-lock plain))
      ($l (t--fontify-chain-for (el " :results silent") info)
          '(font-lock plain))
      ;; The block's :fontify wins.
      ($l (t--fontify-chain-for (el " :fontify nil") info) '(plain))
      ($l (t--fontify-chain-for (el " :fontify (plain)") info) '(plain))
      ;; Lisp in header arguments is not evaluated.
      ($l (t--fontify-chain-for (el " :var x=(error \"no\") :fontify nil") info)
          '(plain))
      ;; A block's bad method carries the block's line when available.
      (with-temp-buffer
        (insert "\n#+begin_src emacs-lisp :fontify bogus\nx\n#+end_src\n")
        (org-mode)
        ($e!l (t--fontify-chain-for (t-parse1 'src-block) info)
              '(org-w3ctr-error "Unknown fontify method: bogus at line 2")))
      (with-temp-buffer
        (insert "\n#+begin_src emacs-lisp :fontify (a\nx\n#+end_src\n")
        (org-mode)
        ($e!l (t--fontify-chain-for (t-parse1 'src-block) info)
              '(org-w3ctr-error "Invalid :fontify value \"(a\" at line 2")))
      (with-temp-buffer
        (insert "\n#+begin_src emacs-lisp :fontify\nx\n#+end_src\n")
        (org-mode)
        ($e!l (t--fontify-chain-for (t-parse1 'src-block) info)
              '(org-w3ctr-error "Invalid :fontify value nil at line 2")))
      (with-temp-buffer
        (insert ($c "\n#+begin_src emacs-lisp :fontify nil :fontify bogus\n"
                    "x\n#+end_src\n"))
        (org-mode)
        ($e!l (t--fontify-chain-for (t-parse1 'src-block) info)
              '(org-w3ctr-error "Duplicate :fontify parameter at line 2")))
      ($e!l (t--fontify-chain-for
             '(src-block (:parameters ":fontify bogus")) info)
            '(org-w3ctr-error "Unknown fontify method: bogus")))
    ($e!l (t--fontify-chain-for nil
                                (t-test-fontify-info :html-fontify-method 'x))
          '(org-w3ctr-error "Unknown fontify method: x"))))

(ert-deftest t--fontify-policy ()
  "Tests for `org-w3ctr--fontify-policy'."
  (let ((info (t-test-fontify-info :html-fontify-on-error 'warn)))
    ($q (t--fontify-policy :html-fontify-on-error '(error warn) info) 'warn)
    ($e!l (t--fontify-policy :html-fontify-on-error '(error) info)
          '(org-w3ctr-error "Unknown value for :html-fontify-on-error: warn"))))

(ert-deftest t--fontify-check-options ()
  "Tests for `org-w3ctr--fontify-check-options'."
  ($n (t--fontify-check-options (t-test-fontify-info)))
  ($n (t--fontify-check-options
       (t-test-fontify-info :html-fontify-lang-alist '(("c" :font-lock c-mode))
                            :html-fontify-shiki-timeout nil)))
  ($n (t--fontify-check-options
       (t-test-fontify-info :html-fontify-shiki-timeout 0.5)))
  (dolist (bad '(1.0e+INF -1.0e+INF 0.0e+NaN))
    ($e! (t--fontify-check-options (t-test-fontify-info :html-fontify-shiki-timeout bad))
         'org-w3ctr-error))
  ;; `:safe' predicates on fontify user options admit only their valid values.
  (pcase-dolist (`(,var ,good ,bad)
                 '((t-fontify-method
                    (nil font-lock shiki client plain my-engine (my-engine plain))
                    (t :foo (:foo) (font-lock nil) (font-lock t)
                       (shiki . plain) "shiki" (42)))
                   (t-fontify-face-fallback (inherit inline none) (bogus nil))
                   (t-fontify-run-mode-hooks (t nil) (yes 1))
                   (t-fontify-reuse-buffer (t nil) (yes 1))
                   (t-fontify-on-error (error warn silent) (loud nil))
                   (t-fontify-unknown-language (error warn plain) (loud nil))))
    (let ((pred (get var 'safe-local-variable)))
      ($s pred)
      (dolist (v good) ($s (funcall pred v)))
      (dolist (v bad) ($n (funcall pred v)))))
  (pcase-dolist (`(,message ,key ,value)
                 `(("Unknown value for :html-fontify-on-error: loud"
                    :html-fontify-on-error loud)
                   ("Unknown value for :html-fontify-unknown-language: loud"
                    :html-fontify-unknown-language loud)
                   ("Unknown value for :html-fontify-face-fallback: bogus"
                    :html-fontify-face-fallback bogus)
                   ("Invalid value for :html-fontify-shiki-timeout: 0"
                    :html-fontify-shiki-timeout 0)
                   ("Invalid value for :html-fontify-shiki-timeout: -1"
                    :html-fontify-shiki-timeout -1)
                   ("Invalid value for :html-fontify-shiki-timeout: \"10\""
                    :html-fontify-shiki-timeout "10")
                   ("Malformed fontify face entry: (foo . \"K\")"
                    :html-fontify-extra-faces ((foo . "K")))
                   (,($c "Malformed fontify language entry: "
                         "(\"x\" :font-lock \"x-mode\")")
                    :html-fontify-lang-alist (("x" :font-lock "x-mode")))))
    ($e!l (t--fontify-check-options (t-test-fontify-info key value))
          (list 'org-w3ctr-error message))))

(ert-deftest t--fontify-failure ()
  "Tests for `org-w3ctr--fontify-failure'."
  (let ((t--fontify-last-state nil)
        (err '(error "boom")))
    (dolist (policy '(error warn silent))
      (let ((info (t-test-fontify-info :html-fontify-on-error policy))
            (warnings nil))
        (cl-letf (((symbol-function 'display-warning)
                   (lambda (type msg &rest _)
                     ($q type 'ox-w3ctr)
                     (push msg warnings))))
          (if (eq policy 'error)
              ($e!l (t--fontify-failure 'eng err "c" nil info)
                    '(org-w3ctr-error
                      "Fontify engine eng failed on the c code: boom"))
            ;; Twice: the warning comes once per engine and export.
            ($n (t--fontify-failure 'eng err "c" nil info))
            ($n (t--fontify-failure 'eng err "c" nil info))))
        ;; Counted and broken, whatever the policy.
        ($l (t-test-fontify-count info 'failure 'eng)
            (if (eq policy 'error) 1 2))
        ($s (t-test-fontify-count info 'broken 'eng))
        ($l warnings (if (eq policy 'warn)
                         '("Fontify engine eng failed on the c code: boom")))))
    ;; An org-w3ctr-error keeps its own message, without the type name.
    ($e!l (t--fontify-failure
           'eng '(org-w3ctr-error "Engine eng returned a non-list: 1") "c" nil
           (t-test-fontify-info :html-fontify-on-error 'error))
          (list 'org-w3ctr-error
                ($c "Fontify engine eng failed on the c code:"
                    " Engine eng returned a non-list: 1")))))

(ert-deftest t--fontify-unavailable ()
  "Tests for `org-w3ctr--fontify-unavailable'."
  (let ((t--fontify-last-state nil)
        (t-fontify-engines
         '((off :fontify ignore :available ignore :hint "needs x")
           (blank :fontify ignore :available ignore :hint "  ")
           (bare :fontify ignore :available ignore)))
        (warnings nil))
    (cl-letf (((symbol-function 'display-warning)
               (lambda (type msg &rest _)
                 ($q type 'ox-w3ctr)
                 (push msg warnings))))
      (let ((info (t-test-fontify-info :html-fontify-on-error 'warn)))
        ;; Twice: the warning comes once per engine and export.
        ($n (t--fontify-unavailable 'off info))
        ($n (t--fontify-unavailable 'off info))
        ($n (t--fontify-unavailable 'blank info))
        ($n (t--fontify-unavailable 'bare info))
        ($l (t-test-fontify-count info 'unavailable 'off) 2)
        ($s (t-test-fontify-count info 'broken 'off)))
      (let ((info (t-test-fontify-info :html-fontify-on-error 'silent)))
        ($n (t--fontify-unavailable 'off info))
        ($l (t-test-fontify-count info 'unavailable 'off) 1)
        ($s (t-test-fontify-count info 'broken 'off))))
    ;; The hint is appended when the engine has one.
    ($l (nreverse warnings) '("Fontify engine off is unavailable: needs x"
                              "Fontify engine blank is unavailable"
                              "Fontify engine bare is unavailable"))
    (let ((info (t-test-fontify-info :html-fontify-on-error 'error)))
      ($e!l (t--fontify-unavailable 'off info)
            '(org-w3ctr-error "Fontify engine off is unavailable: needs x"))
      ($l (t-test-fontify-count info 'unavailable 'off) 1)
      ($s (t-test-fontify-count info 'broken 'off)))))

(ert-deftest t--fontify-unknown ()
  "Tests for `org-w3ctr--fontify-unknown'."
  (let ((t--fontify-last-state nil)
        (warnings nil))
    (cl-letf (((symbol-function 'display-warning)
               (lambda (type msg &rest _)
                 ($q type 'ox-w3ctr)
                 (push msg warnings))))
      (let ((info (t-test-fontify-info :html-fontify-unknown-language 'warn)))
        ;; Warned once per language and export, counted every time.
        (dotimes (_ 2) ($n (t--fontify-unknown "rust" nil info)))
        ($n (t--fontify-unknown "go" nil info))
        ($l (t-test-fontify-count info 'unknown-language "rust") 2))
      (let ((info (t-test-fontify-info :html-fontify-unknown-language 'plain)))
        ($n (t--fontify-unknown "rust" nil info))
        ($l (t-test-fontify-count info 'unknown-language "rust") 1)))
    ($l (nreverse warnings) '("No fontify engine handles the rust code"
                              "No fontify engine handles the go code"))
    (let ((info (t-test-fontify-info :html-fontify-unknown-language 'error)))
      ($e!l (t--fontify-unknown "rust" nil info)
            '(org-w3ctr-error "No fontify engine handles the rust code"))
      ($l (t-test-fontify-count info 'unknown-language "rust") 1))))

(ert-deftest t--fontify-dispatch ()
  "Tests for `org-w3ctr--fontify-dispatch'."
  ;; Single-block policy combinations are swept exhaustively in
  ;; `org-w3ctr--fontify-dispatch-matrix'; this test pins real engine
  ;; integration, exact messages (with line numbers), state counters,
  ;; and chains without `plain'.
  (let ((t--fontify-last-state nil)
        (t-fontify-faces (t-test-default-fontify-faces))
        (t-fontify-extra-faces nil))
    ;; The real font-lock engine wins for a language it knows.
    (let* ((info (t-test-fontify-info))
           (result (t--fontify-dispatch "(defun f ())" "emacs-lisp"
                                        '(font-lock plain) info nil)))
      ($q (car result) 'font-lock)
      ($s (member '("k" . "defun") (cdr result)))
      ($l (t-test-fontify-count info 'engine 'font-lock) 1))
    ;; Warnings are deduplicated per export, and declines are counted.
    (let* ((warnings nil)
           (t-fontify-engines
            `((off :fontify ,(t-test-fontify-stub 'decline)
                   :available ignore :hint "needs a thing")
              (boom :fontify ,(t-test-fontify-stub 'bad) :available always)
              (nope :fontify ,(t-test-fontify-stub 'decline) :available always)
              (plain :fontify t--plain-tokens :available always)))
           (info (t-test-fontify-info)))
      (cl-letf (((symbol-function 'display-warning)
                 (lambda (type msg &rest _)
                   ($q type 'ox-w3ctr)
                   (push msg warnings))))
        (dotimes (_ 2)
          (ignore (t--fontify-dispatch "x" "l" '(off plain) info nil))
          (ignore (t--fontify-dispatch "x" "l" '(boom plain) info nil))
          (ignore (t--fontify-dispatch "x" "m" '(nope plain) info nil))))
      ($l (nreverse warnings)
          (list "Fontify engine off is unavailable: needs a thing"
                ($c "Fontify engine boom failed on the l code: Engine boom"
                    " returned tokens that do not add up to the code")
                "No fontify engine handles the m code"))
      ($l (t-test-fontify-count info 'unavailable 'off) 1)
      ($l (t-test-fontify-count info 'decline 'nope) 2)
      ($l (t-test-fontify-count info 'unknown-language "m") 2))
    ;; Error policies include the block's line number (and `:available' errors).
    (let ((t-fontify-engines
           `((boom :fontify ,(t-test-fontify-stub 'error) :available always)
             (unready :fontify ,(t-test-fontify-stub 'tokens)
                      :available ,(lambda (_) (error "unready")))
             (nope :fontify ,(t-test-fontify-stub 'decline) :available always)
             (plain :fontify t--plain-tokens :available always))))
      (with-temp-buffer
        (insert "\n#+begin_src l\nx\n#+end_src\n")
        (org-mode)
        (let ((el (t-parse1 'src-block)))
          ($e!l (t--fontify-dispatch
                 "x" "l" '(boom plain)
                 (t-test-fontify-info :html-fontify-on-error 'error) el)
                '(org-w3ctr-error
                  "Fontify engine boom failed on the l code at line 2: boom"))
          ($e!l (t--fontify-dispatch
                 "x" "l" '(unready plain)
                 (t-test-fontify-info :html-fontify-on-error 'error) el)
                (list 'org-w3ctr-error
                      ($c "Fontify engine unready failed on the l code"
                          " at line 2: unready")))
          ($e!l (t--fontify-dispatch
                 "x" "l" '(nope plain)
                 (t-test-fontify-info :html-fontify-unknown-language 'error) el)
                (list 'org-w3ctr-error
                      "No fontify engine handles the l code at line 2")))))
    ;; A chain without `plain' still falls back to plain tokens.
    (let ((t-fontify-engines
           `((nope :fontify ,(t-test-fontify-stub 'decline) :available always)
             (plain :fontify t--plain-tokens :available always)))
          (info (t-test-fontify-info :html-fontify-unknown-language 'plain)))
      ($l (t--fontify-dispatch "x" "l" '(nope) info nil) '(plain (nil . "x")))
      ($l (t-test-fontify-count info 'decline 'nope) 1)
      ($l (t-test-fontify-count info 'unknown-language "l") 1))))

(ert-deftest t--fontify-dispatch-broken-cross-block ()
  "A failed engine is skipped for the rest of the export, not the next one."
  (let ((t--fontify-last-state nil))
    ;; Failed engine is broken for this export only; next export tries again.
    (let* ((calls (list 0))
           (t-fontify-engines
            `((boom :fontify ,(t-test-fontify-stub 'error calls)
                    :available always)
              (plain :fontify t--plain-tokens :available always)))
           (info (t-test-fontify-info :html-fontify-on-error 'silent)))
      ($l (t--fontify-dispatch "x" "l" '(boom plain) info nil)
          '(plain (nil . "x")))
      ($l (t--fontify-dispatch "y" "l" '(boom plain) info nil)
          '(plain (nil . "y")))
      ($l (car calls) 1)
      ($l (t-test-fontify-count info 'failure 'boom) 1)
      ($n (t-test-fontify-count info 'unknown-language "l"))
      (ignore (t--fontify-dispatch
               "x" "l" '(boom plain)
               (t-test-fontify-info :html-fontify-on-error 'silent) nil))
      ($l (car calls) 2))
    ;; Cross-block interaction: block 1 marks `boom' broken (`tried' >
    ;; `declined', not unknown); block 2 skips `boom', leaving only
    ;; `nope' to decline, which now triggers `unknown-language'.
    (let* ((t-fontify-engines
            `((boom :fontify ,(t-test-fontify-stub 'error) :available always)
              (nope :fontify ,(t-test-fontify-stub 'decline) :available always)
              (plain :fontify t--plain-tokens :available always)))
           (info (t-test-fontify-info :html-fontify-on-error 'silent
                                      :html-fontify-unknown-language 'plain)))
      ($l (t--fontify-dispatch "x" "l" '(boom nope plain) info nil)
          '(plain (nil . "x")))
      ($n (t-test-fontify-count info 'unknown-language "l"))
      ($l (t--fontify-dispatch "y" "l" '(boom nope plain) info nil)
          '(plain (nil . "y")))
      ($l (t-test-fontify-count info 'failure 'boom) 1)
      ($l (t-test-fontify-count info 'decline 'nope) 2)
      ($l (t-test-fontify-count info 'unknown-language "l") 1))))

(defun t-test-dispatch-model (steps on-error unknown)
  "Predict (WINNER WARNINGS) for STEPS under ON-ERROR and UNKNOWN.
STEPS lists (ENGINE . BEHAVIOR) pairs in dispatch order.  A signal
takes the place of the winner."
  (let ((warnings 0)
        (available (delq 'unavailable (mapcar #'cdr steps))))
    (catch 'outcome
      (pcase-dolist (`(,name . ,behavior) steps)
        (pcase behavior
          ('tokens (throw 'outcome (list name warnings)))
          ('decline nil)
          (_ (pcase on-error
               ('error (throw 'outcome (list 'signal warnings)))
               ('warn (cl-incf warnings))))))
      (when (and available
                 (seq-every-p (lambda (b) (eq b 'decline)) available))
        (pcase unknown
          ('error (throw 'outcome (list 'signal warnings)))
          ('warn (cl-incf warnings))))
      (list 'plain warnings))))

(defun t-test-dispatch-outcome (steps on-error unknown)
  "Run stub engines A and B under ON-ERROR and UNKNOWN.
STEPS maps each engine to its behavior.  Return (WINNER WARNINGS),
using `signal' for WINNER when the dispatcher signals an error."
  (let ((t-fontify-engines
         '((plain :fontify t--plain-tokens :available always)))
        (info (t-test-fontify-info
               :html-fontify-on-error on-error
               :html-fontify-unknown-language unknown))
        (warnings 0))
    (pcase-dolist (`(,name . ,behavior) steps)
      (let ((available (pcase behavior
                         ('unavailable #'ignore)
                         ('available-error
                          (lambda (_) (error "unready")))
                         (_ #'always)))
            (stub (if (memq behavior '(unavailable available-error))
                      'tokens behavior)))
        (push (list name :available available
                    :fontify (t-test-fontify-stub stub))
              t-fontify-engines)))
    (cl-letf (((symbol-function 'display-warning)
               (lambda (&rest _) (cl-incf warnings))))
      (let ((winner (condition-case nil
                        (car (t--fontify-dispatch "x" "l" '(a b plain)
                                                  info nil))
                      (org-w3ctr-error 'signal))))
        (list winner warnings)))))

(ert-deftest t--fontify-dispatch-matrix ()
  "Compare the dispatcher's winner and warning count with the model."
  (let ((t--fontify-last-state nil)
        (behaviors '(tokens decline error bad
                            unavailable available-error))
        (cases 0))
    (dolist (a behaviors)
      (dolist (b behaviors)
        (dolist (on-error '(error warn silent))
          (dolist (unknown '(error warn plain))
            (let ((steps (list (cons 'a a) (cons 'b b))))
              (ert-info ((format "A=%s B=%s on-error=%s unknown=%s"
                                 a b on-error unknown))
                ($l (t-test-dispatch-outcome steps on-error unknown)
                    (t-test-dispatch-model steps on-error unknown))))
            (cl-incf cases)))))
    ($l cases 324)))

;;;; Code references

(ert-deftest t--coderef-regexp ()
  "Tests for `org-w3ctr--coderef-regexp'."
  (let ((org-coderef-label-format "(ref:%s)"))
    ;; A block without `-l' matches the default `(ref:NAME)' format only.
    (let ((el (t-get-element "#+begin_example\nx (ref:a)\n#+end_example"
                             'example-block)))
      ($s (string-match-p (t--coderef-regexp el) "x (ref:a)"))
      ($n (string-match-p (t--coderef-regexp el) "x ((a))")))
    ;; The block's own `-l' switch sets the format and quotes regexp specials.
    (let ((el (t-get-element
               "#+begin_example -l \"((%s))\"\nx ((a))\n#+end_example"
               'example-block)))
      ($s (string-match-p (t--coderef-regexp el) "x ((a))"))
      ($n (string-match-p (t--coderef-regexp el) "x (ref:a)")))
    (let ((el (t-get-element "#+begin_example -l \"[%s]\"\nx [a]\n#+end_example"
                             'example-block)))
      ($s (string-match-p (t--coderef-regexp el) "x [a]"))
      ($n (string-match-p (t--coderef-regexp el) "x a")))
    ;; Format must be a string with exactly one literal `%s' placeholder.
    (let ((case-fold-search t))
      (dolist (bad '("foo" "(ref:%S)" "%s-%s" "%s%s" "" 42))
        ($e!l (t--coderef-regexp `(example-block (:label-fmt ,bad)))
              (list 'org-w3ctr-error
                    (format "Invalid code reference label format: %S" bad)))))
    (let ((org-coderef-label-format "bad"))
      ($e!l (t--coderef-regexp '(example-block nil))
            (list 'org-w3ctr-error
                  "Invalid code reference label format: \"bad\"")))))

(ert-deftest t--coderef-definition-line ()
  "Tests for `org-w3ctr--coderef-definition-line'."
  (let ((org-coderef-label-format "(ref:%s)"))
    (with-temp-buffer
      (insert "#+caption: (ref:other)\n#+begin_example\n\n"
              "a (ref:x)\nb (ref:x)\n#+end_example\n\nText (ref:other)")
      (org-mode)
      (let ((block (t-parse1 'example-block)))
        ($l (t--coderef-definition-line block "x") 4)
        ($n (t--coderef-definition-line block "other"))
        (with-temp-buffer
          ($n (t--coderef-definition-line block "x")))))))

(ert-deftest t--code-text ()
  "Tests for `org-w3ctr--code-text'."
  (let ((org-src-preserve-indentation nil)
        (org-coderef-label-format "(ref:%s)"))
    (cl-flet ((f (str type) (t--code-text (t-get-element str type))))
      ;; Common indentation and only one final newline are removed.
      ($l (f "#+begin_example\n  a\n   b\n#+end_example" 'example-block)
          "a\n b")
      ($l (f "#+begin_example\na\n\n#+end_example" 'example-block)
          "a\n")
      ;; `-i' preserves the indentation.
      ($l (f "#+begin_example -i\n  a\n   b\n#+end_example" 'example-block)
          "  a\n   b")
      ;; Code-reference labels at line end are removed; mid-line labels stay.
      ($l (f "#+begin_example\nx (ref:sc)\n#+end_example" 'example-block)
          "x")
      ($l (f "#+begin_example\nx (ref:a) y\n  (ref:b)\nz\n#+end_example"
             'example-block)
          "x (ref:a) y\n\nz")
      ;; Matching is case-sensitive even under `case-fold-search' = t.
      (let ((case-fold-search t))
        ($l (f "#+begin_example\nx (REF:sc)\n#+end_example" 'example-block)
            "x (REF:sc)"))
      ;; The block's own `-l' format is removed, even when it starts
      ;; with spaces that common-indentation stripping would drop.
      ($l (f "#+begin_example -l \"((%s))\"\nx ((sc))\n#+end_example"
             'example-block)
          "x")
      ($l (f "#+begin_example -l \"  (ref:%s)\"\n  (ref:a)\n#+end_example"
             'example-block)
          "")
      ($l (f "#+begin_example\n    a\n  (ref:b)\n    c\n#+end_example"
             'example-block)
          "a\n\nc")
      ;; Source blocks are handled the same way.
      ($l (f "#+begin_src text\n  x (ref:sc)\n#+end_src" 'src-block) "x"))
    ;; A synthetic element with nil `:value' yields "".
    ($l (t--code-text '(example-block nil)) "")))

(ert-deftest t--code-text-validates-before-stripping ()
  "A source block's caption does not change its label syntax."
  (let ((org-coderef-label-format "(ref:%s)"))
    (dolist (caption '("" "#+CAPTION: Code\n"))
      ($e!l (org-export-string-as
             (concat caption "#+begin_src text\nx (ref:bad label)\n#+end_src")
             'w3ctr t '(:html-fontify-method nil))
            (list 'org-w3ctr-error
                  (format "Invalid code reference label: bad label at line %d"
                          (if (string-empty-p caption) 2 3)))))))

(ert-deftest t--coderef-labels ()
  "Tests for `org-w3ctr--coderef-labels'."
  (let ((org-coderef-label-format "(ref:%s)"))
    (cl-flet ((f (str type) (t--coderef-labels (t-get-element str type))))
      ;; A block without labels has none.
      ($n (f "#+begin_example\nx\n#+end_example" 'example-block))
      ;; A label repeated on several lines is returned once (first order).
      ($l (f "#+begin_example\nx (ref:a)\ny (ref:b)\nz (ref:a)\n#+end_example"
             'example-block)
          '("a" "b"))
      ;; A label must end the line to count, and matching is case-sensitive.
      ($n (f "#+begin_example\nx (ref:a) y\n#+end_example" 'example-block))
      (let ((case-fold-search t))
        ($n (f "#+begin_example\nx (REF:a)\n#+end_example" 'example-block)))
      ;; The block's own `-l' switch sets the label format.
      ($l (f "#+begin_example -l \"((%s))\"\nx ((a))\n#+end_example"
             'example-block)
          '("a"))
      ;; Source blocks are scanned the same way.
      ($l (f "#+begin_src text\nx (ref:sc)\n#+end_src" 'src-block)
          '("sc"))
      ;; Labels outside `[-a-zA-Z0-9_]+' fail loudly at definition time.
      ($e!l (f "#+begin_example\nx (ref:my label)\n#+end_example" 'example-block)
            '(org-w3ctr-error "Invalid code reference label: my label")))
    ;; A synthetic element with nil `:value' has no labels.
    ($n (t--coderef-labels '(example-block nil)))))

(ert-deftest t--coderef-labels-format-isolation ()
  "One block's `-l' format does not leak into another block."
  (let ((org-coderef-label-format "(ref:%s)"))
    (with-temp-buffer
      (insert ($c "#+begin_example -l \"((%s))\"\nx ((a))\n#+end_example\n\n"
                  "#+begin_example\ny (ref:b)\n#+end_example\n"))
      (org-mode)
      (let* ((tree (org-element-parse-buffer))
             (blocks (org-element-map tree 'example-block #'identity))
             (second (cadr blocks)))
        ;; Put point in the first block, which has a format of its own.
        (goto-char (org-element-property :begin (car blocks)))
        ($l (t--coderef-labels second) '("b"))
        ($l (t--code-text second) "y")))
    ;; The same document exports with both links resolving.
    (let ((out (org-export-string-as
                ($c "#+name: a\n#+begin_example -l \"((%s))\"\nx ((a))\n"
                    "#+end_example\n\n#+name: b\n#+begin_example\ny (ref:b)\n"
                    "#+end_example\n\nSee [[(a)]] and [[(b)]].")
                'w3ctr t)))
      ($s (string-match-p "<a href=\"#a\" class=\"coderef\">a</a>" out))
      ($s (string-match-p "<a href=\"#b\" class=\"coderef\">b</a>" out)))))

(ert-deftest t--coderef-table ()
  "Tests for `org-w3ctr--coderef-table'."
  (let ((org-coderef-label-format "(ref:%s)"))
    ;; nil INFO returns a fresh empty hash table without writing cache.
    (let ((empty (t--coderef-table nil)))
      ($s (hash-table-p empty))
      ($l (hash-table-count empty) 0)
      ($nq (t--coderef-table nil) empty))
    (let* ((tree (with-temp-buffer
                   (insert
                    ($c "#+begin_example\na (ref:a)\na2 (ref:a)\n"
                        "#+end_example\n#+begin_src text\nb (ref:b)\n"
                        "#+end_src\n"))
                   (org-mode)
                   (org-element-parse-buffer)))
           (info (list :parse-tree tree))
           (table (t--coderef-table info)))
      ($q (t--coderef-table info) table)
      ($q (t--pget info :html-coderef-cache) table)
      ($q (org-element-type (t--coderef-block "a" info)) 'example-block)
      ($q (org-element-type (t--coderef-block "b" info)) 'src-block)
      ($n (t--coderef-block "missing" info)))
    ;; Duplicate label across two non-ignored blocks signals `org-w3ctr-error'.
    (let* ((tree (with-temp-buffer
                   (insert ($c "#+begin_example\nx (ref:d)\n#+end_example\n"
                               "#+begin_example\ny (ref:d)\n#+end_example\n"))
                   (org-mode)
                   (org-element-parse-buffer)))
           (info (list :parse-tree tree)))
      ($e!l (t--coderef-block "d" info)
            '(org-w3ctr-error "Duplicate code reference label: d"))
      ($n (t--pget info :html-coderef-cache))
      (let ((first (car (org-element-map tree 'example-block #'identity))))
        (t--pput info :ignore-list (list first))
        ($l (org-element-property :value (t--coderef-block "d" info))
            "y (ref:d)\n")))
    ;; Duplicate labels across blocks fail even without coderef links.
    ($e!l (org-export-string-as
           ($c "#+begin_example\nx (ref:dup)\n#+end_example\n\n"
               "#+begin_example\ny (ref:dup)\n#+end_example\n")
           'w3ctr t)
          '(org-w3ctr-error "Duplicate code reference label: dup at line 6 (first defined at line 2)"))
    ($e!l (org-export-string-as
           ($c "#+begin_src text\nx (ref:dup)\n#+end_src\n\n"
               "#+begin_src text\ny (ref:dup)\n#+end_src\n")
           'w3ctr t '(:html-fontify-method nil))
          '(org-w3ctr-error "Duplicate code reference label: dup at line 6 (first defined at line 2)"))))

(ert-deftest t--coderef-table-error-locations ()
  "Report definition lines even when an earlier link triggers indexing."
  (let ((org-coderef-label-format "(ref:%s)")
        (org-export-use-babel nil))
    (dolist (kind '("example" "src"))
      (let* ((open (concat "#+begin_" kind (if (equal kind "src") " text" "")))
             (end (concat "\n#+end_" kind "\n"))
             (prefix "See [[(other)]].\n\n#+name: first\n#+caption: C\n"))
        (dolist (case '((" -l \"bad\"\nx"
                         "Invalid code reference label format: \"bad\" at line 5")
                        ("\na\nb (ref:bad name)"
                         "Invalid code reference label: bad name at line 7")))
          ($e!l (org-export-string-as (concat prefix open (car case) end) 'w3ctr t)
                (list 'org-w3ctr-error (cadr case))))
        ($e!l (org-export-string-as
               (concat prefix open " -l \"((%s))\"\nx\ny ((dup))\nz ((dup))" end
                       "\n#+name: next\n" open "\na\nb (ref:dup)" end)
               'w3ctr t)
              '(org-w3ctr-error
                "Duplicate code reference label: dup at line 14 (first defined at line 7)"))))))

(ert-deftest t--coderef-table-footnotes ()
  "Index a code block in a footnote only when the note is referenced."
  (let ((link "See [[(line)]].\n")
        (main "#+name: main\n#+begin_example\nx (ref:line)\n#+end_example\n\n")
        (note "\n[fn:n] Details.\n\n#+name: sample\n#+begin_example\ny (ref:line)\n#+end_example")
        (org-coderef-label-format "(ref:%s)"))
    (let ((org-footnote-section "Footnotes"))
      ($e!l (org-export-string-as (concat link "* Footnotes\n" main) 'w3ctr t)
            '(org-w3ctr-error "No example or source block defines (ref:line) at line 1")))
    ($e!l (org-export-string-as (concat link note) 'w3ctr t)
          '(org-w3ctr-error "No example or source block defines (ref:line) at line 1"))
    (let ((html (org-export-string-as (concat main link note) 'w3ctr t)))
      ($s (string-search "href=\"#main\" class=\"coderef\"" html))
      ($n (string-search "id=\"sample\"" html)))
    (let ((html (org-export-string-as (concat "Note[fn:n]. " link note) 'w3ctr t)))
      ($s (string-search "href=\"#sample\" class=\"coderef\"" html))
      ($s (string-search "id=\"sample\"" html)))
    ($e!l (org-export-string-as (concat main "Note[fn:n]. " link note) 'w3ctr t)
          '(org-w3ctr-error
            "Duplicate code reference label: line at line 12 (first defined at line 3)"))))

;;;; Example Block

(defun t-test-numbered-line (html)
  "Return the expected wrapper around one numbered line of HTML."
  (concat "<span class=\"line\"><span class=\"line-content\">" html
          "</span></span>"))

(ert-deftest t--block-line-offset ()
  "Tests for `org-w3ctr--block-line-offset'."
  (dolist (header '("src text" "example"))
    (with-temp-buffer
      (insert "#+caption: Caption\n#+begin_" header " +n\nx\n#+end_"
              (car (split-string header)) "\n")
      (org-mode)
      (let* ((tree (org-element-parse-buffer))
             (block (org-element-map tree '(src-block example-block)
                      #'identity nil t))
             (err '(org-w3ctr-error
                    "Cannot locate +n block in parse tree at line 2")))
        ($l (t--block-line-offset block (list :parse-tree tree)) 0)
        ($e!l (t--block-line-offset block nil) err)
        ($e!l (t--block-line-offset
               block (list :parse-tree (org-element-parse-buffer))) err)
        (with-temp-buffer
          ($e!l (t--block-line-offset block nil)
                '(org-w3ctr-error "Cannot locate +n block in parse tree")))))))

(ert-deftest t-example-block ()
  "Tests for `org-w3ctr-example-block'."
  (let ((org-src-preserve-indentation nil)
        (org-coderef-label-format "(ref:%s)"))
    (t-check-element-values
     #'t-example-block
     `(("#+name: t\n#+begin_example\n#+end_example"
        ,($c "<div id=\"t\" class=\"example\">\n" "<pre></pre>\n</div>"))
       ("#+name: t\n#+begin_example\n1\n2\n3\n#+end_example"
        ,($c "<div id=\"t\" class=\"example\">\n"
             "<pre>\n1\n2\n3\n</pre>\n</div>"))
       ;; content is HTML-escaped via `org-w3ctr--encode-plain-text'
       ;; (quotes stay raw)
       ("#+begin_example\n<b>&\"x\"</b>\n#+end_example"
        ,($c "<div class=\"example\">\n<pre>\n"
             "&lt;b&gt;&amp;\"x\"&lt;/b&gt;\n</pre>\n</div>"))
       ("#+name: t\n#+attr__: [my-example]\n#+BEGIN_EXAMPLE\n123\n#+END_EXAMPLE"
        "<div id=\"t\" class=\"my-example\">\n<pre>\n123\n</pre>\n</div>")
       ("#+attr_html: :id t\n#+begin_example\n1\n#+end_example"
        "<div id=\"t\">\n<pre>\n1\n</pre>\n</div>")
       ("#+name: t\n#+attr__: [compact example]\n#+begin_example\n1\n#+end_example"
        ,($c "<div id=\"t\" class=\"compact example\">\n" "<pre>\n1\n</pre>\n</div>"))
       ("#+name: t\n#+attr_html: :id nil\n#+begin_example\n1\n#+end_example"
        "<div>\n<pre>\n1\n</pre>\n</div>")
       ("#+name: t\n#+begin_example\n 1\n 2\n 3\n#+end_example"
        ,($c "<div id=\"t\" class=\"example\">\n"
             "<pre>\n1\n2\n3\n</pre>\n</div>"))
       ("#+name:t\n#+begin_example\n\n\n\n#+end_example"
        ,($c "<div id=\"t\" class=\"example\">\n"
             "<pre>\n\n\n\n</pre>\n</div>"))
       ;; `:attr_html' is a user attribute too: no class="example"
       ("#+attr_html: :class foo\n#+begin_example\n1\n#+end_example"
        "<div class=\"foo\">\n<pre>\n1\n</pre>\n</div>")
       ;; an empty `#+attr__:' still counts as user control
       ("#+attr__:\n#+begin_example\n1\n#+end_example"
        "<div>\n<pre>\n1\n</pre>\n</div>")
       ;; an empty `#+attr_html:' line is user control too
       ("#+attr_html:\n#+begin_example\n1\n#+end_example"
        "<div>\n<pre>\n1\n</pre>\n</div>")
       ;; `#+attr__:' wins over `#+attr_html:'; they are not merged
       (,($c "#+attr__: [a]\n#+attr_html: :class b\n"
             "#+begin_example\n1\n#+end_example")
        "<div class=\"a\">\n<pre>\n1\n</pre>\n</div>")
       ;; `-n' wraps each line for CSS line numbers
       ("#+begin_example -n\na\nb\n#+end_example"
        ,($c "<div class=\"example\">\n<pre class=\"line-numbers\">\n"
             (t-test-numbered-line "a") "\n"
             (t-test-numbered-line "b") "\n</pre>\n</div>"))
       ;; `-i' preserves the indentation, as in a source block
       ("#+begin_example -i\n  a\n   b\n#+end_example"
        "<div class=\"example\">\n<pre>\n  a\n   b\n</pre>\n</div>")
       ;; code-reference labels are removed from the code, as in ox-html
       ("#+name: t\n#+begin_example\nfoo (ref:sc)\n#+end_example"
        ,($c "<div id=\"t\" class=\"example\">\n"
             "<pre>\nfoo\n</pre>\n</div>"))
       ;; label removal uses the block's own `-l' format
       ("#+name: t\n#+begin_example -l \"((%s))\"\nfoo ((sc))\n#+end_example"
        ,($c "<div id=\"t\" class=\"example\">\n"
             "<pre>\nfoo\n</pre>\n</div>"))
       ;; a non-blank caption becomes a bare span before the <pre>
       ("#+name: t\n#+caption: Cap\n#+begin_example\nx\n#+end_example"
        ,($c "<div id=\"t\" class=\"example\">\n"
             "<span>Cap</span>\n<pre>\nx\n</pre>\n</div>"))
       ;; caption markup is exported, not escaped
       ("#+caption: *Bold* and /italic/\n#+begin_example\nx\n#+end_example"
        ,($c "<div class=\"example\">\n"
             "<span><b>Bold</b> and <i>italic</i></span>\n"
             "<pre>\nx\n</pre>\n</div>"))
       ;; an empty or blank caption is dropped
       ("#+caption:\n#+begin_example\nx\n#+end_example"
        "<div class=\"example\">\n<pre>\nx\n</pre>\n</div>")
       ("#+caption:  \t\n#+begin_example\nx\n#+end_example"
        "<div class=\"example\">\n<pre>\nx\n</pre>\n</div>")
       ;; `:textarea' is not special here, just an ordinary attribute
       ("#+attr_html: :textarea x\n#+begin_example\n1\n#+end_example"
        "<div textarea=\"x\">\n<pre>\n1\n</pre>\n</div>"))
     t)
    ;; A synthetic element with nil `:value' falls back to "".
    ($l (t-example-block '(example-block nil) nil nil)
        "<div class=\"example\">\n<pre></pre>\n</div>")))

(ert-deftest t-example-block-coderef-id ()
  "An unnamed coderef example block gets an id, but no self-link."
  (let ((out (org-export-string-as
              "#+begin_example\nx (ref:sc)\n#+end_example" 'w3ctr t)))
    ($s (string-match-p "<div id=\"org[0-9a-f]+\" class=\"example\">"
                        out))
    ($n (string-match-p "self-link" out)))
  ;; Without a code reference there is no id.
  (let ((out (org-export-string-as "#+begin_example\nx\n#+end_example"
                                   'w3ctr t)))
    ($n (string-match-p "<div id=" out)))
  (let ((out (org-export-string-as
              "[[(sc)]]\n\n#+attr_html: :id demo\n#+begin_example\nx (ref:sc)\n#+end_example"
              'w3ctr t)))
    ($s (string-search "href=\"#demo\" class=\"coderef\"" out))
    ($s (string-search "<div id=\"demo\">\n<pre>" out))))

;;;; Source Block

(ert-deftest t--fontify-default-info ()
  "Tests for `org-w3ctr--fontify-default-info'."
  (let* ((info (t--fontify-default-info))
         (other (t--fontify-default-info))
         keys)
    ($s (plistp info))
    ;; Each call returns a fresh plist so callers can attach state safely.
    ($nq info other)
    (let ((p info))
      (while p
        (push (car p) keys)
        (setq p (cddr p))))
    ;; Exactly the back-end's `:html-fontify-' options.
    ($l (sort (mapcar #'symbol-name keys) #'string<)
        (sort (seq-filter
               (lambda (k) (string-prefix-p ":html-fontify-" k))
               (mapcar (lambda (o) (symbol-name (car o)))
                       (org-export-backend-options
                        (org-export-get-backend 'w3ctr))))
              #'string<))
    ($l (plist-get info :html-fontify-faces) t-fontify-faces))
  ;; Values are read when called.
  (let ((t-fontify-method nil))
    ($n (plist-get (t--fontify-default-info) :html-fontify-method))))

(ert-deftest t--fontify-code ()
  "Tests for `org-w3ctr--fontify-code'."
  (let ((t--fontify-last-state nil))
    ($l (t--fontify-code "" "emacs-lisp" (t-test-fontify-info) nil)
        '(plain . ""))
    ($l (t--fontify-code "x < y" "zig"
                         (t-test-fontify-info :html-fontify-method 'client)
                         nil)
        '(client . "x &lt; y"))
    ;; CRLF and CR line endings are normalized before tokenization so
    ;; no block leaves stray CR before </span>.
    (let* ((info (t-test-fontify-info))
           (crlf (t--fontify-code "// hi\r\nint x = 1;" "c" info nil nil))
           (crlf-n (t--fontify-code "a\r\nb\rc" "text" info nil t)))
      ($n (string-search "\r" (cdr crlf)))
      ($n (string-search "\r" (cdr crlf-n)))
      ($l (cdr crlf-n)
          ($c (t-test-numbered-line "a") "\n"
              (t-test-numbered-line "b") "\n"
              (t-test-numbered-line "c"))))))

(ert-deftest t-fontify-code ()
  "Tests for `org-w3ctr-fontify-code'."
  (let ((t--fontify-last-state nil)
        (t-fontify-faces (t-test-default-fontify-faces))
        (t-fontify-extra-faces nil))
    ;; Empty code or nil LANG escapes without touching `t--fontify-last-state'.
    ($l (t-fontify-code "" "emacs-lisp") "")
    ($l (t-fontify-code "(a < b)" nil) "(a &lt; b)")
    ($l (t-fontify-code "one\rtwo" nil) "one\ntwo")
    ($n t--fontify-last-state)
    (let ((outer (t-test-fontify-info :html-fontify-method 'plain))
          (inner (t-test-fontify-info :html-fontify-method 'plain)))
      (dolist (info (list outer inner outer))
        (ignore (t-fontify-code "x" "text" info)))
      ($q t--fontify-last-state (t--pget outer :html-fontify-state))
      ($l (gethash '(engine . plain) t--fontify-last-state) 2)
      ($l (gethash '(engine . plain) (t--pget inner :html-fontify-state)) 1))
    ;; Without INFO the options decide.
    (let ((out (t-fontify-code "(defun foo () 1)" "emacs-lisp")))
      ($s (string-match-p "tok-k" out))
      ($n (string-match-p "<code" out)))
    ;; Caller text properties on CODE do not leak into font-lock output.
    ($l (t-fontify-code
         (propertize "hello" 'face 'font-lock-comment-face) "text")
        "hello")
    (let ((t-fontify-method nil))
      ($l (t-fontify-code "(a < b)" "emacs-lisp") "(a &lt; b)"))
    ;; Options are checked up front even when there is nothing to fontify,
    ;; under the default `warn' policy (all option errors are covered in
    ;; `org-w3ctr--fontify-check-options').
    ($e!l (t-fontify-code "x" nil
                          (t-test-fontify-info :html-fontify-on-error 'loud))
          '(org-w3ctr-error "Unknown value for :html-fontify-on-error: loud"))
    ;; With INFO its `:html-fontify-method' decides, over the option.
    (let ((t-fontify-method nil))
      ($s (string-match-p
           "tok-k" (t-fontify-code "(defun foo () 1)" "emacs-lisp"
                                   (t-test-fontify-info
                                    :html-fontify-method 'font-lock)))))
    ($l (t-fontify-code "(a < b)" "emacs-lisp"
                        (t-test-fontify-info :html-fontify-method nil))
        "(a &lt; b)")
    ;; Adjacent runs of one class end up in one span: the comment
    ;; delimiter and the comment body, once both map to "c".
    ($l (t-fontify-code ";; x" "emacs-lisp" (t-test-fontify-info))
        "<span class=\"tok-cd\">;; </span><span class=\"tok-c\">x</span>")
    ($l (t-fontify-code ";; x" "emacs-lisp"
                        (t-test-fontify-info
                         :html-fontify-extra-faces
                         '((font-lock-comment-delimiter-face . "c"))))
        "<span class=\"tok-c\">;; x</span>")
    ;; Any other method fails loudly, even for code that needs no work.
    ($e!l (t-fontify-code "x" "emacs-lisp"
                          (t-test-fontify-info :html-fontify-method 'hljs))
          '(org-w3ctr-error "Unknown fontify method: hljs"))
    ($e!l (t-fontify-code "" nil (t-test-fontify-info :html-fontify-method t))
          '(org-w3ctr-error "Unknown fontify method: t"))
    ;; ELEMENT's :fontify header argument overrides INFO.
    (let ((el (t-get-element
               "#+begin_src emacs-lisp :fontify nil\n(defun f ())\n#+end_src"
               'src-block)))
      ($l (t-fontify-code "(defun f ())" "emacs-lisp" (t-test-fontify-info) el)
          "(defun f ())"))
    (let ((t-fontify-method 'bogus))
      ($e!l (t-fontify-code "x" "emacs-lisp")
            '(org-w3ctr-error "Unknown fontify method: bogus")))))

(ert-deftest t-src-block ()
  "Tests for `org-w3ctr-src-block'."
  (let ((t--fontify-last-state nil)
        (t-fontify-faces (t-test-default-fontify-faces))
        (t-fontify-extra-faces nil)
        (t-fontify-method 'font-lock)
        (t-fontify-unknown-language 'warn)
        (t-fontify-reuse-buffer nil)
        (org-src-preserve-indentation nil)
        (org-coderef-label-format "(ref:%s)"))
    (let ((out (org-export-string-as
                "#+begin_src emacs-lisp\n(defun foo () 1)\n#+end_src"
                'w3ctr t)))
      ($s (string-match-p
           "<div>\n<pre><code class=\"language-emacs-lisp\">" out))
      ($s (string-match-p "tok-k" out)))
    ;; Bare <code> without a language; empty and multi-line blocks.
    ($l (org-export-string-as "#+begin_src\n<x>\n#+end_src" 'w3ctr t)
        "<div>\n<pre><code>&lt;x&gt;</code></pre></div>\n<main>\n</main>\n")
    ($l (org-export-string-as "#+begin_src\n#+end_src" 'w3ctr t)
        "<div>\n<pre><code></code></pre></div>\n<main>\n</main>\n")
    ($l (org-export-string-as "#+begin_src emacs-lisp\n#+end_src" 'w3ctr t)
        ($c "<div>\n<pre><code class=\"language-emacs-lisp\"></code></pre>"
            "</div>\n<main>\n</main>\n"))
    ($l (org-export-string-as "#+begin_src text\na\nb\n#+end_src" 'w3ctr t
                              '(:html-fontify-method nil))
        ($c "<div>\n<pre><code class=\"language-text\">a\nb</code></pre>"
            "</div>\n<main>\n</main>\n"))
    ;; INFO reaches `org-w3ctr-fontify-code', coderef labels are stripped,
    ;; and LANG is HTML-escaped in the class attribute.
    ($s (string-match-p
         "<code class=\"language-emacs-lisp\">(defun foo () 1)</code>"
         (org-export-string-as
          "#+begin_src emacs-lisp\n(defun foo () 1)\n#+end_src"
          'w3ctr t '(:html-fontify-method nil))))
    ($s (string-match-p
         "<code class=\"language-text\">x</code>"
         (org-export-string-as
          "#+begin_src text\nx (ref:a)\n#+end_src"
          'w3ctr t '(:html-fontify-method nil))))
    ($s (string-match-p
         "<code class=\"language-a&quot;b&lt;c\">x</code>"
         (org-export-string-as
          "#+begin_src a\"b<c\nx\n#+end_src"
          'w3ctr t '(:html-fontify-method nil))))))

(ert-deftest t-src-block-attributes ()
  "Put the id, classes and caption on the source block's wrapper."
  (let ((t--fontify-last-state nil))
    (cl-flet ((render (prefix)
                (org-export-string-as
                 (concat prefix "#+begin_src text\nx\n#+end_src")
                 'w3ctr t '(:html-fontify-method nil))))
      ($s (string-search "<div id=\"nm\">\n<pre>" (render "#+name: nm\n")))
      ($s (string-search "<div>\n<pre>" (render "#+caption:   \n")))
      ;; Both attribute syntaxes replace the default class.  ATTR__ wins
      ;; when both are present.
      (dolist (attrs '("#+attr_html: :class foo\n"
                       "#+attr__: [foo]\n#+attr_html: :class bar\n"))
        ($s (string-search
             "<div id=\"nm\" class=\"foo\">\n<span><b>Bold</b></span>\n<pre>"
             (render (concat "#+name: nm\n#+caption: *Bold*\n" attrs)))))
      ($s (string-search "<div>\n<span>C</span>\n<pre>"
                         (render "#+caption: C\n#+attr_html: :id\n")))
      ($s (string-search "<div id=\"a&amp;b\">\n<span>C</span>\n<pre>"
                         (render "#+caption: C\n#+attr__: (id \"a&b\")\n")))
      ($e! (render "#+caption: C\n#+attr__: (id \"a b\")\n") 'org-w3ctr-error))))

(ert-deftest t-src-block-self-link ()
  "Link to the emitted wrapper id only when the source block requests it."
  (let ((t--fontify-last-state nil)
        (org-coderef-label-format "(ref:%s)"))
    (cl-flet ((render (input)
                (org-export-string-as input 'w3ctr t '(:html-fontify-method nil))))
      ($n (string-search "self-link"
                         (render "#+caption: C\n#+begin_src text\nx\n#+end_src")))
      ($s (string-search
           "<div id=\"named\" class=\"foo\">\n<a class=\"self-link\" href=\"#named\""
           (render ($c "#+name: named\n#+attr__: [foo]\n"
                       "#+begin_src text :self-link t\nx\n#+end_src"))))
      ;; The capture and backreference require the href to match the
      ;; generated id, for both sources of automatic block ids.
      (dolist (case '(("#+caption: C\n#+begin_src text :self-link t\nx\n#+end_src"
                       " class=\"example\"")
                      ("#+begin_src text :self-link t\nx (ref:one)\n#+end_src" "")))
        ($s (string-match-p
             (concat "<div id=\"\\(org[0-9a-f]+\\)\"" (regexp-quote (cadr case))
                     ">\n<a class=\"self-link\" href=\"#\\1\" "
                     "aria-label=\"source block\"></a>")
             (render (car case)))))
      ;; Duplicate `:self-link' parameters signal `org-w3ctr-error'.
      ($e!l (render ($c "#+name: nm\n"
                        "#+begin_src text :self-link nil :self-link bogus\n"
                        "x\n#+end_src"))
            '(org-w3ctr-error "Duplicate :self-link parameter at line 2"))
      ;; The explicit id overrides the name.  The literal percent in it
      ;; must survive URL decoding, regardless of the block's class.
      (dolist (attrs '("#+attr_html: :id x%41 :class foo\n"
                       "#+caption: C\n#+attr__: (id \"x%41\") [foo]\n"))
        (let ((html (render
                     ($c "#+name: nm\n" attrs
                         "#+begin_src text :fontify nil :self-link t\nx\n#+end_src"))))
          ($s (string-search "<div id=\"x%41\" class=\"foo\">" html))
          ($s (string-search "<a class=\"self-link\" href=\"#x%2541\"" html)))))))

(ert-deftest t-src-block-options ()
  "Per-file OPTIONS, block `:fontify' overrides, and unknown-language policy."
  (let ((t--fontify-last-state nil)
        (t-fontify-faces (t-test-default-fontify-faces))
        (t-fontify-extra-faces nil)
        (t-fontify-method 'font-lock)
        (t-fontify-unknown-language 'warn)
        (t-fontify-reuse-buffer nil)
        (src "#+begin_src emacs-lisp\n(defun foo () 1)\n#+end_src"))
    ;; Per-file `#+OPTIONS: fontify:...' reaches the transcoder through INFO.
    ($s (string-match-p "tok-k" (org-export-string-as src 'w3ctr t)))
    ($n (string-match-p
         "tok-k" (org-export-string-as ($c "#+OPTIONS: fontify:nil\n" src)
                                       'w3ctr t)))
    ($e!l (org-export-string-as ($c "#+OPTIONS: fontify:bogus\n" src)
                                'w3ctr t)
          '(org-w3ctr-error "Unknown fontify method: bogus"))
    ;; Block-level `:fontify' wins over file-level method and reports line.
    ($n (string-match-p
         "tok-" (org-export-string-as
                 "#+begin_src emacs-lisp :fontify nil\n(defun f ())\n#+end_src"
                 'w3ctr t)))
    ($e!l (org-export-string-as
           "\n#+begin_src emacs-lisp :fontify bogus\n(defun f ())\n#+end_src"
           'w3ctr t)
          '(org-w3ctr-error "Unknown fontify method: bogus at line 2"))
    ;; The unknown-language policy through a real export.
    ($e!l (org-export-string-as "#+begin_src nosuchlang\nx\n#+end_src" 'w3ctr t
                                '(:html-fontify-unknown-language error))
          '(org-w3ctr-error
            "No fontify engine handles the nosuchlang code at line 1"))
    (let ((warnings nil))
      (cl-letf (((symbol-function 'display-warning)
                 (lambda (type msg &rest _)
                   ($q type 'ox-w3ctr)
                   (push msg warnings))))
        ($l (org-export-string-as
             "#+begin_src nosuchlang\n<x>\n#+end_src" 'w3ctr t
             '(:html-fontify-unknown-language warn))
            ($c "<div>\n<pre><code class=\"language-nosuchlang\">"
                "&lt;x&gt;</code></pre></div>\n<main>\n</main>\n")))
      ($l warnings
          '("No fontify engine handles the nosuchlang code at line 1")))))

(ert-deftest t-src-block-coderef-id ()
  "A source block that defines a code reference always gets an id."
  (let ((t--fontify-last-state nil)
        (t-fontify-method 'font-lock)
        (t-fontify-unknown-language 'warn)
        (t-fontify-reuse-buffer nil)
        (org-coderef-label-format "(ref:%s)"))
    (let ((out (org-export-string-as
                "#+begin_src text\nx (ref:sc)\n#+end_src" 'w3ctr t)))
      ($s (string-match-p "<div id=\"org[0-9a-f]+\">" out)))
    ;; Without a code reference there is no id.
    (let ((out (org-export-string-as "#+begin_src text\nx\n#+end_src"
                                     'w3ctr t)))
      ($n (string-match-p "<div id=" out)))))

(ert-deftest t-src-block-line-numbers ()
  "Source blocks support `-n', `-n N', and `+n' line numbers."
  (let ((t--fontify-last-state nil)
        (t-fontify-faces (t-test-default-fontify-faces))
        (t-fontify-extra-faces nil)
        (t-fontify-method 'font-lock)
        (t-fontify-unknown-language 'warn)
        (t-fontify-reuse-buffer nil))
    ;; `-n' wraps each highlighted line in `<span class="line">'.
    (let ((out (org-export-string-as
                "#+begin_src emacs-lisp -n\n(defun f ()\n  1)\n#+end_src"
                'w3ctr t)))
      ($s (string-match-p "<code class=\"language-emacs-lisp line-numbers\">"
                          out))
      ($s (string-match-p "<span class=\"line-content\">(<span class=\"tok-k\">defun"
                          out))
      ($s (string-match-p ($c "\n" (t-test-numbered-line "  1)") "</code>") out)))
    ;; Synthetic language-less block with `:number-lines' gets class="line-numbers".
    ($s (string-match-p
         ($c "<code class=\"line-numbers\">" (t-test-numbered-line "a") "</code>")
         (t-src-block '(src-block (:language nil :number-lines (new . 0)
                                             :value "a\n"))
                      nil (t-test-fontify-info))))
    ;; `client' engine rejects line numbers loudly with location context
    ;; and without mutating client language or report state.
    (let ((t-fontify-method 'client)
          (info (t-test-fontify-info :html-fontify-method 'client)))
      ($e!l (org-export-string-as
             "\n#+begin_src python -n\nx = 1\n#+end_src" 'w3ctr t)
            (list 'org-w3ctr-error
                  ($c "Line numbers are not supported with the `client' "
                      "fontify engine for the python code at line 2")))
      ($n (gethash '(engine . client) t--fontify-last-state))
      ($e!l (t--fontify-code "x = 1" "python" info nil t)
            (list 'org-w3ctr-error
                  ($c "Line numbers are not supported with the `client' "
                      "fontify engine for the python code")))
      ($n (t--pget info :html-client-fontify-langs))
      ($n (gethash '(engine . client) (t--fontify-state info))))
    ;; Fallback chains to `client' reject numbered blocks cleanly too.
    (let ((info (t-test-fontify-info
                 :html-fontify-method '(font-lock client))))
      ($e!l (t--fontify-code "x = 1" "nosuchlang" info nil t)
            (list 'org-w3ctr-error
                  ($c "Line numbers are not supported with the `client' "
                      "fontify engine for the nosuchlang code")))
      ($n (t--pget info :html-client-fontify-langs))
      ($n (gethash '(engine . client) (t--fontify-state info))))))

(ert-deftest t-src-block-line-numbers-continuation ()
  "Continue numbering across source and example blocks, including from zero."
  (let ((org-export-use-babel nil)
        (t--fontify-last-state nil))
    (let ((doc ($c "#+begin_src text -n 0\na\nb\n#+end_src\n\n"
                   "#+begin_example +n\nc\n#+end_example\n\n"
                   "#+begin_example -n 10\nd\ne\n#+end_example\n\n"
                   "#+begin_example +n\nf\n#+end_example\n\n"
                   "#+begin_src text +n\ng\n#+end_src\n\n"
                   "#+begin_src text +n\nh\n#+end_src")))
      (with-temp-buffer
        (insert (org-export-string-as doc 'w3ctr t '(:html-fontify-method nil)))
        (goto-char (point-min))
        (let (offsets)
          (while (re-search-forward
                  (rx "<" (group (or "code" "pre")) " class=\"" (? "language-text ")
                      "line-numbers\" style=\"counter-reset: line "
                      (group (? "-") (+ digit)) "\">")
                  nil t)
            (push (cons (match-string 1) (string-to-number (match-string 2)))
                  offsets))
          ($l (nreverse offsets)
              '(("code" . -1) ("pre" . 1) ("pre" . 9)
                ("pre" . 11) ("code" . 12) ("code" . 13))))))
    ;; Empty numbered blocks add zero lines to a following `+n'.
    (let ((out (org-export-string-as
                ($c "#+begin_example -n\n#+end_example\n\n"
                    "#+begin_example +n\na\n#+end_example\n")
                'w3ctr t)))
      ($s (string-search "<pre class=\"line-numbers\"></pre>" out))
      ($s (string-search
           "<pre class=\"line-numbers\">\n<span class=\"line\">" out))
      ($n (string-search "counter-reset" out)))))

(ert-deftest t-src-block-line-numbers-raw-endings ()
  "Preserve code references, physical lines and offsets across line endings."
  (let* ((org-export-use-babel nil)
         (t--fontify-last-state nil)
         (org-coderef-label-format "(ref:%s)")
         (doc (concat "#+name: src\n#+begin_src text -n\na\n(ref:s)\n#+end_src\n\n"
                      "#+name: ex\n#+begin_example +n\nb (ref:e)\nc\n#+end_example\n\n"
                      "#+begin_src text +n\nd\n#+end_src\n\n"
                      "#+begin_example\ne\nf\n#+end_example\n\n"
                      "[[(s)]] and [[(e)]]\n"))
         (opts '(:html-fontify-method nil))
         (expected (org-export-string-as doc 'w3ctr t opts)))
    ($s (string-search "counter-reset: line 2" expected))
    ($s (string-search "counter-reset: line 4" expected))
    (dolist (eol '("\r\n" "\r"))
      (let ((org-export-filter-parse-tree-functions
             (list (lambda (tree _backend _info)
                     (org-element-map tree '(src-block example-block)
                       (lambda (block)
                         (org-element-put-property
                          block :value (string-replace
                                        "\n" eol (org-element-property :value block)))))
                     tree))))
        ($l (org-export-string-as doc 'w3ctr t opts) expected)))))

(ert-deftest t-src-block-line-numbers-empty-line ()
  "Both numbered block types count a blank or label-only line."
  (let ((org-export-use-babel nil)
        (org-coderef-label-format "(ref:%s)")
        (t--fontify-last-state nil))
    (dolist (value '("" "\n" "(ref:only)\n"))
      (let* ((line (unless (string-empty-p value) (t-test-numbered-line "")))
             (opts '(:html-fontify-method nil))
             (src (concat "#+begin_src text -n\n" value "#+end_src"))
             (example (concat "#+begin_example -n\n" value "#+end_example")))
        ($s (string-search
             (concat "<code class=\"language-text line-numbers\">" line "</code>")
             (org-export-string-as src 'w3ctr t opts)))
        ($s (string-search
             (concat "<pre class=\"line-numbers\">"
                     (when line (concat "\n" line "\n")) "</pre>")
             (org-export-string-as example 'w3ctr t opts)))))))

(ert-deftest t-inline-src-block ()
  "Tests for `org-w3ctr-inline-src-block'."
  (let ((t--fontify-last-state nil)
        (t-fontify-faces (t-test-default-fontify-faces))
        (t-fontify-extra-faces nil)
        (t-fontify-method 'font-lock)
        (t-fontify-unknown-language 'warn)
        (t-fontify-reuse-buffer nil)
        (org-export-use-babel nil))
    (let ((out (org-export-string-as
                "src_emacs-lisp{(setq a \"b\")}" 'w3ctr t)))
      ($s (string-match-p "<code class=\"language-emacs-lisp\">" out))
      ($s (string-match-p "tok-s" out))
      ;; Single wrapper: no nested <code>.
      ($n (string-match-p "language-[^\"]*\"><code" out)))
    ;; The per-file option applies to inline code too.
    ($n (string-match-p
         "tok-" (org-export-string-as
                 "#+OPTIONS: fontify:nil\nsrc_emacs-lisp{(setq a \"b\")}"
                 'w3ctr t)))
    ;; And so does a per-object :fontify header argument.
    ($n (string-match-p
         "tok-" (org-export-string-as
                 "src_emacs-lisp[:fontify nil]{(setq a \"b\")}" 'w3ctr t)))
    ;; Body positions identify source lines.  Title positions are relative
    ;; to the metadata parser's buffer and must not produce a line number.
    (let ((src "src_emacs-lisp[:fontify bogus]{x}"))
      ($e!l (org-export-string-as (concat "\n\n\n\n#+TITLE: T " src "\n\nBody.")
                                  'w3ctr)
            '(org-w3ctr-error "Unknown fontify method: bogus"))
      ($e!l (org-export-string-as (concat "#+TITLE: T\n\n\n\n\n\nBody " src)
                                  'w3ctr)
            '(org-w3ctr-error "Unknown fontify method: bogus at line 7")))
    ;; An empty body, or a missing `:value', gives an empty <code>.
    ($s (string-match-p
         "<code class=\"language-emacs-lisp\"></code>"
         (org-export-string-as "src_emacs-lisp{}" 'w3ctr t)))
    ($l (t-inline-src-block '(inline-src-block (:language "text")) nil
                            (t-test-fontify-info))
        "<code class=\"language-text\"></code>")
    ;; A synthetic object with nil `:language' omits the class attribute.
    ($l (t-inline-src-block '(inline-src-block (:value "<x>")) nil
                            (t-test-fontify-info))
        "<code>&lt;x&gt;</code>")
    ;; LANG is escaped: it comes from the inline header.
    (let ((out (org-export-string-as
                "src_\"><img/src=x>{y}" 'w3ctr t
                '(:html-fontify-unknown-language plain))))
      ($s (string-match-p "language-&quot;&gt;&lt;img/src=x&gt;" out))
      ($n (string-match-p "<img" out)))
    ;; Client engine marks inline <code> and triggers <head> injection.
    (let* ((opts
            (list :html-include-fixup-js nil
                  :html-head-include-style nil
                  :html-fontify-client-config "<!-- INLINE-CLIENT -->\n"))
           (doc (org-export-string-as
                 "src_unknown-lang-xyz[:fontify client]{x = 1}"
                 'w3ctr nil opts)))
      ($s (string-search
           ($c "<code class=\"language-unknown-lang-xyz\" "
               "data-fontify=\"client\">x = 1</code>")
           doc))
      ($s (string-search "<!-- INLINE-CLIENT -->" doc)))))

;;; Objects

;;;; Entity

(ert-deftest t-entity ()
  "Tests for `org-w3ctr-entity'."
  ($l (t-entity '(entity nil) nil nil) "")
  (t-check-element-values
   #'t-entity
   '(("\\alpha \\beta \\eta \\gamma \\epsilon"
      "&epsilon;" "&gamma;" "&eta;" "&beta;" "&alpha;")
     ("\\AA" "&Aring;")
     ("\\real \\image \\imath \\jmath"
      "&jmath;" "&imath;" "&image;" "&real;")
     ("\\quot \\acute \\bdquo \\raquo"
      "&raquo;" "&bdquo;" "&acute;" "&quot;")
     ;; `\**' is not a valid Org entity, so only five entities are matched.
     ("\\Dagger \\ddag \\** \\dollar \\copy \\reg"
      "&reg;" "&copy;" "$" "&Dagger;" "&Dagger;")
     ("\\frac12 \\frac14 \\frac34 \\radic \\prop \\sim"
      "&sim;" "&prop;" "&radic;" "&frac34;" "&frac14;" "&frac12;"))))

;;;; Line Break

(ert-deftest t-line-break ()
  "Tests for `org-w3ctr-line-break'."
  ($l (t-line-break nil nil nil) "<br>\n")
  (t-check-element-values
   #'t-line-break
   '(("a \\\\\nb" "<br>\n"))))

;;;; Target

(ert-deftest t-target ()
  "Tests for `org-w3ctr-target'."
  ;; Real export through `org-w3ctr--reference': identifier targets keep
  ;; their name, others fall back to a generated reference in INFO.
  (t-check-element-values
   #'t-target
   '(("<<th1>> <<th2>>"
      "<span id=\"th2\"></span>"
      "<span id=\"th1\"></span>")))
  (let ((out (org-export-string-as "<<1bad>> [[1bad][go]]" 'w3ctr t)))
    ($s (string-match
         "<span id=\"\\(org[0-9a-f]+\\)\"></span> <a href=\"#\\1\">"
         out)))
  ;; Direct call: forwards TARGET and INFO to `org-w3ctr--reference',
  ;; and escapes the id for an HTML attribute.
  (let ((seen nil))
    (cl-letf (((symbol-function 't--reference)
               (lambda (d i &optional n)
                 (setq seen (list d i n))
                 "a\"&b")))
      ($l (t-target 'tgt nil '(:k v)) "<span id=\"a&quot;&amp;b\"></span>")
      ($l seen '(tgt (:k v) nil)))))

;;;; Radio Target

(ert-deftest t-radio-target ()
  "Tests for `org-w3ctr-radio-target'."
  ;; Real export through `org-w3ctr--reference', including formatted
  ;; and pruned target text.
  (t-check-element-values
   #'t-radio-target
   '(("<<<th1>>> <<<th2>>>"
      "<span id=\"orgfa36fb96\">th2</span>"
      "<span id=\"orgf0018e18\">th1</span>")))
  (let ((out (org-export-string-as "<<<*th1*>>> *th1*" 'w3ctr t)))
    ($s (string-match
         ($c "<span id=\"\\(org[0-9a-f]+\\)\"><b>th1</b></span> "
             "<a href=\"#\\1\"><b>th1</b></a>")
         out)))
  (let ((out (org-export-string-as "<<<$x$>>>" 'w3ctr t '(:with-latex nil))))
    ($s (string-match-p "<span id=\"org[0-9a-f]+\"></span>" out)))
  ;; Direct call: forwards RADIO-TARGET and INFO to `org-w3ctr--reference',
  ;; and escapes the id for an HTML attribute.
  (let ((seen nil))
    (cl-letf (((symbol-function 't--reference)
               (lambda (d i &optional n)
                 (setq seen (list d i n))
                 "a\"&b")))
      ($l (t-radio-target 'rt "hello" '(:k v))
          "<span id=\"a&quot;&amp;b\">hello</span>")
      ($l (t-radio-target 'rt nil '(:k v))
          "<span id=\"a&quot;&amp;b\"></span>")
      ($l seen '(rt (:k v) nil)))))

;;;; Statistics Cookie

(ert-deftest t-statistics-cookie ()
  "Tests for `org-w3ctr-statistics-cookie'."
  ($l (t-statistics-cookie '(statistics-cookie (:value "")) nil nil)
      "<code></code>")
  ($l (t-statistics-cookie '(statistics-cookie (:value "[1/2]")) nil nil)
      "<code>[1/2]</code>")
  ($l (t-statistics-cookie '(statistics-cookie nil) nil nil)
      "<code></code>")
  (t-check-element-values
   #'t-statistics-cookie
   '(("- hello [/]" "<code>[/]</code>")
     ("- hello [0/1]\n  - [ ] hello" "<code>[0/1]</code>")
     ("- hello [33%]\n  - [X] hello" "<code>[33%]</code>")
     ("- hello :: abc [0/1]\n  - [ ] this is what"
      "<code>[0/1]</code>")
     ("1. hello [50%]\n   1. [ ] hello1\n   2. [X] hello2"
      "<code>[50%]</code>"))))

;;;; Subscript

(ert-deftest t-subscript ()
  "Tests for `org-w3ctr-subscript'."
  ($l (t-subscript nil "123" nil) "<sub>123</sub>")
  ($l (t-subscript nil "" nil) "<sub></sub>")
  ($l (t-subscript nil nil nil) "<sub></sub>")
  (t-check-element-values
   #'t-subscript
   '(("1_2" "<sub>2</sub>")
     ("x86_64" "<sub>64</sub>")
     ("f_{1}" "<sub>1</sub>")
     ("a_{}" "<sub></sub>")))
  ;; Pruned content arrives as nil, not "".
  (t-check-element-values
   #'t-subscript
   '(("a_{$x$}" "<sub></sub>"))
   t '(:with-latex nil)))

;;;; Superscript

(ert-deftest t-superscript ()
  "Tests for `org-w3ctr-superscript'."
  ($l (t-superscript nil "123" nil) "<sup>123</sup>")
  ($l (t-superscript nil "" nil) "<sup></sup>")
  ($l (t-superscript nil nil nil) "<sup></sup>")
  (t-check-element-values
   #'t-superscript
   '(("1^2" "<sup>2</sup>")
     ("x86^64" "<sup>64</sup>")
     ("f^{1}" "<sup>1</sup>")
     ("a^{}" "<sup></sup>")))
  ;; Pruned content arrives as nil, not "".
  (t-check-element-values
   #'t-superscript
   '(("a^{$x$}" "<sup></sup>"))
   t '(:with-latex nil)))

;;;; Markup texts

(ert-deftest t--wrap-markup ()
  "Tests for `org-w3ctr--wrap-markup'."
  (let ((info '(:html-text-markup-alist
                ((bold . ("<strong>" . "</strong>"))
                 (italic . ("" . "!"))
                 (code . nil)))))
    ($l (t--wrap-markup 'bold "<i>a</i>" info) "<strong><i>a</i></strong>")
    ($l (t--wrap-markup 'italic "x" info) "x!")
    ($l (t--wrap-markup 'code "x" info) "x")
    ($l (t--wrap-markup 'underline "x" info) "x"))
  ($l (t--wrap-markup 'bold "50%" nil) "50%")
  ($e!l (t--wrap-markup 'bold "x" '(:html-text-markup-alist "bad"))
        '(org-w3ctr-error
          "Invalid :html-text-markup-alist (expected a list): \"bad\""))
  ($e! (t--wrap-markup 'bold "x" '(:html-text-markup-alist
                                   ((bold . ("<b>" . "</b>")) . tail)))
       'org-w3ctr-error))

(ert-deftest t--wrap-markup-literal ()
  "Insert each wrapper literally and escape code and verbatim exactly once."
  (let ((info '(:html-text-markup-alist
                ((bold . ("<b data-width=\"50%\">" . "%s</b>"))
                 (italic . ("<i>" . "</i>"))
                 (code . ("<kbd>" . "</kbd>"))
                 (verbatim . nil)))))
    ($s (string-search
         ($c "<b data-width=\"50%\">a <i>b</i> &amp; c%s</b> "
             "<kbd>%s &lt;&amp;&gt;</kbd> %d &lt;&amp;&gt;")
         (org-export-string-as "*a /b/ & c* ~%s <&>~ =%d <&>=" 'w3ctr t info)))))

(ert-deftest t--wrap-markup-invalid ()
  "Reject legacy format strings and malformed pairs for every markup type."
  (dolist (name '(bold italic underline verbatim code strike-through))
    (let ((fun (intern (concat "org-w3ctr-" (symbol-name name)))))
      (dolist (bad '("<b>%s</b>" "" 42 ("[" "]") ("[" . nil) (nil . "]")
                     (1 . "]") ("[" . 2)))
        (let* ((info (list :html-text-markup-alist (list (cons name bad))))
               (node (list name '(:value "text")))
               (err ($e! (funcall fun node "text" info) 'org-w3ctr-error)))
          ($s (string-search ":html-text-markup-alist" (cadr err)))
          ($s (string-search (symbol-name name) (cadr err)))
          ($s (string-search (prin1-to-string bad) (cadr err))))))))

(ert-deftest t-bold ()
  "Tests for `org-w3ctr-bold'."
  (t-check-element-values
   #'t-bold
   '(("*abc*" "<b>abc</b>")
     ("**abc**"
      "<b><b>abc</b></b>"
      "<b>abc</b>")
     ("**" . nil)
     ("***" "<b>*</b>")
     ("****" "<b>**</b>")
     ("*****"
      "<b><b>*</b></b>"
      "<b>*</b>")
     ("*\\star\\star\\star*" "<b>***</b>")
     ("*hello world this world*"
      "<b>hello world this world</b>")
     ("*hello\nworld*" "<b>hello\nworld</b>")))
  ;; Empty contents when child transcodes to nil (e.g. tex:nil).
  (t-check-element-values
   #'t-bold
   '(("*$x$*" "<b></b>"))
   nil '(:with-latex nil))
  ;; Direct nil contents and a custom wrapper.
  ($l (t-bold nil nil '(:html-text-markup-alist ((bold . ("<b>" . "</b>")))))
      "<b></b>")
  ($l (t-bold nil "x" '(:html-text-markup-alist
                        ((bold . ("<strong>" . "</strong>")))))
      "<strong>x</strong>")
  ($l (t-bold nil "x" '(:html-text-markup-alist nil)) "x"))

(ert-deftest t-italic ()
  "Tests for `org-w3ctr-italic'."
  (t-check-element-values
   #'t-italic
   '(("/abc/" "<i>abc</i>")
     ("//abc//"
      "<i><i>abc</i></i>" "<i>abc</i>")
     ("//" . nil)
     ("///" "<i>/</i>")
     ("////" "<i>//</i>")
     ("/////"
      "<i><i>/</i></i>" "<i>/</i>")
     ("/\\slash\\slash\\slash/" "<i>///</i>")
     ("/hello world this world/"
      "<i>hello world this world</i>")
     ("/hello\nworld/" "<i>hello\nworld</i>")))
  (t-check-element-values
   #'t-italic
   '(("/$x$/" "<i></i>"))
   nil '(:with-latex nil))
  ($l (t-italic nil nil '(:html-text-markup-alist ((italic . ("<i>" . "</i>")))))
      "<i></i>")
  ($l (t-italic nil "x" '(:html-text-markup-alist
                          ((italic . ("<em>" . "</em>")))))
      "<em>x</em>")
  ($l (t-italic nil "x" '(:html-text-markup-alist nil)) "x"))

(ert-deftest t-underline ()
  "Tests for `org-w3ctr-underline'."
  (t-check-element-values
   #'t-underline
   '(("_abc_" "<u>abc</u>")
     ("__abc__"
      "<u><u>abc</u></u>"
      "<u>abc</u>")
     ("__" . nil)
     ("___" "<u>_</u>")
     ("____" "<u>__</u>")
     ("_____"
      "<u><u>_</u></u>"
      "<u>_</u>")
     ("_\\under\\under\\under_"
      "<u>___</u>")
     ("_hello world this world_"
      "<u>hello world this world</u>")
     ("_hello\nworld_"
      "<u>hello\nworld</u>")))
  (t-check-element-values
   #'t-underline
   '(("_$x$_" "<u></u>"))
   nil '(:with-latex nil))
  ($l (t-underline nil nil '(:html-text-markup-alist
                             ((underline . ("<u>" . "</u>")))))
      "<u></u>")
  ($l (t-underline nil "x" '(:html-text-markup-alist
                             ((underline . ("<span class=\"u\">" . "</span>")))))
      "<span class=\"u\">x</span>")
  ($l (t-underline nil "x" '(:html-text-markup-alist nil)) "x"))

(ert-deftest t-verbatim ()
  "Tests for `org-w3ctr-verbatim'."
  (t-check-element-values
   #'t-verbatim
   '(("=abc=" "<code>abc</code>")
     ("==abc==" "<code>=abc=</code>")
     ("==" . nil)
     ("===" "<code>=</code>")
     ("====" "<code>==</code>")
     ("=====" "<code>===</code>")
     ("=\\slash\\slash\\slash="
      "<code>\\slash\\slash\\slash</code>")
     ("=hello world this world="
      "<code>hello world this world</code>")
     ("=hello\nworld=" "<code>hello\nworld</code>")
     ("=a < b & c > d="
      "<code>a &lt; b &amp; c &gt; d</code>")))
  ;; Missing :value defaults to "".
  ($l (t-verbatim '(verbatim nil) nil
                  '(:html-text-markup-alist ((verbatim . ("<code>" . "</code>")))))
      "<code></code>")
  ($l (t-verbatim '(verbatim (:value "a<b")) nil
                  '(:html-text-markup-alist ((verbatim . ("<kbd>" . "</kbd>")))))
      "<kbd>a&lt;b</kbd>")
  ($l (t-verbatim '(verbatim (:value "x")) nil '(:html-text-markup-alist nil))
      "x"))

(ert-deftest t-code ()
  "Tests for `org-w3ctr-code'."
  (t-check-element-values
   #'t-code
   '(("~abc~" "<code>abc</code>")
     ("~~abc~~" "<code>~abc~</code>")
     ("~~" . nil)
     ("~~~" "<code>~</code>")
     ("~~~~" "<code>~~</code>")
     ("~~~~~" "<code>~~~</code>")
     ("~\\slash\\slash\\slash~"
      "<code>\\slash\\slash\\slash</code>")
     ("~hello world this world~"
      "<code>hello world this world</code>")
     ("~hello\nworld~" "<code>hello\nworld</code>")
     ("~a < b & c > d~"
      "<code>a &lt; b &amp; c &gt; d</code>")))
  ;; Missing :value defaults to "".
  ($l (t-code '(code nil) nil
              '(:html-text-markup-alist ((code . ("<code>" . "</code>")))))
      "<code></code>")
  ($l (t-code '(code (:value "a<b")) nil
              '(:html-text-markup-alist ((code . ("<samp>" . "</samp>")))))
      "<samp>a&lt;b</samp>")
  ($l (t-code '(code (:value "x")) nil '(:html-text-markup-alist nil))
      "x"))

(ert-deftest t-strike-through ()
  "Tests for `org-w3ctr-strike-through'."
  (t-check-element-values
   #'t-strike-through
   '(("+abc+" "<s>abc</s>")
     ("++abc++"
      "<s><s>abc</s></s>"
      "<s>abc</s>")
     ("++" . nil)
     ("+++" "<s>+</s>")
     ("++++" "<s>++</s>")
     ("+++++"
      "<s><s>+</s></s>"
      "<s>+</s>")
     ("+\\plus\\plus\\plus+" "<s>+++</s>")
     ("+hello world this world+"
      "<s>hello world this world</s>")
     ("+hello\nworld+" "<s>hello\nworld</s>")))
  (t-check-element-values
   #'t-strike-through
   '(("+$x$+" "<s></s>"))
   nil '(:with-latex nil))
  ($l (t-strike-through nil nil
                        '(:html-text-markup-alist
                          ((strike-through . ("<s>" . "</s>")))))
      "<s></s>")
  ($l (t-strike-through nil "x"
                        '(:html-text-markup-alist
                          ((strike-through . ("<del>" . "</del>")))))
      "<del>x</del>")
  ($l (t-strike-through nil "x" '(:html-text-markup-alist nil)) "x"))

;;;; Plain Text

(ert-deftest t--convert-special-strings ()
  "Tests for `org-w3ctr--convert-special-strings'."
  (dolist (a '(("hello..." . "hello&#x2026;")
               ("......" . "&#x2026;&#x2026;")
               ("\\-" . "&#x00ad;")
               ("\\\\-" . "\\&#x00ad;")
               ("---abc" . "&#x2014;abc")
               ("--abc" . "&#x2013;abc")
               ("a--b--c" . "a&#x2013;b&#x2013;c")
               ("a---b" . "a&#x2014;b")
               ("----a" . "-&#x2014;a")
               ("----" . "----")
               ("foo --" . "foo --")
               ("foo ---" . "foo ---")))
    ($l (t--convert-special-strings (car a)) (cdr a))))

(ert-deftest t-plain-text ()
  "Tests for `org-w3ctr-plain-text'."
  ($l (t-plain-text "a < b & c > d" '())
      "a &lt; b &amp; c &gt; d")
  ($l (t-plain-text "a -- b" '(:with-special-strings nil))
      "a -- b")
  ($l (t-plain-text "a -- b" '(:with-special-strings t))
      "a &#x2013; b")
  ($l (t-plain-text "line1\nline2" '(:preserve-breaks nil))
      "line1\nline2")
  ($l (t-plain-text "line1\\\\\nline2" '(:preserve-breaks nil))
      "line1\\\\\nline2")
  ($l (t-plain-text "line1\nline2" '(:preserve-breaks t))
      "line1<br>\nline2")
  ($l (t-plain-text "line1  \t\nline2" '(:preserve-breaks t))
      "line1<br>\nline2")
  ($l (t-plain-text "line1\\\\\nline2" '(:preserve-breaks t))
      "line1<br>\nline2")
  ($l (t-plain-text "line1\\\\  \t\nline2" '(:preserve-breaks t))
      "line1<br>\nline2")
  (cl-letf (((symbol-function 'org-export-activate-smart-quotes)
             (lambda (&rest _) (ert-fail "Unexpected smart quote lookup"))))
    ($l (t-plain-text "a & b" '(:with-smart-quotes t)) "a &amp; b"))
  (let ((html (org-export-string-as "\"one *two* three\"" 'w3ctr t
                                    '(:with-smart-quotes t :language "en"))))
    ($s (string-search "<p>&ldquo;one <b>two</b> three&rdquo;</p>" html)))
  ;; Smart quotes require the full export environment for language and
  ;; parse-tree context; test via `org-w3ctr-check-element-values'.
  (t-check-element-values
   #'t-plain-text
   '(("\"hello\" 'world'" "&ldquo;hello&rdquo; &rsquo;world&rsquo;")
     ("\"a < b & c > d\"" "&ldquo;a &lt; b &amp; c &gt; d&rdquo;"))
   nil '(:with-smart-quotes t :language "en"))
  (t-check-element-values
   #'t-plain-text
   '(("\"hello\"" "\"hello\""))
   nil '(:with-smart-quotes nil :language "en"))
  ;; Combined options in a real export.
  (t-check-element-values
   #'t-plain-text
   '(("\"a < b\" -- c\nd" "&ldquo;a &lt; b&rdquo; &#x2013; c<br>\nd"))
   nil
   '( :with-smart-quotes t
      :with-special-strings t
      :preserve-breaks t
      :language "en")))

;;;; Timestamp

(ert-deftest t--timezone-to-offset ()
  "Tests for `org-w3ctr--timezone-to-offset'."
  ($it t--timezone-to-offset
    ($l (it "local") 'local)
    ($l (it "LoCaL") 'local)
    ($l (it "UTC") 0)
    ($l (it "GMT") 0)
    ($l (it "utc") 0)
    ($l (it "UTC+8") (* 8 3600))
    ($l (it "utc+8") (* 8 3600))
    ($l (it "  UTC+8  ") (* 8 3600))
    ($l (it "UTC+08") 28800)
    ($l (it "UTC+13") (* 13 3600))
    ($l (it "UTC+14") (* 14 3600))
    ($l (it "UTC-12") (* -12 3600))
    ($l (it "GMT-5") (* -5 3600))
    ($l (it "gmt-5") (* -5 3600))
    ($l (it "+0530") (+ (* 5 3600) (* 30 60)))
    ($l (it "-0830") (+ (* -8 3600) (* -30 60)))
    ($l (it "+1400") (* 14 3600))
    ($l (it "-1200") (* -12 3600))
    ($l (it "-0030") (* -30 60))
    ($l (it "+0030") (* 30 60))
    ($l (it "+0000") 0)
    ($l (it "-0000") 0)
    ($l (it "UTC+0") 0)
    ($l (it "UTC-0") 0)
    ($n (it ""))
    ($n (it "+10"))
    ($n (it "-11"))
    ($n (it "INVALID"))
    ($n (it "UTC+123"))
    ($n (it "+12345"))
    ($n (it "+1401"))
    ($n (it "-1201"))
    ($n (it "-1300"))
    ($n (it "UTC+15"))
    ($n (it "UTC-13"))
    ($n (it "+0860"))
    ;; Does not clobber the caller's match data.
    (string-match "\\(foo\\)" "foo")
    ($l (it "  UTC+8  ") 28800)
    ($l (match-string 1 "foo") "foo")))

(ert-deftest t--resolve-timezones ()
  "Tests for `org-w3ctr--resolve-timezones'."
  ($it t--resolve-timezones
    ;; No export timezone: delta is 0, string is cached into INFO.
    (let ((info (list :html-timezone "UTC+8")))
      ($l (it info) '(28800 . 0))
      ($l (t--pget info :html-timezone) 28800))
    (let ((info (list :html-timezone "local")))
      ($l (it info) '(local . 0))
      ($q (t--pget info :html-timezone) 'local))
    (let ((info (list :html-timezone 0)))
      ($l (it info) '(0 . 0)))
    ;; Both timezones set: returns (EXPORT . (- EXPORT SOURCE)) and caches.
    (let ((info (list :html-timezone "UTC+8" :html-export-timezone "-0500")))
      ($l (it info) '(-18000 . -46800))
      ($l (t--pget info :html-timezone) 28800)
      ($l (t--pget info :html-export-timezone) -18000)
      ;; Subsequent call hits the cached numeric offsets.
      ($l (it info) '(-18000 . -46800)))
    (let ((info (list :html-timezone 28800 :html-export-timezone 0)))
      ($l (it info) '(0 . -28800)))
    (let ((info (list :html-timezone "-1200" :html-export-timezone "+1400")))
      ($l (it info) '(50400 . 93600))
      ($l (t--pget info :html-timezone) -43200)
      ($l (t--pget info :html-export-timezone) 50400)
      ($l (it info) '(50400 . 93600)))
    ;; Only a date can ignore a requested conversion from a floating source.
    (let ((info (list :html-timezone "local" :html-export-timezone "UTC+5")))
      ($l (it info t) '(local . 0))
      ($e! (it info) 'org-w3ctr-error))
    (let ((info (list :html-timezone 3600 :html-export-timezone "local")))
      ($l (it info) '(local . 0)))
    ;; Invalid or missing timezones signal `org-w3ctr-error'.
    ($e!l (it nil) '(org-w3ctr-error "Invalid timezone: nil"))
    (dolist (bad '("Invalid" t :foo (1) 30 -90 -43260 50460 86400 999999))
      ($e!l (it (list :html-timezone bad))
            (list 'org-w3ctr-error
                  (format "Invalid timezone format: %s" bad)))
      ($e!l (it (list :html-timezone 0 :html-export-timezone bad))
            (list 'org-w3ctr-error
                  (format "Invalid export timezone format: %s" bad))))
    ;; Invalid export timezone still errors when :html-timezone is local.
    ($e!l (it (list :html-timezone "local" :html-export-timezone "Invalid"))
          '(org-w3ctr-error "Invalid export timezone format: Invalid"))))

(ert-deftest t--datetime-format-string ()
  "Tests for `org-w3ctr--datetime-format-string'."
  ($it t--datetime-format-string
    ($l (it 28800) "%FT%R+08:00")
    ($l (it 18000) "%FT%R+05:00")
    ($l (it -28800) "%FT%R-08:00")
    ($l (it -18000) "%FT%R-05:00")
    ($l (it 0) "%FT%RZ")
    ($l (it 3600) "%FT%R+01:00")
    ($l (it -900) "%FT%R-00:15")
    ($l (it 19800) "%FT%R+05:30")
    ($l (it -16200) "%FT%R-04:30")
    ($l (it 50400) "%FT%R+14:00")
    ($l (it -43200) "%FT%R-12:00")
    ($l (it 37800) "%FT%R+10:30")
    ($l (it 'local) "%FT%R")))

(ert-deftest t--format-datetime-value ()
  "Tests for `org-w3ctr--format-datetime-value'."
  ;; Positive and negative offsets (times encoded in UTC).
  (let ((test-time (encode-time 0 0 12 1 1 2023 t))
        (info1 '(:html-timezone 28800 :html-export-timezone 28800)))
    ($l (t--format-datetime-value test-time info1)
        "2023-01-01T12:00+08:00"))
  (let ((test-time (encode-time 0 30 9 15 6 2023 t))
        (info2 '(:html-timezone -14400 :html-export-timezone -14400)))
    ($l (t--format-datetime-value test-time info2)
        "2023-06-15T09:30-04:00"))
  ;; UTC uses Zulu suffix.
  (let ((test-time (encode-time 0 0 0 1 1 2023 t))
        (info3 '(:html-timezone 0 :html-export-timezone 0)))
    ($l (t--format-datetime-value test-time info3)
        "2023-01-01T00:00Z"))
  (let ((test-time (encode-time 0 45 18 31 12 2023 t))
        (info4 '(:html-timezone 19800 :html-export-timezone 19800)))
    ($l (t--format-datetime-value test-time info4)
        "2023-12-31T18:45+05:30"))
  ;; Timezone conversion with a non-zero delta, including across midnight.
  (let ((test-time (encode-time 0 0 12 1 1 2023 t))
        (info-conv '(:html-timezone 28800 :html-export-timezone 0)))
    ($l (t--format-datetime-value test-time info-conv)
        "2023-01-01T04:00Z"))
  (let ((test-time (encode-time 0 0 2 1 1 2023 t))
        (info-conv '(:html-timezone 28800 :html-export-timezone 0)))
    ($l (t--format-datetime-value test-time info-conv)
        "2022-12-31T18:00Z"))
  ;; Local timezone omits offset suffix.
  (let ((test-time (encode-time 0 0 12 1 1 2023 t))
        (info6 (list :html-timezone "local" :html-export-timezone "local")))
    ($l (t--format-datetime-value test-time info6)
        "2023-01-01T12:00"))
  ;; Invalid timezone, invalid time spec, and out-of-range time.
  (let ((test-time (encode-time 0 0 12 1 1 2023 t)))
    ($e! (t--format-datetime-value test-time '(:html-timezone "Invalid"))
         'org-w3ctr-error))
  ($e!l (t--format-datetime-value 'invalid '(:html-timezone 0))
        '(org-w3ctr-error "Invalid time value: invalid"))
  (when (eq system-type 'windows-nt)
    ($e!l (t--format-datetime-value -65536 '(:html-timezone 0))
          '(org-w3ctr-error "Invalid time value: -65536"))))

(ert-deftest t--encode-timestamp ()
  "Tests for `org-w3ctr--encode-timestamp'."
  (let ((ts (t-get-parsed-elements
             "[2025-06-17 16:40] [2025-06-17 09:00-11:30] [1945-08-15]"
             'timestamp)))
    ($l (format-time-string "%FT%RZ" (t--encode-timestamp (nth 0 ts) nil t) t)
        "2025-06-17T16:40Z")
    ($l (format-time-string "%FT%RZ" (t--encode-timestamp (nth 1 ts) t t) t)
        "2025-06-17T11:30Z")
    ($l (format-time-string "%FT%RZ" (t--encode-timestamp (nth 0 ts) nil 28800) t)
        "2025-06-17T08:40Z")
    (cl-letf (((symbol-function 'encode-time)
               (lambda (&rest _) (error "Invalid time specification"))))
      ($e!l (t--encode-timestamp (car ts) nil t)
            '(org-w3ctr-error "Invalid timestamp: [2025-06-17 16:40]")))
    (let ((boom (list 'arith-error)))
      (cl-letf (((symbol-function 'encode-time)
                 (lambda (&rest _) (signal boom))))
        ($q (should-error (t--encode-timestamp (car ts) nil t) :type 'arith-error)
            boom)))
    (when (eq system-type 'windows-nt)
      ($e!l (t--encode-timestamp (nth 2 ts) nil t)
            '(org-w3ctr-error "Invalid timestamp: [1945-08-15]")))))

(ert-deftest t--timestamp-datetime-attr ()
  "Tests for `org-w3ctr--timestamp-datetime-attr'."
  (let* ((info '(:html-timezone 28800 :html-export-timezone 0))
         (ts0 (t-get-element "[1900-01-01]" 'timestamp))
         (ts1 (t-get-element "[2025-06-17 16:49]" 'timestamp))
         (ts2 (t-get-element "[2038-01-01]" 'timestamp))
         (ts3 (t-get-element "[2025-06-17]--[2035-06-17]" 'timestamp))
         (ts4 (t-get-element
               "[2025-01-01 18:00]--[2026-01-01 15:00]" 'timestamp))
         (ts5 (t-get-element "<2022-06-07>--<2022-06-08 21:00>" 'timestamp)))
    ($l (t--timestamp-datetime-attr ts0 info) " datetime=\"1900-01-01\"")
    ($l (t--timestamp-datetime-attr ts1 info)
        " datetime=\"2025-06-17T08:49Z\"")
    ($l (t--timestamp-datetime-attr ts2 info) " datetime=\"2038-01-01\"")
    ($l (t--timestamp-datetime-attr ts3 info) " datetime=\"2025-06-17\"")
    ($l (t--timestamp-datetime-attr ts3 info t) " datetime=\"2035-06-17\"")
    ($l (t--timestamp-datetime-attr ts4 info)
        " datetime=\"2025-01-01T10:00Z\"")
    ($l (t--timestamp-datetime-attr ts4 info t)
        " datetime=\"2026-01-01T07:00Z\"")
    ($l (t--timestamp-datetime-attr ts5 info) " datetime=\"2022-06-07\"")
    ($l (t--timestamp-datetime-attr ts5 info t)
        " datetime=\"2022-06-08T13:00Z\"")))

(ert-deftest t--format-timestamp-endpoints ()
  "Tests for `org-w3ctr--format-timestamp-endpoints'."
  (cl-flet ((f (s) (t-get-element s 'timestamp)))
    ($l (t--format-timestamp-endpoints (f "[2011-11-18]") "%F")
        '("2011-11-18"))
    ($l (t--format-timestamp-endpoints (f "<2011-11-18 14:54>") "<%F %R>")
        '("<2011-11-18 14:54>"))
    ($l (t--format-timestamp-endpoints
         (f "[2011-11-18 06:54-14:54]") "%F %R")
        '("2011-11-18 06:54" "2011-11-18 14:54"))
    ($l (t--format-timestamp-endpoints
         (f "<2011-11-18 06:54>--[2011-11-18 14:54]") "%F %R")
        '("2011-11-18 06:54" "2011-11-18 14:54"))
    ($l (t--format-timestamp-endpoints
         (f "<2022-06-07>--<2022-06-08 21:00>") "%F" "%F %R")
        '("2022-06-07" "2022-06-08 21:00"))
    ($e!l (t--format-timestamp-endpoints
           '(timestamp (:type diary)) "%F")
          '(org-w3ctr-error "Unknown timestamp type: diary"))))

(ert-deftest t--timestamp-org-suffix ()
  "Tests for `org-w3ctr--timestamp-org-suffix'."
  (dolist (example '(("<2025-03-09 Sun 09:00 .+3m/4w -2d>" . " .+3m/4w -2d")
                     ("<2025-03-09 Sun 09:00 ++1w --2d>" . " ++1w --2d")))
    ($l (t--timestamp-org-suffix (t-get-element (car example) 'timestamp))
        (cdr example))))

(ert-deftest t--timestamp-split-range ()
  "Tests for `org-w3ctr--timestamp-split-range'."
  (cl-flet ((f (s) (t-get-element s 'timestamp)))
    ($l (t--timestamp-split-range (f "[2024-05-01]") "[2024-05-01]")
        '("[2024-05-01]"))
    ;; Even a bracketed separator in the text cannot turn a single
    ;; timestamp object into a range.
    ($l (t--timestamp-split-range (f "[2024-05-01]") "[a]--[b]")
        '("[a]--[b]"))
    ;; Same-day time range has no "--", so it stays one part.
    ($l (t--timestamp-split-range
         (f "[2024-05-01 09:00-11:00]") "[2024-05-01 09:00-11:00]")
        '("[2024-05-01 09:00-11:00]"))
    ;; Two-date ranges split at "--".
    ($l (t--timestamp-split-range
         (f "[2024-05-01]--[2024-05-02]") "[2024-05-01]--[2024-05-02]")
        '("[2024-05-01]" "[2024-05-02]"))
    ($l (t--timestamp-split-range
         (f "<2024-05-01>--<2024-05-02>") "<2024-05-01>--<2024-05-02>")
        '("<2024-05-01>" "<2024-05-02>"))))

(ert-deftest t--checked-timestamp-formats ()
  "Tests for `org-w3ctr--checked-timestamp-formats'."
  (let* ((pair (cons "%F" "%R"))
         (info (list :html-timestamp-formats nil)))
    (dolist (value (list nil 'raw pair))
      (t--pput info :html-timestamp-formats value)
      ($q (t--checked-timestamp-formats info) value))
    (setcdr pair 123)
    ($e!l (t--checked-timestamp-formats info)
          '(org-w3ctr-error "Invalid timestamp formats: (%F . 123)"))
    (t--pput info :html-timestamp-formats 'bogus)
    ($e!l (t--checked-timestamp-formats info)
          '(org-w3ctr-error "Invalid timestamp formats: bogus"))))

(ert-deftest t--timestamp-text-parts ()
  "Tests for `org-w3ctr--timestamp-text-parts'."
  (cl-flet ((f (s) (t-get-element s 'timestamp)))
    ;; `raw': keeps raw value, splits two-date ranges at "--".
    (let ((fmts 'raw))
      ($l (t--timestamp-text-parts (f "[2011-11-18]") fmts) '("[2011-11-18]"))
      ($l (t--timestamp-text-parts (f "[2011-11-18 06:54-14:54]") fmts)
          '("[2011-11-18 06:54-14:54]"))
      ($l (t--timestamp-text-parts
           (f "<2011-11-18 06:54>--[2011-11-18 14:54]") fmts)
          '("<2011-11-18 06:54>" "[2011-11-18 14:54]"))
      ($l (t--timestamp-text-parts '(timestamp (:type inactive)) fmts) '("")))
    ;; nil: follows Org default and respects `org-display-custom-times'.
    (let ((fmts nil))
      (dlet ((org-display-custom-times nil))
        ($l (t--timestamp-text-parts (f "[2011-11-18]") fmts)
            '("[2011-11-18 Fri]"))
        ($l (t--timestamp-text-parts
             (f "[2011-11-18]--[2011-11-19]") fmts)
            '("[2011-11-18 Fri]" "[2011-11-19 Sat]"))
        ($l (t--timestamp-text-parts
             (f "<2025-03-09 +1w>--<2025-03-10 --2d>") fmts)
            '("<2025-03-09 Sun +1w --2d>" "<2025-03-10 Mon +1w --2d>")))
      (dlet ((org-display-custom-times t)
             (org-timestamp-custom-formats
              '("%m/%d/%y" . "%m/%d/%y %H:%M")))
        ($l (t--timestamp-text-parts (f "[2011-11-18]") fmts)
            '("11/18/11"))
        ($l (t--timestamp-text-parts (f "[2011-11-18 06:54-14:54]") fmts)
            '("11/18/11 06:54" "11/18/11 14:54")))
      (dlet ((org-display-custom-times t)
             (org-timestamp-custom-formats '("[%F]" . "<%F %R>")))
        ($l (t--timestamp-text-parts (f "[2011-11-18]") fmts)
            '("[2011-11-18]"))
        ($l (t--timestamp-text-parts
             (f "<2022-06-07>--<2022-06-08 21:00>") fmts)
            '("[2022-06-07]" "<2022-06-08 21:00>"))))
    ;; (DATE . DATETIME): literal format strings, no {} stripping.
    (let ((fmts '("%F" . "[%F %R]")))
      ($l (t--timestamp-text-parts (f "[2011-11-18]") fmts) '("2011-11-18"))
      ($l (t--timestamp-text-parts (f "<2011-11-18 14:54>") fmts)
          '("[2011-11-18 14:54]"))
      ($l (t--timestamp-text-parts (f "[2011-11-18 06:54-14:54]") fmts)
          '("[2011-11-18 06:54]" "[2011-11-18 14:54]"))
      ($l (t--timestamp-text-parts (f "<2022-06-07>--<2022-06-08 21:00>") fmts)
          '("2022-06-07" "[2022-06-08 21:00]")))))

(ert-deftest t-timestamp-default-format-function ()
  "Tests for `org-w3ctr-timestamp-default-format-function'."
  (cl-flet ((f (s) (t-get-element s 'timestamp)))
    (let ((info '(:html-timezone 28800 :html-timestamp-formats raw)))
      ($l (t-timestamp-default-format-function (f "[2011-11-18]") info)
          "<time datetime=\"2011-11-18\">[2011-11-18]</time>")
      ($l (t-timestamp-default-format-function
           (f "<2011-11-18 14:54>") info)
          ($c "<time datetime=\"2011-11-18T14:54+08:00\">"
              "&lt;2011-11-18 14:54&gt;</time>"))
      ;; Percent signs in display text are not format specifiers.
      ($l (t-timestamp-default-format-function
           (f "[2011-11-18 %s 100%]") info)
          "<time datetime=\"2011-11-18\">[2011-11-18 %s 100%]</time>")
      ;; Diary timestamps emit plain text without <time>.
      ($l (t-timestamp-default-format-function
           (f "<%%(diary-float t 4 2)>") info)
          "&lt;%%(diary-float t 4 2)&gt;")
      ($l (t-timestamp-default-format-function
           (f "<%%(diary-float t 4 2) 22:00>--<2222-02-22 23:00>")
           '(:html-timestamp-formats nil))
          "&lt;%%(diary-float t 4 2) 22:00&gt;"))))

(ert-deftest t-timestamp-default-format-function-formats ()
  "Validate default formats for both diary and ordinary timestamps."
  (let ((diary "<%%(diary-float t 4 2)>"))
    (dolist (input (list diary "[2025-06-01]"))
      (dolist (bad '(bogus (123 . "%R") ("%F" . 123) ("%F" "%R")))
        (let ((err (should-error
                    (org-export-string-as input 'w3ctr t
                                          (list :html-timestamp-formats bad))
                    :type 'org-w3ctr-error)))
          (should (equal (cadr err) (format "Invalid timestamp formats: %s" bad)))))
      (should (string-search
               "<p>custom</p>"
               (org-export-string-as
                input 'w3ctr t
                (list :html-timestamp-formats 'bogus :html-timestamp-format-function
                      (lambda (_ts _info) "custom"))))))
    (dolist (valid '(raw nil ("%F" . "%R")))
      (should (string-search "<p>&lt;%%(diary-float t 4 2)&gt;</p>"
                             (org-export-string-as
                              diary 'w3ctr t (list :html-timestamp-formats valid)))))))

(ert-deftest t-timestamp-default-format-function-raw-text ()
  "Escape raw timestamp text and typeset the range separator independently."
  (dolist (special '(nil t))
    (let ((html (org-export-string-as
                 (concat "<2025-05-01 Thu --2d>--<2025-05-03 A&B...>\n\n"
                         "<%%(diary-entry \"A&B... --2d\")>")
                 'w3ctr t (list :html-timestamp-formats 'raw
                                :with-special-strings special
                                :with-smart-quotes t))))
      (should (string-search
               (concat "<time datetime=\"2025-05-01\">&lt;2025-05-01 Thu --2d&gt;"
                       "</time>" (if special "&#x2013;" "--")
                       "<time datetime=\"2025-05-03\">&lt;2025-05-03 A&amp;B...&gt;"
                       "</time>")
               html))
      (should (string-search "<p>&lt;%%(diary-entry \"A&amp;B... --2d\")&gt;</p>"
                             html))))
  (should (string-search
           "&#x2026;</time>"
           (org-export-string-as "[2025-05-01]" 'w3ctr t
                                 '( :html-timestamp-formats ("%F..." . "%R")
                                    :with-special-strings t)))))

(ert-deftest t-timestamp-default-format-function-range-precision ()
  "Use the written precision of each endpoint across a zone rollover."
  (cl-flet ((export (input formats)
              (org-export-string-as
               input 'w3ctr t (list :html-timezone "UTC"
                                    :html-export-timezone "+0100"
                                    :html-timestamp-formats formats))))
    (let ((input "[2025-01-01 23:59]--[2025-01-02]")
          (org-display-custom-times nil)
          (org-timestamp-custom-formats '("D %F" . "T %R")))
      (dolist (mode '(raw nil explicit custom))
        (let* ((org-display-custom-times (eq mode 'custom))
               (formats (pcase mode ('raw 'raw) ('explicit org-timestamp-custom-formats)))
               (html (export input formats)))
          (should (string-search "datetime=\"2025-01-02T00:59+01:00\"" html))
          (should (string-search
                   (concat "<time datetime=\"2025-01-02\">"
                           (pcase mode
                             ('raw "[2025-01-02]") ('nil "[2025-01-02 Thu]")
                             (_ "D 2025-01-02"))
                           "</time>")
                   html))))
      (let ((html (export "[2025-03-08]--[2025-03-09 00:00]"
                          org-timestamp-custom-formats)))
        (should (string-search "datetime=\"2025-03-08\">D 2025-03-08</time>" html))
        (should (string-search "datetime=\"2025-03-09T01:00+01:00\">T 00:00</time>"
                               html)))
      (dolist (explicit '("[2025-01-01 23:59]--[2025-01-02 23:59]"
                          "[2025-01-01]--[2025-01-02 23:59]"))
        (should (string-search "datetime=\"2025-01-03T00:59+01:00\">T 23:59"
                               (export explicit org-timestamp-custom-formats))))
      (should (string-search "datetime=\"2025-01-01T12:00+01:00\">T 11:00"
                             (export "[2025-01-01 09:00-11:00]"
                                     org-timestamp-custom-formats)))
      (let ((ts (t-get-element input 'timestamp)))
        (t-timestamp-default-format-function ts '(:html-timezone 0))
        (should (equal (org-element-property :hour-end ts) 23))
        (should (equal (org-element-property :minute-end ts) 59))))))

(ert-deftest t-timestamp-default-format-function-calendar-dates ()
  "Export validated calendar dates independently of the host time range."
  (cl-letf (((symbol-function 't--encode-timestamp)
             (lambda (&rest _) (ert-fail "Encoded a date-only timestamp"))))
    (let ((html (org-export-string-as
                 "[0001-01-02]--[1969-12-31]" 'w3ctr t
                 '( :html-timezone "local" :html-export-timezone "+1400"
                    :html-timestamp-formats raw))))
      (should (string-search "datetime=\"0001-01-02\">[0001-01-02]</time>" html))
      (should (string-search "datetime=\"1969-12-31\">[1969-12-31]</time>" html)))
    (dolist (zones '(("+2400" "UTC") ("local" "+2400")))
      (let ((err (should-error
                  (org-export-string-as
                   "[1900-01-01]" 'w3ctr t
                   (list :html-timezone (car zones) :html-export-timezone (cadr zones)
                         :html-timestamp-formats 'raw))
                  :type 'org-w3ctr-error)))
        (should (string-search "+2400" (error-message-string err)))))))

(ert-deftest t-timestamp-default-format-function-invalid-dates ()
  "Reject impossible dates and clock times before formatting either endpoint."
  (dolist (raw '("[2025-02-29]" "[2025-04-31]" "[2025-00-01]"
                 "[2025-13-01]" "[2025-01-00]" "[0000-01-01]"
                 "[2025-06-18 24:00]"
                 "[2025-06-18 23:60]" "[2025-06-06 14:00-25:00]"
                 "[2025-06-06 14:00-15:00 16:00-16:65]"
                 "[2025-06-06 14:00-14:65x]"
                 "[2025-06-06 14:00-14:65]" "<2025-02-28>--<2025-02-29>"
                 "[2025-06-06]--[2025-06-07 23:60]"))
    (dolist (fmts '(raw nil ("%F" . "%F %R")))
      (let ((err (should-error
                  (org-export-string-as
                   (concat "Intro\n\n" raw) 'w3ctr t
                   (list :html-timestamp-formats fmts))
                  :type 'org-w3ctr-error)))
        (should (string-search (concat "at line 3: " raw)
                               (error-message-string err))))))
  ;; A valid leap day at the source can cross midnight in the export zone.
  (let ((html (org-export-string-as
               "[2024-02-29 23:59]--[2024-03-01 00:00]" 'w3ctr t
               '(:html-timezone "UTC" :html-export-timezone "+0100"))))
    (should (string-search "datetime=\"2024-03-01T00:59+01:00\"" html))
    (should (string-search "datetime=\"2024-03-01T01:00+01:00\"" html))))

(ert-deftest t-timestamp-default-format-function-nested-ranges ()
  "Reject a clock range inside either endpoint of a date range."
  (dolist (raw '("<2025-03-01 Sat 09:00-11:00>--<2025-03-02>"
                 "[2025-02-28]--[2025-03-01 14:00-16:00]"
                 "[2025-02-28]--[2025-03-01 14:00-25:30x]"))
    (dolist (fmts '(raw nil ("%F" . "%R")))
      (let ((err (should-error
                  (org-export-string-as
                   (concat "Intro\n\n" raw) 'w3ctr t
                   (list :html-timestamp-formats fmts))
                  :type 'org-w3ctr-error)))
        (should (equal (cadr err)
                       (concat "Clock range inside a date range at line 3: " raw)))))))

(ert-deftest t-timestamp-default-format-function-invalid-offsets ()
  "Reject invalid offsets before rendering text, even with a local endpoint."
  (cl-letf (((symbol-function 't--timestamp-text-parts)
             (lambda (&rest _) (ert-fail "Rendered text before validation"))))
    (dolist (zones '(("local" 50460 "Invalid export timezone format: 50460")
                     (-90 "local" "Invalid timezone format: -90")))
      (let ((err (should-error
                  (org-export-string-as
                   "[2025-06-01 12:00]" 'w3ctr t
                   (list :html-timezone (car zones)
                         :html-export-timezone (cadr zones)
                         :html-timestamp-formats '("%F" . "%R %Z")))
                  :type 'org-w3ctr-error)))
        (should (equal (cadr err) (nth 2 zones)))))))

(ert-deftest t-timestamp-default-format-function-fixed-source ()
  "Regenerate text in the source offset across host zones and DST gaps."
  (let ((original-zone (getenv "TZ"))
        (system-time-locale "C")
        (fmt '("%F %z %Z" . "%F %R %z %Z %%Z"))
        (raw "[2025-03-09 02:30]"))
    (unwind-protect
        (dolist (host '("UTC0" "EST5EDT"))
          (set-time-zone-rule host)
          ;; Verify both host offsets, including summer time.
          (should (equal (format-time-string "%z" 0)
                         (if (equal host "UTC0") "+0000" "-0500")))
          (should (equal (format-time-string "%z" 1751328000)
                         (if (equal host "UTC0") "+0000" "-0400")))
          (cl-flet ((export (input formats target &optional source)
                      (org-export-string-as
                       input 'w3ctr t
                       (list :html-timezone (or source "+0545")
                             :html-export-timezone target
                             :html-timestamp-formats formats
                             :with-special-strings nil))))
            (dolist (custom '(nil t))
              (let ((org-display-custom-times custom)
                    (org-timestamp-custom-formats fmt))
                (dolist (target '("UTC" "-0330"))
                  (should
                   (string-search
                    (concat "<time datetime=\"2025-03-08T"
                            (if (equal target "UTC") "20:45Z" "17:15-03:30")
                            "\">2025-03-09 02:30 +0545 UTC+05:45 %Z</time>")
                    (export raw (unless custom fmt) target))))))
            (let ((org-display-custom-times nil)
                  (org-timestamp-formats '("<%F %Z>" . "<%F %a %R %Z>")))
              (should (string-search
                       "[2025-03-09 Sun 02:30 UTC+05:45-03:45]</time>"
                       (export "[2025-03-09 02:30-03:45]" nil "UTC")))
              (should (string-search
                       (concat "[2025-03-09 Sun 02:30 UTC +1w --2d]</time>--"
                               "<time datetime=\"2025-11-02T01:30Z\">"
                               "[2025-11-02 Sun 01:30 UTC +1w --2d]</time>")
                       (export "[2025-03-09 02:30 +1w --2d]--[2025-11-02 01:30]"
                               nil "UTC" "UTC"))))
            (should (string-search "[2025-03-09 02:30]</time>"
                                   (export raw 'raw "UTC")))
            (should (string-search "-0330 UTC-03:30 %Z</time>"
                                   (export raw fmt "UTC" "-0330")))
            (should (string-search "1741466700|   utc+05:45|%UTC+05:45</time>"
                                   (export raw '("%F" . "%s|%#12Z|%%%Z")
                                           "UTC")))))
      (set-time-zone-rule original-zone))))

(ert-deftest t-timestamp-default-format-function-floating ()
  "Keep floating clock fields across host zones and reject missing offsets."
  (let ((original-zone (getenv "TZ"))
        (system-time-locale "C")
        (raw "[2025-03-09 02:30]"))
    (unwind-protect
        (dolist (host '("UTC0" "EST5EDT"))
          (set-time-zone-rule host)
          (cl-flet ((export (input formats &optional target source)
                      (org-export-string-as
                       input 'w3ctr t
                       (list :html-timezone (or source "local")
                             :html-export-timezone target
                             :html-timestamp-formats formats))))
            (dolist (target '(nil "local"))
              (dolist (custom '(nil t))
                (let ((org-display-custom-times custom)
                      (org-timestamp-custom-formats '("[%F]" . "[%F %a %R]")))
                  (should (string-search
                           "datetime=\"2025-03-09T02:30\">[2025-03-09 Sun 02:30]"
                           (export raw nil target)))))
              (should (string-search ">02:30 %Z %s %z</time>"
                                     (export raw '("%F" . "%R %%Z %%s %%z") target))))
            (should (string-search "datetime=\"2025-03-09T02:30\">02:30 +0545"
                                   (export raw '("%F" . "%R %z") "local" "+0545")))
            (should (string-search "datetime=\"2025-03-09\">[2025-03-09]"
                                   (export "[2025-03-09]" 'raw "UTC")))
            (dolist (input (list raw "[2025-03-08]--[2025-03-09 02:30]"))
              (should-error (export input 'raw "UTC") :type 'org-w3ctr-error))
            (should-error (export "[2025-03-09]" 'raw "+2400") :type 'org-w3ctr-error)
            (dolist (directive '("%s" "%z" "%Z" "%:z" "%::z" "%#12Z" "%%%Z"))
              (should-error (export raw (cons "%F" directive)) :type 'org-w3ctr-error))
            (let ((org-display-custom-times t)
                  (org-timestamp-custom-formats '("%Z" . "%R")))
              (should-error (export "[2025-03-09]" nil) :type 'org-w3ctr-error))))
      (set-time-zone-rule original-zone))))

(ert-deftest t-timestamp ()
  "Tests for `org-w3ctr-timestamp'."
  ;; Default export (`raw' inside <time>, RFC 3339 with colon).
  (t-check-element-values
   #'t-timestamp
   `(("[2020-02-02]" "<time datetime=\"2020-02-02\">[2020-02-02]</time>")
     ("<2006-01-02>"
      "<time datetime=\"2006-01-02\">&lt;2006-01-02&gt;</time>")
     ("[2006-01-02 15:04]"
      ,($c "<time datetime=\"2006-01-02T15:04+08:00\">"
           "[2006-01-02 15:04]</time>"))
     ("[2025-03-30]--[2025-03-31]"
      ,($c "<time datetime=\"2025-03-30\">[2025-03-30]</time>&#x2013;"
           "<time datetime=\"2025-03-31\">[2025-03-31]</time>"))
     ("<%%(diary-float t 4 2)>" "&lt;%%(diary-float t 4 2)&gt;"))
   t '(:html-timezone "UTC+8"))
  ;; A warning's "--" belongs to its endpoint in both kinds of range.
  (let ((info '( :html-timestamp-formats raw
                 :html-timezone "UTC"
                 :with-special-strings nil)))
    ($s (string-search
         ($c "<p><time datetime=\"2025-05-01\">&lt;2025-05-01 Thu --2d&gt;"
             "</time>--<time datetime=\"2025-05-03\">&lt;2025-05-03 Sat&gt;"
             "</time></p>")
         (org-export-string-as
          "<2025-05-01 Thu --2d>--<2025-05-03 Sat>" 'w3ctr t info)))
    ($s (string-search
         ($c "<p><time datetime=\"2025-05-01T09:00Z\">"
             "&lt;2025-05-01 Thu 09:00-11:00 --2d&gt;</time></p>")
         (org-export-string-as
          "<2025-05-01 Thu 09:00-11:00 --2d>" 'w3ctr t info))))
  ;; Custom `(DATE . DATETIME)' formats and timezone conversion.
  (t-check-element-values
   #'t-timestamp
   `(("[2006-01-02 15:04]"
      "<time datetime=\"2006-01-02T07:04Z\">2006-01-02 15:04</time>")
     ("[2006-01-02 15:04-16:04]"
      ,($c "<time datetime=\"2006-01-02T07:04Z\">2006-01-02 15:04</time>"
           "&#x2013;<time datetime=\"2006-01-02T08:04Z\">"
           "2006-01-02 16:04</time>")))
   t '( :html-timezone "UTC+8"
        :html-export-timezone "UTC"
        :html-timestamp-formats ("%F" . "%F %R")))
  ;; Custom `:html-timestamp-format-function' and validation.
  (let ((ts (t-get-element "[2011-11-18]" 'timestamp))
        info)
    (setq info (list :html-timestamp-format-function
                     (lambda (timestamp options)
                       ($q timestamp ts)
                       ($q options info)
                       "<em>x</em>")))
    ($l (t-timestamp ts nil info) "<em>x</em>")
    ($e!l (t-timestamp ts nil nil)
          '(org-w3ctr-error "Invalid timestamp format function: nil"))
    ($e!l (t-timestamp ts nil '(:html-timestamp-format-function not-a-fn))
          '(org-w3ctr-error "Invalid timestamp format function: not-a-fn"))
    ($e!l (t-timestamp ts nil '(:html-timestamp-format-function "not-a-fn"))
          '(org-w3ctr-error "Invalid timestamp format function: \"not-a-fn\""))
    ($e!l (t-timestamp ts nil
                       (list :html-timestamp-format-function
                             (lambda (_a _b) 42)))
          '(org-w3ctr-error
            "Timestamp format function returned a non-string: 42")))
  ;; `#+HTML_TIMEZONE:' and `#+HTML_EXPORT_TIMEZONE:' document keywords.
  (t-check-element-values
   #'t-timestamp
   `((,($c "#+HTML_TIMEZONE: UTC+8\n"
           "#+HTML_EXPORT_TIMEZONE: UTC\n"
           "[2006-01-02 15:04]")
      ,($c "<time datetime=\"2006-01-02T07:04Z\">"
           "[2006-01-02 15:04]</time>")))
   t)
  ;; `:html-timestamp-format-function' is not exposed via `#+OPTIONS:'.
  (t-check-element-values
   #'t-timestamp
   '(("#+OPTIONS: tsfn:(lambda (&rest _) (error \"pwned\"))\n<2011-11-18>"
      "<time datetime=\"2011-11-18\">&lt;2011-11-18&gt;</time>"))
   t))

;;;; Link

(ert-deftest t--link-image-p ()
  "Tests for `org-w3ctr--link-image-p'."
  (let ((link (t-get-element "[[file:a.png]]" 'link))
        (rules '(("file" . "\\.png\\'"))))
    ($s (t--link-image-p link (list :html-inline-images t
                                    :html-inline-image-rules rules)))
    ($n (t--link-image-p link (list :html-inline-images nil
                                    :html-inline-image-rules rules)))
    ($n (t--link-image-p (t-get-element "[[file:a.png][desc]]" 'link)
                         (list :html-inline-images t
                               :html-inline-image-rules rules)))))

(ert-deftest t--format-image ()
  "Tests for `org-w3ctr--format-image'."
  ;; Without an explicit `alt', emit an empty alt rather than the file name.
  ($l (t--format-image "dir/img.png")
      "<img src=\"dir/img.png\" alt=\"\">")
  ($l (t--format-image "dir/a\"&b.png")
      "<img src=\"dir/a&quot;&amp;b.png\" alt=\"\">")
  ($l (t--format-image "data:image/png;base64,QUJD")
      "<img src=\"data:image/png;base64,QUJD\" alt=\"\">")
  ;; ATTRS follow src in order; an `alt' entry replaces the default.
  ($l (t--format-image "a.png" '(("width" . "48") ("alt" . "Tile")))
      "<img src=\"a.png\" width=\"48\" alt=\"Tile\">")
  ($l (t--format-image "a.png" '(("ismap" . t)))
      "<img src=\"a.png\" alt=\"\" ismap>")
  ($l (t--format-image "data:image/png;base64,QUJD" '(("alt" . "Tile")))
      "<img src=\"data:image/png;base64,QUJD\" alt=\"Tile\">")
  ;; Values are escaped; a nil value is omitted (including `alt',
  ;; matching ox-html).
  ($l (t--format-image "a.png" '(("alt" . "<b>") ("loading" . nil)))
      "<img src=\"a.png\" alt=\"&lt;b&gt;\">")
  ($l (t--format-image "a.png" '(("alt" . nil)))
      "<img src=\"a.png\">"))

(ert-deftest t--html-file-suffix ()
  "Tests for `org-w3ctr--html-file-suffix'."
  (let ((t-extension "htm"))
    ($l (t--html-file-suffix nil) ".htm")
    ($l (t--html-file-suffix "") "")
    ($l (t--html-file-suffix "xhtml") ".xhtml")
    ($l (t--html-file-suffix "mobile.html") ".mobile.html")
    (dolist (ext '("mobile/html" "mobile\\html" "x\0y"))
      ($e!l (t--html-file-suffix ext)
            (list 'org-w3ctr-error
                  (format "Invalid :html-extension (slash, backslash or NUL): %S" ext))))
    ($e!l (t--html-file-suffix 42) '(org-w3ctr-error "Invalid :html-extension: 42"))
    ($e!l (t--html-file-suffix ".xhtml")
          '(org-w3ctr-error
            "Invalid :html-extension (no leading dot): \".xhtml\""))))

(ert-deftest t--link-org-files-as-html ()
  "Tests for `org-w3ctr--link-org-files-as-html'."
  (let ((info '(:html-link-org-files-as-html t :html-extension "html")))
    ($l (t--link-org-files-as-html "foo.org" info) "foo.html")
    ($l (t--link-org-files-as-html "foo.ORG" info) "foo.html")
    ($l (t--link-org-files-as-html "dir/foo.org" info) "dir/foo.html")
    ($l (t--link-org-files-as-html "dir/.draft.org" info) "dir/.draft.html")
    (dolist (path '("foo.org~" "foo.org.~1~" ".org" "dir/.org"))
      ($l (t--link-org-files-as-html path info) path))
    ($l (t--link-org-files-as-html "foo.org.gpg" info) "foo.org.gpg")
    ($l (t--link-org-files-as-html "foo.txt" info) "foo.txt")
    ($l (t--link-org-files-as-html "Makefile" info) "Makefile")
    ($l (t--link-org-files-as-html "dir/README" info) "dir/README"))
  ($l (t--link-org-files-as-html
       "foo.org" '(:html-link-org-files-as-html t :html-extension ""))
      "foo")
  (let ((t-extension "htm"))
    ($l (t--link-org-files-as-html
         "foo.org" '(:html-link-org-files-as-html t :html-extension nil))
        "foo.htm"))
  ($l (t--link-org-files-as-html
       "foo.org" '(:html-link-org-files-as-html nil :html-extension "html"))
      "foo.org"))

(ert-deftest t-external-link-default-function ()
  "Tests for `org-w3ctr-external-link-default-function'."
  ;; Encode the literal custom ID as a URL fragment.
  ($l (t-external-link-default-function 'file "other.org" "other.html"
                                        "#cid" nil)
      "other.html#cid")
  ($l (t-external-link-default-function 'file "other.org" "other.html"
                                        "#a%41" nil)
      "other.html#a%2541")
  (dolist (id '("" "a b"))
    ($e!l (t-external-link-default-function 'file "other.org" "other.html"
                                            (concat "#" id) nil)
          (list 'org-w3ctr-error (format "Invalid CUSTOM_ID value: %S" id))))
  ;; Non-`#' search options on file links signal `org-w3ctr-error'.
  (dolist (opt '("*Heading" "fuzzy"))
    ($e! (t-external-link-default-function 'file "other.org" "other.html"
                                           opt nil)
         'org-w3ctr-error))
  ;; Cross-file id: links signal `org-w3ctr-error'.
  ($e! (t-external-link-default-function 'id "other.org" "other.html"
                                         "xyz" nil)
       'org-w3ctr-error))

(ert-deftest t--link-path ()
  "Tests for `org-w3ctr--link-path'."
  (let ((default (list :html-link-org-files-as-html t :html-extension "html"
                       :html-external-link-function #'t-external-link-default-function)))
    ;; A file link without a search option uses the converted path.
    ($l (t--link-path (t-get-element "[[file:other.org]]" 'link) default)
        "other.html")
    ;; Append the fragment after converting the file path.
    ($l (t--link-path (t-get-element "[[file:other.org::#cid]]" 'link) default)
        "other.html#cid")
    (dolist (example '(("a#b.org" . "a%23b.html")
                       ("a%20b.org" . "a%2520b.html")
                       ("note:part.org" . "note%3Apart.html")
                       ("a#b.org::#target" . "a%23b.html#target")
                       ("//server/share/a#b.org"
                        . "file://server/share/a%23b.html")))
      ($l (t--link-path
           (t-get-element (format "[[file:%s]]" (car example)) 'link) default)
          (cdr example)))
    ;; Default resolver rejects non-`#' search options.
    (dolist (opt '("*heading" "fuzzy"))
      ($e! (t--link-path
            (t-get-element (format "[[file:other.org::%s]]" opt) 'link) default)
           'org-w3ctr-error))
    ;; Custom `:html-external-link-function' receives all five arguments.
    (let* ((seen nil)
           (seen-info nil)
           (custom (list :html-link-org-files-as-html t
                         :html-extension "html"
                         :html-external-link-function
                         (lambda (type raw path opt callback-info)
                           (setq seen (list type raw path opt)
                                 seen-info callback-info)
                           (concat path "#resolved")))))
      ($l (t--link-path (t-get-element "[[file:a#b.org::*heading]]" 'link)
                        custom)
          "a%23b.html#resolved")
      ($q seen-info custom)
      ($l seen '(file "a#b.org" "a%23b.html" "*heading"))))
  ($e!l (t--link-path (t-get-element "[[file:a#b.org::#target]]" 'link)
                      (list :html-external-link-function 42))
        '(org-w3ctr-error "Invalid :html-external-link-function: 42"))
  ($e!l (t--link-path (t-get-element "[[file:a#b.org::#target]]" 'link)
                      (list :html-external-link-function #'ignore))
        (list 'org-w3ctr-error
              ($c "External link resolver returned nil for file:a#b.org::#target; "
                  "expected a URL string")))
  ;; Non-file links get their protocol prefix and URL encoding.
  ($l (t--link-path (t-get-element "[[https://example.com/a b]]" 'link) nil)
      "https://example.com/a%20b"))

(ert-deftest t--check-link-description ()
  "Tests for `org-w3ctr--check-link-description'."
  (let* ((link (t-get-element
                "[[https://example.org][@@d:(button)@@ and @@d:(a)@@]]" 'link))
         (info (list :back-end 'w3ctr)))
    (org-element-map link 'export-snippet
      (lambda (snippet) (t-export-snippet snippet nil info)))
    ;; The first violation belongs only to this link and export.
    ($n (t--check-link-description (copy-sequence link) info))
    ($n (t--check-link-description link (list :back-end 'w3ctr)))
    (let ((msg (cadr ($e! (t--check-link-description link info)
                          'org-w3ctr-error))))
      ($s (string-search "<button>" msg))
      ($s (string-search "https://example.org" msg)))))

(ert-deftest t--link-radio ()
  "Tests for `org-w3ctr--link-radio'."
  (let* ((tree (with-temp-buffer
                 (org-mode)
                 (insert "<<<rad>>>\n\nSee rad.\n")
                 (org-update-radio-target-regexp)
                 (org-element-parse-buffer)))
         (link (car (org-element-map tree 'link #'identity)))
         (info (list :parse-tree tree)))
    ($l (t--link-radio link "rad" info) "<a href=\"#org177e560a\">rad</a>")
    ;; An unexported radio target (such as one inside `:noexport:')
    ;; degrades to plain text instead of emitting a dead anchor.
    ($l (t--link-radio link "rad" '(:parse-tree nil)) "rad")
    ($l (t--link-radio link nil '(:parse-tree nil)) ""))
  ;; An unexported target in a real document.
  (let ((out (org-export-string-as
              "* Hidden :noexport:\n<<<r>>>\n* Shown\nSee r here."
              'w3ctr t)))
    ($s (string-match-p "<p>See r here\\.</p>" out))))

(ert-deftest t--link-radio-footnotes ()
  "A radio target in an unused note leaves the link text alone."
  (let ((out (org-export-string-as "See radar here.\n\n[fn:n] <<<radar>>>" 'w3ctr t)))
    ($s (string-search "<p>See radar here.</p>" out))))

(ert-deftest t--link-target-headline ()
  "Headline links require descriptions and encode the ID once."
  ;; Headline links emit the explicit description, never the title.
  (let ((out (org-export-string-as
              ($c "* *Head*\n:PROPERTIES:\n:CUSTOM_ID: h\n:END:\n\n"
                  "[[#h][go]]")
              'w3ctr t '(:section-numbers t))))
    ($s (string-search "<a href=\"#h\">go</a>" out)))
  ;; Missing or blank descriptions signal `org-w3ctr-error'.
  ($e!l (org-export-string-as
         "* *Head*\n:PROPERTIES:\n:CUSTOM_ID: h\n:END:\n\n[[#h]]"
         'w3ctr t '(:section-numbers t))
        '(org-w3ctr-error "Link to headline #h requires a description"))
  ($e!l (org-export-string-as
         "* *Head*\n:PROPERTIES:\n:CUSTOM_ID: h\n:END:\n\n[[#h][   ]]"
         'w3ctr t '(:section-numbers nil))
        '(org-w3ctr-error "Link to headline #h requires a description"))
  ($e!l (org-export-string-as
         "* *Head*\n:PROPERTIES:\n:CUSTOM_ID: h\n:END:\n\n[[#h][$x$]]"
         'w3ctr t '(:with-latex nil))
        '(org-w3ctr-error "Link to headline #h requires a description"))
  ;; Special characters in CUSTOM_ID are escaped in the output.
  (let ((out (org-export-string-as
              ($c "* *Head*\n:PROPERTIES:\n:CUSTOM_ID: a\"&b\n:END:\n\n"
                  "[[#a\"&b][go]]")
              'w3ctr t '(:section-numbers nil))))
    ($s (string-search "<section id=\"a&quot;&amp;b\">" out))
    ($s (string-search "<a href=\"#a%22%26b\">go</a>" out))))

(ert-deftest t--link-target ()
  "Tests for `org-w3ctr--link-target'."
  ;; An explicit id attribute on the target wins over #+name: so the
  ;; link href matches the emitted element id.
  (dolist (attrs '("#+attr__: (id custom)" "#+attr_html: :id custom"))
    (let ((out (org-export-string-as
                (concat "[[t][go]]\n\n#+name: t\n" attrs "\n: 1")
                'w3ctr t)))
      ($s (string-search "<a href=\"#custom\">go</a>" out))
      ($s (string-search "<pre id=\"custom\">\n1\n</pre>" out))))
  ;; Linking to a target that emits no id signals `org-w3ctr-error'.
  ($e!l (org-export-string-as
         "[[x]]\n\n#+name: x\n#+begin_export html\n<p>hi</p>\n#+end_export"
         'w3ctr t)
        '(org-w3ctr-error "Link target export-block at line 3 has no id"))
  ($e!l (org-export-string-as
         "[[t]]\n\n#+name: t\n#+attr_html: :id\n: 1"
         'w3ctr t)
        '(org-w3ctr-error "Link target fixed-width at line 3 has no id"))
  ;; Equation links were removed: linking to a latex-environment signals
  ;; `org-w3ctr-error' in mathjax mode as well.
  ($e!l (org-export-string-as
         "#+name: eq\n\\begin{equation}\nx=1\n\\end{equation}\n\nSee [[eq]]."
         'w3ctr t '(:with-latex mathjax))
        '(org-w3ctr-error "Link target latex-environment at line 1 has no id"))
  ;; Links to targets or named elements require an explicit description.
  ($e!l (t--link-target (t-get-element "<<foo>>" 'target) " \t"
                        (list :translate-alist (org-export-get-all-transcoders 'w3ctr)))
        '(org-w3ctr-error "Link to target #foo requires a description"))
  ;; A destination parsed in another buffer has no usable source line.
  ($e!l (t--link-target (t-get-element "#+begin_export html\nx\n#+end_export"
                                       'export-block)
                        "go" (list :translate-alist (org-export-get-all-transcoders 'w3ctr)))
        '(org-w3ctr-error "Link target export-block has no id"))
  ($e!l (org-export-string-as "A <<foo>> target. See [[foo]]." 'w3ctr t)
        '(org-w3ctr-error "Link to target #foo requires a description"))
  ($e!l (org-export-string-as "#+name: tab\n| a |\n\nSee [[tab]]." 'w3ctr t)
        '(org-w3ctr-error "Link to table #tab requires a description")))

(ert-deftest t--link-target-hidden ()
  "Reject resolved destinations that do not appear in the HTML."
  (let ((org-footnote-section "Footnotes")
        (org-export-use-babel nil))
    (pcase-dolist (`(,source ,type ,line)
                   '(("[[x][go]]\n\n#+name: x\n#+call: foo()" babel-call 3)
                     ("[[x][go]] [fn:n]\n\n#+name: x\n[fn:n] Text." footnote-definition 3)
                     ("[[x][go]]\n\n[fn:n] <<x>>" target 3)
                     ("[[x][go]]\n\n[fn:n] Text.\n\n#+name: x\nMore." paragraph 5)
                     ("[[*Footnotes][go]]\n\n* Footnotes\n[fn:n] Note." headline 3)
                     ("[[#x][go]]\n\n* Footnotes\n:PROPERTIES:\n:CUSTOM_ID: x\n:END:"
                      headline 3)
                     ("[[x][go]]\n\n* Footnotes\n** Hidden\n<<x>>" target 5)))
      (ert-info (source)
        ($e!l (org-export-string-as source 'w3ctr t)
              (list 'org-w3ctr-error
                    (format "Cannot link to unexported %s at line %d" type line)))))))

(ert-deftest t--link-target-referenced-notes ()
  "Referenced note bodies take precedence over a hidden footnote section."
  (let ((org-footnote-section "Footnotes"))
    (dolist (body '("[fn::Inline <<x>>]"
                    "[fn:n]\n\n[fn:n] Note <<x>>"
                    "[fn:n]\n\n* Footnotes\n[fn:n] Note <<x>>"
                    "[fn:n]\n\n* Footnotes\n[fn:n] See[fn:k].\n[fn:k] Nested <<x>>"
                    "[fn:n]\n\n* Footnotes\n[fn:n] Text.\n\n#+name: x\nMore."))
      (let ((html (org-export-string-as (concat "[[x][go]] " body) 'w3ctr t)))
        ($s (string-search "<a href=\"#x\">go</a>" html))
        ($s (string-search "id=\"x\"" html))))))

(ert-deftest t--headline-id-tables ()
  "Tests for `org-w3ctr--headline-id-tables'."
  (let* ((tree (with-temp-buffer
                 (org-mode)
                 (insert "* A\n:PROPERTIES:\n:ID: x\n:END:\n"
                         "* B\n:PROPERTIES:\n:ID: x\n:CUSTOM_ID: x\n:END:\n")
                 (org-element-parse-buffer)))
         (heads (org-element-map tree 'headline #'identity))
         (info (list :parse-tree tree))
         (tables (t--headline-id-tables info)))
    ($q (gethash "x" (alist-get :ID tables)) (car heads))
    ($q (gethash "x" (alist-get :CUSTOM_ID tables)) (cadr heads))
    ($q (t--headline-id-tables info) tables)
    ;; A separate export of the same tree may ignore a different headline.
    (let ((other (t--headline-id-tables
                  (list :parse-tree tree :ignore-list (list (car heads))))))
      ($q (gethash "x" (alist-get :ID other)) (cadr heads)))))

(ert-deftest t--resolve-id-link ()
  "Tests for `org-w3ctr--resolve-id-link'."
  (let* ((tree (with-temp-buffer
                 (insert ($c "* First\n:PROPERTIES:\n:ID: shared\n:END:\n"
                             "* Second\n:PROPERTIES:\n:CUSTOM_ID: shared\n:END:\n"))
                 (org-mode)
                 (org-element-parse-buffer)))
         (info (list :parse-tree tree
                     :id-alist '(("ext" . "other.org")))))
    ($l (org-element-property
         :raw-value (t--resolve-id-link (t-get-element "[[id:shared]]" 'link) info))
        "First")
    ($l (org-element-property
         :raw-value (t--resolve-id-link (t-get-element "[[#shared]]" 'link) info))
        "Second")
    ;; Cross-file `:id-alist' applies only to `id:' links, not `custom-id'.
    ($l (t--resolve-id-link (t-get-element "[[id:ext]]" 'link) info)
        "other.org")
    ($e!l (t--resolve-id-link (t-get-element "[[#ext]]" 'link) info)
          '(org-link-broken "ext"))
    ($e!l (t--resolve-id-link (t-get-element "[[id:missing]]" 'link) info)
          '(org-link-broken "missing"))))

(ert-deftest t--link-dispatch ()
  "Tests for `org-w3ctr--link-dispatch'."
  (let ((link (t-get-element "[[id:xyz]]" 'link)))
    ;; Default resolver rejects a cross-file id: link.
    ($e! (t--link-dispatch link nil
                           (list :id-alist '(("xyz" . "other.org"))
                                 :html-external-link-function
                                 #'t-external-link-default-function))
         'org-w3ctr-error)
    ($e!l (t--link-dispatch link "desc"
                            (list :id-alist '(("xyz" . "a#b.org"))
                                  :html-external-link-function (lambda (&rest _) 42)))
          (list 'org-w3ctr-error
                ($c "External link resolver returned 42 for id:xyz (a#b.org); "
                    "expected a URL string")))
    ;; The custom resolver receives both the literal file name and its URL.
    (let* ((seen nil)
           (seen-info nil)
           (info (list :html-link-org-files-as-html t
                       :html-extension "html"
                       :id-alist '(("xyz" . "a#b.org"))
                       :html-external-link-function
                       (lambda (type raw path opt callback-info)
                         (setq seen (list type raw path opt)
                               seen-info callback-info)
                         (concat path "#target")))))
      ($l (t--link-dispatch link "desc" info)
          "<a href=\"a%23b.html#target\">desc</a>")
      ($q seen-info info)
      ($l seen '(id "a#b.org" "a%23b.html" "xyz"))
      ($l (t--link-dispatch link nil info)
          "<a href=\"a%23b.html#target\">a#b.org</a>")))
  ;; Same-named `:ID:' and `:CUSTOM_ID:' resolve independently regardless of order.
  (dolist (heads (list ($c "* By ID\n:PROPERTIES:\n:ID: shared\n:END:\n"
                           "* By CID\n:PROPERTIES:\n:CUSTOM_ID: shared\n:END:\n")
                       ($c "* By CID\n:PROPERTIES:\n:CUSTOM_ID: shared\n:END:\n"
                           "* By ID\n:PROPERTIES:\n:ID: shared\n:END:\n")))
    (let ((out (org-export-string-as
                (concat heads "\n[[id:shared][to-id]] [[#shared][to-cid]]\n")
                'w3ctr t)))
      ($s (string-search "<a href=\"#ID-shared\">to-id</a>" out))
      ($s (string-search "<a href=\"#shared\">to-cid</a>" out))))
  ;; Unresolved links follow Org's `:with-broken-links' handling.
  ($e! (org-export-string-as "[[missing]]" 'w3ctr t) 'user-error)
  ($s (string-search "[BROKEN LINK: missing]"
                     (org-export-string-as
                      "[[missing]]" 'w3ctr t '(:with-broken-links mark))))
  ($n (string-search "missing"
                     (org-export-string-as
                      "[[missing]]" 'w3ctr t '(:with-broken-links t)))))

(ert-deftest t--link-coderef ()
  "Tests for `org-w3ctr--link-coderef'."
  (let* ((tree (with-temp-buffer
                 (insert ($c "#+name: ex\n#+begin_example\nx (ref:sc)\n"
                             "#+end_example\n"))
                 (org-mode)
                 (org-element-parse-buffer)))
         (info (list :parse-tree tree)))
    ;; The href is the defining block's id, the text is the label.
    ($l (t--link-coderef "sc" nil info)
        "<a href=\"#ex\" class=\"coderef\">sc</a>")
    ;; Percent signs and the parenthesized label are literal text.
    ($l (t--link-coderef "sc" "100% of %s (sc)" info)
        "<a href=\"#ex\" class=\"coderef\">100% of %s (sc)</a>"))
  ;; An explicit valid id on the defining block is used as the target.
  (let ((out (org-export-string-as
              ($c "#+attr__: (id custom-ex)\n#+begin_example\nx (ref:sc)\n"
                  "#+end_example\n\nSee [[(sc)]].")
              'w3ctr t)))
    ($s (string-search
         "<a href=\"#custom-ex\" class=\"coderef\">sc</a>" out)))
  ;; Explicit IDs with percent signs survive decoding in #href links.
  (let ((out (org-export-string-as
              ($c "* Head\n:PROPERTIES:\n:CUSTOM_ID: x%41\n:END:\n\n"
                  "See [[#x%41][head]], [[ex][block]], and [[(sc)]].\n\n"
                  "#+name: ex\n#+attr__: (id \"x%42\")\n"
                  "#+begin_example\nx (ref:sc)\n#+end_example\n")
              'w3ctr t)))
    ($s (string-search "<a href=\"#x%2541\">head</a>" out))
    ($s (string-search "<a href=\"#x%2542\">block</a>" out))
    ($s (string-search "<a href=\"#x%2542\" class=\"coderef\">sc</a>" out)))
  ;; Special characters in the defining block's explicit id are escaped.
  (let ((out (org-export-string-as
              ($c "#+attr__: (id \"a&b\")\n#+begin_example\nx (ref:sc)\n"
                  "#+end_example\n\nSee [[(sc)]].")
              'w3ctr t)))
    ($s (string-search "id=\"a&amp;b\"" out))
    ($s (string-search "<a href=\"#a%26b\" class=\"coderef\">sc</a>" out)))
  ;; A dangling label signals with its name.
  ($e!l (t--link-coderef "nope" nil (list :parse-tree nil))
        '(org-w3ctr-error "No example or source block defines (ref:nope)"))
  ;; White space cannot be part of an id.
  ($e!l (org-export-string-as "Intro.\n\nSee [[(a b)]]." 'w3ctr t)
        '(org-w3ctr-error "Invalid code reference label: a b at line 3"))
  ($e!l (t--link-coderef "a b" nil nil)
        '(org-w3ctr-error "Invalid code reference label: a b"))
  ;; A block whose id is explicitly suppressed cannot be a target.
  ($e!l (org-export-string-as
         ($c "#+attr_html: :id\n#+begin_example\nx (ref:sc)\n"
             "#+end_example\n\nSee [[(sc)]].")
         'w3ctr t)
        '(org-w3ctr-error
          "Code reference sc at line 6 is in a block with no id (block at line 2)"))
  ;; An unnamed block gets a generated id, and the link reuses it.
  (let* ((out (org-export-string-as
               "#+begin_example\nx (ref:sc)\n#+end_example\n\nSee [[(sc)]]."
               'w3ctr t))
         (id (and (string-match
                   "<div id=\"\\(org[0-9a-f]+\\)\" class=\"example\">" out)
                  (match-string 1 out))))
    ($s id)
    ($s (string-match-p
         ($c "<a href=\"#" (regexp-quote id)
             "\" class=\"coderef\">sc</a>")
         out))))

(ert-deftest t--link-external ()
  "Tests for `org-w3ctr--link-external'."
  ($l (t--link-external "https://example.com" "desc")
      "<a href=\"https://example.com\">desc</a>")
  ($l (t--link-external "https://example.com" nil)
      "<a href=\"https://example.com\">https://example.com</a>")
  ($l (t--link-external "a\"b&c.html" nil)
      "<a href=\"a&quot;b&amp;c.html\">a\"b&amp;c.html</a>")
  ($l (t--link-external "a\"b&c.html" "go")
      "<a href=\"a&quot;b&amp;c.html\">go</a>"))

(ert-deftest t--link-img-attrs ()
  "Tests for `org-w3ctr--link-img-attrs'."
  (let ((info (list :html-inline-images t
                    :html-inline-image-rules '(("file" . "\\.png\\'")))))
    ;; A standalone image takes the image half of its paragraph's attrs.
    ($l (t--link-img-attrs
         (t-get-element "#+attr_html: :alt Tile :class x\n[[file:a.png]]"
                        'link)
         info)
        '(("alt" . "Tile")))
    ;; An inline image's paragraph attributes belong to its <p>.
    ($n (t--link-img-attrs
         (t-get-element "#+attr_html: :alt Tile\nsee [[file:a.png]] here"
                        'link)
         info))
    ;; A clickable image: the export filter turns the description into
    ;; an image link, which finds the paragraph through the outer link.
    (with-temp-buffer
      (org-mode)
      (insert "#+attr_html: :width 4\n[[https://example.com][file:a.png]]")
      (let* ((tree (t--expand-image-links (org-element-parse-buffer) info))
             (outer (car (org-element-map tree 'link #'identity)))
             (inner (car (org-element-contents outer))))
        ($l (t--link-img-attrs inner info) '(("width" . "4")))))))

(ert-deftest t-link ()
  "Tests for `org-w3ctr-link'."
  (let ((t--fontify-last-state nil))
    (t-check-element-values
     #'t-link
     `(("[[https://example.com][desc]]"
        "<a href=\"https://example.com\">desc</a>")
       ("[[https://example.com]]"
        "<a href=\"https://example.com\">https://example.com</a>")
       ("[[file:other.org][other]]"
        "<a href=\"other.html\">other</a>")
       ("[[file:a\"b.html][go]]"
        "<a href=\"a%22b.html\">go</a>")
       ("[[file:img.png]]"
        "<img src=\"img.png\" alt=\"\">")
       ;; SVG uses <img> (unlike ox-html's <object>).
       ("[[file:diag.svg]]"
        "<img src=\"diag.svg\" alt=\"\">")
       ;; Clickable image (nested image link in description).
       ("[[https://example.com][file:img.png]]"
        ,($c "<a href=\"https://example.com\">"
             "<img src=\"img.png\" alt=\"\"></a>")
        "<img src=\"img.png\" alt=\"\">")
       ;; A standalone image takes its paragraph's image attributes.
       ("#+attr_html: :alt Tile :width 48\n[[file:img.png]]"
        "<img src=\"img.png\" alt=\"Tile\" width=\"48\">")
       ;; Custom ID and same-file ID links to a headline.
       ("* Head\n:PROPERTIES:\n:CUSTOM_ID: custom\n:END:\n\nSee [[#custom][H]]."
        "<a href=\"#custom\">H</a>")
       ("* Head\n:PROPERTIES:\n:ID: my-id\n:END:\n\nSee [[id:my-id][Head]]."
        "<a href=\"#ID-my-id\">Head</a>")
       ;; Fuzzy link to a target.
       ("A <<foo>> target. See [[foo][here]]."
        "<a href=\"#foo\">here</a>")
       ;; Fuzzy link to a named element.
       ("#+name: tab\n| a |\n\nSee [[tab][the table]]."
        "<a href=\"#tab\">the table</a>")
       ;; Radio target link.
       ("<<<radio>>>\n\nSee radio here."
        "<a href=\"#org14ee1b77\">radio</a>")
       ;; A code-reference link points at the block that defines the
       ;; label, so the block is the addressable unit.
       (,($c "#+name: ex\n#+begin_example\nx (ref:sc)\n#+end_example\n\n"
             "See [[(sc)]].")
        "<a href=\"#ex\" class=\"coderef\">sc</a>")
       (,($c "#+name: ex\n#+begin_example\nx (ref:sc)\n#+end_example\n\n"
             "See [[(sc)][ ]].")
        "<a href=\"#ex\" class=\"coderef\">sc</a>")
       (,($c "#+name: ex\n#+begin_example\nx (ref:sc)\n#+end_example\n\n"
             "See [[(sc)][@@html:<span title=\"(sc)\">@@line (sc)@@html:</span>@@]].")
        ,($c "<a href=\"#ex\" class=\"coderef\">"
             "<span title=\"(sc)\">line (sc)</span></a>"))
       ;; A source block is a target too.
       (,($c "#+name: ex\n#+begin_src text\nx (ref:sc)\n#+end_src\n\n"
             "See [[(sc)]].")
        "<a href=\"#ex\" class=\"coderef\">sc</a>"))
     t '(:with-latex verbatim))
    ;; Disabled `:html-inline-images' turns image links into <a>.
    (t-check-element-values
     #'t-link
     '(("[[file:img.png]]" "<a href=\"img.png\">img.png</a>"))
     t '(:html-inline-images nil))
    ;; Custom link protocol (match vs fall-through when export returns nil).
    (let ((org-link-parameters
           (cons `("myproto"
                   :export ,(lambda (path desc _backend _info)
                              (unless (string= path "fall")
                                (format "<span data-p=\"%s\">%s</span>"
                                        path (or desc path)))))
                 org-link-parameters)))
      (unwind-protect
          (progn
            (org-link-make-regexps)
            (t-check-element-values
             #'t-link
             '(("[[myproto:foo][bar]]" "<span data-p=\"foo\">bar</span>")
               ("[[myproto:fall][bar]]" "<a href=\"myproto:fall\">bar</a>"))
             t))
        (let ((org-link-parameters (cdr org-link-parameters)))
          (org-link-make-regexps))))
    ;; Data-URI image: the user registers the "data" link type and
    ;; adds a rule (see `org-w3ctr-inline-image-rules'); the payload
    ;; is authored, never encoded by the back-end.  alt is empty.
    (let ((org-link-parameters (cons '("data") org-link-parameters)))
      (unwind-protect
          (progn
            (org-link-make-regexps)
            (t-check-element-values
             #'t-link
             '(("[[data:image/png;base64,QUJD]]"
                "<img src=\"data:image/png;base64,QUJD\" alt=\"\">"))
             t '(:html-inline-image-rules (("data" . ".")))))
        (let ((org-link-parameters (cdr org-link-parameters)))
          (org-link-make-regexps))))))

(ert-deftest t-link-description-image-attributes ()
  "Reject interactive images only when the backend wraps them in anchors."
  (let ((click "[[https://example.org][file:a.png]]"))
    (pcase-dolist (`(,attrs ,name)
                   '(("#+attr__: (alt Demo) controls" "controls")
                     ("#+attr_html: :USEMAP #map" "usemap")
                     ("#+attr__: (usemap \"\")" "usemap")))
      (let* ((doc ($c "Intro\n\n" attrs "\n" click))
             (msg (cadr ($e! (org-export-string-as doc 'w3ctr t) 'org-w3ctr-error))))
        (dolist (part (list "<img>" name "https://example.org" "line 4"))
          ($s (string-search part msg)))
        ($n (string-search "@@d" msg)))
      ;; Without an outer link the same attributes pass through.
      ($s (string-search ($c " " name)
                         (org-export-string-as ($c attrs "\n[[file:a.png]]") 'w3ctr t))))
    (let ((html (org-export-string-as
                 ($c "#+attr__: (controls nil) (usemap nil) ismap\n" click) 'w3ctr t)))
      ($s (string-search "<a href=\"https://example.org\"><img src=\"a.png\" alt=\"\" ismap></a>"
                         html)))))

(ert-deftest t-link-description-image-dispatch ()
  "Respect custom handlers for either link and Org's broken-link policy."
  (let ((doc "#+attr_html: :usemap #map\n[[https://example.org][file:a.png]]"))
    (dolist (handled '("https" "file" nil))
      (let (calls)
        (cl-letf (((symbol-function 'org-export-custom-protocol-maybe)
                   (lambda (link desc _backend _info)
                     (let ((type (org-element-property :type link)))
                       (push type calls)
                       (when (equal type handled)
                         (if desc ($c "<span>" desc "</span>") "Tile"))))))
          (pcase handled
            ("https"
             ($s (string-search "<span><img src=\"a.png\" alt=\"\" usemap=\"#map\"></span>"
                                (org-export-string-as doc 'w3ctr t))))
            ("file"
             ($s (string-search "<a href=\"https://example.org\">Tile</a>"
                                (org-export-string-as doc 'w3ctr t))))
            (_ ($e! (org-export-string-as doc 'w3ctr t) 'org-w3ctr-error)))
          ($l calls '("https" "file"))))))
  ($s (string-search "BROKEN LINK"
                     (org-export-string-as
                      "#+attr__: controls\n[[#missing][file:a.png]]"
                      'w3ctr t '(:with-broken-links mark)))))

(ert-deftest t-link-description-data ()
  "Reject interactive data in ordinary links, including nested markup."
  (dolist (case '(("https://example.org" "")
                  ("file:doc.org" "")
                  ("#topic" "* Topic\n:PROPERTIES:\n:CUSTOM_ID: topic\n:END:\n")
                  ("id:test-id" "* Topic\n:PROPERTIES:\n:ID: test-id\n:END:\n")
                  ("target" "<<target>>\n")
                  ("(line)" "#+name: ex\n#+begin_example\nx (ref:line)\n#+end_example\n")))
    (let* ((doc (format "Intro.\n\n[[%s][See *the @@d:(span () (A () \"x\"))@@ link* here]].\n\n%s"
                        (car case) (cadr case)))
           (msg (cadr ($e! (org-export-string-as doc 'w3ctr t)
                           'org-w3ctr-error))))
      (dolist (part '("@@d" "line 3" "<a>" "link description"))
        ($s (string-search part msg)))
      ($n (string-search "ALT_TITLE" msg))))
  (dolist (case '(("(button nil \"x\")" "<button>")
                  ("(span ((TABINDEX -1)))" "tabindex")
                  ("(img ((usemap \"#m\")))" "usemap")
                  ("(video (controls))" "controls")))
    (let ((err ($e! (org-export-string-as
                     (format "[[https://example.org][@@d:%s@@]]" (car case))
                     'w3ctr t)
                    'org-w3ctr-error)))
      ($s (string-search (cadr case) (cadr err)))))
  ;; Valid forms keep their markup, including escaped text and omitted attrs.
  (let ((out (org-export-string-as
              (concat "[[https://example.org][@@d:(span ((tabindex nil)) "
                      "\"<a>\" (input ((type hidden))) (video ((controls nil))))@@]]")
              'w3ctr t)))
    ($s (string-search
         (concat "<a href=\"https://example.org\"><span>&lt;a&gt;"
                 "<input type=\"hidden\"><video></video></span></a>")
         out))))

(ert-deftest t-link-description-data-dispatch ()
  "Check the description only if the backend wraps it in an anchor."
  (let ((doc "[[https://example.org][@@d:(button () \"Go\")@@]]")
        (calls 0))
    (cl-letf (((symbol-function 'org-export-custom-protocol-maybe)
               (lambda (_link desc _backend _info)
                 (setq calls (1+ calls))
                 (concat "<span>" desc "</span>"))))
      ($s (string-search "<span><button>Go</button></span>"
                         (org-export-string-as doc 'w3ctr t))))
    ($l calls 1)
    (cl-letf (((symbol-function 'org-export-custom-protocol-maybe)
               (lambda (&rest _) (setq calls (1+ calls)) nil)))
      ($e! (org-export-string-as doc 'w3ctr t) 'org-w3ctr-error))
    ($l calls 2))
  ;; A missing destination follows Org's broken-link policy.
  (let ((html (org-export-string-as
               "[[#missing][@@d:(button)@@]] then [[https://example.org][OK]]"
               'w3ctr t '(:with-broken-links mark))))
    ($s (string-search "BROKEN LINK" html))
    ($s (string-search "<a href=\"https://example.org\">OK</a>" html))))

;;; Headline and Section

;;;; Section

(ert-deftest t-section ()
  "Tests for `org-w3ctr-section'."
  (t-check-element-values
   #'t-section
   '(("123" nil)
     ("\n\n123" nil)
     ("#+a:b\n\n123 234\n\n" nil)
     ("123\n* test\n\n456" "<p>456</p>\n" nil)
     ("* test1\n\n123 234\n\n" "<p>123 234</p>\n")
     ("* test2\n\n#+a:b\n\n456\n" "<p>456</p>\n")
     ("* test3\n\n\n\n" . nil)))
  ;; The zeroth section returns nil and stores its output in INFO.
  (let* ((sec (t-get-element "zeroth" 'section))
         (info (list :html-toc-element 'ul)))
    ($n (t-section sec "<p>567</p>\n" info))
    ($l (t--pget info :zeroth-section-output) "<p>567</p>\n"))
  ;; nil CONTENTS (all children pruned) passes through unchanged.
  ($n (t-section (t-get-element "* H\nbody" 'section) nil nil))
  ;; End-to-end: the zeroth section precedes <main>.
  ($l (org-export-string-as
       ($c "123\n* test\n:PROPERTIES:\n:CUSTOM_ID: t\n"
           ":UNNUMBERED: t\n:END:\n456")
       'w3ctr t '(:with-toc nil :html-self-link-headlines nil))
      ($c "<p>123</p>\n<main>\n<section id=\"t\">\n"
          "<h2 class=\"heading\">test</h2>\n"
          "<p>456</p>\n</section>\n</main>\n")))

;;;; Todo

(ert-deftest t--fix-class-name ()
  "Tests for `org-w3ctr--fix-class-name'."
  ($l (t--fix-class-name "TODO") "TODO")
  ($l (t--fix-class-name "a_1") "a_1")
  ($l (t--fix-class-name "WAIT-1") "WAIT_1")
  ($l (t--fix-class-name "a@b%c#d") "a_b_c_d")
  ($l (t--fix-class-name "") ""))

(ert-deftest t-todo-default-format-function ()
  "Tests for `org-w3ctr-todo-default-format-function'."
  (let ((org-done-keywords '("DONE" "DONE<X")))
    ($l (t-todo-default-format-function "WAIT-1" nil)
        "<span class=\"todo WAIT_1\">WAIT-1</span>")
    ($l (t-todo-default-format-function
         "DONE" '(:html-todo-kwd-class-prefix "p-"))
        "<span class=\"done p-DONE\">DONE</span>")
    ;; HTML-escaped DONE keyword still matches `org-done-keywords'.
    ($l (t-todo-default-format-function "DONE&lt;X" nil)
        "<span class=\"done DONE_lt_X\">DONE&lt;X</span>")))

(ert-deftest t-todo-default-format-function-headline-status ()
  "Render parsed status and escaped classes in the TOC and body."
  (let* ((doc "#+TODO: WAIT | FIN--ISH\n* FIN--ISH Example\n")
         (html (org-export-string-as
                doc 'w3ctr t
                '( :with-toc t :with-todo-keywords t :with-special-strings t
                   :html-todo-kwd-class-prefix "p\"&-")))
         (marker ($c "<span class=\"done p&quot;&amp;-FIN__x2013_ISH\">"
                     "FIN&#x2013;ISH</span>"))
         (main (string-search "<main>" html)))
    ($s main)
    ($s (string-search marker (substring html 0 main)))
    ($s (string-search marker (substring html main)))))

(ert-deftest t--todo ()
  "Tests for `org-w3ctr--todo'."
  ($n (t--todo nil nil '(:html-todo-format-function 42)))
  ($l (t--todo "WAIT" 'todo
               (list :html-todo-format-function #'t-todo-default-format-function))
      "<span class=\"todo WAIT\">WAIT</span>")
  ;; A nil option is invalid only when a TODO keyword needs formatting.
  (let ((t-todo-format-function nil))
    ($s (string-search "Plain" (org-export-string-as "* Plain" 'w3ctr t)))
    ($e! (org-export-string-as "* TODO Task" 'w3ctr t) 'org-w3ctr-error))
  (let* (seen
         (info (list :html-todo-format-function
                     (lambda (kwd options)
                       (setq seen options)
                       (concat "<b>" kwd "</b>")))))
    ($l (t--todo "A&amp;B" 'done info) "<b>A&amp;B</b>")
    ($q seen info))
  ($n (t--todo "DONE" 'done (list :html-todo-format-function #'ignore)))
  ($e!l (t--todo "WAIT" 'todo '(:html-todo-format-function 42))
        '(org-w3ctr-error "Invalid :html-todo-format-function for \"WAIT\": 42"))
  ($e!l (t--todo "WAIT" 'todo
                 (list :html-todo-format-function (lambda (_kwd _info) '(65 66))))
        (list 'org-w3ctr-error
              ($c "TODO formatter for \"WAIT\" returned (65 66); "
                  "expected HTML or nil"))))

;;;; Priority

(ert-deftest t-priority-default-format-function ()
  "Tests for `org-w3ctr-priority-default-format-function'."
  ($n (t-priority-default-format-function nil nil))
  ;; Numeric priorities end immediately before the character code for A.
  (dolist (case '((0 . "0") (64 . "64") (65 . "A") (90 . "Z")))
    ($l (t-priority-default-format-function (car case) nil)
        (format "<span class=\"priority\">[%s]</span>" (cdr case))))
  (dolist (invalid '(-1 91))
    ($e!l (t-priority-default-format-function invalid nil)
          (list 'org-w3ctr-error (format "Invalid priority value: %d" invalid)))))

(ert-deftest t--priority ()
  "Tests for `org-w3ctr--priority'."
  ($n (t--priority nil '(:html-priority-format-function 42)))
  ($l (t--priority 66 (list :html-priority-format-function
                            #'t-priority-default-format-function))
      "<span class=\"priority\">[B]</span>")
  (let* (seen
         (info (list :html-priority-format-function
                     (lambda (priority options)
                       (setq seen options)
                       (format "<i>%d</i>" priority)))))
    ($l (t--priority 66 info) "<i>66</i>")
    ($q seen info))
  ($n (t--priority 66 (list :html-priority-format-function #'ignore)))
  ($e!l (t--priority 66 '(:html-priority-format-function 42))
        '(org-w3ctr-error "Invalid :html-priority-format-function for 66: 42"))
  ($e!l (t--priority 66 (list :html-priority-format-function
                              (lambda (_priority _info) '(65 66))))
        (list 'org-w3ctr-error
              ($c "Priority formatter for 66 returned (65 66); "
                  "expected HTML or nil"))))

;;;; Tags

(ert-deftest t-tags-default-format-function ()
  "Tests for `org-w3ctr-tags-default-format-function'."
  ($n (t-tags-default-format-function nil nil))
  ($l (t-tags-default-format-function
       '("a@b" "x<&") '(:html-tag-class-prefix "p\"&-"))
      ($c "<span class=\"tag\"><span class=\"p&quot;&amp;-a_b\">a@b</span>&#xa0;"
          "<span class=\"p&quot;&amp;-x__\">x&lt;&amp;</span></span>")))

(ert-deftest t--tags ()
  "Tests for `org-w3ctr--tags'."
  ($n (t--tags nil '(:html-tags-format-function 42)))
  ($l (t--tags '("a") (list :html-tags-format-function
                            #'t-tags-default-format-function))
      "<span class=\"tag\"><span class=\"a\">a</span></span>")
  (let* (seen
         (info (list :html-tags-format-function
                     (lambda (tags options)
                       (setq seen options)
                       (string-join tags ",")))))
    ($l (t--tags '("a&b" "c") info) "a&b,c")
    ($q seen info))
  ($n (t--tags '("a") (list :html-tags-format-function #'ignore)))
  ($e!l (t--tags '("a") '(:html-tags-format-function 42))
        '(org-w3ctr-error "Invalid :html-tags-format-function for (\"a\"): 42"))
  ($e!l (t--tags '("a") (list :html-tags-format-function
                              (lambda (_tags _info) '(65 66))))
        (list 'org-w3ctr-error
              ($c "Tags formatter for (\"a\") returned (65 66); "
                  "expected HTML or nil"))))

;;;; Headline

(ert-deftest t-headline-default-format-function ()
  "Tests for `org-w3ctr-headline-default-format-function'."
  ($l (t-headline-default-format-function nil nil nil "Title" nil nil)
      "Title")
  ($l (t-headline-default-format-function
       "TODO" 'todo 65 "Title" '("a")
       (list :html-todo-format-function #'t-todo-default-format-function
             :html-priority-format-function #'t-priority-default-format-function
             :html-tags-format-function #'t-tags-default-format-function))
      ($c "<span class=\"todo TODO\">TODO</span> "
          "<span class=\"priority\">[A]</span> "
          "Title&#xa0;&#xa0;&#xa0;"
          "<span class=\"tag\"><span class=\"a\">a</span></span>"))
  ;; Blank strings from component formatters do not emit stray separators.
  (let ((empty (lambda (&rest _) "")))
    ($l (t-headline-default-format-function
         "TODO" 'todo 65 "Title" '("a")
         (list :html-todo-format-function empty
               :html-priority-format-function empty
               :html-tags-format-function empty))
        "Title")))

(ert-deftest t--build-bare-headline ()
  "Tests for `org-w3ctr--build-bare-headline'."
  (let ((fmt (lambda (todo todo-type priority text tags _info)
               (format "%s|%s|%s|%s|%s"
                       todo todo-type priority text tags))))
    (t-check-element-values
     #'t--build-bare-headline
     '(("* TODO [#A] text :x:" "TODO|todo|65|text|(x)")
       ("* DONE [#1] b :x:y:" "DONE|done|1|b|(x y)")
       ("* text" "nil|nil|nil|text|nil")
       ;; The TODO keyword goes through `org-export-data', escaping HTML.
       ("#+TODO: TODO WAIT<SEEN | DONE\n* WAIT<SEEN d"
        "WAIT&lt;SEEN|todo|nil|d|nil"))
     t (list :with-todo-keywords t :with-priority t :with-tags t
             :html-headline-format-function fmt :with-toc nil))
    ;; Disabled options suppress TODO, priority, and tags.
    (t-check-element-values
     #'t--build-bare-headline
     '(("* TODO [#A] text :x:" "nil|nil|nil|text|nil"))
     t (list :with-todo-keywords nil :with-priority nil :with-tags nil
             :html-headline-format-function fmt :with-toc nil)))
  ;; With no override, Org supplies the configured formatter.
  (t-check-element-values
   #'t--build-bare-headline
   '(("* TODO a" "<span class=\"todo TODO\">TODO</span> a"))
   t '(:with-todo-keywords t :with-toc nil))
  ;; Invalid formatter or non-string return value signals org-w3ctr-error.
  (let ((hl (t-get-element "* a" 'headline)))
    ($e! (t--build-bare-headline
          hl "a" '(:html-headline-format-function "not-a-fn"))
         'org-w3ctr-error)
    ($e! (t--build-bare-headline
          hl "a" (list :html-headline-format-function (lambda (&rest _) nil)))
         'org-w3ctr-error)
    ($e! (t--build-bare-headline
          hl "a" (list :html-headline-format-function (lambda (&rest _) 42)))
         'org-w3ctr-error)))

(ert-deftest t--build-bare-headline-tag-visibility ()
  "Pass visible tags to the headline formatter in the TOC and body."
  (pcase-dolist (`(,setting ,toc-title ,body-title)
                 '((t "Heading:one+two" "Heading:one+two")
                   (not-in-toc "Heading" "Heading:one+two")
                   (nil "Heading" "Heading")))
    (let* ((opts (list :with-toc t :with-tags setting
                       :html-self-link-headlines nil
                       :html-headline-format-function
                       (lambda (_todo _type _priority text tags _info)
                         (if tags (concat text ":" (string-join tags "+")) text))))
           (html (org-export-string-as "* Heading :one:two:" 'w3ctr t opts))
           (main (string-search "<main>" html)))
      ($s main)
      ($s (string-search (concat toc-title "</a>") (substring html 0 main)))
      ($s (string-search (concat body-title "</h2>") (substring html main))))))

(ert-deftest t--build-base-headline ()
  "Tests for `org-w3ctr--build-base-headline'."
  (t-check-element-values
   #'t--build-base-headline
   `(("* test" "test")
     ("* *bold* title" "<b>bold</b> title")
     ("* TODO test1" ,($c "<span class=\"todo org-status-TODO\">"
                          "TODO</span> test1"))
     ("* DONE test2" ,($c "<span class=\"done org-status-DONE\">"
                          "DONE</span> test2"))
     ("* [#1] test3" "<span class=\"priority\">[1]</span> test3")
     ("* [#A] test4" "<span class=\"priority\">[A]</span> test4")
     ("* test5 :a:" ,($c "test5&#xa0;&#xa0;&#xa0;<span class=\"tag\">"
                         "<span class=\"a\">a</span></span>"))
     ("* test6 :a:b" "test6 :a:b")
     ("* test6 :a:b:" ,($c "test6&#xa0;&#xa0;&#xa0;<span class="
                           "\"tag\"><span class=\"a\">a</span>&#xa0;"
                           "<span class=\"b\">b</span></span>"))
     ("* TODO [#F] test7 :tag1:tag2:"
      ,($c "<span class=\"todo org-status-TODO\">TODO</span> "
           "<span class=\"priority\">[F]</span> "
           "test7&#xa0;&#xa0;&#xa0;<span class=\"tag\">"
           "<span class=\"tag1\">tag1</span>&#xa0;"
           "<span class=\"tag2\">tag2</span></span>")))
   t '(:html-headline-format-function
       t-headline-default-format-function
       :with-todo-keywords t :with-priority t :with-tags t
       :html-todo-kwd-class-prefix "org-status-"
       :html-tags-format-function t-tags-default-format-function)))

(ert-deftest t--get-headline-hlevel ()
  "Tests for `org-w3ctr--get-headline-hlevel'."
  ($it t--get-headline-hlevel
    (cl-flet ((f (str) (t-get-parsed-elements str 'headline)))
      ;; Bare plist: :headline-offset 0, so relative = absolute level.
      ;; Inputs are rooted at level 1 to match real exports.
      (let* ((i '(:html-toplevel-hlevel 2))
             (g (lambda (h) (it h i))))
        ($l (mapcar g (f "* 123")) '(2))
        ($l (mapcar g (f "* a\n* b\n**** c\n***** d\n* e\n**** f"))
            (mapcar #'1+ '(1 1 4 5 1 4)))
        ($l (mapcar g (f "* a\n** b\n*** c\n**** d\n***** e\n****** f"))
            '(2 3 4 5 6 7)))
      ;; Boundary: 6 is the last valid value; 1, 7, and non-integers fail.
      ($l (it (car (f "* a")) '(:html-toplevel-hlevel 6)) 6)
      ($e!l (it (car (f "* a")) '(:html-toplevel-hlevel 1))
            '(org-w3ctr-error "Invalid HTML top level: 1"))
      ($e!l (it (car (f "* a")) '(:html-toplevel-hlevel 7))
            '(org-w3ctr-error "Invalid HTML top level: 7"))
      ($e!l (it (car (f "* a")) '(:html-toplevel-hlevel "2"))
            '(org-w3ctr-error "Invalid HTML top level: \"2\""))
      ($e!l (it (car (f "* a")) '(:html-toplevel-hlevel nil))
            '(org-w3ctr-error "Invalid HTML top level: nil"))
      (t-check-element-values
       't--get-headline-hlevel
       '(("** a\n** b\n" 2 2 2 2)
         ("* a\n** b\n*** c\n" 2 2 3 3 4 4)
         ("* a\n* b\n**** c\n" 2 2 5 5 2 2))
       t '( :html-toplevel-hlevel 2
            :with-toc nil)))))

(ert-deftest t--low-level-headline-p ()
  "Tests for `org-w3ctr--low-level-headline-p'."
  ($it t--low-level-headline-p
    (let ((i1 '( :html-toplevel-hlevel 2
                 :html-honor-ox-headline-levels nil))
          (i2 '( :html-toplevel-hlevel 2
                 :html-honor-ox-headline-levels t
                 :headline-levels 4))
          (i3 '( :html-toplevel-hlevel 2
                 :html-honor-ox-headline-levels t
                 :headline-levels 10)))
      (cl-flet ((f (str) (t-get-element str 'headline)))
        ;; i1
        ($l (it (f "* a") i1) nil)
        ($l (it (f "** a") i1) nil)
        ($l (it (f "*** a") i1) nil)
        ($l (it (f "**** a") i1) nil)
        ($l (it (f "***** a") i1) nil)
        ($l (it (f "****** a") i1) t)
        ;; i2
        ($l (it (f "* a") i2) nil)
        ($l (it (f "** a") i2) nil)
        ($l (it (f "*** a") i2) nil)
        ($l (it (f "**** a") i2) nil)
        ($l (it (f "***** a") i2) t)
        ($l (it (f "****** a") i2) t)
        ;; i3: :headline-levels never pushes the cutoff past h6.
        ($l (it (f "***** a") i3) nil)
        ($l (it (f "****** a") i3) t))))
  (t-check-element-values
   #'t--low-level-headline-p
   '(("* a\n** b\n*** c\n**** d\n***** e\n" nil nil nil t t)
     ("** a\n*** b\n**** c\n***** d\n****** e\n" nil nil nil t t))
   t '( :html-honor-ox-headline-levels t
        :headline-levels 3
        :with-toc nil)))

(ert-deftest t--headline-class ()
  "Tests for `org-w3ctr--headline-class'."
  ($n (t--headline-class nil))
  ($n (t--headline-class ""))
  ($n (t--headline-class "   \t  "))
  ($l (t--headline-class "note") "note")
  ($l (t--headline-class "  foo   bar-1  _baz  --custom  ")
      "foo bar-1 _baz --custom")
  ($l (t--headline-class "-neg") "-neg")
  (dolist (bad '("123" "-1a" "-" "a\"b" "a<b" "a&b" "ok 1bad" "foo.bar"))
    ($e! (t--headline-class bad) 'org-w3ctr-error)))

(ert-deftest t--low-level-list-boundary-p ()
  "Tests for `org-w3ctr--low-level-list-boundary-p'."
  (let* ((org-footnote-section "Notes")
         (heads (t-get-parsed-elements
                 "Intro\n* A\n* Notes\n* Hidden\n* B\n*** C\n** D\n"
                 'headline))
         (info (list :section-numbers t :ignore-list (list (nth 2 heads))))
         (prev #'org-export-get-previous-element)
         (next #'org-export-get-next-element))
    ($l (length heads) 6)
    ;; The leading section ends before A.  Both Org's ignored headline
    ;; and the backend's omitted footnote section disappear between A and B.
    ($q (t--low-level-list-boundary-p (nth 0 heads) t prev info) t)
    ($n (t--low-level-list-boundary-p (nth 0 heads) t next info))
    ($n (t--low-level-list-boundary-p (nth 3 heads) t prev info))
    ;; C and D share a parent but have different levels.  Both sides
    ;; of the level change must agree that a new list begins.
    ($q (t--low-level-list-boundary-p (nth 4 heads) t next info) t)
    ($q (t--low-level-list-boundary-p (nth 5 heads) t prev info) t)))

(ert-deftest t--build-low-level-headline ()
  "Tests for `org-w3ctr--build-low-level-headline'."
  ($it t--build-low-level-headline
    (cl-letf* (((symbol-function 'org-export-numbered-headline-p)
                (lambda (_h _i) t))
               ((symbol-function 't--build-base-headline)
                (lambda (_h _i) "test"))
               ((symbol-function 't--reference)
                (lambda (_h _i) "0"))
               ((symbol-function 'org-export-get-previous-element) #'ignore)
               ((symbol-function 'org-export-get-next-element) #'ignore))
      ;; Bare item: id on the <li>, text unwrapped.
      ($l (it nil nil nil)
          "<ol>\n<li id=\"0\">test</li>\n</ol>\n")
      ;; With contents: trimmed, after a <br>, </li> on its own line;
      ;; whitespace-only contents are omitted.
      ($l (it nil "a" nil)
          "<ol>\n<li id=\"0\">test<br>\na\n</li>\n</ol>\n")
      ($l (it nil "  \n\t " nil)
          "<ol>\n<li id=\"0\">test</li>\n</ol>\n")
      ;; Special characters in id are attribute-escaped.
      (cl-letf (((symbol-function 't--reference) (lambda (_h _i) "a\"b")))
        ($l (it nil nil nil)
            "<ol>\n<li id=\"a&quot;b\">test</li>\n</ol>\n"))
      ;; Classes: :HTML_CONTAINER_CLASS: on the <li>, :HTML_HEADLINE_CLASS:
      ;; wrapping the text in a <span>.
      (cl-flet ((hl (props)
                  (t-get-element
                   ($c "* x\n:PROPERTIES:\n" props ":END:\n")
                   'headline)))
        (let ((both ":HTML_CONTAINER_CLASS: cc\n:HTML_HEADLINE_CLASS: hc\n"))
          ($l (it (hl ":HTML_CONTAINER_CLASS: cc\n") nil nil)
              "<ol>\n<li id=\"0\" class=\"cc\">test</li>\n</ol>\n")
          ($l (it (hl ":HTML_HEADLINE_CLASS: hc\n") nil nil)
              "<ol>\n<li id=\"0\"><span class=\"hc\">test</span></li>\n</ol>\n")
          ($l (it (hl both) nil nil)
              ($c "<ol>\n<li id=\"0\" class=\"cc\">"
                  "<span class=\"hc\">test</span></li>\n</ol>\n"))
          ($l (it (hl both) "cont" nil)
              ($c "<ol>\n<li id=\"0\" class=\"cc\">"
                  "<span class=\"hc\">test</span><br>\n"
                  "cont\n</li>\n</ol>\n"))))))
  (cl-letf (((symbol-function 't--reference)
             (lambda (n _i &optional _b)
               (when (org-element-type-p n 'headline)
                 (org-element-property :raw-value n)))))
    (t-check-element-values
     #'t--build-low-level-headline
     `((,($c "* a\n** b\n*** c\n:PROPERTIES:\n:UNNUMBERED: t\n:END:\n"
             "*** d\n:PROPERTIES:\n:UNNUMBERED: t\n:END:\nabc\n"
             "*** e\n:PROPERTIES:\n:UNNUMBERED: t\n:END:\n")
        "<li id=\"e\">e</li>\n</ul>\n"
        "<li id=\"d\">d<br>\n<p>abc</p>\n</li>\n"
        "<ul>\n<li id=\"c\">c</li>\n")
       ;; Mixed numbered and unnumbered siblings open/close balanced lists.
       (,($c "* a\n** b\n*** c\n"
             "*** d\n:PROPERTIES:\n:UNNUMBERED: t\n:END:\n"
             "*** e\n")
        "<ol>\n<li id=\"e\">e</li>\n</ol>\n"
        "<ul>\n<li id=\"d\">d</li>\n</ul>\n"
        "<ol>\n<li id=\"c\">c</li>\n</ol>\n")
       ;; Nested low-level headlines produce a nested list.
       ("* a\n** b\n*** c\n**** d\n"
        ,($c "<ol>\n<li id=\"c\">c<br>\n"
             "<ol>\n<li id=\"d\">d</li>\n</ol>\n</li>\n</ol>\n")
        "<ol>\n<li id=\"d\">d</li>\n</ol>\n"))
     t '( :html-honor-ox-headline-levels t
          :headline-levels 2
          :html-headline-format-function
          t-headline-default-format-function)))
  ;; Invalid CSS class on a low-level headline signals org-w3ctr-error.
  ($e! (org-export-string-as
        ($c "* a\n** b\n*** c\n:PROPERTIES:\n"
            ":HTML_CONTAINER_CLASS: 1bad\n:END:\n")
        'w3ctr t '(:with-toc nil :html-honor-ox-headline-levels t
                             :headline-levels 2))
       'org-w3ctr-error))

(ert-deftest t--build-low-level-headline-footnote-sections ()
  "Omitted footnote sections never change the visible list boundaries."
  (let* ((org-footnote-section "Notes")
         (opts '( :with-toc nil :headline-levels 0 :section-numbers t
                  :html-honor-ox-headline-levels t))
         (notes "* Notes\n")
         (a "* A\n:PROPERTIES:\n:CUSTOM_ID: a\n:END:\n")
         (b "* B\n:PROPERTIES:\n:CUSTOM_ID: b\n:END:\n")
         (u "* U\n:PROPERTIES:\n:CUSTOM_ID: u\n:UNNUMBERED: t\n:END:\n")
         (v "* V\n:PROPERTIES:\n:CUSTOM_ID: v\n:UNNUMBERED: t\n:END:\n"))
    ;; Compare raw markup before an HTML parser can repair missing tags.
    (dolist (pair (list (cons a b) (cons u v) (cons a u) (cons u a)))
      (let* ((first (car pair))
             (last (cdr pair))
             (expected (org-export-string-as (concat first last) 'w3ctr t opts)))
        (dolist (doc (list (concat notes first last)
                           (concat first notes last)
                           (concat first last notes)
                           (concat notes first notes notes last notes)))
          ($l (org-export-string-as doc 'w3ctr t opts) expected))))
    ;; A referenced definition still belongs in the separate footnote list.
    (let ((out (org-export-string-as
                (concat a "Body[fn:x].\n" notes "[fn:x] Note.\n") 'w3ctr t opts)))
      ($s (string-search "</li>\n</ol>\n</main>\n<section id=\"references\">" out))
      ($s (string-search "href=\"#fn-x\"" out))
      ($s (string-search "<dt id=\"fn-x\">" out)))))

(ert-deftest t--headline-container ()
  "Tests for `org-w3ctr--headline-container'."
  (t-check-element-values
   #'t--headline-container
   '(("* abc" "section")) t '(:html-container "section"))
  (t-check-element-values
   #'t--headline-container
   '(("* abc" "article")) t '(:html-container "article"))
  (t-check-element-values
   #'t--headline-container
   '(("* abc" "div")) t '(:html-container nil))
  (t-check-element-values
   #'t--headline-container
   '(("* abc\n:PROPERTIES:\n:HTML_CONTAINER: aside\n:END:\n" "aside"))
   t '(:html-container nil))
  ;; :HTML_CONTAINER: overrides :html-container.
  (t-check-element-values
   #'t--headline-container
   '(("* abc\n:PROPERTIES:\n:HTML_CONTAINER: aside\n:END:\n" "aside"))
   t '(:html-container "section"))
  ;; Invalid tag names and non-strings signal org-w3ctr-error.
  (let ((hl (t-get-element "* abc" 'headline)))
    (dolist (bad '("" "  " "123" "-div" "div>x" "div onclick=x" div 42))
      ($e! (t--headline-container hl (list :html-container bad))
           'org-w3ctr-error)))
  (let ((hl (t-get-element
             "* abc\n:PROPERTIES:\n:HTML_CONTAINER: 1bad\n:END:\n"
             'headline)))
    ($e! (t--headline-container hl '(:html-container "section"))
         'org-w3ctr-error)))

(ert-deftest t--headline-container-export ()
  "Apply the same container rules to options and headline properties."
  (cl-flet ((render (tag via)
              (org-export-string-as
               ($c "Intro.\n\n* Title\n:PROPERTIES:\n:CUSTOM_ID: h\n"
                   (when (eq via 'property) (format ":HTML_CONTAINER: %s\n" tag))
                   ":END:\nBody.\n")
               'w3ctr t (list :with-toc nil :section-numbers nil
                              :html-container (if (eq via 'option) tag "section")))))
    (dolist (tag '("section" "article" "aside" "nav" "div" "DIV"
                   "blockquote" "figure" "fieldset" "search" "x-card" "a-b.c_d"))
      (let ((html (render tag 'option)))
        ($l html (render tag 'property))
        ($s (string-search (format "<%s id=\"h\">" tag) html))
        ($s (string-search (format "</%s>" tag) html))))
    (dolist (bad '("img" "BR" "p" "span" "h3" "main" "script" "table"
                   "header" "footer" "details" "dialog" "form"
                   "unknown" "font-face" "My-card"))
      (dolist (via '(property option))
        (let ((err ($e! (render bad via) 'org-w3ctr-error)))
          ($s (string-search bad (cadr err)))
          ($s (string-search "line 3" (cadr err))))))))

(ert-deftest t--headline-self-link ()
  "Tests for `org-w3ctr--headline-self-link'."
  ($it t--headline-self-link
    (let ((i1 '(:html-self-link-headlines t))
          (i2 '(:html-self-link-headlines nil))
          (i3 '()))
      ($l (it "0" i1) ($c "<a class=\"self-link\" href=\"#0\" "
                          "aria-label=\"Link to this section\"></a>"))
      ($l (it "0" i2) nil)
      ;; An absent :html-self-link-headlines is falsy too.
      ($l (it "0" i3) nil)
      ;; Encode special characters as part of the URL fragment.
      ($l (it "a\"&b" i1)
          ($c "<a class=\"self-link\" href=\"#a%22%26b\" "
              "aria-label=\"Link to this section\"></a>")))))

(ert-deftest t--headline-secno ()
  "Tests for `org-w3ctr--headline-secno'."
  ($it t--headline-secno
    (cl-letf (((symbol-function 'org-export-numbered-headline-p)
               (lambda (_h _i) t))
              ((symbol-function 'org-export-get-headline-number)
               (lambda (_h _i) '(1 1 4 5 1 4))))
      ($l (it nil nil) "<span class=\"secno\">1.1.4.5.1.4. </span>"))
    ;; :PROPERTIES:\n:UNNUMBERED: t\n:END:
    (t-check-element-values
     #'t--headline-secno
     '(("* a\n** b\n*** c\n"
        "<span class=\"secno\">1. </span>"
        "<span class=\"secno\">1.1. </span>"
        "<span class=\"secno\">1.1.1. </span>")
       ("* a\n** b\n\n*** c\n:PROPERTIES:\n:UNNUMBERED: t\n:END:\n"
        "<span class=\"secno\">1. </span>"
        "<span class=\"secno\">1.1. </span>" nil)
       ("* a\n** b\n:PROPERTIES:\n:UNNUMBERED: t\n:END:\n*** c\n"
        "<span class=\"secno\">1. </span>" nil nil)
       ("* a\n:PROPERTIES:\n:UNNUMBERED: t\n:END:\n** b\n*** c\n"
        nil nil nil))
     t '( :with-toc nil))))

(ert-deftest t-heading-default-format-function ()
  "Tests for `org-w3ctr-heading-default-format-function'."
  ;; Full: secno + title + self-link inside <hN class="heading ...">.
  (cl-letf* (((symbol-function 't--headline-secno)
              (lambda (_h _i) "<span class=\"secno\">1. </span>"))
             ((symbol-function 't--headline-self-link)
              (lambda (_id _i) "<a class=\"self-link\"></a>")))
    ($l (t-heading-default-format-function
         'hl "title" "h2" "id" "  cls1  cls2 " nil)
        ($c "<h2 class=\"heading cls1 cls2\">"
            "<span class=\"secno\">1. </span>title"
            "<a class=\"self-link\"></a></h2>\n"))
    ;; Author-supplied "heading" class is not duplicated.
    ($l (t-heading-default-format-function
         'hl "title" "h2" "id" "heading cls1" nil)
        ($c "<h2 class=\"heading cls1\">"
            "<span class=\"secno\">1. </span>title"
            "<a class=\"self-link\"></a></h2>\n"))
    ($e! (t-heading-default-format-function
          'hl "title" "h2" "id" "bad\"cls" nil)
         'org-w3ctr-error))
  ;; Minimal: no secno, no self-link, no extra class.
  (cl-letf* (((symbol-function 't--headline-secno) (lambda (_h _i) nil))
             ((symbol-function 't--headline-self-link)
              (lambda (_id _i) nil)))
    ($l (t-heading-default-format-function
         'hl "title" "h3" "id" nil nil)
        "<h3 class=\"heading\">title</h3>\n")))

(ert-deftest t--build-normal-headline ()
  "Tests for `org-w3ctr--build-normal-headline'."
  (let ((info (list :html-heading-format-function
                    #'t-heading-default-format-function)))
    (cl-letf (((symbol-function 't--headline-secno)
               (lambda (_h _i) "1. "))
              ((symbol-function 't--get-headline-hlevel)
               (lambda (_h _i) 2))
              ((symbol-function 't--build-base-headline)
               (lambda (_h _i) "text"))
              ((symbol-function 't--reference)
               (lambda (_h _i &optional n) "pid"))
              ((symbol-function 't--headline-container)
               (lambda (_h _i) "section"))
              ((symbol-function 't--headline-self-link)
               (lambda (_id _info) "<a href=\"#x\"></a>")))
      ($l (t--build-normal-headline nil nil info)
          ($c "<section id=\"pid\">\n"
              "<h2 class=\"heading\">1. text<a href=\"#x\"></a></h2>\n"
              "</section>\n"))
      ($l (t--build-normal-headline nil "<p>hello world</p>\n" info)
          ($c "<section id=\"pid\">\n"
              "<h2 class=\"heading\">1. text<a href=\"#x\"></a></h2>\n"
              "<p>hello world</p>\n</section>\n"))
      ;; Heading level is capped at h6.
      (cl-letf (((symbol-function 't--get-headline-hlevel)
                 (lambda (_h _i) 7)))
        ($l (t--build-normal-headline nil nil info)
            ($c "<section id=\"pid\">\n"
                "<h6 class=\"heading\">1. text<a href=\"#x\"></a></h6>\n"
                "</section>\n")))
      ;; Special characters in id are attribute-escaped.
      (cl-letf (((symbol-function 't--reference)
                 (lambda (_h _i &optional _n) "a\"b")))
        ($l (t--build-normal-headline nil nil info)
            ($c "<section id=\"a&quot;b\">\n"
                "<h2 class=\"heading\">1. text<a href=\"#x\"></a></h2>\n"
                "</section>\n")))))
  ;; :PROPERTIES:\n:UNNUMBERED:t\n:CUSTOM_ID:1\n:END:\n
  (t-check-element-values
   #'t--build-normal-headline
   `(("* a\n:PROPERTIES:\n:UNNUMBERED: t\n:CUSTOM_ID: 1\n:END:\n"
      ,($c "<section id=\"1\">\n"
           "<h2 class=\"heading\">a<a class=\"self-link\" href=\"#1\" "
           "aria-label=\"Link to this section\"></a></h2>\n</section>\n"))
     ("* a\n:PROPERTIES:\n:UNNUMBERED: t\n:CUSTOM_ID: 1\n:END:\n123456"
      ,($c "<section id=\"1\">\n"
           "<h2 class=\"heading\">a<a class=\"self-link\" href=\"#1\" "
           "aria-label=\"Link to this section\"></a></h2>\n"
           "<p>123456</p>\n</section>\n"))
     (,($c "* a\n:PROPERTIES:\n:UNNUMBERED: t\n:CUSTOM_ID: 1\n"
           ":HTML_CONTAINER_CLASS: c1  c2\n:HTML_HEADLINE_CLASS: h1\n:END:\n")
      ,($c "<section id=\"1\" class=\"c1 c2\">\n"
           "<h2 class=\"heading h1\">a"
           "<a class=\"self-link\" href=\"#1\" "
           "aria-label=\"Link to this section\"></a></h2>\n</section>\n"))))
  ;; Custom :html-heading-format-function hook and nil fallback.
  (t-check-element-values
   #'t--build-normal-headline
   '(("* a\n:PROPERTIES:\n:CUSTOM_ID: 1\n:HTML_HEADLINE_CLASS: h1\n:END:\n"
      "<section id=\"1\">\n<header>h2|1|h1|a</header>\n</section>\n"))
   t (list :with-toc nil
           :html-heading-format-function
           (lambda (_hl title h id cls _info)
             (format "<header>%s|%s|%s|%s</header>\n" h id cls title))))
  (t-check-element-values
   #'t--build-normal-headline
   `(("* a\n:PROPERTIES:\n:UNNUMBERED: t\n:CUSTOM_ID: 1\n:END:\n"
      "<section id=\"1\">\n<h2 class=\"heading\">a</h2>\n</section>\n"))
   t '(:with-toc nil :html-self-link-headlines nil))
  ;; Invalid CSS class signals org-w3ctr-error.
  ($e! (org-export-string-as
        "* a\n:PROPERTIES:\n:HTML_CONTAINER_CLASS: a\"b\n:END:\n"
        'w3ctr t '(:with-toc nil))
       'org-w3ctr-error)
  ($e! (org-export-string-as
        "* a\n:PROPERTIES:\n:HTML_HEADLINE_CLASS: 123\n:END:\n"
        'w3ctr t '(:with-toc nil))
       'org-w3ctr-error)
  ;; Invalid heading formatter or non-string return value signals org-w3ctr-error.
  ($e! (org-export-string-as
        "* a\n" 'w3ctr t
        '(:with-toc nil :html-heading-format-function "not-a-fn"))
       'org-w3ctr-error)
  ($e! (org-export-string-as
        "* a\n" 'w3ctr t
        (list :with-toc nil
              :html-heading-format-function (lambda (&rest _) nil)))
       'org-w3ctr-error)
  ($e! (org-export-string-as
        "* a\n" 'w3ctr t
        (list :with-toc nil
              :html-heading-format-function (lambda (&rest _) 42)))
       'org-w3ctr-error))

(ert-deftest t-headline ()
  "Tests for `org-w3ctr-headline'."
  ($it t-headline
    ;; Low-level headline is rendered as a list item.
    (cl-letf* (((symbol-function 't--low-level-headline-p)
                (lambda (_h _i) t))
               ((symbol-function 't--build-low-level-headline)
                (lambda (_h _c _i) "LOW"))
               ((symbol-function 't--build-normal-headline)
                (lambda (_h _c _i) "NORMAL")))
      ($l (it '(headline nil) "contents" 'info) "LOW")
      ;; nil CONTENTS (an empty headline) is forwarded as-is.
      ($l (it '(headline nil) nil 'info) "LOW"))
    ;; Normal headline is rendered as a section.
    (cl-letf* (((symbol-function 't--low-level-headline-p)
                (lambda (_h _i) nil))
               ((symbol-function 't--build-low-level-headline)
                (lambda (_h _c _i) "LOW"))
               ((symbol-function 't--build-normal-headline)
                (lambda (_h _c _i) "NORMAL")))
      ($l (it '(headline nil) "contents" 'info) "NORMAL"))
    ;; A footnote section yields nil without reaching the builders.
    (cl-letf* (((symbol-function 't--low-level-headline-p)
                (lambda (&rest _) (error "unexpected")))
               ((symbol-function 't--build-low-level-headline)
                (lambda (&rest _) (error "unexpected")))
               ((symbol-function 't--build-normal-headline)
                (lambda (&rest _) (error "unexpected"))))
      ($l (it '(headline (:footnote-section-p t)) "contents" 'info) nil)))
  ;; End-to-end: a footnote section headline is omitted from <main>.
  ($l (org-export-string-as
       "* Footnotes\n\n[fn:1] note\n"
       'w3ctr t '(:with-toc nil :with-footnotes nil))
      "<main>\n</main>\n"))

;;; Template and Inner Template

;;;; <meta> tags export.

(ert-deftest t--build-meta-entry ()
  "Tests for `org-w3ctr--build-meta-entry'."
  ($it t--build-meta-entry
    ($l (it "name" "author")
        "<meta name=\"author\">\n")
    ($l (it "name" "author" nil)
        "<meta name=\"author\">\n")
    ($l (it "property" "og:title" "My Title")
        "<meta property=\"og:title\" content=\"My Title\">\n")
    ($l (it "name" "a\"b" "100% %s")
        "<meta name=\"a&quot;b\" content=\"100% %s\">\n")
    ($l (it "name" "quote" "He said \"Hello\"")
        "<meta name=\"quote\" content=\"He said &quot;Hello&quot;\">\n")
    ($l (it "name" "chars" "a & b < c > d")
        "<meta name=\"chars\" content=\"a &amp; b &lt; c &gt; d\">\n")
    ($l (it "name" "apos" "'v1.2'")
        "<meta name=\"apos\" content=\"&apos;v1.2&apos;\">\n")))

(ert-deftest t--get-info-file-timestamp ()
  "Tests for `org-w3ctr--get-info-file-timestamp'."
  ($n (t--get-info-file-timestamp nil))
  ($n (t--get-info-file-timestamp '(:time-stamp-file nil)))
  ($s (string-match-p
       ($c "\\`[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}"
           "T[0-9]\\{2\\}:[0-9]\\{2\\}Z\\'")
       (t--get-info-file-timestamp '(:time-stamp-file t)))))

(ert-deftest t--build-viewport-options ()
  "Tests for `org-w3ctr--build-viewport-options'."
  ($n (t--build-viewport-options nil))
  (cl-flet ((f (ls) (let ((info `(:html-viewport ,ls)))
                      (t--build-viewport-options info))))
    ($l (f '(("a" ""))) nil)
    ($l (f '(("a" "b")))
        "<meta name=\"viewport\" content=\"a=b\">\n")
    ($l (f '(("a" "b") ("b" "") ("c" "d")))
        "<meta name=\"viewport\" content=\"a=b, c=d\">\n")
    ($n (f '(("a" nil) ("b" nil) ("c" "  "))))
    ($l (f '((width "  device-width  ")))
        "<meta name=\"viewport\" content=\"width=device-width\">\n")
    ($l (f '((initial-scale "1") (width nil) ("viewport-fit" "cover")))
        "<meta name=\"viewport\" content=\"initial-scale=1, viewport-fit=cover\">\n")
    ;; Malformed option, entry, key, or non-string value signals org-w3ctr-error.
    (dolist (bad `("bad"
                   ((width . "1"))
                   ((width))
                   ((width "1" "extra"))
                   ((nil "1"))
                   ((t "1"))
                   ((:width "1"))
                   ((,(intern "") "1"))
                   ((,(make-symbol "") nil))
                   (("  " "1"))
                   (("a=b" "1"))
                   (("a,b" "1"))
                   ((initial-scale 1))))
      ($e! (f bad) 'org-w3ctr-error)))
  ;; The compact default and the original five entries emit the same tag.
  (dolist (options '(nil (:html-viewport ((width "device-width")
                                          (initial-scale "1")
                                          (minimum-scale "")
                                          (maximum-scale "")
                                          (user-scalable "")))))
    (t-check-element-values
     #'t--build-viewport-options
     `(("" ,($c "<meta name=\"viewport\" content=\"width=device-width,"
                " initial-scale=1\">\n")))
     nil options)))

(ert-deftest t--get-info-title-raw ()
  "Tests for `org-w3ctr--get-info-title-raw'."
  (t-check-element-values
   #'t--get-info-title-raw
   '(("#+title: he" "he")
     ("#+title:he" "he")
     ("#+title: \t" "&lrm;")
     ("#+title: \s\s\t" "&lrm;")
     ("#+title:   3   " "3")
     ;; zero width space
     ("#+title:​" "​")
     ("#+TITLE: hello\sworld" "hello world")
     ("#+title: a & b" "a &amp; b"))))

(ert-deftest t--get-info-author ()
  "Tests for `org-w3ctr--get-info-author'."
  ($n (t--get-info-author '(:with-author nil :author "Alice")))
  ($n (t--get-info-author '(:with-author t)))
  ($n (t--get-info-author '(:with-author t :author " \t")))
  ($l (t--get-info-author '(:with-author t :author "  A & B  ")) "A & B")
  ($e! (t--get-info-author '(:with-author t :author ("Alice"))) 'org-w3ctr-error))

(ert-deftest t--get-info-author-plain-text ()
  "Preserve literal author text in metadata and in the license byline."
  (let* ((name "/Alice/ & <Bob> \"B\" [[https://example.org][Lab]] \\eqref{missing}")
         (src (concat "#+AUTHOR: /Alice/ & <Bob> \"B\"\n"
                      "#+AUTHOR: [[https://example.org][Lab]] \\eqref{missing}\n\nBody."))
         (opts '(:html-license cc-by-4.0 :with-author t :with-latex mathml-by-mathjax))
         (html (org-export-string-as src 'w3ctr nil opts)))
    (with-temp-buffer
      (org-mode)
      (insert src)
      ($l (plist-get (org-export-get-environment 'w3ctr) :author) name))
    ($s (string-search
         ($c "<meta name=\"author\" content=\"/Alice/ &amp; &lt;Bob&gt; &quot;B&quot; "
             "[[https://example.org][Lab]] \\eqref{missing}\">")
         html))
    ($s (string-search
         ($c "This work by <span class=\"mathjax_ignore\">/Alice/ &amp; &lt;Bob&gt; "
             "\"B\" [[https://example.org][Lab]] \\eqref{missing}</span> is licensed")
         html))
    (let ((hidden (org-export-string-as (concat "#+OPTIONS: author:nil\n" src)
                                        'w3ctr nil opts)))
      ($n (string-search "<meta name=\"author\"" hidden))
      ($n (string-search "This work by " hidden)))
    (let ((user-full-name "Default & Co"))
      ($s (string-search "content=\"Default &amp; Co\""
                         (org-export-string-as "Body." 'w3ctr nil opts))))))

(ert-deftest t-meta-tags-default ()
  "Tests for `org-w3ctr-meta-tags-default'."
  (let ((info-with-author '(:with-author t :author "Alice"))
        (info-with-desc '(:description "Test doc"))
        (info-with-keywords '(:keywords "org, test"))
        (info-empty '()))
    ($it t-meta-tags-default
      ($l (it info-with-author)
          '(("name" "author" "Alice") nil nil
            ("name" "generator" "Org Mode")))
      ($l (it info-with-desc)
          '(nil ("name" "description" "Test doc") nil
                ("name" "generator" "Org Mode")))
      ($l (it info-with-keywords)
          '(nil nil ("name" "keywords" "org, test")
                ("name" "generator" "Org Mode")))
      ($l (it info-empty)
          '(nil nil nil ("name" "generator" "Org Mode"))))))

(ert-deftest t--build-meta-tags ()
  "Tests for `org-w3ctr--build-meta-tags'."
  ($l (t--build-meta-tags nil) "")
  ($l (t--build-meta-tags '(:html-meta-tags (("a" "b" "test"))))
      "<meta a=\"b\" content=\"test\">\n")
  ($l (t--build-meta-tags '(:html-meta-tags (("a" "b" nil))))
      "<meta a=\"b\">\n")
  ($l (t--build-meta-tags '(:html-meta-tags (("a" "b"))))
      "<meta a=\"b\">\n")
  ($l (t--build-meta-tags '(:html-meta-tags (("CONTENT" "a") ("content" "b" nil)
                                             ("property" "og:title" "A&B"))))
      ($c "<meta content=\"a\">\n<meta content=\"b\">\n"
          "<meta property=\"og:title\" content=\"A&amp;B\">\n"))
  ($l (t--build-meta-tags '(:html-meta-tags (("a" "b" "c") nil ("d" "e" "f"))))
      ($c "<meta a=\"b\" content=\"c\">\n"
          "<meta d=\"e\" content=\"f\">\n"))
  ($l (t--build-meta-tags
       (list :html-meta-tags #'t-meta-tags-default
             :with-author t :author "Alice"))
      ($c "<meta name=\"author\" content=\"Alice\">\n"
          "<meta name=\"generator\" content=\"Org Mode\">\n"))
  ;; Export-local :html-meta-tags overrides `org-w3ctr-meta-tags'.
  (let ((html (org-export-string-as
               "Body." 'w3ctr nil
               '(:html-meta-tags (("name" "custom" "ok"))))))
    ($s (string-search "<meta name=\"custom\" content=\"ok\">" html))
    ($n (string-search "<meta name=\"generator\"" html)))
  ;; Lists and callbacks share the same checks after ASCII case folding.
  (dolist (entries '((("id" "custom")) (("ID" "title" "text"))
                     (("content" "a" "b")) (("CoNtEnT" "a" ""))))
    (dolist (spec (list entries (lambda (_info) entries)))
      ($e! (t--build-meta-tags (list :html-meta-tags spec)) 'org-w3ctr-error)))
  ;; Invalid option, return value, entry shape, or attribute name signals error.
  (dolist (bad '("bad"
                 (("a" . "b"))
                 (("only-one"))
                 (("a" "b" "c" "d"))
                 ((name "author" "Alice"))
                 (("name" 123))
                 (("name" "author" 123))
                 (("bad attr" "x" "y"))
                 (("a\"b" "x" "y"))))
    ($e! (t--build-meta-tags (list :html-meta-tags bad)) 'org-w3ctr-error))
  ($e! (t--build-meta-tags
        (list :html-meta-tags (lambda (_info) "not-a-list")))
       'org-w3ctr-error))

(ert-deftest t--build-meta-info ()
  "Tests for `org-w3ctr--build-meta-info'."
  (let ((tags '(("name" "generator" "Org Mode"))))
    (cl-letf (((symbol-function 't--get-info-file-timestamp)
               (lambda (_info) "2026-01-01T00:00Z")))
      ($l (t--build-meta-info (list :title "Test" :html-meta-tags tags))
          ($c "<!-- 2026-01-01T00:00Z -->\n"
              "<meta charset=\"utf-8\">\n"
              "<title>Test</title>\n"
              "<meta name=\"generator\" content=\"Org Mode\">\n")))
    ($l (t--build-meta-info (list :title "Test" :html-meta-tags tags))
        ($c "<meta charset=\"utf-8\">\n"
            "<title>Test</title>\n"
            "<meta name=\"generator\" content=\"Org Mode\">\n"))
    ($l (t--build-meta-info
         (list :title "Test" :html-viewport '(("a" "b")) :html-meta-tags tags))
        ($c "<meta charset=\"utf-8\">\n"
            "<meta name=\"viewport\" content=\"a=b\">\n"
            "<title>Test</title>\n"
            "<meta name=\"generator\" content=\"Org Mode\">\n"))))

;;;; Math config

(ert-deftest t-math-head-default-function ()
  "Tests for `org-w3ctr-math-head-default-function'."
  ($l (t-math-head-default-function '(:with-latex nil)) "")
  ($l (t-math-head-default-function '(:with-latex verbatim)) "")
  ($l (t-math-head-default-function
       '(:with-latex mathml-by-mathjax :html-math-head "<style>m</style>\n"))
      "<style>m</style>\n")
  ($l (t-math-head-default-function
       '(:with-latex svg-by-mathjax :html-math-head "<style>s</style>\n"))
      "<style>s</style>\n")
  ($l (t-math-head-default-function '(:with-latex svg-by-mathjax)) "")
  ($l (t-math-head-default-function
       '(:with-latex mathjax :html-mathjax-config "JX"))
      "JX")
  ;; the legacy t alias gets the MathJax config like mathjax
  ($l (t-math-head-default-function
       '(:with-latex t :html-mathjax-config "JX"))
      "JX")
  ;; an absent (or nil) config yields the empty string
  ($l (t-math-head-default-function '(:with-latex mathjax)) ""))

(ert-deftest t--build-math-config ()
  "Tests for `org-w3ctr--build-math-config'."
  (let ((f '(:html-math-head-function t-math-head-default-function)))
    ($l (t--build-math-config (append f '(:with-latex nil))) "")
    ($l (t--build-math-config
         (append f '(:with-latex mathjax :html-mathjax-config "JX")))
        "JX")
    ($l (t--build-math-config
         '(:with-latex custom :html-math-head-function (lambda (_i) "H")))
        "H")
    ($e!l (t--build-math-config '(:with-latex mathjax :html-mathjax-config "JX"))
          '(org-w3ctr-error "Invalid :html-math-head-function: nil"))
    ;; a head function may return nil; a non-string result signals
    ($l (t--build-math-config
         '(:html-math-head-function (lambda (_i) nil))) nil)
    ($e!l (t--build-math-config
           '(:html-math-head-function (lambda (_i) 42)))
          '(org-w3ctr-error "Math head function returned a non-string: 42"))
    ($e!l (t--build-math-config '(:html-math-head-function "bad"))
          '(org-w3ctr-error "Invalid :html-math-head-function: \"bad\""))))

(ert-deftest t--build-math-config-no-script-id ()
  "Keep MathJax-script available as a document ID."
  (let ((html (org-export-string-as
               "#+name: MathJax-script\n\\(x\\)" 'w3ctr nil
               '(:with-latex mathjax :html-head-include-style nil :html-include-fixup-js nil))))
    ($s (string-search "/tex-mml-chtml.js\"" html))
    ($s (string-search "<p id=\"MathJax-script\">" html))
    (with-temp-buffer
      (insert html)
      ($l (count-matches "id=\"MathJax-script\"" (point-min) (point-max)) 1))))

;;;; Rest of <head>

(ert-deftest t--use-default-style-p ()
  "Tests for `org-w3ctr--use-default-style-p'."
  ($n (t--use-default-style-p nil))
  ($s (t--use-default-style-p '(:html-head-include-style t))))

(ert-deftest t--has-math-p ()
  "Tests for `org-w3ctr--has-math-p'."
  ;; Direct counter and `:with-latex' checks on INFO.
  ($n (t--has-math-p (list :with-latex 'mathjax)))
  ($n (t--has-math-p (list :with-latex 'mathjax :html-math-count 0)))
  ($n (t--has-math-p (list :with-latex nil :html-math-count 2)))
  ($s (t--has-math-p (list :with-latex 'mathjax :html-math-count 1)))
  ;; End-to-end export: only real math fragments or environments
  ;; (including math in `#+TITLE:') inject the MathJax `<head>' config;
  ;; plain text, unclosed `$', and bare `\Users' backslashes do not.
  (cl-flet ((has-mathjax (doc)
              (and (string-search t-mathjax-config (org-export-string-as doc 'w3ctr nil))
                   t)))
    ($n (has-mathjax "123"))
    ($n (has-mathjax "$1+2"))
    ($n (has-mathjax "C:\\Users\\foo"))
    ($s (has-mathjax "$1+2$"))
    ($s (has-mathjax "\\(1+2\\)"))
    ($s (has-mathjax "\\[1+2\\]"))
    ($s (has-mathjax "\\begin{equation}\n123\n\\end{equation}"))
    ($s (has-mathjax "#+TITLE: Math $x^2$\n\nPlain body."))))

(ert-deftest t--normalize-string-or-function ()
  "Tests for `org-w3ctr--normalize-string-or-function'."
  ($l (t--normalize-string-or-function "abc") "abc\n")
  ($l (t--normalize-string-or-function "abc\n") "abc\n")
  ($l (t--normalize-string-or-function "") "")
  ($n (t--normalize-string-or-function nil))
  ($l (t--normalize-string-or-function (lambda () "fn")) "fn\n")
  ($l (t--normalize-string-or-function (lambda (a b) (format "%s:%s" a b))
                                       "x" "y")
      "x:y\n")
  ($n (t--normalize-string-or-function (lambda () nil)))
  ($e! (t--normalize-string-or-function (lambda () 42)) 'org-w3ctr-error)
  ($e! (t--normalize-string-or-function 42) 'org-w3ctr-error))

(ert-deftest t-fontify-client-head-default-function ()
  "Tests for `org-w3ctr-fontify-client-head-default-function'."
  (let ((t--fontify-client-config-cache nil)
        (reads 0))
    (cl-letf (((symbol-function 't--load-file)
               (lambda (file)
                 ($l file (file-name-concat t--dir "assets"
                                            "highlight-client.html"))
                 (cl-incf reads)
                 "bundled\n")))
      (cl-flet ((setup (value)
                  (t-fontify-client-head-default-function
                   (list :html-fontify-client-config value))))
        ($l (setup nil) "")
        ($l (setup "  custom\n") "  custom\n")
        ($e! (setup 42) 'org-w3ctr-error)
        ($l reads 0)
        ($l (setup "") "bundled\n")
        ($l (setup " \t\n") "bundled\n")
        ($l (setup "override") "override")
        ($l reads 1))))
  ;; Smoke check against the shipped highlight-client.html asset.
  (let ((asset (file-name-concat t--dir "assets" "highlight-client.html"))
        (t--fontify-client-config-cache nil))
    (when (file-readable-p asset)
      (let ((html (t-fontify-client-head-default-function
                   '(:html-fontify-client-config ""))))
        ($s (string-search "script defer src=" html))
        ($s (string-search "typeof hljs !== \"undefined\"" html))
        ($s (string-search "code[data-fontify=\"client\"]" html))
        ($q (t-fontify-client-head-default-function
             '(:html-fontify-client-config ""))
            html)))))

(ert-deftest t--build-fontify-client-head ()
  "Tests for `org-w3ctr--build-fontify-client-head'."
  ($e!l (t--build-fontify-client-head '(:html-fontify-client-config "CFG"))
        '(org-w3ctr-error "Invalid :html-fontify-client-head-function: nil"))
  ($l (t--build-fontify-client-head
       (list :html-fontify-client-config "CFG"
             :html-fontify-client-head-function
             #'t-fontify-client-head-default-function))
      "CFG")
  ($l (t--build-fontify-client-head
       (list :html-client-fontify-langs '("rust")
             :html-fontify-client-head-function
             (lambda (info)
               (mapconcat #'identity
                          (t--pget info :html-client-fontify-langs) ","))))
      "rust")
  ($n (t--build-fontify-client-head
       (list :html-fontify-client-head-function (lambda (_i) nil))))
  ($e! (t--build-fontify-client-head
        (list :html-fontify-client-head-function (lambda (_i) 42)))
       'org-w3ctr-error)
  ($e!l (t--build-fontify-client-head
         '(:html-fontify-client-head-function "bad"))
        '(org-w3ctr-error
          "Invalid :html-fontify-client-head-function: \"bad\""))
  ;; End-to-end: mixed server + client + plain blocks stay isolated, and
  ;; <head> receives the client setup only when a block uses `client'.
  (let* ((t--fontify-last-state nil)
         (opts (list :html-include-fixup-js nil
                     :html-head-include-style nil
                     :html-fontify-client-config "<!-- CLIENT-HL -->\n"))
         (mixed (org-export-string-as
                 ($c "#+options: fontify:(font-lock client)\n\n"
                     "#+begin_src emacs-lisp\n(defun f () 1)\n#+end_src\n\n"
                     "#+begin_src unknown-lang-xyz\nx = 1\n#+end_src\n\n"
                     "#+begin_src text :fontify nil\nplain\n#+end_src\n")
                 'w3ctr nil opts))
         (server-only (org-export-string-as
                       ($c "#+options: fontify:(font-lock client)\n\n"
                           "#+begin_src emacs-lisp\n(defun f () 1)\n#+end_src")
                       'w3ctr nil opts)))
    ($s (string-match-p "<!-- CLIENT-HL -->" mixed))
    ($s (string-match-p
         "<code class=\"language-unknown-lang-xyz\" data-fontify=\"client\">"
         mixed))
    ($n (string-match-p
         "<code class=\"language-emacs-lisp\" data-fontify=\"client\">"
         mixed))
    ($n (string-match-p
         "<code class=\"language-text\" data-fontify=\"client\">"
         mixed))
    ($n (string-match-p "<!-- CLIENT-HL -->" server-only))))

(ert-deftest t--build-head ()
  "Tests for `org-w3ctr--build-head'."
  (cl-letf (((symbol-function 't--build-meta-info)
             (lambda (_info) "META\n"))
            ((symbol-function 't--use-default-style-p)
             (lambda (_info) t))
            ((symbol-function 't--load-css)
             (lambda (_info) "CSS\n"))
            ((symbol-function 't--has-math-p)
             (lambda (_info) t))
            ((symbol-function 't--build-math-config)
             (lambda (_info) "MATH\n"))
            ((symbol-function 't--special-block-head)
             (lambda (_info) "CUSTOM\n")))
    ($l (t--build-head '(:html-head "H\n" :html-head-extra "E\n"))
        ($c "<head>\n" "META\n" "CSS\n" "MATH\n" "H\n" "E\n"
            "CUSTOM\n" "</head>\n")))
  (cl-letf (((symbol-function 't--build-meta-info)
             (lambda (_info) "META\n"))
            ((symbol-function 't--use-default-style-p)
             (lambda (_info) nil))
            ((symbol-function 't--has-math-p)
             (lambda (_info) nil)))
    ($l (t--build-head nil)
        ($c "<head>\n" "META\n" "</head>\n")))
  ;; :html-head can be a function of INFO
  (cl-letf (((symbol-function 't--build-meta-info)
             (lambda (_info) "META\n"))
            ((symbol-function 't--use-default-style-p)
             (lambda (_info) nil))
            ((symbol-function 't--has-math-p)
             (lambda (_info) nil)))
    ($l (t--build-head '(:html-head (lambda (_info) "FN\n")))
        ($c "<head>\n" "META\n" "FN\n" "</head>\n"))
    (let* (calls
           (info (list :html-head (lambda (i) (push (cons 'head i) calls) nil)
                       :html-head-extra (lambda (i) (push (cons 'extra i) calls) nil))))
      ($l (t--build-head info) "<head>\nMETA\n</head>\n")
      ($l (mapcar #'car (reverse calls)) '(head extra))
      (dolist (call calls) ($q (cdr call) info))))
  ;; Style, math, and client highlighting heads without trailing newlines are normalized.
  (cl-letf (((symbol-function 't--build-meta-info) (lambda (_info) "META\n"))
            ((symbol-function 't--use-default-style-p) (lambda (_info) t))
            ((symbol-function 't--load-css)
             (lambda (_info) "<link rel=\"stylesheet\" href=\"a.css\">"))
            ((symbol-function 't--has-math-p) (lambda (_info) t))
            ((symbol-function 't--build-math-config)
             (lambda (_info) "<script src=\"mjx.js\"></script>"))
            ((symbol-function 't--build-fontify-client-head)
             (lambda (_info) "<script src=\"hl.js\"></script>")))
    ($l (t--build-head '(:html-client-fontify-langs ("rust")))
        ($c "<head>\n" "META\n"
            "<link rel=\"stylesheet\" href=\"a.css\">\n"
            "<script src=\"mjx.js\"></script>\n"
            "<script src=\"hl.js\"></script>\n"
            "</head>\n"))))

;;;; Navbar

(ert-deftest t--format-home/up ()
  "Tests for `org-w3ctr--format-home/up'."
  ;; The first %s is UP, the second HOME.
  ($l (t--format-home/up "%s|%s" "u" "h") "u|h")
  ;; Links go in verbatim, without HTML escaping.
  ($l (t--format-home/up "%s %s" "<u>" "&h") "<u> &h")
  ;; A literal %% survives.
  ($l (t--format-home/up "100%% %s" "u" "h") "100% u")
  ;; A non-string FMT signals `org-w3ctr-error' with our own message.
  ($e!l (t--format-home/up nil "u" "h")
        '(org-w3ctr-error "Invalid :html-home/up-format: nil"))
  ($e!l (t--format-home/up 'foo "u" "h")
        '(org-w3ctr-error "Invalid :html-home/up-format: foo"))
  ;; `format' rejections are wrapped in `org-w3ctr-error' too.  Assert
  ;; the symbol only: the message text is `format''s own and may drift.
  ($e! (t--format-home/up "100%" "u" "h") 'org-w3ctr-error)
  ($e! (t--format-home/up "%q%s" "u" "h") 'org-w3ctr-error))

(ert-deftest t--format-legacy-navbar ()
  "Tests for `org-w3ctr--format-legacy-navbar'."
  ;; Missing and blank links both mean "no bar".
  ($n (t--format-legacy-navbar '(:html-home/up-format "%s|%s")))
  ($n (t--format-legacy-navbar '(:html-link-up " " :html-link-home "\t")))
  (let ((info '(:html-link-up "" :html-link-home "")))
    ($n (t--format-legacy-navbar info)))
  (let ((info `( :html-link-up "1" :html-link-home "2"
                 :html-home/up-format ,t-home/up-format)))
    ($l (t--format-legacy-navbar info) "\
<nav id=\"navbar\">\n <a href=\"1\"> UP </a>
 <a href=\"2\"> HOME </a>\n</nav>\n")
    (setq info (plist-put info :html-link-home ""))
    ($l (t--format-legacy-navbar info) "\
<nav id=\"navbar\">\n <a href=\"1\"> UP </a>
 <a href=\"1\"> HOME </a>\n</nav>\n")
    (setq info (plist-put info :html-link-up ""))
    (setf (plist-get info :html-link-home) "2")
    ($l (t--format-legacy-navbar info) "\
<nav id=\"navbar\">\n <a href=\"2\"> UP </a>
 <a href=\"2\"> HOME </a>\n</nav>\n"))
  ;; A custom format string: UP first, HOME second, and the result
  ;; normalized to exactly one trailing newline.
  ($l (t--format-legacy-navbar
       '(:html-link-up "u" :html-link-home "h"
                       :html-home/up-format "[%s][%s]"))
      "[u][h]\n")
  ($l (t--format-legacy-navbar
       '(:html-link-up "u" :html-link-home "h"
                       :html-home/up-format "<%s %s>\n\n\n"))
      "<u h>\n")
  ;; A bad format string errors when the bar is built, and goes
  ;; unnoticed when it is not.
  ($e! (t--format-legacy-navbar
        '(:html-link-up "u" :html-home/up-format "100%"))
       'org-w3ctr-error)
  ($n (t--format-legacy-navbar '(:html-home/up-format nil)))
  ;; Link values must be strings or nil.
  ($n (t--format-legacy-navbar '(:html-link-up nil :html-link-home nil)))
  ($e!l (t--format-legacy-navbar '(:html-link-up 42))
        '(org-w3ctr-error "Invalid :html-link-up: 42"))
  ($e!l (t--format-legacy-navbar '(:html-link-home 42))
        '(org-w3ctr-error "Invalid :html-link-home: 42"))
  ;; The safe predicates accept the nil fallback and strings.
  (dolist (sym '(t-link-home t-link-up))
    (let ((safe (get sym 'safe-local-variable)))
      ($s (funcall safe nil))
      ($s (funcall safe "https://example.com"))
      ($n (funcall safe 42))))
  (t-check-element-values
   #'t--format-legacy-navbar
   `(("#+html_link_up: https://example.com"
      ,($c "<nav id=\"navbar\">\n <a href=\"https://example.com\"> UP "
           "</a>\n <a href=\"https://example.com\"> HOME </a>\n</nav>\n"))
     ("#+html_link_home: https://a.com"
      ,($c "<nav id=\"navbar\">\n <a href=\"https://a.com\"> UP "
           "</a>\n <a href=\"https://a.com\"> HOME </a>\n</nav>\n"))
     ("#+html_link_home: a\n#+html_link_up:b"
      ,($c "<nav id=\"navbar\">\n <a href=\"b\"> UP "
           "</a>\n <a href=\"a\"> HOME </a>\n</nav>\n"))
     ("#+html_link_home: \n#+html_link_up:"
      nil)
     ;; The HTML_HOME/UP_FORMAT keyword, ox-html compatible: one line,
     ;; or several lines joined with newlines.
     (,($c "#+html_link_up: u\n#+html_link_home: h\n"
           "#+html_home/up_format: [%s][%s]")
      "[u][h]\n")
     (,($c "#+html_link_up: u\n#+html_link_home: h\n"
           "#+html_home/up_format: <nav>\n"
           "#+html_home/up_format: %s %s\n"
           "#+html_home/up_format: </nav>")
      "<nav>\nu h\n</nav>\n"))
   nil `( :html-link-up "" :html-link-home ""
          :html-link-navbar nil
          :html-home/up-format ,t-home/up-format)))

(ert-deftest t--wrap-navbar ()
  "Tests for `org-w3ctr--wrap-navbar'."
  ($l (t--wrap-navbar "") "<nav id=\"navbar\">\n</nav>\n")
  ($l (t--wrap-navbar "1") "<nav id=\"navbar\">\n1\n</nav>\n")
  ;; Content passes through verbatim; the wrapper only adds the
  ;; element and its surrounding newlines.
  ($l (t--wrap-navbar "<a href=\"u\">U</a>\n<a href=\"h\">H</a>")
      ($c "<nav id=\"navbar\">\n<a href=\"u\">U</a>\n"
          "<a href=\"h\">H</a>\n</nav>\n"))
  ;; Surrounding whitespace and newlines are trimmed: the block shape
  ;; does not depend on how the caller formats its input.  Internal
  ;; newlines are kept.
  ($l (t--wrap-navbar "a\n") "<nav id=\"navbar\">\na\n</nav>\n")
  ($l (t--wrap-navbar "\n  a\nb  \n\n") "<nav id=\"navbar\">\na\nb\n</nav>\n")
  ;; Blank input is wrapped as an empty shell.
  ($l (t--wrap-navbar "  \n ") "<nav id=\"navbar\">\n</nav>\n"))

(ert-deftest t--format-navbar-vector ()
  "Tests for `org-w3ctr--format-navbar-vector'."
  ($l "" (t--format-navbar-vector []))
  ($l (t--format-navbar-vector [("a" . "b")]) "\
<nav id=\"navbar\">
<a href=\"a\">b</a>
</nav>\n")
  ($l (t--format-navbar-vector [("a" . "b") ("c" . "d")]) "\
<nav id=\"navbar\">
<a href=\"a\">b</a>
<a href=\"c\">d</a>
</nav>\n")
  ;; Link and name go in verbatim, without HTML escaping.
  ($l (t--format-navbar-vector [("<u>" . "N")])
      "<nav id=\"navbar\">\n<a href=\"<u>\">N</a>\n</nav>\n")
  ;; An entry that is not a (URL . NAME) cons of strings is an error.
  ($e! (t--format-navbar-vector [(a . "b")]) 'org-w3ctr-error)
  ($e! (t--format-navbar-vector [("a" . b)]) 'org-w3ctr-error))

(ert-deftest t--format-navbar-list ()
  "Tests for `org-w3ctr--format-navbar-list'."
  ;; A nil list and an all-blank list both mean "no links".
  ($l (t--format-navbar-list nil nil) "")
  (cl-letf (((symbol-function 'org-export-data)
             (lambda (x _info) x))
            ((symbol-function 't--wrap-navbar)
             (lambda (x) x)))
    ($l (t--format-navbar-list '("a") nil) "a")
    ($l (t--format-navbar-list '("a" "b" "c") nil) "a\nb\nc")
    ($l (t--format-navbar-list '("a" " " "\t" "\n" "e") nil) "a\ne")
    ($l (t--format-navbar-list '(" " "\t") nil) "")))

(ert-deftest t--prepare-navbar ()
  "Tests for `org-w3ctr--prepare-navbar'."
  (let ((org-export-use-babel nil)
        (t-head-include-style nil)
        (t-include-fixup-js nil))
    (dolist (bad '((("url" . "label")) (42) (foo) ("text" nil) ((unknown nil))))
      (let* ((t-link-navbar bad)
             (err ($e! (org-export-string-as "Body." 'w3ctr) 'org-w3ctr-error)))
        ($s (string-search ":html-link-navbar" (cadr err)))
        ($s (string-search (format "%S" bad) (cadr err)))
        ($s (string-search "Body." (org-export-string-as "Body." 'w3ctr t)))
        ($s (string-search "Body." (org-export-string-as
                                    "Body." 'w3ctr nil '(:html-navbar-format-function nil))))))
    ;; A custom formatter receives the option before preparation.
    (let* ((value "[[https://example.org][Example]]")
           (seen nil)
           (t-link-navbar value)
           (t-navbar-format-function
            (lambda (info)
              (setq seen (plist-get info :html-link-navbar))
              "<nav id=\"custom\">custom</nav>")))
      ($s (string-search "<nav id=\"custom\">"
                         (org-export-string-as "Body." 'w3ctr)))
      ($l seen value))
    (let* ((value '(("u" . "n")))
           (seen nil)
           (t-link-navbar value)
           (t-navbar-format-function
            (lambda (info)
              (setq seen (plist-get info :html-link-navbar))
              "<nav id=\"custom\">custom</nav>")))
      ($s (string-search "<nav id=\"custom\">"
                         (org-export-string-as "Body." 'w3ctr)))
      ($l seen value))
    ;; Errors raised by a custom renderer keep their own identity.
    (let ((t-navbar-format-function (lambda (_info) (error "Handler failed"))))
      ($e!l (org-export-string-as "Body." 'w3ctr) '(error "Handler failed")))))

(ert-deftest t-navbar-default-format-function ()
  "Tests for `org-w3ctr-navbar-default-format-function'."
  ($it t-navbar-default-format-function
    (let ((info '(:html-link-navbar [("a" . "b")])))
      ($l (it info) "<nav id=\"navbar\">\n<a href=\"a\">b</a>\n</nav>\n"))
    (let ((info '(:html-link-navbar [("a" . "b") ("c" . "d")])))
      ($l (it info)
          ($c "<nav id=\"navbar\">\n<a href=\"a\">b</a>\n"
              "<a href=\"c\">d</a>\n</nav>\n")))
    ;; An entry that is not a (URL . NAME) cons of strings is an error.
    ($e! (it '(:html-link-navbar [(a . "b")])) 'org-w3ctr-error)
    ($e! (it '(:html-link-navbar [("a" . b)])) 'org-w3ctr-error)
    ($e! (it '(:html-link-navbar [(a . b)])) 'org-w3ctr-error)
    ;; Neither a vector nor a proper list is an error.
    ($e! (it '(:html-link-navbar "str")) 'org-w3ctr-error)
    ($e! (it '(:html-link-navbar ("a" . "b"))) 'org-w3ctr-error)
    ;; No links anywhere is "".
    ($l (it '(:html-link-navbar [])) "")
    ;; An empty vector and a blank link list fall back to the legacy bar.
    ($l (it '( :html-link-navbar [] :html-link-up "u" :html-link-home "h"
               :html-home/up-format "%s|%s"))
        "u|h\n")
    (cl-letf (((symbol-function 'org-export-data) (lambda (x _info) x)))
      ($l (it '( :html-link-navbar (" " "\t") :html-link-up "u"
                 :html-link-home "h" :html-home/up-format "%s|%s"))
          "u|h\n")))
  (t-check-element-values
   #'t-navbar-default-format-function
   `(("" ,($c "<nav id=\"navbar\">\n<a href=\"https://example.com\">"
              "example</a>\n</nav>\n")))
   nil '( :html-link-navbar [("https://example.com" . "example")]
          :html-navbar-format-function
          t-navbar-default-format-function))
  (t-check-element-values
   #'t-navbar-default-format-function
   `(("#+html_link_navbar: [[https://a.com][b]]"
      "<nav id=\"navbar\">\n<a href=\"https://a.com\">b</a>\n</nav>\n")
     ("#+html_link_navbar: [[https://a.com]]"
      ,($c "<nav id=\"navbar\">\n<a href=\"https://a.com\">"
           "https://a.com</a>\n</nav>\n"))
     (,($c "#+html_link_navbar: [[https://a.com]]\n"
           "#+html_link_navbar: [[https://b.com]]")
      ,($c "<nav id=\"navbar\">\n<a href=\"https://a.com\">"
           "https://a.com</a>\n<a href=\"https://b.com\">"
           "https://b.com</a>\n</nav>\n"))
     ("#+html_link_navbar: [[https://a.com]] [[https://b.com]]"
      ,($c "<nav id=\"navbar\">\n<a href=\"https://a.com\">"
           "https://a.com</a>\n<a href=\"https://b.com\">"
           "https://b.com</a>\n</nav>\n"))
     ("#+html_link_navbar: 1 2 3"
      "<nav id=\"navbar\">\n1 2 3\n</nav>\n")
     ("#+html_link_navbar: \n#+html_link_home: 123"
      ,($c "<nav id=\"navbar\">\n <a href=\"123\"> UP </a>\n"
           " <a href=\"123\"> HOME </a>\n</nav>\n"))
     ("#+html_link_up: 456"
      ,($c "<nav id=\"navbar\">\n <a href=\"456\"> UP </a>\n"
           " <a href=\"456\"> HOME </a>\n</nav>\n"))
     ("#+html_link_home: 123\n#+html_link_up: 456"
      ,($c "<nav id=\"navbar\">\n <a href=\"456\"> UP </a>\n"
           " <a href=\"123\"> HOME </a>\n</nav>\n")))
   nil `(:html-navbar-format-function
         t-navbar-default-format-function
         :html-link-up "" :html-link-home ""
         :html-home/up-format ,t-home/up-format)))

(ert-deftest t-navbar-default-format-function-inputs ()
  "Resolve Lisp, export, document and subtree navigation settings in order."
  (let* ((org-export-use-babel nil)
         (t-link-home "/home")
         (t-link-navbar [("/global" . "Global")])
         (opts '(:html-head-include-style nil :html-include-fixup-js nil))
         (link "[[https://example.org][Parsed]]")
         (objects (org-element-parse-secondary-string
                   link (org-element-restriction 'keyword))))
    (cl-flet ((render (doc &rest args)
                (org-export-string-as doc 'w3ctr nil (append args opts))))
      (pcase-dolist
          (`(,value ,expected)
           (list (list t-link-navbar "<a href=\"/global\">Global</a>")
                 (list [] "<a href=\"/home\"> HOME </a>")
                 (list nil "<a href=\"/home\"> HOME </a>")
                 (list objects "<a href=\"https://example.org\">Parsed</a>")
                 (list link "<a href=\"https://example.org\">Parsed</a>")))
        (let ((t-link-navbar value))
          (should (string-search expected (render "Body."))))
        (should (string-search expected (render "Body." :html-link-navbar value))))
      (let ((doc "#+HTML_LINK_NAVBAR: *File*\n#+HTML_LINK_NAVBAR: [[https://example.org][Link]]\nBody."))
        ($s (string-search "<b>File</b>\n<a href=\"https://example.org\">Link</a>"
                           (render doc :html-link-navbar [("/ext" . "Ext")]))))
      ($s (string-search "href=\"/home\"" (render "#+HTML_LINK_NAVBAR:\nBody.")))
      ($n (string-search "id=\"navbar\"" (render "Body." :html-navbar-format-function nil)))
      ($n (string-search "id=\"navbar\"" (org-export-string-as "Body." 'w3ctr t)))
      (with-temp-buffer
        (org-mode)
        (insert "#+HTML_LINK_NAVBAR: File\n* Part\n:PROPERTIES:\n"
                ":EXPORT_HTML_LINK_NAVBAR: *Subtree*\n:END:\nBody.\n")
        (goto-char (point-min))
        (forward-line 1)
        ($s (string-search "<b>Subtree</b>" (org-export-as 'w3ctr t nil nil opts)))))))

(ert-deftest t-navbar-default-format-function-org-text ()
  "Preserve Org keyword macros and export switches in navbar text."
  (let ((org-export-use-babel nil)
        (t-head-include-style nil)
        (t-include-fixup-js nil))
    (let ((doc "#+MACRO: label *Test*\n#+HTML_LINK_NAVBAR: {{{label}}}\nBody."))
      ($s (string-search "<b>Test</b>" (org-export-string-as doc 'w3ctr))))
    (let* ((text "See *label* \\(x\\)")
           (objects (org-element-parse-secondary-string
                     text (org-element-restriction 'keyword))))
      (dolist (source '(file lisp plist objects))
        (let* ((t-link-navbar (pcase source ('lisp text) ('objects objects)))
               (doc ($c "#+OPTIONS: tex:verbatim\n"
                        (when (eq source 'file) ($c "#+HTML_LINK_NAVBAR: " text "\n"))
                        "Body."))
               (options (and (eq source 'plist) (list :html-link-navbar text))))
          (should (string-search "\\(x\\)" (org-export-string-as doc 'w3ctr nil options)))))
      ;; The previous export must not have replaced the caller's math.
      ($s (org-element-map objects 'latex-fragment #'identity nil t))
      (let ((t-link-navbar objects))
        ($s (string-search t-mathjax-config (org-export-string-as "Body." 'w3ctr)))))))

;;;; CC license badges

(ert-deftest t--load-cc-svg ()
  "Tests for `org-w3ctr--load-cc-svg'."
  ;; Round-trip the real file: base64 with no line breaks, decoding
  ;; back to SVG markup.
  (let ((raw (t--load-cc-svg "by")))
    ($s (string-match-p "\\`[A-Za-z0-9+/=]+\\'" raw))
    ($s (string-match-p "<svg" (base64-decode-string raw))))
  ;; Every shipped icon reads.
  (dolist (a '("by" "cc" "nc" "nd" "pdm" "sa" "zero"))
    ($s (t--load-cc-svg a)))
  ;; A missing icon is an error.
  ($e! (t--load-cc-svg "no-such-icon") 'org-w3ctr-error))

(ert-deftest t--load-cc-svg-utf8 ()
  "Non-ASCII SVG bytes survive the base64 step."
  (let ((svg "<svg>\u00e9</svg>"))
    (cl-letf (((symbol-function 't--load-file) (lambda (_file) svg)))
      ($l (base64-decode-string (t--load-cc-svg "fake"))
          (encode-coding-string svg 'utf-8)))))

(ert-deftest t--load-cc-svg-once ()
  "Tests for `org-w3ctr--load-cc-svg-once'."
  ;; Each name is read once; repeat calls come from the cache.
  (let ((reads 0))
    (cl-letf (((symbol-function 't--load-cc-svg)
               (lambda (name) (setq reads (1+ reads)) ($c "b64:" name)))
              (t--cc-svg-cache (make-hash-table :test 'equal)))
      ($l (t--load-cc-svg-once "by") "b64:by")
      ($l (t--load-cc-svg-once "by") "b64:by")
      ($l (t--load-cc-svg-once "cc") "b64:cc")
      ($l reads 2)
      ($l (gethash "by" t--cc-svg-cache) "b64:by"))))

(ert-deftest t--build-cc-img ()
  "Tests for `org-w3ctr--build-cc-img'."
  ($l (t--build-cc-img "by" "")
      ($c "<img style=\"height:1.4em;margin-left:0.2em;"
          "vertical-align:text-bottom;\" "
          "src=\"data:image/svg+xml;base64,\" alt=\"BY\">"))
  ($l (t--build-cc-img "zero" "test")
      ($c "<img style=\"height:1.4em;margin-left:0.2em;"
          "vertical-align:text-bottom;\" "
          "src=\"data:image/svg+xml;base64,test\" alt=\"CC0\">")))

(ert-deftest t--cc-icon-names ()
  "Tests for `org-w3ctr--cc-icon-names'."
  ($l (t--cc-icon-names 'cc0) '("cc" "zero"))
  ($l (t--cc-icon-names 'public-domain-mark) '("pdm"))
  ;; Components name the icons; the version digits are dropped.
  ($l (t--cc-icon-names 'cc-by-nc-sa-4.0) '("cc" "by" "nc" "sa"))
  ($l (t--cc-icon-names 'cc-by-nc-nd-3.0) '("cc" "by" "nc" "nd"))
  ;; Non-CC entries and non-symbol values have none.
  ($n (t--cc-icon-names 'all-rights-reserved))
  ($n (t--cc-icon-names nil))
  ($n (t--cc-icon-names "cc-by-4.0"))
  ($n (t--cc-icon-names 42)))

(ert-deftest t-cc-badges-default-format-function ()
  "Tests for `org-w3ctr-cc-badges-default-format-function'."
  (cl-letf (((symbol-function 't--load-cc-svg-once)
             #'identity)
            ((symbol-function 't--build-cc-img)
             (lambda (name _base64) name)))
    ($it t-cc-badges-default-format-function
      ($l (it 'cc0 nil) "cczero")
      ($l (it 'cc-by-4.0 nil) "ccby")
      ($l (it 'cc-by-sa-4.0 nil) "ccbysa")
      ($l (it 'cc-by-nc-sa-4.0 nil) "ccbyncsa")
      ($l (it 'cc-by-nc-nd-4.0 nil) "ccbyncnd")
      ($l (it 'public-domain-mark nil) "pdm")
      ($l (it 'all-rights-reserved nil) ""))))

(ert-deftest t-license-default-format-function ()
  "Tests for `org-w3ctr-license-default-format-function'."
  (cl-letf (((symbol-function 't--get-info-author)
             (lambda (info) (plist-get info :author))))
    (cl-flet ((test (info)
                (t-license-default-format-function (copy-sequence info))))
      (let ((info (list :html-license nil)))
        ($l (test info) "Not Specified")
        (setq info (plist-put info :html-license 'all-rights-reserved))
        ($l (test info) "All Rights Reserved")
        (setq info (plist-put info :html-license 'all-rights-reversed))
        ($l (test info) "All Rights Reversed")
        (dolist (spec
                 '((cc-by-4.0 "by/4.0/" "CC BY 4.0")
                   (cc-by-nc-4.0 "by-nc/4.0/" "CC BY-NC 4.0")
                   (cc-by-nc-nd-4.0 "by-nc-nd/4.0/" "CC BY-NC-ND 4.0")
                   (cc-by-nc-sa-4.0 "by-nc-sa/4.0/" "CC BY-NC-SA 4.0")
                   (cc-by-nd-4.0 "by-nd/4.0/" "CC BY-ND 4.0")
                   (cc-by-sa-4.0 "by-sa/4.0/" "CC BY-SA 4.0")
                   (cc-by-3.0 "by/3.0/" "CC BY 3.0")
                   (cc-by-nc-3.0 "by-nc/3.0/" "CC BY-NC 3.0")
                   (cc-by-nc-nd-3.0 "by-nc-nd/3.0/" "CC BY-NC-ND 3.0")
                   (cc-by-nc-sa-3.0 "by-nc-sa/3.0/" "CC BY-NC-SA 3.0")
                   (cc-by-nd-3.0 "by-nd/3.0/" "CC BY-ND 3.0")
                   (cc-by-sa-3.0 "by-sa/3.0/" "CC BY-SA 3.0")))
          (pcase-let ((`(,sym ,path ,label) spec))
            (setq info (plist-put info :html-license sym))
            ($l (test info)
                (format ($c "This work is licensed under "
                            "<a href=\"https://creativecommons.org/"
                            "licenses/%s\">%s</a>")
                        path label))))
        (setq info (plist-put info :html-license 'cc-by-4.0))
        (setq info (plist-put info :author "test"))
        ($l (test info)
            ($c "This work by <span class=\"mathjax_ignore\">test</span> is licensed under "
                "<a href=\"https://creativecommons.org/licenses/by/4.0/\">"
                "CC BY 4.0</a>"))
        (setq info (plist-put info :html-use-cc-badges t))
        ($e!l (test info)
              '(org-w3ctr-error "Invalid :html-cc-badges-format-function: nil"))
        (setq info (plist-put info :html-cc-badges-format-function
                              #'t-cc-badges-default-format-function))
        ($l (test info)
            ($c "This work by <span class=\"mathjax_ignore\">test</span> is licensed under "
                "<a href=\"https://creativecommons.org/licenses/by/4.0/\">"
                "CC BY 4.0</a>"
                " " (t-cc-badges-default-format-function 'cc-by-4.0 nil)))
        ;; Custom :html-cc-badges-format-function hook.
        ($l (test (append (list :html-cc-badges-format-function
                                (lambda (lic _i) (format "[%s]" lic)))
                          info))
            ($c "This work by <span class=\"mathjax_ignore\">test</span> is licensed under "
                "<a href=\"https://creativecommons.org/licenses/by/4.0/\">"
                "CC BY 4.0</a> [cc-by-4.0]"))
        ;; A nil callback result omits just the icons, like an empty string.
        ($l (test (append '(:html-cc-badges-format-function ignore) info))
            (test (append '(:html-use-cc-badges nil) info)))
        ;; The public-domain tools get their own sentences.
        (setq info (plist-put info :html-license 'cc0))
        ($l (test info)
            ($c "This work by <span class=\"mathjax_ignore\">test</span> is dedicated to the public domain under "
                "<a href=\"https://creativecommons.org/publicdomain/"
                "zero/1.0/\">CC0 1.0 Universal</a>"
                " " (t-cc-badges-default-format-function 'cc0 nil)))
        (setq info (plist-put info :html-license 'public-domain-mark))
        ($l (test info)
            ($c "This work by <span class=\"mathjax_ignore\">test</span> is marked as being in the public domain ("
                "<a href=\"https://creativecommons.org/publicdomain/"
                "mark/1.0/\">Public Domain Mark 1.0</a>)"
                " " (t-cc-badges-default-format-function
                     'public-domain-mark nil)))
        ;; Invalid :html-cc-badges-format-function or return value signals error.
        ($e! (test (append '(:html-cc-badges-format-function "bad") info))
             'org-w3ctr-error)
        ($e! (test (append (list :html-cc-badges-format-function
                                 (lambda (_lic _i) 42))
                           info))
             'org-w3ctr-error)
        ;; An unknown license is an error.
        (setq info (plist-put info :html-license 'nope))
        ($e! (test info) 'org-w3ctr-error)))))

(ert-deftest t-format-public-license ()
  "Tests for `org-w3ctr-format-public-license'."
  ;; The hook from INFO is called with INFO.
  ($l (t-format-public-license
       (list :x 1 :html-license-format-function
             (lambda (info) (format "CUSTOM:%s" (plist-get info :x)))))
      "CUSTOM:1")
  ($e!l (t-format-public-license nil)
        '(org-w3ctr-error "Invalid :html-license-format-function: nil"))
  ;; Invalid hook or non-string return value signals org-w3ctr-error.
  ($e! (t-format-public-license '(:html-license-format-function "bad"))
       'org-w3ctr-error)
  ($e! (t-format-public-license
        (list :html-license-format-function (lambda (_info) nil)))
       'org-w3ctr-error)
  ($e! (t-format-public-license
        (list :html-license-format-function (lambda (_info) 42)))
       'org-w3ctr-error))

;;;; Preamble and Postamble

(ert-deftest t--build-pre/postamble ()
  "Tests for `org-w3ctr--build-pre/postamble'."
  (dolist (section '(preamble postamble))
    (let ((key (if (eq section 'preamble) :html-preamble :html-postamble))
          (flag (if (eq section 'preamble)
                    :html-include-preamble :html-include-postamble)))
      ($l (t--build-pre/postamble section (list flag t key nil)) "")
      ($l (t--build-pre/postamble
           section (list flag nil key (lambda (_i) (ert-fail "Disabled hook"))))
          "")
      (dolist (blank '(nil "" "  \n"))
        ($l (t--build-pre/postamble section (list flag t key (lambda (_i) blank)))
            ""))
      ;; A named function receives the original INFO.  Its HTML is literal.
      (let ((info (list flag t key 't-test-section)))
        (cl-letf (((symbol-function 't-test-section)
                   (lambda (received) ($q info received) "<p>%d 100%</p>")))
          ($l (t--build-pre/postamble section info) "<p>%d 100%</p>\n")))
      (dlet ((old-template "<p>%d</p>"))
        (dolist (bad '("%d" old-template []))
          ($e!l (org-export-string-as "Body." 'w3ctr nil (list key bad))
                (list 'org-w3ctr-error (format "Invalid %s: %S" section bad)))))
      ($e!l (t--build-pre/postamble section (list flag t key (lambda (_i) 42)))
            (list 'org-w3ctr-error (format "Invalid %s result: 42" section)))))
  ($e!l (t--build-pre/postamble 'other nil)
        '(org-w3ctr-error "Invalid pre/postamble type: other")))

(ert-deftest t--build-pre/postamble-switches ()
  "Document switches control output without replacing the Lisp functions."
  (let* ((pre (lambda (_info) "<p>Custom pre</p>"))
         (post (lambda (_info) "<p>Custom post</p>"))
         (t-preamble pre)
         (opts (list :html-postamble post :html-head-include-style nil
                     :html-include-fixup-js nil)))
    (dolist (show-pre '(t nil))
      (dolist (show-post '(t nil))
        (let* ((doc (format "#+OPTIONS: html-preamble:%s html-postamble:%s\nBody"
                            show-pre show-post))
               (html (org-export-string-as doc 'w3ctr nil opts)))
          ($q (and (string-search "<p>Custom pre</p>" html) t) show-pre)
          ($q (and (string-search "<p>Custom post</p>" html) t) show-post))))
    ;; Neither switch can restore a function disabled in Lisp.
    (let ((html (org-export-string-as
                 "#+OPTIONS: html-preamble:t html-postamble:t\nBody" 'w3ctr nil
                 '(:html-preamble nil :html-postamble nil))))
      ($n (string-search "<p>Custom pre</p>" html))
      ($n (string-search "<details open>" html))
      ($n (string-search "id=\"back-to-top\"" html)))
    ;; The subtree can override the file without losing either function.
    (with-temp-buffer
      (org-mode)
      (insert "#+OPTIONS: html-preamble:nil html-postamble:t\n"
              "* Part\n:PROPERTIES:\n"
              ":EXPORT_OPTIONS: html-preamble:t html-postamble:nil\n"
              ":END:\nBody\n")
      (let ((info (org-export-get-environment 'w3ctr t opts)))
        ($q (t--pget info :html-preamble) pre)
        ($q (t--pget info :html-postamble) post)
        ($q (t--pget info :html-include-preamble) t)
        ($n (t--pget info :html-include-postamble))
        ($l (t--build-pre/postamble 'preamble info) "<p>Custom pre</p>\n")
        ($l (t--build-pre/postamble 'postamble info) "")))))

(ert-deftest t--get-info-date ()
  "Tests for `org-w3ctr--get-info-date'."
  (t-check-element-values
   #'t--get-info-date
   '(("#+date: [2020-01-01]"
      "<time datetime=\"2020-01-01\">[2020-01-01]</time>")
     ("#+date: [2000-01-01] [2000-01-02]" nil)
     ("#+date: 123" nil)
     ("#+date: " nil)
     ("" nil)
     ("#+date: [2000-01-01]--[2001-01-01]"
      "<time datetime=\"2000-01-01\">[2000-01-01]</time>&#x2013;\
<time datetime=\"2001-01-01\">[2001-01-01]</time>"))))

(ert-deftest t--get-info-mtime ()
  "Tests for `org-w3ctr--get-info-mtime'."
  ;; No input file, no modification time; likewise a missing one.
  ($n (t--get-info-mtime nil))
  ($n (t--get-info-mtime '(:input-file "no/such/file")))
  ($l (t--get-info-mtime `(:input-file ,(file-name-concat
                                         t--dir "ox-w3ctr-tests.el")))
      (format-time-string
       "%FT%RZ" (file-attribute-modification-time
                 (file-attributes (file-name-concat
                                   t--dir "ox-w3ctr-tests.el")))
       t)))

(ert-deftest t-preamble-default-function ()
  "Tests for `org-w3ctr-preamble-default-function'."
  (cl-letf (((symbol-function 't--get-info-date) #'ignore)
            ((symbol-function 't--get-info-mtime) #'ignore)
            ((symbol-function 't-format-public-license) #'ignore))
    (let ((expected
           ($c "<details open>\n"
               "<summary>More details about this document</summary>\n"
               "<dl>\n"
               "<dt>Drafting to Completion / Publication:</dt> "
               "<dd>[Not Specified]</dd>\n"
               "<dt>Date of last modification:</dt> "
               "<dd>[Not Specified]</dd>\n"
               "<dt>Creation Tools:</dt> <dd>[Not Specified]</dd>\n"
               "<dt>Public License:</dt> <dd></dd>\n"
               "</dl>\n</details>\n<hr>")))
      ;; Enabled rows keep their placeholders when metadata is missing.
      ($l (t-preamble-default-function '(:with-date t :with-creator t))
          expected)
      ;; A blank creator is missing too.
      ($l (t-preamble-default-function
           '(:with-date t :with-creator t :creator "   "))
          expected)
      ;; A non-nil, non-string creator signals.
      ($e!l (t-preamble-default-function
             '(:with-date t :with-creator t :creator 42))
            '(org-w3ctr-error "Invalid :creator: 42"))))
  ;; The rows fill in when the values exist.
  (cl-letf (((symbol-function 't--get-info-date) (lambda (_i) "DATE"))
            ((symbol-function 't--get-info-mtime) (lambda (_i) "MTIME"))
            ((symbol-function 't-format-public-license)
             (lambda (_i) "LICENSE")))
    ($l (t-preamble-default-function
         '(:with-date t :with-creator t :creator "MAKER"))
        ($c "<details open>\n"
            "<summary>More details about this document</summary>\n"
            "<dl>\n"
            "<dt>Drafting to Completion / Publication:</dt> <dd>DATE</dd>\n"
            "<dt>Date of last modification:</dt> <dd>MTIME</dd>\n"
            "<dt>Creation Tools:</dt> <dd>MAKER</dd>\n"
            "<dt>Public License:</dt> <dd>LICENSE</dd>\n"
            "</dl>\n</details>\n<hr>"))))

(ert-deftest t-preamble-default-function-options ()
  "Date and creator switches independently control complete preamble rows."
  (let ((doc "#+DATE: [2020-01-01]\n#+CREATOR: MAKER\nBody.\n")
        (org-export-with-date t)
        (org-export-with-creator nil))
    (dolist (date '(nil t))
      (dolist (creator '(nil t))
        (let* ((options (format "#+OPTIONS: date:%s creator:%s\n" date creator))
               (html (org-export-string-as (concat options doc) 'w3ctr)))
          (dolist (part '("Drafting to Completion / Publication:" "2020-01-01"))
            ($q (and (string-search part html) t) date))
          (dolist (part '("Creation Tools:" "MAKER"))
            ($q (and (string-search part html) t) creator))
          ($s (string-search "Date of last modification:" html))
          ($s (string-search "Public License:" html))
          ($s (string-search "id=\"back-to-top\"" html)))))
    ;; With no document switches, use the global Org settings.
    (let ((html (org-export-string-as doc 'w3ctr)))
      ($s (string-search "2020-01-01" html))
      ($n (string-search "MAKER" html)))
    ;; A hidden date must not call the timestamp formatter.
    (let ((t-timestamp-format-function
           (lambda (&rest _) (ert-fail "Formatted a hidden date"))))
      ($n (string-search "Drafting to Completion / Publication:"
                         (org-export-string-as doc 'w3ctr nil '(:with-date nil)))))
    ;; Custom preambles still receive the original metadata.
    (let ((t-preamble (lambda (info)
                        (when (t--pget info :date)
                          (t--pget info :creator)))))
      ($s (string-search "MAKER" (org-export-string-as
                                  doc 'w3ctr nil
                                  '(:with-date nil :with-creator nil)))))))

(ert-deftest t-postamble-default-function ()
  "Tests for `org-w3ctr-postamble-default-function'."
  (let ((link (concat "<p role=\"navigation\" id=\"back-to-top\">"
                      "<a href=\"#title\"><abbr title=\"Back to Top\">\u2191"
                      "</abbr></a></p>\n")))
    ($l (t-postamble-default-function nil) link)
    ($s (string-search link (org-export-string-as "Body." 'w3ctr)))
    ($n (string-search link (org-export-string-as
                             "Body." 'w3ctr nil '(:html-postamble nil))))
    ;; The default postamble registers id="back-to-top" against collisions.
    ($e! (org-export-string-as
          "* Section\n:PROPERTIES:\n:CUSTOM_ID: back-to-top\n:END:\n"
          'w3ctr nil '(:with-toc nil))
         'org-w3ctr-error)))

;;;; TOC entry formatting

(ert-deftest t--toc-headline-secno ()
  "Tests for `org-w3ctr--toc-headline-secno'."
  (cl-letf (((symbol-function 'org-export-numbered-headline-p)
             (lambda (_h _i) t))
            ((symbol-function 'org-export-get-headline-number)
             (lambda (_h _i) '(1 1 4))))
    ($l (t--toc-headline-secno nil nil)
        "<span class=\"secno\">1.1.4</span>"))
  ;; Unnumbered headlines have no span.
  (cl-letf (((symbol-function 'org-export-numbered-headline-p)
             (lambda (_h _i) nil)))
    ($n (t--toc-headline-secno nil nil))))

(ert-deftest t--build-toc-headline ()
  "Tests for `org-w3ctr--build-toc-headline'."
  (cl-letf (((symbol-function 't--build-bare-headline)
             (lambda (_h text _i) text)))
    ;; The title goes through the TOC entry backend: a link becomes
    ;; its description, or its raw path when none is set.
    (t-check-element-values
     #'t--build-toc-headline
     '(("* Hello" "Hello")
       ("* [[https://example.com][desc]]" "desc")
       ("* [[https://example.com]]" "https://example.com"))
     nil '(:with-toc 2))
    ;; The alternative title wins over the regular one.
    (t-check-element-values
     #'t--build-toc-headline
     '(("* Regular\n:PROPERTIES:\n:ALT_TITLE: Alternative\n:END:"
        "Alternative"))
     nil '(:with-toc 2))))

(ert-deftest t-toc-headline-default-format-function ()
  "Tests for `org-w3ctr-toc-headline-default-format-function'."
  (cl-letf (((symbol-function 't--reference) (lambda (_h _i) "id"))
            ((symbol-function 't--build-toc-headline)
             (lambda (_h _i) "TITLE"))
            ((symbol-function 't--toc-headline-secno)
             (lambda (_h _i) "1.2"))
            ((symbol-function 't--low-level-headline-p)
             (lambda (_h _i) nil)))
    ($l (t-toc-headline-default-format-function nil nil)
        "<a href=\"#id\">1.2TITLE</a>"))
  ;; Low-level headlines carry no section number.
  (cl-letf (((symbol-function 't--reference) (lambda (_h _i) "id"))
            ((symbol-function 't--build-toc-headline)
             (lambda (_h _i) "TITLE"))
            ((symbol-function 't--toc-headline-secno)
             (lambda (_h _i) "1.2"))
            ((symbol-function 't--low-level-headline-p)
             (lambda (_h _i) t)))
    ($l (t-toc-headline-default-format-function nil nil)
        "<a href=\"#id\">TITLE</a>")))

;;;; Template

(ert-deftest t--hoist-svg-defs ()
  "Tests for `org-w3ctr--hoist-svg-defs'."
  ;; Fewer than two MathJax <defs> blocks: returned unchanged.
  (let ((single ($c "<svg><defs><path id=\"MJX-1-A\" d=\"M0\"></path>"
                    "</defs><use xlink:href=\"#MJX-1-A\"></use></svg>")))
    ($l (t--hoist-svg-defs "<p>plain</p>") "<p>plain</p>")
    ($l (t--hoist-svg-defs single) single))
  ;; Two or more MathJax <defs>: deduplicated, normalized, and hoisted;
  ;; non-MathJax <defs> stay untouched.
  (let* ((user (concat "<svg><defs><clipPath id=\"MJX-42-note\"></clipPath></defs>"
                       "<use href=\"#MJX-42-note\"></use></svg>"))
         (f1 ($c "<svg><defs>"
                 "<path id=\"MJX-1-A\" d=\"M1\"></path>"
                 "<path id=\"MJX-1-B\" d=\"M2\"></path>"
                 "</defs><use xlink:href=\"#MJX-1-A\"></use></svg>"))
         (f2 ($c "<svg><defs>"
                 "<path id=\"MJX-2-A\" d=\"M1\"></path>"
                 "<path id=\"MJX-2-C\" d=\"M3\"></path>"
                 "</defs><use xlink:href=\"#MJX-2-A\"></use>"
                 "<use href=\"#MJX-2-C\"></use></svg>"))
         (out (t--hoist-svg-defs (concat user f1 f2))))
    ($l out
        ($c "<svg aria-hidden=\"true\" width=\"0\" height=\"0\" "
            "style=\"position:absolute;overflow:hidden\"><defs>"
            "<path id=\"MJX-0-A\" d=\"M1\"></path>"
            "<path id=\"MJX-0-B\" d=\"M2\"></path>"
            "<path id=\"MJX-0-C\" d=\"M3\"></path>"
            "</defs></svg>\n"
            user
            "<svg><use xlink:href=\"#MJX-0-A\"></use></svg>"
            "<svg><use xlink:href=\"#MJX-0-A\"></use>"
            "<use href=\"#MJX-0-C\"></use></svg>"))
    ;; Comments and <script> blocks are opaque in both hoisting passes.
    (let* ((cmt ($c "<!-- <defs><path id=\"MJX-9-Z\" d=\"M9\"></path></defs>"
                    "<use href=\"#MJX-1-A\"></use> -->"))
           (scr ($c "<script>const s = '<defs><path id=\"MJX-8-Y\" d=\"M8\">"
                    "</path></defs><use href=\"#MJX-2-C\"></use>';</script>")))
      ;; One real <defs> plus commented/script ones stays below limit.
      ($l (t--hoist-svg-defs (concat cmt scr f1))
          (concat cmt scr f1))
      ;; With two real <defs>, opaque regions stay untouched.
      (let ((hoisted (t--hoist-svg-defs (concat cmt scr f1 f2))))
        ($s (string-search cmt hoisted))
        ($s (string-search scr hoisted))))))

(ert-deftest t--latex-finalize-body-emitted-targets ()
  "Register only surviving equation targets, once per row of a formula."
  (let ((opts '(:with-latex mathml-by-mathjax))
        (heading "* A\n:PROPERTIES:\n:CUSTOM_ID: mjx-eqn:a\n:END:\n")
        (formula "Text \\(x\\).\n")
        info)
    (cl-letf (((symbol-function 't--render-math-document)
               (lambda (_entries _mode export-info)
                 (setq info export-info)
                 ["<math><mtd id=\"mjx-eqn:a\"/><mtd id=\"mjx-eqn:b\"/></math>"])))
      ;; A callback can change how an id is escaped or repeat the formula.
      (let ((org-export-filter-latex-fragment-functions
             (list (lambda (html _backend _info)
                     (concat (string-replace "mjx-eqn:a" "mjx-eqn&colon;a" html)
                             html)))))
        (let ((out (org-export-string-as formula 'w3ctr t opts)))
          ($s (string-search "mjx-eqn&colon;a" out))
          ($n (string-search "data-org-eqtarget" out))
          (dolist (id '("mjx-eqn:a" "mjx-eqn:b"))
            ($e!l (t--register-id 'other id info)
                  (list 'org-w3ctr-error (format "Duplicate HTML id %S" id)))))
        ($e!l (org-export-string-as (concat heading formula) 'w3ctr t opts)
              '(org-w3ctr-error "Duplicate HTML id \"mjx-eqn:a\"")))
      ;; The batch still contains the formula when a filter drops its HTML.
      (let ((org-export-filter-latex-fragment-functions
             (list (lambda (_html _backend _info) ""))))
        ($s (string-search "id=\"mjx-eqn:a\""
                           (org-export-string-as (concat heading formula)
                                                 'w3ctr t opts)))
        ($l (t--register-id 'other "mjx-eqn:b" info) "mjx-eqn:b")))))

(ert-deftest t--latex-finalize-body-collisions-live ()
  "Reject real MathML and SVG targets that collide with author IDs."
  (t-test-with-jstools "mathjax"
    (let ((math (concat "\\begin{align}\n"
                        "x &= 1 \\label{foo}\\\\\n"
                        "y &= 2 \\label{例}\n"
                        "\\end{align}\n"))
          (heading "* A\n:PROPERTIES:\n:CUSTOM_ID: mjx-eqn:foo\n:END:\n")
          (block "#+NAME: mjx-eqn:例\n#+begin_example\nx\n#+end_example\n"))
      (dolist (mode '(mathml-by-mathjax svg-by-mathjax))
        (let ((opts (list :with-latex mode)))
          ($e!l (org-export-string-as (concat heading math) 'w3ctr nil opts)
                '(org-w3ctr-error "Duplicate HTML id \"mjx-eqn:foo\""))
          ($e!l (org-export-string-as (concat math "\n" block) 'w3ctr t opts)
                '(org-w3ctr-error "Duplicate HTML id \"mjx-eqn:例\""))
          ($s (string-search
               "id=\"mjx-eqn:free\""
               (org-export-string-as
                (concat (string-replace "foo" "free" heading) math)
                'w3ctr nil opts))))))))

(ert-deftest t-inner-template ()
  "Tests for `org-w3ctr-inner-template'."
  ;; Assembly order: zeroth section, TOC, <main>, footnote section.
  (cl-letf (((symbol-function 't--build-table-of-contents)
             (lambda (_i) "TOC\n"))
            ((symbol-function 't--footnote-section)
             (lambda (_i) "FN\n")))
    ($l (t-inner-template "BODY\n" '(:zeroth-section-output "Z\n"))
        "Z\nTOC\n<main>\nBODY\n</main>\nFN\n"))
  ;; nil CONTENTS and a nil zeroth section concatenate as empty.
  (cl-letf (((symbol-function 't--build-table-of-contents)
             (lambda (_i) ""))
            ((symbol-function 't--footnote-section)
             (lambda (_i) nil)))
    ($l (t-inner-template nil nil) "<main>\n</main>\n"))
  ;; The zeroth section lands before the table of contents, and a
  ;; document without one does not inherit the previous export's.
  (let ((with (org-export-string-as "ZEROTH\n\n* H\nbody" 'w3ctr nil))
        (without (org-export-string-as "* H\nbody" 'w3ctr nil)))
    ($s (string-match-p "ZEROTH" with))
    ($n (string-match-p "ZEROTH" without)))
  ;; The zeroth section's property drawer is dropped, not rendered.
  (let ((out (org-export-string-as
              ($c ":PROPERTIES:\n:HTML_CONTAINER: aside\n:END:\n\n"
                  "zeroth\n\n* H\nbody")
              'w3ctr nil)))
    ($s (string-match-p "zeroth" out))
    ($n (string-match-p "HTML_CONTAINER" out)))
  ;; `svg-by-mathjax' hoists duplicate MathJax <defs> when math was emitted.
  (cl-letf (((symbol-function 't--build-table-of-contents)
             (lambda (_i) ""))
            ((symbol-function 't--footnote-section)
             (lambda (_i) "")))
    (let* ((f1 ($c "<svg><defs><path id=\"MJX-1-X\" d=\"M1\"></path></defs>"
                   "<use xlink:href=\"#MJX-1-X\"></use></svg>"))
           (f2 ($c "<svg><defs><path id=\"MJX-2-X\" d=\"M1\"></path></defs>"
                   "<use xlink:href=\"#MJX-2-X\"></use></svg>"))
           (out (t-inner-template
                 (concat f1 f2)
                 '( :with-latex svg-by-mathjax :html-math-count 2
                    :export-options (body-only)))))
      ($s (string-prefix-p "<svg aria-hidden=\"true\" " out))
      ($s (string-match-p "id=\"MJX-0-X\"" out))
      ($n (string-match-p "MJX-[12]-X" out)))))

(ert-deftest t--logo-image-link ()
  "Tests for `org-w3ctr--logo-image-link'."
  (let* ((info '(:html-inline-image-rules (("file" . "\\.logo\\'"))))
         (image (t-get-element "[[file:brand.logo]]" 'link))
         (outer (t-get-element "[[https://example.org][file:brand.logo]]" 'link)))
    ($q (t--logo-image-link (list " " image "\t") info) image)
    (let ((copy (t--logo-image-link (list outer) info)))
      ($s (org-element-type-p (car (org-element-contents copy)) 'link))
      ($s (stringp (car (org-element-contents outer)))))
    ($e! (t--logo-image-link (list image image) info) 'org-w3ctr-error)
    ($e! (t--logo-image-link '(42) info) 'org-w3ctr-error)))

(ert-deftest t--logo-source-p ()
  "Tests for `org-w3ctr--logo-source-p'."
  (dolist (src '("LOGO.SVG" "assets/brand" "../a.png?v=1" "/img?id=2"
                 "https://[::1]/logo" "data:image/png;base64,AA=="
                 "C:/foo/logo.svg" "C:\\foo\\logo.svg"))
    ($s (t--logo-source-p src)))
  (dolist (src '("word" "some words" "[[./a.svg]]" "[[url][file:./a.svg]]"
                 "file:./a.svg" "./a.svg ./b.svg" "$x/y$" "\\(x/y\\)"
                 "C:logo.svg"))
    ($n (t--logo-source-p src))))

(ert-deftest t--render-logo-link ()
  "Tests for `org-w3ctr--render-logo-link'."
  (let* ((link (t-get-element "[[file:brand.svg]]" 'link))
         (cache (make-hash-table :test 'eq))
         (info (list :html-inline-images nil :exported-data cache
                     :html-inline-image-rules t-inline-image-rules
                     :back-end (org-export-get-backend 'w3ctr)
                     :translate-alist (org-export-get-all-transcoders 'w3ctr))))
    ;; Reusing a body node must not reuse or replace its cached output.
    (puthash link "body" cache)
    ($l (t--render-logo-link link info) "<img src=\"brand.svg\" alt=\"\">")
    ($q (t--pget info :exported-data) cache)
    ($l (org-export-data link info) "body")
    ($n (t--pget info :html-inline-images))
    (cl-letf (((symbol-function 'org-export-data)
               (lambda (_link _info) (t-error "Logo failed"))))
      ($e!l (t--render-logo-link link info) '(org-w3ctr-error "Logo failed")))
    ($q (t--pget info :exported-data) cache)
    ($n (t--pget info :html-inline-images))))

(ert-deftest t-logo-default-format-function ()
  "Tests for `org-w3ctr-logo-default-format-function'."
  ($l (t-logo-default-format-function nil) "")
  ($l (t-logo-default-format-function '(:html-logo "  ")) "")
  ($l (t-logo-default-format-function '(:html-logo "./logo.svg"))
      "<div class=\"logo\">\n<img src=\"./logo.svg\" alt=\"\">\n</div>\n")
  ($e! (t-logo-default-format-function '(:html-logo 42)) 'org-w3ctr-error)
  ;; End-to-end: plain image link and clickable image link via #+HTML_LOGO:.
  (let ((opts (list :html-include-fixup-js nil
                    :html-head-include-style nil)))
    (let ((out (org-export-string-as
                "#+title: T\n#+html_logo: [[./logo.svg]]\n\nbody"
                'w3ctr nil opts)))
      ($s (string-match-p
           ($c "<div class=\"head\">\n<div class=\"logo\">\n"
               "<img src=\"\\./logo\\.svg\" alt=\"\">\n</div>\n"
               "<h1 id=\"title\">")
           out)))
    (let ((out (org-export-string-as
                ($c "#+title: T\n"
                    "#+html_logo: [[https://example.com][file:./logo.svg]]\n"
                    "\nbody")
                'w3ctr nil opts)))
      ($s (string-match-p
           ($c "<div class=\"logo\">\n<a href=\"https://example\\.com\">"
               "<img src=\"\\./logo\\.svg\" alt=\"\"></a>\n</div>\n")
           out)))
    ;; Org, Customize and per-export options share the same syntax.
    (dolist (case '(("./logo.svg" "./logo.svg")
                    ("brand_v2.svg?v=1&size=2" "brand_v2.svg?v=1&amp;size=2")
                    ("https://example.org/image?id=123" "https://example.org/image?id=123")))
      (let ((t-logo (car case))
            (img (format "<img src=\"%s\" alt=\"\">" (cadr case))))
        ($s (string-search img (org-export-string-as "Body." 'w3ctr nil opts)))
        (let ((t-logo nil))
          ($s (string-search img (org-export-string-as
                                  "Body." 'w3ctr nil (cons :html-logo (cons (car case) opts)))))
          ($s (string-search img (org-export-string-as
                                  (concat "#+HTML_LOGO: " (car case) "\n\nBody.")
                                  'w3ctr nil opts))))))
    ;; Org macros expand in the file keyword, for bare sources and links.
    (dolist (macro '("./logo.svg" "[[./logo.svg]]"))
      (let ((out (org-export-string-as
                  ($c "#+MACRO: logo " macro
                      "\n#+HTML_LOGO: {{{logo}}}\n\nBody.")
                  'w3ctr nil opts)))
        ($s (string-search "<img src=\"./logo.svg\" alt=\"\">" out))))
    ;; An explicitly empty file keyword overrides the configured logo.
    (let ((t-logo "./from-lisp.svg"))
      ($n (string-search "class=\"logo\""
                         (org-export-string-as "#+HTML_LOGO:\nBody." 'w3ctr nil opts))))
    ;; Reject malformed logos before handing any of their nodes to MathJax.
    (dolist (value '("ordinary text" "$x/y$" "\\(x\\)" "[[./notes.txt]]"
                     "[[./a.svg]] [[./b.svg]]" "[[./a.svg]] extra"
                     "[[./a.svg][A]]" "[[https://example.org][\\(x\\)]]"
                     "[[https://example.org][file:a\\(x\\).svg]]"))
      (let ((err ($e! (org-export-string-as
                       (concat "#+HTML_LOGO: " value "\n\nBody.") 'w3ctr nil
                       (append '(:with-latex mathml-by-mathjax) opts))
                      'org-w3ctr-error)))
        ($s (string-search "Invalid HTML_LOGO: expected one image link" (cadr err)))
        ($s (string-search value (cadr err)))))
    ;; A nil `:html-logo-format-function' suppresses the logo.
    (let ((out (org-export-string-as
                "#+title: T\n#+html_logo: [[./logo.svg]]\n\nbody"
                'w3ctr nil (cons :html-logo-format-function (cons nil opts)))))
      ($n (string-match-p "class=\"logo\"" out)))))

(ert-deftest t-logo-default-format-function-drive-paths ()
  "Encode literal drive paths once and leave URL schemes alone."
  (pcase-dolist (`(,input ,expected)
                 '(("C:/foo/logo.svg" "file:///C:/foo/logo.svg")
                   ("d:\\foo#1\\logo%20.svg" "file:///d:/foo%231/logo%2520.svg")
                   ("C:/\u56fe/logo.svg" "file:///C:/%E5%9B%BE/logo.svg")
                   ("x://example.org/logo.svg" "x://example.org/logo.svg")))
    (let ((out (org-export-string-as
                (concat "#+HTML_LOGO: " input "\n\nBody.") 'w3ctr nil
                '(:html-head-include-style nil :html-include-fixup-js nil))))
      ($s (string-search (format "<img src=\"%s\" alt=\"\">" expected) out)))))

(ert-deftest t-logo-default-format-function-translation ()
  "Translate an Org image link in a logo keyword exactly once."
  (let* ((calls nil)
         (org-link-translation-function
          (lambda (type path)
            (when (equal type "file")
              (push path calls)
              (cons type (concat "assets/" path)))))
         (html (org-export-string-as
                "#+MACRO: logo [[file:icon.png]]\n#+HTML_LOGO: {{{logo}}}\nBody."
                'w3ctr nil '(:html-head-include-style nil :html-include-fixup-js nil))))
    ($l calls '("icon.png"))
    ($s (string-search "<img src=\"assets/icon.png\" alt=\"\">" html))))

(ert-deftest t-logo-default-format-function-inline-images ()
  "The explicit logo remains an image when body images become links."
  (let ((logo "[[https://example.org][file:brand.svg]]")
        (img "<img src=\"brand.svg\" alt=\"\">")
        (t-head-include-style nil)
        (t-include-fixup-js nil))
    (dolist (images '(nil t))
      (dolist (source '(file lisp plist objects))
        (let* ((t-logo (and (eq source 'lisp) logo))
               (doc ($c (format "#+OPTIONS: html-inline-images:%s\n" images)
                        (when (eq source 'file) ($c "#+HTML_LOGO: " logo "\n"))
                        "[[file:body.svg]]"))
               (opts (pcase source
                       ('plist (list :html-logo logo))
                       ('objects (list :html-logo (list (t-get-element logo 'link))))))
               (out (org-export-string-as doc 'w3ctr nil opts)))
          (should (string-search ($c "<a href=\"https://example.org\">" img "</a>") out))
          (should (string-search (if images "<img src=\"body.svg\""
                                   "<a href=\"body.svg\">body.svg</a>")
                                 out)))))
    (let ((t-inline-images nil))
      (dolist (value '("brand.svg" "[[file:brand.svg]]"))
        ($s (string-search img (org-export-string-as
                                "Body." 'w3ctr nil (list :html-logo value)))))
      ($n (string-search "class=\"logo\""
                         (org-export-string-as
                          "Body." 'w3ctr nil
                          (list :html-logo logo :html-logo-format-function #'ignore)))))))

(ert-deftest t--build-title ()
  "Tests for `org-w3ctr--build-title'."
  (cl-letf (((symbol-function 'org-export-data) (lambda (d _i) d)))
    ;; A missing :with-title means no block at all.
    ($n (t--build-title '(:title "T")))
    ;; The title and the subtitle paragraph.
    ($l (t--build-title '(:with-title t :title "T" :subtitle "S"))
        "<h1 id=\"title\">T</h1>\n<p id=\"w3c-state\">S</p>\n")
    ;; A blank title keeps the anchor with an invisible mark, and a
    ;; blank subtitle emits no paragraph.
    ($l (t--build-title '(:with-title t :title "  " :subtitle ""))
        "<h1 id=\"title\">&lrm;</h1>\n")))

(ert-deftest t--load-fixup-js ()
  "Tests for `org-w3ctr--load-fixup-js'."
  ;; A non-whitespace cache is returned without touching `org-w3ctr--load-file'.
  (let ((t--fixup-js-cache "<script>cached</script>"))
    ($l (t--load-fixup-js) "<script>cached</script>"))
  ;; An empty cache is refilled from the asset and stored.
  (cl-letf (((symbol-function 't--load-file) (lambda (_file) "JS")))
    (let ((t--fixup-js-cache nil))
      ($l (t--load-fixup-js) "<script>\nJS\n</script>\n")
      ($l t--fixup-js-cache "<script>\nJS\n</script>\n"))))

(ert-deftest t-clear-js ()
  "Tests for `org-w3ctr-clear-js'."
  (let ((t--fixup-js-cache "<script>x</script>")
        (t--fontify-client-config-cache "<script>y</script>"))
    (t-clear-js)
    ($q t--fixup-js-cache nil)
    ($q t--fontify-client-config-cache nil)))

(ert-deftest t-fixup-js-switch ()
  "The `fixup-js' OPTIONS key controls the shipped script."
  (let ((on (org-export-string-as "* H\nbody" 'w3ctr nil))
        (off (org-export-string-as
              "#+OPTIONS: fixup-js:nil\n* H\nbody" 'w3ctr nil)))
    ($s (string-match-p "<script>" on))
    ($n (string-match-p "<script>" off))))

(ert-deftest t-template-1 ()
  "Tests for `org-w3ctr-template-1'."
  (cl-letf (((symbol-function 't--build-head) (lambda (_i) "HEAD"))
            ((symbol-function 't--build-title) (lambda (_i) "TITLE"))
            ((symbol-function 't--load-fixup-js) (lambda () "DEFAULT-JS"))
            ((symbol-function 't--build-pre/postamble)
             (lambda (type _i) (upcase (symbol-name type)))))
    ;; The parts assemble in order; the document's fixup script wins.
    ($l (t-template-1 "BODY" (list :language "en"
                                   :html-navbar-format-function
                                   (lambda (_i) "NAV")
                                   :html-include-fixup-js t
                                   :html-fixup-js "JS();"))
        ($c "<!DOCTYPE html>\n<html lang=\"en\">\nHEAD<body>\nNAV"
            "<div class=\"head\">\nTITLEPREAMBLE</div>\nBODY"
            "POSTAMBLE"
            "JS();\n</body>\n</html>"))
    ;; A nil navbar function suppresses the navbar; a document without
    ;; its own fixup script falls back to the shipped default.
    ($l (t-template-1 "BODY" '(:language "en" :html-include-fixup-js t))
        ($c "<!DOCTYPE html>\n<html lang=\"en\">\nHEAD<body>\n"
            "<div class=\"head\">\nTITLEPREAMBLE</div>\nBODY"
            "POSTAMBLE"
            "DEFAULT-JS\n</body>\n</html>"))
    ;; The switch off drops the script.
    ($l (t-template-1 "BODY" '(:language "en" :html-include-fixup-js nil))
        ($c "<!DOCTYPE html>\n<html lang=\"en\">\nHEAD<body>\n"
            "<div class=\"head\">\nTITLEPREAMBLE</div>\nBODY"
            "POSTAMBLE</body>\n</html>"))
    ;; A non-nil, non-string fixup script signals.
    ($e!l (t-template-1 "BODY" '(:language "en" :html-include-fixup-js t
                                           :html-fixup-js 42))
          '(org-w3ctr-error "Invalid :html-fixup-js: 42"))
    ;; A nil title keeps the #title anchor with an invisible mark, and
    ;; whitespace-only :html-fixup-js falls back to the shipped default.
    (cl-letf (((symbol-function 't--build-title) (lambda (_i) nil)))
      ($l (t-template-1 "BODY" '(:language "en\"x" :html-include-fixup-js t
                                           :html-fixup-js "   "))
          ($c "<!DOCTYPE html>\n<html lang=\"en&quot;x\">\nHEAD<body>\n"
              "<div class=\"head\">\n<h1 id=\"title\">&lrm;</h1>\n"
              "PREAMBLE</div>\nBODY"
              "POSTAMBLEDEFAULT-JS\n</body>\n</html>"))))
  ;; Body components run before `org-w3ctr--build-head'.
  (let (order)
    (cl-letf (((symbol-function 't--build-title)
               (lambda (_i) (push 'title order) "T"))
              ((symbol-function 't--build-pre/postamble)
               (lambda (_t _i) ""))
              ((symbol-function 't--build-head)
               (lambda (_i) (push 'head order) "H")))
      (t-template-1 "" '(:language "en" :html-include-fixup-js nil))
      ($l (nreverse order) '(title head))))
  ;; A nil result suppresses the navbar even when legacy links are set.
  (let ((html (org-export-string-as
               "#+HTML_LINK_HOME: /home\nBody." 'w3ctr nil
               '(:html-navbar-format-function ignore))))
    ($n (string-search "id=\"navbar\"" html)))
  ;; Invalid navbar or logo hooks and non-string results signal org-w3ctr-error.
  (dolist (key '(:html-navbar-format-function :html-logo-format-function))
    ($e! (t-template-1 "" (list :language "en" key "bad")) 'org-w3ctr-error)
    ($e! (t-template-1 "" (list :language "en" key (lambda (_i) 42)))
         'org-w3ctr-error)))

(ert-deftest t-template-1-svg-title-glyphs ()
  "Hoist glyphs shared by the document title and its postamble copy."
  (cl-letf (((symbol-function 't--render-math-document)
             (lambda (_entries _mode _info)
               ["<svg><defs><path id=\"MJX-7-X\" d=\"M0\"></path></defs><use href=\"#MJX-7-X\"></use></svg>"])))
    (with-temp-buffer
      (insert (org-export-string-as "#+TITLE: Title \\(x\\)\nBody." 'w3ctr nil
                                    (list :with-latex 'svg-by-mathjax :html-postamble
                                          (lambda (i) (org-export-data (t--pget i :title) i)))))
      ($l (count-matches "id=\"MJX-0-X\"" (point-min) (point-max)) 1)
      ($l (count-matches "href=\"#MJX-0-X\"" (point-min) (point-max)) 2))))

(ert-deftest t-template ()
  "Tests for `org-w3ctr-template'."
  (let (cleaned)
    (cl-letf (((symbol-function 't-template-1)
               (lambda (c _i) (format "<%s>" c)))
              ((symbol-function 't--oinfo-cleanup)
               (lambda () (setq cleaned t))))
      ($l (t-template "X" nil) "<X>")
      (if t--oinfo-cache-p ($s cleaned) ($n cleaned))))
  ;; OINFO cleanup still runs when `org-w3ctr-template-1' signals.
  (let (cleaned)
    (cl-letf (((symbol-function 't-template-1)
               (lambda (_c _i) (t-error "boom")))
              ((symbol-function 't--oinfo-cleanup)
               (lambda () (setq cleaned t))))
      ($e! (t-template "X" nil) 'org-w3ctr-error)
      (if t--oinfo-cache-p ($s cleaned) ($n cleaned)))))

(ert-deftest t-template-id-collisions ()
  "Reject conflicts only for anchors the export actually generates."
  (dolist (case '(("title" "" "" nil t)
                  ("title" "#+OPTIONS: title:nil\n" "" nil t)
                  ("w3c-state" "#+SUBTITLE: Draft\n" "" nil nil)
                  ("navbar" "#+HTML_LINK_NAVBAR: [[https://example.org/]]\n"
                   "" nil nil)
                  ("navbar" "#+HTML_LINK_HOME: https://example.org/\n"
                   "" nil nil)
                  ("toc" "" "" t t)
                  ("references" "" "See [fn:note:Footnote].\n" t t)
                  ("fn-note" "" "See [fn:note:Footnote].\n" t t)))
    (pcase-let* ((`(,id ,options ,body ,body-only ,without-body-only)
                  case)
                 (heading (format "* A\n:PROPERTIES:\n:CUSTOM_ID: %s\n:END:\n"
                                  id))
                 (without-options (if (equal id "toc") "#+OPTIONS: toc:nil\n"
                                    "")))
      ($e!l (org-export-string-as (concat options heading body)
                                  'w3ctr body-only)
            (list 'org-w3ctr-error (format "Duplicate HTML id %S" id)))
      ($s (string-match-p (format "id=\"%s\"" id)
                          (org-export-string-as
                           (concat without-options heading)
                           'w3ctr without-body-only)))))
  ;; The built-in legacy navbar owns its ID.  An author-supplied format
  ;; can emit a different navigation element.
  ($s (string-match-p
       "<nav>https://example.org/ https://example.org/</nav>"
       (org-export-string-as
        (concat "#+HTML_LINK_HOME: https://example.org/\n"
                "#+HTML_HOME/UP_FORMAT: <nav>%s %s</nav>\n"
                "* A\n:PROPERTIES:\n:CUSTOM_ID: navbar\n:END:\n")
        'w3ctr)))
  ;; While rendering the second definition, a target still cannot claim
  ;; the ID of the first definition.
  ($e!l (org-export-string-as
         (concat "See [fn:first] and [fn:second].\n\n"
                 "[fn:first] First.\n\n[fn:second] <<fn-first>> Second.\n")
         'w3ctr t)
        '(org-w3ctr-error "Duplicate HTML id \"fn-first\"")))

(ert-deftest t-template-id-integrity ()
  "Check IDs and footnote and code links in a parsed full export."
  (skip-unless (libxml-available-p))
  (let* ((html (org-export-string-as
                (concat "#+TITLE: Example\n#+SUBTITLE: Draft\n"
                        "#+HTML_LINK_HOME: https://example.org/\n"
                        "* A\nSee [fn:first], [fn:second], [fn:first]"
                        " and [[(line)]].\n\n"
                        "#+NAME: code\n#+BEGIN_EXAMPLE\nx (ref:line)\n"
                        "#+END_EXAMPLE\n\n"
                        "[fn:first] First.\n\n[fn:second] Second.\n")
                'w3ctr))
         (tree (with-temp-buffer
                 (insert html)
                 (libxml-parse-html-region (point-min) (point-max))))
         (ids (mapcar (lambda (node) (dom-attr node 'id))
                      (dom-by-id tree ".")))
         (links (mapcar (lambda (node) (dom-attr node 'href))
                        (dom-by-tag tree 'a))))
    ($l (length ids) (length (delete-dups (copy-sequence ids))))
    (dolist (id '("title" "w3c-state" "navbar" "toc" "references"
                  "fn-first" "fn-second" "code"))
      ($s (member id ids)))
    (let ((toc (car (dom-by-id tree "^toc$"))))
      ($q (dom-tag toc) 'nav)
      ($s (cl-some (lambda (child)
                     (and (consp child) (eq (dom-tag child) 'ul)
                          (equal (dom-attr child 'class) "toc")))
                   (dom-children toc))))
    ($l (cl-count "#fn-first" links :test #'equal) 2)
    (dolist (href '("#fn-second" "#code"))
      ($s (member href links)))))

;;;; Filter Functions

(ert-deftest t--check-boolean-option ()
  "Tests for `org-w3ctr--check-boolean-option'."
  ($n (t--check-boolean-option "html-inline-images" nil))
  ($n (t--check-boolean-option "html-inline-images" t))
  ($e!l (t--check-boolean-option "html-inline-images" "nil")
        '(org-w3ctr-error
          "Invalid #+OPTIONS: html-inline-images:\"nil\" (expected t or nil)")))

(ert-deftest t--check-inline-image-rules ()
  "Tests for `org-w3ctr--check-inline-image-rules'."
  ($n (t--check-inline-image-rules nil))
  ($n (t--check-inline-image-rules '(("file" . "\\.svg\\'") ("https" . "."))))
  (dolist (bad '(42 ("file") ((file . ".")) (("file" . 42))
                    (("file" ".")) (("file" . ".") . tail) (("file" . "["))))
    (let ((err ($e! (t--check-inline-image-rules bad) 'org-w3ctr-error)))
      ($s (string-search ":html-inline-image-rules" (cadr err))))))

(ert-deftest t-options-filter ()
  "Tests for `org-w3ctr-options-filter'."
  (dolist (value '(nil t))
    (let ((info (list :html-inline-images value
                      :html-self-link-headlines value
                      :html-head-include-style value
                      :html-use-cc-badges value
                      :html-include-preamble value
                      :html-include-postamble value
                      :html-include-fixup-js value)))
      ($q (t-options-filter info 'w3ctr) info)))
  ;; Even body-only export must reject invalid switches before parsing.
  (dolist (key '("html-inline-images" "html-self-link-headlines"
                 "html-style" "cc-badges" "fixup-js"
                 "html-preamble" "html-postamble"))
    ;; Even a callable symbol is not a boolean.
    (dolist (value '("typo" "0" "1" "auto" "ignore"))
      (let* ((doc (format "#+OPTIONS: %s:%s\nText\n" key value))
             (err ($e! (org-export-string-as doc 'w3ctr t) 'org-w3ctr-error)))
        ($s (string-search key (cadr err)))
        ($s (string-search value (cadr err))))))
  ;; No license and no preamble, so even a full export would skip badges.
  ($e! (org-export-string-as "#+OPTIONS: html-preamble:nil cc-badges:oops\nText"
                             'w3ctr)
       'org-w3ctr-error)
  ($l (org-export-string-as
       "#+OPTIONS: html-style:nil cc-badges:t fixup-js:nil\nText" 'w3ctr t)
      (org-export-string-as "Text" 'w3ctr t)))

(ert-deftest t-options-filter-markup-keys ()
  "Reject unknown and duplicate markup keys even in plain documents."
  (dolist (alist '(((blod . ("<b>" . "</b>"))) ((bold) (bold . ("[" . "]")))
                   (bold) ((code) . tail)))
    (let ((err ($e! (org-export-string-as "Text" 'w3ctr t
                                          (list :html-text-markup-alist alist))
                    'org-w3ctr-error)))
      ($s (string-search ":html-text-markup-alist" (cadr err)))))
  (let ((out (org-export-string-as
              "*B* /I/ ~C~" 'w3ctr t
              '(:html-text-markup-alist ((italic) (bold . ("[" . "]")))))))
    ($s (string-search "<p>[B] I C</p>" out))))

(ert-deftest t-options-filter-replace-navbar-and-logo ()
  "A user filter may replace or clear parsed navigation and logo keywords."
  (let ((doc ($c "#+HTML_LINK_NAVBAR: [[https://old.org][Old]]\n"
                 "#+HTML_LOGO: [[./old.svg]]\n\nBody."))
        (t-head-include-style nil)
        (t-include-fixup-js nil)
        (t-link-home nil)
        (t-link-up nil))
    (dolist (replace '(nil t))
      (let* ((org-export-filter-options-functions
              (list (lambda (info _backend)
                      (plist-put info :html-link-navbar
                                 (and replace [("/new" . "New")]))
                      (plist-put info :html-logo (and replace "[[./new.svg]]")))))
             (html (org-export-string-as doc 'w3ctr)))
        ($n (string-search "https://old.org" html))
        ($n (string-search "./old.svg" html))
        (if replace
            (progn
              ($s (string-search "<a href=\"/new\">New</a>" html))
              ($s (string-search "<img src=\"./new.svg\"" html)))
          ($n (string-search "id=\"navbar\"" html))
          ($n (string-search "class=\"logo\"" html)))))))

(ert-deftest t-options-filter-invalid-image-rules ()
  "Reject every invalid rule before user filters, even with images disabled."
  (let ((bad '(("file" . ".") ("https" . "[")))
        (org-export-filter-options-functions
         (list (lambda (&rest _) (ert-fail "Invalid rules reached a user filter")))))
    (dolist (images '(nil t))
      (dolist (input '("Text." "[[file:a.png]]" "[[https://example.com][file:a.png]]"))
        (let* ((opts (list :html-inline-images images :html-inline-image-rules bad))
               (err ($e! (org-export-string-as input 'w3ctr t opts) 'org-w3ctr-error)))
          ($s (string-search ":html-inline-image-rules" (cadr err)))
          ($s (string-search "[" (cadr err))))))))

(ert-deftest t-options-filter-replace-image-rules ()
  "Validate once and honor the rules supplied by a later user filter."
  (let* ((initial '(("file" . "\\.png\\'")))
         (replacement '(("file" . "\\.logo\\'")))
         (check (symbol-function 't--check-inline-image-rules))
         (org-export-filter-options-functions
          (list (lambda (info _backend)
                  (plist-put info :html-inline-image-rules replacement))))
         checked)
    (cl-letf (((symbol-function 't--check-inline-image-rules)
               (lambda (rules) (push rules checked) (funcall check rules))))
      (let ((html (org-export-string-as
                   "[[https://example.org][file:a.logo]]\n\n[[file:b.png]]"
                   'w3ctr t (list :html-inline-images t :html-inline-image-rules initial))))
        ($l checked (list initial))
        ($s (string-search "<img src=\"a.logo\"" html))
        ($s (string-search "<a href=\"b.png\"" html))))))

(ert-deftest t-options-filter-images-and-self-links ()
  "Image and headline switches override Lisp settings independently."
  (dolist (images '(nil t))
    (dolist (links '(nil t))
      (let* ((t-inline-images (not images))
             (t-self-link-headlines (not links))
             (doc ($c (format "#+OPTIONS: html-inline-images:%s " images)
                      (format "html-self-link-headlines:%s toc:t\n" links)
                      "* Topic\n:PROPERTIES:\n:CUSTOM_ID: topic\n:END:\n"
                      "[[file:sample.png]]\n"))
             (html (org-export-string-as
                    doc 'w3ctr nil
                    '(:html-head-include-style nil :html-include-fixup-js nil))))
        ($q (and (string-search "<figure" html) t) images)
        ($q (and (string-search "<img src=\"sample.png\"" html) t) images)
        ($q (and (string-search "<a href=\"sample.png\"" html) t) (not images))
        ($q (and (string-search "class=\"self-link\" href=\"#topic\"" html) t)
            links)
        ;; The heading remains a target for the TOC in all four cases.
        ($s (string-search "id=\"topic\"" html))
        ($s (string-search "<a href=\"#topic\">" html)))))
  (with-temp-buffer
    (org-mode)
    (insert "#+OPTIONS: html-inline-images:t html-self-link-headlines:nil\n"
            "* Part\n:PROPERTIES:\n"
            ":EXPORT_OPTIONS: html-inline-images:nil html-self-link-headlines:t\n"
            ":END:\nBody\n")
    (let ((info (org-export-get-environment 'w3ctr t)))
      ($n (t--pget info :html-inline-images))
      ($q (t--pget info :html-self-link-headlines) t))))

(ert-deftest t-options-filter-in-place-image-switch ()
  "Honor an Org options filter that changes the image switch in place."
  (dolist (images '(nil t))
    (dolist (nested '(nil t))
      (let* ((org-export-filter-options-functions
              (list (lambda (info _backend)
                      ;; An external filter uses Org's ordinary plist API.
                      (plist-put info :html-inline-images images)
                      (when nested
                        (let ((org-export-filter-options-functions nil))
                          (org-export-string-as "Inner" 'w3ctr)))
                      info)))
             (html (org-export-string-as
                    "[[https://example.org][file:pic.png]]" 'w3ctr t
                    (list :html-inline-images (not images)))))
        ;; Expansion and rendering must agree, even without a nested
        ;; export to evict the value read during option validation.
        ($s (string-search (if images
                               "<a href=\"https://example.org\"><img src=\"pic.png\""
                             "<a href=\"https://example.org\">file:pic.png</a>")
                           html))))))

(ert-deftest t-options-filter-invalid-switch-cleanup ()
  "A rejected document must not leave its options in the OINFO cache."
  (skip-unless t--oinfo-cache-p)
  (let ((info (list :html-inline-images t :html-include-fixup-js 'typo)))
    ($e! (t-options-filter info 'w3ctr) 'org-w3ctr-error)
    (dolist (pair t--oinfo-cache-alist)
      ($nq (t--oinfo--pid (symbol-function (cdr pair))) info))))

(ert-deftest t-image-link-filter ()
  "Tests for `org-w3ctr-image-link-filter'."
  (dolist (rules '(nil (("file" . "\\.jpg\\'"))))
    (let* ((tree (with-temp-buffer
                   (insert "[[https://example.com][file:a.png]]")
                   (org-element-parse-buffer)))
           (info (list :html-inline-images t :html-inline-image-rules rules))
           (out (t-image-link-filter tree 'w3ctr info))
           (links (org-element-map out 'link #'identity)))
      ($q out tree)
      (if rules
          (progn
            ($l (length links) 1)
            ($l (org-element-contents (car links)) '("file:a.png")))
        ($l (length links) 2)
        ($l (org-element-property :path (cadr links)) "a.png")))))

(ert-deftest t-image-link-filter-expand-links ()
  "Expand file paths once, before checking the image extension."
  (let ((process-environment (append '("W3IMGDIR=assets" "W3IMG=assets/icon.png")
                                     process-environment)))
    (pcase-dolist (`(,expand ,path ,expected)
                   '((t "$W3IMGDIR/logo.png" "assets/logo.png")
                     (nil "$W3IMGDIR/logo.png" "$W3IMGDIR/logo.png")
                     (t "$W3IMG" "assets/icon.png")
                     (t "$$W3IMGDIR/logo.png" "$W3IMGDIR/logo.png")
                     (nil "$$W3IMGDIR/logo.png" "$$W3IMGDIR/logo.png")))
      (let* ((doc (format ($c "#+OPTIONS: expand-links:%s\n[[file:%s]]\n\n"
                              "[[https://example.org][file:%s]]")
                          expand path path))
             (html (org-export-string-as doc 'w3ctr t))
             (img (format "<img src=\"%s\" alt=\"\">" expected)))
        ($s (string-search ($c "<figure>\n" img "\n</figure>") html))
        ($s (string-search ($c "<a href=\"https://example.org\">" img "</a>") html))))
    (let ((html (org-export-string-as
                 "#+OPTIONS: expand-links:nil\n[[https://example.org][file:$W3IMG]]"
                 'w3ctr t)))
      ($s (string-search "<a href=\"https://example.org\">file:$W3IMG</a>" html)))))

(ert-deftest t-image-link-filter-expand-links-scope ()
  "Leave URL paths and both forms of the logo untouched."
  (let ((process-environment (cons "W3IMGDIR=assets" process-environment))
        (t-head-include-style nil)
        (t-include-fixup-js nil))
    (dolist (logo '("[[file:$W3IMGDIR/logo.png]]"
                    "[[https://example.org][file:$W3IMGDIR/logo.png]]"))
      (let* ((doc ($c "#+OPTIONS: expand-links:t\n#+HTML_LOGO: " logo "\n\n"
                      "[[https://example.org][https://img.org/$W3IMGDIR/icon.png]]"))
             (html (org-export-string-as doc 'w3ctr)))
        ($s (string-search "<img src=\"$W3IMGDIR/logo.png\"" html))
        ($s (string-search "<img src=\"https://img.org/$W3IMGDIR/icon.png\"" html))))))

(ert-deftest t-image-link-filter-metadata ()
  "Expand image descriptions only in the body and explicit logo."
  (let* ((link "[[https://example.org][file:icon.svg]]")
         (value ($c link " [[file:plain.svg]]"))
         (doc ($c "#+TITLE: " value "\n#+SUBTITLE: " value "\n"
                  "#+HTML_LINK_NAVBAR: " value "\n#+HTML_LOGO: " link "\n\n" link))
         (t-head-include-style nil)
         (t-include-fixup-js nil))
    (with-temp-buffer
      (insert (org-export-string-as doc 'w3ctr))
      ($l (count-matches ">file:icon.svg</a>" (point-min) (point-max)) 3)
      ($l (count-matches "<img src=\"plain.svg\"" (point-min) (point-max)) 3)
      ($l (count-matches "<img src=\"icon.svg\"" (point-min) (point-max)) 2))))

(ert-deftest t-image-link-filter-search-option ()
  "Match the parsed file path even when a search option has an image suffix."
  (t-check-element-values
   #'t-paragraph
   '(("[[https://example.com][file:notes.org::#target.png]]"
      "<p><a href=\"https://example.com\">file:notes.org::#target.png</a></p>"))
   t '(:html-inline-images t :html-inline-image-rules nil)))

(ert-deftest t-image-link-filter-disabled ()
  "Export a clickable image description as text when images are disabled."
  (t-check-element-values
   #'t-paragraph
   '(("[[https://example.com][file:a.png]]"
      "<p><a href=\"https://example.com\">file:a.png</a></p>"))
   t '( :html-inline-images nil
        :html-inline-image-rules (("file" . "\\.png\\'")))))

(ert-deftest t-strip-zero-width-space ()
  "Tests for `org-w3ctr-strip-zero-width-space'."
  (let ((keep " \t\n\u00a0\u00ad\u200c\u200d\u2060\ufe0f\ufeff"))
    ($l (t-strip-zero-width-space ($c "\u200b" keep "\u200b\u200b") 'w3ctr nil)
        keep))
  ($l (t-strip-zero-width-space "\u200b" 'w3ctr nil) ""))

(ert-deftest t-strip-zero-width-space-export ()
  "Strip markup boundaries only when the plain text filter is installed."
  (let* ((org-export-use-babel nil)
         (org-export-filter-plain-text-functions nil)
         (doc ($c "中文\u200b*粗体*\u200b和\u200b=代码=\u200b。\n\n"
                  "[[https://example.org/a\u200bb][a\u200bb]]\n\n"
                  "=a\u200bb= ~c\u200bd~ @@html:<em>e\u200bf</em>@@\n\n"
                  "#+begin_src text\ng\u200bh\n#+end_src\n"))
         (opts '(:html-fontify-method nil))
         (default (org-export-string-as doc 'w3ctr t opts)))
    ($s (string-search "中文\u200b<b>粗体</b>\u200b和" default))
    (let* ((org-export-filter-plain-text-functions '(t-strip-zero-width-space))
           (html (org-export-string-as doc 'w3ctr t opts)))
      ($s (string-search "中文<b>粗体</b>和<code>代码</code>。" html))
      ($s (string-search "<a href=\"https://example.org/a%E2%80%8Bb\">ab</a>" html))
      ($s (string-search "<code>a\u200bb</code> <code>c\u200bd</code>" html))
      ($s (string-search "<em>e\u200bf</em>" html))
      ($s (string-search "g\u200bh</code>" html)))
    ($l (org-export-string-as doc 'w3ctr t opts) default)))

(ert-deftest t--check-id-fragments ()
  "Tests for `org-w3ctr--check-id-fragments'."
  (let ((info (list :test t)))
    ($n (t--check-id-fragments info))
    ($n (plist-member info :html-reference-cache)))
  (pcase-dolist (`(,id ,fragment) '(("x%41" "x%2541") ("a:b" "a%3Ab")
                                    ("中" "%E4%B8%AD")))
    (dolist (order (list (list id fragment) (list fragment id)))
      (let ((info (list :test t)))
        (t--register-id 'first (car order) info)
        (t--register-id 'second (cadr order) info)
        ($e!l (t--check-id-fragments info)
              (list 'org-w3ctr-error
                    (format "HTML id %S shadows the URL fragment of %S"
                            fragment id)))
        ;; Only the final names matter.  A rename resolves the conflict.
        (t--register-id 'first "new" info)
        ($n (t--check-id-fragments info))))))

(ert-deftest t-final-function ()
  "Tests for `org-w3ctr-final-function'."
  ;; indent off: CONTENTS comes back unchanged, with text properties stripped.
  (let ((out (t-final-function (propertize "<ul>\n   <li>a</li>\n</ul>"
                                           'face 'bold)
                               nil '(:html-indent nil))))
    ($l out "<ul>\n   <li>a</li>\n</ul>")
    ($n (text-properties-at 0 out)))
  ;; empty string and nil INFO (indent defaults to off)
  ($l (t-final-function "" nil '(:html-indent t)) "")
  ($l (t-final-function "<ul>\n   <li>a</li>\n</ul>" nil nil)
      "<ul>\n   <li>a</li>\n</ul>")
  ;; indent on: `html-mode' indents even body-only fragments, stripping props,
  ;; and `delay-mode-hooks' prevents `html-mode-hook' from running.
  (let* ((html-mode-hook (list (lambda () (error "html-mode-hook ran"))))
         (out (t-final-function (propertize "<ul>\n   <li>a</li>\n</ul>"
                                            'face 'bold)
                                nil '(:html-indent t))))
    ($l out "<ul>\n  <li>a</li>\n</ul>")
    ($n (text-properties-at 0 out)))
  ;; a single line has nothing to reindent.
  ($l (t-final-function "<p>x</p>" nil '(:html-indent t)) "<p>x</p>")
  ;; the major mode is set only when indenting
  (let (mode-sets)
    (cl-letf (((symbol-function 'html-mode)
               (lambda (&rest args) (setq mode-sets (cons args mode-sets)))))
      (t-final-function "<p>x</p>" nil '(:html-indent nil))
      ($n mode-sets)
      (t-final-function "<p>x</p>" nil '(:html-indent t))
      ($l (length mode-sets) 1))))

(ert-deftest t-final-function-fragments-in-export ()
  "Check headline and block IDs in both orders and across nested exports."
  (let ((head "* H\n:PROPERTIES:\n:CUSTOM_ID: x%2541\n:END:\n")
        (block "#+name: x%41\n#+begin_note :self-link t\nText\n#+end_note\n"))
    (dolist (doc (list (concat head block) (concat block head)))
      ($e! (org-export-string-as doc 'w3ctr t) 'org-w3ctr-error))
    ;; Decoding an arbitrary ID would wrongly reject xA alongside x%41.
    (let* ((org-export-filter-paragraph-functions
            (list (lambda (html _backend _info)
                    (let ((org-export-filter-paragraph-functions nil))
                      (org-export-string-as head 'w3ctr t))
                    html)))
           (html (org-export-string-as (concat block "\n<<xA>>\n") 'w3ctr t)))
      ($s (string-search "id=\"x%41\"" html))
      ($s (string-search "href=\"#x%2541\"" html))
      ($s (string-search "id=\"xA\"" html)))))

(ert-deftest t-final-function-oinfo-cleanup ()
  "Release cached INFO on success and on a final fragment error."
  (skip-unless t--oinfo-cache-p)
  (dolist (body '(nil t))
    (dolist (conflict '(nil t))
      (let ((doc (concat "#+name: x%41\nOne\n"
                         (when conflict "\n#+name: x%2541\nTwo\n"))))
        (if conflict
            ($e!l (org-export-string-as doc 'w3ctr body)
                  '(org-w3ctr-error "HTML id \"x%2541\" shadows the URL fragment of \"x%41\""))
          ($s (string-search "id=\"x%41\"" (org-export-string-as doc 'w3ctr body))))
        (dolist (pair t--oinfo-cache-alist)
          (let ((o (symbol-function (cdr pair))))
            ($n (t--oinfo--pid o))
            ($n (t--oinfo--val o))))))))

(ert-deftest t-filter-registration ()
  "The backend registers the options, parse-tree and final-output filters."
  (let ((filters (org-export-backend-filters (org-export-get-backend 'w3ctr))))
    ($l (cdr (assq :filter-options filters)) 't-options-filter)
    ($l (cdr (assq :filter-parse-tree filters)) 't-image-link-filter)
    ($l (cdr (assq :filter-final-output filters)) 't-final-function)))

;;; End-user functions

(ert-deftest t-export-as-html ()
  "Tests for `org-w3ctr-export-as-html'."
  (let ((org-export-show-temporary-export-buffer nil)
        (export (symbol-function 'org-export-to-buffer)))
    ;; Redirect the output to avoid overwriting the user's export buffer.
    (with-temp-buffer
      (let ((target (current-buffer)))
        (cl-letf (((symbol-function 'org-export-to-buffer)
                   (lambda (backend _buffer &rest args)
                     (apply export backend target args))))
          (with-temp-buffer
            (org-mode)
            (insert "中文\n")
            (setq buffer-file-coding-system 'utf-8-dos)
            (t-export-as-html nil nil nil t)
            ($q buffer-file-coding-system 'utf-8-dos)))
        ($q buffer-file-coding-system 'utf-8-unix)
        ($s (string-search "中文" (buffer-string)))))))

(ert-deftest t--file-extension ()
  "Tests for `org-w3ctr--file-extension'."
  (dlet ((t-extension "html"))
    ;; The default extension, per-call override, and empty override.
    ($l (t--file-extension nil) ".html")
    ($l (t--file-extension '(:html-extension "xhtml")) ".xhtml")
    ($l (t--file-extension '(:html-extension "")) ""))
  (dlet ((t-extension nil))
    ;; Without a default, the fallback is ".html".
    ($l (t--file-extension nil) ".html")
    ($l (t--file-extension '(:html-extension "xhtml")) ".xhtml"))
  (dlet ((t-extension ""))
    ;; An empty effective extension means no dot; override still gets one.
    ($l (t--file-extension nil) "")
    ($l (t--file-extension '(:html-extension "xhtml")) ".xhtml")))

(ert-deftest t-export-to-html ()
  "Tests for `org-w3ctr-export-to-html'."
  (let* ((dir (make-temp-file "w3ctr-encoding-" t))
         (default-directory (file-name-as-directory dir))
         (org-export-coding-system 'utf-8-dos)
         (opts '(:html-head-include-style nil :html-include-fixup-js nil)))
    (unwind-protect
        (with-temp-buffer
          (org-mode)
          (setq buffer-file-name (expand-file-name "source.org")
                buffer-file-coding-system 'utf-8-mac)
          (insert "中文\n")
          (dolist (body-only '(nil t))
            (let ((file (t-export-to-html nil nil nil body-only opts)))
              (with-temp-buffer
                (set-buffer-multibyte nil)
                (insert-file-contents-literally file)
                (let ((bytes (buffer-string)))
                  ($s (string-search (encode-coding-string "<p>中文</p>\n" 'utf-8-unix)
                                     bytes))
                  ($n (string-search "\r" bytes))
                  ($q (and (string-search "<meta charset=\"utf-8\">" bytes) t)
                      (not body-only))))))
          ($q org-export-coding-system 'utf-8-dos)
          ($q buffer-file-coding-system 'utf-8-mac))
      (delete-directory dir t))))

(ert-deftest t-export-to-html-protect-source ()
  "Stop before writing a target that names the visited file."
  (let* ((dir (make-temp-file "w3ctr-self-" t))
         (default-directory (file-name-as-directory dir))
         (t-extension ""))
    (unwind-protect
        (cl-letf (((symbol-function 'org-export-to-file)
                   (lambda (&rest _) (ert-fail "Would write the source"))))
          (dolist (name '("notes" "notes.org"))
            (with-temp-buffer
              (org-mode)
              (setq buffer-file-name (expand-file-name name))
              (when (equal name "notes.org")
                (insert "#+EXPORT_FILE_NAME: notes.org.html\n"))
              (insert "* H\n")
              (write-region nil nil buffer-file-name nil 'silent)
              (dolist (async '(nil t))
                (let ((err ($e! (t-export-to-html async) 'org-w3ctr-error)))
                  ($s (string-search name (cadr err))))))))
      (delete-directory dir t))))

(ert-deftest t-export-to-html-extension-consistency ()
  "Use the same suffix for exported files and links to other Org files."
  (let ((t-extension "htm")
        (org-export-use-babel nil))
    (with-temp-buffer
      (org-mode)
      (setq buffer-file-name (expand-file-name "source.org"))
      (insert "[[file:other.org][Other]]")
      (dolist (ext '("mobile/html" "mobile\\html" "x\0y"))
        (let ((opts (list :html-extension ext)))
          ($e! (t--file-extension opts) 'org-w3ctr-error)
          ($e! (org-export-as 'w3ctr nil nil t opts) 'org-w3ctr-error)))
      (cl-letf (((symbol-function 'org-export-to-file)
                 (lambda (backend file async _subtree _visible body opts)
                   ;; A child Emacs has its own default extension.
                   (let ((t-extension (if async "html" t-extension)))
                     (cons file (org-export-as backend nil nil body opts))))))
        (pcase-dolist (`(,opts ,suffix)
                       '((nil ".htm") ((:html-extension nil) ".htm")
                         ((:html-extension "") "") ((:html-extension "xhtml") ".xhtml")
                         ((:html-extension "mobile.html") ".mobile.html")))
          (dolist (async '(nil t))
            (pcase-let ((`(,file . ,html) (t-export-to-html async nil nil t opts)))
              ($l (file-name-nondirectory file) ($c "source" suffix))
              (should (string-search (format "href=\"other%s\"" suffix) html)))))))))

;;; Export invariants

(ert-deftest t-check-export-babel-setting ()
  "All three commands leave the caller's Babel setting in effect for Org."
  (dolist (enabled '(nil t))
    (let* ((org-export-use-babel enabled)
           (seen nil)
           (probe (lambda (&rest _) (push org-export-use-babel seen))))
      (cl-letf (((symbol-function 'org-export-to-buffer) probe)
                ((symbol-function 'org-export-to-file) probe)
                ((symbol-function 'org-export-replace-region-by) probe)
                ((symbol-function 'org-export-output-file-name)
                 (lambda (&rest _) "out.html")))
        (t-export-as-html)
        (t-export-to-html)
        (t-convert-region-to-html)
        ($l seen (list enabled enabled enabled))))))

(defmacro t-test-with-export-sequence (&rest body)
  "Run BODY with fixed settings, cleaning the cache only on exit."
  (declare (indent 0) (debug t))
  `(let ((org-export-use-babel nil)
         (org-coderef-label-format "(ref:%s)")
         (t-preamble nil)
         (t-with-latex 'mathjax)
         (t--fontify-last-state nil))
     (unwind-protect (progn ,@body)
       (t--oinfo-cleanup))))

(defun t-test-export-document (other)
  "Return document A, or document B when OTHER is non-nil.
Both documents claim the same target, code label and equation label."
  (declare (ftype (function (boolean) string)) (important-return-value t))
  (concat "#+TITLE: Export " (if other "B" "A") "\n"
          "#+OPTIONS: timestamp:nil toc:t html-style:nil fixup-js:nil\n"
          "#+OPTIONS: html-postamble:nil\n"
          "#+HTML_TIMEZONE: " (if other "UTC-5" "UTC+8") "\n"
          "#+HTML_EXPORT_TIMEZONE: " (if other "UTC+1" "UTC") "\n"
          "#+HTML_LATEX: \\newcommand{\\docmark}{" (if other "Y" "X") "}\n"
          "* Topic\n:PROPERTIES:\n:CUSTOM_ID: shared\n:END:\n"
          "[2006-01-02 Mon 15:04]\n\n"
          "#+begin_x-card\nSample\n#+end_x-card\n\n"
          "| <l> | <r> |\n| a | 1 |\n\n"
          "#+NAME: " (if other "second" "first") "\n"
          "#+begin_src emacs-lisp\n(+ 1 2) (ref:step)\n#+end_src\n\n"
          "\\begin{equation}\n\\docmark=1\\label{energy}\n\\end{equation}\n\n"
          "Boundary [[(step)]].\n\n"
          "** Repeat\n[2006-01-02 Mon 16:04] See \\eqref{energy}.[fn:note]\n"
          "** Repeat\n[[#shared][Back]]\n\n"
          "[fn:note] " (if other "乙" "甲") "\n"))

(defun t-test-export-options (other)
  "Return fresh options for document A, or B when OTHER is non-nil."
  (declare (ftype (function (boolean) list)) (important-return-value t))
  (list :with-author nil :with-creator nil
        :html-special-block-alist
        (list (list "x-card" :style (if other "x-card{color:red}"
                                      "x-card{color:blue}")))
        :html-fontify-method (if other 'client 'plain)
        :html-fontify-client-config "<script>/* client */</script>"
        :html-self-link-headlines (not other)
        :html-indent nil))

(defun t-test-export-bytes (other body-only &optional options)
  "Export A or, for non-nil OTHER, B with BODY-ONLY and extra OPTIONS.
Return the exact UTF-8 bytes, including generated IDs and fragments."
  (declare (ftype (function (boolean boolean &optional list) string))
           (important-return-value t))
  (encode-coding-string
   (org-export-string-as (t-test-export-document other) 'w3ctr body-only
                         (append options (t-test-export-options other)))
   'utf-8-unix))

(defun t-test-export-abort (body-only &optional options)
  "Abort B after rendering its body and assert the exact failure.
Use BODY-ONLY and extra OPTIONS as in `org-w3ctr-test-export-bytes'."
  (declare (ftype (function (boolean &optional list) t)))
  ($e!l (t-test-export-bytes
         t body-only
         (append options
                 (list :filter-body
                       (list (lambda (html _backend _info)
                               ($s (string-search "data-fontify=\"client\"" html))
                               (t-error "Stop after B's body"))))))
        '(org-w3ctr-error "Stop after B's body")))

(ert-deftest t-check-export-sequence ()
  "A survives another export, a late failure and full/body-only switches."
  (t-test-with-export-sequence
    (dolist (body '(nil t))
      (ert-info ((format "A body-only=%S" body))
        (let ((a (t-test-export-bytes nil body)))
          ;; A -> A without clearing caches or rewriting generated IDs.
          ($l (t-test-export-bytes nil body) a)
          ($n (multibyte-string-p a))
          ($s (string-search "id=\"shared\"" a))
          ($q (string-prefix-p "<!DOCTYPE html>" a) (not body))
          ($s (string-search "2006-01-02T07:04Z" a))
          ($s (string-search "href=\"#first\" class=\"coderef\"" a))
          ($s (string-match-p "id=\"org[0-9a-f]\\{8\\}\"" a))
          ($n (string-search "data-fontify=\"client\"" a))
          (dolist (inner '(nil t))
            (let ((b (t-test-export-bytes t inner)))
              ($s (string-search "2006-01-02T21:04+01:00" b))
              ($s (string-search "href=\"#second\" class=\"coderef\"" b))
              ($s (string-search "data-fontify=\"client\"" b))
              ($l (t-test-export-bytes nil body) a)
              (t-test-export-abort inner)
              ($l (t-test-export-bytes nil body) a)
              ($l (t-test-export-bytes t inner) b))))))))

(defun t-test-export-state (info)
  "Return a snapshot of INFO with live objects for identity checks."
  (declare (ftype (function (list) list)) (important-return-value t))
  ;; Use literal keys to exercise the same OINFO reads as the exporter.
  (list (cons 'backend (t--pget info :back-end))
        (cons 'transcoders (t--pget info :translate-alist))
        (cons 'memo (t--pget info :exported-data))
        (cons 'references (t--pget info :html-reference-cache))
        (cons 'fontify (t--pget info :html-fontify-state))
        (cons 'registry (t--pget info :html-special-block-registry-checked))
        (cons 'coderefs (t--pget info :html-coderef-cache))
        (cons 'alignments (t--pget info :html-table-align-cache))
        (cons 'source-zone (t--pget info :html-timezone))
        (cons 'target-zone (t--pget info :html-export-timezone))))

(defun t-test-export-reentry (stage body inner)
  "Run B during STAGE of A, checking state before A resumes.
BODY selects body-only output for A.  INNER selects a full, body-only
or aborted B.  Return A's exported bytes."
  (declare (ftype (function (symbol boolean symbol) string))
           (important-return-value t))
  (let* (called
         (run (lambda (info)
                (let ((before (t-test-export-state info)))
                  (when called (ert-fail "Unexpected second reentry"))
                  (setq called t)
                  ;; The early hooks run before the first body element.
                  (unless (memq stage '(options tree))
                    ($s (seq-every-p #'cdr before)))
                  (if (eq inner 'abort)
                      (t-test-export-abort nil)
                    ($s (string-search "2006-01-02T21:04+01:00"
                                       (t-test-export-bytes t (eq inner 'body)))))
                  ;; B evicts A's OINFO entries.  Check the original objects
                  ;; before another outer transcoder can rebuild any cache.
                  (let ((after (t-test-export-state info)))
                    (dolist (cell before)
                      (ert-info ((format "Outer state: %s" (car cell)))
                        ($q (cdr cell) (alist-get (car cell) after)))))
                  (unless (memq stage '(options tree))
                    ($l (t--pget info :html-timezone) 28800)
                    ($l (t--pget info :html-export-timezone) 0)
                    (let ((block (gethash "step" (t--pget info :html-coderef-cache))))
                      ($s block)
                      ($q (gethash "first" (cdr (t--pget info :html-reference-cache)))
                          block))
                    ($l (hash-table-count (t--pget info :html-table-align-cache)) 1)
                    ($l (gethash '(engine . plain)
                                 (t--pget info :html-fontify-state)) 1)))))
         (filter (lambda (value _backend info)
                   (when (or (not (eq stage 'paragraph))
                             (string-search "Boundary" value))
                     (funcall run info))
                   value))
         (options
          (pcase stage
            ('options (list :filter-options (list (lambda (info _backend)
                                                    (funcall run info) info))))
            ('tree (list :filter-parse-tree (list filter)))
            ('paragraph (list :filter-paragraph (list filter)))
            ('toc (list :html-toc-headline-format-function
                        (lambda (headline info)
                          (unless called
                            ($q (t--pget info :back-end) t--toc-entry-backend)
                            (funcall run info))
                          (t-toc-headline-default-format-function headline info))))
            ('body (list :filter-body (list filter)))
            ('preamble (list :html-preamble (lambda (info) (funcall run info) nil)))
            ('final (list :filter-final-output (list filter))))))
    (prog1 (t-test-export-bytes nil body options)
      ($s called))))

(ert-deftest t-check-export-reentry ()
  "Nested B must preserve A's live state and exact output at each stage."
  (t-test-with-export-sequence
    (dolist (body '(nil t))
      (let ((a (t-test-export-bytes nil body)))
        (dolist (stage '(options tree paragraph toc body preamble final))
          (unless (and body (eq stage 'preamble))
            (dolist (inner '(full body abort))
              (ert-info ((format "body-only=%S stage=%s inner=%s" body stage inner))
                ($l (t-test-export-reentry stage body inner) a)))))))))

(ert-deftest t-check-export-mathjax-live ()
  "Reuse one helper without sharing macro definitions, labels or counters."
  (t-test-with-jstools "mathjax"
    (t-test-with-export-sequence
      (dolist (mode '(mathml-by-mathjax svg-by-mathjax))
        (let* ((opts (list :with-latex mode))
               (a (t-test-export-bytes nil nil opts)))
          ($l (t-test-export-bytes nil nil opts) a)
          (let ((b (t-test-export-bytes t t opts)))
            (dolist (html (list a b))
              ($s (string-search "id=\"mjx-eqn:energy\"" html))
              ($s (string-search "href=\"#mjx-eqn%3Aenergy\">(1)</a>" html)))
            (when (eq mode 'mathml-by-mathjax)
              ($s (string-search "<mi>X</mi>" a))
              ($s (string-search "<mi>Y</mi>" b)))
            ($l (t-test-export-bytes nil nil opts) a)
            ;; Reenter the same helper after A has rendered its equation
            ;; but before it renders the reference from the next paragraph.
            (let* (called
                   (hook (lambda (html _backend _info)
                           (when (string-search "Boundary" html)
                             (setq called t)
                             ($l (t-test-export-bytes t t opts) b))
                           html)))
              ($l (t-test-export-bytes nil nil
                                       (append opts (list :filter-paragraph (list hook))))
                  a)
              ($s called))
            (t-test-export-abort t opts)
            ;; A third document has no preamble.  Neither successful nor
            ;; aborted batches may have installed the macro globally.
            (let ((err ($e! (org-export-string-as "Text \\(\\docmark\\)." 'w3ctr t opts)
                            'org-w3ctr-error)))
              ($s (string-search "Undefined control sequence" (cadr err))))
            ($l (t-test-export-bytes nil nil opts) a)
            ($l (t-test-export-bytes t t opts) b)))))))

(ert-deftest t-check-export-fast-path ()
  "Raw batch reads and visiting the same Org file produce identical bytes."
  (t-test-with-export-sequence
    (let* ((org-inhibit-startup t)
           (enable-local-variables nil)
           (coding-system-for-write 'utf-8-unix)
           (file (make-temp-file "w3ctr-batch-" nil ".org"
                                 (t-test-export-document nil))))
      (unwind-protect
          (let ((buf (find-file-noselect file)))
            (unwind-protect
                (dolist (body '(nil t))
                  (let ((normal (with-current-buffer buf
                                  ($q major-mode 'org-mode)
                                  (org-export-as 'w3ctr nil nil body
                                                 (t-test-export-options nil)))))
                    (with-temp-buffer
                      (insert-file-contents file)
                      ($n (derived-mode-p 'org-mode))
                      (let* ((buffer-file-name file)
                             (default-directory (file-name-directory file))
                             (fast (org-export-as 'w3ctr nil nil body
                                                  (t-test-export-options nil))))
                        ($l (encode-coding-string fast 'utf-8-unix)
                            (encode-coding-string normal 'utf-8-unix))))))
              (kill-buffer buf)))
        (delete-file file)))))

;;; Export combinations

;; Keep the independent checker out of the exporter and its load path.
(require 'w3ctr-html-check
         (expand-file-name "tools/html/w3ctr-html-check.el"
                           (file-name-directory (or load-file-name buffer-file-name))))

(defun t-test-combination-dom (doc options)
  "Export DOC with OPTIONS and return its independently checked body DOM."
  (declare (ftype (function (string list) list)) (important-return-value t))
  (let ((org-export-use-babel nil)
        (t--fontify-last-state nil))
    (w3ctr-html-assert (org-export-string-as doc 'w3ctr t options))))

(defun t-test-hrefs (node)
  "Return all anchor destinations below NODE in document order."
  (declare (ftype (function (list) list)) (important-return-value t))
  (mapcar (lambda (a) (dom-attr a 'href)) (dom-by-tag node 'a)))

(ert-deftest t-check-combinations-outline ()
  "Check visible headings, list boundaries, TOC targets and note ownership."
  (skip-unless (libxml-available-p))
  (let ((org-footnote-section "Notes")
        (notes "* Notes\n[fn:x] Definition.\n"))
    ;; Org limits the TOC even when the body ignores the depth cutoff.
    ;; Each row gives the cutoff, whether to honor it, the two body
    ;; containers and the destinations for an unrestricted TOC.
    (pcase-dolist (`(,depth ,honor ,top ,child ,targets)
                   '((0 nil section section nil)
                     (0 t   li      li      nil)
                     (1 nil section section ("#a" "#b"))
                     (1 t   section li      ("#a" "#b"))
                     (2 nil section section ("#a" "#k" "#b"))
                     (2 t   section section ("#a" "#k" "#b"))))
      (dolist (toc '(nil 1 t))
        (pcase-dolist (`(,position ,notes-p)
                       '((nil nil) (first t) (middle t) (last t) (middle nil)))
          (dolist (mixed '(nil t))
            (ert-info ((format "depth=%d honor=%S toc=%S notes=%S/%S mixed=%S"
                               depth honor toc position notes-p mixed))
              (let* ((doc (concat
                           (and (eq position 'first) notes)
                           "* Alpha" (and position "[fn:x]") "\n"
                           ":PROPERTIES:\n:CUSTOM_ID: a\n:END:\n"
                           "** Child\n:PROPERTIES:\n:CUSTOM_ID: k\n:END:\n"
                           (and (eq position 'middle) notes)
                           "* Beta\n:PROPERTIES:\n:CUSTOM_ID: b\n"
                           (and mixed ":UNNUMBERED: t\n")
                           ":END:\nBody" (and position "[fn:x]") ".\n"
                           (and (eq position 'last) notes)))
                     (opts (list :headline-levels depth :with-toc toc
                                 :html-honor-ox-headline-levels honor
                                 :section-numbers t :with-footnotes notes-p
                                 :html-container "section" :html-toplevel-hlevel 2))
                     (tree (t-test-combination-dom doc opts))
                     (main (car (dom-by-tag tree 'main)))
                     (nav (car (dom-by-id tree "^toc$")))
                     (a (car (dom-by-id main "^a$")))
                     (b (car (dom-by-id main "^b$")))
                     (k (car (dom-by-id a "^k$")))
                     (expected (and toc targets (if (eq toc 1) '("#a" "#b") targets))))
                ($q (dom-tag a) top)
                ($q (dom-tag b) top)
                ($q (dom-tag k) child)
                ($q (and nav t) (and expected t))
                ($l (t-test-hrefs nav) expected)
                (when (eq top 'li)
                  ($q (dom-tag (dom-parent main a)) 'ol)
                  ($q (dom-tag (dom-parent main b)) (if mixed 'ul 'ol))
                  ($q (eq (dom-parent main a) (dom-parent main b)) (not mixed)))
                (when (eq child 'li)
                  ($q (dom-tag (dom-parent main k)) 'ol))
                ($l (cl-count "#fn-x" (t-test-hrefs main) :test #'equal)
                    (if notes-p 2 0))
                ($l (length (dom-by-id tree "^fn-x$")) (if notes-p 1 0))
                ($l (length (dom-by-id tree "^references$")) (if notes-p 1 0))))))))))

(ert-deftest t-check-combinations-outline-id-conflict ()
  "Only a referenced note can conflict with a heading's explicit ID."
  (skip-unless (libxml-available-p))
  (let ((org-footnote-section "Notes")
        (head "* Alpha\n:PROPERTIES:\n:CUSTOM_ID: fn-x\n:END:\n")
        (notes "* Notes\n[fn:x] Definition.\n"))
    (dolist (depth '(0 1))
      (dolist (toc '(nil t))
        (let ((opts (list :with-toc toc :headline-levels depth
                          :html-honor-ox-headline-levels t :with-footnotes t)))
          ($e!l (org-export-string-as (concat head "See [fn:x].\n" notes)
                                      'w3ctr t opts)
                '(org-w3ctr-error "Duplicate HTML id \"fn-x\""))
          (let ((tree (t-test-combination-dom (concat head notes) opts)))
            ($l (length (dom-by-id tree "^fn-x$")) 1)
            ($n (dom-by-id tree "^references$"))))))))

(defun t-test-source-dom (tree target class caption offset label self)
  "Check block TREE against TARGET, CLASS, CAPTION, OFFSET, LABEL and SELF.
TARGET is an explicit ID, nil for automatic IDs or the symbol `omit'."
  (declare (ftype (function (list t t boolean (or null integer) boolean boolean) t)))
  (let* ((code (car (dom-by-tag tree 'code)))
         (block (dom-parent tree (dom-parent tree code)))
         (id (dom-attr block 'id))
         (href (and id (concat "#" (url-hexify-string id))))
         (index (car (dom-by-class tree "^index$")))
         (ref (car (dom-by-class tree "^coderef$"))))
    ($q (dom-tag block) 'div)
    (cond ((stringp target) ($l id target))
          ((or (eq target 'omit) (not (or caption label))) ($n id))
          (t ($s (string-match-p "^org[0-9a-f]\\{8\\}$" id))))
    ($l (dom-attr block 'class)
        (if (eq class 'default) (and caption "example") class))
    ($l (dom-inner-text (dom-child-by-tag block 'span)) (if caption "Caption" ""))
    ($q (and index t) caption)
    (when caption ($l (string-trim (dom-inner-text index)) "Brief"))
    ;; The index only links to named or explicit targets.
    ($l (t-test-hrefs index) (and caption (stringp target) (list href)))
    ($l (t-test-hrefs block) (and self (list href)))
    ($l (length (dom-by-class block "^self-link$")) (if self 1 0))
    ($l (dom-attr ref 'href) (and label href))
    ($q (and (dom-by-class code "line-numbers") t) (and offset t))
    ($l (string-trim (dom-inner-text code)) "x\ny")
    ($l (length (dom-by-class code "^line$")) (if offset 2 0))
    ($l (dom-attr code 'style)
        (and offset (format "counter-reset: line %d" offset)))))

(ert-deftest t-check-combinations-source ()
  "Vary block attributes, captions, numbering, code references and self-links."
  (skip-unless (libxml-available-p))
  (let ((org-export-use-babel nil)
        (org-coderef-label-format "(ref:%s)")
        (t--fontify-last-state nil)
        (opts '(:with-toc nil :html-fontify-method plain)))
    ;; Each row gives the header, ID policy and class policy.
    (pcase-dolist (`(,header ,target ,class)
                   '(("" nil default)
                     ("#+NAME: named\n" "named" default)
                     ("#+ATTR__: [mine]\n" nil "mine")
                     ("#+NAME: named\n#+ATTR_HTML: :id x%1 :class mine\n" "x%1" "mine")
                     ("#+ATTR__: (id own)\n#+ATTR_HTML: :id ignored\n" "own" nil)
                     ("#+NAME: named\n#+ATTR__: (id nil)\n" omit nil)
                     ("#+NAME: named\n#+ATTR_HTML: :id nil\n" omit nil)))
      (pcase-dolist (`(,switch ,offset) '(("" nil) (" -n 8" 7) (" +n" 4)))
        (dolist (caption '(nil t))
          (dolist (label '(nil t))
            (dolist (self '(nil t))
              (ert-info ((format "%S%s caption=%S label=%S self=%S"
                                 header switch caption label self))
                (let* ((prefix (concat "#+TOC: listings\n"
                                       "#+begin_example -n 4\nprev\n#+end_example\n\n"
                                       header (and caption "#+CAPTION[Brief]: Caption\n")))
                       (line (1+ (cl-count ?\n prefix)))
                       (doc (concat prefix "#+begin_src text" switch
                                    (and self " :self-link t")
                                    "\nx" (and label " (ref:step)")
                                    "\ny\n#+end_src\n\n" (and label "See [[(step)]].")))
                       (missing (or (eq target 'omit) (not (or target caption label)))))
                  (cond
                   ((and missing self)
                    ($e!l (org-export-string-as doc 'w3ctr t opts)
                          (list 'org-w3ctr-error
                                (format ":self-link t requires a block id at line %d"
                                        line))))
                   ((and missing label)
                    ($e!l (org-export-string-as doc 'w3ctr t opts)
                          (list 'org-w3ctr-error
                                (format (concat "Code reference step at line %d is in "
                                                "a block with no id (block at line %d)")
                                        (+ line 5) line))))
                   (t (t-test-source-dom (t-test-combination-dom doc opts)
                                         target class caption offset label self))))))))))))

(ert-deftest t-check-combinations-link-math-live ()
  "Keep only the outer link while preserving equation targets and glyphs."
  (skip-unless (libxml-available-p))
  (t-test-with-jstools "mathjax"
    (let ((org-export-use-babel nil)
          (targets (concat "* Head\n:PROPERTIES:\n:CUSTOM_ID: dest\n:END:\n"
                           "<<spot>>\n\n#+NAME: sample\n#+begin_example\n"
                           "x (ref:step)\n#+end_example\n\n"))
          (equation "\\begin{equation}\nx=1\\label{energy}\n\\end{equation}\n\n"))
      (dolist (mode '(mathml-by-mathjax svg-by-mathjax))
        (let ((opts (list :with-toc nil :html-self-link-headlines nil
                          :with-latex mode)))
          (pcase-dolist (`(,path ,href)
                         '(("https://example.org/" "https://example.org/")
                           ("#dest" "#dest") ("spot" "#spot") ("(step)" "#sample")))
            (dolist (forward '(nil t))
              (pcase-dolist (`(,math ,text)
                             '(("\\eqref{energy}" "(1)")
                               ("\\(\\eqref{energy}\\)" "(1)")
                               ("\\(\\href{https://example.net/}{x}\\)" "x")))
                (ert-info ((format "%s destination=%s forward=%S math=%s"
                                   mode path forward math))
                  (let* ((link (format "[[%s][See %s here]]\n\n" path math))
                         (doc (concat targets
                                      (if forward (concat link equation)
                                        (concat equation link))
                                      "Outside \\eqref{energy}.\n"))
                         (tree (t-test-combination-dom doc opts))
                         (outer (car (dom-by-tag tree 'a))))
                    ($l (t-test-hrefs tree) (list href "#mjx-eqn%3Aenergy"))
                    ($l (length (dom-by-id tree "^mjx-eqn:energy$")) 1)
                    (if (and (eq mode 'svg-by-mathjax) (string-prefix-p "\\(" math))
                        ($s (dom-by-tag outer 'use))
                      ($l (dom-inner-text outer) (concat "See " text " here")))))))
            ;; Missing labels still fail inside a link, even though the
            ;; equation's own navigation link would have been stripped.
            (dolist (math '("\\eqref{missing}" "\\(\\eqref{missing}\\)"))
              (let* ((doc (concat "Intro.\n\n" (format "[[%s][%s]]\n\n" path math)
                                  targets equation))
                     (msg (cadr ($e! (org-export-string-as doc 'w3ctr t opts)
                                     'org-w3ctr-error))))
                ($s (string-search "line 3" msg))
                ($s (string-search "unresolved equation reference" msg))
                ($s (string-search "missing" msg))))))))))

;;; Source structure

(ert-deftest t-check-backend-transcoder-order ()
  "The backend's transcoder order follows the source definition order.
Static check; see the comments for what it does not catch."
  ;; The alist of `org-export-define-backend' says "the pairs follow
  ;; the order of their implementations below": this compares the two
  ;; literally, for every transcoder in the backend, by the order of
  ;; the def heads in the source file.  A reordering, a dropped entry,
  ;; and a transcoder whose def is gone all fail the compare.  What it
  ;; cannot see: a `;;;;' section header renamed, or a defun that
  ;; moves to another section while keeping the file order.  Skipped
  ;; when the source file is not next to the loaded build.
  (let* ((build (symbol-file 't--pget 'defun))
         (source (and build ($c (file-name-sans-extension build) ".el"))))
    (skip-unless (and source (file-readable-p source)))
    (let* ((alist (org-export-backend-transcoders
                   (org-export-get-backend 'w3ctr)))
           (fns (delq nil (mapcar #'cdr alist)))
           ;; The source spells `org-w3ctr-foo' as `t-foo'; every def
           ;; head in the file uses the shorthand.
           (short (mapcar (lambda (fn)
                            ($c "t-" (substring (symbol-name fn) 10)))
                          fns))
           ;; A def head at the start of a line: (defun NAME ...
           (def-re (rx line-start (zero-or-more blank)
                       "(" (or "defun" "defsubst"
                               "define-inline" "defmacro")
                       (one-or-more blank)
                       (group (one-or-more (not (any " \t\n()"))))))
           (defs (with-temp-buffer
                   (insert-file-contents source)
                   (goto-char (point-min))
                   (let (acc)
                     (while (re-search-forward def-re nil t)
                       (push (match-string 1) acc))
                     (nreverse acc))))
           ;; The same transcoders, in the order the source defines them.
           (expected (seq-filter (lambda (d) (member d short)) defs)))
      ($l expected short))))

(ert-deftest t-check-backend-option-order ()
  "The backend's `:options-alist' variables follow their definition order."
  (let* ((build (symbol-file 't--pget 'defun))
         (source (and build ($c (file-name-sans-extension build) ".el"))))
    (skip-unless (and source (file-readable-p source)))
    (let* ((opts (org-export-backend-options
                  (org-export-get-backend 'w3ctr)))
           (vars (delq nil
                       (mapcar (lambda (o)
                                 (let ((v (nth 3 o)))
                                   (and (symbolp v)
                                        (string-prefix-p "org-w3ctr-"
                                                         (symbol-name v))
                                        ($c "t-"
                                            (substring (symbol-name v)
                                                       10)))))
                               opts)))
           (var-re (rx line-start (zero-or-more blank)
                       "(" (or "defcustom" "defvar" "defconst")
                       (one-or-more blank)
                       (group (one-or-more (not (any " \t\n()"))))))
           (defs (with-temp-buffer
                   (insert-file-contents source)
                   (goto-char (point-min))
                   (let (acc)
                     (while (re-search-forward var-re nil t)
                       (push (match-string 1) acc))
                     (nreverse acc))))
           (expected (seq-filter (lambda (d) (member d vars)) defs)))
      ($l expected vars))))

(ert-deftest t-check-backend-option-keyword-pairs ()
  "Paired public and parsed options use the same keyword."
  (let ((opts (org-export-backend-options
               (org-export-get-backend 'w3ctr))))
    (dolist (pair '((:html-link-navbar . :html-navbar-objects)
                    (:html-logo . :html-logo-objects)))
      (let ((primary (assq (car pair) opts))
            (parsed (assq (cdr pair) opts)))
        ($s primary)
        ($s parsed)
        ($l (nth 1 primary) (nth 1 parsed))
        ($q (nth 4 parsed) 'parse)))))

(ert-deftest t-check-required-function-options ()
  "Every option declared as a function must reject nil when used."
  ;; Exercise all required callbacks in one document.  A new function
  ;; option needs an active use here, even if its default is rarely used.
  (let* ((doc ($c "* TODO [#A] Title :tag:\n:PROPERTIES:\n:CUSTOM_ID: h\n:END:\n"
                  "[2026-12-12 Sat] \\(x\\) [[file:other.org::#ref][link]]\n\n"
                  "#+begin_x-card\nCard\n#+end_x-card\n\n"
                  "#+begin_src emacs-lisp\n(+ 1 2)\n#+end_src\n"))
         (opts (list :with-toc t :with-priority t :with-tags t
                     :with-todo-keywords t :with-latex 'custom
                     :html-fontify-method 'client
                     :html-special-block-alist '(("x-card" :style "x-card{}"))
                     :html-license 'cc-by-4.0 :html-use-cc-badges t
                     :html-include-fixup-js nil :html-head-include-style nil))
         (t--fontify-last-state nil)
         (backend (org-export-get-backend 'w3ctr))
         (required (seq-filter (lambda (entry)
                                 (eq (get (nth 3 entry) 'custom-type) 'function))
                               (org-export-backend-options backend))))
    ($s required)
    ;; Omission lets Org supply the configured defaults.
    ($s (stringp (org-export-string-as doc 'w3ctr nil opts)))
    (dolist (entry required)
      (let* ((key (car entry))
             (err ($e! (org-export-string-as doc 'w3ctr nil
                                             (append (list key nil) opts))
                       'org-w3ctr-error)))
        ($s (string-search (if (eq key :html-timestamp-format-function)
                               "timestamp format function"
                             (symbol-name key))
                           (cadr err)))
        ($s (string-search "nil" (cadr err)))))))

(ert-deftest t-check-defcustom-types ()
  "Every `org-w3ctr-*' user option default matches its `:type' widget."
  (require 'cus-edit)
  (let (bad)
    (mapatoms (lambda (sym)
                (when (and (string-prefix-p "org-w3ctr-" (symbol-name sym))
                           (get sym 'custom-type))
                  (let ((w (widget-convert (custom-variable-type sym))))
                    (unless (widget-apply w :match (default-value sym))
                      (push sym bad))))))
    (let ((w (widget-convert (custom-variable-type 't-with-latex))))
      (unless (widget-apply w :match t) (push 't-with-latex-alias bad)))
    ($n bad))
  ;; The license choices and safe predicate follow the license alist.
  (let ((widget (widget-convert (custom-variable-type 't-public-license)))
        (safe (get 't-public-license 'safe-local-variable)))
    (dolist (license (mapcar #'car t-public-license-alist))
      ($s (widget-apply widget :match license))
      ($s (funcall safe license)))
    ($n (widget-apply widget :match 'not-a-license))
    ($n (funcall safe 'not-a-license)))
  ;; The extension must stay within a single file name on all platforms.
  (let ((widget (widget-convert (custom-variable-type 't-extension)))
        (safe (get 't-extension 'safe-local-variable)))
    (dolist (value '("html" "" "mobile.html" "x #%\u00e9"))
      ($s (widget-apply widget :match value))
      ($s (funcall safe value)))
    (dolist (value '(".html" "mobile/html" "mobile\\html" "x\0y"))
      ($n (widget-apply widget :match value))
      ($n (funcall safe value))))
  ;; The style-file widget accepts nil or an absolute file name.
  (let ((widget (widget-convert (custom-variable-type 't-style-file))))
    ($s (widget-apply widget :match nil))
    ($s (widget-apply widget :match (expand-file-name "assets/style.css" t--dir)))
    ($n (widget-apply widget :match "assets/style.css"))
    ($n (widget-apply widget :match 42))))

;; Local Variables:
;; read-symbol-shorthands: (("t-" . "org-w3ctr-") ("$" . "org-w3ctr:test-"))
;; coding: utf-8-unix
;; indent-tabs-mode: nil
;; fill-column: 72
;; End:
