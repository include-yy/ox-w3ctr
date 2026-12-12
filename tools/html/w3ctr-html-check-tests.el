;;; w3ctr-html-check-tests.el --- Independent HTML checker tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Run from the repository root with Emacs arguments
;;   --batch -Q -L tools/html -l w3ctr-html-check-tests -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'w3ctr-html-check)

(ert-deftest w3ctr-html-check-anchors ()
  "Count actual attributes, including forward and non-ASCII references."
  (let* ((html (concat "<a href='#mjx-eqn%3A%CE%B1'>equation</a>"
                       "<math><mtd id='mjx-eqn:&#x3b1;'></mtd></math>"
                       "<a HREF=#a%2Bb>plus</a><i ID=a+b></i>"
                       "<a href='#a&amp;b'>amp</a><i id='a&amp;b'></i>"
                       "<a href='#foo%2520'></a><i id='foo%20'></i>"
                       "<a href='#'></a><a href='other.html#x'></a>"
                       "<a href='#%E4%B8%AD'></a><i id='中'></i>"))
         (result (w3ctr-html-check html)))
    (should (= 5 (hash-table-count (plist-get result :ids))))
    (should (= 5 (plist-get result :links)))
    (should (w3ctr-html-assert html))))

(ert-deftest w3ctr-html-check-duplicates ()
  "Detect collisions across namespaces on literal and decoded IDs."
  (let* ((html (concat "<section id='mjx-eqn:x'></section>"
                       "<svg><g id=\"mjx-eqn&#58;x\"/></svg>"
                       "<i id='X'></i><b id='x'></b>"
                       "<i id='org1234567'></i><b id='org9876543'></b>"))
         (result (w3ctr-html-check html)))
    (should (equal (plist-get result :duplicates) '("mjx-eqn:x")))
    (should-error (w3ctr-html-assert html))))

(ert-deftest w3ctr-html-check-fragments ()
  "Check HTML, MathML and SVG fragment references in the same document."
  (let* ((html (concat "<svg><use xlink:href='#missing'/><use href='#known'/>"
                       "<path id='known'/></svg><math><mrow href='#bad%3Aid'/></math>"
                       "<a href='#missing'>twice</a><a href='#KNOWN'>case</a>"))
         (result (w3ctr-html-check html)))
    (should (equal (sort (plist-get result :unresolved) #'string<)
                   '("KNOWN" "bad:id" "missing")))
    (should-error (w3ctr-html-assert html))))

(ert-deftest w3ctr-html-check-opaque ()
  "Quoted text, script bodies and inert fragments must not invent targets."
  (let* ((html (concat "<!-- <a id='x' href='#ghost'> -->"
                       "<style id='s'>/* <section id='x'> */</style>"
                       "<script id='j'>let a = \"<a href='#ghost'><div>\";</script>"
                       "<textarea><a href='#ghost'>text</a></textarea>"
                       "<template><i id='x'></i><a href='#ghost'></a></template>"
                       "<p title=\"a > b <a href='#ghost'>\" id='x'>"
                       "&lt;div&gt; &alpha; <br><img src=x alt=''></p>"
                       "<a href='#s'>style</a><a href='#j'>script</a>"))
         (result (w3ctr-html-check html)))
    (should (= 3 (hash-table-count (plist-get result :ids))))
    (should (w3ctr-html-assert html))
    (should-error (w3ctr-html-assert
                   "<template><i id='x'></i></template><a href='#x'>x</a>"))))

(ert-deftest w3ctr-html-check-nesting ()
  "Recovering the source as HTML must not hide nesting errors."
  (dolist (html '("<a href='#x' id='x'>one<a>two</a></a>"
                  "<p>before<div>block</div>after</p>"
                  "<h2><em><section>x</section></em></h2>"
                  "<span><details><summary>title</summary></details></span>"
                  "<ol><li>a</li><ol><li>b</li></ol></ol>"
                  "<main><span/></main>"
                  "<li>orphan</li>" "<table><td>x</td></table>"
                  "<a><span><button disabled>go</button></span></a>"
                  "<a><span tabindex='-1'>go</span></a>"
                  "<a><audio controls></audio></a>"
                  "<a><input></a>" "<a><img usemap='#map'></a>"
                  "<a><math><mrow href='https://example.org/'/></math></a>"))
    (ert-info (html)
      (should (plist-get (w3ctr-html-check html) :nesting))
      (should-error (w3ctr-html-assert html)))))

(ert-deftest w3ctr-html-check-balanced ()
  "Require balanced exported markup, including the original list regression."
  (dolist (html '("" "<main><ol><li>One</li></main>" "<div><b></div></b>"
                  "<div title='missing>" "<!-- unfinished" "<script>unfinished"))
    (ert-info (html) (should-error (w3ctr-html-assert html)))))

(ert-deftest w3ctr-html-check-valid-content ()
  "Allow linked images, SVG glyph uses and legal flow inside links."
  (dolist (html '("<p>A <a><img src='i.png'><input type='HIDDEN'></a></p>"
                  "<ul><li><a><div>label</div></a><ul><li>x</li></ul></li></ul>"
                  "<a><template><button>sample</button></template></a>"
                  "<a><svg><defs><path id='g'/></defs><use href='#g'/></svg></a>"
                  "<p>2 &lt; 3<br>ok <span><strong>x</strong></span></p>"
                  "<p><ruby>word<rt>sound</rt></ruby></p>"
                  "<table><tbody><tr><td>cell</td></tr></tbody></table>"))
    (ert-info (html) (should (w3ctr-html-assert html)))))

(ert-deftest w3ctr-html-check-source-location ()
  "Report the original violation even if HTML recovery splits the nodes."
  (let* ((html "<p title='a > b'>\n<!-- <div> -->\n<div>x</div></p>")
         (result (w3ctr-html-check html)))
    (should (equal (plist-get result :nesting)
                   '("<div> inside <p> at HTML line 3")))))

(ert-deftest w3ctr-html-check-unavailable ()
  "A missing parser must never count as a successful check."
  (cl-letf (((symbol-function 'libxml-available-p) (lambda () nil)))
    (should-error (w3ctr-html-check "<p>Text</p>")))
  (dolist (parser '(libxml-parse-xml-region libxml-parse-html-region))
    (cl-letf (((symbol-function parser) #'ignore))
      (should-error (w3ctr-html-check "<p>Text</p>")))))

(provide 'w3ctr-html-check-tests)
;;; w3ctr-html-check-tests.el ends here
