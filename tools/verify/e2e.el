;;; e2e.el --- Check the MathJax export pipeline -*- lexical-binding: t; -*-
;; End-to-end check of the jsonrpc.el <-> node pipeline.  Load the package,
;; then drive the two MathJax modes directly and through a real export.
(setq load-prefer-newer t)
(require 'ox-w3ctr)

(let* ((frag "\\(x^2\\)")
       (norm (org-w3ctr--normalize-latex (org-w3ctr--split-latex "$x^2$"))))
  (unless (equal norm frag)
    (error "Expected normalized TeX %S, got %S" frag norm))
  (princ (format "norm = %S\n" norm))
  (let ((mml (org-w3ctr--format-latex frag 'mathml-by-mathjax nil))
        (svg (org-w3ctr--format-latex frag 'svg-by-mathjax nil)))
    (unless (string-match-p (rx bos "<math" (or space ">")) mml)
      (error "Missing MathML root"))
    (unless (string-match-p (rx bos "<svg" (or space ">")) svg)
      (error "Missing SVG root"))
    (princ (format "mml  = %s\nsvg  = %s\n" mml svg))))

(let* ((org-w3ctr-with-latex 'mathml-by-mathjax)
       (out (org-export-string-as "* H\n\\(x^2\\)" 'w3ctr nil)))
  (unless (string-match-p (rx "<math" (or space ">")) out)
    (error "No MathML in exported HTML"))
  (princ "e2e has <math: t\n"))

(unless (jsonrpc-running-p (org-w3ctr--jrpc--conn org-w3ctr--jstools))
  (error "Node helper disconnected"))
(princ "conn live: t\n")

;;; e2e.el ends here
