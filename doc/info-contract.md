# Communication Channel (`info`) Contract

Inventory and access matrix of every property in the Org export
communication channel (`info` plist) visible to `ox-w3ctr`.

All reads and writes inside `ox-w3ctr.el` go through `t--pget` /
`t--pput` (backed by the OINFO cache when `org-w3ctr-oinfo-enabled` is
non-nil).  `ox-w3ctr.el` asserts at load time that `plist-put` mutates a
non-empty plist in place so transcoders share `info` by identity.

The tables below are auto-generated from `ox.el` and `ox-w3ctr.el`:

```bash
emacs --batch -L . -l tools/doc/gen-info-contract.el            # regenerate
emacs --batch -L . -l tools/doc/gen-info-contract.el -- --check # drift check
```

<!-- BEGIN GENERATED -->
## 1. `ox-w3ctr` Back-End Options (`:options-alist`, 77 keys)

Dead options (0 readers): **0**.

| Key | Keyword | `#+OPTIONS` | Default | Behavior | OINFO | Readers |
|---|---|---|---|---|---|---|
| `:html-footnote-wrapper` | — | — | `org-w3ctr-footnote-wrapper` | — | — | `org-w3ctr--footnote-wrap` |
| `:html-footnote-separator` | — | — | `org-w3ctr-footnote-separator` | — | — | `org-w3ctr-footnote-reference` |
| `:html-footnote-section-title` | — | — | `org-w3ctr-footnote-section-title` | — | — | `org-w3ctr--footnote-section` |
| `:html-checkbox-type` | — | — | `org-w3ctr-checkbox-type` | — | yes | `org-w3ctr--format-checkbox` |
| `:html-special-block-alist` | — | — | `org-w3ctr-special-block-alist` | — | — | `org-w3ctr--special-block-used-elements`, `org-w3ctr-special-block` |
| `:html-special-block-head-function` | — | — | `org-w3ctr-special-block-head-function` | — | — | `org-w3ctr--special-block-head` |
| `:with-latex` | — | `tex` | `org-w3ctr-with-latex` | — | yes | `org-w3ctr--has-math-p`, `org-w3ctr--latex-document-cache`, `org-w3ctr--latex-finalize-body`, `org-w3ctr--render-latex-fragment`, `org-w3ctr-latex-environment`, `org-w3ctr-math-head-default-function` |
| `:html-latex-preamble` | `HTML_LATEX` | — | — | `newline` | — | `org-w3ctr--latex-finalize-body`, `org-w3ctr--render-math-document` |
| `:html-math-custom-format-function` | — | — | `org-w3ctr-math-custom-format-function` | — | yes | `org-w3ctr--latex-custom-output` |
| `:html-fontify-faces` | — | — | `org-w3ctr-fontify-faces` | — | — | `org-w3ctr--fontify-face-table` |
| `:html-fontify-extra-faces` | — | — | `org-w3ctr-fontify-extra-faces` | — | — | `org-w3ctr--fontify-face-table` |
| `:html-fontify-lang-alist` | — | — | `org-w3ctr-fontify-lang-alist` | — | — | `org-w3ctr--fontify-lang-entry` |
| `:html-fontify-face-fallback` | — | — | `org-w3ctr-fontify-face-fallback` | — | — | `org-w3ctr--font-lock-tokens`, `org-w3ctr--fontify-check-options` |
| `:html-fontify-run-mode-hooks` | — | — | `org-w3ctr-fontify-run-mode-hooks` | — | — | `org-w3ctr--font-lock-tokens` |
| `:html-fontify-reuse-buffer` | — | — | `org-w3ctr-fontify-reuse-buffer` | — | — | `org-w3ctr--font-lock-tokens` |
| `:html-fontify-shiki-timeout` | — | — | `org-w3ctr-fontify-shiki-timeout` | — | — | `org-w3ctr--fontify-check-options`, `org-w3ctr--shiki-languages`, `org-w3ctr--shiki-tokens` |
| `:html-fontify-method` | — | `fontify` | `org-w3ctr-fontify-method` | — | — | `org-w3ctr--fontify-chain-for` |
| `:html-fontify-on-error` | — | — | `org-w3ctr-fontify-on-error` | — | — | `org-w3ctr--fontify-check-options`, `org-w3ctr--fontify-failure`, `org-w3ctr--fontify-unavailable` |
| `:html-fontify-unknown-language` | — | — | `org-w3ctr-fontify-unknown-language` | — | — | `org-w3ctr--fontify-check-options`, `org-w3ctr--fontify-unknown` |
| `:html-fontify-client-config` | — | — | `org-w3ctr-fontify-client-config` | — | — | `org-w3ctr-fontify-client-head-default-function` |
| `:html-fontify-client-head-function` | — | — | `org-w3ctr-fontify-client-head-function` | — | — | `org-w3ctr--build-fontify-client-head` |
| `:html-text-markup-alist` | — | — | `org-w3ctr-text-markup-alist` | — | yes | `org-w3ctr--wrap-markup`, `org-w3ctr-options-filter` |
| `:html-timezone` | `HTML_TIMEZONE` | — | `org-w3ctr-timezone` | — | yes | `org-w3ctr--read-timezone`, `org-w3ctr-timestamp-default-format-function` |
| `:html-export-timezone` | `HTML_EXPORT_TIMEZONE` | — | `org-w3ctr-export-timezone` | — | yes | `org-w3ctr--read-timezone` |
| `:html-timestamp-formats` | — | — | `org-w3ctr-timestamp-formats` | — | yes | `org-w3ctr--checked-timestamp-formats` |
| `:html-timestamp-format-function` | — | — | `org-w3ctr-timestamp-format-function` | — | yes | `org-w3ctr-timestamp` |
| `:html-link-org-files-as-html` | — | — | `org-w3ctr-link-org-files-as-html` | — | yes | `org-w3ctr--link-org-files-as-html` |
| `:html-inline-images` | — | `html-inline-images` | `org-w3ctr-inline-images` | — | yes | `org-w3ctr--link-image-p`, `org-w3ctr--render-logo-link`, `org-w3ctr-image-link-filter`, `org-w3ctr-options-filter`, `org-w3ctr-standalone-image-p` |
| `:html-inline-image-rules` | — | — | `org-w3ctr-inline-image-rules` | — | yes | `org-w3ctr--expand-image-links`, `org-w3ctr--link-image-p`, `org-w3ctr-inline-image-p`, `org-w3ctr-options-filter` |
| `:html-extension` | — | — | `org-w3ctr-extension` | — | yes | `org-w3ctr--link-org-files-as-html` |
| `:html-external-link-function` | — | — | `org-w3ctr-external-link-function` | — | yes | `org-w3ctr--resolve-external-link` |
| `:html-todo-kwd-class-prefix` | — | — | `org-w3ctr-todo-kwd-class-prefix` | — | yes | `org-w3ctr-todo-default-format-function` |
| `:html-todo-format-function` | — | — | `org-w3ctr-todo-format-function` | — | yes | `org-w3ctr--todo` |
| `:html-priority-format-function` | — | — | `org-w3ctr-priority-format-function` | — | yes | `org-w3ctr--priority` |
| `:html-tags-format-function` | — | — | `org-w3ctr-tags-format-function` | — | yes | `org-w3ctr--tags` |
| `:html-tag-class-prefix` | — | — | `org-w3ctr-tag-class-prefix` | — | yes | `org-w3ctr-tags-default-format-function` |
| `:html-headline-format-function` | — | — | `org-w3ctr-headline-format-function` | — | yes | `org-w3ctr--build-bare-headline` |
| `:html-toplevel-hlevel` | — | — | `org-w3ctr-toplevel-hlevel` | — | yes | `org-w3ctr--build-table-of-contents`, `org-w3ctr--get-headline-hlevel` |
| `:html-honor-ox-headline-levels` | — | — | `org-w3ctr-honor-ox-headline-levels` | — | yes | `org-w3ctr--low-level-headline-p` |
| `:html-container` | — | — | `org-w3ctr-container-element` | — | yes | `org-w3ctr--headline-container` |
| `:html-self-link-headlines` | — | `html-self-link-headlines` | `org-w3ctr-self-link-headlines` | — | yes | `org-w3ctr--headline-self-link`, `org-w3ctr-options-filter` |
| `:html-heading-format-function` | — | — | `org-w3ctr-heading-format-function` | — | yes | `org-w3ctr--build-normal-headline` |
| `:html-viewport` | — | — | `org-w3ctr-viewport` | — | — | `org-w3ctr--build-viewport-options` |
| `:html-meta-tags` | — | — | `org-w3ctr-meta-tags` | — | — | `org-w3ctr--build-meta-tags` |
| `:author` | `AUTHOR` | — | `user-full-name` | `space` | — | `org-w3ctr--get-info-author` |
| `:description` | `DESCRIPTION` | — | — | `newline` | — | `org-w3ctr-meta-tags-default` |
| `:keywords` | `KEYWORDS` | — | — | `space` | — | `org-w3ctr-meta-tags-default` |
| `:html-mathjax-config` | — | — | `org-w3ctr-mathjax-config` | — | — | `org-w3ctr-math-head-default-function` |
| `:html-math-head-function` | — | — | `org-w3ctr-math-head-function` | — | — | `org-w3ctr--build-math-config` |
| `:html-head` | `HTML_HEAD` | — | `org-w3ctr-head` | `newline` | — | `org-w3ctr--build-head` |
| `:html-head-extra` | `HTML_HEAD_EXTRA` | — | `org-w3ctr-head-extra` | `newline` | — | `org-w3ctr--build-head` |
| `:html-head-include-style` | — | `html-style` | `org-w3ctr-head-include-style` | — | — | `org-w3ctr--use-default-style-p`, `org-w3ctr-options-filter` |
| `:html-link-home` | `HTML_LINK_HOME` | — | `org-w3ctr-link-home` | — | — | `org-w3ctr--format-legacy-navbar` |
| `:html-link-up` | `HTML_LINK_UP` | — | `org-w3ctr-link-up` | — | — | `org-w3ctr--format-legacy-navbar` |
| `:html-home/up-format` | `HTML_HOME/UP_FORMAT` | — | `org-w3ctr-home/up-format` | `newline` | — | `org-w3ctr--format-legacy-navbar` |
| `:html-link-navbar` | `HTML_LINK_NAVBAR` | — | `org-w3ctr-link-navbar` | — | — | `org-w3ctr--prepare-navbar`, `org-w3ctr-navbar-default-format-function`, `org-w3ctr-options-filter` |
| `:html-navbar-objects` | `HTML_LINK_NAVBAR` | — | — | `parse` | — | `org-w3ctr--prepare-navbar`, `org-w3ctr-options-filter` |
| `:html-navbar-format-function` | — | — | `org-w3ctr-navbar-format-function` | — | — | `org-w3ctr--prepare-navbar`, `org-w3ctr-template-1` |
| `:html-use-cc-badges` | — | `cc-badges` | `org-w3ctr-use-cc-badges` | — | — | `org-w3ctr-license-default-format-function`, `org-w3ctr-options-filter` |
| `:html-license` | — | `license` | `org-w3ctr-public-license` | — | — | `org-w3ctr-license-default-format-function` |
| `:html-license-format-function` | — | — | `org-w3ctr-license-format-function` | — | — | `org-w3ctr-format-public-license` |
| `:html-cc-badges-format-function` | — | — | `org-w3ctr-cc-badges-format-function` | — | — | `org-w3ctr-license-default-format-function` |
| `:html-include-preamble` | — | `html-preamble` | `t` | — | — | `org-w3ctr--build-pre/postamble`, `org-w3ctr-options-filter` |
| `:html-preamble` | — | — | `org-w3ctr-preamble` | — | — | `org-w3ctr--build-pre/postamble` |
| `:html-include-postamble` | — | `html-postamble` | `t` | — | — | `org-w3ctr--build-pre/postamble`, `org-w3ctr-options-filter` |
| `:html-postamble` | — | — | `org-w3ctr-postamble` | — | — | `org-w3ctr--build-pre/postamble` |
| `:creator` | `CREATOR` | — | `org-w3ctr-creator-string` | — | — | `org-w3ctr-preamble-default-function` |
| `:html-toc-element` | — | — | `org-w3ctr-toc-element` | — | — | `org-w3ctr--get-info-toc-element` |
| `:html-toc-title` | — | — | `org-w3ctr-toc-title` | — | — | `org-w3ctr--build-table-of-contents` |
| `:html-toc-headline-format-function` | — | — | `org-w3ctr-toc-headline-format-function` | — | — | `org-w3ctr--build-toc` |
| `:html-logo` | `HTML_LOGO` | — | `org-w3ctr-logo` | — | — | `org-w3ctr-logo-default-format-function`, `org-w3ctr-options-filter` |
| `:html-logo-objects` | `HTML_LOGO` | — | — | `parse` | — | `org-w3ctr-logo-default-format-function`, `org-w3ctr-options-filter` |
| `:html-logo-format-function` | — | — | `org-w3ctr-logo-format-function` | — | — | `org-w3ctr-template-1` |
| `:html-include-fixup-js` | — | `fixup-js` | `org-w3ctr-include-fixup-js` | — | — | `org-w3ctr-options-filter`, `org-w3ctr-template-1` |
| `:html-fixup-js` | `HTML_FIXUP_JS` | — | `org-w3ctr-fixup-js` | `newline` | — | `org-w3ctr-template-1` |
| `:subtitle` | `SUBTITLE` | — | — | `parse` | — | `org-w3ctr--build-title` |
| `:html-indent` | — | — | `org-w3ctr-indent` | — | — | `org-w3ctr-final-function` |

## 2. `ox.el` Global Options (`org-export-options-alist`, 45 keys)

### 2.1 Read directly by `ox-w3ctr` (19 keys)

| Key | Keyword | `#+OPTIONS` | Overridden | OINFO | Readers |
|---|---|---|---|---|---|
| `:author` | `AUTHOR` | — | yes | — | `org-w3ctr--get-info-author` |
| `:creator` | `CREATOR` | — | yes | — | `org-w3ctr-preamble-default-function` |
| `:date` | `DATE` | — | no | — | `org-w3ctr--get-info-date` |
| `:expand-links` | — | `expand-links` | no | — | `org-w3ctr-image-link-filter` |
| `:language` | `LANGUAGE` | — | no | — | `org-w3ctr-template-1` |
| `:preserve-breaks` | — | `\n` | no | yes | `org-w3ctr-plain-text` |
| `:time-stamp-file` | — | `timestamp` | no | — | `org-w3ctr--get-info-file-timestamp` |
| `:title` | `TITLE` | — | no | yes | `org-w3ctr--build-title`, `org-w3ctr--get-info-title-raw` |
| `:with-author` | — | `author` | no | — | `org-w3ctr--get-info-author` |
| `:with-creator` | — | `creator` | no | — | `org-w3ctr-preamble-default-function` |
| `:with-date` | — | `date` | no | — | `org-w3ctr-preamble-default-function` |
| `:with-latex` | — | `tex` | yes | yes | `org-w3ctr--has-math-p`, `org-w3ctr--latex-document-cache`, `org-w3ctr--latex-finalize-body`, `org-w3ctr--render-latex-fragment`, `org-w3ctr-latex-environment`, `org-w3ctr-math-head-default-function` |
| `:with-priority` | — | `pri` | no | yes | `org-w3ctr--build-bare-headline` |
| `:with-smart-quotes` | — | `'` | no | yes | `org-w3ctr-plain-text` |
| `:with-special-strings` | — | `-` | no | yes | `org-w3ctr-plain-text`, `org-w3ctr-timestamp-default-format-function` |
| `:with-tags` | — | `tags` | no | yes | `org-w3ctr--build-bare-headline` |
| `:with-title` | — | `title` | no | — | `org-w3ctr--build-title` |
| `:with-toc` | — | `toc` | no | — | `org-w3ctr--build-table-of-contents`, `org-w3ctr--latex-index-contents` |
| `:with-todo-keywords` | — | `todo` | no | yes | `org-w3ctr--build-bare-headline` |

### 2.2 Handled upstream by `ox.el` / `oc.el` (23 keys)

`:cite-export`, `:exclude-tags`, `:headline-levels`, `:section-numbers`, `:select-tags`, `:with-archived-trees`, `:with-broken-links`, `:with-cite-processors`, `:with-clocks`, `:with-drawers`, `:with-emphasize`, `:with-entities`, `:with-fixed-width`, `:with-footnotes`, `:with-inlinetasks`, `:with-planning`, `:with-properties`, `:with-special-rows`, `:with-statistics-cookies`, `:with-sub-superscript`, `:with-tables`, `:with-tasks`, `:with-timestamps`

### 2.3 Unread / ignored by `ox-w3ctr` (3 keys)

| Key | Keyword | `#+OPTIONS` |
|---|---|---|
| `:email` | `EMAIL` | — |
| `:other-languages` | `OTHER_LANGUAGES` | — |
| `:with-email` | — | `email` |

## 3. `ox.el` / `ext-plist` Framework Keys Touched by `ox-w3ctr` (8 keys)

| Key | OINFO | Readers | Writers |
|---|---|---|---|
| `:back-end` | — | `org-w3ctr--build-bare-headline`, `org-w3ctr--render-toc-entries`, `org-w3ctr--sexp2html` | `org-w3ctr--render-toc-entries` |
| `:base-directory` | — | `org-w3ctr--link-dispatch`, `org-w3ctr--link-path` | — |
| `:export-options` | — | `org-w3ctr--prepare-navbar`, `org-w3ctr-inner-template` | — |
| `:exported-data` | — | `org-w3ctr--render-logo-link`, `org-w3ctr--render-toc-entries` | `org-w3ctr--render-logo-link`, `org-w3ctr--render-toc-entries` |
| `:id-alist` | — | `org-w3ctr--resolve-id-link` | — |
| `:input-file` | — | `org-w3ctr--get-info-mtime` | — |
| `:parse-tree` | — | `org-w3ctr--block-line-offset`, `org-w3ctr--document-body-roots`, `org-w3ctr--headline-id-tables`, `org-w3ctr--latex-server-output`, `org-w3ctr-example-block`, `org-w3ctr-src-block` | — |
| `:translate-alist` | — | `org-w3ctr--render-toc-entries` | `org-w3ctr--render-toc-entries` |

## 4. `ox-w3ctr` Private Runtime Slots (17 keys)

| Key | OINFO | Readers | Writers |
|---|---|---|---|
| `:html-client-fontify-langs` | — | `org-w3ctr--build-head`, `org-w3ctr--client-tokens` | `org-w3ctr--client-tokens` |
| `:html-coderef-cache` | yes | `org-w3ctr--coderef-table` | `org-w3ctr--coderef-table` |
| `:html-fontify-state` | yes | `org-w3ctr--fontify-face-table`, `org-w3ctr--fontify-lang-entry`, `org-w3ctr--fontify-slugs`, `org-w3ctr--fontify-state` | `org-w3ctr--fontify-state` |
| `:html-footnote-definitions` | — | `org-w3ctr--footnote-definitions` | `org-w3ctr--footnote-definitions` |
| `:html-headline-id-tables` | — | `org-w3ctr--headline-id-tables` | `org-w3ctr--headline-id-tables` |
| `:html-latex-cache` | — | `org-w3ctr--latex-document-cache` | `org-w3ctr--latex-document-cache` |
| `:html-latex-targets` | — | `org-w3ctr--latex-finalize-body` | `org-w3ctr--latex-document-cache` |
| `:html-link-description-errors` | yes | `org-w3ctr--check-link-description`, `org-w3ctr--record-link-problem` | `org-w3ctr--record-link-problem` |
| `:html-logo-source` | — | `org-w3ctr-logo-default-format-function` | `org-w3ctr-options-filter` |
| `:html-math-count` | — | `org-w3ctr--format-latex`, `org-w3ctr--has-math-p` | `org-w3ctr--format-latex` |
| `:html-math-head` | — | `org-w3ctr-math-head-default-function` | `org-w3ctr--render-math-document` |
| `:html-navbar-source` | — | `org-w3ctr--prepare-navbar` | `org-w3ctr-options-filter` |
| `:html-reference-cache` | yes | `org-w3ctr--check-id-fragments`, `org-w3ctr--reference-cache` | `org-w3ctr--reference-cache` |
| `:html-sexp-id-owners` | — | `org-w3ctr--register-sexp-ids` | `org-w3ctr--register-sexp-ids` |
| `:html-special-block-registry-checked` | yes | `org-w3ctr--special-block-validate-registry` | `org-w3ctr--special-block-validate-registry` |
| `:html-table-align-cache` | yes | `org-w3ctr--table-cell-align` | `org-w3ctr--table-cell-align` |
| `:zeroth-section-output` | — | `org-w3ctr-inner-template` | `org-w3ctr-section` |
<!-- END GENERATED -->

## 5. Contract Notes (Hand-Maintained)

- **Preamble metadata.** The default preamble reads `:with-date` and
  `:with-creator` before rendering their rows. Neither switch removes
  the underlying `:date` or `:creator` value from INFO.
- **Unread Org options.** W3CTR does not emit `:email`, `:with-email`
  or `:other-languages`.
- **No `ox-publish` integration**: `ox-w3ctr` deliberately does not
  integrate with `ox-publish`.  `:base-directory` is retained for
  external batch/site callers that supply it via `ext-plist` (when nil,
  `org-export-file-relative-name-maybe` is a no-op).
- **Changing export options.** Prefer the `:filter-options` stage. A filter in
  `org-export-filter-options-functions` can use `plist-put` and return
  the updated INFO before transcoding begins. During transcoding, use the
  internal helper `org-w3ctr--pput` to update keys marked `yes` in the
  OINFO column. A direct `plist-put` leaves the identity of INFO unchanged,
  so later reads can return the cached value until another export evicts
  it or the cache is cleared.
- **Image rules.** `org-w3ctr-options-filter` checks
  `:html-inline-image-rules` once before parsing. Later filters that
  replace the rules must supply a valid list. Direct callers of image
  predicates and transcoders have the same responsibility. See
  [validation and user filters](design-notes.md#validation-and-user-filters).
- **Logo links.** The default logo formatter temporarily enables
  `:html-inline-images` and uses a fresh `:exported-data` cache. Both
  original values are restored even if rendering fails.
- **Mutated framework slots**: `:back-end`, `:translate-alist`, and
  `:exported-data` are temporarily swapped during sub-exports (e.g., TOC
  entry rendering) and restored afterward.
- **Other `ox.el` framework slots** (not directly read/written by
  `ox-w3ctr.el`): `:input-buffer`, `:headline-offset`,
  `:headline-numbering`, `:ignore-list`, `:internal-references`,
  `:crossrefs`, `:filetags`, `ox.el` lazy caches
  (`:footnote-definition-cache`, `:id-local-cache`,
  `:resolve-fuzzy-link-cache`, `:smart-quote-cache`,
  `:table-cell-alignment-cache`, `:table-cell-width-cache`,
  `:table-header-cache`, `:table-row-group-cache`,
  `:table-row-number-cache`), `oc.el` citation keys (`:bibliography`,
  `:citations`), and the 40+ `:filter-*` slots (`ox-w3ctr` registers
  `:filter-options`, `:filter-parse-tree` and `:filter-final-output`).
- **Naming notes**
  - `:html-latex-preamble` collects `#+HTML_LATEX:` lines for client and
    server MathJax. W3CTR ignores `#+LATEX:` lines intended for `ox-latex`.
  - Property vs `defcustom` asymmetries: `:html-container` vs
    `org-w3ctr-container-element` (`ox-html` legacy), `:html-license` vs
    `org-w3ctr-public-license`.
  - `:zeroth-section-output` is the sole private runtime slot without
    the `:html-` prefix.
