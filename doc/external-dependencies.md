# External dependencies of ox-w3ctr

The back-end registers directly with [Org's export framework](../ox-w3ctr.el#L129).
To check a change, start with the [Org interfaces](#org-interfaces) and the
[full inventory](#all-external-functions-and-variables). The separate
[INFO contract](info-contract.md) covers keys exchanged with Org.

## Reproduce the inventory

Run from the repository root in a fresh Emacs process.

```sh
emacs --batch -L . -l tools/doc/gen-external-dependencies.el
emacs --batch -L . -l tools/doc/gen-external-dependencies.el -- --check
```

The [generator](../tools/doc/gen-external-dependencies.el) loads the source with
`org-export-backends` set to nil. It reads unexpanded forms with the package's
symbol shorthands, distinguishes function and variable references, and
checks unclassified Org symbols against a second pass over raw tokens.
The walker handles the forms used here. Review it when adding new macros,
quoted callback tables or dynamic lookups. It cannot infer arbitrary user
callbacks, evaluated code or dependencies introduced by macro expansion.
Provider names and autoload status can vary across Emacs and Org builds.

## Isolation test and compatibility notes

At `31a88c7` on Emacs 32.0.50 and Org 10.0-pre, the default Org backend
list loaded both `ox-html` and `ox-latex`. With that list disabled, the only
test explicitly requiring HTML was [the HTML5 element list comparison](../ox-w3ctr-tests.el#L3103).
Excluding that comparison, both source and compiled runs passed 411 tests
with one expected skip and neither backend loaded. The complete suite
passed 412 tests with the same skip. The only direct call whose load state
changed between profiles was `table-generate-source`, available through
autoload in the isolated process.

The navbar uses Org's internal `org-export--remove-uninterpreted-data`
to apply the same export switches to Lisp input as to parsed keywords.
When updating Org, check `org-w3ctr-navbar-default-format-function-org-text`,
[how TOC rendering switches INFO slots](../ox-w3ctr.el#L4235) and
[how image expansion invokes the link parser](../ox-w3ctr.el#L2484).
The inventory describes the tested build and does not establish a minimum version.

<!-- BEGIN GENERATED -->
The source uses **370 functions, macros and special forms** and **30 variables**.
Of these, **83** belong to Org.

Explicit requires are `inline`, `jsonrpc`, `ox`, `pcase`, `seq`, `subr-x`, `time-date`, `url-util`, `xml`.

Functions still autoloaded with default backends disabled are `html-mode`, `table-generate-source`.

## Org interfaces

Counts include function values and availability checks. Line numbers link to the first occurrence.

| Library | Symbol | Kind | Uses | Line |
|---|---|---|---:|---:|
| `ob-core` | `org-babel-parse-header-arguments` | function | 2 | [2475](../ox-w3ctr.el#L2475) |
| `org-src` | `org-coderef-label-format` | variable | 1 | [6461](../ox-w3ctr.el#L6461) |
| `org-macs` | `org-combine-plists` | function | 1 | [9803](../ox-w3ctr.el#L9803) |
| `org-compat` | `org-count-lines` | function | 1 | [6638](../ox-w3ctr.el#L6638) |
| `org` | `org-display-custom-times` | variable | 1 | [7412](../ox-w3ctr.el#L7412) |
| `org` | `org-done-keywords` | variable | 2 | [7997](../ox-w3ctr.el#L7997) |
| `org-element-ast` | `org-element-adopt` | function | 1 | [2598](../ox-w3ctr.el#L2598) |
| `org-element` | `org-element-all-objects` | variable | 1 | [9613](../ox-w3ctr.el#L9613) |
| `org-element-ast` | `org-element-contents` | function | 12 | [2559](../ox-w3ctr.el#L2559) |
| `org-element-ast` | `org-element-copy` | function | 3 | [7525](../ox-w3ctr.el#L7525) |
| `org-element` | `org-element-interpret-data` | function | 6 | [2297](../ox-w3ctr.el#L2297) |
| `org-element-ast` | `org-element-lineage` | function | 5 | [4277](../ox-w3ctr.el#L4277) |
| `org-element` | `org-element-link-parser` | function | 1 | [2575](../ox-w3ctr.el#L2575) |
| `org-element` | `org-element-map` | function | 10 | [2589](../ox-w3ctr.el#L2589) |
| `org-element` | `org-element-normalize-string` | function | 12 | [2743](../ox-w3ctr.el#L2743) |
| `org-element-ast` | `org-element-parent` | function | 7 | [2291](../ox-w3ctr.el#L2291) |
| `org-element` | `org-element-parse-secondary-string` | function | 2 | [9434](../ox-w3ctr.el#L9434) |
| `org-element-ast` | `org-element-property` | function | 149 | [2164](../ox-w3ctr.el#L2164) |
| `org-element-ast` | `org-element-put-property` | function | 2 | [7526](../ox-w3ctr.el#L7526) |
| `org-element` | `org-element-restriction` | function | 2 | [9435](../ox-w3ctr.el#L9435) |
| `org-element-ast` | `org-element-set-contents` | function | 1 | [2598](../ox-w3ctr.el#L2598) |
| `org-element` | `org-element-timestamp-interpreter` | function | 1 | [7512](../ox-w3ctr.el#L7512) |
| `org-element-ast` | `org-element-type` | function | 10 | [2283](../ox-w3ctr.el#L2283) |
| `org-element-ast` | `org-element-type-p` | function | 17 | [2365](../ox-w3ctr.el#L2365) |
| `ox` | `org-export--remove-uninterpreted-data` | function | 1 | [9645](../ox-w3ctr.el#L9645) |
| `ox` | `org-export-activate-smart-quotes` | function | 1 | [7078](../ox-w3ctr.el#L7078) |
| `ox` | `org-export-backend-options` | function | 1 | [6711](../ox-w3ctr.el#L6711) |
| `ox` | `org-export-coding-system` | variable | 1 | [9795](../ox-w3ctr.el#L9795) |
| `ox` | `org-export-collect-footnote-definitions` | function | 1 | [3086](../ox-w3ctr.el#L3086) |
| `ox` | `org-export-collect-headlines` | function | 2 | [3892](../ox-w3ctr.el#L3892) |
| `ox` | `org-export-collect-listings` | function | 2 | [3898](../ox-w3ctr.el#L3898) |
| `ox` | `org-export-collect-tables` | function | 2 | [3897](../ox-w3ctr.el#L3897) |
| `ox` | `org-export-custom-protocol-maybe` | function | 1 | [7925](../ox-w3ctr.el#L7925) |
| `ox` | `org-export-data` | function | 15 | [2973](../ox-w3ctr.el#L2973) |
| `ox` | `org-export-define-backend` | function | 1 | [129](../ox-w3ctr.el#L129) |
| `ox` | `org-export-file-relative-name-maybe` | function | 2 | [7712](../ox-w3ctr.el#L7712) |
| `ox` | `org-export-file-uri` | function | 1 | [7686](../ox-w3ctr.el#L7686) |
| `ox` | `org-export-get-all-transcoders` | function | 1 | [4320](../ox-w3ctr.el#L4320) |
| `ox` | `org-export-get-alt-title` | function | 1 | [9148](../ox-w3ctr.el#L9148) |
| `ox` | `org-export-get-backend` | function | 1 | [6712](../ox-w3ctr.el#L6712) |
| `ox` | `org-export-get-caption` | function | 10 | [2972](../ox-w3ctr.el#L2972) |
| `ox` | `org-export-get-footnote-number` | function | 1 | [3055](../ox-w3ctr.el#L3055) |
| `ox` | `org-export-get-headline-number` | function | 2 | [8334](../ox-w3ctr.el#L8334) |
| `ox` | `org-export-get-next-element` | function | 2 | [5104](../ox-w3ctr.el#L5104) |
| `ox` | `org-export-get-parent-table` | function | 3 | [3606](../ox-w3ctr.el#L3606) |
| `ox` | `org-export-get-previous-element` | function | 3 | [3049](../ox-w3ctr.el#L3049) |
| `ox` | `org-export-get-relative-level` | function | 2 | [4434](../ox-w3ctr.el#L4434) |
| `ox` | `org-export-get-tags` | function | 1 | [8160](../ox-w3ctr.el#L8160) |
| `ox` | `org-export-inline-image-p` | function | 4 | [2597](../ox-w3ctr.el#L2597) |
| `ox` | `org-export-low-level-p` | function | 1 | [8215](../ox-w3ctr.el#L8215) |
| `ox` | `org-export-numbered-headline-p` | function | 4 | [8252](../ox-w3ctr.el#L8252) |
| `ox` | `org-export-output-file-name` | function | 1 | [9793](../ox-w3ctr.el#L9793) |
| `ox` | `org-export-read-attribute` | function | 1 | [2173](../ox-w3ctr.el#L2173) |
| `ox` | `org-export-replace-region-by` | function | 1 | [9766](../ox-w3ctr.el#L9766) |
| `ox` | `org-export-resolve-fuzzy-link` | function | 1 | [7831](../ox-w3ctr.el#L7831) |
| `ox` | `org-export-resolve-link` | function | 1 | [3775](../ox-w3ctr.el#L3775) |
| `ox` | `org-export-resolve-radio-link` | function | 1 | [7742](../ox-w3ctr.el#L7742) |
| `ox` | `org-export-table-cell-ends-colgroup-p` | function | 1 | [3650](../ox-w3ctr.el#L3650) |
| `ox` | `org-export-table-has-header-p` | function | 2 | [3690](../ox-w3ctr.el#L3690) |
| `ox` | `org-export-table-has-special-column-p` | function | 1 | [3636](../ox-w3ctr.el#L3636) |
| `ox` | `org-export-table-row-ends-rowgroup-p` | function | 1 | [3709](../ox-w3ctr.el#L3709) |
| `ox` | `org-export-table-row-group` | function | 2 | [3691](../ox-w3ctr.el#L3691) |
| `ox` | `org-export-table-row-is-special-p` | function | 2 | [3594](../ox-w3ctr.el#L3594) |
| `ox` | `org-export-table-row-starts-rowgroup-p` | function | 1 | [3708](../ox-w3ctr.el#L3708) |
| `ox` | `org-export-to-buffer` | function | 1 | [9752](../ox-w3ctr.el#L9752) |
| `ox` | `org-export-to-file` | function | 1 | [9805](../ox-w3ctr.el#L9805) |
| `ox` | `org-export-toc-entry-backend` | function | 1 | [4312](../ox-w3ctr.el#L4312) |
| `ol` | `org-link-angle-re` | variable | 1 | [2586](../ox-w3ctr.el#L2586) |
| `ol` | `org-link-plain-re` | variable | 1 | [2586](../ox-w3ctr.el#L2586) |
| `ol` | `org-link-translation-function` | variable | 2 | [2568](../ox-w3ctr.el#L2568) |
| `org` | `org-open-file` | function | 1 | [205](../ox-w3ctr.el#L205) |
| `org-macs` | `org-parse-time-string` | function | 1 | [7524](../ox-w3ctr.el#L7524) |
| `org` | `org-priority-to-string` | function | 1 | [8042](../ox-w3ctr.el#L8042) |
| `org` | `org-priority-valid-value-p` | function | 1 | [8039](../ox-w3ctr.el#L8039) |
| `org-macs` | `org-remove-indentation` | function | 3 | [3948](../ox-w3ctr.el#L3948) |
| `org-src` | `org-src-coderef-regexp` | function | 1 | [6468](../ox-w3ctr.el#L6468) |
| `org-src` | `org-src-get-lang-mode` | function | 1 | [5860](../ox-w3ctr.el#L5860) |
| `org-src` | `org-src-preserve-indentation-p` | function | 1 | [6552](../ox-w3ctr.el#L6552) |
| `org-macs` | `org-strip-quotes` | function | 1 | [3775](../ox-w3ctr.el#L3775) |
| `org` | `org-time-stamp-format` | function | 1 | [7356](../ox-w3ctr.el#L7356) |
| `org` | `org-timestamp-custom-formats` | variable | 1 | [7415](../ox-w3ctr.el#L7415) |
| `org-macs` | `org-trim` | function | 1 | [3673](../ox-w3ctr.el#L3673) |
| `org` | `org-version` | function | 2 | [1567](../ox-w3ctr.el#L1567) |

## All external functions and variables

The function column includes macros, special forms and callbacks. Emacs reports no Lisp file for many built-ins.

| Library | Count | Functions | Variables |
|---|---:|---|---|
| No Lisp file | 189 | `%`, `*`, `+`, `-`, `/`, `1+`, `1-`, `<`, `<=`, `=`, `>`, `>=`, `abs`, `and`, `append`, `apply`, `aref`, `aset`, `ash`, `assoc`, `assq`, `atom`, `base64-encode-string`, `boundp`, `buffer-base-buffer`, `buffer-file-name`, `buffer-live-p`, `buffer-string`, `buffer-substring`, `buffer-substring-no-properties`, `car`, `car-safe`, `catch`, `cdr`, `cdr-safe`, `char-before`, `char-to-string`, `concat`, `cond`, `condition-case`, `cons`, `consp`, `copy-marker`, `copy-sequence`, `current-buffer`, `defconst`, `defvar`, `delete-all-overlays`, `delete-region`, `delq`, `downcase`, `encode-coding-string`, `encode-time`, `eobp`, `eq`, `eql`, `equal`, `erase-buffer`, `error-message-string`, `eval`, `expand-file-name`, `fboundp`, `file-attributes`, `file-directory-p`, `file-name-absolute-p`, `file-name-concat`, `file-name-directory`, `file-readable-p`, `format`, `format-message`, `format-time-string`, `forward-line`, `fset`, `func-arity`, `funcall`, `functionp`, `get`, `get-buffer`, `get-buffer-create`, `get-text-property`, `gethash`, `goto-char`, `hash-table-count`, `identity`, `if`, `insert`, `insert-file-contents`, `integerp`, `interactive`, `intern`, `keywordp`, `kill-buffer`, `length`, `length=`, `length>`, `let`, `let*`, `line-beginning-position`, `line-number-at-pos`, `list`, `listp`, `logand`, `make-hash-table`, `make-list`, `make-process`, `mapcan`, `mapcar`, `mapconcat`, `maphash`, `match-beginning`, `match-end`, `max`, `member`, `memq`, `min`, `next-single-property-change`, `nreverse`, `nth`, `null`, `number-to-string`, `numberp`, `or`, `plist-get`, `plist-member`, `plist-put`, `point`, `point-max`, `point-min`, `process-send-eof`, `prog1`, `progn`, `proper-list-p`, `propertize`, `provide`, `puthash`, `re-search-forward`, `read-from-string`, `regexp-quote`, `remhash`, `replace-match`, `require`, `save-excursion`, `save-restriction`, `search-forward`, `secure-hash`, `set-buffer-modified-p`, `set-default`, `set-marker`, `set-syntax-table`, `setcdr`, `setq`, `signal`, `skip-chars-backward`, `sort`, `string-match`, `string-search`, `string-to-number`, `stringp`, `substring`, `substring-no-properties`, `symbol-function`, `symbol-name`, `symbol-value`, `symbolp`, `syntax-table`, `throw`, `time-add`, `treesit-parser-list`, `unwind-protect`, `upcase`, `vconcat`, `vector`, `vectorp`, `while`, `widen`, `write-region` | `buffer-file-coding-system`, `buffer-file-name`, `case-fold-search`, `coding-system-for-read`, `coding-system-for-write`, `default-directory`, `emacs-version`, `float-output-format`, `inhibit-message`, `inhibit-read-only`, `load-file-name`, `major-mode`, `user-full-name` |
| byte-run | 4 | `defsubst`, `defun`, `eval-and-compile`, `eval-when-compile` |  |
| custom | 3 | `custom-initialize-default`, `defcustom`, `defgroup` |  |
| eieio | 1 | `make-instance` |  |
| faces | 2 | `face-attribute`, `facep` |  |
| files | 7 | `executable-find`, `file-attribute-modification-time`, `file-equal-p`, `file-name-extension`, `file-name-sans-extension`, `set-auto-mode` | `revert-buffer-function` |
| font-lock | 1 | `font-lock-ensure` |  |
| gv | 2 | `incf`, `setf` |  |
| indent | 1 | `indent-region` |  |
| inline | 4 | `define-inline`, `inline-const-val`, `inline-letevals`, `inline-quote` |  |
| jsonrpc | 5 | `jsonrpc--process`, `jsonrpc-events-buffer`, `jsonrpc-request`, `jsonrpc-running-p`, `jsonrpc-shutdown` |  |
| ob-core | 1 | `org-babel-parse-header-arguments` |  |
| oclosure | 2 | `oclosure-define`, `oclosure-lambda` |  |
| ol | 3 |  | `org-link-angle-re`, `org-link-plain-re`, `org-link-translation-function` |
| org | 8 | `org-open-file`, `org-priority-to-string`, `org-priority-valid-value-p`, `org-time-stamp-format`, `org-version` | `org-display-custom-times`, `org-done-keywords`, `org-timestamp-custom-formats` |
| org-compat | 1 | `org-count-lines` |  |
| org-element | 8 | `org-element-interpret-data`, `org-element-link-parser`, `org-element-map`, `org-element-normalize-string`, `org-element-parse-secondary-string`, `org-element-restriction`, `org-element-timestamp-interpreter` | `org-element-all-objects` |
| org-element-ast | 10 | `org-element-adopt`, `org-element-contents`, `org-element-copy`, `org-element-lineage`, `org-element-parent`, `org-element-property`, `org-element-put-property`, `org-element-set-contents`, `org-element-type`, `org-element-type-p` |  |
| org-macs | 5 | `org-combine-plists`, `org-parse-time-string`, `org-remove-indentation`, `org-strip-quotes`, `org-trim` |  |
| org-src | 4 | `org-src-coderef-regexp`, `org-src-get-lang-mode`, `org-src-preserve-indentation-p` | `org-coderef-label-format` |
| ox | 43 | `org-export--remove-uninterpreted-data`, `org-export-activate-smart-quotes`, `org-export-backend-options`, `org-export-collect-footnote-definitions`, `org-export-collect-headlines`, `org-export-collect-listings`, `org-export-collect-tables`, `org-export-custom-protocol-maybe`, `org-export-data`, `org-export-define-backend`, `org-export-file-relative-name-maybe`, `org-export-file-uri`, `org-export-get-all-transcoders`, `org-export-get-alt-title`, `org-export-get-backend`, `org-export-get-caption`, `org-export-get-footnote-number`, `org-export-get-headline-number`, `org-export-get-next-element`, `org-export-get-parent-table`, `org-export-get-previous-element`, `org-export-get-relative-level`, `org-export-get-tags`, `org-export-inline-image-p`, `org-export-low-level-p`, `org-export-numbered-headline-p`, `org-export-output-file-name`, `org-export-read-attribute`, `org-export-replace-region-by`, `org-export-resolve-fuzzy-link`, `org-export-resolve-link`, `org-export-resolve-radio-link`, `org-export-table-cell-ends-colgroup-p`, `org-export-table-has-header-p`, `org-export-table-has-special-column-p`, `org-export-table-row-ends-rowgroup-p`, `org-export-table-row-group`, `org-export-table-row-is-special-p`, `org-export-table-row-starts-rowgroup-p`, `org-export-to-buffer`, `org-export-to-file`, `org-export-toc-entry-backend` | `org-export-coding-system` |
| pcase | 5 | `pcase`, `pcase-dolist`, `pcase-lambda`, `pcase-let`, `pcase-let*` |  |
| regexp-opt | 1 | `regexp-opt` |  |
| rx | 2 | `rx`, `rx-let` |  |
| seq | 6 | `seq-difference`, `seq-every-p`, `seq-filter`, `seq-mapn`, `seq-remove`, `seq-some` |  |
| sgml-mode | 1 | `html-mode` |  |
| simple | 4 | `buffer-disable-undo`, `decoded-time-hour`, `special-mode`, `string-empty-p` |  |
| subr | 55 | `alist-get`, `always`, `and-let*`, `booleanp`, `caar`, `caddr`, `cadr`, `cdar`, `cddr`, `declare`, `define-error`, `delay-mode-hooks`, `delete-dups`, `derived-mode-p`, `dolist`, `error`, `fixnump`, `generate-new-buffer`, `if-let*`, `ignore`, `ignore-errors`, `lambda`, `last`, `match-string`, `match-string-no-properties`, `not`, `plistp`, `pop`, `push`, `remq`, `replace-regexp-in-string`, `save-match-data`, `setq-local`, `split-string`, `static-when`, `string-equal-ignore-case`, `string-match-p`, `string-or-null-p`, `string-prefix-p`, `string-replace`, `string-suffix-p`, `string-trim`, `string<`, `string=`, `unless`, `user-error`, `when`, `when-let*`, `wholenump`, `with-current-buffer`, `with-memoization`, `with-temp-buffer`, `xor`, `zerop` | `minor-mode-list` |
| subr-x | 3 | `hash-table-empty-p`, `string-join`, `string-remove-prefix` |  |
| table | 1 | `table-generate-source` |  |
| tabulated-list | 6 | `tabulated-list-init-header`, `tabulated-list-mode`, `tabulated-list-print` | `tabulated-list-entries`, `tabulated-list-format`, `tabulated-list-sort-key` |
| time-date | 1 | `date-days-in-month` |  |
| treesit | 1 |  | `treesit-auto-install-grammar` |
| tty-colors | 2 | `tty-color-canonicalize`, `tty-color-standard-values` |  |
| url-util | 3 | `url-encode-url`, `url-hexify-string` | `url-path-allowed-chars` |
| warnings | 2 | `display-warning` | `warning-minimum-level` |
| window | 2 | `pop-to-buffer`, `switch-to-buffer-other-window` |  |
| xml | 1 | `xml-substitute-special` |  |

## Other references

- `custom-group` — `org-export`
- `face` — `css-property`, `css-selector`, `error`, `font-lock-builtin-face`, `font-lock-comment-delimiter-face`, `font-lock-comment-face`, `font-lock-constant-face`, `font-lock-doc-face`, `font-lock-doc-markup-face`, `font-lock-function-name-face`, `font-lock-keyword-face`, `font-lock-negation-char-face`, `font-lock-number-face`, `font-lock-operator-face`, `font-lock-preprocessor-face`, `font-lock-regexp-grouping-backslash`, `font-lock-regexp-grouping-construct`, `font-lock-string-face`, `font-lock-type-face`, `font-lock-variable-name-face`, `font-lock-warning-face`, `shadow`, `success`, `warning`
- `mode-default` — `js-json-mode`
- `condition` — `error`, `file-error`, `invalid-regexp`, `jsonrpc-error`, `org-link-broken`
- `class` — `jsonrpc-process-connection`

## Declaration attributes

- `ftype` — 349
- `important-return-value` — 321
- `pure` — 57
- `side-effect-free` — 5

<!-- END GENERATED -->
