# External dependencies of ox-w3ctr

The back-end registers directly with [Org's export framework](../ox-w3ctr.el#L125).
To check a change, start with the [Org interfaces](#org-interfaces) and the
[full inventory](#all-external-functions-and-variables). The separate
[INFO contract](info-contract.md) covers keys exchanged with Org.

## Reproduce the inventory

Run from the repository root in a fresh Emacs process.

```sh
emacs --batch -L . -l doc/gen-external-dependencies.el
emacs --batch -L . -l doc/gen-external-dependencies.el -- --check
```

The [generator](gen-external-dependencies.el) loads the source with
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
test explicitly requiring HTML was [the HTML5 element list comparison](../ox-w3ctr-tests.el#L2464).
Excluding that comparison, both source and compiled runs passed 411 tests
with one expected skip and neither backend loaded. The complete suite
passed 412 tests with the same skip. The only direct call whose load state
changed between profiles was `table-generate-source`, available through
autoload in the isolated process.

The audit found no direct references to `org-html-*`, `org-latex-*`,
`org-export--*` or `org-element--*`. Compatibility still depends on how
[TOC rendering switches INFO slots](../ox-w3ctr.el#L8823) and how
[image expansion invokes the link parser](../ox-w3ctr.el#L6937).
The inventory describes the tested build and does not establish a minimum version.

<!-- BEGIN GENERATED -->
The source uses **361 functions, macros and special forms** and **27 variables**.
Of these, **80** belong to Org.

Explicit requires are `inline`, `jsonrpc`, `ox`, `pcase`, `seq`, `subr-x`, `time-date`, `url-util`, `xml`.

Functions still autoloaded with default backends disabled are `html-mode`, `table-generate-source`.

## Org interfaces

Counts include function values and availability checks. Line numbers link to the first occurrence.

| Library | Symbol | Kind | Uses | Line |
|---|---|---|---:|---:|
| `ob-core` | `org-babel-parse-header-arguments` | function | 2 | [2352](../ox-w3ctr.el#L2352) |
| `org-src` | `org-coderef-label-format` | variable | 1 | [4462](../ox-w3ctr.el#L4462) |
| `org-compat` | `org-count-lines` | function | 1 | [4639](../ox-w3ctr.el#L4639) |
| `org` | `org-display-custom-times` | variable | 1 | [6712](../ox-w3ctr.el#L6712) |
| `org` | `org-done-keywords` | variable | 2 | [7463](../ox-w3ctr.el#L7463) |
| `org-element-ast` | `org-element-adopt` | function | 1 | [6939](../ox-w3ctr.el#L6939) |
| `org-element-ast` | `org-element-contents` | function | 11 | [3197](../ox-w3ctr.el#L3197) |
| `org-element-ast` | `org-element-copy` | function | 1 | [6825](../ox-w3ctr.el#L6825) |
| `org-element` | `org-element-interpret-data` | function | 5 | [2182](../ox-w3ctr.el#L2182) |
| `org-element-ast` | `org-element-lineage` | function | 5 | [3533](../ox-w3ctr.el#L3533) |
| `org-element` | `org-element-link-parser` | function | 1 | [6937](../ox-w3ctr.el#L6937) |
| `org-element` | `org-element-map` | function | 10 | [3107](../ox-w3ctr.el#L3107) |
| `org-element` | `org-element-normalize-string` | function | 12 | [3052](../ox-w3ctr.el#L3052) |
| `org-element-ast` | `org-element-parent` | function | 6 | [2176](../ox-w3ctr.el#L2176) |
| `org-element` | `org-element-parse-secondary-string` | function | 1 | [9222](../ox-w3ctr.el#L9222) |
| `org-element-ast` | `org-element-property` | function | 146 | [2027](../ox-w3ctr.el#L2027) |
| `org-element-ast` | `org-element-put-property` | function | 2 | [6826](../ox-w3ctr.el#L6826) |
| `org-element` | `org-element-restriction` | function | 1 | [9223](../ox-w3ctr.el#L9223) |
| `org-element-ast` | `org-element-set-contents` | function | 1 | [6939](../ox-w3ctr.el#L6939) |
| `org-element` | `org-element-timestamp-interpreter` | function | 1 | [6812](../ox-w3ctr.el#L6812) |
| `org-element-ast` | `org-element-type` | function | 10 | [2168](../ox-w3ctr.el#L2168) |
| `org-element-ast` | `org-element-type-p` | function | 14 | [2248](../ox-w3ctr.el#L2248) |
| `ox` | `org-export-activate-smart-quotes` | function | 1 | [6378](../ox-w3ctr.el#L6378) |
| `ox` | `org-export-backend-options` | function | 1 | [6011](../ox-w3ctr.el#L6011) |
| `ox` | `org-export-coding-system` | variable | 1 | [9485](../ox-w3ctr.el#L9485) |
| `ox` | `org-export-collect-footnote-definitions` | function | 1 | [2674](../ox-w3ctr.el#L2674) |
| `ox` | `org-export-collect-headlines` | function | 2 | [3970](../ox-w3ctr.el#L3970) |
| `ox` | `org-export-collect-listings` | function | 2 | [3976](../ox-w3ctr.el#L3976) |
| `ox` | `org-export-collect-tables` | function | 2 | [3975](../ox-w3ctr.el#L3975) |
| `ox` | `org-export-custom-protocol-maybe` | function | 1 | [7391](../ox-w3ctr.el#L7391) |
| `ox` | `org-export-data` | function | 15 | [2561](../ox-w3ctr.el#L2561) |
| `ox` | `org-export-define-backend` | function | 1 | [125](../ox-w3ctr.el#L125) |
| `ox` | `org-export-file-relative-name-maybe` | function | 2 | [7186](../ox-w3ctr.el#L7186) |
| `ox` | `org-export-file-uri` | function | 1 | [7160](../ox-w3ctr.el#L7160) |
| `ox` | `org-export-get-all-transcoders` | function | 1 | [8817](../ox-w3ctr.el#L8817) |
| `ox` | `org-export-get-alt-title` | function | 1 | [8716](../ox-w3ctr.el#L8716) |
| `ox` | `org-export-get-backend` | function | 1 | [6012](../ox-w3ctr.el#L6012) |
| `ox` | `org-export-get-caption` | function | 10 | [2560](../ox-w3ctr.el#L2560) |
| `ox` | `org-export-get-footnote-number` | function | 1 | [2643](../ox-w3ctr.el#L2643) |
| `ox` | `org-export-get-headline-number` | function | 2 | [7798](../ox-w3ctr.el#L7798) |
| `ox` | `org-export-get-next-element` | function | 2 | [4401](../ox-w3ctr.el#L4401) |
| `ox` | `org-export-get-parent-table` | function | 3 | [3227](../ox-w3ctr.el#L3227) |
| `ox` | `org-export-get-previous-element` | function | 3 | [2637](../ox-w3ctr.el#L2637) |
| `ox` | `org-export-get-relative-level` | function | 2 | [7662](../ox-w3ctr.el#L7662) |
| `ox` | `org-export-get-tags` | function | 1 | [7626](../ox-w3ctr.el#L7626) |
| `ox` | `org-export-inline-image-p` | function | 4 | [6938](../ox-w3ctr.el#L6938) |
| `ox` | `org-export-low-level-p` | function | 1 | [7681](../ox-w3ctr.el#L7681) |
| `ox` | `org-export-numbered-headline-p` | function | 4 | [7718](../ox-w3ctr.el#L7718) |
| `ox` | `org-export-output-file-name` | function | 1 | [9484](../ox-w3ctr.el#L9484) |
| `ox` | `org-export-read-attribute` | function | 1 | [2036](../ox-w3ctr.el#L2036) |
| `ox` | `org-export-replace-region-by` | function | 1 | [9455](../ox-w3ctr.el#L9455) |
| `ox` | `org-export-resolve-fuzzy-link` | function | 1 | [7303](../ox-w3ctr.el#L7303) |
| `ox` | `org-export-resolve-link` | function | 1 | [3769](../ox-w3ctr.el#L3769) |
| `ox` | `org-export-resolve-radio-link` | function | 1 | [7214](../ox-w3ctr.el#L7214) |
| `ox` | `org-export-table-cell-ends-colgroup-p` | function | 1 | [3271](../ox-w3ctr.el#L3271) |
| `ox` | `org-export-table-has-header-p` | function | 2 | [3311](../ox-w3ctr.el#L3311) |
| `ox` | `org-export-table-has-special-column-p` | function | 1 | [3257](../ox-w3ctr.el#L3257) |
| `ox` | `org-export-table-row-ends-rowgroup-p` | function | 1 | [3330](../ox-w3ctr.el#L3330) |
| `ox` | `org-export-table-row-group` | function | 2 | [3312](../ox-w3ctr.el#L3312) |
| `ox` | `org-export-table-row-is-special-p` | function | 2 | [3215](../ox-w3ctr.el#L3215) |
| `ox` | `org-export-table-row-starts-rowgroup-p` | function | 1 | [3329](../ox-w3ctr.el#L3329) |
| `ox` | `org-export-to-buffer` | function | 1 | [9442](../ox-w3ctr.el#L9442) |
| `ox` | `org-export-to-file` | function | 1 | [9487](../ox-w3ctr.el#L9487) |
| `ox` | `org-export-toc-entry-backend` | function | 1 | [8809](../ox-w3ctr.el#L8809) |
| `ob-exp` | `org-export-use-babel` | variable | 3 | [9441](../ox-w3ctr.el#L9441) |
| `ol` | `org-link-angle-re` | variable | 1 | [6925](../ox-w3ctr.el#L6925) |
| `ol` | `org-link-plain-re` | variable | 1 | [6925](../ox-w3ctr.el#L6925) |
| `org` | `org-open-file` | function | 1 | [201](../ox-w3ctr.el#L201) |
| `org-macs` | `org-parse-time-string` | function | 1 | [6824](../ox-w3ctr.el#L6824) |
| `org` | `org-priority-to-string` | function | 1 | [7508](../ox-w3ctr.el#L7508) |
| `org` | `org-priority-valid-value-p` | function | 1 | [7505](../ox-w3ctr.el#L7505) |
| `org-macs` | `org-remove-indentation` | function | 3 | [4027](../ox-w3ctr.el#L4027) |
| `org-src` | `org-src-coderef-regexp` | function | 1 | [4469](../ox-w3ctr.el#L4469) |
| `org-src` | `org-src-get-lang-mode` | function | 1 | [5422](../ox-w3ctr.el#L5422) |
| `org-src` | `org-src-preserve-indentation-p` | function | 1 | [4553](../ox-w3ctr.el#L4553) |
| `org-macs` | `org-strip-quotes` | function | 1 | [3769](../ox-w3ctr.el#L3769) |
| `org` | `org-time-stamp-format` | function | 1 | [6656](../ox-w3ctr.el#L6656) |
| `org` | `org-timestamp-custom-formats` | variable | 1 | [6715](../ox-w3ctr.el#L6715) |
| `org-macs` | `org-trim` | function | 1 | [3294](../ox-w3ctr.el#L3294) |
| `org` | `org-version` | function | 2 | [1449](../ox-w3ctr.el#L1449) |

## All external functions and variables

The function column includes macros, special forms and callbacks. Emacs reports no Lisp file for many built-ins.

| Library | Count | Functions | Variables |
|---|---:|---|---|
| No Lisp file | 181 | `%`, `*`, `+`, `-`, `/`, `1+`, `1-`, `<`, `<=`, `=`, `>`, `>=`, `abs`, `and`, `append`, `apply`, `aref`, `aset`, `ash`, `assoc`, `assq`, `atom`, `base64-encode-string`, `boundp`, `buffer-live-p`, `buffer-string`, `buffer-substring`, `buffer-substring-no-properties`, `car`, `car-safe`, `catch`, `cdr`, `cdr-safe`, `char-before`, `coding-system-p`, `concat`, `cond`, `condition-case`, `cons`, `consp`, `copy-marker`, `copy-sequence`, `current-buffer`, `defconst`, `defvar`, `delete-all-overlays`, `delete-region`, `delq`, `downcase`, `encode-coding-string`, `encode-time`, `eobp`, `eq`, `eql`, `equal`, `erase-buffer`, `error-message-string`, `eval`, `fboundp`, `file-attributes`, `file-directory-p`, `file-exists-p`, `file-name-absolute-p`, `file-name-concat`, `file-name-directory`, `file-readable-p`, `format`, `format-message`, `format-time-string`, `forward-line`, `fset`, `func-arity`, `funcall`, `functionp`, `get`, `get-buffer`, `get-buffer-create`, `get-text-property`, `gethash`, `goto-char`, `hash-table-count`, `identity`, `if`, `insert`, `insert-file-contents`, `integerp`, `interactive`, `intern`, `keywordp`, `kill-buffer`, `length`, `length=`, `length>`, `let`, `let*`, `line-beginning-position`, `line-number-at-pos`, `list`, `listp`, `make-hash-table`, `make-list`, `make-process`, `mapcan`, `mapcar`, `mapconcat`, `maphash`, `match-beginning`, `match-end`, `max`, `member`, `memq`, `min`, `next-single-property-change`, `nreverse`, `nth`, `null`, `number-to-string`, `numberp`, `or`, `plist-get`, `plist-member`, `plist-put`, `point`, `point-max`, `point-min`, `prog1`, `progn`, `proper-list-p`, `propertize`, `provide`, `puthash`, `re-search-forward`, `read-from-string`, `regexp-quote`, `remhash`, `replace-match`, `require`, `save-excursion`, `save-restriction`, `search-forward`, `secure-hash`, `set-buffer-modified-p`, `set-default`, `set-marker`, `setcdr`, `setq`, `signal`, `skip-chars-backward`, `sort`, `string-match`, `string-search`, `string-to-number`, `stringp`, `substring`, `substring-no-properties`, `symbol-function`, `symbol-name`, `symbol-value`, `symbolp`, `throw`, `time-add`, `treesit-parser-list`, `unwind-protect`, `upcase`, `vconcat`, `vector`, `vectorp`, `while`, `widen`, `write-region` | `buffer-file-name`, `case-fold-search`, `coding-system-for-read`, `coding-system-for-write`, `default-directory`, `emacs-version`, `inhibit-message`, `inhibit-read-only`, `load-file-name`, `major-mode`, `user-full-name` |
| byte-run | 4 | `defsubst`, `defun`, `eval-and-compile`, `eval-when-compile` |  |
| custom | 3 | `custom-initialize-default`, `defcustom`, `defgroup` |  |
| eieio | 1 | `make-instance` |  |
| faces | 2 | `face-attribute`, `facep` |  |
| files | 6 | `executable-find`, `file-attribute-modification-time`, `file-name-extension`, `file-name-sans-extension`, `set-auto-mode` | `revert-buffer-function` |
| font-lock | 1 | `font-lock-ensure` |  |
| gv | 2 | `incf`, `setf` |  |
| indent | 1 | `indent-region` |  |
| inline | 4 | `define-inline`, `inline-const-val`, `inline-letevals`, `inline-quote` |  |
| jsonrpc | 4 | `jsonrpc-events-buffer`, `jsonrpc-request`, `jsonrpc-running-p`, `jsonrpc-shutdown` |  |
| mule | 1 | `coding-system-get` |  |
| ob-core | 1 | `org-babel-parse-header-arguments` |  |
| ob-exp | 1 |  | `org-export-use-babel` |
| oclosure | 2 | `oclosure-define`, `oclosure-lambda` |  |
| ol | 2 |  | `org-link-angle-re`, `org-link-plain-re` |
| org | 8 | `org-open-file`, `org-priority-to-string`, `org-priority-valid-value-p`, `org-time-stamp-format`, `org-version` | `org-display-custom-times`, `org-done-keywords`, `org-timestamp-custom-formats` |
| org-compat | 1 | `org-count-lines` |  |
| org-element | 7 | `org-element-interpret-data`, `org-element-link-parser`, `org-element-map`, `org-element-normalize-string`, `org-element-parse-secondary-string`, `org-element-restriction`, `org-element-timestamp-interpreter` |  |
| org-element-ast | 10 | `org-element-adopt`, `org-element-contents`, `org-element-copy`, `org-element-lineage`, `org-element-parent`, `org-element-property`, `org-element-put-property`, `org-element-set-contents`, `org-element-type`, `org-element-type-p` |  |
| org-macs | 4 | `org-parse-time-string`, `org-remove-indentation`, `org-strip-quotes`, `org-trim` |  |
| org-src | 4 | `org-src-coderef-regexp`, `org-src-get-lang-mode`, `org-src-preserve-indentation-p` | `org-coderef-label-format` |
| ox | 42 | `org-export-activate-smart-quotes`, `org-export-backend-options`, `org-export-collect-footnote-definitions`, `org-export-collect-headlines`, `org-export-collect-listings`, `org-export-collect-tables`, `org-export-custom-protocol-maybe`, `org-export-data`, `org-export-define-backend`, `org-export-file-relative-name-maybe`, `org-export-file-uri`, `org-export-get-all-transcoders`, `org-export-get-alt-title`, `org-export-get-backend`, `org-export-get-caption`, `org-export-get-footnote-number`, `org-export-get-headline-number`, `org-export-get-next-element`, `org-export-get-parent-table`, `org-export-get-previous-element`, `org-export-get-relative-level`, `org-export-get-tags`, `org-export-inline-image-p`, `org-export-low-level-p`, `org-export-numbered-headline-p`, `org-export-output-file-name`, `org-export-read-attribute`, `org-export-replace-region-by`, `org-export-resolve-fuzzy-link`, `org-export-resolve-link`, `org-export-resolve-radio-link`, `org-export-table-cell-ends-colgroup-p`, `org-export-table-has-header-p`, `org-export-table-has-special-column-p`, `org-export-table-row-ends-rowgroup-p`, `org-export-table-row-group`, `org-export-table-row-is-special-p`, `org-export-table-row-starts-rowgroup-p`, `org-export-to-buffer`, `org-export-to-file`, `org-export-toc-entry-backend` | `org-export-coding-system` |
| pcase | 5 | `pcase`, `pcase-dolist`, `pcase-lambda`, `pcase-let`, `pcase-let*` |  |
| regexp-opt | 1 | `regexp-opt` |  |
| rx | 2 | `rx`, `rx-let` |  |
| seq | 6 | `seq-difference`, `seq-every-p`, `seq-filter`, `seq-mapn`, `seq-remove`, `seq-some` |  |
| sgml-mode | 1 | `html-mode` |  |
| simple | 4 | `buffer-disable-undo`, `decoded-time-hour`, `special-mode`, `string-empty-p` |  |
| subr | 56 | `alist-get`, `always`, `and-let*`, `booleanp`, `caar`, `caddr`, `cadr`, `cdar`, `cddr`, `copy-tree`, `declare`, `define-error`, `delay-mode-hooks`, `delete-dups`, `derived-mode-p`, `dolist`, `error`, `fixnump`, `generate-new-buffer`, `if-let*`, `ignore`, `ignore-errors`, `lambda`, `last`, `match-string`, `match-string-no-properties`, `not`, `plistp`, `pop`, `push`, `remq`, `replace-regexp-in-string`, `save-match-data`, `setq-local`, `split-string`, `static-when`, `string-equal-ignore-case`, `string-match-p`, `string-or-null-p`, `string-prefix-p`, `string-replace`, `string-suffix-p`, `string-trim`, `string<`, `string=`, `unless`, `user-error`, `when`, `when-let*`, `wholenump`, `with-current-buffer`, `with-memoization`, `with-temp-buffer`, `xor`, `zerop` | `minor-mode-list` |
| subr-x | 2 | `hash-table-empty-p`, `string-join` |  |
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
- `condition` — `error`, `invalid-regexp`, `jsonrpc-error`, `org-link-broken`
- `class` — `jsonrpc-process-connection`

## Declaration attributes

- `ftype` — 337
- `important-return-value` — 313
- `pure` — 55
- `side-effect-free` — 3

<!-- END GENERATED -->
