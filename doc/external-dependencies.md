# External dependencies of ox-w3ctr

The back-end registers directly with [Org's export framework](../ox-w3ctr.el#L129).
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
test explicitly requiring HTML was [the HTML5 element list comparison](../ox-w3ctr-tests.el#L3153).
Excluding that comparison, both source and compiled runs passed 411 tests
with one expected skip and neither backend loaded. The complete suite
passed 412 tests with the same skip. The only direct call whose load state
changed between profiles was `table-generate-source`, available through
autoload in the isolated process.

The audit found no direct references to `org-html-*`, `org-latex-*`,
`org-export--*` or `org-element--*`. Compatibility still depends on how
[TOC rendering switches INFO slots](../ox-w3ctr.el#L4303) and how
[image expansion invokes the link parser](../ox-w3ctr.el#L2481).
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
| `ob-core` | `org-babel-parse-header-arguments` | function | 2 | [2366](../ox-w3ctr.el#L2366) |
| `org-src` | `org-coderef-label-format` | variable | 1 | [6433](../ox-w3ctr.el#L6433) |
| `org-compat` | `org-count-lines` | function | 1 | [6610](../ox-w3ctr.el#L6610) |
| `org` | `org-display-custom-times` | variable | 1 | [7384](../ox-w3ctr.el#L7384) |
| `org` | `org-done-keywords` | variable | 2 | [7949](../ox-w3ctr.el#L7949) |
| `org-element-ast` | `org-element-adopt` | function | 1 | [2483](../ox-w3ctr.el#L2483) |
| `org-element-ast` | `org-element-contents` | function | 11 | [2475](../ox-w3ctr.el#L2475) |
| `org-element-ast` | `org-element-copy` | function | 1 | [7497](../ox-w3ctr.el#L7497) |
| `org-element` | `org-element-interpret-data` | function | 5 | [2196](../ox-w3ctr.el#L2196) |
| `org-element-ast` | `org-element-lineage` | function | 5 | [4254](../ox-w3ctr.el#L4254) |
| `org-element` | `org-element-link-parser` | function | 1 | [2481](../ox-w3ctr.el#L2481) |
| `org-element` | `org-element-map` | function | 10 | [2472](../ox-w3ctr.el#L2472) |
| `org-element` | `org-element-normalize-string` | function | 12 | [2628](../ox-w3ctr.el#L2628) |
| `org-element-ast` | `org-element-parent` | function | 6 | [2190](../ox-w3ctr.el#L2190) |
| `org-element` | `org-element-parse-secondary-string` | function | 1 | [9309](../ox-w3ctr.el#L9309) |
| `org-element-ast` | `org-element-property` | function | 147 | [2068](../ox-w3ctr.el#L2068) |
| `org-element-ast` | `org-element-put-property` | function | 2 | [7498](../ox-w3ctr.el#L7498) |
| `org-element` | `org-element-restriction` | function | 1 | [9310](../ox-w3ctr.el#L9310) |
| `org-element-ast` | `org-element-set-contents` | function | 1 | [2483](../ox-w3ctr.el#L2483) |
| `org-element` | `org-element-timestamp-interpreter` | function | 1 | [7484](../ox-w3ctr.el#L7484) |
| `org-element-ast` | `org-element-type` | function | 10 | [2182](../ox-w3ctr.el#L2182) |
| `org-element-ast` | `org-element-type-p` | function | 14 | [2262](../ox-w3ctr.el#L2262) |
| `ox` | `org-export-activate-smart-quotes` | function | 1 | [7050](../ox-w3ctr.el#L7050) |
| `ox` | `org-export-backend-options` | function | 1 | [6683](../ox-w3ctr.el#L6683) |
| `ox` | `org-export-coding-system` | variable | 1 | [9572](../ox-w3ctr.el#L9572) |
| `ox` | `org-export-collect-footnote-definitions` | function | 1 | [3055](../ox-w3ctr.el#L3055) |
| `ox` | `org-export-collect-headlines` | function | 2 | [3878](../ox-w3ctr.el#L3878) |
| `ox` | `org-export-collect-listings` | function | 2 | [3884](../ox-w3ctr.el#L3884) |
| `ox` | `org-export-collect-tables` | function | 2 | [3883](../ox-w3ctr.el#L3883) |
| `ox` | `org-export-custom-protocol-maybe` | function | 1 | [7877](../ox-w3ctr.el#L7877) |
| `ox` | `org-export-data` | function | 15 | [2726](../ox-w3ctr.el#L2726) |
| `ox` | `org-export-define-backend` | function | 1 | [129](../ox-w3ctr.el#L129) |
| `ox` | `org-export-file-relative-name-maybe` | function | 2 | [7672](../ox-w3ctr.el#L7672) |
| `ox` | `org-export-file-uri` | function | 1 | [7646](../ox-w3ctr.el#L7646) |
| `ox` | `org-export-get-all-transcoders` | function | 1 | [4297](../ox-w3ctr.el#L4297) |
| `ox` | `org-export-get-alt-title` | function | 1 | [9049](../ox-w3ctr.el#L9049) |
| `ox` | `org-export-get-backend` | function | 1 | [6684](../ox-w3ctr.el#L6684) |
| `ox` | `org-export-get-caption` | function | 10 | [2941](../ox-w3ctr.el#L2941) |
| `ox` | `org-export-get-footnote-number` | function | 1 | [3024](../ox-w3ctr.el#L3024) |
| `ox` | `org-export-get-headline-number` | function | 2 | [8286](../ox-w3ctr.el#L8286) |
| `ox` | `org-export-get-next-element` | function | 2 | [5073](../ox-w3ctr.el#L5073) |
| `ox` | `org-export-get-parent-table` | function | 3 | [3575](../ox-w3ctr.el#L3575) |
| `ox` | `org-export-get-previous-element` | function | 3 | [3018](../ox-w3ctr.el#L3018) |
| `ox` | `org-export-get-relative-level` | function | 2 | [4411](../ox-w3ctr.el#L4411) |
| `ox` | `org-export-get-tags` | function | 1 | [8112](../ox-w3ctr.el#L8112) |
| `ox` | `org-export-inline-image-p` | function | 4 | [2482](../ox-w3ctr.el#L2482) |
| `ox` | `org-export-low-level-p` | function | 1 | [8167](../ox-w3ctr.el#L8167) |
| `ox` | `org-export-numbered-headline-p` | function | 4 | [8204](../ox-w3ctr.el#L8204) |
| `ox` | `org-export-output-file-name` | function | 1 | [9571](../ox-w3ctr.el#L9571) |
| `ox` | `org-export-read-attribute` | function | 1 | [2077](../ox-w3ctr.el#L2077) |
| `ox` | `org-export-replace-region-by` | function | 1 | [9542](../ox-w3ctr.el#L9542) |
| `ox` | `org-export-resolve-fuzzy-link` | function | 1 | [7789](../ox-w3ctr.el#L7789) |
| `ox` | `org-export-resolve-link` | function | 1 | [3744](../ox-w3ctr.el#L3744) |
| `ox` | `org-export-resolve-radio-link` | function | 1 | [7700](../ox-w3ctr.el#L7700) |
| `ox` | `org-export-table-cell-ends-colgroup-p` | function | 1 | [3619](../ox-w3ctr.el#L3619) |
| `ox` | `org-export-table-has-header-p` | function | 2 | [3659](../ox-w3ctr.el#L3659) |
| `ox` | `org-export-table-has-special-column-p` | function | 1 | [3605](../ox-w3ctr.el#L3605) |
| `ox` | `org-export-table-row-ends-rowgroup-p` | function | 1 | [3678](../ox-w3ctr.el#L3678) |
| `ox` | `org-export-table-row-group` | function | 2 | [3660](../ox-w3ctr.el#L3660) |
| `ox` | `org-export-table-row-is-special-p` | function | 2 | [3563](../ox-w3ctr.el#L3563) |
| `ox` | `org-export-table-row-starts-rowgroup-p` | function | 1 | [3677](../ox-w3ctr.el#L3677) |
| `ox` | `org-export-to-buffer` | function | 1 | [9529](../ox-w3ctr.el#L9529) |
| `ox` | `org-export-to-file` | function | 1 | [9574](../ox-w3ctr.el#L9574) |
| `ox` | `org-export-toc-entry-backend` | function | 1 | [4289](../ox-w3ctr.el#L4289) |
| `ob-exp` | `org-export-use-babel` | variable | 3 | [9528](../ox-w3ctr.el#L9528) |
| `ol` | `org-link-angle-re` | variable | 1 | [2469](../ox-w3ctr.el#L2469) |
| `ol` | `org-link-plain-re` | variable | 1 | [2469](../ox-w3ctr.el#L2469) |
| `org` | `org-open-file` | function | 1 | [205](../ox-w3ctr.el#L205) |
| `org-macs` | `org-parse-time-string` | function | 1 | [7496](../ox-w3ctr.el#L7496) |
| `org` | `org-priority-to-string` | function | 1 | [7994](../ox-w3ctr.el#L7994) |
| `org` | `org-priority-valid-value-p` | function | 1 | [7991](../ox-w3ctr.el#L7991) |
| `org-macs` | `org-remove-indentation` | function | 3 | [3935](../ox-w3ctr.el#L3935) |
| `org-src` | `org-src-coderef-regexp` | function | 1 | [6440](../ox-w3ctr.el#L6440) |
| `org-src` | `org-src-get-lang-mode` | function | 1 | [5830](../ox-w3ctr.el#L5830) |
| `org-src` | `org-src-preserve-indentation-p` | function | 1 | [6524](../ox-w3ctr.el#L6524) |
| `org-macs` | `org-strip-quotes` | function | 1 | [3744](../ox-w3ctr.el#L3744) |
| `org` | `org-time-stamp-format` | function | 1 | [7328](../ox-w3ctr.el#L7328) |
| `org` | `org-timestamp-custom-formats` | variable | 1 | [7387](../ox-w3ctr.el#L7387) |
| `org-macs` | `org-trim` | function | 1 | [3642](../ox-w3ctr.el#L3642) |
| `org` | `org-version` | function | 2 | [1490](../ox-w3ctr.el#L1490) |

## All external functions and variables

The function column includes macros, special forms and callbacks. Emacs reports no Lisp file for many built-ins.

| Library | Count | Functions | Variables |
|---|---:|---|---|
| No Lisp file | 181 | `%`, `*`, `+`, `-`, `/`, `1+`, `1-`, `<`, `<=`, `=`, `>`, `>=`, `abs`, `and`, `append`, `apply`, `aref`, `aset`, `ash`, `assoc`, `assq`, `atom`, `base64-encode-string`, `boundp`, `buffer-live-p`, `buffer-string`, `buffer-substring`, `buffer-substring-no-properties`, `car`, `car-safe`, `catch`, `cdr`, `cdr-safe`, `char-before`, `coding-system-p`, `concat`, `cond`, `condition-case`, `cons`, `consp`, `copy-marker`, `copy-sequence`, `current-buffer`, `defconst`, `defvar`, `delete-all-overlays`, `delete-region`, `delq`, `downcase`, `encode-coding-string`, `encode-time`, `eobp`, `eq`, `eql`, `equal`, `erase-buffer`, `error-message-string`, `eval`, `fboundp`, `file-attributes`, `file-directory-p`, `file-name-absolute-p`, `file-name-concat`, `file-name-directory`, `file-readable-p`, `file-regular-p`, `format`, `format-message`, `format-time-string`, `forward-line`, `fset`, `func-arity`, `funcall`, `functionp`, `get`, `get-buffer`, `get-buffer-create`, `get-text-property`, `gethash`, `goto-char`, `hash-table-count`, `identity`, `if`, `insert`, `insert-file-contents`, `integerp`, `interactive`, `intern`, `keywordp`, `kill-buffer`, `length`, `length=`, `length>`, `let`, `let*`, `line-beginning-position`, `line-number-at-pos`, `list`, `listp`, `make-hash-table`, `make-list`, `make-process`, `mapcan`, `mapcar`, `mapconcat`, `maphash`, `match-beginning`, `match-end`, `max`, `member`, `memq`, `min`, `next-single-property-change`, `nreverse`, `nth`, `null`, `number-to-string`, `numberp`, `or`, `plist-get`, `plist-member`, `plist-put`, `point`, `point-max`, `point-min`, `prog1`, `progn`, `proper-list-p`, `propertize`, `provide`, `puthash`, `re-search-forward`, `read-from-string`, `regexp-quote`, `remhash`, `replace-match`, `require`, `save-excursion`, `save-restriction`, `search-forward`, `secure-hash`, `set-buffer-modified-p`, `set-default`, `set-marker`, `setcdr`, `setq`, `signal`, `skip-chars-backward`, `sort`, `string-match`, `string-search`, `string-to-number`, `stringp`, `substring`, `substring-no-properties`, `symbol-function`, `symbol-name`, `symbol-value`, `symbolp`, `throw`, `time-add`, `treesit-parser-list`, `unwind-protect`, `upcase`, `vconcat`, `vector`, `vectorp`, `while`, `widen`, `write-region` | `buffer-file-name`, `case-fold-search`, `coding-system-for-read`, `coding-system-for-write`, `default-directory`, `emacs-version`, `inhibit-message`, `inhibit-read-only`, `load-file-name`, `major-mode`, `user-full-name` |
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

- `ftype` — 339
- `important-return-value` — 315
- `pure` — 55
- `side-effect-free` — 5

<!-- END GENERATED -->
