# External dependencies of ox-w3ctr

The back-end registers directly with [Org's export framework](../ox-w3ctr.el#L124).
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
[TOC rendering switches INFO slots](../ox-w3ctr.el#L8730) and how
[image expansion invokes the link parser](../ox-w3ctr.el#L6871).
The inventory describes the tested build and does not establish a minimum version.

<!-- BEGIN GENERATED -->
The source uses **362 functions, macros and special forms** and **27 variables**.
Of these, **82** belong to Org.

Explicit requires are `inline`, `jsonrpc`, `ox`, `pcase`, `seq`, `subr-x`, `time-date`, `url-util`.

Functions still autoloaded with default backends disabled are `html-mode`, `table-generate-source`.

## Org interfaces

Counts include function values and availability checks. Line numbers link to the first occurrence.

| Library | Symbol | Kind | Uses | Line |
|---|---|---|---:|---:|
| `ob-core` | `org-babel-parse-header-arguments` | function | 2 | [2351](../ox-w3ctr.el#L2351) |
| `org-src` | `org-coderef-label-format` | variable | 1 | [4396](../ox-w3ctr.el#L4396) |
| `org-compat` | `org-count-lines` | function | 1 | [4573](../ox-w3ctr.el#L4573) |
| `org` | `org-display-custom-times` | variable | 1 | [6646](../ox-w3ctr.el#L6646) |
| `org` | `org-done-keywords` | variable | 2 | [7381](../ox-w3ctr.el#L7381) |
| `org-element-ast` | `org-element-adopt` | function | 1 | [6873](../ox-w3ctr.el#L6873) |
| `org-element-ast` | `org-element-contents` | function | 11 | [3196](../ox-w3ctr.el#L3196) |
| `org-element-ast` | `org-element-copy` | function | 1 | [6759](../ox-w3ctr.el#L6759) |
| `org-element` | `org-element-interpret-data` | function | 5 | [2181](../ox-w3ctr.el#L2181) |
| `org-element-ast` | `org-element-lineage` | function | 3 | [4268](../ox-w3ctr.el#L4268) |
| `org-element` | `org-element-link-parser` | function | 1 | [6871](../ox-w3ctr.el#L6871) |
| `org-element` | `org-element-map` | function | 10 | [3106](../ox-w3ctr.el#L3106) |
| `org-element` | `org-element-normalize-string` | function | 12 | [3051](../ox-w3ctr.el#L3051) |
| `org-element-ast` | `org-element-parent` | function | 6 | [2175](../ox-w3ctr.el#L2175) |
| `org-element` | `org-element-parse-secondary-string` | function | 1 | [9115](../ox-w3ctr.el#L9115) |
| `org-element-ast` | `org-element-property` | function | 139 | [2026](../ox-w3ctr.el#L2026) |
| `org-element-ast` | `org-element-put-property` | function | 2 | [6760](../ox-w3ctr.el#L6760) |
| `org-element` | `org-element-restriction` | function | 1 | [9116](../ox-w3ctr.el#L9116) |
| `org-element-ast` | `org-element-set-contents` | function | 1 | [6873](../ox-w3ctr.el#L6873) |
| `org-element` | `org-element-timestamp-interpreter` | function | 1 | [6746](../ox-w3ctr.el#L6746) |
| `org-element-ast` | `org-element-type` | function | 10 | [2167](../ox-w3ctr.el#L2167) |
| `org-element-ast` | `org-element-type-p` | function | 13 | [2247](../ox-w3ctr.el#L2247) |
| `ox` | `org-export-activate-smart-quotes` | function | 1 | [6312](../ox-w3ctr.el#L6312) |
| `ox` | `org-export-backend-options` | function | 1 | [5945](../ox-w3ctr.el#L5945) |
| `ox` | `org-export-coding-system` | variable | 1 | [9367](../ox-w3ctr.el#L9367) |
| `ox` | `org-export-collect-footnote-definitions` | function | 1 | [2673](../ox-w3ctr.el#L2673) |
| `ox` | `org-export-collect-headlines` | function | 2 | [3906](../ox-w3ctr.el#L3906) |
| `ox` | `org-export-collect-listings` | function | 2 | [3912](../ox-w3ctr.el#L3912) |
| `ox` | `org-export-collect-tables` | function | 2 | [3911](../ox-w3ctr.el#L3911) |
| `ox` | `org-export-custom-protocol-maybe` | function | 1 | [7310](../ox-w3ctr.el#L7310) |
| `ox` | `org-export-data` | function | 15 | [2560](../ox-w3ctr.el#L2560) |
| `ox` | `org-export-define-backend` | function | 1 | [124](../ox-w3ctr.el#L124) |
| `ox` | `org-export-file-relative-name-maybe` | function | 2 | [7120](../ox-w3ctr.el#L7120) |
| `ox` | `org-export-file-uri` | function | 1 | [7094](../ox-w3ctr.el#L7094) |
| `ox` | `org-export-first-sibling-p` | function | 1 | [7638](../ox-w3ctr.el#L7638) |
| `ox` | `org-export-get-all-transcoders` | function | 1 | [8724](../ox-w3ctr.el#L8724) |
| `ox` | `org-export-get-alt-title` | function | 1 | [8624](../ox-w3ctr.el#L8624) |
| `ox` | `org-export-get-backend` | function | 1 | [5946](../ox-w3ctr.el#L5946) |
| `ox` | `org-export-get-caption` | function | 10 | [2559](../ox-w3ctr.el#L2559) |
| `ox` | `org-export-get-footnote-number` | function | 1 | [2642](../ox-w3ctr.el#L2642) |
| `ox` | `org-export-get-headline-number` | function | 2 | [7706](../ox-w3ctr.el#L7706) |
| `ox` | `org-export-get-next-element` | function | 2 | [4335](../ox-w3ctr.el#L4335) |
| `ox` | `org-export-get-parent-table` | function | 3 | [3226](../ox-w3ctr.el#L3226) |
| `ox` | `org-export-get-previous-element` | function | 3 | [2636](../ox-w3ctr.el#L2636) |
| `ox` | `org-export-get-relative-level` | function | 2 | [7580](../ox-w3ctr.el#L7580) |
| `ox` | `org-export-get-tags` | function | 1 | [7544](../ox-w3ctr.el#L7544) |
| `ox` | `org-export-inline-image-p` | function | 4 | [6872](../ox-w3ctr.el#L6872) |
| `ox` | `org-export-last-sibling-p` | function | 1 | [7644](../ox-w3ctr.el#L7644) |
| `ox` | `org-export-low-level-p` | function | 1 | [7599](../ox-w3ctr.el#L7599) |
| `ox` | `org-export-numbered-headline-p` | function | 5 | [7635](../ox-w3ctr.el#L7635) |
| `ox` | `org-export-output-file-name` | function | 1 | [9366](../ox-w3ctr.el#L9366) |
| `ox` | `org-export-read-attribute` | function | 1 | [2035](../ox-w3ctr.el#L2035) |
| `ox` | `org-export-replace-region-by` | function | 1 | [9337](../ox-w3ctr.el#L9337) |
| `ox` | `org-export-resolve-fuzzy-link` | function | 1 | [7224](../ox-w3ctr.el#L7224) |
| `ox` | `org-export-resolve-link` | function | 1 | [3705](../ox-w3ctr.el#L3705) |
| `ox` | `org-export-resolve-radio-link` | function | 1 | [7136](../ox-w3ctr.el#L7136) |
| `ox` | `org-export-table-cell-ends-colgroup-p` | function | 1 | [3270](../ox-w3ctr.el#L3270) |
| `ox` | `org-export-table-has-header-p` | function | 2 | [3310](../ox-w3ctr.el#L3310) |
| `ox` | `org-export-table-has-special-column-p` | function | 1 | [3256](../ox-w3ctr.el#L3256) |
| `ox` | `org-export-table-row-ends-rowgroup-p` | function | 1 | [3329](../ox-w3ctr.el#L3329) |
| `ox` | `org-export-table-row-group` | function | 2 | [3311](../ox-w3ctr.el#L3311) |
| `ox` | `org-export-table-row-is-special-p` | function | 2 | [3214](../ox-w3ctr.el#L3214) |
| `ox` | `org-export-table-row-starts-rowgroup-p` | function | 1 | [3328](../ox-w3ctr.el#L3328) |
| `ox` | `org-export-to-buffer` | function | 1 | [9324](../ox-w3ctr.el#L9324) |
| `ox` | `org-export-to-file` | function | 1 | [9369](../ox-w3ctr.el#L9369) |
| `ox` | `org-export-toc-entry-backend` | function | 1 | [8716](../ox-w3ctr.el#L8716) |
| `ob-exp` | `org-export-use-babel` | variable | 3 | [9323](../ox-w3ctr.el#L9323) |
| `ol` | `org-link-angle-re` | variable | 1 | [6859](../ox-w3ctr.el#L6859) |
| `ol` | `org-link-plain-re` | variable | 1 | [6859](../ox-w3ctr.el#L6859) |
| `org` | `org-open-file` | function | 1 | [200](../ox-w3ctr.el#L200) |
| `org-macs` | `org-parse-time-string` | function | 1 | [6758](../ox-w3ctr.el#L6758) |
| `org` | `org-priority-to-string` | function | 1 | [7426](../ox-w3ctr.el#L7426) |
| `org` | `org-priority-valid-value-p` | function | 1 | [7423](../ox-w3ctr.el#L7423) |
| `org-macs` | `org-remove-indentation` | function | 3 | [3963](../ox-w3ctr.el#L3963) |
| `org-src` | `org-src-coderef-regexp` | function | 1 | [4403](../ox-w3ctr.el#L4403) |
| `org-src` | `org-src-get-lang-mode` | function | 1 | [5356](../ox-w3ctr.el#L5356) |
| `org-src` | `org-src-preserve-indentation-p` | function | 1 | [4487](../ox-w3ctr.el#L4487) |
| `org-macs` | `org-strip-quotes` | function | 1 | [3705](../ox-w3ctr.el#L3705) |
| `org` | `org-time-stamp-format` | function | 1 | [6590](../ox-w3ctr.el#L6590) |
| `org` | `org-timestamp-custom-formats` | variable | 1 | [6649](../ox-w3ctr.el#L6649) |
| `org-macs` | `org-trim` | function | 1 | [3293](../ox-w3ctr.el#L3293) |
| `org` | `org-version` | function | 2 | [1448](../ox-w3ctr.el#L1448) |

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
| ox | 44 | `org-export-activate-smart-quotes`, `org-export-backend-options`, `org-export-collect-footnote-definitions`, `org-export-collect-headlines`, `org-export-collect-listings`, `org-export-collect-tables`, `org-export-custom-protocol-maybe`, `org-export-data`, `org-export-define-backend`, `org-export-file-relative-name-maybe`, `org-export-file-uri`, `org-export-first-sibling-p`, `org-export-get-all-transcoders`, `org-export-get-alt-title`, `org-export-get-backend`, `org-export-get-caption`, `org-export-get-footnote-number`, `org-export-get-headline-number`, `org-export-get-next-element`, `org-export-get-parent-table`, `org-export-get-previous-element`, `org-export-get-relative-level`, `org-export-get-tags`, `org-export-inline-image-p`, `org-export-last-sibling-p`, `org-export-low-level-p`, `org-export-numbered-headline-p`, `org-export-output-file-name`, `org-export-read-attribute`, `org-export-replace-region-by`, `org-export-resolve-fuzzy-link`, `org-export-resolve-link`, `org-export-resolve-radio-link`, `org-export-table-cell-ends-colgroup-p`, `org-export-table-has-header-p`, `org-export-table-has-special-column-p`, `org-export-table-row-ends-rowgroup-p`, `org-export-table-row-group`, `org-export-table-row-is-special-p`, `org-export-table-row-starts-rowgroup-p`, `org-export-to-buffer`, `org-export-to-file`, `org-export-toc-entry-backend` | `org-export-coding-system` |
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

## Other references

- `custom-group` — `org-export`
- `face` — `css-property`, `css-selector`, `error`, `font-lock-builtin-face`, `font-lock-comment-delimiter-face`, `font-lock-comment-face`, `font-lock-constant-face`, `font-lock-doc-face`, `font-lock-doc-markup-face`, `font-lock-function-name-face`, `font-lock-keyword-face`, `font-lock-negation-char-face`, `font-lock-number-face`, `font-lock-operator-face`, `font-lock-preprocessor-face`, `font-lock-regexp-grouping-backslash`, `font-lock-regexp-grouping-construct`, `font-lock-string-face`, `font-lock-type-face`, `font-lock-variable-name-face`, `font-lock-warning-face`, `shadow`, `success`, `warning`
- `mode-default` — `js-json-mode`
- `condition` — `error`, `invalid-regexp`, `jsonrpc-error`, `org-link-broken`
- `class` — `jsonrpc-process-connection`

## Declaration attributes

- `ftype` — 334
- `important-return-value` — 311
- `pure` — 55
- `side-effect-free` — 2

<!-- END GENERATED -->
