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
| `ob-core` | `org-babel-parse-header-arguments` | function | 2 | [2425](../ox-w3ctr.el#L2425) |
| `org-src` | `org-coderef-label-format` | variable | 1 | [6412](../ox-w3ctr.el#L6412) |
| `org-macs` | `org-combine-plists` | function | 1 | [9792](../ox-w3ctr.el#L9792) |
| `org-compat` | `org-count-lines` | function | 1 | [6589](../ox-w3ctr.el#L6589) |
| `org` | `org-display-custom-times` | variable | 1 | [7363](../ox-w3ctr.el#L7363) |
| `org` | `org-done-keywords` | variable | 2 | [7948](../ox-w3ctr.el#L7948) |
| `org-element-ast` | `org-element-adopt` | function | 1 | [2548](../ox-w3ctr.el#L2548) |
| `org-element` | `org-element-all-objects` | variable | 1 | [9602](../ox-w3ctr.el#L9602) |
| `org-element-ast` | `org-element-contents` | function | 12 | [2509](../ox-w3ctr.el#L2509) |
| `org-element-ast` | `org-element-copy` | function | 3 | [7476](../ox-w3ctr.el#L7476) |
| `org-element` | `org-element-interpret-data` | function | 6 | [2247](../ox-w3ctr.el#L2247) |
| `org-element-ast` | `org-element-lineage` | function | 5 | [4227](../ox-w3ctr.el#L4227) |
| `org-element` | `org-element-link-parser` | function | 1 | [2525](../ox-w3ctr.el#L2525) |
| `org-element` | `org-element-map` | function | 10 | [2539](../ox-w3ctr.el#L2539) |
| `org-element` | `org-element-normalize-string` | function | 12 | [2693](../ox-w3ctr.el#L2693) |
| `org-element-ast` | `org-element-parent` | function | 7 | [2241](../ox-w3ctr.el#L2241) |
| `org-element` | `org-element-parse-secondary-string` | function | 2 | [9426](../ox-w3ctr.el#L9426) |
| `org-element-ast` | `org-element-property` | function | 149 | [2114](../ox-w3ctr.el#L2114) |
| `org-element-ast` | `org-element-put-property` | function | 2 | [7477](../ox-w3ctr.el#L7477) |
| `org-element` | `org-element-restriction` | function | 2 | [9427](../ox-w3ctr.el#L9427) |
| `org-element-ast` | `org-element-set-contents` | function | 1 | [2548](../ox-w3ctr.el#L2548) |
| `org-element` | `org-element-timestamp-interpreter` | function | 1 | [7463](../ox-w3ctr.el#L7463) |
| `org-element-ast` | `org-element-type` | function | 10 | [2233](../ox-w3ctr.el#L2233) |
| `org-element-ast` | `org-element-type-p` | function | 17 | [2315](../ox-w3ctr.el#L2315) |
| `ox` | `org-export--remove-uninterpreted-data` | function | 1 | [9634](../ox-w3ctr.el#L9634) |
| `ox` | `org-export-activate-smart-quotes` | function | 1 | [7029](../ox-w3ctr.el#L7029) |
| `ox` | `org-export-backend-options` | function | 1 | [6662](../ox-w3ctr.el#L6662) |
| `ox` | `org-export-coding-system` | variable | 1 | [9784](../ox-w3ctr.el#L9784) |
| `ox` | `org-export-collect-footnote-definitions` | function | 1 | [3036](../ox-w3ctr.el#L3036) |
| `ox` | `org-export-collect-headlines` | function | 2 | [3842](../ox-w3ctr.el#L3842) |
| `ox` | `org-export-collect-listings` | function | 2 | [3848](../ox-w3ctr.el#L3848) |
| `ox` | `org-export-collect-tables` | function | 2 | [3847](../ox-w3ctr.el#L3847) |
| `ox` | `org-export-custom-protocol-maybe` | function | 1 | [7876](../ox-w3ctr.el#L7876) |
| `ox` | `org-export-data` | function | 15 | [2923](../ox-w3ctr.el#L2923) |
| `ox` | `org-export-define-backend` | function | 1 | [129](../ox-w3ctr.el#L129) |
| `ox` | `org-export-file-relative-name-maybe` | function | 2 | [7663](../ox-w3ctr.el#L7663) |
| `ox` | `org-export-file-uri` | function | 1 | [7637](../ox-w3ctr.el#L7637) |
| `ox` | `org-export-get-all-transcoders` | function | 1 | [4270](../ox-w3ctr.el#L4270) |
| `ox` | `org-export-get-alt-title` | function | 1 | [9140](../ox-w3ctr.el#L9140) |
| `ox` | `org-export-get-backend` | function | 1 | [6663](../ox-w3ctr.el#L6663) |
| `ox` | `org-export-get-caption` | function | 10 | [2922](../ox-w3ctr.el#L2922) |
| `ox` | `org-export-get-footnote-number` | function | 1 | [3005](../ox-w3ctr.el#L3005) |
| `ox` | `org-export-get-headline-number` | function | 2 | [8285](../ox-w3ctr.el#L8285) |
| `ox` | `org-export-get-next-element` | function | 2 | [5054](../ox-w3ctr.el#L5054) |
| `ox` | `org-export-get-parent-table` | function | 3 | [3556](../ox-w3ctr.el#L3556) |
| `ox` | `org-export-get-previous-element` | function | 3 | [2999](../ox-w3ctr.el#L2999) |
| `ox` | `org-export-get-relative-level` | function | 2 | [4384](../ox-w3ctr.el#L4384) |
| `ox` | `org-export-get-tags` | function | 1 | [8111](../ox-w3ctr.el#L8111) |
| `ox` | `org-export-inline-image-p` | function | 4 | [2547](../ox-w3ctr.el#L2547) |
| `ox` | `org-export-low-level-p` | function | 1 | [8166](../ox-w3ctr.el#L8166) |
| `ox` | `org-export-numbered-headline-p` | function | 4 | [8203](../ox-w3ctr.el#L8203) |
| `ox` | `org-export-output-file-name` | function | 1 | [9782](../ox-w3ctr.el#L9782) |
| `ox` | `org-export-read-attribute` | function | 1 | [2123](../ox-w3ctr.el#L2123) |
| `ox` | `org-export-replace-region-by` | function | 1 | [9755](../ox-w3ctr.el#L9755) |
| `ox` | `org-export-resolve-fuzzy-link` | function | 1 | [7782](../ox-w3ctr.el#L7782) |
| `ox` | `org-export-resolve-link` | function | 1 | [3725](../ox-w3ctr.el#L3725) |
| `ox` | `org-export-resolve-radio-link` | function | 1 | [7693](../ox-w3ctr.el#L7693) |
| `ox` | `org-export-table-cell-ends-colgroup-p` | function | 1 | [3600](../ox-w3ctr.el#L3600) |
| `ox` | `org-export-table-has-header-p` | function | 2 | [3640](../ox-w3ctr.el#L3640) |
| `ox` | `org-export-table-has-special-column-p` | function | 1 | [3586](../ox-w3ctr.el#L3586) |
| `ox` | `org-export-table-row-ends-rowgroup-p` | function | 1 | [3659](../ox-w3ctr.el#L3659) |
| `ox` | `org-export-table-row-group` | function | 2 | [3641](../ox-w3ctr.el#L3641) |
| `ox` | `org-export-table-row-is-special-p` | function | 2 | [3544](../ox-w3ctr.el#L3544) |
| `ox` | `org-export-table-row-starts-rowgroup-p` | function | 1 | [3658](../ox-w3ctr.el#L3658) |
| `ox` | `org-export-to-buffer` | function | 1 | [9741](../ox-w3ctr.el#L9741) |
| `ox` | `org-export-to-file` | function | 1 | [9794](../ox-w3ctr.el#L9794) |
| `ox` | `org-export-toc-entry-backend` | function | 1 | [4262](../ox-w3ctr.el#L4262) |
| `ol` | `org-link-angle-re` | variable | 1 | [2536](../ox-w3ctr.el#L2536) |
| `ol` | `org-link-plain-re` | variable | 1 | [2536](../ox-w3ctr.el#L2536) |
| `ol` | `org-link-translation-function` | variable | 2 | [2518](../ox-w3ctr.el#L2518) |
| `org` | `org-open-file` | function | 1 | [205](../ox-w3ctr.el#L205) |
| `org-macs` | `org-parse-time-string` | function | 1 | [7475](../ox-w3ctr.el#L7475) |
| `org` | `org-priority-to-string` | function | 1 | [7993](../ox-w3ctr.el#L7993) |
| `org` | `org-priority-valid-value-p` | function | 1 | [7990](../ox-w3ctr.el#L7990) |
| `org-macs` | `org-remove-indentation` | function | 3 | [3898](../ox-w3ctr.el#L3898) |
| `org-src` | `org-src-coderef-regexp` | function | 1 | [6419](../ox-w3ctr.el#L6419) |
| `org-src` | `org-src-get-lang-mode` | function | 1 | [5810](../ox-w3ctr.el#L5810) |
| `org-src` | `org-src-preserve-indentation-p` | function | 1 | [6503](../ox-w3ctr.el#L6503) |
| `org-macs` | `org-strip-quotes` | function | 1 | [3725](../ox-w3ctr.el#L3725) |
| `org` | `org-time-stamp-format` | function | 1 | [7307](../ox-w3ctr.el#L7307) |
| `org` | `org-timestamp-custom-formats` | variable | 1 | [7366](../ox-w3ctr.el#L7366) |
| `org-macs` | `org-trim` | function | 1 | [3623](../ox-w3ctr.el#L3623) |
| `org` | `org-version` | function | 2 | [1527](../ox-w3ctr.el#L1527) |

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
