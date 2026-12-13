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
test explicitly requiring HTML was [the HTML5 element list comparison](../ox-w3ctr-tests.el#L3310).
Excluding that comparison, both source and compiled runs passed 411 tests
with one expected skip and neither backend loaded. The complete suite
passed 412 tests with the same skip. The only direct call whose load state
changed between profiles was `table-generate-source`, available through
autoload in the isolated process.

The navbar uses Org's internal `org-export--remove-uninterpreted-data`
to apply the same export switches to Lisp input as to parsed keywords.
When updating Org, check `org-w3ctr-navbar-default-format-function-org-text`,
[how TOC rendering switches INFO slots](../ox-w3ctr.el#L4340) and
[how image expansion invokes the link parser](../ox-w3ctr.el#L2518).
The inventory describes the tested build and does not establish a minimum version.

<!-- BEGIN GENERATED -->
The source uses **366 functions, macros and special forms** and **29 variables**.
Of these, **82** belong to Org.

Explicit requires are `inline`, `jsonrpc`, `ox`, `pcase`, `seq`, `subr-x`, `time-date`, `url-util`, `xml`.

Functions still autoloaded with default backends disabled are `html-mode`, `table-generate-source`.

## Org interfaces

Counts include function values and availability checks. Line numbers link to the first occurrence.

| Library | Symbol | Kind | Uses | Line |
|---|---|---|---:|---:|
| `ob-core` | `org-babel-parse-header-arguments` | function | 2 | [2403](../ox-w3ctr.el#L2403) |
| `org-src` | `org-coderef-label-format` | variable | 1 | [6477](../ox-w3ctr.el#L6477) |
| `org-macs` | `org-combine-plists` | function | 1 | [9689](../ox-w3ctr.el#L9689) |
| `org-compat` | `org-count-lines` | function | 1 | [6654](../ox-w3ctr.el#L6654) |
| `org` | `org-display-custom-times` | variable | 1 | [7428](../ox-w3ctr.el#L7428) |
| `org` | `org-done-keywords` | variable | 2 | [8003](../ox-w3ctr.el#L8003) |
| `org-element-ast` | `org-element-adopt` | function | 1 | [2520](../ox-w3ctr.el#L2520) |
| `org-element` | `org-element-all-objects` | variable | 1 | [9519](../ox-w3ctr.el#L9519) |
| `org-element-ast` | `org-element-contents` | function | 11 | [2512](../ox-w3ctr.el#L2512) |
| `org-element-ast` | `org-element-copy` | function | 2 | [7541](../ox-w3ctr.el#L7541) |
| `org-element` | `org-element-interpret-data` | function | 5 | [2234](../ox-w3ctr.el#L2234) |
| `org-element-ast` | `org-element-lineage` | function | 5 | [4291](../ox-w3ctr.el#L4291) |
| `org-element` | `org-element-link-parser` | function | 1 | [2518](../ox-w3ctr.el#L2518) |
| `org-element` | `org-element-map` | function | 10 | [2509](../ox-w3ctr.el#L2509) |
| `org-element` | `org-element-normalize-string` | function | 12 | [2665](../ox-w3ctr.el#L2665) |
| `org-element-ast` | `org-element-parent` | function | 6 | [2228](../ox-w3ctr.el#L2228) |
| `org-element` | `org-element-parse-secondary-string` | function | 2 | [9361](../ox-w3ctr.el#L9361) |
| `org-element-ast` | `org-element-property` | function | 147 | [2072](../ox-w3ctr.el#L2072) |
| `org-element-ast` | `org-element-put-property` | function | 2 | [7542](../ox-w3ctr.el#L7542) |
| `org-element` | `org-element-restriction` | function | 2 | [9362](../ox-w3ctr.el#L9362) |
| `org-element-ast` | `org-element-set-contents` | function | 1 | [2520](../ox-w3ctr.el#L2520) |
| `org-element` | `org-element-timestamp-interpreter` | function | 1 | [7528](../ox-w3ctr.el#L7528) |
| `org-element-ast` | `org-element-type` | function | 10 | [2220](../ox-w3ctr.el#L2220) |
| `org-element-ast` | `org-element-type-p` | function | 15 | [2298](../ox-w3ctr.el#L2298) |
| `ox` | `org-export--remove-uninterpreted-data` | function | 1 | [9551](../ox-w3ctr.el#L9551) |
| `ox` | `org-export-activate-smart-quotes` | function | 1 | [7094](../ox-w3ctr.el#L7094) |
| `ox` | `org-export-backend-options` | function | 1 | [6727](../ox-w3ctr.el#L6727) |
| `ox` | `org-export-coding-system` | variable | 1 | [9681](../ox-w3ctr.el#L9681) |
| `ox` | `org-export-collect-footnote-definitions` | function | 1 | [3092](../ox-w3ctr.el#L3092) |
| `ox` | `org-export-collect-headlines` | function | 2 | [3915](../ox-w3ctr.el#L3915) |
| `ox` | `org-export-collect-listings` | function | 2 | [3921](../ox-w3ctr.el#L3921) |
| `ox` | `org-export-collect-tables` | function | 2 | [3920](../ox-w3ctr.el#L3920) |
| `ox` | `org-export-custom-protocol-maybe` | function | 1 | [7931](../ox-w3ctr.el#L7931) |
| `ox` | `org-export-data` | function | 15 | [2763](../ox-w3ctr.el#L2763) |
| `ox` | `org-export-define-backend` | function | 1 | [129](../ox-w3ctr.el#L129) |
| `ox` | `org-export-file-relative-name-maybe` | function | 2 | [7726](../ox-w3ctr.el#L7726) |
| `ox` | `org-export-file-uri` | function | 1 | [7700](../ox-w3ctr.el#L7700) |
| `ox` | `org-export-get-all-transcoders` | function | 1 | [4334](../ox-w3ctr.el#L4334) |
| `ox` | `org-export-get-alt-title` | function | 1 | [9086](../ox-w3ctr.el#L9086) |
| `ox` | `org-export-get-backend` | function | 1 | [6728](../ox-w3ctr.el#L6728) |
| `ox` | `org-export-get-caption` | function | 10 | [2978](../ox-w3ctr.el#L2978) |
| `ox` | `org-export-get-footnote-number` | function | 1 | [3061](../ox-w3ctr.el#L3061) |
| `ox` | `org-export-get-headline-number` | function | 2 | [8340](../ox-w3ctr.el#L8340) |
| `ox` | `org-export-get-next-element` | function | 2 | [5116](../ox-w3ctr.el#L5116) |
| `ox` | `org-export-get-parent-table` | function | 3 | [3612](../ox-w3ctr.el#L3612) |
| `ox` | `org-export-get-previous-element` | function | 3 | [3055](../ox-w3ctr.el#L3055) |
| `ox` | `org-export-get-relative-level` | function | 2 | [4448](../ox-w3ctr.el#L4448) |
| `ox` | `org-export-get-tags` | function | 1 | [8166](../ox-w3ctr.el#L8166) |
| `ox` | `org-export-inline-image-p` | function | 4 | [2519](../ox-w3ctr.el#L2519) |
| `ox` | `org-export-low-level-p` | function | 1 | [8221](../ox-w3ctr.el#L8221) |
| `ox` | `org-export-numbered-headline-p` | function | 4 | [8258](../ox-w3ctr.el#L8258) |
| `ox` | `org-export-output-file-name` | function | 1 | [9679](../ox-w3ctr.el#L9679) |
| `ox` | `org-export-read-attribute` | function | 1 | [2081](../ox-w3ctr.el#L2081) |
| `ox` | `org-export-replace-region-by` | function | 1 | [9652](../ox-w3ctr.el#L9652) |
| `ox` | `org-export-resolve-fuzzy-link` | function | 1 | [7843](../ox-w3ctr.el#L7843) |
| `ox` | `org-export-resolve-link` | function | 1 | [3781](../ox-w3ctr.el#L3781) |
| `ox` | `org-export-resolve-radio-link` | function | 1 | [7754](../ox-w3ctr.el#L7754) |
| `ox` | `org-export-table-cell-ends-colgroup-p` | function | 1 | [3656](../ox-w3ctr.el#L3656) |
| `ox` | `org-export-table-has-header-p` | function | 2 | [3696](../ox-w3ctr.el#L3696) |
| `ox` | `org-export-table-has-special-column-p` | function | 1 | [3642](../ox-w3ctr.el#L3642) |
| `ox` | `org-export-table-row-ends-rowgroup-p` | function | 1 | [3715](../ox-w3ctr.el#L3715) |
| `ox` | `org-export-table-row-group` | function | 2 | [3697](../ox-w3ctr.el#L3697) |
| `ox` | `org-export-table-row-is-special-p` | function | 2 | [3600](../ox-w3ctr.el#L3600) |
| `ox` | `org-export-table-row-starts-rowgroup-p` | function | 1 | [3714](../ox-w3ctr.el#L3714) |
| `ox` | `org-export-to-buffer` | function | 1 | [9638](../ox-w3ctr.el#L9638) |
| `ox` | `org-export-to-file` | function | 1 | [9691](../ox-w3ctr.el#L9691) |
| `ox` | `org-export-toc-entry-backend` | function | 1 | [4326](../ox-w3ctr.el#L4326) |
| `ol` | `org-link-angle-re` | variable | 1 | [2506](../ox-w3ctr.el#L2506) |
| `ol` | `org-link-plain-re` | variable | 1 | [2506](../ox-w3ctr.el#L2506) |
| `org` | `org-open-file` | function | 1 | [205](../ox-w3ctr.el#L205) |
| `org-macs` | `org-parse-time-string` | function | 1 | [7540](../ox-w3ctr.el#L7540) |
| `org` | `org-priority-to-string` | function | 1 | [8048](../ox-w3ctr.el#L8048) |
| `org` | `org-priority-valid-value-p` | function | 1 | [8045](../ox-w3ctr.el#L8045) |
| `org-macs` | `org-remove-indentation` | function | 3 | [3972](../ox-w3ctr.el#L3972) |
| `org-src` | `org-src-coderef-regexp` | function | 1 | [6484](../ox-w3ctr.el#L6484) |
| `org-src` | `org-src-get-lang-mode` | function | 1 | [5873](../ox-w3ctr.el#L5873) |
| `org-src` | `org-src-preserve-indentation-p` | function | 1 | [6568](../ox-w3ctr.el#L6568) |
| `org-macs` | `org-strip-quotes` | function | 1 | [3781](../ox-w3ctr.el#L3781) |
| `org` | `org-time-stamp-format` | function | 1 | [7372](../ox-w3ctr.el#L7372) |
| `org` | `org-timestamp-custom-formats` | variable | 1 | [7431](../ox-w3ctr.el#L7431) |
| `org-macs` | `org-trim` | function | 1 | [3679](../ox-w3ctr.el#L3679) |
| `org` | `org-version` | function | 2 | [1512](../ox-w3ctr.el#L1512) |

## All external functions and variables

The function column includes macros, special forms and callbacks. Emacs reports no Lisp file for many built-ins.

| Library | Count | Functions | Variables |
|---|---:|---|---|
| No Lisp file | 185 | `%`, `*`, `+`, `-`, `/`, `1+`, `1-`, `<`, `<=`, `=`, `>`, `>=`, `abs`, `and`, `append`, `apply`, `aref`, `aset`, `ash`, `assoc`, `assq`, `atom`, `base64-encode-string`, `boundp`, `buffer-base-buffer`, `buffer-file-name`, `buffer-live-p`, `buffer-string`, `buffer-substring`, `buffer-substring-no-properties`, `car`, `car-safe`, `catch`, `cdr`, `cdr-safe`, `char-before`, `concat`, `cond`, `condition-case`, `cons`, `consp`, `copy-marker`, `copy-sequence`, `current-buffer`, `defconst`, `defvar`, `delete-all-overlays`, `delete-region`, `delq`, `downcase`, `encode-coding-string`, `encode-time`, `eobp`, `eq`, `eql`, `equal`, `erase-buffer`, `error-message-string`, `eval`, `expand-file-name`, `fboundp`, `file-attributes`, `file-directory-p`, `file-name-absolute-p`, `file-name-concat`, `file-name-directory`, `file-readable-p`, `file-regular-p`, `format`, `format-message`, `format-time-string`, `forward-line`, `fset`, `func-arity`, `funcall`, `functionp`, `get`, `get-buffer`, `get-buffer-create`, `get-text-property`, `gethash`, `goto-char`, `hash-table-count`, `identity`, `if`, `insert`, `insert-file-contents`, `integerp`, `interactive`, `intern`, `keywordp`, `kill-buffer`, `length`, `length=`, `length>`, `let`, `let*`, `line-beginning-position`, `line-number-at-pos`, `list`, `listp`, `make-hash-table`, `make-list`, `make-process`, `mapcan`, `mapcar`, `mapconcat`, `maphash`, `match-beginning`, `match-end`, `max`, `member`, `memq`, `min`, `next-single-property-change`, `nreverse`, `nth`, `null`, `number-to-string`, `numberp`, `or`, `plist-get`, `plist-member`, `plist-put`, `point`, `point-max`, `point-min`, `prog1`, `progn`, `proper-list-p`, `propertize`, `provide`, `puthash`, `re-search-forward`, `read-from-string`, `regexp-quote`, `remhash`, `replace-match`, `require`, `save-excursion`, `save-restriction`, `search-forward`, `secure-hash`, `set-buffer-modified-p`, `set-default`, `set-marker`, `setcdr`, `setq`, `signal`, `skip-chars-backward`, `sort`, `string-match`, `string-search`, `string-to-number`, `stringp`, `substring`, `substring-no-properties`, `symbol-function`, `symbol-name`, `symbol-value`, `symbolp`, `throw`, `time-add`, `treesit-parser-list`, `unwind-protect`, `upcase`, `vconcat`, `vector`, `vectorp`, `while`, `widen`, `write-region` | `buffer-file-coding-system`, `buffer-file-name`, `case-fold-search`, `coding-system-for-read`, `coding-system-for-write`, `default-directory`, `emacs-version`, `float-output-format`, `inhibit-message`, `inhibit-read-only`, `load-file-name`, `major-mode`, `user-full-name` |
| byte-run | 4 | `defsubst`, `defun`, `eval-and-compile`, `eval-when-compile` |  |
| custom | 3 | `custom-initialize-default`, `defcustom`, `defgroup` |  |
| eieio | 1 | `make-instance` |  |
| faces | 2 | `face-attribute`, `facep` |  |
| files | 7 | `executable-find`, `file-attribute-modification-time`, `file-equal-p`, `file-name-extension`, `file-name-sans-extension`, `set-auto-mode` | `revert-buffer-function` |
| font-lock | 1 | `font-lock-ensure` |  |
| gv | 2 | `incf`, `setf` |  |
| indent | 1 | `indent-region` |  |
| inline | 4 | `define-inline`, `inline-const-val`, `inline-letevals`, `inline-quote` |  |
| jsonrpc | 4 | `jsonrpc-events-buffer`, `jsonrpc-request`, `jsonrpc-running-p`, `jsonrpc-shutdown` |  |
| ob-core | 1 | `org-babel-parse-header-arguments` |  |
| oclosure | 2 | `oclosure-define`, `oclosure-lambda` |  |
| ol | 2 |  | `org-link-angle-re`, `org-link-plain-re` |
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
| subr | 56 | `alist-get`, `always`, `and-let*`, `booleanp`, `caar`, `caddr`, `cadr`, `cdar`, `cddr`, `copy-tree`, `declare`, `define-error`, `delay-mode-hooks`, `delete-dups`, `derived-mode-p`, `dolist`, `error`, `fixnump`, `generate-new-buffer`, `if-let*`, `ignore`, `ignore-errors`, `lambda`, `last`, `match-string`, `match-string-no-properties`, `not`, `plistp`, `pop`, `push`, `remq`, `replace-regexp-in-string`, `save-match-data`, `setq-local`, `split-string`, `static-when`, `string-equal-ignore-case`, `string-match-p`, `string-or-null-p`, `string-prefix-p`, `string-replace`, `string-suffix-p`, `string-trim`, `string<`, `string=`, `unless`, `user-error`, `when`, `when-let*`, `wholenump`, `with-current-buffer`, `with-memoization`, `with-temp-buffer`, `xor`, `zerop` | `minor-mode-list` |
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

- `ftype` — 346
- `important-return-value` — 320
- `pure` — 57
- `side-effect-free` — 5

<!-- END GENERATED -->
