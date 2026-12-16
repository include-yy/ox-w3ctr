# External dependencies of ox-w3ctr

The back-end registers directly with [Org's export framework](../ox-w3ctr.el#L132).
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
test explicitly requiring HTML was [the HTML5 element list comparison](../ox-w3ctr-tests.el#L3476).
Excluding that comparison, both source and compiled runs passed 411 tests
with one expected skip and neither backend loaded. The complete suite
passed 412 tests with the same skip. The only direct call whose load state
changed between profiles was `table-generate-source`, available through
autoload in the isolated process.

The navbar uses Org's internal `org-export--remove-uninterpreted-data`
to apply the same export switches to Lisp input as to parsed keywords.
When updating Org, check `org-w3ctr-navbar-default-format-function-org-text`,
[how TOC rendering switches INFO slots](../ox-w3ctr.el#L4513) and
[how image expansion invokes the link parser](../ox-w3ctr.el#L2733).
The inventory describes the tested build and does not establish a minimum version.

<!-- BEGIN GENERATED -->
The source uses **378 functions, macros and special forms** and **30 variables**.
Of these, **85** belong to Org.

Explicit requires are `inline`, `jsonrpc`, `ox`, `pcase`, `seq`, `subr-x`, `time-date`, `url-util`, `xml`.

Functions still autoloaded with default backends disabled are `html-mode`, `table-generate-source`, `widget-apply`, `widget-get`, `widget-value`.

## Org interfaces

Counts include function values and availability checks. Line numbers link to the first occurrence.

| Library | Symbol | Kind | Uses | Line |
|---|---|---|---:|---:|
| `ob-core` | `org-babel-parse-header-arguments` | function | 2 | [2632](../ox-w3ctr.el#L2632) |
| `org-src` | `org-coderef-label-format` | variable | 1 | [6621](../ox-w3ctr.el#L6621) |
| `org-macs` | `org-combine-plists` | function | 1 | [10001](../ox-w3ctr.el#L10001) |
| `org-compat` | `org-count-lines` | function | 1 | [6799](../ox-w3ctr.el#L6799) |
| `org` | `org-display-custom-times` | variable | 1 | [7573](../ox-w3ctr.el#L7573) |
| `org` | `org-done-keywords` | variable | 2 | [8151](../ox-w3ctr.el#L8151) |
| `org-element-ast` | `org-element-adopt` | function | 1 | [2764](../ox-w3ctr.el#L2764) |
| `org-element` | `org-element-all-objects` | variable | 1 | [8991](../ox-w3ctr.el#L8991) |
| `org-element-ast` | `org-element-contents` | function | 13 | [2717](../ox-w3ctr.el#L2717) |
| `org-element-ast` | `org-element-copy` | function | 3 | [7686](../ox-w3ctr.el#L7686) |
| `org-element` | `org-element-interpret-data` | function | 6 | [2453](../ox-w3ctr.el#L2453) |
| `org-element-ast` | `org-element-lineage` | function | 5 | [4464](../ox-w3ctr.el#L4464) |
| `org-element-ast` | `org-element-lineage-map` | function | 1 | [3272](../ox-w3ctr.el#L3272) |
| `org-element` | `org-element-link-parser` | function | 1 | [2733](../ox-w3ctr.el#L2733) |
| `org-element` | `org-element-map` | function | 10 | [2749](../ox-w3ctr.el#L2749) |
| `org-element` | `org-element-normalize-string` | function | 12 | [2913](../ox-w3ctr.el#L2913) |
| `org-element-ast` | `org-element-parent` | function | 7 | [2447](../ox-w3ctr.el#L2447) |
| `org-element` | `org-element-parse-secondary-string` | function | 2 | [9022](../ox-w3ctr.el#L9022) |
| `org-element-ast` | `org-element-property` | function | 152 | [2317](../ox-w3ctr.el#L2317) |
| `org-element-ast` | `org-element-put-property` | function | 3 | [2760](../ox-w3ctr.el#L2760) |
| `org-element` | `org-element-restriction` | function | 2 | [9023](../ox-w3ctr.el#L9023) |
| `org-element-ast` | `org-element-set-contents` | function | 1 | [2764](../ox-w3ctr.el#L2764) |
| `org-element` | `org-element-timestamp-interpreter` | function | 1 | [7673](../ox-w3ctr.el#L7673) |
| `org-element-ast` | `org-element-type` | function | 10 | [2439](../ox-w3ctr.el#L2439) |
| `org-element-ast` | `org-element-type-p` | function | 19 | [2521](../ox-w3ctr.el#L2521) |
| `ox` | `org-export--remove-uninterpreted-data` | function | 1 | [9025](../ox-w3ctr.el#L9025) |
| `ox` | `org-export-activate-smart-quotes` | function | 1 | [7239](../ox-w3ctr.el#L7239) |
| `ox` | `org-export-backend-options` | function | 1 | [6872](../ox-w3ctr.el#L6872) |
| `ox` | `org-export-coding-system` | variable | 1 | [9993](../ox-w3ctr.el#L9993) |
| `ox` | `org-export-collect-footnote-definitions` | function | 1 | [3261](../ox-w3ctr.el#L3261) |
| `ox` | `org-export-collect-headlines` | function | 2 | [4077](../ox-w3ctr.el#L4077) |
| `ox` | `org-export-collect-listings` | function | 2 | [4084](../ox-w3ctr.el#L4084) |
| `ox` | `org-export-collect-tables` | function | 2 | [4083](../ox-w3ctr.el#L4083) |
| `ox` | `org-export-custom-protocol-maybe` | function | 1 | [8079](../ox-w3ctr.el#L8079) |
| `ox` | `org-export-data` | function | 15 | [3148](../ox-w3ctr.el#L3148) |
| `ox` | `org-export-define-backend` | function | 1 | [132](../ox-w3ctr.el#L132) |
| `ox` | `org-export-file-relative-name-maybe` | function | 2 | [7875](../ox-w3ctr.el#L7875) |
| `ox` | `org-export-file-uri` | function | 1 | [7849](../ox-w3ctr.el#L7849) |
| `ox` | `org-export-get-all-transcoders` | function | 1 | [4507](../ox-w3ctr.el#L4507) |
| `ox` | `org-export-get-alt-title` | function | 1 | [9359](../ox-w3ctr.el#L9359) |
| `ox` | `org-export-get-backend` | function | 1 | [6873](../ox-w3ctr.el#L6873) |
| `ox` | `org-export-get-caption` | function | 10 | [3147](../ox-w3ctr.el#L3147) |
| `ox` | `org-export-get-footnote-number` | function | 1 | [3230](../ox-w3ctr.el#L3230) |
| `ox` | `org-export-get-headline-number` | function | 2 | [8488](../ox-w3ctr.el#L8488) |
| `ox` | `org-export-get-next-element` | function | 2 | [5292](../ox-w3ctr.el#L5292) |
| `ox` | `org-export-get-parent-table` | function | 3 | [3782](../ox-w3ctr.el#L3782) |
| `ox` | `org-export-get-previous-element` | function | 3 | [3224](../ox-w3ctr.el#L3224) |
| `ox` | `org-export-get-relative-level` | function | 2 | [4622](../ox-w3ctr.el#L4622) |
| `ox` | `org-export-get-tags` | function | 1 | [8314](../ox-w3ctr.el#L8314) |
| `ox` | `org-export-inline-image-p` | function | 4 | [2763](../ox-w3ctr.el#L2763) |
| `ox` | `org-export-low-level-p` | function | 1 | [8369](../ox-w3ctr.el#L8369) |
| `ox` | `org-export-numbered-headline-p` | function | 4 | [8406](../ox-w3ctr.el#L8406) |
| `ox` | `org-export-output-file-name` | function | 1 | [9991](../ox-w3ctr.el#L9991) |
| `ox` | `org-export-read-attribute` | function | 1 | [2326](../ox-w3ctr.el#L2326) |
| `ox` | `org-export-replace-region-by` | function | 1 | [9964](../ox-w3ctr.el#L9964) |
| `ox` | `org-export-resolve-fuzzy-link` | function | 1 | [7986](../ox-w3ctr.el#L7986) |
| `ox` | `org-export-resolve-link` | function | 1 | [3951](../ox-w3ctr.el#L3951) |
| `ox` | `org-export-resolve-radio-link` | function | 1 | [7905](../ox-w3ctr.el#L7905) |
| `ox` | `org-export-table-cell-ends-colgroup-p` | function | 1 | [3826](../ox-w3ctr.el#L3826) |
| `ox` | `org-export-table-has-header-p` | function | 2 | [3866](../ox-w3ctr.el#L3866) |
| `ox` | `org-export-table-has-special-column-p` | function | 1 | [3812](../ox-w3ctr.el#L3812) |
| `ox` | `org-export-table-row-ends-rowgroup-p` | function | 1 | [3885](../ox-w3ctr.el#L3885) |
| `ox` | `org-export-table-row-group` | function | 2 | [3867](../ox-w3ctr.el#L3867) |
| `ox` | `org-export-table-row-is-special-p` | function | 2 | [3770](../ox-w3ctr.el#L3770) |
| `ox` | `org-export-table-row-starts-rowgroup-p` | function | 1 | [3884](../ox-w3ctr.el#L3884) |
| `ox` | `org-export-to-buffer` | function | 1 | [9950](../ox-w3ctr.el#L9950) |
| `ox` | `org-export-to-file` | function | 1 | [10003](../ox-w3ctr.el#L10003) |
| `ox` | `org-export-toc-entry-backend` | function | 1 | [4499](../ox-w3ctr.el#L4499) |
| `ox` | `org-export-transcoder` | function | 1 | [7922](../ox-w3ctr.el#L7922) |
| `ol` | `org-link-angle-re` | variable | 1 | [2746](../ox-w3ctr.el#L2746) |
| `ol` | `org-link-plain-re` | variable | 1 | [2746](../ox-w3ctr.el#L2746) |
| `ol` | `org-link-translation-function` | variable | 2 | [2726](../ox-w3ctr.el#L2726) |
| `org` | `org-open-file` | function | 1 | [208](../ox-w3ctr.el#L208) |
| `org-macs` | `org-parse-time-string` | function | 1 | [7685](../ox-w3ctr.el#L7685) |
| `org` | `org-priority-to-string` | function | 1 | [8196](../ox-w3ctr.el#L8196) |
| `org` | `org-priority-valid-value-p` | function | 1 | [8193](../ox-w3ctr.el#L8193) |
| `org-macs` | `org-remove-indentation` | function | 3 | [4135](../ox-w3ctr.el#L4135) |
| `org-src` | `org-src-coderef-regexp` | function | 1 | [6628](../ox-w3ctr.el#L6628) |
| `org-src` | `org-src-get-lang-mode` | function | 1 | [6020](../ox-w3ctr.el#L6020) |
| `org-src` | `org-src-preserve-indentation-p` | function | 1 | [6712](../ox-w3ctr.el#L6712) |
| `org-macs` | `org-strip-quotes` | function | 1 | [3951](../ox-w3ctr.el#L3951) |
| `org` | `org-time-stamp-format` | function | 1 | [7517](../ox-w3ctr.el#L7517) |
| `org` | `org-timestamp-custom-formats` | variable | 1 | [7576](../ox-w3ctr.el#L7576) |
| `org-macs` | `org-trim` | function | 1 | [3849](../ox-w3ctr.el#L3849) |
| `org` | `org-version` | function | 2 | [1715](../ox-w3ctr.el#L1715) |

## All external functions and variables

The function column includes macros, special forms and callbacks. Emacs reports no Lisp file for many built-ins.

| Library | Count | Functions | Variables |
|---|---:|---|---|
| No Lisp file | 190 | `%`, `*`, `+`, `-`, `/`, `1+`, `1-`, `<`, `<=`, `=`, `>`, `>=`, `abs`, `and`, `append`, `apply`, `aref`, `aset`, `ash`, `assoc`, `assq`, `atom`, `base64-encode-string`, `boundp`, `buffer-base-buffer`, `buffer-file-name`, `buffer-live-p`, `buffer-string`, `buffer-substring`, `buffer-substring-no-properties`, `car`, `car-safe`, `catch`, `cdr`, `cdr-safe`, `char-before`, `char-to-string`, `concat`, `cond`, `condition-case`, `cons`, `consp`, `copy-marker`, `copy-sequence`, `current-buffer`, `defconst`, `defvar`, `delete-all-overlays`, `delete-region`, `delq`, `downcase`, `encode-coding-string`, `encode-time`, `eobp`, `eq`, `eql`, `equal`, `erase-buffer`, `error-message-string`, `eval`, `expand-file-name`, `fboundp`, `file-attributes`, `file-directory-p`, `file-name-absolute-p`, `file-name-concat`, `file-name-directory`, `file-readable-p`, `format`, `format-message`, `format-time-string`, `forward-line`, `fset`, `func-arity`, `funcall`, `functionp`, `generate-new-buffer-name`, `get`, `get-buffer`, `get-buffer-create`, `get-text-property`, `gethash`, `goto-char`, `hash-table-count`, `identity`, `if`, `insert`, `insert-file-contents`, `integerp`, `interactive`, `intern`, `keywordp`, `kill-buffer`, `length`, `length=`, `length>`, `let`, `let*`, `line-beginning-position`, `line-number-at-pos`, `list`, `listp`, `logand`, `make-hash-table`, `make-list`, `make-process`, `mapcan`, `mapcar`, `mapconcat`, `maphash`, `match-beginning`, `match-end`, `max`, `member`, `memq`, `min`, `next-single-property-change`, `nreverse`, `nth`, `null`, `number-to-string`, `numberp`, `or`, `plist-get`, `plist-member`, `plist-put`, `point`, `point-max`, `point-min`, `process-send-eof`, `prog1`, `progn`, `proper-list-p`, `propertize`, `provide`, `puthash`, `re-search-forward`, `read-from-string`, `regexp-quote`, `remhash`, `replace-match`, `require`, `save-excursion`, `save-restriction`, `search-forward`, `secure-hash`, `set-buffer-modified-p`, `set-default`, `set-marker`, `set-syntax-table`, `setcdr`, `setq`, `signal`, `skip-chars-backward`, `sort`, `string-match`, `string-search`, `string-to-number`, `stringp`, `substring`, `substring-no-properties`, `symbol-function`, `symbol-name`, `symbol-value`, `symbolp`, `syntax-table`, `throw`, `time-add`, `treesit-parser-list`, `unwind-protect`, `upcase`, `vconcat`, `vector`, `vectorp`, `while`, `widen`, `write-region` | `buffer-file-coding-system`, `buffer-file-name`, `case-fold-search`, `coding-system-for-read`, `coding-system-for-write`, `emacs-version`, `float-output-format`, `inhibit-message`, `inhibit-modification-hooks`, `inhibit-read-only`, `load-file-name`, `major-mode`, `user-full-name` |
| byte-run | 4 | `defsubst`, `defun`, `eval-and-compile`, `eval-when-compile` |  |
| custom | 3 | `custom-initialize-default`, `defcustom`, `defgroup` |  |
| eieio | 1 | `make-instance` |  |
| env | 1 | `substitute-env-in-file-name` |  |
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
| org-element-ast | 11 | `org-element-adopt`, `org-element-contents`, `org-element-copy`, `org-element-lineage`, `org-element-lineage-map`, `org-element-parent`, `org-element-property`, `org-element-put-property`, `org-element-set-contents`, `org-element-type`, `org-element-type-p` |  |
| org-macs | 5 | `org-combine-plists`, `org-parse-time-string`, `org-remove-indentation`, `org-strip-quotes`, `org-trim` |  |
| org-src | 4 | `org-src-coderef-regexp`, `org-src-get-lang-mode`, `org-src-preserve-indentation-p` | `org-coderef-label-format` |
| ox | 44 | `org-export--remove-uninterpreted-data`, `org-export-activate-smart-quotes`, `org-export-backend-options`, `org-export-collect-footnote-definitions`, `org-export-collect-headlines`, `org-export-collect-listings`, `org-export-collect-tables`, `org-export-custom-protocol-maybe`, `org-export-data`, `org-export-define-backend`, `org-export-file-relative-name-maybe`, `org-export-file-uri`, `org-export-get-all-transcoders`, `org-export-get-alt-title`, `org-export-get-backend`, `org-export-get-caption`, `org-export-get-footnote-number`, `org-export-get-headline-number`, `org-export-get-next-element`, `org-export-get-parent-table`, `org-export-get-previous-element`, `org-export-get-relative-level`, `org-export-get-tags`, `org-export-inline-image-p`, `org-export-low-level-p`, `org-export-numbered-headline-p`, `org-export-output-file-name`, `org-export-read-attribute`, `org-export-replace-region-by`, `org-export-resolve-fuzzy-link`, `org-export-resolve-link`, `org-export-resolve-radio-link`, `org-export-table-cell-ends-colgroup-p`, `org-export-table-has-header-p`, `org-export-table-has-special-column-p`, `org-export-table-row-ends-rowgroup-p`, `org-export-table-row-group`, `org-export-table-row-is-special-p`, `org-export-table-row-starts-rowgroup-p`, `org-export-to-buffer`, `org-export-to-file`, `org-export-toc-entry-backend`, `org-export-transcoder` | `org-export-coding-system` |
| pcase | 5 | `pcase`, `pcase-dolist`, `pcase-lambda`, `pcase-let`, `pcase-let*` |  |
| regexp-opt | 1 | `regexp-opt` |  |
| rx | 2 | `rx`, `rx-let` |  |
| seq | 6 | `seq-difference`, `seq-every-p`, `seq-filter`, `seq-mapn`, `seq-remove`, `seq-some` |  |
| sgml-mode | 1 | `html-mode` |  |
| simple | 4 | `buffer-disable-undo`, `decoded-time-hour`, `special-mode`, `string-empty-p` |  |
| subr | 55 | `alist-get`, `always`, `and-let*`, `booleanp`, `caar`, `caddr`, `cadr`, `cdar`, `cddr`, `declare`, `define-error`, `delay-mode-hooks`, `delete-dups`, `derived-mode-p`, `dolist`, `error`, `fixnump`, `generate-new-buffer`, `if-let*`, `ignore`, `ignore-errors`, `lambda`, `last`, `match-string`, `match-string-no-properties`, `not`, `plistp`, `pop`, `push`, `remq`, `replace-regexp-in-string`, `save-match-data`, `setq-local`, `split-string`, `static-when`, `string-equal-ignore-case`, `string-match-p`, `string-or-null-p`, `string-prefix-p`, `string-replace`, `string-suffix-p`, `string-trim`, `string<`, `string=`, `unless`, `user-error`, `when`, `when-let*`, `wholenump`, `with-current-buffer`, `with-memoization`, `with-temp-buffer`, `xor`, `zerop` | `minor-mode-list` |
| subr-x | 4 | `hash-table-empty-p`, `string-blank-p`, `string-join`, `string-remove-prefix` |  |
| table | 1 | `table-generate-source` |  |
| tabulated-list | 6 | `tabulated-list-init-header`, `tabulated-list-mode`, `tabulated-list-print` | `tabulated-list-entries`, `tabulated-list-format`, `tabulated-list-sort-key` |
| time-date | 1 | `date-days-in-month` |  |
| treesit | 1 |  | `treesit-auto-install-grammar` |
| tty-colors | 2 | `tty-color-canonicalize`, `tty-color-standard-values` |  |
| url-util | 3 | `url-encode-url`, `url-hexify-string` | `url-path-allowed-chars` |
| warnings | 2 | `display-warning` | `warning-minimum-level` |
| wid-edit | 3 | `widget-apply`, `widget-get`, `widget-value` |  |
| window | 2 | `pop-to-buffer`, `switch-to-buffer-other-window` |  |
| xml | 1 | `xml-substitute-special` |  |

## Other references

- `custom-group` — `org-export`
- `face` — `css-property`, `css-selector`, `error`, `font-lock-builtin-face`, `font-lock-comment-delimiter-face`, `font-lock-comment-face`, `font-lock-constant-face`, `font-lock-doc-face`, `font-lock-doc-markup-face`, `font-lock-function-name-face`, `font-lock-keyword-face`, `font-lock-negation-char-face`, `font-lock-number-face`, `font-lock-operator-face`, `font-lock-preprocessor-face`, `font-lock-regexp-grouping-backslash`, `font-lock-regexp-grouping-construct`, `font-lock-string-face`, `font-lock-type-face`, `font-lock-variable-name-face`, `font-lock-warning-face`, `shadow`, `success`, `warning`
- `mode-default` — `js-json-mode`
- `condition` — `error`, `file-error`, `invalid-regexp`, `jsonrpc-error`, `org-link-broken`
- `class` — `jsonrpc-process-connection`

## Declaration attributes

- `ftype` — 358
- `important-return-value` — 329
- `pure` — 63
- `side-effect-free` — 5

<!-- END GENERATED -->
