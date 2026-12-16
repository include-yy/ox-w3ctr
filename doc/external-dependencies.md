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
test explicitly requiring HTML was [the HTML5 element list comparison](../ox-w3ctr-tests.el#L3194).
Excluding that comparison, both source and compiled runs passed 411 tests
with one expected skip and neither backend loaded. The complete suite
passed 412 tests with the same skip. The only direct call whose load state
changed between profiles was `table-generate-source`, available through
autoload in the isolated process.

The navbar uses Org's internal `org-export--remove-uninterpreted-data`
to apply the same export switches to Lisp input as to parsed keywords.
When updating Org, check `org-w3ctr-navbar-default-format-function-org-text`,
[how TOC rendering switches INFO slots](../ox-w3ctr.el#L4397) and
[how image expansion invokes the link parser](../ox-w3ctr.el#L2624).
The inventory describes the tested build and does not establish a minimum version.

<!-- BEGIN GENERATED -->
The source uses **373 functions, macros and special forms** and **29 variables**.
Of these, **85** belong to Org.

Explicit requires are `inline`, `jsonrpc`, `ox`, `pcase`, `seq`, `subr-x`, `time-date`, `url-util`, `xml`.

Functions still autoloaded with default backends disabled are `html-mode`, `table-generate-source`.

## Org interfaces

Counts include function values and availability checks. Line numbers link to the first occurrence.

| Library | Symbol | Kind | Uses | Line |
|---|---|---|---:|---:|
| `ob-core` | `org-babel-parse-header-arguments` | function | 2 | [2523](../ox-w3ctr.el#L2523) |
| `org-src` | `org-coderef-label-format` | variable | 1 | [6533](../ox-w3ctr.el#L6533) |
| `org-macs` | `org-combine-plists` | function | 1 | [9895](../ox-w3ctr.el#L9895) |
| `org-compat` | `org-count-lines` | function | 1 | [6711](../ox-w3ctr.el#L6711) |
| `org` | `org-display-custom-times` | variable | 1 | [7485](../ox-w3ctr.el#L7485) |
| `org` | `org-done-keywords` | variable | 2 | [8061](../ox-w3ctr.el#L8061) |
| `org-element-ast` | `org-element-adopt` | function | 1 | [2655](../ox-w3ctr.el#L2655) |
| `org-element` | `org-element-all-objects` | variable | 1 | [8901](../ox-w3ctr.el#L8901) |
| `org-element-ast` | `org-element-contents` | function | 13 | [2608](../ox-w3ctr.el#L2608) |
| `org-element-ast` | `org-element-copy` | function | 3 | [7598](../ox-w3ctr.el#L7598) |
| `org-element` | `org-element-interpret-data` | function | 6 | [2344](../ox-w3ctr.el#L2344) |
| `org-element-ast` | `org-element-lineage` | function | 5 | [4348](../ox-w3ctr.el#L4348) |
| `org-element-ast` | `org-element-lineage-map` | function | 1 | [3156](../ox-w3ctr.el#L3156) |
| `org-element` | `org-element-link-parser` | function | 1 | [2624](../ox-w3ctr.el#L2624) |
| `org-element` | `org-element-map` | function | 10 | [2640](../ox-w3ctr.el#L2640) |
| `org-element` | `org-element-normalize-string` | function | 12 | [2802](../ox-w3ctr.el#L2802) |
| `org-element-ast` | `org-element-parent` | function | 7 | [2338](../ox-w3ctr.el#L2338) |
| `org-element` | `org-element-parse-secondary-string` | function | 2 | [8932](../ox-w3ctr.el#L8932) |
| `org-element-ast` | `org-element-property` | function | 152 | [2208](../ox-w3ctr.el#L2208) |
| `org-element-ast` | `org-element-put-property` | function | 3 | [2651](../ox-w3ctr.el#L2651) |
| `org-element` | `org-element-restriction` | function | 2 | [8933](../ox-w3ctr.el#L8933) |
| `org-element-ast` | `org-element-set-contents` | function | 1 | [2655](../ox-w3ctr.el#L2655) |
| `org-element` | `org-element-timestamp-interpreter` | function | 1 | [7585](../ox-w3ctr.el#L7585) |
| `org-element-ast` | `org-element-type` | function | 10 | [2330](../ox-w3ctr.el#L2330) |
| `org-element-ast` | `org-element-type-p` | function | 19 | [2412](../ox-w3ctr.el#L2412) |
| `ox` | `org-export--remove-uninterpreted-data` | function | 1 | [8935](../ox-w3ctr.el#L8935) |
| `ox` | `org-export-activate-smart-quotes` | function | 1 | [7151](../ox-w3ctr.el#L7151) |
| `ox` | `org-export-backend-options` | function | 1 | [6784](../ox-w3ctr.el#L6784) |
| `ox` | `org-export-coding-system` | variable | 1 | [9887](../ox-w3ctr.el#L9887) |
| `ox` | `org-export-collect-footnote-definitions` | function | 1 | [3145](../ox-w3ctr.el#L3145) |
| `ox` | `org-export-collect-headlines` | function | 2 | [3961](../ox-w3ctr.el#L3961) |
| `ox` | `org-export-collect-listings` | function | 2 | [3968](../ox-w3ctr.el#L3968) |
| `ox` | `org-export-collect-tables` | function | 2 | [3967](../ox-w3ctr.el#L3967) |
| `ox` | `org-export-custom-protocol-maybe` | function | 1 | [7989](../ox-w3ctr.el#L7989) |
| `ox` | `org-export-data` | function | 15 | [3032](../ox-w3ctr.el#L3032) |
| `ox` | `org-export-define-backend` | function | 1 | [132](../ox-w3ctr.el#L132) |
| `ox` | `org-export-file-relative-name-maybe` | function | 2 | [7785](../ox-w3ctr.el#L7785) |
| `ox` | `org-export-file-uri` | function | 1 | [7759](../ox-w3ctr.el#L7759) |
| `ox` | `org-export-get-all-transcoders` | function | 1 | [4391](../ox-w3ctr.el#L4391) |
| `ox` | `org-export-get-alt-title` | function | 1 | [9269](../ox-w3ctr.el#L9269) |
| `ox` | `org-export-get-backend` | function | 1 | [6785](../ox-w3ctr.el#L6785) |
| `ox` | `org-export-get-caption` | function | 10 | [3031](../ox-w3ctr.el#L3031) |
| `ox` | `org-export-get-footnote-number` | function | 1 | [3114](../ox-w3ctr.el#L3114) |
| `ox` | `org-export-get-headline-number` | function | 2 | [8398](../ox-w3ctr.el#L8398) |
| `ox` | `org-export-get-next-element` | function | 2 | [5176](../ox-w3ctr.el#L5176) |
| `ox` | `org-export-get-parent-table` | function | 3 | [3666](../ox-w3ctr.el#L3666) |
| `ox` | `org-export-get-previous-element` | function | 3 | [3108](../ox-w3ctr.el#L3108) |
| `ox` | `org-export-get-relative-level` | function | 2 | [4506](../ox-w3ctr.el#L4506) |
| `ox` | `org-export-get-tags` | function | 1 | [8224](../ox-w3ctr.el#L8224) |
| `ox` | `org-export-inline-image-p` | function | 4 | [2654](../ox-w3ctr.el#L2654) |
| `ox` | `org-export-low-level-p` | function | 1 | [8279](../ox-w3ctr.el#L8279) |
| `ox` | `org-export-numbered-headline-p` | function | 4 | [8316](../ox-w3ctr.el#L8316) |
| `ox` | `org-export-output-file-name` | function | 1 | [9885](../ox-w3ctr.el#L9885) |
| `ox` | `org-export-read-attribute` | function | 1 | [2217](../ox-w3ctr.el#L2217) |
| `ox` | `org-export-replace-region-by` | function | 1 | [9858](../ox-w3ctr.el#L9858) |
| `ox` | `org-export-resolve-fuzzy-link` | function | 1 | [7896](../ox-w3ctr.el#L7896) |
| `ox` | `org-export-resolve-link` | function | 1 | [3835](../ox-w3ctr.el#L3835) |
| `ox` | `org-export-resolve-radio-link` | function | 1 | [7815](../ox-w3ctr.el#L7815) |
| `ox` | `org-export-table-cell-ends-colgroup-p` | function | 1 | [3710](../ox-w3ctr.el#L3710) |
| `ox` | `org-export-table-has-header-p` | function | 2 | [3750](../ox-w3ctr.el#L3750) |
| `ox` | `org-export-table-has-special-column-p` | function | 1 | [3696](../ox-w3ctr.el#L3696) |
| `ox` | `org-export-table-row-ends-rowgroup-p` | function | 1 | [3769](../ox-w3ctr.el#L3769) |
| `ox` | `org-export-table-row-group` | function | 2 | [3751](../ox-w3ctr.el#L3751) |
| `ox` | `org-export-table-row-is-special-p` | function | 2 | [3654](../ox-w3ctr.el#L3654) |
| `ox` | `org-export-table-row-starts-rowgroup-p` | function | 1 | [3768](../ox-w3ctr.el#L3768) |
| `ox` | `org-export-to-buffer` | function | 1 | [9844](../ox-w3ctr.el#L9844) |
| `ox` | `org-export-to-file` | function | 1 | [9897](../ox-w3ctr.el#L9897) |
| `ox` | `org-export-toc-entry-backend` | function | 1 | [4383](../ox-w3ctr.el#L4383) |
| `ox` | `org-export-transcoder` | function | 1 | [7832](../ox-w3ctr.el#L7832) |
| `ol` | `org-link-angle-re` | variable | 1 | [2637](../ox-w3ctr.el#L2637) |
| `ol` | `org-link-plain-re` | variable | 1 | [2637](../ox-w3ctr.el#L2637) |
| `ol` | `org-link-translation-function` | variable | 2 | [2617](../ox-w3ctr.el#L2617) |
| `org` | `org-open-file` | function | 1 | [208](../ox-w3ctr.el#L208) |
| `org-macs` | `org-parse-time-string` | function | 1 | [7597](../ox-w3ctr.el#L7597) |
| `org` | `org-priority-to-string` | function | 1 | [8106](../ox-w3ctr.el#L8106) |
| `org` | `org-priority-valid-value-p` | function | 1 | [8103](../ox-w3ctr.el#L8103) |
| `org-macs` | `org-remove-indentation` | function | 3 | [4019](../ox-w3ctr.el#L4019) |
| `org-src` | `org-src-coderef-regexp` | function | 1 | [6540](../ox-w3ctr.el#L6540) |
| `org-src` | `org-src-get-lang-mode` | function | 1 | [5932](../ox-w3ctr.el#L5932) |
| `org-src` | `org-src-preserve-indentation-p` | function | 1 | [6624](../ox-w3ctr.el#L6624) |
| `org-macs` | `org-strip-quotes` | function | 1 | [3835](../ox-w3ctr.el#L3835) |
| `org` | `org-time-stamp-format` | function | 1 | [7429](../ox-w3ctr.el#L7429) |
| `org` | `org-timestamp-custom-formats` | variable | 1 | [7488](../ox-w3ctr.el#L7488) |
| `org-macs` | `org-trim` | function | 1 | [3733](../ox-w3ctr.el#L3733) |
| `org` | `org-version` | function | 2 | [1607](../ox-w3ctr.el#L1607) |

## All external functions and variables

The function column includes macros, special forms and callbacks. Emacs reports no Lisp file for many built-ins.

| Library | Count | Functions | Variables |
|---|---:|---|---|
| No Lisp file | 188 | `%`, `*`, `+`, `-`, `/`, `1+`, `1-`, `<`, `<=`, `=`, `>`, `>=`, `abs`, `and`, `append`, `apply`, `aref`, `aset`, `ash`, `assoc`, `assq`, `atom`, `base64-encode-string`, `boundp`, `buffer-base-buffer`, `buffer-file-name`, `buffer-live-p`, `buffer-string`, `buffer-substring`, `buffer-substring-no-properties`, `car`, `car-safe`, `catch`, `cdr`, `cdr-safe`, `char-before`, `char-to-string`, `concat`, `cond`, `condition-case`, `cons`, `consp`, `copy-marker`, `copy-sequence`, `current-buffer`, `defconst`, `defvar`, `delete-all-overlays`, `delete-region`, `delq`, `downcase`, `encode-coding-string`, `encode-time`, `eobp`, `eq`, `eql`, `equal`, `erase-buffer`, `error-message-string`, `eval`, `expand-file-name`, `fboundp`, `file-attributes`, `file-directory-p`, `file-name-absolute-p`, `file-name-concat`, `file-name-directory`, `file-readable-p`, `format`, `format-message`, `format-time-string`, `forward-line`, `fset`, `func-arity`, `funcall`, `functionp`, `get`, `get-buffer`, `get-buffer-create`, `get-text-property`, `gethash`, `goto-char`, `hash-table-count`, `identity`, `if`, `insert`, `insert-file-contents`, `integerp`, `interactive`, `intern`, `keywordp`, `kill-buffer`, `length`, `length=`, `length>`, `let`, `let*`, `line-beginning-position`, `line-number-at-pos`, `list`, `listp`, `logand`, `make-hash-table`, `make-list`, `make-process`, `mapcan`, `mapcar`, `mapconcat`, `maphash`, `match-beginning`, `match-end`, `max`, `member`, `memq`, `min`, `next-single-property-change`, `nreverse`, `nth`, `null`, `number-to-string`, `numberp`, `or`, `plist-get`, `plist-member`, `plist-put`, `point`, `point-max`, `point-min`, `process-send-eof`, `prog1`, `progn`, `proper-list-p`, `propertize`, `provide`, `puthash`, `re-search-forward`, `read-from-string`, `regexp-quote`, `remhash`, `replace-match`, `require`, `save-excursion`, `save-restriction`, `search-forward`, `secure-hash`, `set-buffer-modified-p`, `set-default`, `set-marker`, `set-syntax-table`, `setcdr`, `setq`, `signal`, `skip-chars-backward`, `sort`, `string-match`, `string-search`, `string-to-number`, `stringp`, `substring`, `substring-no-properties`, `symbol-function`, `symbol-name`, `symbol-value`, `symbolp`, `syntax-table`, `throw`, `time-add`, `treesit-parser-list`, `unwind-protect`, `upcase`, `vconcat`, `vector`, `vectorp`, `while`, `widen`, `write-region` | `buffer-file-coding-system`, `buffer-file-name`, `case-fold-search`, `coding-system-for-read`, `coding-system-for-write`, `emacs-version`, `float-output-format`, `inhibit-message`, `inhibit-read-only`, `load-file-name`, `major-mode`, `user-full-name` |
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

- `ftype` — 352
- `important-return-value` — 324
- `pure` — 59
- `side-effect-free` — 5

<!-- END GENERATED -->
