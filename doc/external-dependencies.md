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
test explicitly requiring HTML was [the HTML5 element list comparison](../ox-w3ctr-tests.el#L3315).
Excluding that comparison, both source and compiled runs passed 411 tests
with one expected skip and neither backend loaded. The complete suite
passed 412 tests with the same skip. The only direct call whose load state
changed between profiles was `table-generate-source`, available through
autoload in the isolated process.

The navbar uses Org's internal `org-export--remove-uninterpreted-data`
to apply the same export switches to Lisp input as to parsed keywords.
When updating Org, check `org-w3ctr-navbar-default-format-function-org-text`,
[how TOC rendering switches INFO slots](../ox-w3ctr.el#L4320) and
[how image expansion invokes the link parser](../ox-w3ctr.el#L2477).
The inventory describes the tested build and does not establish a minimum version.

<!-- BEGIN GENERATED -->
The source uses **367 functions, macros and special forms** and **30 variables**.
Of these, **83** belong to Org.

Explicit requires are `inline`, `jsonrpc`, `ox`, `pcase`, `seq`, `subr-x`, `time-date`, `url-util`, `xml`.

Functions still autoloaded with default backends disabled are `html-mode`, `table-generate-source`.

## Org interfaces

Counts include function values and availability checks. Line numbers link to the first occurrence.

| Library | Symbol | Kind | Uses | Line |
|---|---|---|---:|---:|
| `ob-core` | `org-babel-parse-header-arguments` | function | 2 | [2377](../ox-w3ctr.el#L2377) |
| `org-src` | `org-coderef-label-format` | variable | 1 | [6459](../ox-w3ctr.el#L6459) |
| `org-macs` | `org-combine-plists` | function | 1 | [9714](../ox-w3ctr.el#L9714) |
| `org-compat` | `org-count-lines` | function | 1 | [6636](../ox-w3ctr.el#L6636) |
| `org` | `org-display-custom-times` | variable | 1 | [7410](../ox-w3ctr.el#L7410) |
| `org` | `org-done-keywords` | variable | 2 | [7993](../ox-w3ctr.el#L7993) |
| `org-element-ast` | `org-element-adopt` | function | 1 | [2500](../ox-w3ctr.el#L2500) |
| `org-element` | `org-element-all-objects` | variable | 1 | [9524](../ox-w3ctr.el#L9524) |
| `org-element-ast` | `org-element-contents` | function | 12 | [2461](../ox-w3ctr.el#L2461) |
| `org-element-ast` | `org-element-copy` | function | 3 | [7523](../ox-w3ctr.el#L7523) |
| `org-element` | `org-element-interpret-data` | function | 5 | [2208](../ox-w3ctr.el#L2208) |
| `org-element-ast` | `org-element-lineage` | function | 5 | [4271](../ox-w3ctr.el#L4271) |
| `org-element` | `org-element-link-parser` | function | 1 | [2477](../ox-w3ctr.el#L2477) |
| `org-element` | `org-element-map` | function | 10 | [2491](../ox-w3ctr.el#L2491) |
| `org-element` | `org-element-normalize-string` | function | 12 | [2645](../ox-w3ctr.el#L2645) |
| `org-element-ast` | `org-element-parent` | function | 7 | [2202](../ox-w3ctr.el#L2202) |
| `org-element` | `org-element-parse-secondary-string` | function | 2 | [9349](../ox-w3ctr.el#L9349) |
| `org-element-ast` | `org-element-property` | function | 148 | [2073](../ox-w3ctr.el#L2073) |
| `org-element-ast` | `org-element-put-property` | function | 2 | [7524](../ox-w3ctr.el#L7524) |
| `org-element` | `org-element-restriction` | function | 2 | [9350](../ox-w3ctr.el#L9350) |
| `org-element-ast` | `org-element-set-contents` | function | 1 | [2500](../ox-w3ctr.el#L2500) |
| `org-element` | `org-element-timestamp-interpreter` | function | 1 | [7510](../ox-w3ctr.el#L7510) |
| `org-element-ast` | `org-element-type` | function | 10 | [2194](../ox-w3ctr.el#L2194) |
| `org-element-ast` | `org-element-type-p` | function | 17 | [2272](../ox-w3ctr.el#L2272) |
| `ox` | `org-export--remove-uninterpreted-data` | function | 1 | [9556](../ox-w3ctr.el#L9556) |
| `ox` | `org-export-activate-smart-quotes` | function | 1 | [7076](../ox-w3ctr.el#L7076) |
| `ox` | `org-export-backend-options` | function | 1 | [6709](../ox-w3ctr.el#L6709) |
| `ox` | `org-export-coding-system` | variable | 1 | [9706](../ox-w3ctr.el#L9706) |
| `ox` | `org-export-collect-footnote-definitions` | function | 1 | [3072](../ox-w3ctr.el#L3072) |
| `ox` | `org-export-collect-headlines` | function | 2 | [3895](../ox-w3ctr.el#L3895) |
| `ox` | `org-export-collect-listings` | function | 2 | [3901](../ox-w3ctr.el#L3901) |
| `ox` | `org-export-collect-tables` | function | 2 | [3900](../ox-w3ctr.el#L3900) |
| `ox` | `org-export-custom-protocol-maybe` | function | 1 | [7921](../ox-w3ctr.el#L7921) |
| `ox` | `org-export-data` | function | 15 | [2743](../ox-w3ctr.el#L2743) |
| `ox` | `org-export-define-backend` | function | 1 | [129](../ox-w3ctr.el#L129) |
| `ox` | `org-export-file-relative-name-maybe` | function | 2 | [7708](../ox-w3ctr.el#L7708) |
| `ox` | `org-export-file-uri` | function | 1 | [7682](../ox-w3ctr.el#L7682) |
| `ox` | `org-export-get-all-transcoders` | function | 1 | [4314](../ox-w3ctr.el#L4314) |
| `ox` | `org-export-get-alt-title` | function | 1 | [9076](../ox-w3ctr.el#L9076) |
| `ox` | `org-export-get-backend` | function | 1 | [6710](../ox-w3ctr.el#L6710) |
| `ox` | `org-export-get-caption` | function | 10 | [2958](../ox-w3ctr.el#L2958) |
| `ox` | `org-export-get-footnote-number` | function | 1 | [3041](../ox-w3ctr.el#L3041) |
| `ox` | `org-export-get-headline-number` | function | 2 | [8330](../ox-w3ctr.el#L8330) |
| `ox` | `org-export-get-next-element` | function | 2 | [5098](../ox-w3ctr.el#L5098) |
| `ox` | `org-export-get-parent-table` | function | 3 | [3592](../ox-w3ctr.el#L3592) |
| `ox` | `org-export-get-previous-element` | function | 3 | [3035](../ox-w3ctr.el#L3035) |
| `ox` | `org-export-get-relative-level` | function | 2 | [4428](../ox-w3ctr.el#L4428) |
| `ox` | `org-export-get-tags` | function | 1 | [8156](../ox-w3ctr.el#L8156) |
| `ox` | `org-export-inline-image-p` | function | 4 | [2499](../ox-w3ctr.el#L2499) |
| `ox` | `org-export-low-level-p` | function | 1 | [8211](../ox-w3ctr.el#L8211) |
| `ox` | `org-export-numbered-headline-p` | function | 4 | [8248](../ox-w3ctr.el#L8248) |
| `ox` | `org-export-output-file-name` | function | 1 | [9704](../ox-w3ctr.el#L9704) |
| `ox` | `org-export-read-attribute` | function | 1 | [2082](../ox-w3ctr.el#L2082) |
| `ox` | `org-export-replace-region-by` | function | 1 | [9677](../ox-w3ctr.el#L9677) |
| `ox` | `org-export-resolve-fuzzy-link` | function | 1 | [7827](../ox-w3ctr.el#L7827) |
| `ox` | `org-export-resolve-link` | function | 1 | [3761](../ox-w3ctr.el#L3761) |
| `ox` | `org-export-resolve-radio-link` | function | 1 | [7738](../ox-w3ctr.el#L7738) |
| `ox` | `org-export-table-cell-ends-colgroup-p` | function | 1 | [3636](../ox-w3ctr.el#L3636) |
| `ox` | `org-export-table-has-header-p` | function | 2 | [3676](../ox-w3ctr.el#L3676) |
| `ox` | `org-export-table-has-special-column-p` | function | 1 | [3622](../ox-w3ctr.el#L3622) |
| `ox` | `org-export-table-row-ends-rowgroup-p` | function | 1 | [3695](../ox-w3ctr.el#L3695) |
| `ox` | `org-export-table-row-group` | function | 2 | [3677](../ox-w3ctr.el#L3677) |
| `ox` | `org-export-table-row-is-special-p` | function | 2 | [3580](../ox-w3ctr.el#L3580) |
| `ox` | `org-export-table-row-starts-rowgroup-p` | function | 1 | [3694](../ox-w3ctr.el#L3694) |
| `ox` | `org-export-to-buffer` | function | 1 | [9663](../ox-w3ctr.el#L9663) |
| `ox` | `org-export-to-file` | function | 1 | [9716](../ox-w3ctr.el#L9716) |
| `ox` | `org-export-toc-entry-backend` | function | 1 | [4306](../ox-w3ctr.el#L4306) |
| `ol` | `org-link-angle-re` | variable | 1 | [2488](../ox-w3ctr.el#L2488) |
| `ol` | `org-link-plain-re` | variable | 1 | [2488](../ox-w3ctr.el#L2488) |
| `ol` | `org-link-translation-function` | variable | 2 | [2470](../ox-w3ctr.el#L2470) |
| `org` | `org-open-file` | function | 1 | [205](../ox-w3ctr.el#L205) |
| `org-macs` | `org-parse-time-string` | function | 1 | [7522](../ox-w3ctr.el#L7522) |
| `org` | `org-priority-to-string` | function | 1 | [8038](../ox-w3ctr.el#L8038) |
| `org` | `org-priority-valid-value-p` | function | 1 | [8035](../ox-w3ctr.el#L8035) |
| `org-macs` | `org-remove-indentation` | function | 3 | [3952](../ox-w3ctr.el#L3952) |
| `org-src` | `org-src-coderef-regexp` | function | 1 | [6466](../ox-w3ctr.el#L6466) |
| `org-src` | `org-src-get-lang-mode` | function | 1 | [5855](../ox-w3ctr.el#L5855) |
| `org-src` | `org-src-preserve-indentation-p` | function | 1 | [6550](../ox-w3ctr.el#L6550) |
| `org-macs` | `org-strip-quotes` | function | 1 | [3761](../ox-w3ctr.el#L3761) |
| `org` | `org-time-stamp-format` | function | 1 | [7354](../ox-w3ctr.el#L7354) |
| `org` | `org-timestamp-custom-formats` | variable | 1 | [7413](../ox-w3ctr.el#L7413) |
| `org-macs` | `org-trim` | function | 1 | [3659](../ox-w3ctr.el#L3659) |
| `org` | `org-version` | function | 2 | [1513](../ox-w3ctr.el#L1513) |

## All external functions and variables

The function column includes macros, special forms and callbacks. Emacs reports no Lisp file for many built-ins.

| Library | Count | Functions | Variables |
|---|---:|---|---|
| No Lisp file | 187 | `%`, `*`, `+`, `-`, `/`, `1+`, `1-`, `<`, `<=`, `=`, `>`, `>=`, `abs`, `and`, `append`, `apply`, `aref`, `aset`, `ash`, `assoc`, `assq`, `atom`, `base64-encode-string`, `boundp`, `buffer-base-buffer`, `buffer-file-name`, `buffer-live-p`, `buffer-string`, `buffer-substring`, `buffer-substring-no-properties`, `car`, `car-safe`, `catch`, `cdr`, `cdr-safe`, `char-before`, `concat`, `cond`, `condition-case`, `cons`, `consp`, `copy-marker`, `copy-sequence`, `current-buffer`, `defconst`, `defvar`, `delete-all-overlays`, `delete-region`, `delq`, `downcase`, `encode-coding-string`, `encode-time`, `eobp`, `eq`, `eql`, `equal`, `erase-buffer`, `error-message-string`, `eval`, `expand-file-name`, `fboundp`, `file-attributes`, `file-directory-p`, `file-name-absolute-p`, `file-name-concat`, `file-name-directory`, `file-readable-p`, `file-regular-p`, `format`, `format-message`, `format-time-string`, `forward-line`, `fset`, `func-arity`, `funcall`, `functionp`, `get`, `get-buffer`, `get-buffer-create`, `get-text-property`, `gethash`, `goto-char`, `hash-table-count`, `identity`, `if`, `insert`, `insert-file-contents`, `integerp`, `interactive`, `intern`, `keywordp`, `kill-buffer`, `length`, `length=`, `length>`, `let`, `let*`, `line-beginning-position`, `line-number-at-pos`, `list`, `listp`, `make-hash-table`, `make-list`, `make-process`, `mapcan`, `mapcar`, `mapconcat`, `maphash`, `match-beginning`, `match-end`, `max`, `member`, `memq`, `min`, `next-single-property-change`, `nreverse`, `nth`, `null`, `number-to-string`, `numberp`, `or`, `plist-get`, `plist-member`, `plist-put`, `point`, `point-max`, `point-min`, `prog1`, `progn`, `proper-list-p`, `propertize`, `provide`, `puthash`, `re-search-forward`, `read-from-string`, `regexp-quote`, `remhash`, `replace-match`, `require`, `save-excursion`, `save-restriction`, `search-forward`, `secure-hash`, `set-buffer-modified-p`, `set-default`, `set-marker`, `set-syntax-table`, `setcdr`, `setq`, `signal`, `skip-chars-backward`, `sort`, `string-match`, `string-search`, `string-to-number`, `stringp`, `substring`, `substring-no-properties`, `symbol-function`, `symbol-name`, `symbol-value`, `symbolp`, `syntax-table`, `throw`, `time-add`, `treesit-parser-list`, `unwind-protect`, `upcase`, `vconcat`, `vector`, `vectorp`, `while`, `widen`, `write-region` | `buffer-file-coding-system`, `buffer-file-name`, `case-fold-search`, `coding-system-for-read`, `coding-system-for-write`, `default-directory`, `emacs-version`, `float-output-format`, `inhibit-message`, `inhibit-read-only`, `load-file-name`, `major-mode`, `user-full-name` |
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
