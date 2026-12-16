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
test explicitly requiring HTML was [the HTML5 element list comparison](../ox-w3ctr-tests.el#L3246).
Excluding that comparison, both source and compiled runs passed 411 tests
with one expected skip and neither backend loaded. The complete suite
passed 412 tests with the same skip. The only direct call whose load state
changed between profiles was `table-generate-source`, available through
autoload in the isolated process.

The navbar uses Org's internal `org-export--remove-uninterpreted-data`
to apply the same export switches to Lisp input as to parsed keywords.
When updating Org, check `org-w3ctr-navbar-default-format-function-org-text`,
[how TOC rendering switches INFO slots](../ox-w3ctr.el#L4410) and
[how image expansion invokes the link parser](../ox-w3ctr.el#L2630).
The inventory describes the tested build and does not establish a minimum version.

<!-- BEGIN GENERATED -->
The source uses **374 functions, macros and special forms** and **30 variables**.
Of these, **85** belong to Org.

Explicit requires are `inline`, `jsonrpc`, `ox`, `pcase`, `seq`, `subr-x`, `time-date`, `url-util`, `xml`.

Functions still autoloaded with default backends disabled are `html-mode`, `table-generate-source`.

## Org interfaces

Counts include function values and availability checks. Line numbers link to the first occurrence.

| Library | Symbol | Kind | Uses | Line |
|---|---|---|---:|---:|
| `ob-core` | `org-babel-parse-header-arguments` | function | 2 | [2529](../ox-w3ctr.el#L2529) |
| `org-src` | `org-coderef-label-format` | variable | 1 | [6546](../ox-w3ctr.el#L6546) |
| `org-macs` | `org-combine-plists` | function | 1 | [9910](../ox-w3ctr.el#L9910) |
| `org-compat` | `org-count-lines` | function | 1 | [6724](../ox-w3ctr.el#L6724) |
| `org` | `org-display-custom-times` | variable | 1 | [7498](../ox-w3ctr.el#L7498) |
| `org` | `org-done-keywords` | variable | 2 | [8076](../ox-w3ctr.el#L8076) |
| `org-element-ast` | `org-element-adopt` | function | 1 | [2661](../ox-w3ctr.el#L2661) |
| `org-element` | `org-element-all-objects` | variable | 1 | [8916](../ox-w3ctr.el#L8916) |
| `org-element-ast` | `org-element-contents` | function | 13 | [2614](../ox-w3ctr.el#L2614) |
| `org-element-ast` | `org-element-copy` | function | 3 | [7611](../ox-w3ctr.el#L7611) |
| `org-element` | `org-element-interpret-data` | function | 6 | [2350](../ox-w3ctr.el#L2350) |
| `org-element-ast` | `org-element-lineage` | function | 5 | [4361](../ox-w3ctr.el#L4361) |
| `org-element-ast` | `org-element-lineage-map` | function | 1 | [3169](../ox-w3ctr.el#L3169) |
| `org-element` | `org-element-link-parser` | function | 1 | [2630](../ox-w3ctr.el#L2630) |
| `org-element` | `org-element-map` | function | 10 | [2646](../ox-w3ctr.el#L2646) |
| `org-element` | `org-element-normalize-string` | function | 12 | [2810](../ox-w3ctr.el#L2810) |
| `org-element-ast` | `org-element-parent` | function | 7 | [2344](../ox-w3ctr.el#L2344) |
| `org-element` | `org-element-parse-secondary-string` | function | 2 | [8947](../ox-w3ctr.el#L8947) |
| `org-element-ast` | `org-element-property` | function | 152 | [2214](../ox-w3ctr.el#L2214) |
| `org-element-ast` | `org-element-put-property` | function | 3 | [2657](../ox-w3ctr.el#L2657) |
| `org-element` | `org-element-restriction` | function | 2 | [8948](../ox-w3ctr.el#L8948) |
| `org-element-ast` | `org-element-set-contents` | function | 1 | [2661](../ox-w3ctr.el#L2661) |
| `org-element` | `org-element-timestamp-interpreter` | function | 1 | [7598](../ox-w3ctr.el#L7598) |
| `org-element-ast` | `org-element-type` | function | 10 | [2336](../ox-w3ctr.el#L2336) |
| `org-element-ast` | `org-element-type-p` | function | 19 | [2418](../ox-w3ctr.el#L2418) |
| `ox` | `org-export--remove-uninterpreted-data` | function | 1 | [8950](../ox-w3ctr.el#L8950) |
| `ox` | `org-export-activate-smart-quotes` | function | 1 | [7164](../ox-w3ctr.el#L7164) |
| `ox` | `org-export-backend-options` | function | 1 | [6797](../ox-w3ctr.el#L6797) |
| `ox` | `org-export-coding-system` | variable | 1 | [9902](../ox-w3ctr.el#L9902) |
| `ox` | `org-export-collect-footnote-definitions` | function | 1 | [3158](../ox-w3ctr.el#L3158) |
| `ox` | `org-export-collect-headlines` | function | 2 | [3974](../ox-w3ctr.el#L3974) |
| `ox` | `org-export-collect-listings` | function | 2 | [3981](../ox-w3ctr.el#L3981) |
| `ox` | `org-export-collect-tables` | function | 2 | [3980](../ox-w3ctr.el#L3980) |
| `ox` | `org-export-custom-protocol-maybe` | function | 1 | [8004](../ox-w3ctr.el#L8004) |
| `ox` | `org-export-data` | function | 15 | [3045](../ox-w3ctr.el#L3045) |
| `ox` | `org-export-define-backend` | function | 1 | [132](../ox-w3ctr.el#L132) |
| `ox` | `org-export-file-relative-name-maybe` | function | 2 | [7800](../ox-w3ctr.el#L7800) |
| `ox` | `org-export-file-uri` | function | 1 | [7774](../ox-w3ctr.el#L7774) |
| `ox` | `org-export-get-all-transcoders` | function | 1 | [4404](../ox-w3ctr.el#L4404) |
| `ox` | `org-export-get-alt-title` | function | 1 | [9284](../ox-w3ctr.el#L9284) |
| `ox` | `org-export-get-backend` | function | 1 | [6798](../ox-w3ctr.el#L6798) |
| `ox` | `org-export-get-caption` | function | 10 | [3044](../ox-w3ctr.el#L3044) |
| `ox` | `org-export-get-footnote-number` | function | 1 | [3127](../ox-w3ctr.el#L3127) |
| `ox` | `org-export-get-headline-number` | function | 2 | [8413](../ox-w3ctr.el#L8413) |
| `ox` | `org-export-get-next-element` | function | 2 | [5189](../ox-w3ctr.el#L5189) |
| `ox` | `org-export-get-parent-table` | function | 3 | [3679](../ox-w3ctr.el#L3679) |
| `ox` | `org-export-get-previous-element` | function | 3 | [3121](../ox-w3ctr.el#L3121) |
| `ox` | `org-export-get-relative-level` | function | 2 | [4519](../ox-w3ctr.el#L4519) |
| `ox` | `org-export-get-tags` | function | 1 | [8239](../ox-w3ctr.el#L8239) |
| `ox` | `org-export-inline-image-p` | function | 4 | [2660](../ox-w3ctr.el#L2660) |
| `ox` | `org-export-low-level-p` | function | 1 | [8294](../ox-w3ctr.el#L8294) |
| `ox` | `org-export-numbered-headline-p` | function | 4 | [8331](../ox-w3ctr.el#L8331) |
| `ox` | `org-export-output-file-name` | function | 1 | [9900](../ox-w3ctr.el#L9900) |
| `ox` | `org-export-read-attribute` | function | 1 | [2223](../ox-w3ctr.el#L2223) |
| `ox` | `org-export-replace-region-by` | function | 1 | [9873](../ox-w3ctr.el#L9873) |
| `ox` | `org-export-resolve-fuzzy-link` | function | 1 | [7911](../ox-w3ctr.el#L7911) |
| `ox` | `org-export-resolve-link` | function | 1 | [3848](../ox-w3ctr.el#L3848) |
| `ox` | `org-export-resolve-radio-link` | function | 1 | [7830](../ox-w3ctr.el#L7830) |
| `ox` | `org-export-table-cell-ends-colgroup-p` | function | 1 | [3723](../ox-w3ctr.el#L3723) |
| `ox` | `org-export-table-has-header-p` | function | 2 | [3763](../ox-w3ctr.el#L3763) |
| `ox` | `org-export-table-has-special-column-p` | function | 1 | [3709](../ox-w3ctr.el#L3709) |
| `ox` | `org-export-table-row-ends-rowgroup-p` | function | 1 | [3782](../ox-w3ctr.el#L3782) |
| `ox` | `org-export-table-row-group` | function | 2 | [3764](../ox-w3ctr.el#L3764) |
| `ox` | `org-export-table-row-is-special-p` | function | 2 | [3667](../ox-w3ctr.el#L3667) |
| `ox` | `org-export-table-row-starts-rowgroup-p` | function | 1 | [3781](../ox-w3ctr.el#L3781) |
| `ox` | `org-export-to-buffer` | function | 1 | [9859](../ox-w3ctr.el#L9859) |
| `ox` | `org-export-to-file` | function | 1 | [9912](../ox-w3ctr.el#L9912) |
| `ox` | `org-export-toc-entry-backend` | function | 1 | [4396](../ox-w3ctr.el#L4396) |
| `ox` | `org-export-transcoder` | function | 1 | [7847](../ox-w3ctr.el#L7847) |
| `ol` | `org-link-angle-re` | variable | 1 | [2643](../ox-w3ctr.el#L2643) |
| `ol` | `org-link-plain-re` | variable | 1 | [2643](../ox-w3ctr.el#L2643) |
| `ol` | `org-link-translation-function` | variable | 2 | [2623](../ox-w3ctr.el#L2623) |
| `org` | `org-open-file` | function | 1 | [208](../ox-w3ctr.el#L208) |
| `org-macs` | `org-parse-time-string` | function | 1 | [7610](../ox-w3ctr.el#L7610) |
| `org` | `org-priority-to-string` | function | 1 | [8121](../ox-w3ctr.el#L8121) |
| `org` | `org-priority-valid-value-p` | function | 1 | [8118](../ox-w3ctr.el#L8118) |
| `org-macs` | `org-remove-indentation` | function | 3 | [4032](../ox-w3ctr.el#L4032) |
| `org-src` | `org-src-coderef-regexp` | function | 1 | [6553](../ox-w3ctr.el#L6553) |
| `org-src` | `org-src-get-lang-mode` | function | 1 | [5945](../ox-w3ctr.el#L5945) |
| `org-src` | `org-src-preserve-indentation-p` | function | 1 | [6637](../ox-w3ctr.el#L6637) |
| `org-macs` | `org-strip-quotes` | function | 1 | [3848](../ox-w3ctr.el#L3848) |
| `org` | `org-time-stamp-format` | function | 1 | [7442](../ox-w3ctr.el#L7442) |
| `org` | `org-timestamp-custom-formats` | variable | 1 | [7501](../ox-w3ctr.el#L7501) |
| `org-macs` | `org-trim` | function | 1 | [3746](../ox-w3ctr.el#L3746) |
| `org` | `org-version` | function | 2 | [1613](../ox-w3ctr.el#L1613) |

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
