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
test explicitly requiring HTML was [the HTML5 element list comparison](../ox-w3ctr-tests.el#L3379).
Excluding that comparison, both source and compiled runs passed 411 tests
with one expected skip and neither backend loaded. The complete suite
passed 412 tests with the same skip. The only direct call whose load state
changed between profiles was `table-generate-source`, available through
autoload in the isolated process.

The navbar uses Org's internal `org-export--remove-uninterpreted-data`
to apply the same export switches to Lisp input as to parsed keywords.
When updating Org, check `org-w3ctr-navbar-default-format-function-org-text`,
[how TOC rendering switches INFO slots](../ox-w3ctr.el#L4442) and
[how image expansion invokes the link parser](../ox-w3ctr.el#L2662).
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
| `ob-core` | `org-babel-parse-header-arguments` | function | 2 | [2561](../ox-w3ctr.el#L2561) |
| `org-src` | `org-coderef-label-format` | variable | 1 | [6578](../ox-w3ctr.el#L6578) |
| `org-macs` | `org-combine-plists` | function | 1 | [9958](../ox-w3ctr.el#L9958) |
| `org-compat` | `org-count-lines` | function | 1 | [6756](../ox-w3ctr.el#L6756) |
| `org` | `org-display-custom-times` | variable | 1 | [7530](../ox-w3ctr.el#L7530) |
| `org` | `org-done-keywords` | variable | 2 | [8108](../ox-w3ctr.el#L8108) |
| `org-element-ast` | `org-element-adopt` | function | 1 | [2693](../ox-w3ctr.el#L2693) |
| `org-element` | `org-element-all-objects` | variable | 1 | [8948](../ox-w3ctr.el#L8948) |
| `org-element-ast` | `org-element-contents` | function | 13 | [2646](../ox-w3ctr.el#L2646) |
| `org-element-ast` | `org-element-copy` | function | 3 | [7643](../ox-w3ctr.el#L7643) |
| `org-element` | `org-element-interpret-data` | function | 6 | [2382](../ox-w3ctr.el#L2382) |
| `org-element-ast` | `org-element-lineage` | function | 5 | [4393](../ox-w3ctr.el#L4393) |
| `org-element-ast` | `org-element-lineage-map` | function | 1 | [3201](../ox-w3ctr.el#L3201) |
| `org-element` | `org-element-link-parser` | function | 1 | [2662](../ox-w3ctr.el#L2662) |
| `org-element` | `org-element-map` | function | 10 | [2678](../ox-w3ctr.el#L2678) |
| `org-element` | `org-element-normalize-string` | function | 12 | [2842](../ox-w3ctr.el#L2842) |
| `org-element-ast` | `org-element-parent` | function | 7 | [2376](../ox-w3ctr.el#L2376) |
| `org-element` | `org-element-parse-secondary-string` | function | 2 | [8979](../ox-w3ctr.el#L8979) |
| `org-element-ast` | `org-element-property` | function | 152 | [2246](../ox-w3ctr.el#L2246) |
| `org-element-ast` | `org-element-put-property` | function | 3 | [2689](../ox-w3ctr.el#L2689) |
| `org-element` | `org-element-restriction` | function | 2 | [8980](../ox-w3ctr.el#L8980) |
| `org-element-ast` | `org-element-set-contents` | function | 1 | [2693](../ox-w3ctr.el#L2693) |
| `org-element` | `org-element-timestamp-interpreter` | function | 1 | [7630](../ox-w3ctr.el#L7630) |
| `org-element-ast` | `org-element-type` | function | 10 | [2368](../ox-w3ctr.el#L2368) |
| `org-element-ast` | `org-element-type-p` | function | 19 | [2450](../ox-w3ctr.el#L2450) |
| `ox` | `org-export--remove-uninterpreted-data` | function | 1 | [8982](../ox-w3ctr.el#L8982) |
| `ox` | `org-export-activate-smart-quotes` | function | 1 | [7196](../ox-w3ctr.el#L7196) |
| `ox` | `org-export-backend-options` | function | 1 | [6829](../ox-w3ctr.el#L6829) |
| `ox` | `org-export-coding-system` | variable | 1 | [9950](../ox-w3ctr.el#L9950) |
| `ox` | `org-export-collect-footnote-definitions` | function | 1 | [3190](../ox-w3ctr.el#L3190) |
| `ox` | `org-export-collect-headlines` | function | 2 | [4006](../ox-w3ctr.el#L4006) |
| `ox` | `org-export-collect-listings` | function | 2 | [4013](../ox-w3ctr.el#L4013) |
| `ox` | `org-export-collect-tables` | function | 2 | [4012](../ox-w3ctr.el#L4012) |
| `ox` | `org-export-custom-protocol-maybe` | function | 1 | [8036](../ox-w3ctr.el#L8036) |
| `ox` | `org-export-data` | function | 15 | [3077](../ox-w3ctr.el#L3077) |
| `ox` | `org-export-define-backend` | function | 1 | [132](../ox-w3ctr.el#L132) |
| `ox` | `org-export-file-relative-name-maybe` | function | 2 | [7832](../ox-w3ctr.el#L7832) |
| `ox` | `org-export-file-uri` | function | 1 | [7806](../ox-w3ctr.el#L7806) |
| `ox` | `org-export-get-all-transcoders` | function | 1 | [4436](../ox-w3ctr.el#L4436) |
| `ox` | `org-export-get-alt-title` | function | 1 | [9316](../ox-w3ctr.el#L9316) |
| `ox` | `org-export-get-backend` | function | 1 | [6830](../ox-w3ctr.el#L6830) |
| `ox` | `org-export-get-caption` | function | 10 | [3076](../ox-w3ctr.el#L3076) |
| `ox` | `org-export-get-footnote-number` | function | 1 | [3159](../ox-w3ctr.el#L3159) |
| `ox` | `org-export-get-headline-number` | function | 2 | [8445](../ox-w3ctr.el#L8445) |
| `ox` | `org-export-get-next-element` | function | 2 | [5221](../ox-w3ctr.el#L5221) |
| `ox` | `org-export-get-parent-table` | function | 3 | [3711](../ox-w3ctr.el#L3711) |
| `ox` | `org-export-get-previous-element` | function | 3 | [3153](../ox-w3ctr.el#L3153) |
| `ox` | `org-export-get-relative-level` | function | 2 | [4551](../ox-w3ctr.el#L4551) |
| `ox` | `org-export-get-tags` | function | 1 | [8271](../ox-w3ctr.el#L8271) |
| `ox` | `org-export-inline-image-p` | function | 4 | [2692](../ox-w3ctr.el#L2692) |
| `ox` | `org-export-low-level-p` | function | 1 | [8326](../ox-w3ctr.el#L8326) |
| `ox` | `org-export-numbered-headline-p` | function | 4 | [8363](../ox-w3ctr.el#L8363) |
| `ox` | `org-export-output-file-name` | function | 1 | [9948](../ox-w3ctr.el#L9948) |
| `ox` | `org-export-read-attribute` | function | 1 | [2255](../ox-w3ctr.el#L2255) |
| `ox` | `org-export-replace-region-by` | function | 1 | [9921](../ox-w3ctr.el#L9921) |
| `ox` | `org-export-resolve-fuzzy-link` | function | 1 | [7943](../ox-w3ctr.el#L7943) |
| `ox` | `org-export-resolve-link` | function | 1 | [3880](../ox-w3ctr.el#L3880) |
| `ox` | `org-export-resolve-radio-link` | function | 1 | [7862](../ox-w3ctr.el#L7862) |
| `ox` | `org-export-table-cell-ends-colgroup-p` | function | 1 | [3755](../ox-w3ctr.el#L3755) |
| `ox` | `org-export-table-has-header-p` | function | 2 | [3795](../ox-w3ctr.el#L3795) |
| `ox` | `org-export-table-has-special-column-p` | function | 1 | [3741](../ox-w3ctr.el#L3741) |
| `ox` | `org-export-table-row-ends-rowgroup-p` | function | 1 | [3814](../ox-w3ctr.el#L3814) |
| `ox` | `org-export-table-row-group` | function | 2 | [3796](../ox-w3ctr.el#L3796) |
| `ox` | `org-export-table-row-is-special-p` | function | 2 | [3699](../ox-w3ctr.el#L3699) |
| `ox` | `org-export-table-row-starts-rowgroup-p` | function | 1 | [3813](../ox-w3ctr.el#L3813) |
| `ox` | `org-export-to-buffer` | function | 1 | [9907](../ox-w3ctr.el#L9907) |
| `ox` | `org-export-to-file` | function | 1 | [9960](../ox-w3ctr.el#L9960) |
| `ox` | `org-export-toc-entry-backend` | function | 1 | [4428](../ox-w3ctr.el#L4428) |
| `ox` | `org-export-transcoder` | function | 1 | [7879](../ox-w3ctr.el#L7879) |
| `ol` | `org-link-angle-re` | variable | 1 | [2675](../ox-w3ctr.el#L2675) |
| `ol` | `org-link-plain-re` | variable | 1 | [2675](../ox-w3ctr.el#L2675) |
| `ol` | `org-link-translation-function` | variable | 2 | [2655](../ox-w3ctr.el#L2655) |
| `org` | `org-open-file` | function | 1 | [208](../ox-w3ctr.el#L208) |
| `org-macs` | `org-parse-time-string` | function | 1 | [7642](../ox-w3ctr.el#L7642) |
| `org` | `org-priority-to-string` | function | 1 | [8153](../ox-w3ctr.el#L8153) |
| `org` | `org-priority-valid-value-p` | function | 1 | [8150](../ox-w3ctr.el#L8150) |
| `org-macs` | `org-remove-indentation` | function | 3 | [4064](../ox-w3ctr.el#L4064) |
| `org-src` | `org-src-coderef-regexp` | function | 1 | [6585](../ox-w3ctr.el#L6585) |
| `org-src` | `org-src-get-lang-mode` | function | 1 | [5977](../ox-w3ctr.el#L5977) |
| `org-src` | `org-src-preserve-indentation-p` | function | 1 | [6669](../ox-w3ctr.el#L6669) |
| `org-macs` | `org-strip-quotes` | function | 1 | [3880](../ox-w3ctr.el#L3880) |
| `org` | `org-time-stamp-format` | function | 1 | [7474](../ox-w3ctr.el#L7474) |
| `org` | `org-timestamp-custom-formats` | variable | 1 | [7533](../ox-w3ctr.el#L7533) |
| `org-macs` | `org-trim` | function | 1 | [3778](../ox-w3ctr.el#L3778) |
| `org` | `org-version` | function | 2 | [1644](../ox-w3ctr.el#L1644) |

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

- `ftype` — 354
- `important-return-value` — 325
- `pure` — 60
- `side-effect-free` — 5

<!-- END GENERATED -->
