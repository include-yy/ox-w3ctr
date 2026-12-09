# Communication Channel (`info`) Contract

Inventory and audit of every property in the Org export communication
channel (`info` plist) visible to `ox-w3ctr`.  Derived from `ox.el`,
`oc.el`, `ox-publish.el`, and `ox-w3ctr.el`.

All reads and writes inside `ox-w3ctr.el` go through `t--pget` /
`t--pput` (backed by the OINFO cache when `org-w3ctr-oinfo-enabled` is
non-nil).  `ox-w3ctr.el` asserts at load time that `plist-put` mutates a
non-empty plist in place so transcoders share `info` by identity.

## 1. `ox.el` Global Options (`org-export-options-alist`, 45 keys)

### 1.1 Read directly by `ox-w3ctr` (16 keys)

| Key | Keyword / Option | Overridden by `ox-w3ctr`? | Where used in `ox-w3ctr.el` |
|---|---|---|---|
| `:author` | `AUTHOR` | Yes (`space` behavior) | `<meta>` author, postamble |
| `:creator` | `CREATOR` | Yes (`t-creator-string`) | Postamble (`org-w3ctr-postamble-default-function`) |
| `:date` | `DATE` | No | Postamble (`org-w3ctr-postamble-default-function`) |
| `:language` | `LANGUAGE` | No | `<html lang="...">` |
| `:preserve-breaks` | `\n` | No | `org-w3ctr-plain-text` |
| `:time-stamp-file` | `timestamp` | No | `<head>` generated timestamp comment |
| `:title` | `TITLE` | No | `<title>`, document `<h1>` |
| `:with-author` | `author` | No | `<meta>` author, postamble |
| `:with-latex` | `tex` | Yes (`t-with-latex`) | LaTeX fragment / environment / math head |
| `:with-priority` | `pri` | No | Headline priority |
| `:with-smart-quotes` | `'` | No | `org-w3ctr-plain-text` |
| `:with-special-strings` | `-` | No | `org-w3ctr-plain-text` |
| `:with-tags` | `tags` | No | Headline tags |
| `:with-title` | `title` | No | Document `<h1>` |
| `:with-toc` | `toc` | No | Table of contents |
| `:with-todo-keywords` | `todo` | No | Headline TODO keyword |

### 1.2 Handled upstream by `ox.el` / `oc.el` (24 keys)

`ox-w3ctr` does not need to inspect these directly; `ox.el` or `oc.el`
applies them during pre-processing, tree pruning, or helper calls:

- **Tree pruning / pre-processing (`ox.el`)**:
  `:select-tags`, `:exclude-tags`, `:expand-links`,
  `:with-archived-trees`, `:with-clocks`, `:with-drawers`,
  `:with-emphasize`, `:with-entities`, `:with-fixed-width`,
  `:with-footnotes`, `:with-inlinetasks`, `:with-planning`,
  `:with-properties`, `:with-special-rows`, `:with-statistics-cookies`,
  `:with-sub-superscript`, `:with-tables`, `:with-tasks`,
  `:with-timestamps`
- **Read via `ox.el` helpers** (`org-export-numbered-headline-p`,
  `org-export-low-level-p`, `org-export-resolve-*`):
  `:headline-levels`, `:section-numbers`, `:with-broken-links`
- **Citations (`oc.el`)**:
  `:with-cite-processors`, `:cite-export`

### 1.3 Unread / ignored by `ox-w3ctr` (5 keys)

Neither handled upstream by `ox.el` nor read by `ox-w3ctr.el` (unless a
user's custom preamble/postamble hook reads them):

| Key | Keyword / Option | Current behavior in `ox-w3ctr` |
|---|---|---|
| `:with-date` | `date` | Ignored: postamble reads `:date` directly even when `date:nil` |
| `:with-creator` | `creator` | Ignored: postamble reads `:creator` directly (falls back to `"[Not Specified]"`) even when `creator:nil` |
| `:email` | `EMAIL` | Never emitted |
| `:with-email` | `email` | Never emitted |
| `:other-languages` | `OTHER_LANGUAGES` | Never emitted |

> Note (Tier 1A): Decide whether `:with-date` and `:with-creator` should
> be honored by `org-w3ctr-postamble-default-function` or documented as
> deliberate `ox-html` divergences.

## 2. `ox.el` / `oc.el` / `ox-publish` Framework Properties

### 2.1 Initialized by `org-export-as` and `org-export--annotate-info`

- **Export attributes** (`org-export--get-export-attributes`):
  - `:export-options` (read by `ox-w3ctr`)
  - `:back-end` (read & temporarily mutated by `ox-w3ctr` for sub-exports/TOC)
  - `:translate-alist` (read & temporarily mutated by `ox-w3ctr` for sub-exports/TOC)
  - `:exported-data` (read & temporarily mutated by `ox-w3ctr` for sub-exports/TOC)
- **Buffer attributes** (`org-export--get-buffer-attributes`):
  - `:input-buffer` (unused by `ox-w3ctr`)
  - `:input-file` (read by `ox-w3ctr`)
- **Tree properties** (`org-export--collect-tree-properties`):
  - `:parse-tree` (read by `ox-w3ctr`)
  - `:id-alist` (read by `ox-w3ctr`)
  - `:headline-offset`, `:headline-numbering` (consumed via `ox.el` helpers)
- **Export-time state & lazy caches (`ox.el`)**:
  `:ignore-list`, `:internal-references`, `:crossrefs`, `:filetags`,
  `:footnote-definition-cache`, `:id-local-cache`,
  `:resolve-fuzzy-link-cache`, `:smart-quote-cache`,
  `:table-cell-alignment-cache`, `:table-cell-width-cache`,
  `:table-header-cache`, `:table-row-group-cache`,
  `:table-row-number-cache`
- **Citations (`oc.el`)**: `:bibliography`, `:citations`
- **Filters (`org-export-filters-alist`)**: 40+ `:filter-*` slots;
  `ox-w3ctr` registers `:filter-parse-tree` (`t-image-link-filter`) and
  `:filter-final-output` (`t-final-function`).

### 2.2 Optional `ext-plist` inputs (`:base-directory`)

`ox-w3ctr` deliberately does not integrate with `ox-publish`.  It still
reads `:base-directory` (passing it to
`org-export-file-relative-name-maybe` for `file:` and cross-file `id:`
links), retained for external batch/site callers that supply it via
`ext-plist`; when nil, it is a no-op.

## 3. `ox-w3ctr` Back-End Options (`:options-alist`, 63 keys)

All 63 keys in `ox-w3ctr`'s `:options-alist` are actively read (60
directly via `t--pget`, plus `:html-fontify-on-error` and
`:html-fontify-unknown-language` via `t--fontify-policy`, and
`:html-logo-format-function` via `t--call-template-hook`); 0 dead
options.

- **Overridden / shared metadata (6 keys)**:
  `:author`, `:creator`, `:description`, `:keywords`, `:subtitle`,
  `:with-latex`
- **Back-end `:html-*` options (57 keys)**:
  See `:options-alist` in `ox-w3ctr.el`.

Known naming notes tracked in `TODO.md` (Tier 1A):

- `:html-latex-preamble` currently binds `#+LATEX:` (collides with
  `ox-latex` raw inline LaTeX).
- Property ↔ `defcustom` naming asymmetries: `:html-container` ↔
  `org-w3ctr-container-element` (`ox-html` legacy), `:html-license` ↔
  `org-w3ctr-public-license`.

## 4. `ox-w3ctr` Private Runtime Slots (13 keys)

Dynamically written into `info` via `t--pput` during export (not part of
`:options-alist`); all are per-export state or caches:

| Key | Role |
|---|---|
| `:html-client-fontify-langs` | Languages needing client-side fontify assets |
| `:html-coderef-cache` | Per-export coderef table cache |
| `:html-fontify-state` | Per-export fontify report and dedup state |
| `:html-footnote-definitions` | Collected footnote definitions |
| `:html-headline-id-tables` | Headline / target ID uniqueness tables |
| `:html-latex-cache` | Per-export server-side MathJax cache |
| `:html-math-count` | Counter of math fragments/environments |
| `:html-math-head` | Accumulated math `<head>` snippets |
| `:html-reference-cache` | Resolved cross-reference cache |
| `:html-sexp-id-owners` | Ownership map for generated IDs |
| `:html-special-block-registry-checked` | Guard flag for validating `org-w3ctr-special-block-alist` once per export |
| `:html-table-align-cache` | Per-export table column alignment cache |
| `:zeroth-section-output` | Captured zeroth section HTML (note: sole private slot without `:html-` prefix) |
