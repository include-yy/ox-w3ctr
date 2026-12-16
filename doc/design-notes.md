# Design notes

Rationale and measured facts behind ox-w3ctr's design.  Read the relevant
section when working on that subsystem; not required reading at session
start.  The rules every session must follow live in `AGENTS.md`; the
backlog lives in `TODO.md`.

## Compile-time switches and conditionals

Four measured facts, learned while building `org-w3ctr-oinfo-enabled`:

- a top-level `defvar`/`defconst`/`defun` is *not* visible to compile-time
  evaluation later in the same file (it fails with a "void" error), so
  anything read at macro-expansion time has to be defined inside an
  `eval-and-compile`;
- `eval-and-compile` evaluates its body *and* emits it, so a plain
  `defconst` init is re-evaluated when the `.elc` loads; freeze such a
  value with `eval-when-compile` when compiled call sites depend on it;
- never put top-level definitions inside a conditional: the compiler
  hoists them and emits *both* branches, the later one winning (the
  symptom is a switch that reports one flavour while the other is built);
- inside a `define-inline`, a flag test must sit *outside* the
  `inline-quote`: inside it is a runtime branch, and the whole machinery
  is expanded into every call site.

## Validation and user filters

Org runs the back-end's filters before user filters at each stage.
The back-end checks the inputs it receives and can rely on those checks
in later stages. A user filter, callback or advice that changes a
validated value must preserve its contract. Code that calls a transcoder
directly must supply valid INFO.

For example, `org-w3ctr-options-filter` checks the entire inline image
rule list before parsing, even when inline images are disabled. The
parse-tree filter, link and paragraph transcoders, and logo formatter
then use the rules in INFO directly. A later options filter can replace
the list, and is responsible for validating its replacement. This keeps
image recognition free of repeated checks and per-export validation state.

Org expands macros and parses `HTML_LINK_NAVBAR` and `HTML_LOGO` before
options filters run. The back-end records the corresponding text in
`:html-navbar-source` and `:html-logo-source` when parsed objects exist.
The default formatters reuse those objects while the public option
still matches its source. This avoids translating a link twice. A user
filter can replace or clear `:html-link-navbar` or `:html-logo` without
also editing the parsed objects.

ID registration rejects duplicate owners immediately. URL fragment
ambiguity depends on the final set of IDs. For both full and body-only
exports, `org-w3ctr-final-function` walks the registered IDs once and
checks each encoded fragment against the literal IDs. This also covers
IDs introduced by the template. The check runs before user output
filters and does not inspect raw HTML. The filter releases cached INFO
references even if validation or indentation fails.

## Special block handlers and custom elements (special-block)

The design is explicit over implicit: every custom element or custom
handler must be registered in `org-w3ctr-special-block-alist`, a
`(NAME . PLIST)` alist.  The back-end does not guess by name pattern:

- With `:handler`: arbitrary HTML output for any non-empty `NAME` (no
  hyphen required, may override built-in types); cannot be combined with
  a non-blank `:template` or `:transform`.
- Without `:handler`, `org-w3ctr--special-block-custom` emits a custom
  element with optional `:transform` and `:template` (Declarative Shadow
  DOM). The back-end requires a lowercase ASCII letter first, at least
  one hyphen, and only lowercase ASCII letters, digits, dots, underscores
  and hyphens. It also rejects the eight reserved SVG and MathML names.
- Both kinds share on-demand `<head>` asset injection via
  `org-w3ctr-special-block-head-default-function` (`:css` and `:src`
  accept a URL string or list of URL strings; `:style` and `:script`
  accept inline strings).  Other keys are left to a custom head function.

The scan for used blocks (`org-w3ctr--special-block-used-elements`) runs
at template stage, takes INFO, and has no global state; `:noexport:`
subtrees are excluded.  The exclusion is pruning's doing:
`org-export--prune-tree` extracts `:noexport:` subtrees from the parse
tree before the scan runs.  The INFO argument the scan passes to
`org-element-map` is therefore unobservable (`:ignore-list` never holds
special blocks): dropping it survives every test -- an equivalent mutant,
kept annotated in the local mutation harness.

Asset selection follows special blocks in the exported Org tree, including
referenced footnote definitions.  For example, if an outer handler discards
its contents, a nested `#+begin_x-demo` still contributes its registered
assets to `<head>`.  If a handler generates `<x-demo>` directly, declare
the component's CSS and module URLs on the handler's own registry entry.

## Table column groups

Org's `/`-row (`<`/`>`/`<>`) only marks group boundaries; it cannot carry
attributes, because its cells must be exactly those markers or Org's own
colgroup detection (`org-export-table-cell-borders`) breaks.  ox-w3ctr
emits `<colgroup span="N">` and does **not** invent a per-group class
syntax.  To style a group, put a class on the table (`#+attr__: [foo]` or
`#+attr_html: :class foo`) and use a CSS positional selector, e.g.
`.foo colgroup:nth-of-type(2) { ... }`.  Only
`border`/`background`/`width`/`visibility` apply to `<colgroup>`;
`text-align` does not (alignment is emitted inline on the cells).
Per-column width would need `<col>`, which is deliberately dropped.

## Standalone image attributes

On a standalone image paragraph, `#+attr__` / `#+attr_html` attributes
split by ownership (`org-w3ctr--img-attr-names`): the 13 current WHATWG
`<img>` attributes (excluding `src`) and the 9 historical/obsolete
`<img>` attributes go to the `<img>`, while global attributes (`class`,
`id`, `style`, `data-*`, `aria-*`, etc.) stay on the `<figure>`.

- The link owns the image URL, so an explicit `:src` always signals
  `org-w3ctr-error` on a standalone image.
- An `<img>` with `usemap` or `controls` is interactive. When the back-end
  wraps that image in an anchor, it rejects the nesting. The inner image
  records the conflict for the outer link to check after protocol
  dispatch. A custom handler for either link can therefore supply its
  own output. An omitted attribute such as `(controls nil)` is harmless.
  Authors remain responsible for other attribute constraints.
- Without an explicit `:alt`, `org-w3ctr--format-image` emits `alt=""`
  (the decorative-image marker) for all images rather than leaking a
  file name or URI tail as `ox-html` does; an explicit `:alt` overrides
  it, and `:alt nil` omits `alt` (matching `ox-html`).
- Historical `<img>` attributes (`align`, `border`, `hspace`, `vspace`,
  `name`, `longdesc`, `lowsrc`, `datasrc`, `datafld`) are routed
  verbatim to `<img>` without error or rewriting.  HTML conformance of
  author-supplied attributes is the author's responsibility; the
  back-end does not claim that every exported document is a conforming
  subset of the current HTML standard.
- To style the inner `<img>` with CSS, assign an explicit `:id` (or
  `:class`) on the `<figure>` and target `#fig-id img` in a
  `#+begin_export css` block; no extra `#+attr_img:` syntax is invented.

## Object theming contract (planned)

Style complex objects by injecting CSS custom properties, not by emitting
bespoke classes.  `#+attr__` can set a `style` attribute, so a table/block
can carry `style="--w3c-accent: ..."`; the stylesheet consumes it with
`var(--w3c-accent, fallback)`.  Each complex object should expose a small,
documented set of custom properties.  Target children with
structural/positional selectors (`colgroup:nth-of-type(n)`,
`tr:nth-child(n)`, `td:first-child`), never with invented classes.
Custom properties inherit down the subtree (and pierce Shadow DOM), so the
same mechanism doubles as the theming API for DSD/Web Components.
(Rationale: several ox-html carry-over classes such as
`org-left`/`org-center`/`org-right` and `t-above`/`t-bottom` are not
defined by the W3C CSS, i.e. dead; do not add more of those.)

## Math pipeline

W3CTR joins repeated `#+HTML_LATEX:` values with newlines in source
order. For example, `#+HTML_LATEX: \newcommand{\R}{\mathbb{R}}` makes
`\(x \in \R\)` available throughout the document. W3CTR ignores
`#+LATEX:` lines so raw LaTeX for `ox-latex` stays out of MathJax.
Client MathJax processes the preamble in a hidden element before the
visible title and body. The client wrapper uses `\(…\)`, so a literal
`\)` in the preamble raises `org-w3ctr-error` during export.

The selected renderer receives the whole LaTeX environment, including
its opening and closing commands. This lets MathJax render environments
defined with `\newenvironment` in the document preamble. If MathJax
does not recognize an environment such as `tabular`, client-side
MathJax displays the error on the page. Server-side MathML and SVG
export stops with an `org-w3ctr-error` naming the environment and its
source line when available.

With `tex:custom`, `org-w3ctr-math-custom-format-function` receives the
unescaped TeX and can handle non-math environments such as `tabular`.
Org handles `tex:nil` and `tex:verbatim` before the renderer runs,
dropping the environment or displaying its source as text, respectively.
Selecting `tex:html` for a LaTeX environment raises an unknown-mode error.

In MathML and SVG modes, the first body formula or bare `\ref` or
`\eqref` triggers one `renderMathDocument` request for the pruned body,
including section headings and referenced footnotes. MathJax compiles
the formulas in reading order and revisits forward references.
Preamble and postamble functions receive the export options and may
reuse nodes already in the batch.

Each formula in the document title, subtitle and default navbar is
rendered on demand in its own request. Every request receives the same
`#+HTML_LATEX:` preamble and a fresh TeX input processor, equation
counter and label table. A metadata formula cannot reference another
fragment or the body. An emitted equation target raises an export
error. A display formula supplies the page's math style even when a
later inline formula needs no style. Concurrent or nested exports can
reuse the Node process. Client-side MathJax still typesets the page
in the browser. `#+AUTHOR:` supplies plain text for the HTML metadata
and license byline.

Requested TOCs and lists contribute their alternate titles and captions
after the document's equations. These index-only entries may refer to
document labels. If MathJax emits an equation target for one, export
signals an error naming the offending TeX, even for an unreferenced
target. A `table.el` table contributes only the caption selected by a
requested table list.
The Emacs side stores the completed result directly in the export INFO
plist under `:html-latex-cache`, keyed by Org node identity. Headings and
TOC entries can render the same formula without assigning a second number.
Each equation target gets an export-local number in the reserved
`data-org-eqtarget` attribute. Cached HTML retains its real `id` for
DOM queries. Copies carry the same number even when a callback changes
how the id is escaped. TOC copies drop both attributes. Finalization
removes the marker and keeps the first remaining id for each number
in output order, preserving its spelling.

The export stores the original MathJax ids and their marker numbers
in `:html-latex-targets`. Finalization registers only the targets that
survive in the output. It decodes character references in the original
id before checking for collisions, so a numeric MathML reference and
the same literal character in a `CUSTOM_ID` compare equal. Each row of
an `align` environment owns its own id. Authors can use `mjx-eqn:`
for any id that does not conflict with an emitted target.

The helper loads `ui/safe` to filter attributes produced by TeX macros.
SVGs use local glyph definitions during rendering. Once the complete
body is available, repeated glyphs move into one hidden SVG and their
references point to the shared definitions.

## Fontify pipeline

See also `doc/fontify.org` for the full details (face table, colours, the
Node engine, writing an engine of your own).

`org-w3ctr-fontify-code` turns the method of a block (its `:fontify`
header argument, else `#+OPTIONS: fontify:`, else
`org-w3ctr-fontify-method`) into a chain of engines ending with `plain`
(`t--fontify-chain-for`), and `t--fontify-dispatch` runs the engines of
that chain.  The `client` engine emits plain escaped tokens, records
each handled language in `:html-client-fontify-langs`, and marks only
those `<code>` elements with `data-fontify="client"`; `t--build-head`
then injects `:html-fontify-client-head-function` (highlight.js by
default, targeting `code[data-fontify="client"]` only so server-rendered
and plain blocks are untouched).
`org-w3ctr-fontify-engines` (`font-lock`, `shiki`, `plain`) until one
returns tokens.  The contract:

- An engine returns `((CLASS . TEXT) ...)` or `:decline`, never HTML.
  TEXT is raw code; CLASS is nil, a slug of the face tables, or
  `(style . CSS)` under the `inline` face fallback.
  `t--fontify-check-tokens` rejects tokens that do not add up to the code
  or carry an unknown class; `t--fontify-merge` joins neighbours of one
  class; `t--fontify-render` is the only place that escapes.
- Fallback, in three layers: a face without a slug follows its `:inherit`
  chain (`t--font-lock-face-slug`); a declining engine passes the block on,
  and a failing or unavailable one is handled by `:html-fontify-on-error`
  and broken for the rest of the export; `plain` takes what is left, and a
  language every engine declined goes through
  `:html-fontify-unknown-language`.  Everything is counted in INFO's
  `:html-fontify-state`. Each call to `org-w3ctr--fontify-state` points
  `org-w3ctr--fontify-last-state` at that table.
  `M-x org-w3ctr-show-fontify-report` follows the most recently active
  run, even if the export later fails. See the nested export example
  in [the highlighting guide](fontify.org).
- Measured facts: Emacs 31 *asks* to install a missing tree-sitter
  grammar, which hangs a batch export, so `t--font-lock-tokens` binds
  `treesit-auto-install-grammar` to `never` (declared with `defvar`, or
  the `let` would be lexical and do nothing) and declines a `*-ts-mode`
  left without a parser.  In batch, `color-values` rounds to the 8-colour
  terminal palette (`#1f5bff` comes back pure blue), so inline styles use
  `tty-color-standard-values`.  Mode hooks run delayed by default, and
  `font-lock-ensure` still fontifies everything under `delay-mode-hooks`.
- The `shiki` engine calls `highlightLanguages` on first use of a connection.
  Subsequent exports reuse the list while the connection stays live.
  For each supported block, `highlight` returns `[TEXT, SLUG]` pairs. Slugs
  come from `jstools/lib/slugs.json` through a synthetic Shiki theme whose
  fake colours (`#000001`, ...) decode back to slugs, so Shiki's own scope
  matching picks them.  Error `-32010` means "unknown language", i.e.
  decline.
- Colours: edit `org-w3ctr-fontify-palette`, then run `M-x
  org-w3ctr-fontify-update-stylesheet`, which rewrites the marked block of
  `assets/style.css`.  Tests tie the palette, that block, the face table
  and `slugs.json` together, and check WCAG contrast ≥ 4.5 on every code
  background in both themes.
- The refactor changed one thing in the frozen `;;; Basic utilities`:
  `t--jstools-methods` gained `highlight` and `highlightLanguages` (guarded
  by `t--jstools-methods-drift`).

## JSON-RPC transport (`jsonrpc.el`)

The `jstools` client is a callable `org-w3ctr--jrpc` oclosure. Its
`conn` slot holds a `jsonrpc-process-connection`. The helper loads
MathJax and Shiki independently on demand. Until an engine succeeds,
`org-w3ctr--jstools-available-p` checks its package directory without
starting Node.

The client's `cache` slot belongs to the current connection. A validated
language list serves as proof that Shiki loaded. A valid math response
sets a separate MathJax flag. Failures populate neither entry. An idle
exit makes the cache unusable, and shutdown clears it before any new
connection starts. Rendered math, macros, numbering and fontification
counts remain local to each export.

- **No restart.**  `jsonrpc.el` sets the process once in
  `initialize-instance` (buffer, filter, sentinel, coding and stderr are
  all installed there), and `jsonrpc-shutdown` only tears down.  To
  restart, discard the connection and build a fresh one
  (`org-w3ctr--jrpc-ensure` / `org-w3ctr-launch-jstools`).  Never `setf`
  `jsonrpc--process`.
- **Shutdown and inspection.** Send EOF on the helper's stdin pipe before
  calling `jsonrpc-shutdown`, which expects an exit request to be underway.
  Use `jsonrpc--process` to obtain the process for `process-send-eof`.
  Always let `jsonrpc-shutdown` clean up, even if the pipe has closed.
  After an idle exit, `org-w3ctr-show-jstools-events` reads the previous
  connection's log until the next launch replaces it.
- **`:process` must be a function, and it must pass `:stderr`.**  The
  `:process` initarg is called from `initialize-instance` *after* a
  `*NAME stderr*` buffer is created, so the factory has to hand that buffer
  to `make-process` as `:stderr` (the "bad coupling" jsonrpc.el itself
  flags with a FIXME).  Passing a ready process silently loses stderr
  separation and merges it into stdout, corrupting the stream.
  Before constructing the connection, predict the unique buffer name
  with `generate-new-buffer-name` so an existing buffer stays untouched.
  If `make-process` fails, the factory kills the forwarding buffer and
  its pipe. Suppressing modification hooks during cleanup prevents the
  pipe's exit message from creating an orphaned events buffer.
- **Reserve stdout for framed replies.** The helper sends console
  diagnostics to stderr. A MathJax loader failure rejects initialization
  with the original error so Emacs receives the missing component's name
  in the RPC response and can continue using the connection.
