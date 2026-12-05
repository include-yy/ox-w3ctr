# Stylesheet and Runtime UI Reference (`assets/style.css` & `assets/fixup.js`)

Detailed inventory of what `ox-w3ctr` ships in `assets/style.css`,
`assets/fixup.js`, and `assets/dark.svg`, compared against:

- **W3C `tr-design`** (`base.css` + `dark.css` + `fixup.js`) — the shared
  visual foundation of W3C Technical Reports;
- **Bikeshed** (`stylescript/selflinks.css`, `counters.css`, etc.) —
  static spec preprocessor;
- **ReSpec** (`src/styles/*.css.js`) — client-side spec processor.

Current footprint (all files pure LF, zero undefined or unused CSS
variables):

| File | Size | Lines | Role |
|---|---:|---:|---|
| `assets/style.css` | ~32.2 KB | 1,265 | Pruned W3C TR stylesheet + Bikeshed self-links/counters + ReSpec `.warning` + `ox-w3ctr` extras + generated `.tok-*` palette |
| `assets/fixup.js` | ~10.3 KB | 220 | Optional runtime helper (`fixup-js:t` by default): TOC sidebar toggle, 3-way theme toggle, `.overlarge` table wrapper |
| `assets/dark.svg` | ~3.0 KB | 1 | Sun/moon icon (`fill="currentColor"`), also inlined in `fixup.js` so exported HTML has zero external requests |

---

## 1. Architectural Choices (Bikeshed vs ReSpec)

`ox-w3ctr` follows **Bikeshed's static-compiler model** on top of W3C
`tr-design`'s `base.css`:

- **Headings & self-links (Bikeshed)**: `org-w3ctr-heading-default-format-function`
  emits wrapper-less `<hN class="heading">...<a class="self-link"></a></hN>`
  instead of ReSpec's `<div class="header-wrapper"><hN>...</hN><a class="self-link"></a></div>`.
- **Auto-numbering (Bikeshed)**: CSS `counter()` rules (`::before`) number
  `.example`, `.issue`, and `figcaption` without injecting extra DOM
  nodes (unlike ReSpec's JS-injected `<div class="marker">`).
- **Dark mode & manual toggle (modern CSS `light-dark()`)**: `:root`
  declares `color-scheme: light dark`, and every colour variable (both
  the W3C TR palette and the 22 `.tok-*` syntax-highlighting tokens)
  uses `light-dark(light, dark)`.  Switching `:root[data-theme="light"|"dark"]`
  overrides `color-scheme` and flips document colours, syntax highlighting,
  and browser UI (scrollbars) simultaneously with zero duplicated dark
  variable blocks.
- **CSS stays in `style.css`, JS only toggles DOM/state**: following W3C
  `tr-design` and standard static-site practice, `#toc-nav`,
  `#toc-theme-toggle`, and `body.toc-sidebar` rules stay in
  `assets/style.css` rather than being injected as inline `<style>` by
  `fixup.js` (predictable cascade, CSP-friendly, clean DevTools).

---

## 2. Diff vs W3C `tr-design` (`base.css` + `dark.css`)

Upstream reference: `w3c/tr-design` (`base.css` 1,584 lines / 42.3 KB +
`dark.css` 124 lines / 3.4 KB).

### 2.1 Retained Sections

| Section in `assets/style.css` | Key Selectors | How `ox-w3ctr` Uses Them |
|---|---|---|
| **Colors (`:root`)** | `--text`, `--bg`, `--logo-bg/text`, `--tocnav-*`, `--tocsidebar-*`, `--toclink-*`, `--heading-text`, `--hr-text`, `--algo-border`, `--del-*`, `--ins-*`, `--a-*`, `--blockquote-*`, `--issue-*`, `--example-*`, `--note-*`, `--advisement-*`, `--amendment-*`, `--warning-*`, `--def-*`, `--datacell-border`, `--indexinfo-text`, `--indextable-hover-*` | Shared W3C TR colour tokens (converted to `light-dark()`) |
| **Body** | `body` (`max-width: 50em`, `counter-reset: example figure issue`, `padding-left: calc(26px + 1.5em)`) | Main reading measure and left gutter for `§` self-links |
| **Front Matter & Navigation** | `div.head`, `div.head h1`, `#w3c-state`, `p.copyright`, `#toc-nav`, `body.toc-sidebar #toc`, `body:not(.toc-inline) #toc` | Title (`#title`), subtitle (`#w3c-state`), wide-screen pure-CSS sidebar, and `fixup.js` floating sidebar/nav stack |
| **Sectioning** | `h1`–`h6`, `dt`, `#subtitle`, `h2 + h3` … `h5 + h6`, `:not(.head) > hr` (`✧ ✧ ✧`) | Document headings and horizontal rule divider |
| **Paragraphs & Lists** | `p`, `ul`/`ol`/`li`, `dl`/`dd`, `.head dd + dd`, `ol.algorithm`, `dl.switch` | Standard prose, algorithm nesting bar, switch-case definition lists |
| **Inline Markup** | `dfn`, `a > i`, `dt dfn code`, `dfn var`, `del`, `ins`, `sup` | Term definitions and `<ins>`/`<del>` change marking |
| **Code** | `pre`, `code`, `samp`, `pre code` | Monospace typography and overflow scroll |
| **Links** | `a[href]`, `a:visited`, `:hover`/`:focus`, `:active` | W3C blue hyperlinks with non-intrusive underline |
| **Images** | `img`, `figure`/`.figure`, `figcaption`/`.caption`/`caption`, `dd > figure` | Centred figures with italic captions and `figure` counter |
| **Colored Boxes** | `blockquote`, `.issue`, `.example`, `.note`, `details.note`, `.advisement`, `.amendment`/`.correction`/`.addition`, `.def`, `.marker` | Author-usable `#+begin_<type>` special blocks and blockquotes |
| **Tables** | `table.def` (`.pre`, `.footnote`), `table.data` (`.complex`, `.long`, `.longlastcol`), `table.index` | Author-usable `#+attr__: [data]` / `[def]` / `[complex data]` / `[index]` |
| **Indices** | `.toc`, `.toc .secno`, `ul.index`, `table.index` | Table of Contents (`<nav id="toc">`) and `#+TOC: listings`/`tables` (`<ul class="index">`) |
| **Print** | `@media print` (`serif` body, hide `#toc-nav`), `@page` | Print layout |
| **Overflow Control** | `.figure .caption`, `figcaption`, `.overlarge` | Wide table horizontal scrolling without breaking the 50em reading column |

### 2.2 Modified / Upgraded vs `base.css` + `dark.css`

1. **Unified `light-dark()` colour system**: replaced the separate
   `@media (prefers-color-scheme: dark)` `:root` block from `dark.css`
   with `color-scheme: light dark` + `light-dark(light, dark)` on every
   colour variable, plus `:root[data-theme="light"|"dark"]` overrides
   and dark-mode `img { background: white; }` guarding both OS dark mode
   and manual `data-theme="dark"`.
2. **TOC-less wide-screen centering (`:has(#toc)`)**: adopted upstream
   `tr-design` `#391`: `body:not(.toc-inline):has(#toc)` applies the
   `padding-left: 29em` / `margin: 0 4em` sidebar offset (and `.overlarge`
   wide-screen margins) *only* when `#toc` exists, so documents with
   `toc:nil` stay centred on wide screens.
3. **`#toc-nav` & `#toc-theme-toggle` fixes**:
   - Added `line-height: 1.33em` on `#toc-nav > a` so content aligns
     inside the `height: 1.33em` pill.
   - Changed `#toc-nav:not(:hover) > a:not(:focus)` to
     `:not(:focus-within)` so keyboard Tab and mobile tap on
     `#toc-theme-toggle` (`tabindex="0"`) expand the `light / dark / auto`
     radiogroup cleanly.
   - Made `#toc-nav > #toc-theme-toggle` `display: flex; align-items: center`
     so the inline SVG icon and radio pills align vertically.
4. **Simplified `ins` / `del` child inheritance**: replaced the
   specificity hack `ins:not(#dontusethisid) *` and `.diff-inactive`
   guards with plain `ins *, del * { color: inherit; }`.
5. **Responsive images globally**: merged `max-width: 100%; height: auto;`
   into the main `img` rule.
6. **`.warning` colours**: replaced `base.css`'s neon yellow-brown
   `--warning-bg: hsla(40,100%,50%,0.95)` (designed for `.annoying-warning`
   banners) with ReSpec-style red-tinted `--warning-border` / `--warning-bg` /
   `--warningheading-text` suited to inline `.warning` boxes.

### 2.3 Removed from `base.css` + `dark.css`

| Category | Removed Selectors | Removed `:root` Variables | Reason |
|---|---|---|---|
| **W3C Logo** | `.head p:not(.copyright):first-child`, `.head > a:first-child`, `.head img[src*="logos/W3C"]` | `--logo-active-bg`, `--unofficial-watermark`, `--draft-watermark` | W3C-specific logo/watermark selectors were dropped; optional document logos now use the CSS Grid `div.head:has(> .logo)` / `div.head > .logo` rules (emitted via `#+HTML_LOGO:`). `--logo-bg` and `--logo-text` remain for the active pill in `#toc-theme-toggle` |
| **W3C Publication / Obsoletion Warnings** | `.outdated-spec`, `.outdated-warning`, `.edited-rec-warning`, `.outdated-collapsed`, `.annoying-warning`, `details.annoying-warning`, `@media print .outdated-warning` | `--outdatedspec-bg/text`, `--outdated-bg/text/shadow`, `--editedrec-bg` | W3C TR publication-lifecycle banners; not applicable to general Org documents |
| **W3C Process Amendment States** | `.amendment.proposed`, `.correction.proposed`, `.addition.proposed`, `.amendment/correction/addition ins/del`, `ins[cite]`/`del[cite]`, `.diff-inactive` | *(none; base `--amendment-*` kept)* | Kept the purple `.amendment`/`.correction`/`.addition` boxes for errata/additions; dropped W3C candidate/proposed process states and JS diff-toggle classes |
| **Spec-Specific Elements** | `code.idl`, `.codepoint`, `.uname`, `.sidefigure` | *(none)* | WebIDL, Unicode character-table styling, and floated side figures |
| **Legacy & Unused** | `.hide`, commented-out alternate table rules, `.org-center` (former `ox-w3ctr` dead rule) | `--assertion-border/bg/text` | Never emitted by `ox-w3ctr.el` |

---

## 3. Diff vs Bikeshed

Upstream reference: `speced/bikeshed` (`bikeshed/headings.py`,
`bikeshed/stylescript/selflinks.css`, `counters.css`).

### 3.1 Adopted from Bikeshed

- **Heading markup** (`ox-w3ctr.el`):
  `<hN class="heading"><span class="secno">1. </span>Title<a class="self-link" href="#id" aria-label="Link to this section"></a></hN>`
  (wrapper-less; author `:HTML_HEADLINE_CLASS:` values are merged without
  duplicating `heading`).
- **`selflinks.css` subset** (`assets/style.css`):
  - Headings, W3C boxes, and any element with an id and a direct self-link
    use `position: relative` to position the link beside its own block.
  - `a.self-link` positioned in the left margin (`left: calc(-1 * (3.5rem - 26px))`,
    `opacity: .5` → `1` on `:hover`/`:focus`, `border: none; text-decoration: none; color: inherit;`)
  - `.heading > a.self-link` (`font-size: 83%`, `::before { content: "§"; }`)
  - `.example > a.self-link`, `.note > a.self-link`, `.issue > a.self-link`
    placed top-right (`left: auto; right: 0;`, `::before { content: "¶"; }`)
    when a block requests a self-link.
  - Source and special blocks accept `:self-link t` or `:self-link nil`
    (default) on their opening line. For example, put `#+name: setup` before
    `#+begin_src sh :self-link t` to link to `#setup`. The target is the
    outer element's exported id, including an explicit HTML id override or
    an id already generated for a captioned source block or a code reference.
    An invalid value or a requested link without an id raises an export error
    at the opening line. Example blocks never emit a self-link. A registered
    `:handler` receives the original parameters and handles its own links.
- **`counters.css` conventions** (`assets/style.css`):
  - `.issue:not(.no-marker)::before { content: "Issue " counter(issue) " "; }`
  - `.example:not(.no-marker)::before { content: "Example " counter(example) " "; }`
  - `.note:not(.no-marker)::before { content: "Note "; }`
  - `figcaption:not(.no-marker)::before, .caption:not(.no-marker)::before { content: "Figure " counter(figure) " "; }`
  - Supporting `:not(.no-marker)` lets authors suppress auto-prefixes via
    `#+attr__: [example no-marker]`.

### 3.2 Omitted from Bikeshed

- `dfn > a.self-link` and `li > a.self-link` (along with `--selflink-bg`,
  `--selflink-text`, `--selflink-hover-text` — previously undefined in
  `ox-w3ctr`'s spliced CSS).
- `figure.table figcaption` (`Table N` counter) and `.invalid.example` /
  `.illegal.example` (`Invalid Example N` counter).
- `.domintro` (WHATWG "For web developers" green `<dl>` box).
- Spec-authoring modules: `autolinks.css`, `idl-highlighting.css`,
  `cddl-highlighting.css`, `railroad.css`, `issues.css` (`.issue-return`),
  `md-lists.css`, `var-click-highlighting.css/js`, Pygments highlight CSS.

---

## 4. Diff vs ReSpec

Upstream reference: `speced/respec` (`src/core/id-headers.js`,
`src/styles/respec.css.js`, `issues-notes.css.js`, `examples.css.js`,
`algorithms.css.js`).

### 4.1 Adopted from ReSpec

- **`.warning` box** (from `src/styles/issues-notes.css.js`):
  - Full border `0.2em solid var(--warning-border)`, tinted background
    `var(--warning-bg)`, block-level `⚠ Warning` label via
    `.warning:not(.no-marker)::before`, and compact inline `span.warning`.
  - Adapted to `light-dark()` tokens so it works in both light and dark
    mode.

### 4.2 Replaced / Omitted from ReSpec

- **`.header-wrapper` heading pattern** (previously spliced from
  `rdf12-concepts` into `assets/style.css` L1770–1778, along with its
  `:not(#toch2)` typo and hardcoded `color: #000` on `h4`–`h6`
  self-links): completely removed in favour of Bikeshed's wrapper-less
  `<hN class="heading">`.
- **Boxes not adopted**: `.assert` (`algorithms.css.js`), `.ednote`,
  `.practice` / `.practicedesc` / `.practicelab`, `.illegal-example`.
- **Runtime UI & spec modules not adopted**: `ui.css.js` (ReSpec pill
  menu), `dfn-panel.css.js`, `clipboard.css.js`, `var.css.js`,
  `caniuse.css.js`, `mdn-annotation.css.js`, `webidl.css.js`,
  `cddl.css.js`, `highlight.css.js`, `#references :target` pop
  animation, `.respec-offending-element`, `ul.tof`/`ol.tof`.

---

## 5. `ox-w3ctr`-Specific Additions in `assets/style.css`

| Selector / Block | Purpose |
|---|---|
| `--src-bg` + `pre > code` | Subtle code-block surface (`rgba(0,0,0,.03)` light / `rgba(255,255,255,.05)` dark), `display: block; padding: 1em; overflow: auto;` |
| `#navbar`, `#navbar > a` | Top-right fixed navigation bar for `#+HTML_LINK_UP:` / `#+HTML_LINK_HOME:` |
| `.underline` | Utility class (`text-decoration: underline`) |
| `/* BEGIN/END generated by org-w3ctr-fontify-update-stylesheet */` | 22 `--tok-*` CSS custom properties (using `light-dark()`) and `.tok-*` rules generated from `org-w3ctr-fontify-palette` (all colours verified ≥ 4.5:1 WCAG AA contrast on all 6 light/dark code backgrounds by `org-w3ctr--fontify-stylesheet-shipped`) |

---

## 6. `assets/fixup.js` vs `w3c/tr-design/src/fixup.js`

### 6.1 Kept & Modernized

1. **TOC sidebar toggle (`#toc-nav`, `#toc-jump`, `#toc-toggle`, `body.toc-sidebar` / `body.toc-inline`)**:
   - Replaced deprecated `MediaQueryList.addListener` with
     `addEventListener("change", ...)`.
   - Fixed upstream `toggle.class = "toc-toggle"` typo → `toggle.className`.
   - Removed noisy `console.warn` when a document has no `#toc`.
   - Narrow-screen overlay UX: user click focuses `#toc`
     (`tabIndex = -1`, `preventScroll: true`), `Escape` closes the
     overlay and returns focus to `#toc-toggle`, clicking a TOC link
     closes the overlay without extra `scrollBy` jitter.
2. **W3C-style 3-way theme toggle (`#toc-theme-toggle`)**:
   - Always rendered inside `#toc-nav` (even on `toc:nil` pages).
   - Uses `light` / `dark` / `auto` radio pills with inlined `dark.svg`
     (`fill="currentColor"`, zero external `w3.org` network requests).
   - Sets or removes `data-theme` on `<html>` (driving CSS `color-scheme`
     and `light-dark()`) instead of toggling an external `dark.css`
     `<link>` stylesheet.
   - Persists choice in `localStorage` under `"ox-w3ctr-theme"` (wrapped
     in `try/catch` for restricted `file://` contexts; `"auto"` removes
     the key) and syncs across same-origin tabs via `window` `"storage"`
     events.
   - `tabindex="0"` + `:focus-within` allows expanding on touch devices
     and keyboard navigation.
3. **Wide table `.overlarge` wrapper**:
   - Wraps `:not(.overlarge) > table.data, :not(.overlarge) > table.index`
     in `<div class="overlarge">`, excluding tables nested inside any
     coloured box (`.example`, `.note`, `.advisement`, `.warning`,
     `.def`, `.issue`, `.amendment`, `.correction`, `.addition`).

### 6.2 Dropped from Upstream `fixup.js`

- **W3C outdated-spec XHR banner** (`https://www.w3.org/TR/tr-outdated-spec`).
- **Amendment diff toggle toolbar** (`Show Change` / `Show Current` /
  `Show Future` buttons and `.diff-inactive`).
- **External `w3.org` dependencies** (`https://www.w3.org/StyleSheets/TR/2021/dark`
  link lookup and `logos/dark.svg` URL).

---

## 7. Author Cheatsheet (Org Syntax → HTML → Visual Effect)

| Org Markup | Emitted HTML | Styled Effect |
|---|---|---|
| `#+title:` / `#+subtitle:` | `<div class="head"><h1 id="title">…</h1><p id="w3c-state">…</p></div>` | W3C TR header + blue subtitle line |
| `#+html_link_up:` / `#+html_link_home:` | `<nav id="navbar">…</nav>` | Fixed top-right Up / Home bar |
| `#+options: toc:t` / `toc:nil` | `<nav id="toc"><h2>…</h2><ul class="toc">…</ul></nav>` (or omitted) | Fixed left sidebar on ≥ 78em screens; centred body when `toc:nil` |
| `* Heading` | `<section id="…"><h2 class="heading"><span class="secno">1. </span>Heading<a class="self-link" …></a></h2>…</section>` | W3C heading with left-margin `§` self-link |
| `#+begin_note` … `#+end_note` | `<div class="note">…</div>` | Green box, `NOTE` prefix |
| `#+begin_issue` … `#+end_issue` | `<div class="issue">…</div>` | Red box, auto-numbered `ISSUE N` |
| `#+begin_example` … `#+end_example` | `<div class="example"><pre>…</pre></div>` | Yellow box, auto-numbered `EXAMPLE N` |
| `#+begin_advisement` … `#+end_advisement` | `<div class="advisement">…</div>` | Orange box (left & right borders) |
| `#+begin_warning` … `#+end_warning` | `<div class="warning">…</div>` | Red-bordered box, `⚠ Warning` prefix |
| `#+begin_def` … `#+end_def` | `<div class="def">…</div>` | Blue entity-definition box |
| `#+begin_correction` / `#+begin_addition` / `#+begin_amendment` | `<div class="correction">…</div>` etc. | Purple errata/addition box |
| `#+begin_quote` … `#+end_quote` | `<blockquote>…</blockquote>` | Silver-bordered blockquote |
| `#+attr__: [note no-marker]` (on any box/figcaption) | `<div class="note no-marker">…</div>` | Suppresses automatic `::before` prefix/counter |
| `#+caption: …` + `#+begin_src LANG :self-link t` | `<div id="…" class="example"><a class="self-link"></a><span>…</span><pre><code class="language-LANG">…</code></pre></div>` | Yellow example box with top-right `¶` self-link and `.tok-*` highlighting |
| `#+attr__: [data]` on Org table | `<table class="data">…</table>` | W3C data table (auto-wrapped in `.overlarge` by `fixup.js`) |
| `#+attr__: [complex data]` on Org table | `<table class="complex data">…</table>` | Full-grid centred data table |
| `#+attr__: [def]` on Org table | `<table class="def">…</table>` | Blue key-value definition table |
| `#+attr__: [algorithm]` on numbered list | `<ol class="algorithm">…</ol>` | Nested sub-steps get a blue left bar |
| `#+TOC: listings` / `#+TOC: tables` | `<ul class="index">…</ul>` | Multi-column index list |
| `#+options: fixup-js:nil` | *(omits `<script>`)* | Pure static HTML/CSS; OS dark mode and wide-screen TOC sidebar still work |
