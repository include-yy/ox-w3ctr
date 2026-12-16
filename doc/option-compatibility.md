# Migrating from ox-html to ox-w3ctr

Start with [shared keys](#shared-keys) if you have an existing HTML export
configuration. The [W3CTR inventory](#w3ctr-inventory) explains what each
option accepts. [HTML-only declarations](#html-only-declarations) lists
removed controls and the nearest alternatives.

The comparison uses the backends' own option lists on Org 10.0-pre
(`f38ac21c2`). It does not count all inherited Org options twice.
See the [INFO contract](info-contract.md) for global options, readers
and export-time state. This document records current behavior. Open
questions at the end do not change the interface.

## What to check first

Remove any setting of `org-w3ctr-coding-system`. The W3CTR commands
now use UTF-8 with LF line endings for both HTML files and export
buffers. The source buffer keeps its own coding system.

For extensionless HTML, set `org-w3ctr-extension` to `""` or pass
`:html-extension ""`. A nil override uses the configured extension for
both the output file and links to other Org files. The file export
command stops if the final output path names the source file.

The W3CTR commands no longer override Org's Babel setting. Remove
`org-w3ctr-use-babel` from your configuration. To keep the former
behavior for a synchronous export, use

```elisp
(let ((org-export-use-babel nil))
  (org-w3ctr-export-to-html))
```

| If your HTML document uses… | In W3CTR |
|---|---|
| `#+OPTIONS: html-style:nil` | Keep this switch. An export plist must use `:html-head-include-style` instead of `:html-head-include-default-style`. |
| `#+OPTIONS: html-inline-images:nil` | Keep the switch to export body images as links. The default header logo formatter still renders images. |
| `#+OPTIONS: html-self-link-headlines:nil` | Use this to match HTML's default. W3CTR enables heading self-links by default. Section IDs and TOC links remain intact. |
| `#+OPTIONS: html-indent:t` | This switch has no W3CTR binding. Set `:html-indent t` in the export plist or configure `org-w3ctr-indent`. |
| `#+HTML_CONTAINER: main` | W3CTR already wraps the body in `main`. Omit the file keyword. Set `org-w3ctr-container-element` or `:html-container` for normal headings, or use the `HTML_CONTAINER` property on one heading. |
| `#+OPTIONS: html-preamble:t html-postamble:auto` | Keep `html-preamble:t`. Replace `auto` with `t` to allow the configured postamble or `nil` to hide it. |
| `#+HTML_PREAMBLE:` or `#+HTML_POSTAMBLE:` | Neither keyword is registered. Supply an INFO function in Lisp. The default preamble contains metadata and the postamble contains the back-to-top link. |
| `#+AUTHOR: *Alice*` | The author is plain text. Repeated AUTHOR lines join with spaces. HTML inherits Org's secondary-string parser. |
| `#+OPTIONS: date:nil creator:nil` | Hide both the publication date and creation tools rows in the default preamble. The switches work independently. |
| `#+HTML_HOME/UP_FORMAT:` | Repeated lines join with newlines. UP and HOME fill the first and second format slots without escaping. A nonempty new-style navbar takes precedence. |

For example, this export uses a plain preamble function, disables the
postamble and keeps images as links.

```elisp
(require 'ox-w3ctr)
(let ((org-w3ctr-preamble (lambda (_info) "<p>Working draft</p>"))
      (org-w3ctr-postamble nil)
      (org-w3ctr-inline-images nil))
  (org-export-string-as "[[file:figure.svg][Figure]]" 'w3ctr))
```

## How to read the tables

- `#+NAME:` in the input column denotes a file keyword. A bare name such as
  `tex:` is an item on a `#+OPTIONS:` line. A dash means the backend
  declares neither input for this key. Unknown switches can leave the
  default in effect without a warning.
- `space` and `newline` join repeated values. `parse` requests a secondary
  Org string. A displayed `t` in this column is Org's handling flag.
- Defaults show the declaration's variable or literal. An arrow adds the
  current short value in a clean batch session. Large structures, templates
  and installation-dependent identity strings are represented by source name.
- The **Handling** column describes the normal consumer. Custom's `:type`
  and `:safe` properties govern customization and safe local variables.
  They do not validate every value supplied by a document or export plist.

| Handling | Current boundary |
|---|---|
| checked | The relevant consumer checks the value or structure when it needs it. |
| required hook | The effective value must be a function when used. |
| optional hook | A function supplies the output. Nil disables it. |
| delegated | Org parses or consumes the value. Its own errors may propagate. |
| flag | Only `t` and `nil` are accepted. The options filter checks the effective value before parsing the export tree. |
| raw | Text or HTML supplied through a file keyword. The caller controls the content. |
| caller | Lisp supplies a plain string or switch with no additional general type check. |

## Function options

Org fills the export plist from the configured variables. Omit a key to
use its configured value. For options declared as `:type 'function`, a
missing or nil value in the resulting INFO signals `org-w3ctr-error`
when that path runs. For example, a document without TODO keywords does
not need the TODO formatter. To select the built-in implementation
explicitly, pass `#'org-w3ctr-todo-default-format-function`.

The navbar, logo, preamble and postamble hooks still accept nil to
disable output. The mixed data/function options for meta tags and the
two head fragments keep their existing data semantics.

The callback's **return value** has its own contract. For example, a
TODO formatter may return nil to omit a keyword, while an external link
resolver must return a string. Errors raised by a valid callback propagate.

### Preamble and postamble switches

The document controls visibility independently of the Lisp functions.
For example, `#+OPTIONS: html-preamble:nil html-postamble:t` hides the
preamble and allows the configured postamble to run. A subtree can
override those switches with its `EXPORT_OPTIONS` property.

| Document switch | Boolean INFO key | Lisp function key |
|---|---|---|
| `html-preamble:` | `:html-include-preamble` | `:html-preamble` |
| `html-postamble:` | `:html-include-postamble` | `:html-postamble` |

Both switches default to `t`. A switch set to `t` cannot re-enable a
function that Lisp set to nil. A switch set to `nil` skips the call
without overwriting the function in INFO. Existing Lisp callers can
keep using the function keys to supply an INFO function or nil.

<!-- BEGIN GENERATED -->
## Backend declarations

W3CTR declares **77** keys and HTML declares **69**. **26** keys share a name, **51** occur only in W3CTR's list and **43** only in HTML's list.

Of the shared keys, **10** have different document inputs or parsing rules.

W3CTR declares 16 file keywords and 10 switches. 49 keys have neither.

The following Custom settings have no backend option entry.

`org-w3ctr-allow-eval`, `org-w3ctr-fontify-engines`, `org-w3ctr-fontify-palette`, `org-w3ctr-style`, `org-w3ctr-style-file`.

W3CTR overrides these global Org declarations. A backend may inherit a global key even when it has no local entry.

| Key | Org input | Org default | W3CTR input | W3CTR default |
|---|---|---|---|---|
| `:with-latex` | `tex:` | `org-export-with-latex` | `tex:` | `org-w3ctr-with-latex` → `mathjax` |
| `:author` | `#+AUTHOR:` `parse` | `user-full-name` | `#+AUTHOR:` `space` | `user-full-name` |
| `:creator` | `#+CREATOR:` | `org-export-creator-string` | `#+CREATOR:` | `org-w3ctr-creator-string` |

## Shared keys

Compare the document inputs before reusing an HTML file. See the W3CTR inventory below for value and output differences.

| Key | HTML input | W3CTR input | HTML default | W3CTR default |
|---|---|---|---|---|
| `:html-footnote-separator` | `#+HTML_FOOTNOTE_SEPARATOR:` | — | `org-html-footnote-separator` → `"<sup>, </sup>"` | `org-w3ctr-footnote-separator` → `""` |
| `:html-checkbox-type` | `html-checkbox-type:` | — | `org-html-checkbox-type` → `ascii` | `org-w3ctr-checkbox-type` → `unicode` |
| `:with-latex` | `tex:` | `tex:` | `org-html-with-latex` → `t` | `org-w3ctr-with-latex` → `mathjax` |
| `:html-text-markup-alist` | — | — | `org-html-text-markup-alist` | `org-w3ctr-text-markup-alist` |
| `:html-link-org-files-as-html` | `html-link-org-files-as-html:` | — | `org-html-link-org-files-as-html` → `t` | `org-w3ctr-link-org-files-as-html` → `t` |
| `:html-inline-images` | `html-inline-images:` | `html-inline-images:` | `org-html-inline-images` → `t` | `org-w3ctr-inline-images` → `t` |
| `:html-inline-image-rules` | — | — | `org-html-inline-image-rules` | `org-w3ctr-inline-image-rules` |
| `:html-extension` | — | — | `org-html-extension` → `"html"` | `org-w3ctr-extension` → `"html"` |
| `:html-todo-kwd-class-prefix` | `html-todo-kwd-class-prefix:` | — | `org-html-todo-kwd-class-prefix` → `""` | `org-w3ctr-todo-kwd-class-prefix` → `""` |
| `:html-tag-class-prefix` | `html-tag-class-prefix:` | — | `org-html-tag-class-prefix` → `""` | `org-w3ctr-tag-class-prefix` → `""` |
| `:html-toplevel-hlevel` | `html-toplevel-hlevel:` | — | `org-html-toplevel-hlevel` → `2` | `org-w3ctr-toplevel-hlevel` → `2` |
| `:html-container` | `#+HTML_CONTAINER:` | — | `org-html-container-element` → `"div"` | `org-w3ctr-container-element` → `"section"` |
| `:html-self-link-headlines` | `html-self-link-headlines:` | `html-self-link-headlines:` | `org-html-self-link-headlines` → `nil` | `org-w3ctr-self-link-headlines` → `t` |
| `:html-viewport` | — | — | `org-html-viewport` | `org-w3ctr-viewport` |
| `:description` | `#+DESCRIPTION:` `newline` | `#+DESCRIPTION:` `newline` | `nil` | `nil` |
| `:keywords` | `#+KEYWORDS:` `space` | `#+KEYWORDS:` `space` | `nil` | `nil` |
| `:html-head` | `#+HTML_HEAD:` `newline` | `#+HTML_HEAD:` `newline` | `org-html-head` → `""` | `org-w3ctr-head` → `""` |
| `:html-head-extra` | `#+HTML_HEAD_EXTRA:` `newline` | `#+HTML_HEAD_EXTRA:` `newline` | `org-html-head-extra` → `""` | `org-w3ctr-head-extra` → `""` |
| `:html-link-home` | `#+HTML_LINK_HOME:` | `#+HTML_LINK_HOME:` | `org-html-link-home` → `""` | `org-w3ctr-link-home` → `""` |
| `:html-link-up` | `#+HTML_LINK_UP:` | `#+HTML_LINK_UP:` | `org-html-link-up` → `""` | `org-w3ctr-link-up` → `""` |
| `:html-home/up-format` | `#+HTML_HOME/UP_FORMAT:` `newline` | `#+HTML_HOME/UP_FORMAT:` `newline` | `org-html-home/up-format` | `org-w3ctr-home/up-format` |
| `:html-preamble` | `#+HTML_PREAMBLE:` `html-preamble:` `newline` | — | `org-html-preamble` → `t` | `org-w3ctr-preamble` → `org-w3ctr-preamble-default-function` |
| `:html-postamble` | `#+HTML_POSTAMBLE:` `html-postamble:` `newline` | — | `org-html-postamble` → `auto` | `org-w3ctr-postamble` → `org-w3ctr-postamble-default-function` |
| `:creator` | `#+CREATOR:` | `#+CREATOR:` | `org-html-creator-string` | `org-w3ctr-creator-string` |
| `:subtitle` | `#+SUBTITLE:` `parse` | `#+SUBTITLE:` `parse` | `nil` | `nil` |
| `:html-indent` | `html-indent:` | — | `org-html-indent` → `nil` | `org-w3ctr-indent` → `nil` |

## W3CTR inventory

Keys link to their readers in the INFO contract. The table follows backend registration order.

| Key | Document input | Default | Handling | Contract and migration notes |
|---|---|---|---|---|
| [`:html-footnote-wrapper`](info-contract.md#L25) | — | `org-w3ctr-footnote-wrapper` → `("[" . "]")` | checked | A pair of raw HTML strings wraps the reference. Replaces the single HTML format string. |
| [`:html-footnote-separator`](info-contract.md#L26) | — | `org-w3ctr-footnote-separator` → `""` | caller | Raw separator between adjacent references. No file keyword. |
| [`:html-footnote-section-title`](info-contract.md#L27) | — | `org-w3ctr-footnote-section-title` → `"References"` | caller | Escaped text for the heading of the references section. No section template. |
| [`:html-checkbox-type`](info-contract.md#L28) | — | `org-w3ctr-checkbox-type` → `unicode` | checked | Choices are `unicode`, `ascii`, `html`. Checked when a checkbox occurs. |
| [`:html-special-block-alist`](info-contract.md#L29) | — | `org-w3ctr-special-block-alist` → `nil` | checked | Validate registry entries and duplicate names. Handlers may supply complete output. |
| [`:html-special-block-head-function`](info-contract.md#L30) | — | `org-w3ctr-special-block-head-function` → `org-w3ctr-special-block-head-default-function` | required hook | Called with SPECS and INFO only for used registry entries. May return nil to omit the head fragment. |
| [`:with-latex`](info-contract.md#L31) | `tex:` | `org-w3ctr-with-latex` → `mathjax` | checked | Both accept `nil`, `verbatim`, `mathjax` and `t`. Also supports server SVG, MathML and `custom`. No HTML preview-process selection. |
| [`:html-latex-preamble`](info-contract.md#L32) | `#+HTML_LATEX:` `newline` | `nil` | raw | Shared by client and server MathJax. Client mode rejects `\)` in the preamble. |
| [`:html-math-custom-format-function`](info-contract.md#L33) | — | `org-w3ctr-math-custom-format-function` → `org-w3ctr-math-custom-default-format-function` | required hook | Custom math receives FRAG and INFO. The renderer may return nil to omit a fragment. |
| [`:html-fontify-faces`](info-contract.md#L34) | — | `org-w3ctr-fontify-faces` | checked | Validate face names and lowercase slug syntax. |
| [`:html-fontify-extra-faces`](info-contract.md#L35) | — | `org-w3ctr-fontify-extra-faces` → `nil` | checked | Same shape as the base table. Earlier extra entries take precedence. |
| [`:html-fontify-lang-alist`](info-contract.md#L36) | — | `org-w3ctr-fontify-lang-alist` | checked | Validate language names, property lists and engine-specific values. |
| [`:html-fontify-face-fallback`](info-contract.md#L37) | — | `org-w3ctr-fontify-face-fallback` → `inherit` | checked | One of `inherit`, `inline` or `none`. |
| [`:html-fontify-run-mode-hooks`](info-contract.md#L38) | — | `org-w3ctr-fontify-run-mode-hooks` → `nil` | caller | Boolean for major-mode initialization. |
| [`:html-fontify-reuse-buffer`](info-contract.md#L39) | — | `org-w3ctr-fontify-reuse-buffer` → `nil` | caller | Boolean for reuse of highlighting buffers. |
| [`:html-fontify-shiki-timeout`](info-contract.md#L40) | — | `org-w3ctr-fontify-shiki-timeout` → `10` | checked | Finite positive number of seconds or `nil` for the RPC default. |
| [`:html-fontify-method`](info-contract.md#L41) | `fontify:` | `org-w3ctr-fontify-method` → `font-lock` | checked | Registered engine, ordered list of distinct engines or `nil`. Engine names exclude booleans and keywords. The block parameter `:fontify` overrides the file setting. |
| [`:html-fontify-on-error`](info-contract.md#L42) | — | `org-w3ctr-fontify-on-error` → `warn` | checked | On engine failure choose `error`, `warn` or `silent`. |
| [`:html-fontify-unknown-language`](info-contract.md#L43) | — | `org-w3ctr-fontify-unknown-language` → `warn` | checked | For unknown languages choose `error`, `warn` or `plain`. |
| [`:html-fontify-client-config`](info-contract.md#L44) | — | `org-w3ctr-fontify-client-config` → `""` | checked | String or `nil`. Blank selects the bundled client fragment. Nil suppresses it. |
| [`:html-fontify-client-head-function`](info-contract.md#L45) | — | `org-w3ctr-fontify-client-head-function` → `org-w3ctr-fontify-client-head-default-function` | required hook | Client highlighter setup. Called only for client-side languages. |
| [`:html-text-markup-alist`](info-contract.md#L46) | — | `org-w3ctr-text-markup-alist` | checked | Use literal [prefix and suffix pairs](#inline-markup). The options filter rejects unknown and repeated keys. A missing or nil wrapper leaves text unwrapped. Defaults use `<s>` and `<u>`. |
| [`:html-timezone`](info-contract.md#L47) | `#+HTML_TIMEZONE:` | `org-w3ctr-timezone` → `"local"` | checked | Source timezone for timestamps. Validate the designator when resolving the offset. |
| [`:html-export-timezone`](info-contract.md#L48) | `#+HTML_EXPORT_TIMEZONE:` | `org-w3ctr-export-timezone` → `nil` | checked | Target timezone for exported dates. Nil uses the source setting. |
| [`:html-timestamp-formats`](info-contract.md#L49) | — | `org-w3ctr-timestamp-formats` → `raw` | checked | Raw Org text, nil, or a pair of date and date-time formats. |
| [`:html-timestamp-format-function`](info-contract.md#L50) | — | `org-w3ctr-timestamp-format-function` → `org-w3ctr-timestamp-default-format-function` | required hook | A required formatter receives TIMESTAMP and INFO and returns a string. |
| [`:html-link-org-files-as-html`](info-contract.md#L51) | — | `org-w3ctr-link-org-files-as-html` → `t` | caller | Rewrite the .org extension in file links. No document switch. |
| [`:html-inline-images`](info-contract.md#L52) | `html-inline-images:` | `org-w3ctr-inline-images` → `t` | flag | On by default. Nil renders body images as links and suppresses figures. The header logo is independent. |
| [`:html-inline-image-rules`](info-contract.md#L53) | — | `org-w3ctr-inline-image-rules` | checked | The options filter checks every link type and regexp pair before parsing, even when images are disabled. Different default extensions. Nil selects Org's default rule. |
| [`:html-extension`](info-contract.md#L54) | — | `org-w3ctr-extension` → `"html"` | checked | Reject a leading dot, slash, backslash or NUL. Internal dots are allowed. Nil keeps the configured extension. An empty string removes the suffix from output names and rewritten .org links. |
| [`:html-external-link-function`](info-contract.md#L55) | — | `org-w3ctr-external-link-function` → `org-w3ctr-external-link-default-function` | required hook | Resolve file search options and cross-file IDs from TYPE, RAW-PATH, PATH, OPTION and INFO. |
| [`:html-todo-kwd-class-prefix`](info-contract.md#L56) | — | `org-w3ctr-todo-kwd-class-prefix` → `""` | caller | Class prefix for TODO keywords. No document switch. |
| [`:html-todo-format-function`](info-contract.md#L57) | — | `org-w3ctr-todo-format-function` → `org-w3ctr-todo-default-format-function` | required hook | Format a TODO keyword separately from the rest of the headline. |
| [`:html-priority-format-function`](info-contract.md#L58) | — | `org-w3ctr-priority-format-function` → `org-w3ctr-priority-default-format-function` | required hook | Format a validated priority value. |
| [`:html-tags-format-function`](info-contract.md#L59) | — | `org-w3ctr-tags-format-function` → `org-w3ctr-tags-default-format-function` | required hook | Format headline tags after visibility filtering. |
| [`:html-tag-class-prefix`](info-contract.md#L60) | — | `org-w3ctr-tag-class-prefix` → `""` | caller | Class prefix for tags. No document switch. |
| [`:html-headline-format-function`](info-contract.md#L61) | — | `org-w3ctr-headline-format-function` → `org-w3ctr-headline-default-format-function` | required hook | Format the bare title, including TODO, priority and tags. See the HTML formatter migration below. |
| [`:html-toplevel-hlevel`](info-contract.md#L62) | — | `org-w3ctr-toplevel-hlevel` → `2` | checked | Integer from 2 through 6. Checked by headline and TOC builders. |
| [`:html-honor-ox-headline-levels`](info-contract.md#L63) | — | `org-w3ctr-honor-ox-headline-levels` → `nil` | caller | Also apply Org's headline depth cutoff. Levels beyond h6 always become list items. |
| [`:html-container`](info-contract.md#L64) | — | `org-w3ctr-container-element` → `"section"` | checked | Accept section, article, aside, nav, div, blockquote, figure, fieldset, search or an ASCII custom element name. Nil selects div. The inner template supplies main. A per-heading HTML_CONTAINER property overrides the option. |
| [`:html-self-link-headlines`](info-contract.md#L65) | `html-self-link-headlines:` | `org-w3ctr-self-link-headlines` → `t` | flag | On by default in W3CTR and off by default in HTML. Nil removes heading self-links while preserving IDs and TOC links. |
| [`:html-heading-format-function`](info-contract.md#L66) | — | `org-w3ctr-heading-format-function` → `org-w3ctr-heading-default-format-function` | required hook | Build the outer heading from HEADLINE, TITLE, level, ID, class and INFO. |
| [`:html-viewport`](info-contract.md#L67) | — | `org-w3ctr-viewport` | checked | Validate the list, entry shape, keys and values before building the viewport meta tag. Keyword and boolean keys are rejected. |
| [`:html-meta-tags`](info-contract.md#L68) | — | `org-w3ctr-meta-tags` → `org-w3ctr-meta-tags-default` | checked | Accept a list or an INFO function producing meta entries. Check entries when building the head. |
| [`:author`](info-contract.md#L69) | `#+AUTHOR:` `space` | `user-full-name` | checked | Overrides Org's parsed AUTHOR with space-joined text. Requires a string or nil when authors are enabled. |
| [`:description`](info-contract.md#L70) | `#+DESCRIPTION:` `newline` | `nil` | raw | Description metadata. Repeated lines join with newlines. |
| [`:keywords`](info-contract.md#L71) | `#+KEYWORDS:` `space` | `nil` | raw | Keyword metadata. Repeated lines join with spaces. |
| [`:html-mathjax-config`](info-contract.md#L72) | — | `org-w3ctr-mathjax-config` | caller | Client MathJax setup as raw head content. No HTML_MATHJAX option parser. |
| [`:html-math-head-function`](info-contract.md#L73) | — | `org-w3ctr-math-head-function` → `org-w3ctr-math-head-default-function` | required hook | Select math setup when math is present. Server renderers supply their own head fragment. |
| [`:html-head`](info-contract.md#L74) | `#+HTML_HEAD:` `newline` | `org-w3ctr-head` → `""` | checked | Raw head content or an INFO function. Checks the input type and result. |
| [`:html-head-extra`](info-contract.md#L75) | `#+HTML_HEAD_EXTRA:` `newline` | `org-w3ctr-head-extra` → `""` | checked | Same contract as HTML_HEAD. Both precede special-block scripts. |
| [`:html-head-include-style`](info-contract.md#L76) | `html-style:` | `org-w3ctr-head-include-style` → `t` | flag | Same `html-style` switch, different plist key and stylesheet. |
| [`:html-link-home`](info-contract.md#L77) | `#+HTML_LINK_HOME:` | `org-w3ctr-link-home` → `""` | raw | Legacy navigation URL. Nil or a string; a non-nil non-string value signals an error when the bar is built. Does not rewrite file links. |
| [`:html-link-up`](info-contract.md#L78) | `#+HTML_LINK_UP:` | `org-w3ctr-link-up` → `""` | raw | Legacy navigation URL. Nil or a string; a non-nil non-string value signals an error when the bar is built. If only one URL is supplied, the legacy bar uses it twice. |
| [`:html-home/up-format`](info-contract.md#L79) | `#+HTML_HOME/UP_FORMAT:` `newline` | `org-w3ctr-home/up-format` | checked | Format string with UP then HOME. Format errors become package errors. Only used on the legacy path. |
| [`:html-link-navbar`](info-contract.md#L80) | `#+HTML_LINK_NAVBAR:` | `org-w3ctr-link-navbar` → `nil` | checked | Org text, parsed Org objects, a vector of URL/name string pairs or nil. Use a vector for pairs. The default formatter parses strings and copies lists; custom formatters receive the value unchanged; body-only exports and disabled navbars skip preparation. |
| [`:html-navbar-objects`](info-contract.md#L81) | `#+HTML_LINK_NAVBAR:` `parse` | `nil` | internal | The default formatter reuses Org's parsed keyword unless a filter changes :html-link-navbar. Supply :html-link-navbar from Lisp. |
| [`:html-navbar-format-function`](info-contract.md#L82) | — | `org-w3ctr-navbar-format-function` → `org-w3ctr-navbar-default-format-function` | optional hook | An INFO function or nil. Nil as the option or the function result omits the entire navigation bar. |
| [`:html-use-cc-badges`](info-contract.md#L83) | `cc-badges:` | `org-w3ctr-use-cc-badges` → `t` | flag | Whether the default license formatter includes badges for applicable licenses. |
| [`:html-license`](info-contract.md#L84) | `license:` | `org-w3ctr-public-license` → `nil` | checked | The default license formatter looks up the symbol in the license table. Nil is a registered choice. |
| [`:html-license-format-function`](info-contract.md#L85) | — | `org-w3ctr-license-format-function` → `org-w3ctr-license-default-format-function` | required hook | Render the license row in the default preamble. |
| [`:html-cc-badges-format-function`](info-contract.md#L86) | — | `org-w3ctr-cc-badges-format-function` → `org-w3ctr-cc-badges-default-format-function` | required hook | Render badges for LICENSE and INFO. Returning nil or an empty string omits the icons. |
| [`:html-include-preamble`](info-contract.md#L87) | `html-preamble:` | `t` | flag | Allow the configured preamble function to run. Nil suppresses the preamble. |
| [`:html-preamble`](info-contract.md#L88) | — | `org-w3ctr-preamble` → `org-w3ctr-preamble-default-function` | optional hook | INFO function or nil, set in Lisp. No HTML_PREAMBLE keyword or language template. |
| [`:html-include-postamble`](info-contract.md#L89) | `html-postamble:` | `t` | flag | Allow the configured postamble function to run. Nil suppresses the postamble. |
| [`:html-postamble`](info-contract.md#L90) | — | `org-w3ctr-postamble` → `org-w3ctr-postamble-default-function` | optional hook | INFO function or nil, set in Lisp. No HTML_POSTAMBLE keyword, auto mode or language template. |
| [`:creator`](info-contract.md#L91) | `#+CREATOR:` | `org-w3ctr-creator-string` | raw | With `creator:t`, the default preamble inserts the creator string as HTML. Nil and blank strings display `[Not Specified]`. |
| [`:html-toc-element`](info-contract.md#L92) | — | `org-w3ctr-toc-element` → `ul` | checked | Only `ul` or `ol` for the TOC list. |
| [`:html-toc-title`](info-contract.md#L93) | — | `org-w3ctr-toc-title` → `"Table of Contents"` | checked | Plain text for the automatic TOC heading. HTML markup is escaped. |
| [`:html-toc-headline-format-function`](info-contract.md#L94) | — | `org-w3ctr-toc-headline-format-function` → `org-w3ctr-toc-headline-default-format-function` | required hook | Render a TOC entry using the temporary TOC backend. |
| [`:html-logo`](info-contract.md#L95) | `#+HTML_LOGO:` | `org-w3ctr-logo` → `nil` | checked | A source string or an Org image link, including a linked image. The HTML_LOGO keyword expands Org macros. Literal Windows drive paths become percent-encoded file URIs. The default renderer ignores the body image switch. |
| [`:html-logo-objects`](info-contract.md#L96) | `#+HTML_LOGO:` `parse` | `nil` | internal | The default formatter reuses Org's parsed keyword unless a filter changes :html-logo. Supply :html-logo from Lisp. |
| [`:html-logo-format-function`](info-contract.md#L97) | — | `org-w3ctr-logo-format-function` → `org-w3ctr-logo-default-format-function` | optional hook | An INFO function or nil. Nil as the option or the function result omits the logo. |
| [`:html-include-fixup-js`](info-contract.md#L98) | `fixup-js:` | `org-w3ctr-include-fixup-js` → `t` | flag | Include the W3C fixup script at the end of the body. |
| [`:html-fixup-js`](info-contract.md#L99) | `#+HTML_FIXUP_JS:` `newline` | `org-w3ctr-fixup-js` → `""` | raw | Raw script fragment. Nil or a string; blank selects the bundled script when enabled, and a non-nil non-string value signals an error when emitted. |
| [`:subtitle`](info-contract.md#L100) | `#+SUBTITLE:` `parse` | `nil` | delegated | Secondary Org string parsed by Org and exported with the title. |
| [`:html-indent`](info-contract.md#L101) | — | `org-w3ctr-indent` → `nil` | caller | Run HTML mode indentation on the final output. No document switch. |

## HTML-only declarations

These keys have no same-name W3CTR declaration. An alternative may cover only part of the HTML behavior.

| HTML key | HTML input | HTML default | Migration |
|---|---|---|---|
| `:html-doctype` | `#+HTML_DOCTYPE:` | `org-html-doctype` → `"xhtml-strict"` | The document shell emits HTML5. There is no doctype, XML declaration or fancy-mode selector. |
| `:html-content-class` | `#+HTML_CONTENT_CLASS:` | `org-html-content-class` → `"content"` | No general shell or div mapping. Use the specific container and heading options where applicable. |
| `:html-html5-fancy` | `html5-fancy:` | `org-html-html5-fancy` → `nil` | The document shell emits HTML5. There is no doctype, XML declaration or fancy-mode selector. |
| `:html-link-use-abs-url` | `html-link-use-abs-url:` | `org-html-link-use-abs-url` → `nil` | No absolute-URL switch. Home and up configure navigation only. |
| `:html-base-directory` | `#+HTML_BASE_DIRECTORY:` | `org-html-base-directory` → `nil` | Use the optional `:base-directory` in the export plist. There is no matching file keyword. |
| `:html-mathjax` | `#+HTML_MATHJAX:` `space` | `""` | Select a math mode with `tex:`. Client setup uses `:html-mathjax-config` and `:html-math-head-function`. No direct mapping. |
| `:html-equation-reference-format` | `#+HTML_EQUATION_REFERENCE_FORMAT:` `t` | `org-html-equation-reference-format` → `"\\eqref{%s}"` | No equivalent image-generation or equation-reference template option. |
| `:html-head-include-default-style` | `html-style:` | `org-html-head-include-default-style` → `t` | The same `html-style:` switch maps to `:html-head-include-style`. |
| `:html-head-include-scripts` | `html-scripts:` | `org-html-head-include-scripts` → `nil` | The W3C fixup script has its own `fixup-js:` switch. It serves a different purpose. |
| `:html-allow-name-attribute-in-anchors` | `html-allow-name-attribute-in-anchors:` | `org-html-allow-name-attribute-in-anchors` → `nil` | Use explicit CUSTOM_ID and NAME. ID generation and collision checks are backend policies. |
| `:html-divs` | — | `org-html-divs` | No general shell or div mapping. Use the specific container and heading options where applicable. |
| `:html-footnote-format` | `#+HTML_FOOTNOTE_FORMAT:` | `org-html-footnote-format` → `"<sup>%s</sup>"` | Replace the reference format with `:html-footnote-wrapper`, a prefix/suffix pair. |
| `:html-footnotes-section` | `#+HTML_FOOTNOTES_SECTION:` `newline` | `org-html-footnotes-section` | Set `:html-footnote-section-title` for the heading only. The section structure is fixed. |
| `:html-format-drawer-function` | — | `org-html-format-drawer-function` | No matching formatter hook. |
| `:html-format-headline-function` | — | `org-html-format-headline-function` → `org-html-format-headline-default-function` | Use `:html-headline-format-function` for title contents. Check its six arguments and the separate outer heading hook. |
| `:html-format-inlinetask-function` | — | `org-html-format-inlinetask-function` → `org-html-format-inlinetask-default-function` | No matching formatter hook. |
| `:html-infojs-options` | — | `org-html-infojs-options` | No built-in InfoJS integration. |
| `:html-infojs-template` | `#+HTML_INFOJS_TEMPLATE:` `newline` | `org-html-infojs-template` | No built-in InfoJS integration. |
| `:html-latex-image-options` | — | `org-html-latex-image-options` | No equivalent image-generation or equation-reference template option. |
| `:html-mathjax-options` | — | `org-html-mathjax-options` | Select a math mode with `tex:`. Client setup uses `:html-mathjax-config` and `:html-math-head-function`. No direct mapping. |
| `:html-mathjax-template` | `#+HTML_MATHJAX_TEMPLATE:` `newline` | `org-html-mathjax-template` | Select a math mode with `tex:`. Client setup uses `:html-mathjax-config` and `:html-math-head-function`. No direct mapping. |
| `:html-metadata-timestamp-format` | `#+HTML_METADATA_TIMESTAMP_FORMAT:` | `org-html-metadata-timestamp-format` → `"%Y-%m-%d %a %H:%M"` | Timestamp rendering and preamble metadata are separate. No single metadata format option. |
| `:html-postamble-format` | — | `org-html-postamble-format` | Use an INFO function for the corresponding preamble or postamble. |
| `:html-preamble-format` | — | `org-html-preamble-format` | Use an INFO function for the corresponding preamble or postamble. |
| `:html-prefer-user-labels` | `html-prefer-user-labels:` | `org-html-prefer-user-labels` → `nil` | Use explicit CUSTOM_ID and NAME. ID generation and collision checks are backend policies. |
| `:html-table-align-individual-fields` | `html-table-align-individual-fields:` | `org-html-table-align-individual-fields` → `t` | No configurable table template. Explicit attributes can change attributes, not table structure. |
| `:html-table-caption-above` | `html-table-caption-above:` | `org-html-table-caption-above` → `t` | No configurable table template. Explicit attributes can change attributes, not table structure. |
| `:html-table-data-tags` | — | `org-html-table-data-tags` | No configurable table template. Explicit attributes can change attributes, not table structure. |
| `:html-table-header-tags` | — | `org-html-table-header-tags` | No configurable table template. Explicit attributes can change attributes, not table structure. |
| `:html-table-use-header-tags-for-first-column` | `html-table-use-header-tags-for-first-column:` | `org-html-table-use-header-tags-for-first-column` → `nil` | No configurable table template. Explicit attributes can change attributes, not table structure. |
| `:html-use-infojs` | `html-use-infojs:` | `org-html-use-infojs` → `when-configured` | No built-in InfoJS integration. |
| `:html-validation-link` | `#+HTML_VALIDATION_LINK:` `newline` | `org-html-validation-link` | Add a validation link in a custom postamble if needed. |
| `:html-table-attributes` | — | `org-html-table-default-attributes` | No configurable table template. Explicit attributes can change attributes, not table structure. |
| `:html-table-row-open-tag` | `#+HTML_TABLE_ROW_OPEN_TAG:` `newline` | `org-html-table-row-open-tag` → `"<tr>"` | No configurable table template. Explicit attributes can change attributes, not table structure. |
| `:html-table-row-close-tag` | `#+HTML_TABLE_ROW_CLOSE_TAG:` `newline` | `org-html-table-row-close-tag` → `"</tr>"` | No configurable table template. Explicit attributes can change attributes, not table structure. |
| `:html-xml-declaration` | `#+HTML_XML_DECLARATION:` `newline` | `org-html-xml-declaration` | The document shell emits HTML5. There is no doctype, XML declaration or fancy-mode selector. |
| `:html-wrap-src-lines` | `html-wrap-src-lines:` | `org-html-wrap-src-lines` → `nil` | No matching wrap-lines switch. Source rendering and highlighting have their own controls. |
| `:html-klipsify-src` | — | `org-html-klipsify-src` → `nil` | No built-in Klipse integration. Client highlighting does not execute the example. |
| `:html-klipse-css` | — | `org-html-klipse-css` | No built-in Klipse integration. Client highlighting does not execute the example. |
| `:html-klipse-js` | — | `org-html-klipse-js` | No built-in Klipse integration. Client highlighting does not execute the example. |
| `:html-klipse-selection-script` | — | `org-html-klipse-selection-script` | No built-in Klipse integration. Client highlighting does not execute the example. |
| `:infojs-opt` | `#+INFOJS_OPT:` | `nil` | No built-in InfoJS integration. |
| `:latex-header` | `#+LATEX_HEADER:` `newline` | `nil` | Use `#+HTML_LATEX:` for MathJax definitions. Keep LaTeX package imports in `#+LATEX_HEADER:`. |

<!-- END GENERATED -->

## Output differences beyond option keys

- **Footnotes.** `org-w3ctr-footnote-wrapper` is a pair of raw HTML
  fragments. The default title is escaped text in
  `<section id="references">`. A complete HTML footnote template will
  not fit either setting.
- **Navigation and links.** The default legacy bar emits
  `<nav id="navbar">`. Both `org-w3ctr-link-navbar` and
  `:html-link-navbar` accept Org text, parsed Org objects, a vector
  such as `[("../index.html" . "Home")]`, or nil. An empty
  `#+HTML_LINK_NAVBAR:` overrides those settings and selects the
  legacy Home/Up links. Setting `org-w3ctr-navbar-format-function` to
  nil also disables legacy navigation. For repeated `#+HTML_LINK_NAVBAR:`
  keywords, the default formatter uses all occurrences. A custom
  formatter receives the first value in `:html-link-navbar`.
  The home URL does not rewrite file links. A custom file or cross-file
  ID resolver receives the path from Org separately from the encoded
  URL. With the defaults, `[[file:./some page.org::#jump]]` supplies
  `./some page.org` as RAW-PATH, `./some%20page.html` as PATH and
  `#jump` as OPTION.
- **Special blocks.** On the built-in path, explicit attributes replace
  the default type class. Include the desired class in the supplied
  attributes if you want to keep it.
- **Examples and source blocks.** Explicit `#+attr__:` or `#+attr_html:`
  attributes replace the default attribute list. Omitting `example`
  also drops the W3C frame and counter. Use `#+attr__: [example foo]`
  to keep both classes. A captioned source block gets the automatic
  `example` class only in the absence of explicit attributes.
- **Headlines.** `:html-headline-format-function` receives TODO,
  TODO-TYPE, PRIORITY, TEXT, TAGS and INFO. TODO and TEXT already
  contain HTML. Escape the raw strings in TAGS when inserting them.
  The outer heading formatter receives the resulting TITLE as HTML,
  the container's literal ID and the normalized class names. Encode
  ID once with `url-hexify-string` when building a self-link.
  `tags:not-in-toc` suppresses tags in the TOC. The h6 ceiling always applies.
- **Math.** Both MathJax paths read `#+HTML_LATEX:` lines in source order.
  Client mode inserts the definitions before the visible title. Server
  mode sends them with the body batch and with each independent formula
  in the document title, subtitle and default navbar. These fields cannot
  reference body equations or define equation targets in server modes.
  W3CTR ignores `#+LATEX:` lines intended for `ox-latex`.

## Inline markup

The two backends share the key `:html-text-markup-alist`. W3CTR uses
`(TYPE . (PREFIX . SUFFIX))` for each wrapper. Both parts are raw HTML
strings. This example replaces the bold wrapper and suppresses the
underline wrapper while keeping all other defaults.

```elisp
(require 'ox-w3ctr)
(let ((org-w3ctr-text-markup-alist (copy-tree org-w3ctr-text-markup-alist)))
  (setf (alist-get 'bold org-w3ctr-text-markup-alist) '("<strong>" . "</strong>")
        (alist-get 'underline org-w3ctr-text-markup-alist) nil)
  (org-export-string-as "*bold* _plain_ /italic/" 'w3ctr t))
```

Each of `bold`, `code`, `italic`, `strike-through`, `underline` and
`verbatim` may appear at most once. The options filter rejects unknown
and repeated keys even in documents that use no markup. If you previously
prepended overrides to the defaults, update a copy as shown above.

A missing entry or a nil value leaves the content unwrapped.
Code and verbatim text undergo HTML escaping once.
Bold, italic, underline and strike-through preserve the HTML already
produced by their nested objects.

To migrate a format string, split it at the single `%s` and replace
escaped `%%` with `%` in each part. All percent signs are literal in the
new pair. The content appears exactly once. Formats that duplicated or
discarded the content have no equivalent wrapper. An old string value
signals `org-w3ctr-error` when the corresponding markup is used.

## Validation findings

The options filter checks `html-inline-images`, `html-self-link-headlines`,
`html-style`, `cc-badges`, `html-preamble`, `html-postamble` and `fixup-js`
on every export, including body-only output and documents without a
license. Only `t` and `nil` are valid, including for Lisp overrides of
these boolean keys. A subtree's `EXPORT_OPTIONS` property can override
the document's switches.
Other checks run when the relevant consumer needs the option. For example,
an unknown math mode may go unnoticed in a document without math.

| Input or condition | Observed result |
|---|---|
| `fontify:typo` with an Emacs Lisp source block, or `tex:typo` with a formula | `org-w3ctr-error` for the unknown method or mode. |
| `license:typo` with the default preamble | `org-w3ctr-error` for the unknown license. |
| `:html-toplevel-hlevel 9` with a normal heading | `org-w3ctr-error` for the level. |
| `#+HTML_HOME/UP_FORMAT: %s%s%s` with an up link | The legacy formatter wraps the bad format in `org-w3ctr-error`. |
| `html-style:typo`, `cc-badges:typo` or `fixup-js:typo` | `org-w3ctr-error` identifies the switch and value before the template runs. |
| `html-preamble:ignore` or `html-postamble:auto` | `org-w3ctr-error` rejects non-boolean values even when exporting the body alone. |
| Non-callable custom math formatter or special-block head function, with that path active | `org-w3ctr-error` identifies the option and value. Errors from a valid callback propagate unchanged. |
| Legacy bold value `"<b>%s</b>"` or a pair with a non-string part | `org-w3ctr-error` identifies the option, markup type and invalid wrapper. |
| Image rule with regexp `"["` and a file image | `org-w3ctr-error` identifies the offending rule and regexp error. |

## Preamble metadata

The default preamble follows `org-export-with-date` and
`org-export-with-creator`. The standard settings are `date:t creator:nil`.
Setting `#+CREATOR:` specifies the value. Use `#+OPTIONS: creator:t`
to display it. An enabled row with a missing date or blank creator shows
`[Not Specified]`. A disabled row is omitted entirely.

The last-modified row, license, generator meta tag and postamble are
independent of these switches. Custom preambles still receive the date
and creator in INFO.

## Decisions still open

Review the document inputs for the remaining templates. The legacy
home/up format has a document keyword and a separate navbar function.
Timestamp formats have time-specific directives and an existing formatter
hook. Plain titles, separators and HTML fragments take no substitution
arguments.

## Regeneration

Run from the repository root with the intended Org version on the load path.
Refresh the INFO contract first if the source changed.

```sh
emacs --batch -L . -l tools/doc/gen-info-contract.el -- --check
emacs --batch -L . -l tools/doc/gen-option-compatibility.el
emacs --batch -L . -l tools/doc/gen-option-compatibility.el -- --check
```

The [generator](../tools/doc/gen-option-compatibility.el) reads the two registered
backends, verifies coverage and uniqueness of the reviewed keys, and
checks the reader links against the INFO contract. The check compares the
generated tables, including displayed defaults. Review behavioral notes
and rerun the examples after changing consumers. The check does not infer
behavior from code or compare undisplayed values inside large defaults.
