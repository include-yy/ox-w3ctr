# ox-w3ctr — Org export backend for W3C TR CSS style

<img align="right" src="assets/logo-badge.svg" alt="ox-w3ctr" height="84">

Based on Org-mode's `ox-html.el` and the CSS of W3C Technical Report [tr-design](https://github.com/w3c/tr-design)'s `base.css`.

## Status

| Emacs Version      |       30.1 |       31.1 |  32.1 |
| ------------------ | ---------: | ---------: | ----: |
| Package Version    |        0.2 |        0.3 |   0.4 |
| Emacs Release Date | 2025-02-23 | 2026-08-24 | 2027? |

The Emacs Version and Emacs Release Date rows are release milestones:
each package version corresponds to the release time of the Emacs
version in its column, not to a minimum supported Emacs version.  The
development branch requires Emacs 32.0.50; see the [package header](ox-w3ctr.el)
for the current requirement.

The mainline refactoring from `ox-html` is complete and the package is
already largely usable; remaining work is incremental refinement toward
version 0.4, which I plan to release when Emacs 32.1 comes out.

When version 0.4 is released, the package should no longer introduce
breaking changes, and Emacs 32.1 will be the minimum supported
version. In a sense, 0.4 will be the first official release.

### Upgrading to 0.4

W3CTR's buffer, file and region commands now follow `org-export-use-babel`
(default `t`). Org can process source block headers and evaluate code
during export. To skip Babel for a synchronous export, bind
`org-export-use-babel` to `nil` around the command. For asynchronous
exports, configure it in the exporting Emacs process. The separate
`org-w3ctr-allow-eval` setting still controls W3CTR's Lisp export forms.

Move MathJax definitions from `#+LATEX:` to `#+HTML_LATEX:`. Leave raw
LaTeX intended for `ox-latex` under `#+LATEX:`. W3CTR ignores those lines.
Client and server MathJax both read the new keyword in source order.

```org
#+HTML_LATEX: \newcommand{\R}{\mathbb{R}}
#+HTML_LATEX: \newcommand{\RR}{\R \times \R}

The point \(p \in \RR\) lies in the plane.
```

W3CTR now reads two more `ox-html` switches, `html-inline-images:` (default `t`)
and `html-self-link-headlines:` (default `t`). To export images as links
and omit heading self-links, use

```org
#+OPTIONS: html-inline-images:nil html-self-link-headlines:nil
```

You can set either switch independently. Heading IDs and table of
contents links still work when heading self-links are off. The default
logo formatter still displays an explicit `#+HTML_LOGO:` image when
inline images are off.

`org-w3ctr-toc-title` now takes plain text, like the footnote section
title. Use a literal `&` in place of `&amp;`. HTML tags appear as text.

`html-preamble:` (default `t`) and `html-postamble:` (default `t`) on a
`#+OPTIONS:` line now accept only `t` and `nil`. Omit a switch or use `t`
to keep the Lisp configuration. Use `nil` to suppress that part of the
page. Set the rendering functions in Lisp through `org-w3ctr-preamble`
and `org-w3ctr-postamble`.

`org-w3ctr-text-markup-alist` now uses literal HTML prefix and suffix
pairs, like `org-w3ctr-footnote-wrapper`. Change `(bold . "<strong>%s</strong>")`
to `(bold . ("<strong>" . "</strong>"))`. Write a literal percent sign
as `%`. Each markup type may appear only once. See [inline markup](doc/option-compatibility.md#inline-markup)
for how to override individual entries while preserving the other defaults.

In the default preamble, `date:` (default `t`) controls the publication
date and `creator:` (default `nil`) controls the creation tools row.
Use `#+OPTIONS: creator:t` to restore the creation tools row, or set
`org-export-with-creator` to `t` for all documents.

For [required function options](doc/option-compatibility.md#function-options),
omit the export plist key to use the configured function. An explicit
`nil` now signals `org-w3ctr-error` when the function is needed. For
example, remove `:html-todo-format-function nil` to use the configured
formatter, or set `#+OPTIONS: todo:nil` to hide TODO keywords.

To keep the ¶ self-link on a captioned source block or a built-in
`note` or `issue` block that previously had one, add `:self-link t`
to its opening line, for example `#+begin_src sh :self-link t`.
The link uses the block's exported id. Example blocks still accept
`#+name:` as a link target, but no longer display a ¶ self-link.

## Install and Use

For the development branch, use Emacs 32.0.50 or later with an Org
build that provides `org-export-file-relative-name-maybe`. See the
[package header](ox-w3ctr.el) for the current Emacs requirement.

Download this repo and add it to `load-path`, or use `package-vc`.

```text
M-x package-vc-install https://github.com/include-yy/ox-w3ctr RET
```

After installation and load, use `C-c C-e w o` to export an Org buffer
to an HTML file. See more information from docstrings and comments (at
least now).

To suppress the HTML ID on a named block, write `#+ATTR_HTML: :id nil`.
Org also treats a bare `:id` as omitted. The explicit `nil` makes the
intent clear. A block with its ID suppressed cannot be a link target.

The Node helper in `jstools/` is optional. It renders math for the
`mathml-by-mathjax` and `svg-by-mathjax` modes and highlights code for
the `shiki` engine. It needs `node` on `exec-path` and its packages:

```sh
cd jstools && npm ci
```

### Remove zero-width spaces from plain text

If you use U+200B to separate Org markup from adjacent text, enable
this filter for a synchronous export. Org parses the markup first.

```elisp
(let ((org-export-filter-plain-text-functions
       (cons #'org-w3ctr-strip-zero-width-space
             org-export-filter-plain-text-functions)))
  (org-w3ctr-export-to-html))
```

The filter removes every U+200B in plain text, including intentional
line break opportunities. It leaves other Unicode characters, code,
raw HTML and link destinations intact. It is off by default. Registering
it globally affects other Org backends too.

## Check an export

See the [tool index](tools/README.md) for documentation generators, static
checks, corpus comparisons and tests for the tools themselves.

From the repository root, use Emacs with libxml support to check a
saved HTML file or to export and check the [element specification](doc/element-spec.org).

```sh
emacs --batch -Q -l tools/html/w3ctr-html-check.el -f w3ctr-html-check-batch page.html
emacs --batch -L . -l tools/doc/check-element-spec.el
```

The [checker](tools/html/w3ctr-html-check.el) checks duplicate IDs, same-document
fragment links, explicit end tags and selected nesting rules. It reads
the serialized HTML without running scripts. The second command writes
`scratch/_demos/element-spec.html` after verifying the live examples.

## Check the user guides

Run the [documentation checker](tools/doc/check-user-docs.el) in a fresh
Emacs process. It checks the INFO contract and option comparison first,
then the names, option examples and marked defaults in this README,
the [highlighting guide](doc/fontify.org), the [Lisp export guide](doc/lisp-export.org)
and the [element specification](doc/element-spec.org).

```sh
emacs --batch -L . -l tools/doc/check-user-docs.el
emacs --batch -L . -l tools/doc/check-user-docs-tests.el -f ert-run-tests-batch-and-exit
```

Use a trailing colon for switch names. Mark the name and the default
separately, as in `fontify:` (default `font-lock`). The checker reads
examples as data. Free-form descriptions still need review.

## `TODO` list

- [x] Totally Refactor from ox-html.
- [ ] Fully detailed documentation.
- [ ] A friendly introductory video.
- [ ] CI/CD support.

For the detailed backlog, highlighting pipeline, stylesheet lineage, and
design notes, see [TODO.md](TODO.md), [doc/fontify.org](doc/fontify.org),
[doc/stylesheet.md](doc/stylesheet.md), and [doc/design-notes.md](doc/design-notes.md).
