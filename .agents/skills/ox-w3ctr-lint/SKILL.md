---
name: ox-w3ctr-lint
description: Run the cheap static checks on ox-w3ctr.el — strict byte-compile, checkdoc, section dependency cycles, the (pure t) call-graph scan, ftype gaps, the non-ASCII scan, and indentation. Use on any change, before the heavier corpus verification.
---

# Static checks on ox-w3ctr

Cheap checks from the repo root; each catches a class the ERT suite
cannot.  Run them on any change, before the heavier corpus verification
(the `ox-w3ctr-verify` skill).

| Script | Checks |
|---|---|
| `strict-compile.el` | byte-compile with `byte-compile-error-on-warn` and `byte-compile-warnings` at `t`; any warning fails |
| `checkdoc.el` | checkdoc over `ox-w3ctr.el` |
| `section-deps.el` | cross-section references to later definitions and dependency cycles, with source locations |
| `pure-scan.el` | a call-graph scan for `(pure t)` functions reaching `t--pget`/`t--pput` (AGENTS.md forbids it) |
| `scan-ftype.el` | counts the functions lacking `(declare (ftype ...))` |
| `scan-nonascii.el` | flags non-ASCII characters in `ox-w3ctr.el` outside the one whitelisted glyph (the back-to-top ↑, rendered HTML content) |
| `indent-check.el FILE` | lines `indent-region` would change; **LOADs FILE first** (see `../ox-w3ctr-verify/references/checker-design.md`) |

## Workflow

```bash
emacs --batch -L . -l tools/lint/strict-compile.el
emacs --batch -L . -l tools/lint/checkdoc.el
emacs --batch -Q  -l tools/lint/section-deps.el -- ox-w3ctr.el
emacs --batch -L . -l tools/lint/indent-check.el ox-w3ctr.el
emacs --batch -L . -l tools/lint/indent-check.el ox-w3ctr-tests.el
emacs --batch -Q  -l tools/lint/pure-scan.el        # no VIOLATION line
emacs --batch -Q  -l tools/lint/scan-ftype.el
emacs --batch -Q  -l tools/lint/scan-nonascii.el    # NON-ASCII-OK
```

Run these commands from the repository root. See the [tool index](../../../tools/README.md).

The section check identifies each `;;;;` section by its enclosing `;;;`
part and title. A definition directly under a part belongs to that part.
Each dependency between sections must point to an earlier section,
including across major parts. Within a section either definition order
is allowed. A violation prints `SECTION-ORDER` with one source location
per offending section pair and exits with status 1. If a cycle exists,
`SECTION-CYCLE` also shows the complete path around one cycle. Check
the ownership of shared helpers before moving transcoders or changing
the backend registration order.

The scanner reads source without macro expansion. It includes named
function values, variable references and constant initializers. Backend
registration, user-selectable Custom callbacks and dynamic dispatch
through Org are entry points outside this graph.
