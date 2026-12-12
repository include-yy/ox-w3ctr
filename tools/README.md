# ox-w3ctr development tools

Run these commands from the repository root in fresh batch Emacs processes.
The examples use Bash. Only the tests and development tools load files from
this directory. The exporter has no runtime dependency on them.

| Task | Start here |
|---|---|
| Check an Org export or a saved HTML page | [HTML and Element Spec](#html-and-element-spec) |
| Refresh a reference table or check the guides | [Documentation](#documentation) |
| Check an Elisp change | [Static checks](#static-checks) |
| Compare revisions or exports | [Verification](#verification) |
| Change a checker | [Tool tests](#tool-tests) |

## HTML and Element Spec

[check-element-spec.el](doc/check-element-spec.el) exports the live examples in
[Element Spec](../doc/element-spec.org), checks transcoder coverage and
validates the resulting HTML. [w3ctr-html-check.el](html/w3ctr-html-check.el)
also runs independently on saved HTML. It checks IDs, fragment links, tag
closures and selected nesting rules with Emacs's libxml support. It does
not execute JavaScript.

```sh
emacs --batch -L . -l tools/doc/check-element-spec.el
emacs --batch -Q -l tools/html/w3ctr-html-check.el -f w3ctr-html-check-batch scratch/_demos/element-spec.html
```

## Documentation

Each generator checks its table with `-- --check`. Omit those two arguments
to update the generated region. Refresh the INFO contract before the option
comparison, which reads it.

| Generator | Output |
|---|---|
| [gen-info-contract.el](doc/gen-info-contract.el) | [INFO reads and writes](../doc/info-contract.md) |
| [gen-option-compatibility.el](doc/gen-option-compatibility.el) | [Option comparison](../doc/option-compatibility.md) |
| [gen-external-dependencies.el](doc/gen-external-dependencies.el) | [External dependencies](../doc/external-dependencies.md) |

[check-user-docs.el](doc/check-user-docs.el) runs the first two drift checks
and checks the names, examples and marked defaults in the user guides.
Run the external dependency check separately.

```sh
emacs --batch -L . -l tools/doc/check-user-docs.el
emacs --batch -L . -l tools/doc/gen-external-dependencies.el -- --check
```

## Static checks

| Script | What to inspect |
|---|---|
| [strict-compile.el](lint/strict-compile.el) | Builds `ox-w3ctr.elc` with warnings treated as errors. |
| [checkdoc.el](lint/checkdoc.el) | Docstring diagnostics. |
| [section-deps.el](lint/section-deps.el) | References to later sections and cycles. |
| [indent-check.el](lint/indent-check.el) | Lines that reindentation would change. It loads the input file first. |
| [pure-scan.el](lint/pure-scan.el) | Any `VIOLATION` where a pure function reaches an INFO accessor. |
| [scan-ftype.el](lint/scan-ftype.el) | Missing function type declarations. |
| [scan-nonascii.el](lint/scan-nonascii.el) | Unexpected non-ASCII characters in the exporter. |

```sh
emacs --batch -L . -l tools/lint/strict-compile.el
emacs --batch -L . -l tools/lint/checkdoc.el
emacs --batch -Q -l tools/lint/section-deps.el -- ox-w3ctr.el
emacs --batch -L . -l tools/lint/indent-check.el ox-w3ctr.el
emacs --batch -L . -l tools/lint/indent-check.el ox-w3ctr-tests.el
emacs --batch -Q -l tools/lint/pure-scan.el
emacs --batch -Q -l tools/lint/scan-ftype.el
emacs --batch -Q -l tools/lint/scan-nonascii.el
```

Follow with the [exporter ERT suite](../AGENTS.md#running-the-tests).

## Verification

### Source comparisons

[verify-forms.el](verify/verify-forms.el) compares top-level definitions.
[verify-options.el](verify/verify-options.el) compares backend option entries.
Both ignore ordering. Inspect the printed differences when checking a reorder.

```sh
mkdir -p scratch
git show HEAD:ox-w3ctr.el > scratch/old.el
emacs --batch -Q -l tools/verify/verify-forms.el scratch/old.el ox-w3ctr.el
emacs --batch -Q -l tools/verify/verify-options.el scratch/old.el ox-w3ctr.el
```

### Exports

Use trusted Org files. Ordinary exports follow Org's Babel settings.
[verify-html.el](verify/verify-html.el) checks a single document or a corpus.
[verify-metamorphic.el](verify/verify-metamorphic.el) disables Babel and
compares the original bytes across repeat exports, an intervening document
and a fast read. It saves mismatches under `scratch/build/metamorphic/`.
[dump-export.el](verify/dump-export.el) writes a normalized copy for diffing.
[e2e.el](verify/e2e.el) checks TeX normalization, MathML, SVG and a full
MathJax export. Install the [Node helper](../jstools/) dependencies first
with `(cd jstools && npm ci)`.

```sh
DOC=doc/lisp-export.org emacs --batch -L . -L tools/verify -l verify-html
DOC=doc/element-spec.org OTHER_DOC=doc/lisp-export.org \
  emacs --batch -L . -L tools/verify -l verify-metamorphic
mkdir -p scratch
ORG=doc/lisp-export.org OUT=scratch/out.html emacs --batch -L . -L tools/verify -l dump-export
emacs --batch -L . -L tools/verify -l e2e
```

### Corpus and cache measurements

[verify-corpus.el](verify/verify-corpus.el) exports each numbered
`DRAFTS/*/index.org`, validates the original HTML and prints raw and normalized
hashes. [verify-oinfo.el](verify/verify-oinfo.el) measures a single target
relative to `DRAFTS`, including cache retention after an aborted export.
[bench-oinfo.el](verify/bench-oinfo.el) times individual lookups using
`2025-01-19-monads/index.org` from the maintainer's corpus.
[env-md.el](verify/env-md.el) reads optional machine settings. Explicit
environment variables work without a local `.agents/env.md`.

```sh
DRAFTS=../drafts emacs --batch -L . -L tools/verify -l verify-corpus
DRAFTS=../drafts TARGET=2026-01-01-gv-history/index.org OINFO=on \
  emacs --batch -L . -L tools/verify -l verify-oinfo
DRAFTS=../drafts OINFO=on emacs --batch -L . -L tools/verify -l bench-oinfo
```

For separate builds, set `VERIFY="$PWD/tools/verify"` at the repository root.
From each build directory use `-L . -L "$VERIFY"` and an absolute `DRAFTS`.
`OINFO` labels the output. The cache setting is fixed at compile time.
See the [corpus recipe](../.agents/skills/ox-w3ctr-verify/references/harness.md)
for build steps and comparison rules.

## Tool tests

Keep ERT tests beside the tool they exercise. Run each suite separately.

- [Guide tests](doc/check-user-docs-tests.el) introduce errors in temporary copies.
- [HTML tests](html/w3ctr-html-check-tests.el) cover valid and malformed markup.
- [Verification tests](verify/verify-tests.el) use a checked-in document for
  the benchmark, exercise invalid cache entries and reject a broken TeX
  normalizer. Only the live MathJax test needs the Node helper.

```sh
emacs --batch -L . -l tools/doc/check-user-docs-tests.el -f ert-run-tests-batch-and-exit
emacs --batch -Q -L tools/html -l w3ctr-html-check-tests -f ert-run-tests-batch-and-exit
emacs --batch -L . -L tools/verify -l verify-tests -f ert-run-tests-batch-and-exit
```
