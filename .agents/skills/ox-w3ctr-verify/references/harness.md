# Corpus harness (shipped build; the nil flavour only for OINFO changes)

The scripts live in `scripts/` next to this file; the build and its
outputs go to `scratch/build/` (gitignored, like all of `scratch/`).  They check
whole exports against a corpus of real documents.

| Script | Checks |
|---|---|
| `verify-oinfo.el` | cache transparency (ON vs OFF hashes), per-key lookup counts, keys never touched, retention (a full export leaves no INFO in the caches, an aborted one does, the opt-in `org-w3ctr-oinfo-cleanup-before-export` hook clears it), 20 single-run timings |
| `verify-html.el` | Check one trusted Org file with `DOC` or a corpus with `DRAFTS`. Uses the same structural checks as `verify-corpus.el` and omits the hashes. |
| `verify-corpus.el` | Export once per document, check the original HTML, report raw and normalized hashes, and fail on any error. |
| `bench-oinfo.el` | `t--pget` vs `plist-get` on a real INFO plist captured from an export: it times `(funcall 'closure info)`, which is what the inlined call site compiles into, so no compilation step is needed |
| `dump-export.el` | export one document to a file, for diffing two builds |
| `e2e.el` | a real `org-export-string-as` through MathJax, expecting `<math>`; needs the node helper |

## Independent HTML checks

The [checker](../../../../doc/w3ctr-html-check.el) runs in Emacs with
libxml support. From the repository root, check a saved UTF-8 document
or run the standalone tests.

```sh
emacs --batch -Q -l doc/w3ctr-html-check.el -f w3ctr-html-check-batch page.html
emacs --batch -Q -L doc -l w3ctr-html-check-tests -f ert-run-tests-batch-and-exit
```

The HTML parser supplies element attributes, including decoded entities.
The XML parser reads a tag-only projection with explicit closures for
HTML void elements. This preserves relationships that HTML recovery can
erase, such as a second anchor inside a link or a div inside a paragraph.
The checker expects W3CTR's explicit closing tags. It checks selected
nesting rules and ignores scripts' runtime effects, including client
MathJax. Use original IDs for validation. Normalization applies to the
comparison hash only.

`PARSE`, `DUPID`, `UNRESOLVED`, `NESTING` and `ERROR` identify failed
documents. Line numbers refer to the generated HTML. The harness prints
the summary and exits with a nonzero status for any failure. It also
fails on an empty corpus or a missing input file.

## Recipe (bash; `$EMACS` = your emacs)

```bash
cd <repo>
SKILLDIR="$PWD/.agents/skills/ox-w3ctr-verify/scripts"
# NB: this wipes scratch/build, including the previous run's outputs; copy
# anything you want to compare against (e.g. `cp scratch/build/*.txt /tmp/`).
rm -rf scratch/build && mkdir -p scratch/build/on
cp ox-w3ctr.el scratch/build/on/; cp -r assets scratch/build/on/
mkdir -p scratch/build/on/jstools; cp jstools/index.js jstools/package*.json scratch/build/on/jstools/
(cd scratch/build/on && "$EMACS" --batch -L . --eval '(byte-compile-file "ox-w3ctr.el")')
# Byte-compile output must be warning-free — treat a warning as a finding
# (2026-09: a stray-declare warning exposed a truncated docstring that had
# silently disabled a function's ftype check).  Keep it on the terminal;
# do not redirect it away.

DRAFTS=/path/to/drafts/ TARGET=2026-01-01-gv-history/index.org
(cd scratch/build/on && DRAFTS="$DRAFTS" TARGET="$TARGET" OINFO=on \
   "$EMACS" --batch -L . -L "$SKILLDIR" -l verify-oinfo > ../oinfo-on.txt 2>/dev/null)
(cd scratch/build/on && DRAFTS="$DRAFTS" OINFO=on \
   "$EMACS" --batch -L . -L "$SKILLDIR" -l verify-corpus > ../corpus-on.txt 2>/dev/null)
grep '^RESULT' scratch/build/corpus-on.txt   # expect zero errors, duplicate IDs, unresolved links and nesting violations

# Self-check on the checker: the same build twice must agree on norm=.
(cd scratch/build/on && DRAFTS="$DRAFTS" OINFO=on \
   "$EMACS" --batch -L . -L "$SKILLDIR" -l verify-corpus > /tmp/corpus-on-2.txt 2>/dev/null)
diff <(grep '^BATCH ' scratch/build/corpus-on.txt | awk '{print $2, $4}' | sort) \
     <(grep '^BATCH ' /tmp/corpus-on-2.txt     | awk '{print $2, $4}' | sort)

# `hash=' is the raw export and moves between runs for a document that holds
# anonymous elements — the `refs=' column says which ones (4 of the 57 today).
# Never diff raw hashes; diff `norm=' (timestamp and those ids normalized).

# the micro benchmark (best of three runs per key; it compares the cache
# against plist-get inside one build, so the shipped build is enough)
(cd scratch/build/on && DRAFTS="$DRAFTS" OINFO=on \
   "$EMACS" --batch -L . -L "$SKILLDIR" -l bench-oinfo)   # MICRO-REAL lines

# one document to a file, for diffing the two builds
(cd scratch/build/on && ORG="$DRAFTS$TARGET" OUT="$PWD/dump.html" \
   "$EMACS" --batch -L . -L "$SKILLDIR" -l dump-export)
```

Run the recipe as written.  If something is missing, add it to this skill's
`scripts/` — a wrapper written elsewhere drifts from the recipe, and the
next run then has to rediscover what it did (2026-09: five such wrappers,
three extra corpus passes, and a raw-hash baseline that could not work).

Each script exports the corpus once per run, so the two above cost two passes,
~10 s each.  Keep your edits together and run this once at the end rather than
after every edit.

```bash
# Cache transparency — only when the change is to OINFO itself.  Build the
# nil flavour and diff the norm= columns; that is the whole point of it.
mkdir -p scratch/build/off
for p in assets jstools; do cp -r "scratch/build/on/$p" scratch/build/off/; done
cp ox-w3ctr.el scratch/build/off/
(cd scratch/build/off && "$EMACS" --batch -L . \
   --eval '(setq org-w3ctr-oinfo-enabled nil)' --eval '(byte-compile-file "ox-w3ctr.el")')
(cd scratch/build/off && DRAFTS="$DRAFTS" OINFO=off \
   "$EMACS" --batch -L . -L "$SKILLDIR" -l verify-corpus > ../corpus-off.txt 2>/dev/null)
diff <(grep '^BATCH ' scratch/build/corpus-on.txt  | awk '{print $2, $4}' | sort) \
     <(grep '^BATCH ' scratch/build/corpus-off.txt | awk '{print $2, $4}' | sort)   # must be empty
```

`-L .` is the flavour build, `-L "$SKILLDIR"` the scripts (a Git Bash
path works — the shell converts it for the native Emacs).  Documents
are only read.

## Normalize before comparing

Two things in the output are not part of its meaning:

- the export-timestamp comment (`<!-- 2026-…Z -->`) — a fresh time per export;
- **Org's random reference ids** (`orgXXXXXXX`, 7 or 8 random hex digits).
  Org's `org-export-new-reference` (ox.el) hands one to every element that
  reaches `(t (org-export-get-reference datum info))` in `t--reference`, i.e.
  elements without `CUSTOM_ID`/`#+NAME`/`ID` — an unnamed `#+begin_example`,
  for instance.  This makes such exports **unreproducible** (same flavour, two
  runs, different ids); the fix is an explicit id in the document, and the
  back-end-side item is the "explicit anchors instead of random reference ids"
  note in AGENTS.md.  `verify-corpus.el` normalizes them into `norm=` and
  counts them in `refs=` (4 of the 57 documents today, and the affected set
  varies with the run) — never diff the raw `hash=`.
- a **stale saved baseline**.  `cp scratch/build/*.txt /tmp/` keeps the last
  run, but if that run predates a change to shared output (v0.2.12 rewrote
  headlines, so every document's `norm=` moved), the diff flags all 57
  documents.  Compare against the parent revision instead:
  `git show HEAD~1:ox-w3ctr.el`, build it, run `verify-corpus` once, and
  diff the two `norm=` columns.

So: normalize both, then compare.  When a document still differs, dump both
builds (`dump-export.el`) and diff the *raw* HTML — a difference must be
explained (a real one, or another environmental source), not normalized away
by reflex.

## What the corpus has established (2026-09, 57 documents, 4.0 MB of HTML)

- Cache transparency: identical output in both flavours for the whole corpus
  (`norm=` equal on all 57), 0 parse errors, no duplicate ids (checked on the
  raw ids), every internal link resolves.  `verify-corpus.el` reports all of
  that in one pass; `verify-html.el` remains for a single document.  Since
  2026-09 the nil build is not built routinely: re-run the differential only
  when a change touches the cache.
- Retention (rechecked 2026-12): a full export of the target document
  leaves 0 oclosures holding INFO. Aborting in a paragraph can leave
  cached references. The next W3CTR export clears them after option
  validation, before user option filters run. The opt-in hook clears
  them earlier, before processing.
- The original corpus lacked timestamps. Use timestamp fixtures to
  exercise `:html-timezone` and `:html-export-timezone`. The parsed
  offsets survive cache eviction because `org-w3ctr--pput` updates both
  the INFO plist and the cache.
- Coverage gap: no corpus document sets =HTML_LINK_UP= / =HTML_LINK_HOME=
  / =HTML_LINK_NAVBAR= / =HTML_HOME/UP_FORMAT= (grep 2026-10-03: 0
  keyword uses; one document quotes them in prose), so the navbar and
  legacy home/up path has **no**
  corpus coverage — only ERT.  The Legacy home and up pass (2026-10)
  ran its differential anyway: 57/57 =norm== identical (HEAD vs
  worktree), 0 errors, len=3979676 both — empty *because* of this gap,
  not evidence for the path.
- Performance, measured on a 174-pair INFO from a real export: the cache wins
  only when the key sits deep enough that `plist-get` walks far — ratio
  ≈ 0.53–0.65 for keys at pair #66 and #73, but ≈ 0.9–1.4 (a wash or slower)
  for an early key at #21; per-key ratios swing by ±0.4 between rounds, so
  read them as orders of magnitude, not fractions.  End-to-end over 57
  documents the difference is below the noise (8.4 s both ways in the second
  round).  Hence: cache the keys that are both deep and frequently read, and
  do not expect a speedup from caching in general.


