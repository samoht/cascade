# Benchmarks

Scripts that regenerate the numbers in [BENCHMARKS.md](../BENCHMARKS.md) and in
the "A Typed CSS Toolkit in OCaml" blog post. Build the CLI first, since the
installed `_opam/bin/cascade` may be stale:

```bash
dune build bin/main.exe
```

## `differential/run.sh`: the differential suite

Each profile compares two builds, or one build against itself, over the same
inputs:

```bash
# Compare serialisation/inlining over the interop corpus.
bench/differential/run.sh outputs --baseline ../cascade-main

# Compare internal optimiser candidate sets (quick is suitable while iterating).
bench/differential/run.sh candidates --baseline ../cascade-main --quick

# Check that the candidates carried across rewrites are a full enumeration's,
# after every commit, over the SatCSS corpus and over random sheets.
bench/differential/run.sh refresh
bench/differential/run.sh refresh --random 20000 8

# Count the SatCSS sheets where a scheduler run over a graph built afresh from
# a run's output commits again; there should be none.
bench/differential/run.sh settle

# Check that output never follows a hash table's iteration order.
bench/differential/run.sh hashseed

# Render-check every committed HTML fixture through an external minifier.
bench/differential/run.sh render --tool lightningcss --output /tmp/render-diff

# The interleaved SatCSS time and byte comparison of corpus_sweep.sh.
bench/differential/run.sh corpus -b ./old/main.exe
```

`outputs` and `candidates` build `bench/differential/driver.ml` in both trees
and fail on the first record where the two streams differ. `render` reuses
`test/inline`'s pinned-browser comparison of computed styles and writes raw and
canonically filtered TSV files. `--tool` takes `lightningcss`, `cascade`,
`csso`, `cleancss` or `esbuild` and reports its version; `--command CMD` runs
any other minifier, with `MINIFIER_VERSION` naming it. Add `--pages` only after
`test/inline/fetch.sh` has frozen the optional real-page corpus. `dune test`
runs none of these tools.

## `corpus_sweep.sh`: minify all 504 SatCSS fixtures

```bash
bench/corpus_sweep.sh                      # every fixture
bench/corpus_sweep.sh -n 20                # slowest 20 in the summary
bench/corpus_sweep.sh -b ./old/main.exe    # A/B against another binary
bench/corpus_sweep.sh -j 4                 # 4 files at a time
bench/corpus_sweep.sh github guardian      # only matching fixtures
```

It reports total CPU time, raw and gzip bytes, and the slowest fixtures. Use
it to check that an optimiser change holds across the corpus, since a change
measured on one or two stylesheets tracks their shape. With `-b` it interleaves
the two binaries file by file, so machine load affects both alike, and reports
whether their output is byte-identical. A change that moves the bytes as well
as the time trades one for the other.

## `blog_tables.sh`: every table in the blog post

```bash
bench/blog_tables.sh             # all sections
bench/blog_tables.sh rewrites    # just one section
RUNS=5 bench/blog_tables.sh
```

Sections: `versions rewrites size speed lossless reminify diff`. The
re-minification table is skipped unless `REMIN_DIR` points at a directory of
`.min.css` files.

`diff` times `cascade diff` (median and range over `RUNS`, plus the megabytes
the OCaml runtime allocated) on each fixture against its own `--minify` output
and against a perturbed copy, then on synthetic sheets of 1k, 5k and 20k rules
(`DIFF_SIZES` overrides the sizes); the growth between sizes reads the
complexity. It needs only `hyperfine` and `cascade`.

The other sections need `hyperfine`, `csso`, `lightningcss`, `esbuild` and
`postcss` with `cssnano` on `PATH`. `CASCADE=<path>` replaces the default
`_build/default/bin/main.exe`. The `cssnano` binary published on npm is
`cssnano-cli`, which pins cssnano 3.10.0 (2017); the script drives the current
plugin through `postcss-cli` instead.

## `minifier_comparison.sh`: size and speed against other minifiers

```bash
RUNS=5 CASCADE=_build/default/bin/main.exe bench/minifier_comparison.sh
```

It reports raw, gzip and brotli bytes and the median wall clock over `RUNS`
(3 by default) for cascade, csso, lightningcss, esbuild and cssnano. Here
`CASCADE` defaults to the `cascade` on `PATH`.

## `source-order/bench_source_order.ml`: rule-graph allocation

```bash
dune exec bench/source-order/bench_source_order.exe
```

It reports the words allocated per graph build while it doubles a set of rules
of one specificity. Its four shapes separate distinct declarations from
identical ones and class selectors from ID and type selectors. Parse and
startup allocation are subtracted, so a regression in the indexing of
source-order candidates shows. It also counts the nodes expanded when every
ordered pair of nodes is asked which comes first.

## Corpus

The SatCSS corpus (Hague, Lin, Hong; TOPLAS 2019) is regenerated locally,
because the upstream repository carries no licence to redistribute the website
CSS snapshots. See [satcss/](satcss/).
