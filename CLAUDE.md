# CLAUDE.md

Guidance for Claude Code working in this repository.

## What this is

The cache primitives shared by `T3GenoTools`, `T3BrapiHelpers` and the projects
that use them. Usage and the reasoning behind the design are in `README.md`.

**This package is the floor of the dependency graph: it must not import any T3
package, and must not learn anything about BrAPI, genotypes or phenotypes.** If a
change here needs to know what is being cached, it belongs in the caller.

## Commands

```r
devtools::document()   # after any roxygen change; NAMESPACE is generated
devtools::test()       # offline; throwaway cache roots
devtools::check(args = "--no-manual")
```

## Conventions

- Base R plus `tools` and `utils`, nothing else. Dependencies here are
  dependencies for every repository on the machine.
- snake_case, roxygen2 with markdown. Exported names are prefixed `t3_` when they
  name a T3 concept (`t3_cache_dir`, `t3_db_slug`) and unprefixed when they name
  a cache concept (`cache_key`, `keyed_read`).
- Tests must never touch the real cache: every test calls `local_cache()`.

## Things that will bite

- **`stable_hash()` is pinned by a test.** Its output is the file name of every
  entry in a 9 GB shared cache. Changing anything in `R/hash.R` invalidates every
  project's cache at once, not just one's.
- **The default root still says `T3GenoTools`** (`tools::R_user_dir`). That is
  where the cache already is; renaming it would orphan everything in it.
- **`T3GENOTOOLS_CACHE` is deprecated but honoured**, with one warning per
  session. `.reset_envvar_warning()` exists so a test can see a fresh session's
  behaviour.
- **`keyed_read()` reports through `on_hit`/`on_rebuild`**, not by calling a
  consumer's narration helpers. A hit may be silent; a rebuild reason never is --
  it explains why a step that normally takes seconds is about to take an hour.
- **The database registry resolves ambiguity to nothing**, not to the first
  match: three USDA-GRIN databases share one host, so the host alone cannot say
  which crop is meant.
