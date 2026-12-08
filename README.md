# T3Cache

The cache primitives shared by every project that reads a Triticeae Toolbox (T3)
Breedbase instance. It knows about files, keys and locks — not about genotypes,
phenotypes or BrAPI. `T3GenoTools` and `T3BrapiHelpers` both import it, which is
what makes their caches *the same cache*.

```r
library(T3Cache)

dir <- t3_cache_dir("T3/Oat", "germplasm", create = TRUE)
key <- cache_key(db_name = "T3/Oat", scope = "whole_database")

hit <- keyed_read(dir, "germplasm", key, max_age_days = 30)
if (is.null(hit)) {
  hit <- keyed_write(dir, "germplasm", key, expensive_download())
}
```

## Where it puts things

```
<root>/v1/<db_slug>/<tier>/<stem>_<hash>.rds   + <stem>_<hash>.key.rds
```

`<root>` is resolved by `t3_cache_root()`, in this order:

1. the `root` argument,
2. `getOption("T3Cache.cache_root")`,
3. `getOption("T3GenoTools.cache_root")` (the name it had before the cache was shared),
4. `T3_CACHE`,
5. `T3GENOTOOLS_CACHE` — deprecated, honoured with one warning per session,
6. `tools::R_user_dir("T3GenoTools", "data")`.

The default still says `T3GenoTools` on purpose: that is where the existing
cache is, about 9 GB of it, and renaming the directory would orphan every entry.

`<db_slug>` comes from `t3_db_slug()`, which folds every spelling of a database
— `"T3/Barley"`, `"T3 Barley"`, `"T3_Barley"`, `"barley.triticeaetoolbox.org"` —
to one partition. Two repositories spelling a database differently used to get
two partitions of it, and neither saw the other's downloads. `t3_databases()`
lists what it knows; an unknown name is slugified and still works.

## Why it is built this way

- **Request-keyed, hash-named, with a sidecar.** The file name is a hash of the
  request; `<stem>_<hash>.key.rds` holds the request itself. Hash-named because
  the cache is *shared*: two projects asking the same question about different
  accessions must not overwrite each other's answer. The sidecar is what lets a
  miss say *which setting changed* (`cache_key_diff()`), instead of silently
  spending an hour.
- **An entry without its key is never served.** Unknown provenance is not
  evidence of a match.
- **`stable_hash()`, never `rlang::hash()`.** Serialization format 3 embeds the R
  version, so a serialize-based hash renames every entry on an R upgrade and
  rebuilds the whole cache. `stable_hash()` walks the object and hashes its
  values; its output is pinned by a test, because changing it would invalidate
  every project's cache at once.
- **TTLs, not server validation.** T3 does not populate BrAPI's `lastUpdate`
  (measured on trials 7002, 6954 and 7014), and `createDate` is not a substitute,
  so `max_age_days` plus an explicit `refresh` is the only honest policy.
- **Locks judge a holder by liveness, then by heartbeat.** A dead pid on this
  host is broken in seconds; a holder on another host is given `stale_minutes` of
  silence. Mtime alone, as the code this replaced used, cannot tell *dead* from
  *slow*.
- **Atomic writes.** Payload first, then the key, each written to a temp file and
  renamed. A crash in between leaves a payload with no key, which `keyed_read()`
  refuses — the safe failure.

## Tiers

| Tier | Holds | Written by |
|---|---|---|
| `germplasm/` | whole-database accession metadata | T3BrapiHelpers |
| `obs/`, `pedigree/`, `design/` | per-study / per-accession records | to be migrated |
| `vcf/`, `dosage/`, `stat/`, `partials/`, `grm/`, `coverage/`, `archive/`, `proj_acc/`, `unparseable/`, `failed/` | genotypes and what is derived from them | T3GenoTools |
| `locks/` | cross-process locks | both |

## Tests

```r
devtools::test()    # offline; every test gets a throwaway cache root
```

No test may touch the real cache: each one calls `local_cache()` first.
