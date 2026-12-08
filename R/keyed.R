# Reading and writing request-keyed entries.

# Atomic write: a reader never sees a half-written file, and two writers (two
# workers, or two projects sharing the cache) cannot interleave. The pid keeps
# their temp files apart; the leading dot keeps a temp out of any file glob.
.atomic_save <- function(value, path) {
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  tmp <- file.path(dirname(path), sprintf(".tmp%d_%s", Sys.getpid(), basename(path)))
  ok <- tryCatch({ saveRDS(value, tmp); file.rename(tmp, path) },
                 error = function(e) e)
  if (inherits(ok, "error") || !isTRUE(ok)) {
    unlink(tmp)
    if (inherits(ok, "error")) stop(ok)
    stop("could not write cache file ", path, call. = FALSE)
  }
  invisible(path)
}

#' Write a value to a cache file, atomically
#'
#' Exposed because a cache tier that is not request-keyed (a downloaded file, a
#' dosage matrix named by what it holds) still needs the write to be atomic:
#' the cache is shared, and a half-written file is a wrong answer.
#'
#' @param value The value to store.
#' @param path Where to store it.
#' @return `path`, invisibly.
#' @export
cache_save <- function(value, path) .atomic_save(value, path)

#' Read or write a request-keyed cache entry
#'
#' `keyed_read()` returns the cached value built for exactly `key`, or `NULL`,
#' meaning "rebuild". On a miss it looks for the most recent entry with the same
#' `stem` and reports, through `on_rebuild`, which components of the request
#' differ -- so a rebuild says *why*.
#'
#' An entry whose sidecar key is missing is never served: unknown provenance is
#' not evidence of a match.
#'
#' @param dir Cache directory, from [t3_cache_dir()].
#' @param stem File-name prefix, e.g. `"germplasm"` or `"proto47"`.
#' @param key A [cache_key()].
#' @param refresh Ignore any cached value.
#' @param max_age_days Treat an entry older than this as a miss. This is the
#'   only freshness test available: T3 does not populate BrAPI's `lastUpdate`,
#'   so there is nothing to validate an entry against.
#' @param explain On a miss, report how the request differs from the nearest
#'   previous one.
#' @param on_hit `NULL`, or a function of `path` called when an entry is served
#'   (see [cache_hit_message()]).
#' @param on_rebuild A function of `path` and `reasons` called when an entry
#'   exists but does not match, or has expired (see [cache_rebuild_message()]).
#' @param value Value to store.
#' @return `keyed_read()`: the value or `NULL`. `keyed_write()`: `value`,
#'   invisibly.
#' @examples
#' dir <- file.path(tempdir(), "demo")
#' k <- cache_key(db = "T3/Oat", scope = "whole_database")
#' keyed_write(dir, "germplasm", k, data.frame(x = 1))
#' keyed_read(dir, "germplasm", k)
#' @name keyed_cache
NULL

#' @rdname keyed_cache
#' @export
keyed_read <- function(dir, stem, key, refresh = FALSE, max_age_days = Inf,
                       explain = TRUE, on_hit = NULL,
                       on_rebuild = cache_rebuild_message) {
  if (refresh) return(NULL)
  path <- keyed_path(dir, stem, key)
  kf   <- .key_file(path)
  if (file.exists(path) && file.exists(kf)) {
    age <- as.numeric(difftime(Sys.time(), file.info(path)$mtime, units = "days"))
    if (is.finite(max_age_days) && age > max_age_days) {
      on_rebuild(path, sprintf("older than %g day(s)", max_age_days))
      return(NULL)
    }
    if (is.function(on_hit)) on_hit(path)
    return(readRDS(path))
  }
  if (!explain) return(NULL)
  # Miss. Explain it against the closest previous request for the same stem.
  prev <- list.files(dir, pattern = paste0("^", .re_escape(stem), "_[0-9a-f]{16}\\.key\\.rds$"),
                     full.names = TRUE)
  if (length(prev)) {
    newest <- prev[which.max(file.info(prev)$mtime)]
    reasons <- tryCatch(cache_key_diff(readRDS(newest), key),
                        error = function(e) character(0))
    if (length(reasons)) on_rebuild(path, reasons)
  }
  NULL
}

#' @rdname keyed_cache
#' @export
keyed_write <- function(dir, stem, key, value) {
  path <- keyed_path(dir, stem, key)
  # Payload first, then the key: a crash in between leaves a payload with no key,
  # which keyed_read() refuses -- the safe failure.
  .atomic_save(value, path)
  .atomic_save(key, .key_file(path))
  invisible(value)
}

.re_escape <- function(x) gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", x)

#' Identify files by name and size
#'
#' Deliberately **not** by modification time: a copy, an rsync or a restore from
#' backup changes mtime without changing content, and keying on it would rebuild
#' every derived entry -- hours of work. Size catches a truncated or replaced
#' file; hashing gigabytes to do better is not worth it.
#'
#' @param paths File paths.
#' @return A sorted character vector of `"name|size"`.
#' @examples
#' f <- tempfile(); writeLines("x", f)
#' file_stamp(f)
#' @export
file_stamp <- function(paths) {
  if (!length(paths)) return(character(0))
  sort(sprintf("%s|%s", basename(paths), file.size(paths)))
}
