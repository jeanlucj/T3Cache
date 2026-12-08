# --- cross-process locking -------------------------------------------------
# dir.create() is the atomic primitive. The cache is shared by every project on
# the machine, so a lock can be held by a process in a different repository.
#
# A lock is stale when
#   (a) its owner is on THIS host and that pid is no longer alive, or
#   (b) its heartbeat has not been touched for `stale_minutes`.
# (a) catches a crashed holder in seconds. (b) is the only test available for a
# holder on another host, and because a live holder refreshes its heartbeat, a
# slow-but-alive holder is never robbed. Judging staleness by the lock's mtime
# alone, as the code this replaced did, cannot tell "dead" from "slow".

#' The directory a lock occupies
#'
#' @param lock_dir The `locks` tier of a cache partition, e.g.
#'   `t3_cache_dir("T3/Oat", "locks")`.
#' @param key What is being locked. Anything unsafe in a file name is replaced.
#' @return A path. It is not created.
#' @examples
#' cache_lock_path(file.path(tempdir(), "locks"), "germplasm/T3/Oat")
#' @export
cache_lock_path <- function(lock_dir, key) {
  file.path(lock_dir, paste0(gsub("[^A-Za-z0-9_.-]", "_", key), ".lock"))
}

.pid_alive <- function(pid) {
  if (is.na(pid)) return(FALSE)
  # Signal 0 delivers nothing; it only asks whether the process exists.
  isTRUE(tools::pskill(pid, signal = 0L))
}

#' Whether a held lock may be broken
#'
#' @param path A lock directory, from [cache_lock_path()].
#' @param stale_minutes How long a silent heartbeat is tolerated.
#' @return `TRUE` when the holder is provably gone, or has been silent too long.
#' @export
cache_lock_stale <- function(path, stale_minutes = 90) {
  owner <- tryCatch(readRDS(file.path(path, "owner")), error = function(e) NULL)
  if (!is.null(owner) && identical(owner$host, Sys.info()[["nodename"]]) &&
      !.pid_alive(owner$pid)) {
    return(TRUE)
  }
  hb <- file.path(path, "heartbeat")
  ref <- if (file.exists(hb)) hb else path
  age <- as.numeric(difftime(Sys.time(), file.info(ref)$mtime, units = "mins"))
  is.finite(age) && age > stale_minutes
}

#' Take, refresh and release a lock
#'
#' @param lock_dir The `locks` tier of a cache partition.
#' @param key What is being locked.
#' @param stale_minutes A lock whose holder has been silent this long is broken.
#' @param package Name of the package taking the lock, recorded in the lock so
#'   a stuck lock can be traced back to what made it.
#' @return `cache_lock_acquire()`: `TRUE` if the lock is now held by this
#'   process. The others: `NULL`, invisibly.
#' @name cache_locks
NULL

#' @rdname cache_locks
#' @export
cache_lock_acquire <- function(lock_dir, key, stale_minutes = 90,
                               package = "T3Cache") {
  p <- cache_lock_path(lock_dir, key)
  dir.create(dirname(p), showWarnings = FALSE, recursive = TRUE)
  if (dir.exists(p) && cache_lock_stale(p, stale_minutes)) {
    message(sprintf("lock %s: holder is gone -- breaking it", key))
    unlink(p, recursive = TRUE)
  }
  if (!suppressWarnings(dir.create(p, showWarnings = FALSE))) return(FALSE)
  version <- tryCatch(as.character(utils::packageVersion(package)),
                      error = function(e) NA_character_)
  # pid liveness is tested with a signal, which only works for our own processes.
  # That is sufficient: the cache root is per-user, so its locks are too.
  saveRDS(list(host = Sys.info()[["nodename"]], pid = Sys.getpid(),
               time = Sys.time(), package = version),
          file.path(p, "owner"))
  file.create(file.path(p, "heartbeat"))
  TRUE
}

#' @rdname cache_locks
#' @export
cache_lock_release <- function(lock_dir, key) {
  unlink(cache_lock_path(lock_dir, key), recursive = TRUE)
  invisible(NULL)
}

#' @rdname cache_locks
#' @export
cache_lock_heartbeat <- function(lock_dir, key) {
  hb <- file.path(cache_lock_path(lock_dir, key), "heartbeat")
  if (file.exists(hb)) Sys.setFileTime(hb, Sys.time())
  invisible(NULL)
}

#' Do something once, across every process sharing the cache
#'
#' Runs `expr` holding `key`. `ready()` says whether the work is already done (by
#' someone else); if so `on_ready()` is returned without taking the lock. If the
#' lock cannot be had within `wait_minutes`, `expr` is run anyway: duplicated
#' work is wasteful, never wrong -- and it is said out loud.
#'
#' @param lock_dir The `locks` tier of a cache partition.
#' @param key What is being locked.
#' @param expr The work. Evaluated at most once, and only if it is needed.
#' @param ready A function returning `TRUE` when the work no longer needs doing.
#' @param on_ready What to return in that case.
#' @param wait_minutes How long to wait for another process to finish.
#' @param stale_minutes A lock whose holder has been silent this long is broken.
#' @param poll_seconds How often to look.
#' @param package Name of the package taking the lock, recorded in it.
#' @return `on_ready()` or the value of `expr`.
#' @export
with_cache_lock <- function(lock_dir, key, expr, ready = function() FALSE,
                            on_ready = function() NULL, wait_minutes = 60,
                            stale_minutes = 90, poll_seconds = 15,
                            package = "T3Cache") {
  if (isTRUE(ready())) return(on_ready())
  held <- cache_lock_acquire(lock_dir, key, stale_minutes, package)
  if (!held) {
    message(sprintf("waiting for another process to finish %s (up to %g min)",
                    key, wait_minutes))
    waited <- 0
    while (waited < wait_minutes * 60 && !held) {
      Sys.sleep(poll_seconds); waited <- waited + poll_seconds
      if (isTRUE(ready())) return(on_ready())
      held <- cache_lock_acquire(lock_dir, key, stale_minutes, package)
    }
    if (!held) {
      message(sprintf("%s: gave up waiting -- proceeding without the lock", key))
      return(force(expr))
    }
  }
  on.exit(cache_lock_release(lock_dir, key), add = TRUE)
  force(expr)
}
