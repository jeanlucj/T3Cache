lock_dir <- function() t3_cache_dir("T3/Test", "locks")

test_that("a lock held by a dead process on this host is broken at once", {
  local_cache()
  p <- cache_lock_path(lock_dir(), "k")
  dir.create(p, recursive = TRUE)
  saveRDS(list(host = Sys.info()[["nodename"]], pid = 999999L),
          file.path(p, "owner"))
  file.create(file.path(p, "heartbeat"))
  expect_true(cache_lock_stale(p, stale_minutes = 90))
})

test_that("a live holder with a fresh heartbeat is never robbed", {
  local_cache()
  expect_true(cache_lock_acquire(lock_dir(), "k"))       # held by this process
  expect_false(cache_lock_acquire(lock_dir(), "k"))      # not re-acquirable
  expect_false(cache_lock_stale(cache_lock_path(lock_dir(), "k"), 90))
  cache_lock_release(lock_dir(), "k")
  expect_true(cache_lock_acquire(lock_dir(), "k"))
})

test_that("a remote holder is judged by its heartbeat alone", {
  local_cache()
  p <- cache_lock_path(lock_dir(), "k")
  dir.create(p, recursive = TRUE)
  saveRDS(list(host = "some-other-node", pid = 1L), file.path(p, "owner"))
  hb <- file.path(p, "heartbeat")
  file.create(hb)
  expect_false(cache_lock_stale(p, 90))            # fresh heartbeat
  Sys.setFileTime(hb, Sys.time() - 120 * 60)
  expect_true(cache_lock_stale(p, 90))             # silent for 2 h
})

test_that("a heartbeat can be refreshed by its holder", {
  local_cache()
  cache_lock_acquire(lock_dir(), "k")
  hb <- file.path(cache_lock_path(lock_dir(), "k"), "heartbeat")
  Sys.setFileTime(hb, Sys.time() - 120 * 60)
  expect_true(cache_lock_stale(cache_lock_path(lock_dir(), "k"), 90))
  cache_lock_heartbeat(lock_dir(), "k")
  expect_false(cache_lock_stale(cache_lock_path(lock_dir(), "k"), 90))
})

test_that("with_cache_lock returns someone else's result instead of redoing it", {
  local_cache()
  out <- with_cache_lock(lock_dir(), "k", expr = stop("should not run"),
                         ready = function() TRUE, on_ready = function() "done")
  expect_equal(out, "done")
  expect_equal(with_cache_lock(lock_dir(), "k", expr = 1 + 1), 2)
  expect_false(dir.exists(cache_lock_path(lock_dir(), "k")))   # released
})

test_that("a lock records who took it", {
  local_cache()
  cache_lock_acquire(lock_dir(), "germplasm/T3/Test", package = "T3Cache")
  owner <- readRDS(file.path(cache_lock_path(lock_dir(), "germplasm/T3/Test"),
                             "owner"))
  expect_equal(owner$pid, Sys.getpid())
  expect_equal(owner$host, Sys.info()[["nodename"]])
  expect_false(is.na(owner$package))
})
