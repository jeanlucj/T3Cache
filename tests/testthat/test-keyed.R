test_that("cache_key ignores order and integer-vs-double", {
  expect_identical(cache_key(a = c("y", "x", "x"), n = 1000L),
                   cache_key(a = c("x", "y"), n = 1000))
  expect_error(cache_key(1), "named")
})

test_that("keyed_read serves only the exact request, and explains a miss", {
  root <- local_cache()
  dir <- t3_cache_dir("T3/Test", "partials")
  k1 <- cache_key(protocol = "47", impute = "mean", relevant = c("a", "b"))
  expect_null(keyed_read(dir, "proto47", k1))
  keyed_write(dir, "proto47", k1, "value1")
  expect_equal(keyed_read(dir, "proto47", k1), "value1")
  expect_null(keyed_read(dir, "proto47", k1, refresh = TRUE))

  k2 <- cache_key(protocol = "47", impute = "glmnet", relevant = c("a", "b", "c"))
  msgs <- testthat::capture_messages(res <- keyed_read(dir, "proto47", k2))
  expect_null(res)
  expect_match(paste(msgs, collapse = ""), "impute: mean -> glmnet")
  expect_match(paste(msgs, collapse = ""), "relevant: 2 -> 3 values \\(\\+c\\)")
  expect_silent(keyed_read(dir, "proto47", k2, explain = FALSE))

  # Two requests coexist: a shared cache must not let one overwrite the other.
  keyed_write(dir, "proto47", k2, "value2")
  expect_equal(keyed_read(dir, "proto47", k1), "value1")
  expect_equal(keyed_read(dir, "proto47", k2), "value2")
})

test_that("an entry without its key is never served", {
  local_cache()
  dir <- t3_cache_dir("T3/Test", "grm")
  k <- cache_key(x = 1)
  keyed_write(dir, "grm", k, 42)
  unlink(list.files(dir, pattern = "\\.key\\.rds$", full.names = TRUE))
  expect_null(keyed_read(dir, "grm", k))
})

test_that("keyed_read honours max_age_days -- the only freshness test there is", {
  local_cache()
  dir <- t3_cache_dir("T3/Test", "germplasm")
  k <- cache_key(db = "T3/Test", scope = "whole_database")
  keyed_write(dir, "germplasm", k, 1)
  f <- keyed_path(dir, "germplasm", k)
  Sys.setFileTime(f, Sys.time() - 40 * 86400)
  expect_message(expect_null(keyed_read(dir, "germplasm", k, max_age_days = 30)),
                 "older than 30")
  expect_equal(keyed_read(dir, "germplasm", k, max_age_days = 60), 1)
})

test_that("a hit is silent unless asked for, a rebuild reason never is", {
  local_cache()
  dir <- t3_cache_dir("T3/Test", "grm")
  keyed_write(dir, "g", cache_key(a = 1), 1)
  expect_silent(keyed_read(dir, "g", cache_key(a = 1)))
  expect_message(keyed_read(dir, "g", cache_key(a = 1), on_hit = cache_hit_message),
                 class = "t3cache_hit")
  expect_message(keyed_read(dir, "g", cache_key(a = 2)), class = "t3cache_rebuild")
})

test_that("a caller can substitute its own reporter", {
  local_cache()
  dir <- t3_cache_dir("T3/Test", "grm")
  keyed_write(dir, "g", cache_key(a = 1), 1)
  seen <- NULL
  keyed_read(dir, "g", cache_key(a = 2),
             on_rebuild = function(path, reasons) seen <<- reasons)
  expect_equal(seen, "a: 1 -> 2")
})

test_that("progress messages can be re-routed by class", {
  seen <- character()
  withCallingHandlers(
    cache_rebuild_message("grm_abc.rds", "a: 1 -> 2"),
    t3cache_progress = function(m) {
      seen <<- c(seen, conditionMessage(m))
      invokeRestart("muffleMessage")
    })
  expect_match(seen, "rebuilding")
})

test_that("cache_key_diff names what changed, most useful first", {
  expect_equal(cache_key_diff(cache_key(a = 1), cache_key(a = 1)), character(0))
  expect_equal(cache_key_diff(cache_key(a = 1), cache_key(a = 2)), "a: 1 -> 2")
  expect_match(cache_key_diff(cache_key(a = NULL), cache_key(a = 1)), "unset -> 1")
  expect_match(cache_key_diff(cache_key(a = c("x", "y")), cache_key(a = "x")),
               "a: 2 -> 1 values \\(-y\\)")
})

test_that("an atomic write leaves no temp file behind, and never a partial one", {
  local_cache()
  dir <- t3_cache_dir("T3/Test", "germplasm", create = TRUE)
  p <- file.path(dir, "thing.rds")
  cache_save(1:3, p)
  expect_equal(readRDS(p), 1:3)
  expect_length(list.files(dir, pattern = "^\\.tmp", all.files = TRUE), 0)
})

test_that("file_stamp ignores mtime but notices a changed size", {
  f <- withr::local_tempfile(fileext = ".vcf")
  writeLines("x", f); s1 <- file_stamp(f)
  Sys.setFileTime(f, Sys.time() + 3600)
  expect_equal(file_stamp(f), s1)
  writeLines(c("x", "y"), f)
  expect_false(identical(file_stamp(f), s1))
  expect_equal(file_stamp(character(0)), character(0))
})
