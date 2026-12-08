test_that("stable_hash is pinned: a change here renames every cache entry", {
  # Verified identical under R 4.5.2 and R 4.6.1 (rlang::hash was not). This is
  # the same value T3GenoTools pinned before the primitives moved here, which is
  # what makes the 9 GB of entries already on disk still addressable.
  x <- list(a = c("x", NA, ""), b = c(1.5, NA, -0), c = 1:3,
            d = matrix(1:4 / 3, 2, dimnames = list(c("r1", "r2"), NULL)),
            e = NULL, f = c(TRUE, NA))
  expect_identical(stable_hash(x), "3b1401c24912fb69ebe1a9b129846087")
})

test_that("stable_hash distinguishes what should differ", {
  h <- stable_hash
  expect_false(h(1L) == h(1))                         # type
  expect_false(h(NA_character_) == h("NA"))           # NA is not the string "NA"
  expect_false(h(c("ab", "c")) == h(c("a", "bc")))    # element boundaries
  expect_false(h(list(a = 1)) == h(list(b = 1)))      # names
  expect_false(h(matrix(1:6, 2)) == h(matrix(1:6, 3)))   # dims
  m <- matrix(1, 1, 1, dimnames = list("r", "c"))
  expect_false(h(m) == h(unname(m)))                  # dimnames
  expect_true(h(list(1, "a")) == h(list(1, "a")))
  # A names attribute on a dimnames component is not data.
  m2 <- m; rownames(m2) <- c(alias = "r")
  expect_identical(h(m2), h(m))
  expect_error(h(function() 1), "cannot hash")
})

test_that("the pre-4.5 md5 fallback gives the same answer", {
  bytes <- charToRaw("some bytes")
  f <- withr::local_tempfile()
  writeBin(bytes, f)
  expect_identical(T3Cache:::.md5_raw(bytes), unname(tools::md5sum(f)))
})
