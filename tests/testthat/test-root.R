test_that("the cache root resolves argument > option > env var > R_user_dir", {
  withr::local_options(T3Cache.cache_root = NULL, T3GenoTools.cache_root = NULL)
  withr::local_envvar(T3_CACHE = "", T3GENOTOOLS_CACHE = "")
  expect_equal(t3_cache_root(), tools::R_user_dir("T3GenoTools", "data"))
  withr::local_envvar(T3_CACHE = "/env/root")
  expect_equal(t3_cache_root(), "/env/root")
  withr::local_options(T3GenoTools.cache_root = "/legacy/opt")
  expect_equal(t3_cache_root(), "/legacy/opt")
  withr::local_options(T3Cache.cache_root = "/opt/root")
  expect_equal(t3_cache_root(), "/opt/root")
  expect_equal(t3_cache_root("/arg/root"), "/arg/root")
})

test_that("the default root is the data dir, not the purgeable cache dir", {
  withr::local_options(T3Cache.cache_root = NULL, T3GenoTools.cache_root = NULL)
  withr::local_envvar(T3_CACHE = "", T3GENOTOOLS_CACHE = "")
  # And it still says T3GenoTools: that is where the existing 9 GB lives.
  expect_false(identical(t3_cache_root(), tools::R_user_dir("T3GenoTools", "cache")))
  expect_false(identical(t3_cache_root(), tools::R_user_dir("T3Cache", "data")))
})

test_that("T3GENOTOOLS_CACHE still works, and warns once", {
  withr::local_options(T3Cache.cache_root = NULL, T3GenoTools.cache_root = NULL)
  withr::local_envvar(T3_CACHE = "", T3GENOTOOLS_CACHE = "/legacy/root")
  withr::defer(T3Cache:::.reset_envvar_warning())
  T3Cache:::.reset_envvar_warning()
  expect_warning(expect_equal(t3_cache_root(), "/legacy/root"),
                 class = "t3cache_deprecated_envvar")
  # Once per session: a warning on every lookup would bury a long run's output.
  expect_silent(expect_equal(t3_cache_root(), "/legacy/root"))
})

test_that("T3_CACHE wins over the deprecated name and does not warn", {
  withr::local_options(T3Cache.cache_root = NULL, T3GenoTools.cache_root = NULL)
  withr::local_envvar(T3_CACHE = "/new/root", T3GENOTOOLS_CACHE = "/legacy/root")
  withr::defer(T3Cache:::.reset_envvar_warning())
  T3Cache:::.reset_envvar_warning()
  expect_silent(expect_equal(t3_cache_root(), "/new/root"))
})

test_that("cache directories are partitioned by schema and database", {
  root <- local_cache()
  expect_equal(t3_cache_dir("T3/Oat", "germplasm"),
               file.path(root, "v1", "T3_Oat", "germplasm"))
  # The point of the registry: two spellings, one directory.
  expect_equal(t3_cache_dir("oat.triticeaetoolbox.org", "germplasm"),
               t3_cache_dir("T3/Oat", "germplasm"))
  expect_false(dir.exists(t3_cache_dir("T3/Oat", "grm")))
  expect_true(dir.exists(t3_cache_dir("T3/Oat", "grm", create = TRUE)))
  expect_equal(t3_cache_dir("T3/Oat"), file.path(root, "v1", "T3_Oat"))
  expect_equal(t3_cache_schema(), "v1")
})
