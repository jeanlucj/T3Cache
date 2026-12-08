# Every test that touches the cache gets its own throwaway root, so the suite can
# never read or write the real shared cache.
local_cache <- function(env = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = env)
  withr::local_options(T3Cache.cache_root = root, T3GenoTools.cache_root = NULL,
                       .local_envir = env)
  withr::local_envvar(T3_CACHE = "", T3GENOTOOLS_CACHE = "", .local_envir = env)
  root
}
