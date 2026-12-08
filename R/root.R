# Where the shared cache lives, and how it is laid out.
#
#   <root>/v1/<db_slug>/<tier>/
#
# The tiers in use, and who writes them:
#
#   germplasm/   whole-database accession metadata        T3BrapiHelpers
#   obs/         one file per study's observations        (to be migrated)
#   pedigree/    one file per accession's pedigree        (to be migrated)
#   design/      one file per study's design              (to be migrated)
#   vcf/ dosage/ stat/ unparseable/ partials/ grm/
#   coverage/ archive/ proj_acc/ failed/                  T3GenoTools
#   locks/       cross-process locks                      both

.CACHE_SCHEMA <- "v1"

#' The schema version of the cache layout
#'
#' Bumping it moves every entry to a new directory, i.e. invalidates the whole
#' cache at once. It has not moved since the cache was created.
#'
#' @return A single string, e.g. `"v1"`.
#' @export
t3_cache_schema <- function() .CACHE_SCHEMA

#' Where the shared cache lives
#'
#' Resolved in this order, first match wins:
#' 1. the `root` argument;
#' 2. `getOption("T3Cache.cache_root")`;
#' 3. `getOption("T3GenoTools.cache_root")` (the name this option had before the
#'    cache was shared; still honoured);
#' 4. the environment variable `T3_CACHE`;
#' 5. the environment variable `T3GENOTOOLS_CACHE` -- deprecated, honoured with a
#'    warning once per session, because the cache no longer holds only genotypes;
#' 6. `tools::R_user_dir("T3GenoTools", "data")`.
#'
#' The default path still says `T3GenoTools` on purpose: that is where the
#' existing cache is -- about 9 GB of it -- and renaming the directory would
#' orphan every entry in it. The *data* directory, not the *cache* directory, is
#' also on purpose: macOS treats `~/Library/Caches` as purgeable, and these files
#' take hours to rebuild. Note that it is outside any git repository, and so
#' outside any backup that only covers repositories.
#'
#' Point it somewhere else for a cluster run, e.g. node-local scratch.
#'
#' @param root Optional explicit root.
#' @return A path. It is not created.
#' @examples
#' t3_cache_root("~/scratch/t3cache")
#' @export
t3_cache_root <- function(root = NULL) {
  pick <- function(x) !is.null(x) && length(x) == 1 && !is.na(x) && nzchar(x)
  if (pick(root)) return(path.expand(root))
  opt <- getOption("T3Cache.cache_root")
  if (pick(opt)) return(path.expand(opt))
  opt <- getOption("T3GenoTools.cache_root")
  if (pick(opt)) return(path.expand(opt))
  env <- Sys.getenv("T3_CACHE")
  if (pick(env)) return(path.expand(env))
  env <- Sys.getenv("T3GENOTOOLS_CACHE")
  if (pick(env)) {
    .warn_legacy_envvar()
    return(path.expand(env))
  }
  tools::R_user_dir("T3GenoTools", which = "data")
}

# Once per session: a warning on every cache lookup would bury the output of a
# long run, and the variable still works.
.warn_legacy_envvar <- function() {
  if (isTRUE(.state$warned_legacy_envvar)) return(invisible(NULL))
  .state$warned_legacy_envvar <- TRUE
  warning(structure(class = c("t3cache_deprecated_envvar", "warning", "condition"),
                    list(message = paste0(
                      "T3GENOTOOLS_CACHE is deprecated: the shared cache holds ",
                      "germplasm, observations and designs as well as genotypes. ",
                      "Rename it to T3_CACHE. It is still honoured for now.\n"),
                      call = NULL)))
  invisible(NULL)
}

# Tests need a fresh session's behaviour without a fresh session.
.reset_envvar_warning <- function() {
  .state$warned_legacy_envvar <- NULL
  invisible(NULL)
}

#' A directory inside the shared cache
#'
#' @param db_name The database the entry belongs to -- a name or a slug; it is
#'   folded through [t3_db_slug()], so every spelling of one database gives one
#'   directory.
#' @param tier Subdirectory, e.g. `"germplasm"`, `"vcf"`, `"partials"`.
#'   `NULL` gives the database partition itself.
#' @param create Create the directory if it does not exist.
#' @param root Cache root; `NULL` resolves it with [t3_cache_root()].
#' @return A path.
#' @examples
#' t3_cache_dir("T3/Oat", "germplasm", root = tempdir())
#' @export
t3_cache_dir <- function(db_name, tier = NULL, create = FALSE, root = NULL) {
  p <- file.path(t3_cache_root(root), .CACHE_SCHEMA, t3_db_slug(db_name))
  if (!is.null(tier)) p <- file.path(p, tier)
  if (create) dir.create(p, showWarnings = FALSE, recursive = TRUE)
  p
}
