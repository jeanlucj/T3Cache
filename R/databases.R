# One lookup from a database to its cache partition.
#
# Nothing used to stop two repositories spelling the same database differently
# -- "T3/Barley", "T3 Barley", "barley.triticeaetoolbox.org" -- and each
# spelling would have got its own partition of the same database, so neither
# would ever see the other's downloads. Every spelling now folds to one
# canonical name through this table, and the canonical names are BrAPI.R's own
# (BrAPI::listBrAPIConnections()), because that is what callers already pass.
#
# `aliases` holds only spellings that are in use somewhere: the "[SANDBOX]"
# forms come from the synonym-search tool's database list.

.DB_REGISTRY <- list(
  list(name = "T3/Wheat",          slug = "T3_Wheat",
       host = "wheat.triticeaetoolbox.org"),
  list(name = "T3/Wheat Sandbox",  slug = "T3_Wheat_Sandbox",
       host = "wheat-sandbox.triticeaetoolbox.org",
       aliases = "T3/Wheat [SANDBOX]"),
  list(name = "T3/WheatCAP",       slug = "T3_WheatCAP",
       host = "wheatcap.triticeaetoolbox.org"),
  list(name = "T3/Oat",            slug = "T3_Oat",
       host = "oat.triticeaetoolbox.org"),
  list(name = "T3/Oat Sandbox",    slug = "T3_Oat_Sandbox",
       host = "oat-sandbox.triticeaetoolbox.org",
       aliases = "T3/Oat [SANDBOX]"),
  list(name = "T3/Barley",         slug = "T3_Barley",
       host = "barley.triticeaetoolbox.org"),
  list(name = "T3/Barley Sandbox", slug = "T3_Barley_Sandbox",
       host = "barley-sandbox.triticeaetoolbox.org",
       aliases = "T3/Barley [SANDBOX]"),
  list(name = "USDA-GRIN Wheat",   slug = "GRIN_Wheat",
       host = "npgsweb.ars-grin.gov"),
  list(name = "USDA-GRIN Oat",     slug = "GRIN_Oat",
       host = "npgsweb.ars-grin.gov"),
  list(name = "USDA-GRIN Barley",  slug = "GRIN_Barley",
       host = "npgsweb.ars-grin.gov"),
  list(name = "Cassavabase",       slug = "Cassavabase",
       host = "cassavabase.org"),
  list(name = "SugarKelpBase",     slug = "SugarKelpBase",
       host = "sugarkelpbase.org")
)

# Fold a spelling to something comparable: alphanumerics only, upper case.
# "T3/Oat", "t3_oat" and "/T3//Oat/" all become "T3OAT".
.fold <- function(x) toupper(gsub("[^A-Za-z0-9]+", "", x))

#' The databases this cache knows how to partition
#'
#' @return A data frame with one row per database: `name` (the canonical name,
#'   as `BrAPI::listBrAPIConnections()` spells it), `slug` (its cache partition)
#'   and `host`.
#' @examples
#' t3_databases()
#' @export
t3_databases <- function() {
  data.frame(
    name = vapply(.DB_REGISTRY, `[[`, character(1), "name"),
    slug = vapply(.DB_REGISTRY, `[[`, character(1), "slug"),
    host = vapply(.DB_REGISTRY, `[[`, character(1), "host"),
    stringsAsFactors = FALSE
  )
}

# name -> row. A spelling that would match two different databases is left out
# rather than resolved to the first: the three USDA-GRIN databases share one
# host, so the host alone does not say which crop is meant.
.registry_index <- function() {
  if (is.null(.state$db_index)) {
    keys <- character(0)
    rows <- integer(0)
    for (i in seq_along(.DB_REGISTRY)) {
      db <- .DB_REGISTRY[[i]]
      spellings <- unique(c(db$name, db$slug, db$host, db$aliases))
      spellings <- spellings[!is.na(spellings) & nzchar(spellings)]
      keys <- c(keys, .fold(spellings))
      rows <- c(rows, rep(i, length(spellings)))
    }
    keep <- !duplicated(keys)
    ambiguous <- unique(keys[duplicated(keys)])
    ambiguous <- ambiguous[vapply(ambiguous, function(k)
      length(unique(rows[keys == k])) > 1L, logical(1))]
    keep <- keep & !(keys %in% ambiguous)
    idx <- rows[keep]
    names(idx) <- keys[keep]
    .state$db_index <- idx
  }
  .state$db_index
}

.lookup_db <- function(db_name) {
  if (!is.character(db_name) || length(db_name) != 1L || is.na(db_name)) {
    stop("`db_name` must be a single, non-NA string.", call. = FALSE)
  }
  idx <- .registry_index()
  i <- match(.fold(db_name), names(idx))
  if (is.na(i)) NULL else .DB_REGISTRY[[idx[[i]]]]
}

#' The canonical name of a database
#'
#' Folds any known spelling of a database -- its BrAPI.R name, its cache
#' partition, its host, or a historical spelling such as `"T3/Oat [SANDBOX]"`
#' -- to the one canonical name. A name that is not in [t3_databases()] is
#' returned unchanged: the registry exists to stop known databases being spelled
#' two ways, not to forbid new ones.
#'
#' @param db_name A database name.
#' @return A single string.
#' @examples
#' t3_db_name("barley.triticeaetoolbox.org")
#' t3_db_name("T3/Oat [SANDBOX]")
#' @export
t3_db_name <- function(db_name) {
  db <- .lookup_db(db_name)
  if (is.null(db)) db_name else db$name
}

#' The cache partition for a database
#'
#' `"T3/Oat"` becomes `"T3_Oat"`, and so do `"T3 Oat"`, `"T3_Oat"` and
#' `"oat.triticeaetoolbox.org"`: one database, one partition, whatever the
#' caller called it. This is the convention `BrAPI_pedigree_relmat` already used
#' for its `output/T3_Oat/` directory.
#'
#' A name the registry does not know is slugified the old way -- every run of
#' non-alphanumerics becomes one underscore -- so a new or private Breedbase
#' instance still works. The slug is idempotent: feeding a slug back in returns
#' it unchanged.
#'
#' @param db_name A database name.
#' @return A single string safe to use as a directory name.
#' @examples
#' t3_db_slug("T3/Barley")
#' t3_db_slug("barley-sandbox.triticeaetoolbox.org")
#' @export
t3_db_slug <- function(db_name) {
  db <- .lookup_db(db_name)
  if (!is.null(db)) return(db$slug)
  s <- gsub("[^A-Za-z0-9]+", "_", db_name)
  s <- gsub("^_+|_+$", "", s)
  if (!nzchar(s)) {
    stop("db_name '", db_name, "' has no usable characters.", call. = FALSE)
  }
  s
}
