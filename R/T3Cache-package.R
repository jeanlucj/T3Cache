#' T3Cache: one shared, database-partitioned cache for T3 data
#'
#' Every project that reads a Triticeae Toolbox (T3) Breedbase instance used to
#' keep its own cache. This package holds the primitives they now share, and
#' nothing else: it knows about files, keys and locks, not about genotypes,
#' phenotypes or BrAPI.
#'
#' * [t3_cache_root()] / [t3_cache_dir()] -- where a cached thing lives. One
#'   per-user root, partitioned by database, because Breedbase DbIds repeat
#'   across the wheat, barley and oat instances.
#' * [t3_db_slug()] / [t3_databases()] -- the one lookup from a database name to
#'   its partition, so two callers spelling `T3/Barley` differently cannot end
#'   up with two partitions of the same database.
#' * [cache_key()], [keyed_read()], [keyed_write()] -- request-keyed entries. The
#'   file name is a hash of the request and a sidecar holds the request itself,
#'   so a miss can say which setting changed.
#' * [stable_hash()] -- a hash of an object's values, not of its serialization,
#'   so an R upgrade does not rename every cache entry.
#' * [with_cache_lock()] -- the cache is shared by every project on the machine,
#'   so a lock can be held by a process in another repository.
#'
#' @keywords internal
"_PACKAGE"

# The packages that import this one all use rlang's %||%; this one has no
# dependencies to spare for it. (base R gained %||% in 4.4.0.)
`%||%` <- function(x, y) if (is.null(x)) y else x

.state <- new.env(parent = emptyenv())
