# Request keys.
#
# Everything but a downloaded file and a dosage matrix is request-keyed: the file
# name carries a hash of the request and a sidecar .key.rds carries the request
# itself. Hash-named rather than fixed-named because the cache is SHARED -- two
# projects asking the same question about different accessions must not overwrite
# each other's answer. The sidecar keeps what a fixed name was good at: when a
# request misses, the nearest previous request is diffed against it, so a rebuild
# still says which setting changed.

#' Build a request key
#'
#' Pass only what actually shaped the result: a parameter the step ignores
#' causes rebuilds that change nothing. Character vectors are sorted and
#' de-duplicated, so a reordered accession list is not a different request;
#' numbers are stored as doubles, so `1000L` and `1000` are the same request.
#'
#' @param ... Named components.
#' @return A named list.
#' @examples
#' identical(cache_key(a = c("y", "x"), n = 1000L), cache_key(a = c("x", "y"), n = 1000))
#' @export
cache_key <- function(...) {
  key <- list(...)
  if (is.null(names(key)) || any(!nzchar(names(key)))) {
    stop("cache_key() components must all be named.", call. = FALSE)
  }
  lapply(key, function(v) {
    if (is.null(v)) return(NULL)
    if (is.character(v) || is.factor(v)) return(sort(unique(as.character(v))))
    if (is.numeric(v)) {
      v <- as.numeric(v)
      if (length(v) > 1) v <- sort(unique(v))
      return(v)
    }
    v
  })
}

.key_hash <- function(key) substr(stable_hash(key), 1, 16)

#' The file a request-keyed entry would occupy
#'
#' @param dir Cache directory, from [t3_cache_dir()].
#' @param stem File-name prefix, e.g. `"germplasm"` or `"proto47"`.
#' @param key A [cache_key()].
#' @return A path. Its sidecar is the same path with `.key.rds` in place of
#'   `.rds`.
#' @examples
#' keyed_path(tempdir(), "germplasm", cache_key(db = "T3/Oat"))
#' @export
keyed_path <- function(dir, stem, key) {
  file.path(dir, paste0(stem, "_", .key_hash(key), ".rds"))
}

.key_file <- function(path) paste0(tools::file_path_sans_ext(path), ".key.rds")

#' Human-readable differences between two requests
#'
#' What makes a rebuild explicable: the answer to "why is this running again?".
#'
#' @param old,new Two [cache_key()]s.
#' @return A character vector, one line per component that differs; empty when
#'   the requests are the same.
#' @examples
#' cache_key_diff(cache_key(impute = "mean"), cache_key(impute = "glmnet"))
#' @export
cache_key_diff <- function(old, new) {
  fields <- union(names(old), names(new))
  diffs <- vapply(fields, function(f) {
    a <- old[[f]]; b <- new[[f]]
    if (isTRUE(all.equal(a, b))) return(NA_character_)
    if (is.null(a)) return(sprintf("%s: unset -> %s", f, .key_show(b)))
    if (is.null(b)) return(sprintf("%s: %s -> unset", f, .key_show(a)))
    if (is.character(a) && is.character(b) && (length(a) > 1 || length(b) > 1)) {
      return(sprintf("%s: %d -> %d values%s%s", f, length(a), length(b),
                     .key_examples("+", setdiff(b, a)),
                     .key_examples("-", setdiff(a, b))))
    }
    sprintf("%s: %s -> %s", f, .key_show(a), .key_show(b))
  }, character(1))
  unname(diffs[!is.na(diffs)])
}

.key_show <- function(v, n = 6) {
  if (is.null(v)) return("unset")
  # An object that formats itself to one line says it better than we can -- the
  # EM control object in T3GenoTools' keys is the case this exists for.
  if (!is.null(attr(v, "class"))) {
    f <- utils::getS3method("format", class(v)[1], optional = TRUE)
    if (is.function(f)) {
      out <- tryCatch(as.character(f(v)), error = function(e) NULL)
      if (length(out) == 1L) return(out)
    }
  }
  if (is.list(v)) return(sprintf("<list of %d>", length(v)))
  if (length(v) == 1) return(as.character(v))
  if (length(v) <= n && (is.numeric(v) || is.logical(v))) {
    return(paste(format(v, trim = TRUE), collapse = " "))
  }
  sprintf("%d values", length(v))
}

.key_examples <- function(sign, v, n = 3) {
  if (!length(v)) return("")
  sprintf(" (%s%s%s)", sign, paste(utils::head(v, n), collapse = paste0(", ", sign)),
          if (length(v) > n) ", ..." else "")
}
