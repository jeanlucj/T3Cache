# --- a hash that survives an R upgrade -------------------------------------
# Cache file names are hashes, so the hash must depend on the DATA and nothing
# else. serialize()-based hashes (rlang::hash, digest) do not qualify: format 3
# writes the version of R into the stream, so every R upgrade renames every entry
# and silently rebuilds the whole cache. (Measured: identical partials hash alike
# under R 4.5.2 and differently under R 4.6.1.) This one walks the object and
# hashes its values, types, names and dims as explicit little-endian bytes.
#
# A change to anything in this file renames every entry in the shared cache --
# every project's, not just one's. stable_hash()'s output is pinned by a test.

.emit_chr <- function(con, s) {
  s <- enc2utf8(as.character(s))
  n <- ifelse(is.na(s), -1L, nchar(s, type = "bytes"))
  writeBin(length(s), con, size = 4, endian = "little")
  writeBin(as.integer(n), con, size = 4, endian = "little")
  body <- paste(s[!is.na(s)], collapse = "")
  if (nzchar(body)) writeBin(charToRaw(body), con)
}

.emit <- function(con, x) {
  tag <- function(t) writeBin(charToRaw(t), con)
  if (is.null(x)) return(tag("N"))
  if (is.list(x)) {
    tag("L")
    .emit_chr(con, names(x) %||% character())
    writeBin(length(x), con, size = 4, endian = "little")
    for (el in x) .emit(con, el)
    return(invisible())
  }
  if (is.factor(x)) x <- as.character(x)
  switch(typeof(x),
    character = { tag("C"); .emit_chr(con, x) },
    double    = { tag("D"); writeBin(length(x), con, size = 4, endian = "little")
                  writeBin(as.double(x), con, size = 8, endian = "little") },
    integer   = { tag("I"); writeBin(length(x), con, size = 4, endian = "little")
                  writeBin(as.integer(x), con, size = 4, endian = "little") },
    logical   = { tag("B"); writeBin(length(x), con, size = 4, endian = "little")
                  writeBin(as.integer(x), con, size = 4, endian = "little") },
    stop("cannot hash an object of type ", typeof(x), call. = FALSE))
  d <- dim(x)
  if (!is.null(d)) {
    tag("d"); writeBin(as.integer(d), con, size = 4, endian = "little")
    dn <- dimnames(x)
    if (!is.null(dn)) { tag("n"); .emit(con, lapply(dn, function(v) if (is.null(v)) NULL else unname(v))) }
  } else if (!is.null(names(x))) {
    tag("m"); .emit_chr(con, names(x))
  }
  invisible()
}

.md5_raw <- function(bytes) {
  if ("bytes" %in% names(formals(tools::md5sum))) {           # R >= 4.5.0
    return(unname(tools::md5sum(bytes = bytes)))
  }
  f <- tempfile()
  on.exit(unlink(f))
  writeBin(bytes, f)
  unname(tools::md5sum(f))
}

#' A hash that does not change when R does
#'
#' Hashes the values, types, names and dimensions of an object (atomic
#' vectors, matrices and lists of them) as explicit bytes, instead of hashing
#' its serialization, which embeds the R version. Cache file names are built
#' from it, so the shared cache survives an R upgrade.
#'
#' @param x An atomic vector, matrix, or (nested) list of them.
#' @return A 32-character MD5 hex string.
#' @examples
#' stable_hash(list(a = 1:3, b = "x"))
#' @export
stable_hash <- function(x) {
  con <- rawConnection(raw(0), "wb")
  on.exit(close(con))
  .emit(con, x)
  .md5_raw(rawConnectionValue(con))
}
