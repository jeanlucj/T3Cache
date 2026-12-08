# Progress reporting.
#
# A cache cannot call its consumer's narration helpers, and the consumers each
# have their own. So the package reports by signalling classed *message*
# conditions, and lets a caller substitute its own reporter through the `on_hit`
# and `on_rebuild` arguments of [keyed_read()] (T3GenoTools does: it routes them
# into its own `t3geno_progress` conditions).
#
# A rebuild reason is deliberately NOT optional: it explains why a step that
# normally takes seconds is about to take an hour, and which setting caused it,
# so it has to survive a batch run. A cache hit is, which is why `on_hit`
# defaults to nothing.

.signal_msg <- function(class, text, ...) {
  cond <- structure(
    class = c(class, "t3cache_progress", "message", "condition"),
    list(message = paste0(text, "\n"), call = NULL, ...))
  message(cond)
  invisible(NULL)
}

#' Report a cache hit or a rebuild
#'
#' The default reporters of [keyed_read()]. Both signal a classed message --
#' `t3cache_hit` or `t3cache_rebuild`, each inheriting `t3cache_progress` and
#' `message` -- so a caller can re-route them with
#' `withCallingHandlers()` (and silence them with
#' `invokeRestart("muffleMessage")`), and `suppressMessages()` silences them.
#' With no handler they print like any message.
#'
#' @param path The cache file concerned.
#' @param reasons Why the entry is being rebuilt, from [cache_key_diff()].
#' @return `NULL`, invisibly.
#' @examples
#' suppressMessages(cache_rebuild_message("grm_abc.rds", "impute: mean -> glmnet"))
#' @name cache_messages
NULL

#' @rdname cache_messages
#' @export
cache_hit_message <- function(path) {
  .signal_msg("t3cache_hit", paste0("  using cached ", basename(path)),
              path = path)
}

#' @rdname cache_messages
#' @export
cache_rebuild_message <- function(path, reasons) {
  .signal_msg("t3cache_rebuild",
              paste0(basename(path), " -- rebuilding\n",
                     paste0("    ", reasons, collapse = "\n")),
              path = path, reasons = reasons)
}
