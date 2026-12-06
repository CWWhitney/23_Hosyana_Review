#' Create an on-disk answer cache (named list in an `.rds` file)
#'
#' Returns an environment with `has(key)`, `get(key)`, `put(key, value)`,
#' `save()` and `data()`. `put()` saves to disk every `save_every` new answers.
#'
#' @param path Path of the `.rds` cache file; loaded if it exists.
#' @param save_every Save to disk after this many `put()` calls.
#' @param none_for_null If `TRUE`, `put(key, NULL)` stores `"none"`.
#'
#' @return An environment of cache functions.
#' @noRd
new_cache <- function(path, save_every = 100, none_for_null = TRUE) {
  data <- if (file.exists(path)) readRDS(path) else list()
  n_new <- 0
  self <- new.env()
  self$has <- function(key) key %in% names(data)
  self$get <- function(key) data[[key]]
  self$data <- function() data
  self$put <- function(key, value) {
    data[[key]] <<- if (none_for_null && is.null(value)) "none" else value
    n_new <<- n_new + 1
    if (n_new %% save_every == 0) saveRDS(data, path)
    invisible(NULL)
  }
  self$save <- function() saveRDS(data, path)
  self
}
