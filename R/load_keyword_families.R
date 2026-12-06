#' Keyword families from the `method_categories` chunk of index.Rmd
#'
#' Evaluates the chunk without knitting the report (read-only use of the Rmd),
#' and names the 13 families with [family_codes()].
#'
#' @param rmd Path to the report's `index.Rmd`.
#'
#' @return Named list (one element per METHOD code) of keyword vectors.
#' @family label sources
#' @export
load_keyword_families <- function(rmd = here::here("index.Rmd")) {
  x <- readLines(rmd)
  s <- grep("^```\\{r method_categories", x)
  e <- which(grepl("^```$", x) & seq_along(x) > s)[1]
  env <- new.env()
  eval(parse(text = x[(s + 1):(e - 1)]), env)
  mc <- env$method_categories
  stopifnot(length(mc) == 13)
  names(mc) <- family_codes()
  lapply(mc, function(m) unlist(m[c("main_methods", "subcategory_1", "subcategory_2", "subcategory_3")]))
}
