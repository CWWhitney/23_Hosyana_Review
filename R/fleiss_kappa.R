#' Fleiss' kappa for three or more raters
#'
#' @param m Records x raters matrix of labels. Rows with any missing label are
#'   dropped.
#' @param levels Admissible labels. Defaults to the screening labels.
#' @param digits Rounding for `kappa`.
#'
#' @return Named numeric vector: `n_records` (complete rows used) and `kappa`.
#' @family agreement
#' @export
#' @examples
#' m <- cbind(r1 = c("include", "exclude", "include", "unsure"),
#'            r2 = c("include", "exclude", "exclude", "unsure"),
#'            r3 = c("include", "exclude", "include", "exclude"))
#' fleiss_kappa(m)
fleiss_kappa <- function(m, levels = c("include", "exclude", "unsure"), digits = 3) {
  m <- m[stats::complete.cases(m), , drop = FALSE]
  n <- ncol(m)
  cnt <- t(apply(m, 1, \(r) table(factor(r, levels))))
  Pi <- (rowSums(cnt^2) - n) / (n * (n - 1))
  pj <- colSums(cnt) / (nrow(m) * n)
  c(n_records = nrow(m), kappa = round((mean(Pi) - sum(pj^2)) / (1 - sum(pj^2)), digits))
}
