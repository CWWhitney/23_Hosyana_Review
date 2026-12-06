#' Cohen's kappa for two raters
#'
#' Chance-corrected agreement between two label vectors. Pairs with a missing
#' label are dropped; labels outside `levels` are ignored by the table.
#'
#' @param a,b Label vectors of equal length (character or factor).
#' @param levels Admissible labels. Defaults to the screening labels.
#' @param digits Rounding for `agree` and `kappa`.
#'
#' @return Named numeric vector: `n` (pairs compared), `agree` (observed
#'   agreement) and `kappa`.
#' @family agreement
#' @export
#' @examples
#' cohen_kappa(c("include", "exclude", "include"), c("include", "exclude", "exclude"))
cohen_kappa <- function(a, b, levels = c("include", "exclude", "unsure"), digits = 3) {
  keep <- !is.na(a) & !is.na(b)
  tab <- table(factor(a[keep], levels), factor(b[keep], levels))
  po <- sum(diag(tab)) / sum(tab)
  pe <- sum(rowSums(tab) * colSums(tab)) / sum(tab)^2
  c(n = sum(tab), agree = round(po, digits), kappa = round((po - pe) / (1 - pe), digits))
}
