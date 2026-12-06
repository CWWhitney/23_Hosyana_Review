#' Cohen's kappa for two 0/1 vectors
#'
#' @param a,b Numeric or logical vectors of equal length without missing values.
#'
#' @return Kappa, or `NA` when expected agreement is 1.
#' @family agreement
#' @export
#' @examples
#' kappa_binary(c(1, 0, 1, 1), c(1, 0, 0, 1))
kappa_binary <- function(a, b) {
  po <- mean(a == b)
  pe <- mean(a) * mean(b) + (1 - mean(a)) * (1 - mean(b))
  if (pe == 1) NA else (po - pe) / (1 - pe)
}
