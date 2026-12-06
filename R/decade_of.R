#' Decade label for a publication year
#'
#' @param y Numeric years.
#'
#' @return Character: `"<1980"` or `"1980s"`, `"1990s"`, ...
#' @family matrix outputs
#' @export
#' @examples
#' decade_of(c(1975, 1984, 2021))
decade_of <- function(y) ifelse(y < 1980, "<1980", paste0(floor(y / 10) * 10, "s"))
