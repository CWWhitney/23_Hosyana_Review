#' Read returned human coding sheets
#'
#' Reads every `*.xlsx` in `dir`, sheet `"coding"`, as long-format labels
#' (coding_template columns). Read-only; never writes to the sheets.
#'
#' @param dir Directory of returned human sheets.
#'
#' @return Data frame of all sheets, all columns as text.
#' @family label sources
#' @export
read_human_sheets <- function(dir = here::here("data", "gold", "human_sheets_returned")) {
  f <- list.files(dir, pattern = "\\.xlsx$", full.names = TRUE)
  if (!length(f)) stop("No returned human sheets in ", dir, " (sheets are still blank).")
  dplyr::bind_rows(lapply(f, function(x) readxl::read_excel(x, sheet = "coding", col_types = "text")))
}
