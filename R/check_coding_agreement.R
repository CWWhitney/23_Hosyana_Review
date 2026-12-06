#' Check returned coder sheets and report agreement
#'
#' @description
#' Reads the filled coder sheets (files named `coder_<name>.xlsx`, sheet
#' "coding"), reports rows with empty or invalid labels, prints pairwise
#' agreement and Cohen's kappa, and writes the majority consensus (ties and
#' 3-way splits go to "DISCUSS") with the per-coder labels to `out_file`.
#'
#' @param sheets_dir Directory with the returned coder sheets.
#' @param out_file Output CSV (consensus + disagreements).
#'
#' @return Invisibly, the wide label table including `consensus`.
#' @family agreement
#' @export
check_coding_agreement <- function(sheets_dir = here::here("data", "screening", "coder_sheets"),
                                   out_file = here::here("data", "screening", "human_labels.csv")) {
  files <- list.files(sheets_dir, pattern = "^coder_.*\\.xlsx$", full.names = TRUE)
  ok <- c("include", "exclude", "unsure")

  # read one coder file -> sample_no, label
  read_coder <- function(f) {
    who <- str_match(basename(f), "coder_(.*)\\.xlsx")[, 2]
    d <- readxl::read_excel(f, sheet = "coding") |>
      transmute(sample_no, coder = who, label = str_to_lower(str_squish(label)))
    # complain about anything that is not include / exclude / unsure
    bad <- d |> filter(!label %in% ok | is.na(label))
    if (nrow(bad) > 0) message(who, ": ", nrow(bad), " rows empty or invalid (e.g. sample_no ", paste(head(bad$sample_no, 5), collapse = ", "), ")")
    d
  }
  labels <- map_dfr(files, read_coder) |> filter(label %in% ok)
  wide <- labels |> pivot_wider(names_from = coder, values_from = label)

  # Pairwise agreement + Cohen's kappa
  coders <- setdiff(names(wide), "sample_no")
  pairs <- combn(coders, 2, simplify = FALSE)
  agree <- map_dfr(pairs, ~ tibble::as_tibble_row(c(pair = paste(.x, collapse = " vs "), cohen_kappa(wide[[.x[1]]], wide[[.x[2]]], ok))))
  print(agree)

  # Consensus: majority label; ties / 3-way splits go to discussion
  wide$consensus <- apply(wide[, coders], 1, function(x) {
    tb <- sort(table(x[!is.na(x)]), decreasing = TRUE)
    if (length(tb) == 0) NA else if (length(tb) == 1 || tb[1] > tb[2]) names(tb)[1] else "DISCUSS"
  })
  write_csv(wide, out_file)
  cat("\nConsensus counts:\n")
  print(count(wide, consensus))
  cat("Records to discuss:", sum(wide$consensus == "DISCUSS", na.rm = TRUE), "\n")
  invisible(wide)
}
