#' Short display labels for codebook codes
#'
#' @param cb Path to the Keeney codebook CSV.
#'
#' @return Tibble with `dimension`, `code_id` and `short` (display label) for the
#'   METHOD, STAGE and DOMAIN codes.
#' @family matrix outputs
#' @export
code_labels <- function(cb = here::here("data", "codebook", "keeney_codebook.csv")) {
  x <- read_csv(cb, show_col_types = FALSE) |> filter(dimension %in% c("METHOD", "STAGE", "DOMAIN"))
  short <- c(
    M01_DA = "Decision analysis", M02_PROBABILISTIC = "Probabilistic", M03_BAYESIAN = "Bayesian", M04_MCDA = "MCDA",
    M05_TREES = "Trees / infl. diagrams", M06_OPTIMIZATION = "Optimisation", M07_GAME = "Game theory",
    M08_FUZZY = "Fuzzy", M09_RDM = "Robust / deep uncert.", M10_AI = "Expert systems / AI",
    M11_REAL_OPTIONS = "Real options", M12_EXPERT = "Delphi / expert judg.", M13_BEHAVIORAL = "Behavioural",
    S1_FRAMING = "S1 Framing", S2_OBJ_ALT = "S2 Objectives/alt.", S3_UNCERTAINTY = "S3 Uncertainty",
    S4_PREFERENCES = "S4 Preferences", S5_EVALUATION = "S5 Evaluation", S6_SENSITIVITY = "S6 Sensitivity",
    S7_VOI = "S7 Value of info.", S8_IMPLEMENTATION = "S8 Implementation",
    D01_HEALTH = "Health", D02_AGRI_FOOD = "Agri / food", D03_ENV_WATER = "Environment / water",
    D04_ENERGY_ENGINEERING = "Energy / engineering", D05_BUSINESS_FINANCE = "Business / finance",
    D06_POLICY_DEV = "Policy / development", D07_IT_SECURITY = "IT / security"
  )
  x |>
    mutate(short = coalesce(unname(short[code_id]), label)) |>
    select(dimension, code_id, short)
}
