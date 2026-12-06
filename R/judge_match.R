#' Accept / review / reject a candidate record match
#'
#' Same rule as `enrich_records()`: title similarity >= `min_sim`, year gap
#' <= 1 and first-author surname found in the candidate's authors.
#' `"accept"`: all three. `"review"`: similarity >= `ver_sim` and year ok but
#' another rule fails (an author mismatch is the usual sign of a different
#' work, so it is queued, never accepted), or identical title with no author
#' info. `"reject"`: everything else.
#'
#' @param cand_title,cand_year,cand_authors Candidate title, year and authors
#'   (a single string).
#' @param r One-row list/data frame of our record with `title_n` (normalised
#'   title), `year` and `surname` (normalised first-author surname).
#' @param min_sim Title similarity to accept.
#' @param ver_sim Title similarity below which a candidate is rejected.
#'
#' @return A list with `sim`, `ygap`, `author_ok`, `has_cand_authors` and
#'   `verdict`.
#' @family record matching
#' @export
#' @examples
#' r <- list(title_n = "decision analysis", year = 2010, surname = "smith")
#' judge_match("Decision analysis", 2010, "Smith, J.", r)$verdict
judge_match <- function(cand_title, cand_year, cand_authors, r,
                        min_sim = 0.95, ver_sim = 0.90) {
  sim <- title_sim(cand_title %||% "", r$title_n)
  ygap <- if (is.na(r$year) || is.na(cand_year %||% NA)) NA_real_ else abs(r$year - as.numeric(cand_year))
  has_auth <- !is.null(cand_authors) && !is.na(cand_authors) && nzchar(cand_authors)
  auth <- r$surname == "" || (has_auth && str_detect(norm_text(cand_authors), fixed(r$surname)))
  year_ok <- is.na(ygap) || ygap <= 1
  verdict <- if (sim >= min_sim && year_ok && auth) {
    "accept"
  } else if (sim >= ver_sim && year_ok) {
    "review"
  } else {
    "reject"
  }
  list(sim = sim, ygap = ygap, author_ok = auth, has_cand_authors = has_auth, verdict = verdict)
}
