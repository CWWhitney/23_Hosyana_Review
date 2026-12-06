#' Polite GET: throttled, retries 5xx/429 with backoff
#'
#' @param url URL.
#' @param query Named list of query parameters.
#' @param rate Maximum requests per second.
#' @param headers Named list of extra headers.
#' @param ua User agent string.
#' @return `list(code, body)`; `code` 0 = network error (not cached).
#' @noRd
api_get <- function(url, query = list(), rate = 3, headers = list(),
                    ua = "hosyana-review-recovery (R httr2)") {
  tryCatch(
    {
      req <- httr2::request(url) |>
        httr2::req_url_query(!!!query) |>
        httr2::req_user_agent(ua) |>
        httr2::req_throttle(rate = rate) |>
        httr2::req_retry(
          max_tries = 4, backoff = ~5,
          is_transient = \(r) httr2::resp_status(r) %in% c(429, 500, 502, 503, 504)
        ) |>
        httr2::req_error(is_error = \(r) FALSE)
      if (length(headers)) req <- httr2::req_headers(req, !!!headers)
      resp <- httr2::req_perform(req)
      list(
        code = httr2::resp_status(resp),
        body = if (httr2::resp_status(resp) == 200) httr2::resp_body_json(resp, simplifyVector = FALSE) else NULL
      )
    },
    error = function(e) list(code = 0, body = NULL)
  )
}
