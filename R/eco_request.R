# Shared HTTP helper for importers (httr2 is only suggested).

#' A throttled, retrying HTTP request
#'
#' Builds an httr2 request for `url` with the query parameters `...` that
#' sends at most `rate` requests per second per `realm` (shared by all
#' requests of the realm in the session), and retries on 429 and 5xx: after
#' the `Retry-After` header, else (429) until the `x-ratelimit-reset` time
#' (epoch seconds), else with httr2's backoff. Errors carry the response body.
#'
#' It returns the request, so callers can add headers, authentication or a
#' body; they perform it themselves and count it with `eco_requests(realm, 1)`:
#'
#' ```r
#' req <- eco_request("https://zenodo.org/api/records", q = "x", rate = 1 / 2.2, realm = "zenodo")
#' eco_requests("zenodo", 1)
#' httr2::resp_body_json(httr2::req_perform(req))
#' ```
#'
#' Needs the httr2 package (suggested, not imported).
#'
#' @param url The URL.
#' @param ... Query parameters, as for [httr2::req_url_query()]; vectors are
#'   repeated (`.multi = "explode"`), `NULL` ones left out.
#' @param rate Requests per second at most; `NULL` for no throttling.
#' @param realm Name shared by requests that count against one limit.
#' @param max_tries Tries in all, including the first.
#' @return An httr2 request. `eco_requests()`: the number of requests counted
#'   for `realm` in this session, after adding `add`.
#' @export
eco_request <- function(
  url,
  ...,
  rate = NULL,
  realm = "default",
  max_tries = 5
) {
  if (!requireNamespace("httr2", quietly = TRUE)) {
    stop(
      "eco_request() needs the httr2 package: install.packages(\"httr2\").",
      call. = FALSE
    )
  }
  req <- httr2::req_url_query(httr2::request(url), ..., .multi = "explode")
  if (!is.null(rate)) {
    req <- httr2::req_throttle(
      req,
      capacity = 1,
      fill_time_s = 1 / rate,
      realm = realm
    )
  }
  req <- httr2::req_retry(
    req,
    max_tries = max_tries,
    is_transient = function(r) {
      httr2::resp_status(r) %in% c(429, 500, 502, 503, 504)
    },
    after = eco_retry_after
  )
  httr2::req_error(req, body = function(r) httr2::resp_body_string(r))
}

# Seconds to wait before a retry: Retry-After, else x-ratelimit-reset on a 429, else NA (backoff).
eco_retry_after <- function(r) {
  after <- suppressWarnings(httr2::resp_retry_after(r))
  if (length(after) == 1L && !is.na(after)) {
    return(max(0, after))
  }
  reset <- suppressWarnings(as.numeric(httr2::resp_header(
    r,
    "x-ratelimit-reset"
  )))
  if (httr2::resp_status(r) == 429 && length(reset) == 1L && !is.na(reset)) {
    return(max(1, reset - as.numeric(Sys.time()) + 1))
  }
  NA_real_
}

.eco_requests <- new.env(parent = emptyenv())

#' @rdname eco_request
#' @param add Number of requests to add.
#' @export
eco_requests <- function(realm = "default", add = 0) {
  n <- (.eco_requests[[realm]] %||% 0) + add
  assign(realm, n, envir = .eco_requests)
  n
}
