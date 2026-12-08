# Shared identifier helpers: DOIs, OpenAlex IDs, matching keys, id blocks.

#' Normalise DOIs
#'
#' Trims, strips a `doi:` scheme and a resolver URL (`https://doi.org/`,
#' `http://dx.doi.org/`, any case) and lower-cases. Does not check that the
#' result is a DOI.
#'
#' @param x Character vector.
#' @return Bare lower-case DOIs; `NA` for `NA` and empty values.
#' @examples
#' eco_normalize_doi(c("https://doi.org/10.1/ABC", "DOI: 10.1/abc", "", NA))
#' @export
eco_normalize_doi <- function(x) {
  x <- trimws(as.character(x))
  x <- sub("^doi:\\s*", "", x, ignore.case = TRUE)
  x <- tolower(trimws(sub(
    "^https?://(dx\\.)?doi\\.org/",
    "",
    x,
    ignore.case = TRUE
  )))
  x[!is.na(x) & !nzchar(x)] <- NA_character_
  x
}

#' OpenAlex IDs
#'
#' `eco_is_oa_id()`: is each value an OpenAlex ID, bare (`W123`), as URL
#' (`https://openalex.org/W123`) or with `openalex:` (`openalex:W123`), in any case? The entity letter is one of
#' `W A S I C P F T K G`; path forms such as `.../domains/2` are not IDs.
#' `eco_oa_id()` normalises IDs to the upper-case bare form `W123` (the
#' ecosystem standard) or the URL form.
#'
#' @param x Character vector.
#' @param form `"bare"` (`W123`) or `"url"` (`https://openalex.org/W123`).
#' @return `eco_oa_id()`: character vector, `NA` where `x` is not an ID.
#'   `eco_is_oa_id()`: logical vector (`FALSE` for `NA`).
#' @seealso [eco_id_key()] for matching ids of any kind.
#' @examples
#' eco_oa_id(c("https://openalex.org/w123", "W123", "openalex:W1", "zenodo:1"))
#' eco_oa_id("W123", "url")
#' @export
eco_oa_id <- function(x, form = c("bare", "url")) {
  form <- match.arg(form)
  x <- trimws(as.character(x))
  bare <- toupper(sub(
    "^(https?://(www\\.)?openalex\\.org/|openalex:)",
    "",
    x,
    ignore.case = TRUE
  ))
  bare[!eco_is_oa_id(x)] <- NA_character_
  if (form == "url") {
    bare[!is.na(bare)] <- paste0("https://openalex.org/", bare[!is.na(bare)])
  }
  bare
}

#' @rdname eco_oa_id
#' @export
eco_is_oa_id <- function(x) {
  !is.na(x) &
    grepl(
      "^(https?://(www\\.)?openalex\\.org/|openalex:)?[WASICPFTKG][0-9]+$",
      trimws(as.character(x)),
      ignore.case = TRUE
    )
}

#' Matching key of an id
#'
#' One key for ids in any form, to match them across corpora: strips
#' `https://openalex.org/` and a leading `openalex:` (any case), keeps the part
#' after the last `/` and upper-cases it. Makes no assumption about the prefix,
#' so `w123`, `W123` and `https://openalex.org/W123` all give `W123`, and
#' `zenodo:10.5281/zenodo.1` gives `ZENODO.1`. Same as openalexAPI's `id_key()`.
#'
#' @param x Character vector.
#' @return Character vector; `NA` stays `NA`.
#' @examples
#' eco_id_key(c("https://openalex.org/W123", "w123", "openalex:W1", "zenodo:10.5281/zenodo.1", NA))
#' @export
eco_id_key <- function(x) {
  x <- sub("^https?://openalex\\.org/", "", as.character(x), ignore.case = TRUE)
  x <- sub("^openalex:", "", x, ignore.case = TRUE)
  toupper(sub("^.*/", "", x))
}

#' ID block of OpenAlex IDs
#'
#' `floor(n / 10000)` of the trailing number `n` of an ID in any form (`W123`,
#' `https://openalex.org/W123`, `https://openalex.org/domains/2`). Groups about
#' 10,000 IDs per block, e.g. for partitioning. Same as `openalexPro::id_block()`.
#'
#' @param ids Character vector of OpenAlex IDs.
#' @return Integer vector (`NA` without a trailing number).
#' @examples
#' eco_id_block(c("W2741809807", "https://openalex.org/W2741809807", "https://openalex.org/domains/2"))
#' @export
eco_id_block <- function(ids) {
  numeric_part <- suppressWarnings(as.numeric(sub(".*?(\\d+)$", "\\1", ids)))
  as.integer(floor(numeric_part / 10000))
}
