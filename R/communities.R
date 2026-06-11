#' Report whether a Zenodo record is actually published
#'
#' zen4R's `publishRecord()` can return without raising an error yet leave the
#' record as an unpublished **draft** (for example when Zenodo rejects
#' publication on validation). Reporting that as success is what produced a
#' "successful upload" message with a broken `/records/<id>` link pointing at a
#' record that only exists as a draft. This queries the published-records
#' endpoint directly and reports the record's true state.
#'
#' On InvenioRDM a published record is retrievable at `/records/<id>` and
#' carries `is_published = TRUE` / `status = "published"`; an unpublished draft
#' returns 404 there (the published view does not exist yet).
#'
#' @param api_base Zenodo API base URL (e.g. `"https://zenodo.org/api"`).
#' @param token Zenodo API token.
#' @param record_id Record ID to check.
#' @return One of `"published"`, `"draft"`, or `"unknown"` (when the state can't
#'   be determined, e.g. a network error — callers should not treat this as a
#'   failure).
#' @export
record_publish_state <- function(api_base, token, record_id) {
  auth <- httr::add_headers(Authorization = paste("Bearer", token))
  resp <- tryCatch(
    httr::GET(sprintf("%s/records/%s", api_base, record_id), auth, httr::accept_json()),
    error = function(e) NULL
  )
  if (is.null(resp)) return("unknown")
  status <- httr::status_code(resp)
  if (status == 404) return("draft")
  body <- tryCatch(httr::content(resp, as = "parsed", type = "application/json"),
                   error = function(e) NULL)
  if (status >= 200 && status < 300 && !is.null(body)) {
    if (isTRUE(body$is_published) || identical(body$status, "published")) return("published")
    return("draft")
  }
  "unknown"
}

#' Submit a published record to a single Zenodo community
#'
#' zen4R's `submitRecordToCommunities()` returns `NULL` on any HTTP status that
#' is not exactly 200, which produces false negatives: Zenodo can accept the
#' submission and create the inclusion/review request (a 2xx response) yet the
#' caller sees `NULL` and reports failure. It also can't tell "community not
#' found" apart from "rejected". This helper is kept deliberately (see the
#' zen4R fragilities documented in the package handoff).
#'
#' It resolves the community first (so a mistyped identifier gives a clear
#' message), then POSTs the submission and interprets the response robustly:
#' \itemize{
#'   \item any 2xx with no per-community errors -> success
#'   \item any 2xx with errors in the body -> failed, with the error message
#'   \item non-2xx -> failed, with Zenodo's message
#' }
#'
#' @param api_base Zenodo API base URL (e.g. `"https://zenodo.org/api"`).
#' @param token Zenodo API token.
#' @param record_id ID of the published record to submit.
#' @param community Community identifier (URL slug).
#' @param message Optional message attached to the submission request.
#' @param max_attempts Maximum number of POST attempts. Some failures are
#'   transient — most importantly "the persistent identifier is not registered",
#'   which happens because Zenodo registers the DOI with DataCite
#'   *asynchronously* after publishing, so a submission fired immediately after
#'   publish loses a race it will win a few seconds later. When `max_attempts`
#'   > 1 such failures are retried, sleeping `retry_wait` seconds between tries.
#' @param retry_wait Seconds to wait between retries.
#' @return `list(ok = TRUE)` on success or
#'   `list(ok = FALSE, reason = "...")` on failure.
#' @export
submit_record_to_community <- function(api_base, token, record_id, community, message = NULL,
                                        max_attempts = 1L, retry_wait = 3) {
  auth <- httr::add_headers(Authorization = paste("Bearer", token))

  # Resolve the community first so a mistyped identifier gives a clear message.
  com_resp <- tryCatch(
    httr::GET(
      sprintf("%s/communities/%s", api_base, utils::URLencode(community, reserved = TRUE)),
      auth, httr::accept_json()
    ),
    error = function(e) NULL
  )
  if (is.null(com_resp)) {
    return(list(ok = FALSE, reason = "Could not reach Zenodo to look up the community (network error or timeout). Please try again."))
  }
  if (httr::status_code(com_resp) >= 400) {
    return(list(ok = FALSE, reason = sprintf(
      "Community '%s' was not found on Zenodo. Check the identifier (use the community's URL slug, e.g. the part after /communities/).",
      community
    )))
  }
  com    <- tryCatch(httr::content(com_resp, as = "parsed", type = "application/json"),
                     error = function(e) NULL)
  com_id <- com$id %||% community

  payload <- list(communities = list(list(id = com_id)))
  if (!is.null(message) && nzchar(message)) {
    payload$communities[[1]]$comment <- list(payload = list(content = message, format = "html"))
  }
  body_json <- jsonlite::toJSON(payload, auto_unbox = TRUE)

  # A failed-but-likely-to-succeed-on-retry condition (the DOI-registration race
  # above, or a transient 5xx / timeout). Zenodo can return a 504 HTML page when
  # busy; parsing that as JSON fails, so we never assume the body is JSON.
  is_transient <- function(reason) {
    !is.null(reason) && grepl(
      "not registered|persistent identifier|temporarily unavailable|timeout|try again",
      reason, ignore.case = TRUE
    )
  }

  attempt <- function() {
    resp <- tryCatch(
      httr::POST(
        sprintf("%s/records/%s/communities", api_base, record_id),
        auth, httr::content_type_json(), httr::accept_json(),
        body = body_json
      ),
      error = function(e) NULL
    )
    if (is.null(resp)) {
      return(list(ok = FALSE, transient = TRUE,
                  reason = "Could not reach Zenodo (network error or timeout). Please try again."))
    }
    status <- httr::status_code(resp)
    body   <- tryCatch(
      httr::content(resp, as = "parsed", type = "application/json"),
      error = function(e) NULL
    )

    if (status >= 200 && status < 300) {
      errs <- body$errors
      if (!is.null(errs) && length(errs) > 0) {
        msgs   <- vapply(errs, function(e) as.character(e$message %||% "Submission rejected"), character(1))
        reason <- paste(unique(msgs), collapse = "; ")
        return(list(ok = FALSE, reason = reason, transient = is_transient(reason)))
      }
      return(list(ok = TRUE))
    }

    if (status >= 500) {
      return(list(ok = FALSE, transient = TRUE, reason = sprintf(
        "Zenodo is temporarily unavailable (HTTP %s). Please try again shortly.", status
      )))
    }

    reason <- body$message %||% sprintf("Zenodo returned HTTP %s", status)
    if (!is.null(body$errors) && length(body$errors) > 0) {
      detail <- vapply(body$errors, function(e) {
        paste0(e$field %||% "", if (!is.null(e$field)) ": " else "", e$message %||% "")
      }, character(1))
      reason <- paste0(reason, " (", paste(detail, collapse = "; "), ")")
    }
    list(ok = FALSE, reason = reason, transient = is_transient(reason))
  }

  res   <- attempt()
  tries <- 1L
  while (!isTRUE(res$ok) && isTRUE(res$transient) && tries < max_attempts) {
    Sys.sleep(retry_wait)
    res   <- attempt()
    tries <- tries + 1L
  }
  res$transient <- NULL
  res
}
