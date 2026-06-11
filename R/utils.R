#' Null/empty coalescing operator
#'
#' Returns `a` when it is non-`NULL` and a non-empty string; otherwise `b`.
#' Used throughout the package to supply fallbacks for optional inputs.
#'
#' @param a,b Values to coalesce.
#' @return `a` if it is non-`NULL` and `nzchar(a)`, otherwise `b`.
#' @keywords internal
#' @noRd
`%||%` <- function(a, b) if (!is.null(a) && nzchar(a)) a else b

#' Add one author entry to a Zenodo record as a creator
#'
#' Wraps `record$addCreator()`, which — unlike the bare `addPersonOrOrg()` used
#' previously — accepts `role` directly and needs no `type` argument (the missing
#' `type` was why authors with a role failed). Affiliation is passed as
#' `affiliations` (the real zen4R argument name; the old `affiliation` only
#' worked by partial matching), and the role is lower-cased to match zen4R's
#' controlled vocabulary. Authors missing a first or last name are skipped.
#'
#' @param record A [zen4R::ZenodoRecord].
#' @param auth A list with `first`, `last`, and optional `affiliation`, `orcid`,
#'   and `role` fields (as produced by the module's author rows).
#' @keywords internal
#' @noRd
add_record_creator <- function(record, auth) {
  first <- auth[["first"]] %||% ""
  last  <- auth[["last"]]  %||% ""
  if (!nzchar(first) || !nzchar(last)) {
    return(invisible(NULL))
  }
  aff   <- auth[["affiliation"]] %||% ""
  orcid <- auth[["orcid"]] %||% ""
  role  <- if (!is.null(auth[["role"]]) && nzchar(auth[["role"]])) tolower(auth[["role"]]) else NULL

  args <- list(firstname = first, lastname = last)
  if (nzchar(aff))    args$affiliations <- aff
  if (nzchar(orcid))  args$orcid        <- orcid
  if (!is.null(role)) args$role         <- role
  do.call(record$addCreator, args)
}

#' Look up an affiliation in Zenodo's ROR-backed registry
#'
#' Queries Zenodo for an affiliation matching `query` and returns the first
#' matching ROR identifier, or `NULL` if nothing is found / the query is too
#' short / the lookup fails. Uses the lazily-initialised, cached basic metadata
#' manager so it does not hit the network at package load time.
#'
#' @param query Free-text affiliation name to search for.
#' @return A ROR identifier string, or `NULL`.
#' @keywords internal
#' @noRd
search_affiliations <- function(query) {
  if (is.null(query) || !nzchar(query) || nchar(query) < 2) {
    return(NULL)
  }

  tryCatch({
    results <- zenodo_basic_metadata()$getAffiliationByName(query, pretty = TRUE)

    if (!is.null(results) && length(results) > 0) {
      firstId <- results[[1]]

      return(firstId)
    }
    return(NULL)
  }, error = function(e) {
    return(NULL)
  })
}
