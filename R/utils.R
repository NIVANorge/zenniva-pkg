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
#' `type` was why authors with a role failed). The role is lower-cased to match
#' zen4R's controlled vocabulary.
#'
#' Two creator types are supported, mirroring Zenodo's own creator form:
#'   * `"personal"` (the default) — a person, identified by `first`/`last`, with
#'     `affiliation` passed as `affiliations` (the real zen4R argument name; the
#'     old `affiliation` only worked by partial matching) and an optional ORCID
#'     in `orcid`. Skipped if either name part is missing.
#'   * `"organizational"` — an organization, identified by `name`, with an
#'     optional ROR in `orcid` (the form reuses the identifier field for both
#'     ORCID and ROR). zen4R treats a creator with only `name` (no
#'     firstname/lastname) as organizational. Skipped if `name` is missing.
#'
#' @param record A [zen4R::ZenodoRecord].
#' @param auth A list with a `type` of `"personal"` or `"organizational"` and
#'   the relevant fields (`first`/`last`/`affiliation`/`orcid` for a person,
#'   `name`/`orcid` for an organization), plus an optional `role`, as produced
#'   by the module's author rows.
#' @keywords internal
#' @noRd
add_record_creator <- function(record, auth) {
  type  <- auth[["type"]] %||% "personal"
  orcid <- auth[["orcid"]] %||% ""
  role  <- if (!is.null(auth[["role"]]) && nzchar(auth[["role"]])) tolower(auth[["role"]]) else NULL

  if (identical(type, "organizational")) {
    name <- auth[["name"]] %||% ""
    if (!nzchar(name)) {
      return(invisible(NULL))
    }
    args <- list(name = name)
    if (nzchar(orcid))  args$ror  <- orcid  # identifier field carries the ROR
    if (!is.null(role)) args$role <- role
    return(do.call(record$addCreator, args))
  }

  first <- auth[["first"]] %||% ""
  last  <- auth[["last"]]  %||% ""
  if (!nzchar(first) || !nzchar(last)) {
    return(invisible(NULL))
  }
  aff <- auth[["affiliation"]] %||% ""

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

    # Collect candidate identifiers. With pretty = TRUE this is a data frame with
    # one row per match and an `id` column; guard the other shapes too.
    ids <- if (is.data.frame(results) && !is.null(results$id)) {
      as.character(results$id)
    } else if (length(results) > 0) {
      as.character(unlist(results, use.names = FALSE))
    } else {
      character(0)
    }
    ids <- ids[nzchar(ids)]
    if (length(ids) == 0) return(NULL)

    # A single name can match several registries — e.g. "Norwegian University of
    # Science and Technology" returns both a ROR id ("05xg72x27") and an EDMO id
    # ("edmo:1419"). Prefer a bare ROR id (no scheme prefix), and always return a
    # single string: returning the whole vector breaks the ROR link rendering
    # ("Text to be written must be a length-one character vector").
    ror <- ids[!grepl(":", ids, fixed = TRUE)]
    if (length(ror) > 0) ror[[1]] else ids[[1]]
  }, error = function(e) {
    return(NULL)
  })
}
