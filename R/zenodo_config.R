# Package-level cache for lazily-fetched, network-backed metadata.
#
# REFACTOR #1 (lazy metadata): the original stop-q-data module fetched licenses
# and resource types at *source time* (ZenodoManager$new() + getLicenses() +
# getResourceTypes() ran the moment the file loaded). In a package, code that
# hits the network on load breaks `R CMD check` and installation. Everything
# here is fetched on first use and memoised in this environment instead.
.zenniva_cache <- new.env(parent = emptyenv())

#' Construct a Zenodo manager for a given environment
#'
#' REFACTOR #2 (parameterised token + URL): the original module hardcoded
#' `Sys.getenv('ZENSANDTOKEN')` / `Sys.getenv('ZENTOKEN')` and the sandbox /
#' production URLs inside the server. This factory injects them instead, so the
#' institute app and stop-q-data can each supply their own credentials while the
#' sandbox-vs-production switch is preserved.
#'
#' @param env Either `"sandbox"` or `"production"`. Selects the default URL,
#'   token environment variable, and logger level when those are not supplied
#'   explicitly.
#' @param token Zenodo API token. Defaults to the `ZENSANDTOKEN` (sandbox) or
#'   `ZENTOKEN` (production) environment variable.
#' @param url Zenodo API base URL. Defaults to the sandbox or production API
#'   endpoint depending on `env`.
#' @param logger zen4R logger level. Defaults to `"DEBUG"` on sandbox and
#'   `"INFO"` on production.
#' @return A [zen4R::ZenodoManager] instance.
#' @export
zenodo_manager <- function(env = c("sandbox", "production"),
                           token = NULL,
                           url = NULL,
                           logger = NULL) {
  env <- match.arg(env)

  if (is.null(url)) {
    url <- if (env == "sandbox") {
      "https://sandbox.zenodo.org/api"
    } else {
      "https://zenodo.org/api"
    }
  }
  if (is.null(token)) {
    token <- if (env == "sandbox") Sys.getenv("ZENSANDTOKEN") else Sys.getenv("ZENTOKEN")
  }
  if (is.null(logger)) {
    logger <- if (env == "sandbox") "DEBUG" else "INFO"
  }

  zen4R::ZenodoManager$new(url = url, token = token, logger = logger)
}

# A tokenless ZenodoManager used purely for read-only lookups (licenses,
# resource types, affiliations). Created once and cached.
zenodo_basic_metadata <- function() {
  if (is.null(.zenniva_cache$basic)) {
    .zenniva_cache$basic <- zen4R::ZenodoManager$new()
  }
  .zenniva_cache$basic
}

# Licenses for the UI select input. Fetched + cached on first use, with a small
# static fallback so the UI still renders when Zenodo is unreachable.
#
# getLicenses()/getResourceTypes() return data frames; selectizeInput() needs a
# named vector (label -> value), so we map the human-readable title to the id
# that Zenodo actually expects. Passing the raw data frame turned every column
# into an option group and left the saved value unselectable on import.
zenodo_license_choices <- function() {
  if (is.null(.zenniva_cache$licenses)) {
    .zenniva_cache$licenses <- tryCatch({
      lic <- zenodo_basic_metadata()$getLicenses(pretty = TRUE)
      stats::setNames(as.character(lic$id),
                      as.character(if (!is.null(lic$title)) lic$title else lic$id))
    }, error = function(e) {
      c("Creative Commons Attribution 4.0 International" = "cc-by-4.0")
    })
  }
  .zenniva_cache$licenses
}

# Resource types for the UI select input. Fetched + cached on first use, with a
# static fallback. Returns a named vector (label -> Zenodo id) — see the note on
# zenodo_license_choices().
#
# NOTE: we read the raw vocabulary (pretty = FALSE) and pull the English title
# ourselves. zen4R's pretty = TRUE uses `title[[1]]`, but Zenodo returns the
# localized title dict with keys in alphabetical order ("de" before "en"), so
# that picks the German label. We want `title$en`.
zenodo_resource_type_choices <- function() {
  if (is.null(.zenniva_cache$resource_types)) {
    .zenniva_cache$resource_types <- tryCatch({
      raw    <- zenodo_basic_metadata()$getResourceTypes(pretty = FALSE)
      ids    <- vapply(raw, function(x) as.character(x$id), character(1))
      labels <- vapply(raw, function(x) {
        as.character(x$title$en %||% x$title[[1]] %||% x$id)
      }, character(1))
      stats::setNames(ids, labels)
    }, error = function(e) {
      c(Dataset = "dataset", Publication = "publication", Software = "software",
        Image = "image", Poster = "poster", Other = "other")
    })
  }
  .zenniva_cache$resource_types
}
