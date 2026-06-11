#' zenniva: Friendly Zenodo Upload Module for NIVA
#'
#' Extracts the Zenodo upload functionality from the stop-q-data Shiny app into a
#' shared, reusable package. Two consumers depend on it: a standalone institute
#' app ([run_zenniva_app()]) and the existing stop-q-data app (which calls
#' [zenodoUI()] / [zenodoServer()] directly).
#'
#' @section Authentication model:
#' Uploads are performed by a single institutional Zenodo account. The token
#' lives only on the server and is supplied to [zenodoServer()] /
#' [run_zenniva_app()] as an argument (never sent to the browser). Authorship is
#' preserved separately from ownership: the record's creators come from the
#' author fields collected in the UI, so the institute account owns the deposit
#' while the real researchers are credited.
#'
#' @keywords internal
"_PACKAGE"

## usethis namespace: start
#' @import shiny
## usethis namespace: end
NULL
