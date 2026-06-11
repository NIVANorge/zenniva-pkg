# zenniva

A reusable Shiny module and standalone app for uploading datasets to
[Zenodo](https://zenodo.org) through a single **institutional account**.

It was extracted from the `stop-q-data` Shiny app so there is one source of
truth shared by two consumers:

1. **The standalone institute app** — a self-service Zenodo upload
   tool for everyone at NIVA. Launch it with `run_zenniva_app()`.

## Authentication model

Uploads are performed by a single institutional Zenodo account. The token lives
**only on the server** (supplied as an argument, never sent to the browser).
Authorship is preserved separately from ownership: the record's *creators* come
from the author fields collected in the form, so the institute account owns the
deposit while the real researchers are credited.

Because the app holds the institute token, **the standalone app must be gated
behind institute login / SSO** — see the `auth` argument of `run_zenniva_app()`.
"Log in with Zenodo" (OAuth) is deferred to a later phase.

## Installation

```r
# install.packages("pak")
pak::pkg_install("NIVANorge/zenniva")

# or with remotes:
# remotes::install_github("NIVANorge/zenniva")
```

Both resolve the `Remotes:` entries in `DESCRIPTION` (zen4R and bslib come from
their GitHub development versions).

This repository contains only the R package. The Docker image, Kubernetes
manifests and CI for NIVA's deployed instance live in the private
[NIVANorge/zenniva-app](https://github.com/NIVANorge/zenniva-app)
repository, which installs this package from here.

## Usage

### Standalone institute app

```r
Sys.setenv(ZENSANDTOKEN = "your-sandbox-token")   # test against sandbox first
Sys.setenv(ZENTOKEN = "test")   # will stop accidental upload to Zenodo Prod 
zenniva::run_zenniva_app()
```

### As a module inside another Shiny app (e.g. stop-q-data)

```r
library(shiny)
library(zenniva)

ui <- fluidPage(
  zenodoUI("zen", accept = ".xlsx", default_grant = "101057014",
           default_communities = c("stop-test", "parc", "niva"))
)

server <- function(input, output, session) {
  zenodoServer("zen")   # reads ZENSANDTOKEN / ZENTOKEN by default
}

shinyApp(ui, server)
```

## Refactors applied during extraction

- **Lazy metadata** — licenses and resource types are fetched on first use and
  cached, not at package load time (so `R CMD check` / install don't hit the
  network).
- **Parameterised token + URL** — `zenodo_manager()` / the server arguments
  inject credentials and URLs instead of hardcoding `Sys.getenv()` and the
  sandbox/production endpoints.
- **Neutral defaults** — grant, communities, accepted file types, access rights,
  and the README footer are all parameters with institute-friendly defaults.

## Status

Scaffold. Next steps: `devtools::document()` + `devtools::check()` until clean,
then test an upload against the Zenodo **sandbox** before pointing at production.
