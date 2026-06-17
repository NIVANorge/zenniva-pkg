#' Zenodo upload module UI
#'
#' The UI half of the Zenodo upload Shiny module. Pair it with [zenodoServer()]
#' using the same `id`.
#'
#' REFACTOR #3 (strip STOP-specific defaults): the accepted file types, the
#' default grant, the upload/update community lists, and the access-rights
#' choices are all parameters with neutral defaults, instead of the hardcoded
#' STOP values (`"101057014"`, `stop-test`/`parc`/`niva`, `.xlsx`-only).
#'
#' REFACTOR #1 (lazy metadata): license and resource-type choices are fetched
#' on first call via cached helpers, not at package load time.
#'
#' @param id Module namespace ID.
#' @param accept File types accepted by the upload control, passed to
#'   [shiny::fileInput()]. Defaults to `NULL` (any file) for general institute
#'   use. Pass `".xlsx"` to restrict, e.g. for stop-q-data.
#' @param default_grant Default value for the grant agreement ID field.
#'   Defaults to `""` (no grant).
#' @param default_communities Character vector of community IDs offered (and
#'   pre-selected) in the upload section. Defaults to `NULL`.
#' @param access_choices Named character vector of access-rights options.
#'   Defaults to open access only, because zen4R's access-policy methods are
#'   currently broken (all records must be public/open). Pass the embargoed /
#'   restricted options back in once zen4R supports them.
#' @return A [bslib::card_body()] UI definition.
#' @export
zenodoUI <- function(id,
                     accept = NULL,
                     default_grant = "",
                     default_communities = NULL,
                     access_choices = c("Open access" = "public")) {
  ns <- NS(id)

  bslib::card_body(
    fillable = FALSE,
    # ===== Environment card =====
    div(
      style = "background-color: #f8f9fa; border: 2px solid #dee2e6; border-radius: 6px; padding: 15px; margin-bottom: 20px;",
      div(
        style = "display: flex; justify-content: space-between; align-items: center; flex-wrap: wrap; gap: 15px;",
        div(
          style = "display: flex; align-items: center; gap: 10px;",
          tags$strong("Environment:"),
          shinyWidgets::switchInput(
            inputId = ns("zenEnvironment"),
            label = NULL,
            onLabel = "Sandbox",
            offLabel = "Production",
            value = TRUE,  # Default to sandbox for safety
            onStatus = "warning",
            offStatus = "danger",
            size = "default",
            labelWidth = "0px",
            handleWidth = "100px",
            width = "250px"
          )
        )
      ),
      uiOutput(ns("environmentWarning"))
    ),

    # ===== Top two-column row: Import + Communities (left) | Update (right) =====
    # Same 8/4 split as the form/README columns below, so the Update box lines
    # up with the README preview column.
    bslib::layout_columns(
      col_widths = c(4, 8),

      # ---------- LEFT: Import from JSON + Communities ----------
      div(
        # Import from JSON (pre-fill the form). Sits above the fields so a
        # previously exported form can be loaded first; it only pre-fills the
        # metadata fields below. The data-file upload further down is solely
        # for the file(s) published to Zenodo.
        div(
          style = "margin-bottom: 20px; padding: 15px; background-color: #f8f9fa; border: 1px solid #dee2e6; border-radius: 6px;",
          tags$h5(
            style = "margin-top: 0; margin-bottom: 10px; color: #198754; border-bottom: 2px solid #198754; padding-bottom: 5px;",
            icon("file-import"), " Import from JSON"
          ),
          tags$p(
            style = "color: #6c757d; font-size: 0.9em; margin-bottom: 10px;",
            "Optional: pre-fill the form from a previously exported file. ",
            "Nothing is uploaded to Zenodo."
          ),
          fileInput(
            ns("importData"),
            NULL,
            accept = ".json",
            buttonLabel = "Choose file",
            placeholder = "No file selected",
            width = "300px"
          )
        ),

        # Communities (placed right after Import; always includes NIVA)
        div(
          style = "margin-bottom: 20px; padding: 15px; background-color: #f8f9fa; border: 1px solid #dee2e6; border-radius: 6px;",
          tags$h5(
            style = "margin-top: 0; margin-bottom: 10px; color: #0d6efd; border-bottom: 2px solid #0d6efd; padding-bottom: 5px;",
            icon("users"), " Zenodo Communities ",
            bslib::tooltip(
              icon("info-circle", style = "color: #6c757d; font-size: 0.85em; cursor: help;"),
              "Your dataset is always submitted to the NIVA community. Add others",
              "if relevant"
            )
          ),
          selectizeInput(
            ns("zenCommunities"),
            "Communities*",
            choices = default_communities,
            selected = default_communities,
            multiple = TRUE,
            options = list(placeholder = "Select or type community IDs", create = TRUE, persist = FALSE)
          )
        )
      ),

      # ---------- RIGHT: Update Existing Record ----------
      div(
        style = "margin-bottom: 20px; padding: 15px; background-color: #f8f9fa; border: 1px solid #dee2e6; border-radius: 6px;",
        tags$h5(
          style = "margin-top: 0; margin-bottom: 15px; color: #198754; border-bottom: 2px solid #198754; padding-bottom: 5px;",
          icon("edit"), " Update Existing Record"
        ),
        tags$p(
          style = "color: #6c757d; font-size: 0.9em; margin-bottom: 15px;",
          "Use this section to update metadata or submit to additional communities for an already published record."
        ),
        div(
          style = "display: flex; gap: 10px; align-items: flex-start; flex-wrap: wrap;",
          textInput(
            ns("updateRecordId"),
            "Record ID*",
            placeholder = "Enter Zenodo record ID (e.g., 502131)",
            width = "300px"
          ),
          div(
            style = "margin-top: 28px; display: flex; align-items: center; gap: 8px;",
            actionButton(
              ns("loadFromZenodo"),
              "Load from Zenodo",
              icon = icon("cloud-download-alt"),
              class = "btn-primary btn-sm"
            ),
            bslib::tooltip(
              icon("info-circle", style = "color: #6c757d; cursor: help;"),
              "Find the record ID in the URL: zenodo.org/records/[ID].",
              " 'Load from Zenodo' populates the form with that record's data.",
              " You can also load your own unpublished drafts by their ID."
            )
          )
        ),
        # DOI of the record in focus: the loaded record, or — after reusing the
        # metadata to create a new record — the newly minted DOI.
        uiOutput(ns("recordDoiInfo")),
        # Pick one or both actions for the update.
        checkboxInput(
          ns("updateMetadata"),
          "Update (meta)data using current form values",
          value = FALSE
        ),
        checkboxInput(
          ns("updateSubmitCommunity"),
          "Submit to community",
          value = FALSE
        ),
        # Help text only when the community option is chosen.
        conditionalPanel(
          condition = sprintf("input['%s'] == true", ns("updateSubmitCommunity")),
          tags$small(
            style = "color: #6c757d; display: block; margin-top: -5px; margin-bottom: 15px;",
            icon("info-circle"),
            " Communities are managed in the ", tags$strong("Zenodo Communities"),
            " field near the top of the form. Click ", tags$strong("Load from Zenodo"),
            " first to see this record's current communities, then add any new ones",
            " there — submitting sends the ones you add."
          )
        ),
        div(
          style = "margin-top: 15px;",
          # Rendered server-side: hidden until a record is loaded (see
          # output$updateActionUI in the server).
          uiOutput(ns("updateActionUI"))
        )
      )
    ),

    # ===== Input Mode (Upload vs Template) =====
    div(
      style = "margin-bottom: 20px; padding: 15px; background-color: #f8f9fa; border: 1px solid #dee2e6; border-radius: 6px;",
      tags$h5(
        style = "margin-top: 0; margin-bottom: 10px; color: #0d6efd; border-bottom: 2px solid #0d6efd; padding-bottom: 5px;",
        icon("list-check"), " What are you submitting?"
      ),
      radioButtons(
        ns("inputMode"),
        label = NULL,
        choices = c("Upload file" = "upload", "Metadata only (README)" = "template"),
        selected = "upload",
        inline = TRUE
      ),
      tags$small(
        style = "color: #6c757d; display: block; margin-top: -5px;",
        icon("info-circle"),
        " README will be auto-generated and uploaded with your dataset in both modes."
      )
    ),
    # ===== Two-column layout: left (fields) | right (preview) =====
    bslib::layout_columns(
      col_widths = c(6, 6),

      # ---------- LEFT COLUMN: all form fields ----------
      div(
        # Section 1: File Upload (only if "upload" mode)
        conditionalPanel(
          condition = sprintf("input['%s'] == 'upload'", ns("inputMode")),
          tags$h5(
            style = "margin-top: 0; margin-bottom: 15px; color: #0d6efd; border-bottom: 2px solid #0d6efd; padding-bottom: 5px;",
            icon("upload"), " 1. Upload Your Data"
          ),
          fileInput(
            ns('zenUpload'),
            "Select your file*",
            accept = accept,
            buttonLabel = "Browse...",
            placeholder = "No file selected"
          )
        ),

        # 2. Contact Information — kept near the top because it is NOT loaded from
        # a record's Zenodo metadata (so it must be re-entered each time) and it is
        # included in the details sent to the curator.
        tags$h5(
          style = "margin-top: 25px; margin-bottom: 15px; color: #0d6efd; border-bottom: 2px solid #0d6efd; padding-bottom: 5px;",
          icon("envelope"), " 2. Contact Information for this upload ",
          bslib::tooltip(
            icon("info-circle", style = "color: #6c757d; font-size: 0.85em; cursor: help;"),
            "The name and email are included in the message to the curator,",
            "so they can get back to you about this upload."
          )
        ),
        textInput(ns("contactName"), "Name", placeholder = "e.g., Dr. Jane Smith or Data Curator"),
        textInput(ns("contactEmail"), "Email*", placeholder = "contact@example.com"),

        # 3. Dataset Information
        tags$h5(
          style = "margin-top: 25px; margin-bottom: 15px; color: #0d6efd; border-bottom: 2px solid #0d6efd; padding-bottom: 5px;",
          icon("info-circle"), " 3. Dataset Information"
        ),
        textInput(
          ns("zenTitle"),
          "Dataset Title*",
          placeholder = "Enter a descriptive title for your dataset",
          width = '600px'
        ),

        textAreaInput(
          ns("zenDescription"),
          "Description*",
          placeholder = "Provide a detailed description of your dataset",
          width = '600px',
          height = '100px'
        ),
        # 4. Author Information
        tags$h5(
          style = "margin-top: 25px; margin-bottom: 15px; color: #0d6efd; border-bottom: 2px solid #0d6efd; padding-bottom: 5px;",
          icon("user"), " 4. Author Information"
        ),

        # Dynamic author rows
        uiOutput(ns("authorFields")),

        # Add author button
        actionButton(
          ns("addAuthor"),
          "Add Another Author",
          icon = icon("plus-circle"),
          class = "btn-primary"
        ),

        # 5. Metadata & Licensing
        tags$h5(
          style = "margin-top: 25px; margin-bottom: 15px; color: #0d6efd; border-bottom: 2px solid #0d6efd; padding-bottom: 5px;",
          icon("tags"), " 5. Metadata & Licensing"
        ),
        selectizeInput(ns("zenResourceType"), "Resource type*", choices = zenodo_resource_type_choices(), selected = "dataset"),
        selectizeInput(ns("zenLicense"), "License*", choices = zenodo_license_choices(), selected = "cc-by-4.0"),
        tags$small(
          style = "color: #6c757d; display: block; margin-top: -10px; margin-bottom: 15px;",
          icon("question-circle"),
          " ",
          tags$a(href = "https://creativecommons.org/licenses/", target = "_blank", "Learn about licenses")
        ),
        selectizeInput(
          ns("zenAccess"),
          "Access rights*",
          choices = access_choices,
          selected = "public"
        ),

        # Embargo date picker (only shown when embargoed is selected, i.e. when
        # the caller has re-enabled embargoed access via `access_choices`).
        conditionalPanel(
          condition = sprintf("input['%s'] == 'embargoed'", ns("zenAccess")),
          dateInput(
            ns("zenEmbargoDate"),
            "Embargo until date*",
            value = Sys.Date() + 365,
            min = Sys.Date() + 1,
            format = "yyyy-mm-dd"
          ),
          tags$small(
            style = "color: #6c757d; display: block; margin-top: -10px; margin-bottom: 15px;",
            icon("info-circle"),
            " The dataset will become publicly accessible on this date."
          )
        ),

        # 6. Optional Information
        tags$h5(
          style = "margin-top: 25px; margin-bottom: 15px; color: #6c757d; border-bottom: 2px solid #dee2e6; padding-bottom: 5px;",
          icon("ellipsis-h"), " 6. Optional Information"
        ),
        textInput(ns("zenGrant"), "Grant agreement ID", placeholder = "e.g., 101057014", value = default_grant),

        # Export section (import lives at the top of the form)
        div(
          style = "margin-top: 20px; padding: 15px; background-color: #f8f9fa; border: 1px solid #dee2e6; border-radius: 6px;",
          tags$h6(
            style = "margin-top: 0; margin-bottom: 10px; color: #495057;",
            icon("file-export"), " Save Form Data ",
            bslib::tooltip(
              icon("info-circle", style = "color: #6c757d; font-size: 0.85em; cursor: help;"),
              "Saves all form data to a JSON file you can re-import later",
              " (see \"Import from JSON\" at the top)."
            )
          ),
          downloadButton(
            ns("exportData"),
            "Export to JSON",
            class = "btn-primary",
            icon = icon("download")
          )
        ),

        # Submit section
        div(
          style = "margin-top: 30px; padding-top: 20px; border-top: 2px solid #dee2e6;",
          div(
            style = "display: flex; justify-content: space-between; align-items: center; flex-wrap: wrap; gap: 15px;",
            tags$small(style = "color: #6c757d; font-style: italic;", "* Required fields"),
            div(
              style = "display: flex; align-items: center; gap: 10px; flex-wrap: wrap;",
              shinyWidgets::actionBttn(
                ns('saveDraft'),
                "Save as draft",
                color = "default",
                style = "material-flat",
                icon = icon("save"),
                size = 'md'
              ),
              shinyWidgets::actionBttn(
                ns('submitZen'),
                "Submit to Zenodo",
                color = "primary",
                style = "material-flat",
                icon = icon("cloud-upload-alt"),
                size = 'md'
              )
            )
          ),
          tags$small(
            style = "display: block; margin-top: 12px; color: #856404;",
            icon("info-circle"),
            " \"Save as draft\" stores an unpublished record on Zenodo and shows you its ID; ",
            "reload it later with \"Load from Zenodo\" using that ID. ",
            tags$strong("Unpublished drafts may be deleted by administrators after 3 months,"),
            " so publish or remove them before then."
          )
        )
      ),

      # ---------- README preview ----------
      div(
        style = "
          position: sticky; top: 12px;
          background: #fff; border: 1px solid #e5e7eb; border-radius: 8px; padding: 12px;
        ",

        div(
          style = "display: flex; justify-content: space-between; align-items: center; gap: 8px; margin-bottom: 8px;",
          radioButtons(ns("viewMode"), NULL, choices = c("Preview" = "rich", "Markdown Code" = "raw"), inline = TRUE),
          downloadButton(ns("downloadReadme"), "Download README", class = "btn-sm", icon = icon("download"))
        ),

        div(
          style = "flex: 1 1 auto; min-height: 0; overflow: auto;",
          uiOutput(ns("readmePreview"))
        )
      )

    )
  )
}
