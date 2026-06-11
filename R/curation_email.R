#' Email a record-change request to the data curator
#'
#' Used by the self-service path: a non-curator who has loaded a record and
#' edited the form sends their proposed changes to the curator for review,
#' rather than writing to Zenodo directly (which, with the shared institute
#' token, would let anyone modify anyone's record).
#'
#' Mail is sent via Office 365 SMTP using \pkg{blastula}, reading credentials
#' from the `SMTP_FROM` / `SMTP_PASS` environment variables (same setup as the
#' NORCCA app). The actual `smtp_send()` runs in a \pkg{callr} child process so
#' a C-level mail failure cannot take down the Shiny session.
#'
#' @param recipient Curator email address to send to.
#' @param attachments Character vector of file paths to attach (the form-export
#'   JSON, and optionally the uploaded data file and generated README).
#' @param record_id The Zenodo record ID the change applies to (may be `""`).
#' @param submitter_email Email of the logged-in user requesting the change.
#' @param note Optional free-text note from the submitter.
#' @return `invisible(TRUE)` on success; throws on misconfiguration or send
#'   failure (callers should wrap in `tryCatch`).
#' @keywords internal
#' @noRd
send_curation_email <- function(recipient, attachments, record_id = "",
                                submitter_email = "", note = "") {
  smtp_from <- Sys.getenv("SMTP_FROM")
  if (smtp_from == "" || Sys.getenv("SMTP_PASS") == "") {
    stop("Email is not configured: the SMTP_FROM and SMTP_PASS environment variables must be set.")
  }
  if (is.null(recipient) || !nzchar(recipient)) {
    stop("No curator recipient address is configured.")
  }

  timestamp <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  rec_label <- if (nzchar(record_id)) record_id else "(none provided)"

  subject <- sprintf("zenniva: change request for Zenodo record %s", rec_label)
  body <- paste0(
    "## Zenodo record change request\n\n",
    "- **Record ID:** ", rec_label, "\n",
    "- **Submitted by:** ", if (nzchar(submitter_email)) submitter_email else "(unknown)", "\n",
    "- **Submitted at:** ", timestamp, "\n\n",
    if (nzchar(note)) paste0("**Note from submitter:**\n\n", note, "\n\n") else "",
    "The proposed metadata is attached as JSON (import it via the app's ",
    "\"Import from JSON\" to review), along with any uploaded data file and the ",
    "generated README.\n\n",
    "*Sent automatically by the zenniva app.*"
  )

  # Run smtp_send in a child process so a C-level crash cannot kill the Shiny
  # session (mirrors the NORCCA app's approach).
  callr::r(
    func = function(smtp_from, recipient, smtp_pass, subject, body, attachments) {
      Sys.setenv(SMTP_PASS = smtp_pass)
      email <- blastula::compose_email(body = blastula::md(body))
      for (f in attachments) {
        email <- blastula::add_attachment(email, file = f)
      }
      blastula::smtp_send(
        email       = email,
        from        = smtp_from,
        to          = recipient,
        subject     = subject,
        credentials = blastula::creds_envvar(
          user        = smtp_from,
          pass_envvar = "SMTP_PASS",
          host        = "smtp.office365.com",
          port        = 587
        )
      )
    },
    args = list(
      smtp_from    = smtp_from,
      recipient    = recipient,
      smtp_pass    = Sys.getenv("SMTP_PASS"),
      subject      = subject,
      body         = body,
      attachments  = attachments
    )
  )
  invisible(TRUE)
}
