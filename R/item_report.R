# "Problem melden" in practice: a student reports a problem with the item
# they just checked or skipped (the button right of "Neue Auswahl",
# mod_practice.R). Practice only, not the read-only overview (mod_inspect.R).
# Stored in db_item_feedback.sqlite (DB_ITEM_FEEDBACK()), created on first
# use, so the item pool stays read-only. Summarised by dev/item_feedback_report.R.

ITEM_REPORT_SCHEMA <- c(
  # one row per report; `result` is how the student's attempt came out
  # (correct, incorrect, unmatched, skip), the answer itself is in
  # db_user.sqlite (same id_user, id_item, around created_at)
  "CREATE TABLE IF NOT EXISTS item_report (
    id_report INTEGER PRIMARY KEY AUTOINCREMENT,
    id_user TEXT NOT NULL,
    id_session TEXT,
    id_item INTEGER NOT NULL,
    created_at INTEGER NOT NULL,
    result TEXT,
    comment TEXT
  )",
  "CREATE INDEX IF NOT EXISTS item_report_item ON item_report (id_item)",
  # the reasons ticked with a report (ITEM_REPORT_REASONS codes)
  "CREATE TABLE IF NOT EXISTS item_report_reason (
    id_report INTEGER NOT NULL REFERENCES item_report (id_report),
    reason_code TEXT NOT NULL,
    PRIMARY KEY (id_report, reason_code)
  )"
)

item_report_db <- function(fn, path = DB_ITEM_FEEDBACK()) {
  db_with(path, function(con) {
    for (sql in ITEM_REPORT_SCHEMA) DBI::dbExecute(con, sql)
    fn(con)
  }, wal = TRUE)
}

# Saves one report: known reasons only (unknown codes are dropped), the
# comment trimmed and cut to ITEM_REPORT_MAX_CHARS. Needs a reason or a
# comment. Returns the new id_report, or NA if there was nothing to save.
item_save_report <- function(user_id, session_token, id_item, result,
                             reasons = NULL, comment = NULL, path = DB_ITEM_FEEDBACK()) {
  id_item <- suppressWarnings(as.integer(unlist(id_item))[1])
  reasons <- unique(as.character(unlist(reasons)))
  reasons <- reasons[reasons %in% names(ITEM_REPORT_REASONS)]
  comment <- unlist(comment)
  comment <- if (length(comment) != 1L || is.na(comment)) "" else trimws(as.character(comment))
  comment <- if (nzchar(comment)) substr(comment, 1L, ITEM_REPORT_MAX_CHARS) else NA_character_
  if (length(id_item) != 1L || is.na(id_item) || (length(reasons) == 0L && is.na(comment))) {
    return(NA_integer_)
  }
  item_report_db(function(con) {
    DBI::dbWithTransaction(con, {
      DBI::dbExecute(con, "
        INSERT INTO item_report (id_user, id_session, id_item, created_at, result, comment)
        VALUES (?, ?, ?, ?, ?, ?)",
        params = list(user_id, session_token, id_item, as.integer(Sys.time()),
                      if (is.null(result)) NA_character_ else as.character(result), comment)
      )
      id <- DBI::dbGetQuery(con, "SELECT last_insert_rowid() AS id")$id
      for (r in reasons) {
        DBI::dbExecute(con, "INSERT INTO item_report_reason (id_report, reason_code) VALUES (?, ?)",
          params = list(id, r)
        )
      }
      as.integer(id)
    })
  }, path = path)
}

# The form "Problem melden" (the button right of "Neue Auswahl") unfolds,
# in the page above the button row, so the item stays visible while typing.
# Rendered fresh after each check or skip, hidden until the button opens it
# (www/js/practice.js, no round trip). The reasons as checkboxes and a
# comment; "Melden" sends both in one event (input$item_report), or shows a
# hint if both are empty; "Abbrechen" folds it away.
item_report_form <- function(ns) {
  prefix <- ns("item_rep")
  div(
    id = ns("item_report_panel"), class = "item-report-panel", `data-report-panel` = "", hidden = NA,
    div(
      class = "item-report-form",
      tags$p(class = "item-report-title", "Problem mit dieser Aufgabe melden"),
      tags$p(class = "item-report-label", "Was stimmt nicht?"),
      lapply(seq_along(ITEM_REPORT_REASONS), function(k) {
        id <- paste0(prefix, "-", k)
        div(
          class = "form-check",
          tags$input(class = "form-check-input", type = "checkbox", id = id, value = names(ITEM_REPORT_REASONS)[k]),
          tags$label(class = "form-check-label", `for` = id, ITEM_REPORT_REASONS[[k]])
        )
      }),
      tags$label(class = "item-report-label", `for` = paste0(prefix, "-c"), "Kommentar"),
      tags$textarea(
        class = "form-control form-control-sm", id = paste0(prefix, "-c"), rows = "3",
        maxlength = ITEM_REPORT_MAX_CHARS
      ),
      tags$p(
        class = "item-report-hint",
        sprintf("Höchstens %d Zeichen. Deine Meldung wird mit deinem Benutzernamen gespeichert und hilft uns, die Aufgabe zu verbessern.", ITEM_REPORT_MAX_CHARS)
      ),
      tags$p(class = "item-report-empty", `aria-live` = "polite"),
      div(
        class = "item-report-buttons",
        tags$button(type = "button", class = "btn btn-sm btn-outline-secondary", `data-report-close` = "", "Abbrechen"),
        tags$button(type = "button", class = "btn btn-sm btn-primary", `data-item-report` = ns("item_report"), "Melden")
      )
    )
  )
}

