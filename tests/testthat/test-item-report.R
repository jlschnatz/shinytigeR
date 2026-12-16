# "Problem melden" (R/item_report.R) and its button in the practice view
# (mod_practice.R).

item_reports <- function(path) {
  item_report_db(function(con) {
    list(
      report = DBI::dbGetQuery(con, "SELECT * FROM item_report ORDER BY id_report"),
      reason = DBI::dbGetQuery(con, "SELECT * FROM item_report_reason ORDER BY id_report, reason_code")
    )
  }, path = path)
}

test_that("a report needs a reason or a comment; unknown codes are dropped, the comment is cut", {
  path <- withr::local_tempfile(fileext = ".sqlite")
  expect_true(is.na(item_save_report("u", "tok", 7L, "incorrect", reasons = NULL, comment = "   ", path = path)))
  expect_true(is.na(item_save_report("u", "tok", 7L, "incorrect", reasons = list("nonsense"), path = path)))
  expect_true(is.na(item_save_report("u", "tok", NA, "incorrect", reasons = "item_error", path = path)))

  id1 <- item_save_report("u", "tok", 7L, "incorrect",
    reasons = list("solution_wrong", "item_error", "nonsense", "item_error"),
    comment = "  Option B ist auch richtig.  ", path = path
  )
  id2 <- item_save_report("v", "tok2", 9L, "skip", reasons = list(),
    comment = strrep("x", ITEM_REPORT_MAX_CHARS + 50), path = path
  )
  expect_equal(c(id1, id2), 1:2)

  db <- item_reports(path)
  expect_equal(db$report$id_user, c("u", "v"))
  expect_equal(db$report$id_session, c("tok", "tok2"))
  expect_equal(db$report$id_item, c(7L, 9L))
  expect_equal(db$report$result, c("incorrect", "skip"))
  expect_equal(db$report$comment[1], "Option B ist auch richtig.")
  expect_equal(nchar(db$report$comment[2]), ITEM_REPORT_MAX_CHARS)
  # each known reason once; a comment alone has none
  expect_equal(db$reason$id_report, c(1L, 1L))
  expect_equal(db$reason$reason_code, c("item_error", "solution_wrong"))
})

test_that("the form is folded at first and lists the reasons and a comment, with Abbrechen and Melden", {
  ns <- function(x) paste0("p-", x)
  html <- as.character(item_report_form(ns))
  expect_match(html, '<div id="p-item_report_panel" class="item-report-panel" data-report-panel="" hidden>', fixed = TRUE)
  expect_match(html, "Problem mit dieser Aufgabe melden", fixed = TRUE)
  for (k in names(ITEM_REPORT_REASONS)) expect_match(html, sprintf('value="%s"', k), fixed = TRUE)
  for (label in ITEM_REPORT_REASONS) expect_match(html, label, fixed = TRUE)
  expect_match(html, ">Kommentar</label>", fixed = TRUE)
  expect_match(html, sprintf('maxlength="%d"', ITEM_REPORT_MAX_CHARS), fixed = TRUE)
  expect_match(html, "mit deinem Benutzernamen gespeichert", fixed = TRUE)
  expect_match(html, 'data-item-report="p-item_report"', fixed = TRUE)
  expect_match(html, ">Melden</button>", fixed = TRUE)
  expect_match(html, 'data-report-close="">Abbrechen</button>', fixed = TRUE)
  expect_match(html, "item-report-empty", fixed = TRUE) # the hint if nothing is filled in
})

test_that("practice: the Problem melden button sits right of Neue Auswahl, hidden at first", {
  ui <- as.character(mod_practice_ui("p"))
  # in the left group, after "Neue Auswahl", before the item's own buttons
  left <- regmatches(ui, regexpr('(?s)class="practice-actions-left".*?class="practice-actions"', ui, perl = TRUE))
  expect_match(left, 'id="p-back"', fixed = TRUE)
  btn <- regmatches(left, regexpr('<button[^>]*id="p-report"[^>]*>', left))
  expect_match(btn, "shinyjs-hide", fixed = TRUE)
  # a plain button that unfolds the form in the browser, no Shiny input
  expect_match(btn, 'data-report-toggle="p-item_report_panel"', fixed = TRUE)
  expect_match(btn, 'aria-expanded="false"', fixed = TRUE)
  expect_no_match(btn, "action-button", fixed = TRUE)
  expect_lt(regexpr('id="p-back"', left), regexpr('id="p-report"', left))
  expect_match(ui, "Problem melden", fixed = TRUE)
})

test_that("practice: the form comes with the check or skip, saves the current item, and goes once sent", {
  db_dir <- withr::local_tempdir()
  withr::local_envvar(TIGER_DB_DIR = db_dir)
  testServer(
    mod_practice_server,
    args = list(
      data_item = make_data_item(),
      practice_ids = reactiveVal(c(1L, 2L)),
      credentials = fake_credentials(),
      write_trigger = reactiveVal(0L)
    ),
    {
      # before the check: no form, and a report from the browser is ignored
      expect_error(output$item_report)
      session$setInputs(item_report = list(reasons = list("item_error"), comment = "", t = 1))
      expect_false(file.exists(DB_ITEM_FEEDBACK()))

      session$setInputs(`answer_mc-answer` = "2", check = 1L)
      expect_match(output$item_report$html, "item-report-panel", fixed = TRUE)
      session$setInputs(item_report = list(reasons = list("solution_wrong"), comment = "B stimmt auch.", t = 2))
      expect_true(state$reported)
      expect_error(output$item_report) # sent: the form is gone
      # a second click on the same attempt adds nothing
      session$setInputs(item_report = list(reasons = list("unclear"), comment = "", t = 3))

      # the next item, skipped: the form is back, and its report is its own
      session$setInputs(next_item = 1L)
      expect_false(state$checked)
      session$setInputs(skip = 1L)
      expect_false(state$reported)
      expect_match(output$item_report$html, "item-report-panel", fixed = TRUE)
      session$setInputs(item_report = list(reasons = list(), comment = "Bild fehlt.", t = 4))

      db <- item_reports(DB_ITEM_FEEDBACK())
      expect_equal(db$report$id_item, c(1L, 2L))
      expect_equal(db$report$id_user, c("testuser", "testuser"))
      expect_equal(db$report$result, c("incorrect", "skip"))
      expect_equal(db$report$comment, c("B stimmt auch.", "Bild fehlt."))
      expect_equal(db$reason$reason_code, "solution_wrong")
    }
  )
})
