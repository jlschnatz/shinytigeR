# Report on the problems students reported with single items
# (db_item_feedback.sqlite, "Problem melden" in practice): the items
# reported most, with the reasons ticked and every comment. Read-only.
#
#   rv run dev/item_feedback_report.R [folder] [--days N]
#
# folder   the DB folder (default TIGER_DB_DIR, else ../db), e.g. a backup
#          downloaded from the server
# --days   only reports from the last N days (default: all)
#
# Usernames are never printed.

args <- commandArgs(trailingOnly = TRUE)
days <- NA_integer_
if ("--days" %in% args) {
  i <- match("--days", args)
  days <- as.integer(args[i + 1L])
  args <- args[-c(i, i + 1L)]
}
dir <- if (length(args)) args[1] else Sys.getenv("TIGER_DB_DIR", "../db")
if (!nzchar(dir)) dir <- "../db"
dir <- normalizePath(dir, mustWork = TRUE)
suppressMessages(suppressWarnings(pkgload::load_all(quiet = TRUE)))
options(width = 200) # tables on one line

path <- file.path(dir, "db_item_feedback.sqlite")
if (!file.exists(path)) {
  cat("No db_item_feedback.sqlite in", dir, "(no item reported yet)\n")
  quit(status = 0L)
}
con <- DBI::dbConnect(RSQLite::SQLite(), path, flags = RSQLite::SQLITE_RO)
on.exit(DBI::dbDisconnect(con), add = TRUE)
since <- if (is.na(days)) 0L else as.integer(Sys.time()) - days * 86400L
reports <- DBI::dbGetQuery(con, "SELECT * FROM item_report WHERE created_at >= ? ORDER BY created_at", params = list(since))
reasons <- DBI::dbGetQuery(con, "
  SELECT r.id_report, r.reason_code FROM item_report_reason r
  JOIN item_report i ON i.id_report = r.id_report WHERE i.created_at >= ?", params = list(since))

day <- function(t) format(as.POSIXct(t, origin = "1970-01-01"), "%Y-%m-%d")
heading <- function(x) cat("\n", x, "\n", strrep("─", nchar(x)), "\n", sep = "")

cat("Item problem report:", path, "\n")
cat("Generated", format(Sys.time(), "%Y-%m-%d %H:%M"),
    if (is.na(days)) "| all reports\n" else sprintf("| last %d days\n", days))

heading("Overview")
cat(sprintf("  %d reports on %d items from %d students\n",
  nrow(reports), length(unique(reports$id_item)), length(unique(reports$id_user))))
if (nrow(reports) == 0L) quit(status = 0L)

# per item: how many reports and students, each reason's count, the results
# of the attempts the reports came from
heading("Items, most reported first")
codes <- names(ITEM_REPORT_REASONS)
per_item <- do.call(rbind, lapply(split(reports, reports$id_item), function(r) {
  rs <- reasons$reason_code[reasons$id_report %in% r$id_report]
  counts <- vapply(codes, function(k) sum(rs == k), integer(1))
  data.frame(
    id_item = r$id_item[1], reports = nrow(r), students = length(unique(r$id_user)),
    t(counts), comments = sum(!is.na(r$comment)),
    results = paste(sprintf("%s %d", names(table(r$result)), table(r$result)), collapse = ", "),
    last = day(max(r$created_at)), check.names = FALSE
  )
}))
show_df <- per_item[order(-per_item$students, -per_item$reports, per_item$id_item), ]
print(show_df, row.names = FALSE, right = FALSE)
cat("\n  Reasons:", paste(sprintf("%s = %s", codes, ITEM_REPORT_REASONS), collapse = "; "), "\n")

heading("Comments, by item")
for (it in show_df$id_item) {
  r <- reports[reports$id_item == it & !is.na(reports$comment), ]
  if (nrow(r) == 0L) next
  cat(sprintf("  Item %d\n", it))
  for (j in seq_len(nrow(r))) {
    rs <- reasons$reason_code[reasons$id_report == r$id_report[j]]
    cat(sprintf("    %s  %-9s %s\n      %s\n", day(r$created_at[j]), r$result[j],
      if (length(rs)) paste0("[", paste(rs, collapse = ", "), "]") else "", r$comment[j]))
  }
}
