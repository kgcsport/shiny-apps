#!/usr/bin/env Rscript
# The student Spend workflow needs one independently purchasable product for the
# original submission and one for corrections. This runs the startup migration
# against a scratch SQLite database, including rerun/idempotence behavior.
suppressPackageStartupMessages({ library(DBI); library(RSQLite) })

`%||%` <- function(a, b) if (!is.null(a) && length(a) > 0 && !is.na(a[1])) a else b
con <- dbConnect(SQLite(), tempfile(fileext = ".sqlite"))
on.exit(dbDisconnect(con), add = TRUE)
get_con <- function() con
db_query <- function(sql, params = NULL) {
  if (is.null(params)) dbGetQuery(con, sql) else dbGetQuery(con, sql, params = params)
}
db_exec <- function(sql, params = NULL) {
  if (is.null(params)) dbExecute(con, sql) else dbExecute(con, sql, params = params)
}
db_exec("CREATE TABLE problem_sets(
  id INTEGER PRIMARY KEY AUTOINCREMENT,
  name TEXT NOT NULL,
  original_deadline TEXT,
  solutions_posted_at TEXT,
  active INTEGER DEFAULT 1,
  cloudflare_assignment_id TEXT,
  extension_target TEXT DEFAULT 'submission'
);")
db_exec("CREATE TABLE arcade_config(key TEXT PRIMARY KEY, value TEXT NOT NULL);")

app_path <- if (file.exists("apps/class-job-market/app.R")) "apps/class-job-market/app.R" else "/srv/shiny-server/class-job-market/app.R"
app <- parse(app_path)
needed <- c("default_extension_worker_assignments", "problem_set_number", "ensure_default_extension_products",
            "repair_correction_extension_targets", "activate_published_ps6_products")
loaded <- character()
for (expr in app) {
  if (is.call(expr) && identical(as.character(expr[[1]]), "<-") && is.name(expr[[2]]) &&
      as.character(expr[[2]]) %in% needed) {
    eval(expr, envir = globalenv())
    loaded <- c(loaded, as.character(expr[[2]]))
  }
}
stopifnot(setequal(loaded, needed))

# Preserve existing instructor data while deriving its companion corrections
# product from the solutions date and the same Worker assignment ID.
db_exec("INSERT INTO problem_sets(name,original_deadline,solutions_posted_at,active,cloudflare_assignment_id,extension_target)
         VALUES('PS4','2026-11-01','2026-11-04',1,'econ342-2026-ps04','submission');")
db_exec("INSERT INTO problem_sets(name,original_deadline,solutions_posted_at,active,cloudflare_assignment_id,extension_target)
         VALUES('Problem Set 1 Corrections','2026-09-18',NULL,1,'econ342-2026-ps01','submission');")
ensure_default_extension_products()
repair_correction_extension_targets()
first <- db_query("SELECT name,original_deadline,solutions_posted_at,active,cloudflare_assignment_id,extension_target
                   FROM problem_sets ORDER BY id;")
stopifnot(nrow(first) == 7L)
for (number in 4:6) {
  rows <- first[vapply(first$name, problem_set_number, integer(1)) == number, , drop = FALSE]
  stopifnot(nrow(rows) == 2L)
  stopifnot(setequal(rows$extension_target, c("submission", "self_grading")))
  stopifnot(all(rows$cloudflare_assignment_id == sprintf("econ342-2026-ps%02d", number)))
}
ps4 <- first[vapply(first$name, problem_set_number, integer(1)) == 4L, , drop = FALSE]
stopifnot(ps4$original_deadline[ps4$extension_target == "submission"] == "2026-11-01")
legacy_correction <- first[tolower(first$name) == 'problem set 1 corrections', , drop = FALSE]
stopifnot(nrow(legacy_correction) == 1L, legacy_correction$extension_target == 'self_grading')
stopifnot(ps4$original_deadline[ps4$extension_target == "self_grading"] == "2026-11-04")
stopifnot(all(first$active[vapply(first$name, problem_set_number, integer(1)) %in% 4:5] == 1L))
ps6 <- first[vapply(first$name, problem_set_number, integer(1)) == 6L, , drop=FALSE]
stopifnot(all(ps6$active == 1L), identical(ps6$original_deadline,
    c("2026-12-07 16:00:00", "2026-12-11 22:00:00")))

# Simulate rows from the earlier release, including a date refresh on the
# corrections product. Startup must enable both without replacing their IDs.
db_exec("UPDATE problem_sets SET active=0, original_deadline=NULL, solutions_posted_at=NULL WHERE name='PS6';")
db_exec("UPDATE problem_sets SET active=0, original_deadline='2026-12-11',
          solutions_posted_at='2026-12-07' WHERE name='PS6 corrections';")
before <- db_query("SELECT id FROM problem_sets ORDER BY id;")
activate_published_ps6_products()
upgraded <- db_query("SELECT name, active, original_deadline, solutions_posted_at
                       FROM problem_sets WHERE name LIKE 'PS6%' ORDER BY id;")
stopifnot(all(upgraded$active == 1L), identical(upgraded$original_deadline, ps6$original_deadline),
          all(upgraded$solutions_posted_at == "2026-12-07 16:05:00"))

db_exec("UPDATE problem_sets SET active=0 WHERE name='PS6';")
ensure_default_extension_products()
activate_published_ps6_products()
stopifnot(identical(db_query("SELECT id FROM problem_sets ORDER BY id;"), before),
          db_query("SELECT active FROM problem_sets WHERE name='PS6';")$active == 0L)
cat("critical default extension products: OK\n")
