#!/usr/bin/env Rscript
# A sandbox database made by an earlier version is brought up to the real
# database's shape when a sandbox session starts: every column added since,
# and the two tables whose key changed. Without this, queries written for the
# new shape fail quietly in the sandbox and a balance reads as zero.
suppressPackageStartupMessages({ library(DBI); library(RSQLite) })
app_path <- if (file.exists("apps/class-job-market/app.R")) "apps/class-job-market/app.R" else "/srv/shiny-server/class-job-market/app.R"
scratch <- tempfile("sandbox-upgrade-")
dir.create(file.path(scratch, "data"), recursive = TRUE)
old_content <- Sys.getenv("CONNECT_CONTENT_DIR", unset = NA_character_)
Sys.setenv(CONNECT_CONTENT_DIR = scratch)
on.exit({
  if (is.na(old_content)) Sys.unsetenv("CONNECT_CONTENT_DIR") else Sys.setenv(CONNECT_CONTENT_DIR = old_content)
  unlink(scratch, recursive = TRUE)
}, add = TRUE)
app <- new.env(parent = globalenv())
source(app_path, local = app)
bootstrap <- get("demo_db_bootstrap", envir = app)

# ── A sandbox as an earlier version left it ──────────────────────────────────
demo_path <- file.path(scratch, "data", "class-job-market-demo.sqlite")
demo <- dbConnect(SQLite(), demo_path)
on.exit(try(dbDisconnect(demo), silent = TRUE), add = TRUE)
for (sql in c(
  "CREATE TABLE token_ledger(id INTEGER PRIMARY KEY AUTOINCREMENT, user_id TEXT NOT NULL, display_name TEXT, source_type TEXT, source_id INTEGER, amount REAL NOT NULL, earning INTEGER DEFAULT 1, note TEXT, created_at TEXT DEFAULT CURRENT_TIMESTAMP);",
  "CREATE TABLE student_grades(id INTEGER PRIMARY KEY AUTOINCREMENT, user_id TEXT NOT NULL, assignment_name TEXT NOT NULL, score REAL, max_score REAL, grade_pct REAL, week_tag TEXT, uploaded_at TEXT DEFAULT CURRENT_TIMESTAMP);",
  "CREATE UNIQUE INDEX idx_student_grades_student_assignment ON student_grades(user_id COLLATE NOCASE, assignment_name COLLATE NOCASE);",
  "CREATE TABLE gradebook_categories(id INTEGER PRIMARY KEY AUTOINCREMENT, name TEXT NOT NULL, weight REAL NOT NULL DEFAULT 0, item_count INTEGER NOT NULL DEFAULT 1, item_prefix TEXT, max_points REAL NOT NULL DEFAULT 100, source TEXT DEFAULT 'manual', display_order INTEGER DEFAULT 0);",
  "CREATE TABLE gradebook_item_names(id INTEGER PRIMARY KEY AUTOINCREMENT, category_id INTEGER NOT NULL, item_index INTEGER NOT NULL, item_name TEXT NOT NULL, item_weight REAL, UNIQUE(category_id, item_index));",
  "CREATE TABLE grade_reweight_requests(id INTEGER PRIMARY KEY AUTOINCREMENT, user_id TEXT NOT NULL, from_category TEXT, to_category TEXT, points INTEGER, cost REAL, ledger_id INTEGER, status TEXT DEFAULT 'pending', created_at TEXT DEFAULT CURRENT_TIMESTAMP);",
  "CREATE TABLE flex_questions(id INTEGER PRIMARY KEY AUTOINCREMENT, question_text TEXT NOT NULL, order_index INTEGER DEFAULT 0, active INTEGER DEFAULT 1, created_at TEXT DEFAULT CURRENT_TIMESTAMP);",
  "CREATE TABLE assignment_grade_sync_override(user_id TEXT NOT NULL, assignment_name TEXT NOT NULL, reason TEXT, created_at TEXT DEFAULT CURRENT_TIMESTAMP, PRIMARY KEY(user_id COLLATE NOCASE, assignment_name COLLATE NOCASE));",
  "CREATE TABLE gradebook_exam_drops(user_id TEXT NOT NULL, assignment_name TEXT NOT NULL, transfer_to TEXT NOT NULL, note TEXT, created_at TEXT DEFAULT CURRENT_TIMESTAMP, updated_at TEXT DEFAULT CURRENT_TIMESTAMP, PRIMARY KEY(user_id COLLATE NOCASE, assignment_name COLLATE NOCASE));",
  "INSERT INTO token_ledger(user_id,display_name,source_type,amount,earning) VALUES('student1','Student One','job',7,1),('student1','Student One','spend',-2,0);",
  "INSERT INTO student_grades(user_id,assignment_name,score,max_score,grade_pct) VALUES('student1','PS1',90,100,90);",
  "INSERT INTO flex_questions(question_text) VALUES('An old sandbox question');")) dbExecute(demo, sql)

bootstrap(demo, app$DB_PATH)
bootstrap(demo, app$DB_PATH)                       # every sandbox session runs it; twice changes nothing more

columns <- function(con, table) dbGetQuery(con, sprintf("PRAGMA table_info(%s);", table))$name
real <- app$get_con()
# Every table the sandbox had before now has every column the real one has.
for (table in c("token_ledger", "student_grades", "gradebook_categories", "gradebook_item_names", "grade_reweight_requests",
                "flex_questions", "assignment_grade_sync_override", "gradebook_exam_drops", "weekly_rounds", "users")) {
  missing <- setdiff(columns(real, table), columns(demo, table))
  if (length(missing)) stop("The sandbox's ", table, " is still missing: ", paste(missing, collapse = ", "))
}
# What was in the sandbox is still there.
stopifnot(dbGetQuery(demo, "SELECT COUNT(*) n FROM token_ledger WHERE user_id='student1';")$n == 2L,
          dbGetQuery(demo, "SELECT grade_pct g FROM student_grades WHERE user_id='student1';")$g == 90,
          dbGetQuery(demo, "SELECT COUNT(*) n FROM flex_questions WHERE question_text='An old sandbox question';")$n == 1L)
# The queries the app now runs work there, and give the right answers.
balance_sql <- paste0("SELECT COALESCE(SUM(amount),0) t FROM token_ledger WHERE user_id=? AND ", app$row_course_sql("token_ledger"), "=?;")
home <- dbGetQuery(demo, "SELECT LOWER(TRIM(COALESCE(course,''))) c FROM users WHERE user_id='student1';")$c
home <- if (length(home)) home[1] else ""
stopifnot(dbGetQuery(demo, balance_sql, params = list("student1", home))$t == 5)
grade_sql <- paste0("SELECT grade_pct g FROM student_grades WHERE user_id=? AND ", app$row_course_sql("student_grades"), "=?;")
stopifnot(dbGetQuery(demo, grade_sql, params = list("student1", home))$g == 90)
# Saving a drop or a manual-grade mark uses the key with the course in it.
dbExecute(demo, "INSERT INTO gradebook_exam_drops(course,user_id,assignment_name,transfer_to,note) VALUES('demo 101','student1','Final','PS1','x')
                 ON CONFLICT(course,user_id,assignment_name) DO UPDATE SET note=excluded.note;")
dbExecute(demo, "INSERT INTO assignment_grade_sync_override(course,user_id,assignment_name,reason) VALUES('demo 101','student1','PS1','Manual grade')
                 ON CONFLICT(course,user_id,assignment_name) DO UPDATE SET reason=excluded.reason;")
# A grade for the same item in a second course no longer collides with the first.
indexes <- dbGetQuery(demo, "SELECT name FROM sqlite_master WHERE type='index' AND tbl_name='student_grades';")$name
stopifnot(!"idx_student_grades_student_assignment" %in% indexes, "idx_student_grades_course_student_assignment" %in% indexes)
dbExecute(demo, "INSERT INTO student_grades(user_id,assignment_name,grade_pct,course) VALUES('student1','PS1',50,'another course');")

cat("critical sandbox schema upgrade: PASS\n")
