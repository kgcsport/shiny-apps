#!/usr/bin/env Rscript
# The fast student page's read-only pages (student-lite/server.R). Each answers
# with the hub's own numbers, for the signed-in student only, and writes nothing.
suppressPackageStartupMessages({ library(DBI); library(RSQLite); library(jsonlite) })

scratch <- tempfile("student-lite-pages-")
dir.create(file.path(scratch, "data"), recursive = TRUE)
old_content <- Sys.getenv("CONNECT_CONTENT_DIR", unset = NA_character_)
Sys.setenv(CONNECT_CONTENT_DIR = scratch, LITE_NO_SERVE = "1", LITE_DIR = normalizePath("student-lite"))
on.exit({
  if (is.na(old_content)) Sys.unsetenv("CONNECT_CONTENT_DIR") else Sys.setenv(CONNECT_CONTENT_DIR = old_content)
  unlink(scratch, recursive = TRUE)
}, add = TRUE)

source("student-lite/server.R")
hub <- lite_load_hub(normalizePath("apps/class-job-market/app.R"))
run <- function(sql, params = list()) hub$db_exec(sql, params)
invisible(lapply(c("token_ledger", "student_grades", "gradebook_item_names", "gradebook_categories", "job_assignments",
                   "job_posts", "weekly_rounds", "assessment_grade_imports", "assessment_grade_values", "assessment_grade_reveals"),
                 function(tbl) run(sprintf("DELETE FROM %s;", tbl))))
run("DELETE FROM users;")
students <- c("ana@test.edu", "ben@test.edu")
invisible(lapply(students, function(uid) run(
  "INSERT INTO users(user_id,display_name,is_admin,course,section,active,is_demo) VALUES(?,?,0,'ECON 101','01',1,0);", list(uid, uid))))
run("INSERT INTO users(user_id,display_name,is_admin,course,section,active,is_demo) VALUES('prof@test.edu','Prof',1,'ECON 101','01',1,0);")
run("INSERT INTO gradebook_categories(id,name,weight,item_count,item_prefix,max_points,source,display_order,course)
     VALUES(1,'Problem Sets',40,2,'PS',100,'manual',1,'econ 101'),(2,'Exams',60,2,'Exam',100,'manual',2,'econ 101');")
run("INSERT INTO gradebook_item_names(category_id,item_index,item_name) VALUES(1,1,'PS1'),(1,2,'PS2'),(2,1,'Midterm'),(2,2,'Final');")
grade <- function(uid, item, score) run(
  "INSERT INTO student_grades(user_id,assignment_name,score,max_score,grade_pct,course) VALUES(?,?,?,100,?,'econ 101');", list(uid, item, score, score))
grade("ana@test.edu", "PS1", 90); grade("ana@test.edu", "Midterm", 70); grade("ana@test.edu", "Final", 40); grade("ben@test.edu", "PS1", 55)
# Ana's final is an import she has not revealed; her midterm one is open.
run("INSERT INTO assessment_grade_imports(id,assessment_name,scope_key,gradebook_item,require_reveal,general_note)
     VALUES(1,'Midterm exam','econ 101::01','Midterm',0,'Curved by 2'),(2,'Final exam','econ 101::01','Final',1,'');")
run("INSERT INTO assessment_grade_values(import_id,user_id,field_key,field_label,value,note) VALUES
     (1,'ana@test.edu','final_grade','Final grade',70,''),(1,'ana@test.edu','q1','Question 1',33,''),
     (2,'ana@test.edu','final_grade','Final grade',40,''),(2,'ana@test.edu','q1','Question 1',12,'');")
run("INSERT INTO weekly_rounds(id,label,class_date) VALUES(1,'Week 1','2026-11-30');")
run("INSERT INTO job_posts(id,round_id,job_name,slots,active) VALUES(1,1,'Recap',1,1),(2,1,'Note taker',1,1);")
run("INSERT INTO job_assignments(round_id,job_post_id,user_id,assigned_wage,status,outcome,tokens_awarded) VALUES
     (1,1,'ana@test.edu',2,'assigned','complete',2),(1,2,'ana@test.edu',1.5,'assigned','',0),(1,2,'ben@test.edu',9,'assigned','missed',0);")
ledger <- function(uid, amount, earning, note) run(
  "INSERT INTO token_ledger(user_id,display_name,source_type,amount,earning,note,course) VALUES(?,?,'job',?,?,?,'econ 101');", list(uid, uid, amount, earning, note))
ledger("ana@test.edu", 5, 1, "Recap pay"); ledger("ana@test.edu", -2, 0, "Extension"); ledger("ben@test.edu", 77, 1, "Ben only")

app <- lite_new_app(hub)
get <- function(path, uid = NULL) {
  cookie <- if (is.null(uid)) "" else { token <- hub$make_token(); hub$store_token(token, uid); paste0("arcade_token=", token) }
  res <- app$call(list(REQUEST_METHOD = "GET", PATH_INFO = path, HTTP_COOKIE = cookie, rook.input = list(read = function() raw(0))))
  res$json <- if (grepl("json", res$headers[["Content-Type"]] %||% "")) jsonlite::fromJSON(as.character(res$body), simplifyVector = FALSE)
  res
}
names_of <- function(rows, field = "name") vapply(rows, function(row) as.character(row[[field]]), character(1))
# What the database holds, to show that reading a page changes nothing.
contents <- function() {
  con <- DBI::dbConnect(RSQLite::SQLite(), file.path(scratch, "data", "class-job-market.sqlite")); on.exit(DBI::dbDisconnect(con))
  tables <- setdiff(DBI::dbListTables(con), "arcade_sessions")
  vapply(tables, function(tbl) digest::digest(DBI::dbReadTable(con, tbl)), character(1))
}
before <- contents()

# ── Grades and account ──────────────────────────────────────────────────────
stopifnot(get("/api/account")$status == 401L, get("/api/account", "prof@test.edu")$status == 401L)
res <- get("/api/account", "ana@test.edu"); acct <- res$json
# The course grade is the hub's, with the unrevealed final left out exactly as
# the main Account tab leaves it out.
expected <- hub$compute_student_grade("ana@test.edu", exclude_assignments = "Final")
with_final <- hub$compute_student_grade("ana@test.edu")
exams <- acct$grade$categories[[2]]
stopifnot(res$status == 200L, identical(res$headers[["Cache-Control"]], "no-store"),
          isTRUE(all.equal(acct$grade$overall, expected$overall)), !isTRUE(all.equal(expected$overall, with_final$overall)),
          isTRUE(all.equal(acct$grade$graded_weight, expected$graded_weight)), acct$grade$total_weight == 100,
          identical(names_of(acct$grade$categories), c("Problem Sets", "Exams")),
          identical(names_of(acct$grade$categories[[1]]$items), "PS1"), acct$grade$categories[[1]]$items[[1]]$score == 90,
          identical(names_of(exams$items), "Midterm"), isTRUE(all.equal(exams$average, 70)))
# Assessments: the open one shows its grade and parts; the unrevealed one
# shows its name and nothing else.
shown <- acct$assessments[[which(names_of(acct$assessments) == "Midterm exam")]]
kept <- acct$assessments[[which(names_of(acct$assessments) == "Final exam")]]
stopifnot(isTRUE(shown$revealed), shown$final == 70, identical(unlist(shown$notes), "Curved by 2"),
          identical(names_of(shown$parts, "label"), "Question 1"), shown$parts[[1]]$points == 33,
          identical(kept$revealed, FALSE), identical(sort(names(kept)), c("name", "revealed")), !grepl("\"final\":40|:12[,}]", res$body))
# Once she reveals it in the main app, it counts and shows here too.
run("INSERT INTO assessment_grade_reveals(import_id,user_id) VALUES(2,'ana@test.edu');")
after_reveal <- get("/api/account", "ana@test.edu")$json
stopifnot(isTRUE(all.equal(after_reveal$grade$overall, with_final$overall)),
          isTRUE(after_reveal$assessments[[which(names_of(after_reveal$assessments) == "Final exam")]]$revealed))
run("DELETE FROM assessment_grade_reveals;")
# Jobs and tokens: her own rows, with the hub's status wording and balances.
stopifnot(setequal(names_of(acct$jobs, "job"), c("Recap", "Note taker")),
          identical(acct$jobs[[which(names_of(acct$jobs, "job") == "Recap")]]$status, "Completed"),
          identical(acct$jobs[[which(names_of(acct$jobs, "job") == "Recap")]]$tokens, "2"),
          identical(acct$jobs[[which(names_of(acct$jobs, "job") == "Note taker")]]$tokens, "up to 1.5"),
          isTRUE(acct$jobs[[which(names_of(acct$jobs, "job") == "Note taker")]]$open),
          acct$tokens$earned == hub$gross_participation_tokens("ana@test.edu"), acct$tokens$on_hand == 3,
          setequal(names_of(acct$tokens$history, "note"), c("Recap pay", "Extension")))
# Nothing of another student's reaches her page, and his page is his own.
ben <- get("/api/account", "ben@test.edu")
stopifnot(!grepl("Ben only|ben@test|\"amount\":77|up to 9", res$body), ben$json$tokens$on_hand == 77,
          identical(names_of(ben$json$grade$categories[[1]]$items), "PS1"), ben$json$grade$categories[[1]]$items[[1]]$score == 55,
          !length(ben$json$assessments))

# Reading the pages wrote nothing.
stopifnot(identical(before, contents()))
# The page offers each view and never polls the read-only ones.
html <- get("/")$body
stopifnot(grepl('data-view="account"', html, fixed = TRUE), grepl("api/account", html, fixed = TRUE),
          lengths(regmatches(html, gregexpr("setInterval", html, fixed = TRUE))) == 1L)

cat("student lite pages: PASS\n")
