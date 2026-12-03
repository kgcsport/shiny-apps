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
run <- function(sql, params = NULL) invisible(hub$db_exec(sql, params))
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
stopifnot(identical(before, contents()))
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

# ── Prices ──────────────────────────────────────────────────────────────────
settings <- c(extension_base_hours = "24", extension_base_tokens = "3", extension_cost_exponent = "1.35", extension_step_hours = "1",
              extension_max_hours = "168", extension_shortcuts = "24,48,72", reweight_cost_schedule = "1:2,2:5,3:9,4:14,5:20",
              grade_reweight_max_points = "5", flex_cost_schedule = "6,8,10", flex_cost_schedule_hide = "0")
invisible(Map(hub$set_setting, names(settings), settings))
run("INSERT INTO flex_questions(question_text,order_index,exam_tag,exam_item_key,course) VALUES('Secret F one',1,'Final','final','ECON 101'),('Secret F two',2,'Final','final','ECON 101'),('Secret M one',3,'Midterm','midterm','ECON 101');")
run("INSERT INTO grade_reweight_requests(user_id,from_category,to_category,points,cost,level,status,course) VALUES('ana@test.edu','Exams','Problem Sets',2,5,'category','approved','econ 101');")
before <- contents()
field <- function(rows, name) vapply(rows, function(row) as.character(row[[name]]), character(1))
stopifnot(get("/api/prices")$status == 401L)
res <- get("/api/prices", "ana@test.edu"); price <- res$json
# The same lists the Spend tab draws, from the hub's one function.
scope <- list(course = "ECON 101", sections = "01", scope_key = hub$section_scope_key("ECON 101", "01"))
direct <- hub$with_setting_context(list(course = "econ 101", sections = "01", scope = scope$scope_key, level = "auto"),
  hub$spend_price_data("ana@test.edu", hub$spend_options_for(scope$scope_key), hub$fund_question_state(scope), scope$scope_key))
same <- function(a, b) identical(jsonlite::toJSON(a, auto_unbox = TRUE, null = "null"), jsonlite::toJSON(b, auto_unbox = TRUE, null = "null"))
stopifnot(res$status == 200L, isTRUE(price$spending), price$on_hand == 3, is.null(price$insurance),
          same(price$extension, direct$extension), same(price$reweight, direct$reweight), same(price$flex_question, direct$flex_question),
          # Fall's numbers, as the checkouts charge them.
          identical(field(price$extension$rows, "length"), c("1 hour", "24 hours", "48 hours", "72 hours", "168 hours")),
          identical(field(price$extension$rows, "tokens")[2:3], as.character(c(hub$extension_cost_for_hours(24), hub$extension_cost_for_hours(48)))),
          hub$extension_cost_for_hours(24) == 3,
          identical(field(price$reweight$rows, "total"), c("2", "5", "9", "14", "20")), identical(field(price$reweight$rows, "this"), c("2", "3", "4", "5", "6")),
          identical(price$reweight$standing, "You have used 2 of 5. Your next point costs 4 tokens."),
          identical(price$reweight$how[[1]], "Cumulative this semester."), identical(price$extension$how[[1]], "Priced each time."),
          identical(field(price$flex_question$funds, "label"), c("Final", "Midterm")),
          identical(field(price$flex_question$funds[[1]]$rows, "tokens"), c("6", "8")),
          identical(price$flex_question$funds[[1]]$rows[[1]]$status, "open now: 0 paid so far"),
          identical(price$flex_question$funds[[1]]$shared, "2 students share each price."),
          # Prices only: no question text leaves the server.
          !grepl("Secret", res$body, fixed = TRUE))
# Another student stands at their own place on the reweight schedule.
stopifnot(identical(get("/api/prices", "ben@test.edu")$json$reweight$standing, "You have used 0 of 5. Your next point costs 2 tokens."))
# Reading the pages wrote nothing.
stopifnot(identical(before, contents()))
# An option switched off is absent, a hidden question schedule stays hidden,
# and with spending off nothing is listed.
hub$set_setting("reweight_spending_enabled", "0"); hub$set_setting("flex_cost_schedule_hide", "1")
off <- get("/api/prices", "ana@test.edu")$json
stopifnot(is.null(off$reweight), !length(off$flex_question$funds), !is.null(off$extension))
hub$set_setting("spending_enabled", "0")
none <- get("/api/prices", "ana@test.edu")$json
stopifnot(identical(none$spending, FALSE), identical(names(none), "spending"))
invisible(Map(hub$set_setting, c("reweight_spending_enabled", "flex_cost_schedule_hide", "spending_enabled"), c("1", "0", "1")))

# The page offers each view and never polls the read-only ones.
html <- get("/")$body
stopifnot(grepl('data-view="account"', html, fixed = TRUE), grepl("api/account", html, fixed = TRUE),
          grepl('data-view="prices"', html, fixed = TRUE), grepl("api/prices", html, fixed = TRUE),
          lengths(regmatches(html, gregexpr("setInterval", html, fixed = TRUE))) == 1L)

cat("student lite pages: PASS\n")
