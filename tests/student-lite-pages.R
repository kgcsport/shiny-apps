#!/usr/bin/env Rscript
# The fast student page's other pages (student-lite/server.R). Each answers
# with the hub's own numbers, for the signed-in student only, and reading one
# writes nothing. The two things a student can do from them, reveal a grade
# and pay into the question fund, go through the hub's own rule.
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
  res <- app$call(list(REQUEST_METHOD = "GET", PATH_INFO = sub("\\?.*$", "", path), QUERY_STRING = if (grepl("?", path, fixed = TRUE)) sub("^[^?]*", "", path) else "",
                       HTTP_COOKIE = cookie, rook.input = list(read = function() raw(0))))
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
          identical(kept$revealed, FALSE), identical(sort(names(kept)), c("id", "name", "revealed")), !grepl("\"final\":40|:12[,}]", res$body))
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

# ── Assignments ─────────────────────────────────────────────────────────────
run("DELETE FROM problem_sets;")
run("INSERT INTO problem_sets(name,original_deadline,cloudflare_assignment_id,active) VALUES('PS1','2026-11-01T23:59:00Z','ps1',1),('PS2','2026-12-10T23:59:00Z','ps2',1),('PS3','2026-12-17T23:59:00Z','ps3',1),('Old','2026-09-01','old',0);")
before <- contents()
stopifnot(get("/api/assignments")$status == 401L)
# With no portal configured: every posted set without a grade, due as the app
# has it. Ana has a PS1 grade, so PS1 is not listed for her; Ben's is his own.
hub$assignment_review_configured <- function() FALSE
plain <- get("/api/assignments", "ana@test.edu")$json
stopifnot(identical(names_of(plain$pending), c("PS2", "PS3")), identical(field(plain$pending, "stage"), rep("Submit problem set", 2)),
          identical(plain$pending[[1]]$due, "2026-12-10T23:59:00Z"), grepl("unavailable", plain$note))
# With the portal: a final submission clears a set, an uploaded PDF moves it
# to self-grading, and the portal's dates replace the app's. The hub's own
# function decides, from this student's rows only.
calls <- 0L
hub$assignment_review_configured <- function() TRUE
hub$assignment_review_assignments <- function() list(list(id = "ps3", title = "PS3", gradebookKey = "ps3", dueAt = "2026-12-18T23:59:00Z",
                                                          solutionsAt = "", gradingDueAt = "2026-12-21T23:59:00Z"))
hub$assignment_review_gradebook_export <- function() { calls <<- calls + 1L; list(rows = list(
  list(externalId = "ana@test.edu", studentName = "x", assignmentId = "ps2", status = "submitted", submittedAt = "2026-12-01", scanVerifiedAt = "2026-12-01"),
  list(externalId = "ana@test.edu", studentName = "x", assignmentId = "ps3", status = "draft", submittedAt = "", scanVerifiedAt = "2026-12-02"),
  list(externalId = "ben@test.edu", studentName = "y", assignmentId = "ps3", status = "submitted", submittedAt = "2026-12-02", scanVerifiedAt = "2026-12-02"))) }
app <- lite_new_app(hub)   # a fresh service, so the minute-long portal memory starts empty
live <- get("/api/assignments", "ana@test.edu"); ben <- get("/api/assignments", "ben@test.edu")
problem_sets <- hub$db_query("SELECT name, original_deadline, solutions_posted_at, COALESCE(cloudflare_assignment_id,'') AS cloudflare_assignment_id FROM problem_sets WHERE active=1 ORDER BY original_deadline;")
expected <- hub$account_pending_problem_sets(problem_sets, data.frame(assignment_name = "PS1"),
  hub$account_worker_progress(hub$assignment_review_gradebook_export(), "ana@test.edu", "ana@test.edu"),
  hub$account_worker_schedules(hub$assignment_review_assignments()), TRUE)
stopifnot(identical(names_of(live$json$pending), expected$name), identical(names_of(live$json$pending), "PS3"),
          identical(live$json$pending[[1]]$stage, "Finish self-grading"), identical(live$json$pending[[1]]$due, "2026-12-21T23:59:00Z"),
          grepl("current", live$json$note), !grepl("ben@test", live$body, fixed = TRUE),
          identical(names_of(ben$json$pending), "PS2"), identical(ben$json$pending[[1]]$stage, "Submit problem set"))
# The portal was asked once for both students (the third call is this test's own).
stopifnot(calls == 2L)
# A portal failure falls back to the gradebook and says so.
hub$assignment_review_gradebook_export <- function() stop("down")
app <- lite_new_app(hub)
down <- get("/api/assignments", "ana@test.edu")$json
stopifnot(identical(names_of(down$pending), c("PS2", "PS3")), grepl("Could not reach", down$note))
stopifnot(identical(before, contents()))

# ── "Has anything changed?" ─────────────────────────────────────────────────
# Signed-in people only (students and instructors). The answer holds still
# while nothing is written and moves when something is, from this service or
# from another process such as the Shiny app.
stopifnot(get("/api/changed")$status == 401L)
token <- hub$make_token(); hub$store_token(token, "ana@test.edu")
changed <- function() jsonlite::fromJSON(as.character(app$call(list(REQUEST_METHOD = "GET", PATH_INFO = "/api/changed",
  HTTP_COOKIE = paste0("arcade_token=", token), rook.input = list(read = function() raw(0))))$body))$v
first <- changed()
stopifnot(nzchar(first), identical(first, changed()), get("/api/changed", "prof@test.edu")$status == 200L)
still <- changed()   # signing the instructor in was a write; start again from here
stopifnot(identical(still, changed()))
run("UPDATE users SET display_name='Ben B' WHERE user_id='ben@test.edu';")
own_write <- changed()
other <- DBI::dbConnect(RSQLite::SQLite(), file.path(scratch, "data", "class-job-market.sqlite"))
DBI::dbExecute(other, "UPDATE users SET display_name='Ben C' WHERE user_id='ben@test.edu';"); DBI::dbDisconnect(other)
stopifnot(!identical(still, own_write), !identical(own_write, changed()))
# The check itself writes nothing, so it never wakes the Shiny app's pages.
before <- contents(); invisible(replicate(20, changed())); stopifnot(identical(before, contents()))

# ── Doing things: reveal a grade, pay into the question fund ───────────────
post <- function(path, body, uid = NULL, header = "student-lite") {
  cookie <- if (is.null(uid)) "" else { token <- hub$make_token(); hub$store_token(token, uid); paste0("arcade_token=", token) }
  raw <- charToRaw(as.character(jsonlite::toJSON(body, auto_unbox = TRUE, null = "null")))
  res <- app$call(list(REQUEST_METHOD = "POST", PATH_INFO = path, HTTP_COOKIE = cookie, HTTP_X_REQUESTED_WITH = header, rook.input = list(read = function() raw)))
  res$json <- jsonlite::fromJSON(as.character(res$body), simplifyVector = FALSE)
  res
}
count <- function(sql) hub$db_query(sql)[[1]][1]
hub$assignment_review_configured <- function() FALSE
# Reveal: only her own grade, only one that is waiting; then it counts.
stopifnot(post("/api/reveal", list(import_id = 2))$status == 401L,
          post("/api/reveal", list(import_id = 2), "ana@test.edu", header = "")$status == 400L,
          post("/api/reveal", list(import_id = 2), "ben@test.edu")$status == 409L,      # not his
          post("/api/reveal", list(import_id = 1), "ana@test.edu")$status == 409L,      # nothing to reveal
          post("/api/reveal", list(import_id = "x; DROP"), "ana@test.edu")$status == 409L,
          count("SELECT COUNT(*) FROM assessment_grade_reveals;") == 0L)
waiting <- get("/api/account", "ana@test.edu")$json$assessments
stopifnot(identical(waiting[[which(names_of(waiting) == "Final exam")]]$id, 2L))
revealed <- post("/api/reveal", list(import_id = 2), "ana@test.edu")
stopifnot(revealed$status == 200L, isTRUE(revealed$json$ok), isTRUE(all.equal(revealed$json$account$grade$overall, hub$compute_student_grade("ana@test.edu")$overall)),
          identical(hub$db_query("SELECT import_id, user_id FROM assessment_grade_reveals;"), data.frame(import_id = 2L, user_id = "ana@test.edu")),
          post("/api/reveal", list(import_id = 2), "ana@test.edu")$status == 200L, count("SELECT COUNT(*) FROM assessment_grade_reveals;") == 1L)

# Contribute: the hub's fund_contribute() decides. Ana has 3 tokens; the Final
# fund's first question costs 6.
# The first question carries a table and a private answer key.
run("UPDATE flex_questions SET exhibit_json=?, model_answer='ANSWERKEY', rubric_json='{\"full_credit\":\"RUBRICTEXT\"}', topic='Taxes', draw_group='A', draw_count=3, pool_size=4 WHERE question_text='Secret F one';",
    list('{"type":"table","caption":"Demand","columns":["P","Q"],"rows":[[1,9],[2,7]],"notes":"Units"}'))
whole <- function(json, label = "Final") Filter(function(f) identical(f$label, label), json$funds)[[1]]
fund <- function(json, label = "Final") { one <- whole(json, label); c(one$collecting, list(key = one$key)) }
stopifnot(get("/api/questions")$status == 401L)
opening <- get("/api/questions", "ana@test.edu"); start <- opening$json
# Before anything is revealed, no question text, exhibit or answer leaves the server.
stopifnot(isTRUE(start$offered), isTRUE(start$many), whole(start)$total == 2L, whole(start)$revealed_n == 0L, !length(whole(start)$revealed),
          identical(fund(start)$chance, "3 of 4 drawn (75% chance)"), identical(fund(start)$pool, "A"),
          !grepl("Secret|Demand|ANSWERKEY|RUBRICTEXT", opening$body))
stopifnot(fund(start)$question == 1L, fund(start)$price == 6, fund(start)$paid == 0, identical(fund(start)$key, "final"),
          post("/api/contribute", list(exam = "final", amount = 2))$status == 401L,
          post("/api/contribute", list(exam = "final", amount = 2), "ana@test.edu", header = "")$status == 400L)
refused <- lapply(list(-1, 0, "abc", NULL), function(amount) post("/api/contribute", list(exam = "final", amount = amount), "ana@test.edu"))
stopifnot(all(vapply(refused, function(res) res$status == 409L && identical(res$json$message, "Enter a positive token amount."), logical(1))),
          count("SELECT COUNT(*) FROM flex_question_contributions;") == 0L)
paid <- post("/api/contribute", list(exam = "final", amount = 2), "ana@test.edu")
row <- hub$db_query("SELECT user_id, amount, earning, source_type, course FROM token_ledger ORDER BY id DESC LIMIT 1;")
stopifnot(paid$status == 200L, identical(paid$json$message, "You contributed 2 tokens. 4 remain."),
          paid$json$questions$on_hand == 1, fund(paid$json$questions)$paid == 2, fund(paid$json$questions)$remaining == 4,
          row$user_id == "ana@test.edu", row$amount == -2, row$earning == 0L, row$source_type == "flex_question_contribution", row$course == "econ 101",
          # Spending does not touch what counts toward participation.
          hub$gross_participation_tokens("ana@test.edu") == acct$tokens$earned)
# She is never charged more than she has: asking for 5 with 1 on hand pays 1.
capped <- post("/api/contribute", list(exam = "final", amount = 5), "ana@test.edu")
broke <- post("/api/contribute", list(exam = "final", amount = 1), "ana@test.edu")
stopifnot(identical(capped$json$message, "You contributed 1 tokens. 3 remain."), capped$json$questions$on_hand == 0,
          broke$status == 409L, identical(broke$json$message, "Not enough spendable tokens."), hub$token_balance_in_course("ana@test.edu") == 0)
# Nor more than the question needs: Ben offers 99, pays the 3 left, and the
# question is revealed; the fund moves on to question 2 at its own price.
ben_before <- hub$token_balance_in_course("ben@test.edu")
last <- post("/api/contribute", list(exam = "final", amount = 99), "ben@test.edu")
stopifnot(last$status == 200L, identical(last$json$message, "You contributed 3 tokens. Question #1 is now public!"),
          hub$token_balance_in_course("ben@test.edu") == ben_before - 3, fund(last$json$questions)$question == 2L, fund(last$json$questions)$price == 8,
          count("SELECT COALESCE(SUM(amount),0) FROM flex_question_contributions;") == 6,
          count("SELECT COUNT(*) FROM flex_question_scope_state WHERE unlocked_at IS NOT NULL;") == 1L,
          # The other exam's fund is untouched, and paying with no exam named goes to the first open fund.
          fund(last$json$questions, "Midterm")$paid == 0)
# Now revealed, the question's text and table reach every student in the pool;
# the answer key and rubric still never do, nor the questions not yet revealed.
seen <- get("/api/questions", "ana@test.edu"); shown <- whole(seen$json)$revealed
stopifnot(length(shown) == 1L, identical(shown[[1]]$text, "Secret F one"), identical(shown[[1]]$topic, "Taxes"),
          identical(shown[[1]]$chance, "3 of 4 drawn (75% chance)"), identical(shown[[1]]$exhibit$type, "table"),
          identical(unlist(shown[[1]]$exhibit$columns), c("P", "Q")), identical(unlist(shown[[1]]$exhibit$rows[[2]]), c("2", "7")),
          !grepl("Secret F two|Secret M one|ANSWERKEY|RUBRICTEXT", seen$body))
# An inactive exam stays hidden even when it has a completed reveal.
question_scope <- hub$section_scope_key("ECON 101", "01")
run("INSERT INTO flex_question_scope_state(question_id,scope_key,unlock_cost,unlocked_at)
     SELECT id,?,6,CURRENT_TIMESTAMP FROM flex_questions WHERE question_text='Secret M one';", list(question_scope))
run("UPDATE flex_questions SET active=0 WHERE question_text='Secret M one';")
current <- get("/api/questions", "ana@test.edu")
current_prices <- get("/api/prices", "ana@test.edu")
stopifnot(identical(field(current$json$funds, "label"), "Final"),
          identical(field(current_prices$json$flex_question$funds, "label"), "Final"),
          !grepl("Secret M one", current$body, fixed=TRUE))
run("DELETE FROM flex_question_scope_state WHERE scope_key=? AND question_id IN
     (SELECT id FROM flex_questions WHERE question_text='Secret M one');", list(question_scope))
run("UPDATE flex_questions SET active=1 WHERE question_text='Secret M one';")
# An image exhibit is passed on only as one of the image types the app accepts.
run("UPDATE flex_questions SET exhibit_json=? WHERE question_text='Secret F one';", list('{"type":"image","data_uri":"javascript:alert(1)","alt":"x"}'))
stopifnot(is.null(whole(get("/api/questions", "ana@test.edu")$json)$revealed[[1]]$exhibit))
run("UPDATE flex_questions SET exhibit_json=? WHERE question_text='Secret F one';", list('{"type":"image","data_uri":"data:image/png;base64,AAAA","alt":"A graph"}'))
stopifnot(identical(whole(get("/api/questions", "ana@test.edu")$json)$revealed[[1]]$exhibit$src, "data:image/png;base64,AAAA"),
          grepl("img-src 'self' data:", get("/")$headers[["Content-Security-Policy"]], fixed = TRUE))
# Switched off by the instructor: refused, nothing charged.
hub$set_setting("flex_question_spending_enabled", "0")
off <- post("/api/contribute", list(exam = "final", amount = 1), "ben@test.edu")
hub$set_setting("flex_question_spending_enabled", "1"); hub$set_setting("spending_enabled", "0")
all_off <- post("/api/contribute", list(exam = "final", amount = 1), "ben@test.edu")
hub$set_setting("spending_enabled", "1")
stopifnot(off$status == 409L, grepl("not offered", off$json$message), all_off$status == 409L, grepl("not active", all_off$json$message),
          hub$token_balance_in_course("ben@test.edu") == ben_before - 3)
# A failure part-way leaves nothing behind: the debit and the contribution
# are one transaction.
run("CREATE TRIGGER reject_question_contribution BEFORE INSERT ON flex_question_contributions
     BEGIN SELECT RAISE(ABORT, 'fixture contribution write failure'); END;")
broken <- post("/api/contribute", list(exam = "final", amount = 1), "ben@test.edu")
run("DROP TRIGGER reject_question_contribution;")
stopifnot(broken$status == 500L, hub$token_balance_in_course("ben@test.edu") == ben_before - 3,
          count("SELECT COALESCE(SUM(amount),0) FROM flex_question_contributions;") == 6,
          post("/api/contribute", list(exam = "final", amount = 1), "ben@test.edu")$status == 200L)

# ── Pass Insurance: the hub's insurance_checkout() ─────────────────────────
scope_key <- hub$section_scope_key("ECON 101", "01")
run("INSERT INTO weekly_rounds(id,label,class_date) VALUES(9,'Next class',?);", list(format(Sys.Date() + 3)))
run("INSERT INTO scope_rounds(scope_key,round_id) VALUES(?,9);", list(scope_key))
run("INSERT INTO insurance_products(id,scope_key,round_id,benefit,premium,status) VALUES(5,?,9,4,1.5,'open');", list(scope_key))
ben_tokens <- hub$token_balance_in_course("ben@test.edu")
offer <- get("/api/prices", "ben@test.edu")$json
stopifnot(offer$pass$id == 5L, offer$pass$premium == 1.5, offer$pass$benefit == 4, isTRUE(offer$pass$open), identical(offer$pass$bought, FALSE),
          grepl("costs 1.5 tokens", offer$insurance$lines, fixed = TRUE),
          post("/api/insurance", list(product_id = 5))$status == 401L,
          post("/api/insurance", list(product_id = 5), "ben@test.edu", header = "")$status == 400L,
          post("/api/insurance", list(product_id = 6), "ben@test.edu")$status == 409L,     # not the pass on sale
          post("/api/insurance", list(product_id = "x"), "ben@test.edu")$status == 409L,
          post("/api/insurance", list(product_id = 5), "ana@test.edu")$status == 409L,     # she has no tokens
          count("SELECT COUNT(*) FROM insurance_purchases;") == 0L)
bought <- post("/api/insurance", list(product_id = 5), "ben@test.edu")
policy <- hub$db_query("SELECT ip.user_id, ip.premium, tl.amount, tl.earning, tl.source_type FROM insurance_purchases ip JOIN token_ledger tl ON tl.id=ip.ledger_id;")
again <- post("/api/insurance", list(product_id = 5), "ben@test.edu")
stopifnot(bought$status == 200L, identical(bought$json$message, "Policy purchased for 1.5 tokens."), isTRUE(bought$json$prices$pass$bought),
          bought$json$prices$on_hand == ben_tokens - 1.5, nrow(policy) == 1L, policy$user_id == "ben@test.edu", policy$amount == -1.5,
          policy$earning == 0L, policy$source_type == "insurance_premium",
          again$status == 409L, identical(again$json$message, "You already purchased this policy."), hub$token_balance_in_course("ben@test.edu") == ben_tokens - 1.5)
# Sales closed by the instructor: refused.
run("UPDATE insurance_products SET status='closed' WHERE id=5;"); run("DELETE FROM insurance_purchases;")
closed <- post("/api/insurance", list(product_id = 5), "ben@test.edu")
stopifnot(closed$status == 409L, identical(closed$json$message, "Insurance purchases are closed for this class date."), count("SELECT COUNT(*) FROM insurance_purchases;") == 0L)

# ── Grade reweight: the hub's reweight_checkout() ──────────────────────────
run("DELETE FROM token_ledger WHERE user_id='ben@test.edu';"); ledger("ben@test.edu", 4, 1, "for a reweight")
form <- get("/api/prices", "ben@test.edu")$json$reweight_form
ask <- function(points = 1, from = "Exams", to = "Problem Sets", level = "category", ...) list(level = level, from = from, to = to, points = points, ...)
requests <- function() count("SELECT COUNT(*) FROM grade_reweight_requests WHERE user_id='ben@test.edu';")
quote <- post("/api/reweight-quote", ask(2), "ben@test.edu")
stopifnot(form$max == 5L, form$remaining == 5L, is.null(form$pending), all(c("Exams", "Problem Sets") %in% unlist(form$category)),
          get("/api/prices", "ana@test.edu")$json$reweight_form$remaining == 3L,
          post("/api/reweight-quote", ask(1))$status == 401L, post("/api/reweight", ask(1, cost = 2))$status == 401L,
          quote$status == 200L, quote$json$cost == 5, quote$json$on_hand == 4,
          # Only what the form offered, two different things, within the allowance.
          post("/api/reweight-quote", ask(1, to = "Not a category"), "ben@test.edu")$status == 409L,
          post("/api/reweight-quote", ask(1, level = "other"), "ben@test.edu")$status == 409L,
          post("/api/reweight-quote", ask(1, to = "Exams"), "ben@test.edu")$status == 409L,
          post("/api/reweight-quote", ask(6), "ben@test.edu")$status == 409L,
          post("/api/reweight-quote", ask("x"), "ben@test.edu")$status == 409L,
          # A request needs the price the student was shown, and the tokens.
          identical(post("/api/reweight", ask(1), "ben@test.edu")$json$message, "The price changed. Check the price again."),
          identical(post("/api/reweight", ask(1, cost = 1), "ben@test.edu")$json$message, "The price changed. Check the price again."),
          identical(post("/api/reweight", ask(2, cost = 5), "ben@test.edu")$json$message, "Not enough tokens (need 5, have 4)."),
          post("/api/reweight", ask(1, to = "Not a category", cost = 2), "ben@test.edu")$status == 409L,
          requests() == 0L, hub$token_balance_in_course("ben@test.edu", "econ 101") == 4)
filed <- post("/api/reweight", ask(1, cost = 2), "ben@test.edu")
row <- hub$db_query("SELECT r.from_category, r.to_category, r.points, r.cost, r.level, r.course, COALESCE(r.status,'pending') status, tl.amount, tl.earning, tl.source_type
                     FROM grade_reweight_requests r JOIN token_ledger tl ON tl.id=r.ledger_id WHERE r.user_id='ben@test.edu';")
stopifnot(filed$status == 200L, identical(filed$json$message, "Request submitted (2 tokens spent). Your instructor will review it."),
          nrow(row) == 1L, row$from_category == "Exams", row$to_category == "Problem Sets", row$points == 1L, row$cost == 2, row$level == "category",
          row$course == "econ 101", row$status == "pending", row$amount == -2, row$earning == 0L, row$source_type == "grade_reweight",
          filed$json$prices$on_hand == 2, filed$json$prices$reweight_form$pending == 1L,
          # One request at a time.
          identical(post("/api/reweight", ask(1, cost = 3), "ben@test.edu")$json$message, "You already have a grade-reweight request awaiting instructor review."),
          requests() == 1L, hub$token_balance_in_course("ben@test.edu", "econ 101") == 2)
# Switched off for the class: no form and no request.
run("UPDATE grade_reweight_requests SET status='approved' WHERE user_id='ben@test.edu';")
stopifnot(get("/api/reweight-optimize")$status == 401L,
          is.null(get("/api/reweight-optimize", "ana@test.edu")$json$plan))
revision_id <- get("/api/prices", "ben@test.edu")$json$reweight_form$purchases[[1]]$id
revision <- list(id = revision_id, from = "Final", to = "Problem Sets", level = "assignment_to_category")
stopifnot(post("/api/reweight-revision", revision)$status == 401L,
          post("/api/reweight-revision", revision, "ana@test.edu")$status == 409L)
revision_result <- post("/api/reweight-revision", revision, "ben@test.edu")
stopifnot(revision_result$status == 200L, revision_result$json$prices$on_hand == 2,
          isTRUE(revision_result$json$prices$reweight_form$pending_revision),
          revision_result$json$prices$reweight_form$pending_id == hub$rw_pending_request("ben@test.edu")$id,
          revision_result$json$prices$reweight_form$remaining == 4L,
          post("/api/reweight-revision", revision, "ben@test.edu")$status == 409L)
hub$set_setting("reweight_spending_enabled", "0")
stopifnot(post("/api/reweight-revision", revision, "ben@test.edu")$status == 409L)
run("DELETE FROM grade_reweight_requests WHERE replaces_id IS NOT NULL;")
off <- post("/api/reweight", ask(1, cost = 3), "ben@test.edu")
stopifnot(is.null(get("/api/prices", "ben@test.edu")$json$reweight_form), off$status == 409L,
          identical(off$json$message, "Grade Reweight is not offered in this class."), requests() == 1L)
hub$set_setting("reweight_spending_enabled", "1")

# ── Extensions: the hub's extension_checkout() and extension_refund() ──────
run("DELETE FROM token_ledger WHERE user_id='ben@test.edu';"); ledger("ben@test.edu", 30, 1, "for extensions")
run("DELETE FROM problem_sets;"); run("DELETE FROM extension_purchases;")
run("INSERT INTO problem_sets(id,name,original_deadline,cloudflare_assignment_id,active) VALUES(31,'PS ahead',?,'ahead',1),(32,'PS past','2026-01-05','past',1),(33,'PS hidden',?,'hidden',0);",
    list(format(Sys.Date() + 7), format(Sys.Date() + 7)))
portal <- new.env(); portal$synced <- integer(0); portal$revoked <- integer(0); portal$up <- TRUE
hub$sync_extension_purchase <- function(purchase_id) {
  if (!portal$up) return(list(ok = FALSE, status = "failed", error = "portal down"))
  portal$synced <- c(portal$synced, purchase_id); hub$db_exec("UPDATE extension_purchases SET sync_status='synced' WHERE id=?;", list(purchase_id)); list(ok = TRUE, status = "synced", error = "")
}
hub$revoke_extension_purchase <- function(purchase_id) if (portal$up) { portal$revoked <- c(portal$revoked, purchase_id); list(ok = TRUE) } else list(ok = FALSE, error = "portal down")
want <- function(hours = 24, assignment = 31, ...) list(assignment = assignment, hours = hours, ...)
held <- function() hub$db_query("SELECT ep.id, ep.problem_set_id, ep.hours, ep.cost, COALESCE(ep.approval_status,'approved') approval, COALESCE(ep.refund_status,'not_refunded') refund, tl.amount, tl.source_type
                                 FROM extension_purchases ep JOIN token_ledger tl ON tl.id=ep.ledger_id WHERE ep.user_id='ben@test.edu' ORDER BY ep.id;")
balance <- function() hub$token_balance_in_course("ben@test.edu", "econ 101")
shown <- get("/api/prices", "ben@test.edu")$json
form <- shown$extension_form
price <- post("/api/extension-quote", want(), "ben@test.edu")
day <- price$json$cost
stopifnot(identical(names_of(form$assignments), c("PS ahead", "PS past")), form$max == 168, isTRUE(all.equal(as.numeric(unlist(form$shortcuts)), c(24, 48, 72))), !length(form$purchases),
          price$status == 200L, day > 0, !isTRUE(price$json$late), price$json$on_hand == 30,
          identical(as.character(day), Filter(function(r) identical(r$length, "24 hours"), shown$extension$rows)[[1]]$tokens),
          isTRUE(post("/api/extension-quote", want(assignment = 32), "ben@test.edu")$json$late),
          post("/api/extension-quote", want())$status == 401L, post("/api/extension", want(cost = day))$status == 401L,
          post("/api/extension-refund", list(id = 1))$status == 401L,
          post("/api/extension-quote", want(assignment = 33), "ben@test.edu")$status == 409L,    # not active
          post("/api/extension-quote", want(hours = 500), "ben@test.edu")$status == 409L,
          post("/api/extension-quote", want(hours = 0.01), "ben@test.edu")$status == 409L,
          post("/api/extension-quote", want(hours = "x"), "ben@test.edu")$status == 409L,
          identical(post("/api/extension", want(), "ben@test.edu")$json$message, "The price changed. Check the price again."),
          identical(post("/api/extension", want(cost = day + 1), "ben@test.edu")$json$message, "The price changed. Check the price again."),
          post("/api/extension", want(cost = day), "ana@test.edu")$status == 409L,              # she cannot pay
          nrow(held()) == 0L, balance() == 30, !length(portal$synced))
# Before the deadline: bought, charged once, and the portal is told.
bought <- post("/api/extension", want(cost = day), "ben@test.edu")
first <- held()
stopifnot(bought$status == 200L, grepl("Your online assignment deadline is updated.", bought$json$message, fixed = TRUE),
          nrow(first) == 1L, first$problem_set_id == 31L, first$hours == 24, first$cost == day, first$approval == "approved",
          first$amount == -day, first$source_type == "extension", balance() == 30 - day, identical(portal$synced, first$id),
          bought$json$prices$on_hand == 30 - day, identical(bought$json$prices$extension_form$purchases[[1]]$status, "Active"),
          identical(bought$json$prices$extension_form$purchases[[1]]$action, "refund"))
# After the deadline: recorded for the instructor to approve; the portal is not told.
late <- post("/api/extension", want(assignment = 32, cost = day), "ben@test.edu")
both <- held()
stopifnot(late$status == 200L, grepl("sent for instructor approval", late$json$message, fixed = TRUE), nrow(both) == 2L,
          both$approval[2] == "pending", length(portal$synced) == 1L, balance() == 30 - 2 * day)
# Refunds: only your own; yourself before the deadline, by request after it.
mine <- both$id[1]; past <- both$id[2]
status_of <- function(id) hub$db_query("SELECT COALESCE(refund_status,'not_refunded') s FROM extension_purchases WHERE id=?;", list(id))$s
stopifnot(post("/api/extension-refund", list(id = mine), "ana@test.edu")$status == 409L,
          post("/api/extension-refund", list(id = mine, ask = TRUE), "ana@test.edu")$status == 409L,
          identical(post("/api/extension-refund", list(id = past), "ben@test.edu")$json$message, "Extensions can only be refunded before the original assignment deadline."),
          status_of(mine) == "not_refunded", status_of(past) == "not_refunded", balance() == 30 - 2 * day)
# The portal is down: the refund fails, no tokens move, and it is marked for review.
portal$up <- FALSE
stuck <- post("/api/extension-refund", list(id = mine), "ben@test.edu")
stopifnot(stuck$status == 409L, identical(stuck$json$message, "Refund failed: portal down"), status_of(mine) == "failed", balance() == 30 - 2 * day)
portal$up <- TRUE; run("UPDATE extension_purchases SET refund_status='not_refunded' WHERE id=?;", list(mine))
back <- post("/api/extension-refund", list(id = mine), "ben@test.edu")
asked <- post("/api/extension-refund", list(id = past, ask = TRUE), "ben@test.edu")
stopifnot(back$status == 200L, identical(back$json$message, sprintf("Refunded %d tokens for PS ahead.", as.integer(day))),
          status_of(mine) == "refunded", identical(portal$revoked, mine), balance() == 30 - day,
          count("SELECT COUNT(*) FROM token_ledger WHERE source_type='extension_refund';") == 1L,
          post("/api/extension-refund", list(id = mine), "ben@test.edu")$status == 409L, balance() == 30 - day,   # not twice
          asked$status == 200L, status_of(past) == "requested", balance() == 30 - day,
          identical(asked$json$prices$extension_form$purchases[[which(vapply(asked$json$prices$extension_form$purchases, function(x) x$id == past, logical(1)))]]$status, "Refund requested"))
# The portal is down at purchase: the purchase stands and says the deadline has not moved yet.
portal$up <- FALSE
waiting <- post("/api/extension", want(cost = day), "ben@test.edu")
stopifnot(waiting$status == 200L, grepl("online deadline sync is pending: portal down", waiting$json$message, fixed = TRUE), nrow(held()) == 3L)
# Switched off for the class.
hub$set_setting("extension_spending_enabled", "0")
off <- post("/api/extension", want(cost = day), "ben@test.edu")
stopifnot(is.null(get("/api/prices", "ben@test.edu")$json$extension_form), off$status == 409L,
          identical(off$json$message, "Assignment Extension is not offered in this class."), nrow(held()) == 3L)
hub$set_setting("extension_spending_enabled", "1")

# ── Games: the catalog and the game started for this class ─────────────────
quiet <- get("/api/games", "ben@test.edu")$json
labels <- names_of(quiet$games, "label")
by_id <- function(json, id) Filter(function(g) identical(g$id, id), json$games)[[1]]
stopifnot(get("/api/games")$status == 401L, identical(quiet$live, ""), identical(labels, vapply(hub$GAMES, `[[`, character(1), "label")),
          identical(names_of(quiet$demos, "label"), vapply(hub$DEMOS, `[[`, character(1), "label")),
          identical(by_id(quiet, "review-quiz")$view, "quiz"), identical(by_id(quiet, "bonus_pot")$url, "/bonus-pot/"),   # playable any time
          is.null(by_id(quiet, "club-insurance-game")$url), is.null(by_id(quiet, "voting_lab")$url))   # only when started
run("INSERT INTO scope_arcade_state(scope_key,active_game,updated_at) VALUES(?,?,CURRENT_TIMESTAMP);", list(scope_key, "club-insurance-game"))
run("INSERT INTO scope_arcade_state(scope_key,active_game,updated_at) VALUES('other course::09','price_war',CURRENT_TIMESTAMP);")
started <- get("/api/games", "ben@test.edu")$json
stopifnot(identical(started$live, "club-insurance-game"), isTRUE(by_id(started, "club-insurance-game")$live), !isTRUE(by_id(started, "price_war")$live),
          isTRUE(by_id(started, "club-insurance-game")$here), is.null(started$risk_insurance$round),
          grepl("^/club-insurance-game/[?]course=.+&section=.+&view=results$", by_id(started, "club-insurance-game")$results))

# The browser-only games mount under Student Lite and leave class state alone.
stopifnot(identical(by_id(quiet, "airplanes-game")$url, "activities/airplanes-game/"),
          any(names_of(quiet$demos, "url") == "activities/tax-incidence/"))
for (id in c("airplanes-game", "tax-incidence")) {
  html <- get(paste0("/activities/", id, "/"))
  js <- get(paste0("/activities/modules/", id, ".js"))
  stopifnot(html$status == 200L, grepl(paste0("../modules/", id, ".js"), html$body, fixed = TRUE),
            js$status == 200L, grepl("^text/javascript", js$headers[["Content-Type"]]))
}
stopifnot(get("/activities/styles.css")$status == 200L,
          get("/activities/../server.R")$status == 404L)

# Risk & Insurance uses the same game tables as Shiny. Own choices and outcomes
# are available at the correct phase without exposing a classmate's rows.
save_risk <- function(premium, uid = "ben@test.edu", round = 1)
  post("/api/risk-insurance", list(round = round, max_premium = premium), uid)
risk_view <- function(uid = "ben@test.edu") get("/api/games", uid)$json$risk_insurance
stopifnot(save_risk(1)$status == 409L, save_risk(1, uid = "prof@test.edu")$status == 401L)
run("INSERT INTO risk_insurance_rounds(course,section,round,status,loss_type,loss_value,probability,premium_rate)
     VALUES('ECON 101','01',1,'open','fixed',4,0.5,0.5);")
stopifnot(risk_view()$loss == 4, risk_view()$premium == 2, is.null(risk_view()$mine),
          save_risk(5)$status == 409L, save_risk(1, round = 2)$status == 409L)
before <- contents()
stopifnot(save_risk(2)$status == 200L, risk_view()$mine$purchased,
          save_risk(1)$status == 200L, !risk_view()$mine$purchased,
          save_risk(1)$status == 200L, save_risk(0, uid = "ana@test.edu")$status == 200L,
          identical(before[["token_ledger"]], contents()[["token_ledger"]]))
choices <- hub$db_query("SELECT user_id,starting_balance,posted_premium,max_premium,purchased
                         FROM risk_insurance_choices ORDER BY user_id;")
stopifnot(nrow(choices) == 2L, choices$starting_balance[2] == risk_view()$balance, choices$max_premium[2] == 1,
          choices$posted_premium[2] == 2, choices$purchased[2] == 0L)
run("CREATE TRIGGER fail_risk_choice BEFORE UPDATE ON risk_insurance_choices
     BEGIN SELECT RAISE(ABORT, 'fixture risk write failure'); END;")
stopifnot(save_risk(2)$status == 500L, risk_view()$mine$max_premium == 1)
run("DROP TRIGGER fail_risk_choice;")
stopifnot(save_risk(1)$status == 200L)
run("UPDATE users SET section='02' WHERE user_id='ana@test.edu';")
stopifnot(is.null(risk_view("ana@test.edu")), save_risk(1, uid = "ana@test.edu")$status == 409L)
run("UPDATE users SET course='ECON 102',section='01' WHERE user_id='ana@test.edu';")
run("INSERT INTO scope_arcade_state(scope_key,active_game) VALUES('econ 102::01','club-insurance-game');")
stopifnot(is.null(risk_view("ana@test.edu")$round), save_risk(1, uid = "ana@test.edu")$status == 409L)
run("UPDATE users SET course='ECON 101' WHERE user_id='ana@test.edu';")
run("UPDATE risk_insurance_rounds SET status='closed';")
stopifnot(save_risk(3)$status == 409L)
run("INSERT INTO risk_insurance_outcomes(course,section,round,user_id,shocked,net_change,end_balance)
     VALUES('ECON 101','01',1,'ben@test.edu',1,-4,73),('ECON 101','01',1,'ana@test.edu',0,0,3);")
run("UPDATE risk_insurance_rounds SET status='settled';")
ledger("ben@test.edu", -4, 0, "Risk & Insurance settlement")
stopifnot(is.null(risk_view()$outcome), risk_view()$balance == choices$starting_balance[2])
run("UPDATE risk_insurance_rounds SET status='revealed';")
stopifnot(risk_view()$outcome$net_change == -4, risk_view()$outcome$end_balance == 73,
          !grepl("ana@test.edu", get("/api/games", "ben@test.edu")$body, fixed = TRUE))
run("UPDATE scope_arcade_state SET active_game='voting_lab' WHERE scope_key=?;", list(scope_key))
stopifnot(identical(by_id(get("/api/games", "ben@test.edu")$json, "voting_lab")$url, "/class-job-market/"))
# Price War is played on the fast page while it is live: one choice per
# student per round, changeable while the round is open, sealed until revealed.
move <- function(action, uid = "ben@test.edu") post("/api/price-war", list(action = action), uid)
choices <- function() hub$db_query("SELECT user_id, action FROM price_war_submissions ORDER BY user_id;")
pw <- function(uid = "ben@test.edu") get("/api/games", uid)$json$price_war
stopifnot(is.null(pw()), move("High")$status == 409L, nrow(choices()) == 0L)            # not the live game
run("UPDATE scope_arcade_state SET active_game='price_war' WHERE scope_key=?;", list(scope_key))
stopifnot(is.null(pw()$round), move("High")$status == 409L)                             # no round yet
run("INSERT INTO price_war_rounds(course,section,round,status) VALUES('ECON 101','01',1,'pending');")
stopifnot(pw()$round == 1L, !isTRUE(pw()$open), move("High")$status == 409L, nrow(choices()) == 0L)
run("UPDATE price_war_rounds SET status='open';")
played <- move("High")
stopifnot(move("High", NULL)$status == 401L, move("Sideways")$status == 409L, move(list("High", "Low"))$status == 409L,
          played$status == 200L, grepl("You have played High.", played$json$message, fixed = TRUE),
          identical(played$json$games$price_war$mine, "High"), isTRUE(by_id(played$json$games, "price_war")$here),
          identical(pw("ana@test.edu")$mine, ""), is.null(pw()$counts),                 # hers is her own; counts sealed
          move("Low")$status == 200L, move("Low", "ana@test.edu")$status == 200L,
          identical(choices()$action, c("Low", "Low")), nrow(choices()) == 2L)
gone <- move("withdraw", "ana@test.edu")
stopifnot(identical(gone$json$message, "Your choice has been withdrawn."), identical(choices()$user_id, "ben@test.edu"),
          identical(move("withdraw", "ana@test.edu")$json$message, "You have not yet played."), move("High", "ana@test.edu")$status == 200L)
run("UPDATE price_war_rounds SET status='closed';")
stopifnot(move("High")$status == 409L, move("withdraw")$status == 409L, identical(choices()$action, c("High", "Low")), is.null(pw()$counts))
run("UPDATE price_war_rounds SET status='revealed';")
shown <- pw()$counts
stopifnot(identical(names_of(shown, "pair"), c("HH", "HL", "LH", "LL")), sum(vapply(shown, function(c) c$count, numeric(1))) == 1L,
          !grepl("ana@test.edu", get("/api/games", "ben@test.edu")$body, fixed = TRUE))
run("DELETE FROM price_war_rounds;"); run("DELETE FROM price_war_submissions;")
# The classic dilemma has its own rounds, labels, pair counts, and credits.
run("UPDATE scope_arcade_state SET active_game='prisoners_dilemma' WHERE scope_key=?;", list(scope_key))
run("INSERT INTO prisoners_dilemma_rounds(course,section,round,status) VALUES('ECON 101','01',1,'open');")
pd_move <- function(action, uid = "ben@test.edu", round = 1) post("/api/prisoners-dilemma", list(action = action, round = round), uid)
pd <- function(uid = "ben@test.edu") get("/api/games", uid)$json$prisoners_dilemma
stopifnot(pd_move("Cooperate", round = 2)$status == 409L, pd_move("High")$status == 409L,
          pd_move("Cooperate", uid = "prof@test.edu")$status == 401L,
          pd_move("Cooperate")$status == 200L, identical(pd()$mine, "Cooperate"), is.null(pd()$counts),
          pd_move("withdraw")$status == 200L, identical(pd()$mine, ""))
stopifnot(pd_move("Cooperate", "ana@test.edu")$status == 200L, pd_move("Defect")$status == 200L,
          nrow(hub$db_query("SELECT * FROM prisoners_dilemma_submissions;")) == 2L,
          !nrow(hub$db_query("SELECT * FROM price_war_submissions;")))
run("UPDATE prisoners_dilemma_rounds SET status='closed';")
stopifnot(pd_move("Cooperate")$status == 409L, is.null(pd()$counts))
run("UPDATE prisoners_dilemma_rounds SET status='revealed';")
stopifnot(identical(names_of(pd()$counts, "pair"), c("CC", "CD", "DC", "DD")),
          sum(vapply(pd()$counts, function(pair) pair$count, numeric(1))) == 1)

# Exercise the actual Shiny instructor handlers on the same database as Lite.
bonus_app <- new.env(parent = globalenv())
source(normalizePath("apps/bonus-pot/app.R"), local = bonus_app)
run("INSERT OR IGNORE INTO admin_assignments(user_id,role,course,section) VALUES('prof@test.edu','super_admin','','');")
run("INSERT INTO users(user_id,display_name,is_admin,course,section,active,is_demo)
     VALUES('out@test.edu','Different Course',0,'ECON 102','01',1,0);")
ledger("ben@test.edu", 50, 0, "Bonus Pot fixture")
ledger("ana@test.edu", 50, 0, "Bonus Pot fixture")
run("UPDATE scope_arcade_state SET active_game='bonus_pot' WHERE scope_key IN (?, 'econ 102::01');", list(scope_key))
bonus_move <- function(amount, uid = "ben@test.edu", rd = 30, club = NULL)
  post("/api/bonus-pot", list(round = rd, contribution = amount, club = club), uid)
bonus_state <- function(uid = "ben@test.edu") get("/api/games", uid)$json$bonus_pot
stopifnot(is.null(bonus_state()), bonus_move(2)$status == 409L)

shiny::testServer(bonus_app$server, {
  rv$authed <- TRUE; rv$user <- "prof@test.edu"; rv$name <- "Prof"; rv$is_admin <- TRUE
  rv$active_course <- "ECON 101"; rv$active_section <- "01"
  session$setInputs(adm_round = 30, adm_course = "ECON 101", adm_section = "01",
                    adm_use_section_size = "threshold", adm_denominator_threshold = 2,
                    adm_pool_structure = "shared_pot", adm_m = 1.5, adm_contrib_cap = 0,
                    adm_status = "open", adm_show_contributions = TRUE, adm_apply = 1)
  open_game <- bonus_state()
  stopifnot(hub$bonus_owner(hub$db_query, 30, "01") == "econ 101", open_game$status == "open",
            is.null(bonus_state("out@test.edu")), bonus_move(2, uid = "out@test.edu")$status == 409L,
            bonus_move(2, uid = "prof@test.edu")$status == 401L,
            bonus_move(2, rd = 29)$status == 409L, bonus_move(-1)$status == 409L)
  before_play <- contents()
  stopifnot(bonus_move(.369)$status == 200L, bonus_state()$mine$contribution == .37,
            bonus_move(0)$status == 200L,
            bonus_state()$mine$contribution == 0, bonus_move(4)$status == 200L,
            bonus_move(1, uid = "ana@test.edu")$status == 200L,
            is.null(bonus_state()$result), is.null(bonus_state()$named),
            identical(before_play[["token_ledger"]], contents()[["token_ledger"]]))
  session$setInputs(adm_status = "closed", adm_apply = 2)
  stopifnot(bonus_move(2)$status == 409L)
  debits <- hub$db_query("SELECT user_id,amount FROM token_ledger WHERE source_id=30 AND source_type='coordination_contrib' ORDER BY user_id;")
  stopifnot(identical(debits$amount, c(-1, -4)), is.null(bonus_state()$named))
  session$setInputs(adm_status = "revealed", adm_apply = 3)
  stopifnot(bonus_state()$result$share == 7.5, is.null(bonus_state("ana@test.edu")$result$share),
            length(bonus_state()$named) == 2L)
  session$setInputs(adm_payout = 1)
  session$setInputs(adm_payout = 2)
  payout <- hub$db_query("SELECT user_id,amount FROM token_ledger WHERE source_id=30 AND source_type='coordination_grant';")
  stopifnot(identical(payout$user_id, "ben@test.edu"), payout$amount == 7.5, bonus_state()$result$credited == 7.5)
  session$setInputs(adm_course = "ECON 102", adm_section = "01", adm_status = "open", adm_apply = 4)
  stopifnot(hub$bonus_owner(hub$db_query, 30, "01") == "econ 101", bonus_state()$status == "revealed")
  session$setInputs(adm_course = "ECON 101", adm_section = "01", adm_round = 31, adm_pool_structure = "club_choice",
                    adm_status = "open", adm_allow_exit = TRUE, adm_commitment_entry_cost = 3,
                    adm_commitment_min_contribution = 2, adm_commitment_multiplier = 2, adm_apply = 5)
  stopifnot(bonus_move(1, rd = 31, club = "commitment")$status == 409L,
            bonus_move(2, rd = 31, club = "commitment")$status == 200L,
            identical(bonus_state()$mine$club, "commitment"),
            bonus_move(0, uid = "ana@test.edu", rd = 31, club = "exit")$status == 200L)
  session$setInputs(adm_status = "closed", adm_apply = 6)
  session$setInputs(adm_status = "revealed", adm_show_contributions = FALSE, adm_apply = 7)
  session$setInputs(adm_payout = 3)
  stopifnot(bonus_state()$result$credited == 10, is.null(bonus_state()$named))
})
run("DELETE FROM olig_payouts WHERE round IN (30,31);")
run("DELETE FROM olig_submissions WHERE round IN (30,31);")
run("DELETE FROM token_ledger WHERE source_id IN (30,31) AND source_type IN ('coordination_contrib','coordination_grant');")

run("DELETE FROM scope_arcade_state;")

# ── Review Quiz: the shared rules in apps/_shared/review_quiz.R ────────────
run("DELETE FROM quiz_responses;"); run("DELETE FROM quiz_aliases;"); run("DELETE FROM quiz_questions;")
run("INSERT INTO quiz_questions(q_num,topic,text,opt_a,opt_b,opt_c,opt_d,correct,explain) VALUES
     (1,'Taxes','Who bears the tax?','Buyers','Sellers','Both','Neither','C','SECRET-WHY-1'),
     (2,'Goods','Which is rival?','Radio','Bread','Defense','Fireworks','B','SECRET-WHY-2');")
run("UPDATE quiz_state SET current_q=1, revealed=0, self_paced=0 WHERE id=1;")
quiz <- function(uid = "ben@test.edu", q = NULL) get(paste0("/api/quiz", if (!is.null(q)) paste0("?q=", q)), uid)
pick <- function(letter, uid = "ben@test.edu", q = NULL) post("/api/quiz-answer", list(answer = letter, q = q), uid)
answers <- function() hub$db_query("SELECT user_id, q_num, answer FROM quiz_responses ORDER BY user_id, q_num;")
sealed <- quiz()
stopifnot(get("/api/quiz")$status == 401L, pick("A", NULL)$status == 401L, sealed$status == 200L,
          sealed$json$n == 2L, sealed$json$number == 1L, identical(sealed$json$text, "Who bears the tax?"), identical(sealed$json$options$C, "Both"),
          # Before the reveal: no answer key, no explanation, no spread, for either question.
          !isTRUE(sealed$json$shown), is.null(sealed$json$correct), is.null(sealed$json$explain), is.null(sealed$json$room$counts),
          !grepl("SECRET-WHY", sealed$body, fixed = TRUE), !grepl("correct\":\"", sealed$body),
          # A live review is on the instructor's question whatever the student asks for.
          quiz(q = 2)$status == 200L, identical(quiz(q = 2)$json$number, 1L),
          pick("E")$status == 409L, pick(list("A", "B"))$status == 409L, nrow(answers()) == 0L)
first <- pick("A"); pick("C", "ana@test.edu")
stopifnot(first$status == 200L, identical(first$json$quiz$mine, "A"), quiz()$json$room$answered == 2L, !grepl("SECRET-WHY", first$body, fixed = TRUE),
          # Scores leave out the question still open, so switching answers reveals nothing.
          first$json$quiz$my_score == 0L, quiz("ana@test.edu")$json$my_score == 0L,
          pick("C", q = 2)$status == 200L, identical(answers()$q_num, c(1L, 1L)),            # a live answer goes to the live question
          identical(answers()$answer[answers()$user_id == "ben@test.edu"], "C"))             # and can be switched
pick("B")
run("UPDATE quiz_state SET revealed=1 WHERE id=1;")
open <- quiz()
stopifnot(isTRUE(open$json$shown), identical(open$json$correct, "C"), identical(open$json$explain, "SECRET-WHY-1"), identical(open$json$mine, "B"),
          !grepl("SECRET-WHY-2", open$body, fixed = TRUE),
          identical(vapply(open$json$room$counts, function(c) c$n, numeric(1)), c(0, 1, 1, 0)), isTRUE(open$json$room$counts[[3]]$correct),
          open$json$my_score == 0L, quiz("ana@test.edu")$json$my_score == 1L, identical(open$json$leaderboard[[1]]$score, 1L),
          identical(pick("C")$json$message, "Answer already revealed \u2014 too late!"), identical(answers()$answer[answers()$user_id == "ben@test.edu"], "B"))
# The leaderboard matches the Review Quiz app's own scoring.
stopifnot(identical(hub$review_quiz_scores(hub$db_query, hub$review_quiz_questions(hub$db_query))$score, c(1L, 0L)))
# Self-paced: each student is on their own question, and an answer is final once given.
run("UPDATE quiz_state SET self_paced=1, revealed=0 WHERE id=1;")
own <- quiz(q = 2)
stopifnot(identical(own$json$number, 2L), isTRUE(own$json$self_paced), !isTRUE(own$json$shown), !grepl("SECRET-WHY", own$body, fixed = TRUE),
          identical(quiz(q = 99)$json$number, 2L), isTRUE(quiz(q = 1)$json$shown))                    # she answered question 1 already
done <- pick("B", q = 2)
stopifnot(done$status == 200L, isTRUE(done$json$quiz$shown), identical(done$json$quiz$correct, "B"), identical(done$json$quiz$explain, "SECRET-WHY-2"),
          pick("A", q = 2)$status == 409L, identical(answers()$answer[answers()$user_id == "ben@test.edu" & answers()$q_num == 2L], "B"))
# The leaderboard name.
named <- post("/api/quiz-name", list(name = "  Benny  "), "ben@test.edu")
stopifnot(post("/api/quiz-name", list(name = " "), "ben@test.edu")$status == 409L, named$status == 200L, identical(named$json$quiz$alias, "Benny"),
          "Benny" %in% names_of(named$json$quiz$leaderboard), sum(vapply(named$json$quiz$leaderboard, function(r) isTRUE(r$me), logical(1))) == 1L)
# No uploaded questions: the built-in ones, as in the Review Quiz app.
run("DELETE FROM quiz_questions;"); run("DELETE FROM quiz_responses;"); run("UPDATE quiz_state SET self_paced=0, revealed=0, current_q=1 WHERE id=1;")
stopifnot(quiz()$json$n == length(hub$QUESTIONS_DEFAULT), identical(quiz()$json$text, hub$QUESTIONS_DEFAULT[[1]]$text),
          isTRUE(by_id(get("/api/games", "ben@test.edu")$json, "review-quiz")$view == "quiz"))

# ── Display name: the hub's set_display_name() ─────────────────────────────
stopifnot(post("/api/name", list(name = "X"))$status == 401L, post("/api/name", list(name = "   "), "ana@test.edu")$status == 409L,
          post("/api/name", list(name = list("a", "b")), "ana@test.edu")$status == 409L)
renamed <- post("/api/name", list(name = "  Ana <b>Q</b> Test "), "ana@test.edu")
stopifnot(renamed$status == 200L, identical(renamed$json$name, "Ana <b>Q</b> Test"),
          identical(hub$db_query("SELECT display_name FROM users WHERE user_id='ana@test.edu';")$display_name, "Ana <b>Q</b> Test"),
          identical(hub$db_query("SELECT display_name FROM users WHERE user_id='ben@test.edu';")$display_name, "Ben C"),
          # The page writes every name and note as text, never as markup.
          !grepl("innerHTML", get("/")$body, fixed = TRUE))

# The page offers each view and never polls the read-only ones.
html <- get("/")$body
stopifnot(grepl('data-view="account"', html, fixed = TRUE), grepl("api/account", html, fixed = TRUE),
          grepl('data-view="prices"', html, fixed = TRUE), grepl("api/prices", html, fixed = TRUE),
          grepl('data-view="assignments"', html, fixed = TRUE), grepl("api/assignments", html, fixed = TRUE),
          # One timer only, it runs only while Today is the page on screen, and
          # each second it asks the cheap question, not for the page's state.
          lengths(regmatches(html, gregexpr("setInterval", html, fixed = TRUE))) == 1L,
          grepl("$('app').hidden || (active !== 'today' && !fund && !games) || asking) return;", html, fixed = TRUE),
          grepl("var fund = active === 'questions' && liveFund, games = active === 'games' || active === 'quiz';", html, fixed = TRUE),
          grepl('data-view="quiz"', html, fixed = TRUE), grepl("api/quiz-answer", html, fixed = TRUE), grepl("api/quiz-name", html, fixed = TRUE),
          grepl('data-view="games"', html, fixed = TRUE), grepl("api/games", html, fixed = TRUE), grepl("api/price-war", html, fixed = TRUE),
          grepl('data-view="questions"', html, fixed = TRUE), grepl("api/insurance", html, fixed = TRUE), grepl("api/name", html, fixed = TRUE),
          grepl("api/extension-quote", html, fixed = TRUE), grepl("act('api/extension', ask, 'prices')", html, fixed = TRUE), grepl("api/extension-refund", html, fixed = TRUE),
          grepl("api/reweight-quote", html, fixed = TRUE), grepl("act('api/reweight', ask, 'prices')", html, fixed = TRUE),
          grepl("api/reveal", html, fixed = TRUE), grepl("api/contribute", html, fixed = TRUE),
          grepl("api('GET', 'api/changed')", html, fixed = TRUE), grepl("api('GET', 'api/changed')", get("/tracker")$body, fixed = TRUE),
          grepl("if (pages[active]) load(active); else refresh();", html, fixed = TRUE))

cat("student lite pages: PASS\n")
