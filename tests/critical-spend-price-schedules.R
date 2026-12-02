#!/usr/bin/env Rscript
# The student Spend page writes out what every spending option costs, from the
# same settings the checkout charges from.
suppressPackageStartupMessages({ library(DBI); library(RSQLite) })
app_path <- if (file.exists("apps/class-job-market/app.R")) "apps/class-job-market/app.R" else "/srv/shiny-server/class-job-market/app.R"
scratch <- tempfile("spend-prices-")
dir.create(file.path(scratch, "data"), recursive = TRUE)
old_content <- Sys.getenv("CONNECT_CONTENT_DIR", unset = NA_character_)
Sys.setenv(CONNECT_CONTENT_DIR = scratch)
on.exit({
  if (is.na(old_content)) Sys.unsetenv("CONNECT_CONTENT_DIR") else Sys.setenv(CONNECT_CONTENT_DIR = old_content)
  unlink(scratch, recursive = TRUE)
}, add = TRUE)
app <- new.env(parent = globalenv())
source(app_path, local = app)

# ── A class with fall's prices ───────────────────────────────────────────────
invisible(lapply(c("flex_question_contributions", "flex_question_scope_state", "flex_questions", "token_ledger", "user_environments",
                   "grade_reweight_requests", "gradebook_item_names", "gradebook_categories"),
                 function(tbl) app$db_exec(sprintf("DELETE FROM %s;", tbl))))
app$db_exec("DELETE FROM users;")
students <- c("a1@test.edu", "a2@test.edu", "a3@test.edu")
invisible(lapply(students, function(uid) {
  app$db_exec("INSERT INTO users(user_id,display_name,is_admin,course,section,active,is_demo) VALUES(?,?,0,'ECON 101','01',1,0);", list(uid, uid))
  app$db_exec("INSERT OR IGNORE INTO user_environments(user_id,course,section) VALUES(?,'ECON 101','01');", list(uid))
  app$db_exec("INSERT INTO token_ledger(user_id,display_name,source_type,amount,earning,note) VALUES(?,?,'fixture',50,1,'');", list(uid, uid))
}))
app$db_exec("INSERT INTO gradebook_categories(id,name,weight,item_count,item_prefix,max_points,source,display_order,course) VALUES(1,'Problem Sets',40,1,'PS',100,'manual',1,'econ 101'),(2,'Exams',60,2,'Exam',100,'manual',2,'econ 101');")
app$db_exec("INSERT INTO gradebook_item_names(category_id,item_index,item_name) VALUES(1,1,'PS1'),(2,1,'Midterm'),(2,2,'Final');")
app$db_exec("INSERT INTO flex_questions(question_text,order_index,exam_tag,exam_item_key,course) VALUES('F one',1,'Final','final','ECON 101'),('F two',2,'Final','final','ECON 101'),('M one',3,'Midterm','midterm','ECON 101');")
settings <- c(extension_base_hours = "24", extension_base_tokens = "3", extension_cost_exponent = "1.35", extension_step_hours = "1",
              extension_max_hours = "168", extension_shortcuts = "24,48,72", reweight_cost_schedule = "1:2,2:5,3:9,4:14,5:20",
              grade_reweight_max_points = "5", flex_cost_schedule = "6,8,10", flex_cost_schedule_hide = "0")
invisible(Map(app$set_setting, names(settings), settings))
app$db_exec("INSERT INTO grade_reweight_requests(user_id,from_category,to_category,points,cost,level,status,course) VALUES('a1@test.edu','Exams','Problem Sets',2,5,'category','approved','econ 101');")

# The Spend page as one student sees it, as plain text with single spaces.
spend_page <- function(uid = "a1@test.edu") {
  seen <- NULL
  shiny::testServer(app$server, {
    rv$authed <- TRUE; rv$user_id <- uid; rv$name <- uid; rv$is_admin <- FALSE; rv$course <- "ECON 101"; rv$section <- "01"
    rv$active_course <- "ECON 101"; rv$active_section <- "01"; rv$active_sections <- "01"; rv$impersonating <- FALSE
    session$setInputs(arc_tabs = "Spend"); session$flushReact()
    seen <<- gsub("\\s+", " ", gsub("<[^>]+>", " ", paste(as.character(output$spend_tab$html), collapse = "")))
  })
  seen
}
has <- function(page, ...) all(vapply(c(...), function(text) grepl(text, page, fixed = TRUE), logical(1)))

page <- spend_page()
stopifnot(has(page, "Prices"),
          # Extensions: the price of each standard length, as the checkout computes it.
          has(page, sprintf("24 hours %s", app$extension_cost_for_hours(24)), sprintf("48 hours %s", app$extension_cost_for_hours(48)),
              sprintf("72 hours %s", app$extension_cost_for_hours(72)), sprintf("168 hours %s", app$extension_cost_for_hours(168))),
          app$extension_cost_for_hours(24) == 3, app$extension_cost_for_hours(48) == 8,
          has(page, "Longer extensions cost more per hour"),
          # Reweighting: the whole schedule, and where this student stands on it.
          has(page, "1 2 2", "2 5 3", "3 9 4", "4 14 5", "5 20 6"),
          has(page, "You have used 2 of 5. Your next point costs 4 tokens."),
          # Exam questions: each exam's own prices, in order.
          has(page, "separately for each exam", "Final", "Midterm", "1 6 open now", "2 8", "3 students share each price"))
# Each option says whether its price builds up over the semester.
stopifnot(has(page, "Some prices build up over the semester", "Priced each time.", "Cumulative this semester.",
              "it does not start over at the first price", "Cumulative for the class, within each exam.", "Each exam starts again at its first price."))
# A student who has bought nothing starts at the first price.
stopifnot(has(spend_page("a2@test.edu"), "You have used 0 of 5. Your next point costs 2 tokens."))

# The page follows the settings: change a price and the page shows the new one.
app$set_setting("reweight_cost_schedule", "3 * n"); app$set_setting("extension_cost_exponent", "1"); app$set_setting("extension_base_tokens", "12")
page <- spend_page("a2@test.edu")
stopifnot(has(page, "1 3 3", "5 15 3", "24 hours 12", "48 hours 24", "Every hour costs the same"), !has(page, "Longer extensions cost more"))
# An option that is switched off has no price listed, and a hidden question
# schedule stays hidden.
app$set_setting("reweight_spending_enabled", "0"); app$set_setting("flex_cost_schedule_hide", "1")
page <- spend_page("a2@test.edu")
stopifnot(!has(page, "Points moved in total"), has(page, "Each question's price is shown when it opens for funding"), !has(page, "1 6 open now"),
          has(page, "24 hours 12"))

cat("critical spend price schedules: PASS\n")
