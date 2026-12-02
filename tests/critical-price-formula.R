#!/usr/bin/env Rscript
# One formula for perk prices: price = rate x percentage points of course grade.
# Nothing changes for a class until the instructor presses Apply.
suppressPackageStartupMessages({ library(DBI); library(RSQLite) })
app_path <- if (file.exists("apps/class-job-market/app.R")) "apps/class-job-market/app.R" else "/srv/shiny-server/class-job-market/app.R"
scratch <- tempfile("price-formula-")
dir.create(file.path(scratch, "data"), recursive = TRUE)
old_content <- Sys.getenv("CONNECT_CONTENT_DIR", unset = NA_character_)
Sys.setenv(CONNECT_CONTENT_DIR = scratch)
on.exit({
  if (is.na(old_content)) Sys.unsetenv("CONNECT_CONTENT_DIR") else Sys.setenv(CONNECT_CONTENT_DIR = old_content)
  unlink(scratch, recursive = TRUE)
}, add = TRUE)
app <- new.env(parent = globalenv())
source(app_path, local = app)
`%||%` <- function(a, b) if (is.null(a)) b else a
near <- function(a, b) isTRUE(all.equal(as.numeric(a), as.numeric(b), tolerance = 1e-9))

# ── The arithmetic, with the registered inputs ───────────────────────────────
f <- app$price_formula(app$PRICE_FORMULA_DEFAULTS, class_size = 25)
stopifnot(near(f$rate, 10),                              # 10 points buy 1 grade point
          near(f$extension_per_hour, 0.5),               # 15% x 2/600 = 0.05 points of grade per hour
          near(f$extension$base_tokens, 12), f$extension$exponent == 1,
          near(f$reweight_per_point, 2),
          nrow(f$questions) == 24L, near(f$questions$chance[1], 0.5), near(f$questions$chance[24], 6 / 35),
          # First reveal: 25 students x 25% x half the exam x 0.20 / 10 x 0.5 expected appearances x 10 points = 31.25 -> 32.
          f$questions$section_price[1] == 32L, f$questions$section_price[24] == 4L,
          # If the questions were the whole exam, each would be worth twice as much.
          { whole <- app$PRICE_FORMULA_DEFAULTS; whole$question_share <- 100
            app$price_formula(whole, 25)$questions$section_price[1] == 63L },
          all(diff(f$questions$section_price) <= 0), all(diff(f$questions$chance) < 0),
          all(diff(f$questions$known_on_exam) > 0), f$questions$known_on_exam[24] < 4.2)
# The formulas handed to the app charge exactly the table's prices.
by_formula <- vapply(1:24, function(k) app$question_cost_for_n(k, f$question_formula, 25L), integer(1))
stopifnot(identical(as.integer(by_formula), as.integer(f$questions$section_price)),
          app$question_cost_for_n(1, f$question_formula, 50L) == 63L,          # scales with class size
          near(app$rw_cost_for_n(5, f$reweight_formula), 10), near(app$rw_cost_for_n(1, f$reweight_formula), 2))
# Changing an input moves every price in step.
double_rate <- app$PRICE_FORMULA_DEFAULTS; double_rate$rate <- 20
g <- app$price_formula(double_rate, 25)
stopifnot(near(g$rate, 20), near(g$extension_per_hour, 1), near(g$reweight_per_point, 4), g$questions$section_price[1] == 63L)

# ── Until applied, the class's prices are what they were ─────────────────────
before <- list(ext = app$extension_pricing_settings(), flex = app$get_setting("flex_cost_schedule"),
               rw = app$get_setting("reweight_cost_schedule"))
stopifnot(before$ext$exponent > 1, app$extension_cost_for_hours(24) == 3)
app$db_exec("INSERT OR REPLACE INTO users(user_id,display_name,pw_hash,is_admin,course,section,active,is_demo) VALUES('admin@test.edu','Instructor','',1,'ECON 101','01',1,0);")
for (uid in c("s@test.edu", "t@test.edu")) {
  app$db_exec("INSERT OR REPLACE INTO users(user_id,display_name,pw_hash,is_admin,course,section,active,is_demo) VALUES(?,?,'',0,'ECON 101','01',1,0);", list(uid, uid))
  app$db_exec("INSERT OR IGNORE INTO user_environments(user_id,course,section) VALUES(?,'ECON 101','01');", list(uid))
}
app$db_exec("INSERT OR IGNORE INTO section_scope_memberships(course_key,section_key,scope_key) VALUES('econ 101','01','econ 101::01');")
set_admin <- function(rv) {
  rv$authed <- TRUE; rv$user_id <- "admin@test.edu"; rv$name <- "Instructor"; rv$course <- "ECON 101"; rv$section <- "01"
  rv$is_admin <- TRUE; rv$admin_role <- "super_admin"; rv$active_course <- "ECON 101"; rv$active_section <- "01"
  rv$active_sections <- "01"; rv$impersonating <- FALSE
}
shiny::testServer(app$server, {
  set_admin(rv)
  html <- paste(as.character(output$price_formula_panel$html), collapse = "")
  preview <- paste(as.character(output$price_formula_preview$html), collapse = "")
  stopifnot(grepl("apply_price_formula_btn", html, fixed = TRUE), grepl("pf_problem_set_weight", html, fixed = TRUE),
            # Exam questions keep their own page: the panel asks for no exam facts
            # and proposes no question prices.
            !grepl("pf_final_weight", html, fixed = TRUE), !grepl("pf_questions_posted", html, fixed = TRUE),
            grepl("Exam questions are not set here", preview, fixed = TRUE), !grepl("Chance it appears", preview, fixed = TRUE),
            grepl("Rate: 10 points", preview, fixed = TRUE), !grepl("pf_problem_set_weight", preview, fixed = TRUE))
  # Typing a number redraws the preview, not the boxes.
  session$setInputs(pf_rate = 20)
  stopifnot(grepl("Rate: 20 points", paste(as.character(output$price_formula_preview$html), collapse = ""), fixed = TRUE))
})
stopifnot(identical(app$extension_pricing_settings(), before$ext), identical(app$get_setting("flex_cost_schedule"), before$flex))

# ── Before Apply, the panel shows the proposal beside what is charged now ────
app$set_setting("extension_base_hours", "24"); app$set_setting("extension_base_tokens", "3"); app$set_setting("extension_cost_exponent", "1.35")
app$set_setting("reweight_cost_schedule", "1:2,2:5,3:9,4:14,5:20")
shiny::testServer(app$server, {
  set_admin(rv); session$flushReact()
  html <- paste(as.character(output$price_formula_preview$html %||% output$price_formula_preview), collapse = "")
  text <- gsub("<[^>]+>", " ", html)
  stopifnot(grepl("proposal, not what students pay", text, fixed = TRUE), grepl("Spring pricing is not switched on", text, fixed = TRUE), grepl("Charged now", text, fixed = TRUE),
            grepl("12 for 24 hours", text, fixed = TRUE),                               # the proposal
            grepl("3 for 24 hours", text, fixed = TRUE),                                # what is in force
            grepl("2, 5, 9, 14, 20 in total for 1 to 5 points", text, fixed = TRUE))
})

# ── Apply: the three existing price settings now follow the formula ──────────
shiny::testServer(app$server, {
  set_admin(rv)
  inputs <- stats::setNames(as.list(unlist(app$PRICE_FORMULA_DEFAULTS)), paste0("pf_", names(app$PRICE_FORMULA_DEFAULTS)))
  do.call(session$setInputs, inputs)
  session$setInputs(econ_wage_upper_limit = 10, econ_full_credit = 30, econ_volunteer_wage = 1)
  # Without the box ticked, Apply sets the earning numbers and leaves every price alone.
  session$setInputs(pf_apply_prices = FALSE, apply_price_formula_btn = 1L); session$flushReact()
  stopifnot(identical(app$extension_pricing_settings(), before$ext), identical(app$get_setting("reweight_cost_schedule"), "1:2,2:5,3:9,4:14,5:20"),
            app$wage_upper_limit_value() == 10)
  # Spring pricing is not switched on: even with the box's value sent, nothing is replaced.
  stopifnot(!isTRUE(app$ECONOMY_PRICES_CAN_BE_APPLIED),
            !grepl("pf_apply_prices", paste(as.character(output$price_formula_panel$html), collapse = ""), fixed = TRUE))
  session$setInputs(pf_apply_prices = TRUE, apply_price_formula_btn = 2L); session$flushReact()
  stopifnot(identical(app$extension_pricing_settings(), before$ext), identical(app$get_setting("reweight_cost_schedule"), "1:2,2:5,3:9,4:14,5:20"))
})
# The rest of this file checks what Apply does once spring pricing is switched on.
app$ECONOMY_PRICES_CAN_BE_APPLIED <- TRUE
shiny::testServer(app$server, {
  set_admin(rv)
  inputs <- stats::setNames(as.list(unlist(app$PRICE_FORMULA_DEFAULTS)), paste0("pf_", names(app$PRICE_FORMULA_DEFAULTS)))
  do.call(session$setInputs, inputs)
  session$setInputs(econ_wage_upper_limit = 10, econ_full_credit = 30, econ_volunteer_wage = 1)
  stopifnot(grepl("pf_apply_prices", paste(as.character(output$price_formula_panel$html), collapse = ""), fixed = TRUE))
  session$setInputs(pf_apply_prices = TRUE, apply_price_formula_btn = 3L)
})
after <- app$with_setting_context(list(course = "econ 101", sections = "01", scope = "econ 101::01", level = "auto"),
  list(ext = app$extension_pricing_settings(), flex = app$resolve_setting("flex_cost_schedule", "", with_scope = TRUE)$value,
       rw = app$get_setting("reweight_cost_schedule"), params = app$price_formula_params(),
       day = app$extension_cost_for_hours(24), six = app$extension_cost_for_hours(6), one = app$extension_cost_for_hours(1)))
stopifnot(after$ext$exponent == 1, near(after$ext$base_tokens, 12), after$day == 12, after$six == 3, after$one == 1,
          identical(after$flex, before$flex %||% ""),                           # exam question prices are left alone
          identical(after$rw, f$reweight_formula),
          near(after$params$final_weight, 25))
# ── The earning numbers applied with it ──────────────────────────────────────
# Upper wage limit: one top for every job's random draw, whatever the job says.
stopifnot(app$wage_upper_limit_value() == 0, app$random_wage_top(4) == 4)          # outside the class: unchanged
set.seed(3)
stopifnot(app$with_setting_context(list(course = "econ 101", sections = "01", scope = "econ 101::01", level = "auto"), {
  draws <- vapply(1:300, function(i) app$draw_random_wage(app$random_wage_top(4)), numeric(1))
  app$wage_upper_limit_value() == 10 && app$volunteer_flat_wage() == 1 && max(draws) == 10 && min(draws) == 0.5
}))
# Full credit: 30 points for this class's students; another class keeps the gradebook's number.
app$db_exec("INSERT OR REPLACE INTO users(user_id,display_name,pw_hash,is_admin,course,section,active,is_demo) VALUES('other@test.edu','Other','',0,'ECON 999','01',1,0);")
stopifnot(app$participation_full_credit_for("s@test.edu", 100) == 30, app$participation_full_credit_for("other@test.edu", 100) == 100,
          app$participation_full_credit_for("nobody@test.edu", 100) == 100,
          near(app$participation_grade_pct(15, app$participation_full_credit_for("s@test.edu", 100)), 50))

# ── Reweighting priced by each student's own gain ────────────────────────────
for (tbl in c("grade_reweight_requests", "student_grades", "gradebook_item_names", "gradebook_categories"))
  app$db_exec(sprintf("DELETE FROM %s;", tbl))
app$db_exec("INSERT INTO gradebook_categories(id,name,weight,item_count,item_prefix,max_points,source,display_order) VALUES(101,'Problem Sets',50,2,'PS',100,'manual',1);")
app$db_exec("INSERT INTO gradebook_categories(id,name,weight,item_count,item_prefix,max_points,source,display_order) VALUES(102,'Exams',50,2,'Exam',100,'manual',2);")
app$db_exec("INSERT INTO gradebook_item_names(category_id,item_index,item_name,item_weight) VALUES(101,1,'PS1',25),(101,2,'PS2',25),(102,1,'Exam1',25),(102,2,'Exam2',25);")
grades <- function(uid, ps, exam) app$db_exec(
  "INSERT INTO student_grades(user_id,assignment_name,score,max_score,grade_pct) VALUES(?,'PS1',?,100,?),(?,'PS2',?,100,?),(?,'Exam1',?,100,?),(?,'Exam2',?,100,?);",
  list(uid, ps, ps, uid, ps, ps, uid, exam, exam, uid, exam, exam))
grades("s@test.edu", 100, 70)     # uneven: 30-point gap
grades("t@test.edu", 80, 80)      # even
in_class <- function(expr) app$with_setting_context(list(course = "econ 101", sections = "01", scope = "econ 101::01", level = "auto"), expr)
cost <- function(uid, from, to) in_class(app$rw_cost_for_request(uid, 5, from = from, to = to))
# Off (the default): everyone pays the standard price, 2 points per point of weight.
stopifnot(!in_class(app$reweight_priced_by_gain()), cost("s@test.edu", "Exams", "Problem Sets") == 10, cost("t@test.edu", "Exams", "Problem Sets") == 10)
shiny::testServer(app$server, {
  set_admin(rv)
  do.call(session$setInputs, stats::setNames(as.list(unlist(app$PRICE_FORMULA_DEFAULTS)), paste0("pf_", names(app$PRICE_FORMULA_DEFAULTS))))
  session$setInputs(pf_reweight_by_gain = TRUE, pf_question_pool = "section", apply_price_formula_btn = 12L)
})
# On: moving 5 points of weight across a 30-point gap is worth 1.5 grade points,
# so it costs 15. An even student, or a move that does not help, pays the
# standard 10. The standard price is always the floor.
stopifnot(in_class(app$reweight_priced_by_gain()), near(in_class(app$rw_gain_for_request("s@test.edu", "Exams", "Problem Sets", 5)), 1.5),
          cost("s@test.edu", "Exams", "Problem Sets") == 15, cost("t@test.edu", "Exams", "Problem Sets") == 10,
          cost("s@test.edu", "Problem Sets", "Exams") == 10, in_class(app$rw_cost_for_request("s@test.edu", 5)) == 10)
# The student is shown, and charged, their own price.
app$db_exec("INSERT INTO token_ledger(user_id,display_name,source_type,amount,earning,note) VALUES('s@test.edu','s','job',40,1,'fixture');")
shiny::testServer(app$server, {
  rv$authed <- TRUE; rv$user_id <- "s@test.edu"; rv$name <- "s"; rv$is_admin <- FALSE; rv$course <- "ECON 101"; rv$section <- "01"
  rv$active_course <- "ECON 101"; rv$active_section <- "01"; rv$active_sections <- "01"; rv$impersonating <- FALSE
  session$setInputs(rw_points = 5L, rw_from = "Exams", rw_to = "Problem Sets", rw_level = "category")
  stopifnot(grepl("This request: 15 tokens", paste(as.character(output$rw_cost_preview$html), collapse = ""), fixed = TRUE))
})

# ── Exam questions pooled by section or across the course ────────────────────
for (uid in c("u@test.edu", "v@test.edu", "w@test.edu")) {
  app$db_exec("INSERT OR REPLACE INTO users(user_id,display_name,pw_hash,is_admin,course,section,active,is_demo) VALUES(?,?,'',0,'ECON 101','02',1,0);", list(uid, uid))
  app$db_exec("INSERT OR IGNORE INTO user_environments(user_id,course,section) VALUES(?,'ECON 101','02');", list(uid))
}
pool_seen <- new.env()
look <- function(tag) shiny::testServer(app$server, {
  set_admin(rv)
  assign(tag, list(course = flex_pool_is_course(), key = flex_fund_key(), size = flex_roster_size()), envir = pool_seen)
})
look("section")
stopifnot(!pool_seen$section$course, pool_seen$section$key == "econ 101::01", pool_seen$section$size == 2L)
shiny::testServer(app$server, {
  set_admin(rv)
  do.call(session$setInputs, stats::setNames(as.list(unlist(app$PRICE_FORMULA_DEFAULTS)), paste0("pf_", names(app$PRICE_FORMULA_DEFAULTS))))
  session$setInputs(pf_reweight_by_gain = TRUE, pf_question_pool = "course", apply_price_formula_btn = 3L)
})
look("course")
# Course-wide: one pool for both sections, priced for all five students.
stopifnot(pool_seen$course$course, pool_seen$course$key == "econ 101::course-pool", pool_seen$course$size == 5L,
          app$question_cost_for_n(1, f$question_formula, 5L) == 7L, app$question_cost_for_n(1, f$question_formula, 2L) == 3L)

# Parameters saved before the rate was one number still give the same rate.
app$set_setting("price_formula_params", '{"typical_points_on_hand":60,"grade_points_a_term_buys":4}')
stopifnot(near(app$price_formula_params()$rate, 15))
app$set_setting("price_formula_params", "{}")

# A student's session cannot apply it.
app$set_setting("reweight_cost_schedule", "1:2")
shiny::testServer(app$server, {
  rv$authed <- TRUE; rv$user_id <- "s@test.edu"; rv$is_admin <- FALSE; rv$course <- "ECON 101"; rv$section <- "01"
  rv$active_course <- "ECON 101"; rv$active_section <- "01"; rv$active_sections <- "01"; rv$impersonating <- FALSE
  session$setInputs(apply_price_formula_btn = 1L)
})
stopifnot(identical(app$get_setting("reweight_cost_schedule"), "1:2"))

cat("critical price formula: PASS\n")
