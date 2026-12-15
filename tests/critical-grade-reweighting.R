#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(shiny)
  library(DBI)
  library(RSQLite)
})

app_path <- if (file.exists("apps/class-job-market/app.R")) {
  "apps/class-job-market/app.R"
} else {
  "/srv/shiny-server/class-job-market/app.R"
}
scratch <- tempfile("grade-reweighting-")
dir.create(file.path(scratch, "data"), recursive=TRUE)
old_content <- Sys.getenv("CONNECT_CONTENT_DIR", unset=NA_character_)
Sys.setenv(CONNECT_CONTENT_DIR=scratch)
on.exit({
  if (is.na(old_content)) Sys.unsetenv("CONNECT_CONTENT_DIR") else Sys.setenv(CONNECT_CONTENT_DIR=old_content)
  unlink(scratch, recursive=TRUE, force=TRUE)
}, add=TRUE)

app <- new.env(parent=globalenv())
source(app_path, local=app)
on.exit(suppressWarnings(try(
  if (!is.null(app$conn) && DBI::dbIsValid(app$conn)) DBI::dbDisconnect(app$conn),
  silent=TRUE)), add=TRUE)

app$db_exec("DELETE FROM grade_reweight_requests;")
app$db_exec("DELETE FROM student_grades;")
app$db_exec("DELETE FROM gradebook_item_names;")
app$db_exec("DELETE FROM gradebook_categories;")
app$db_exec("INSERT OR REPLACE INTO users(user_id,display_name,is_admin,course,section,active,is_demo) VALUES('admin@test.edu','Instructor',1,'ECON 342','01',1,0);")
for (uid in c("alice@test.edu", "bob@test.edu"))
  app$db_exec("INSERT OR REPLACE INTO users(user_id,display_name,is_admin,course,section,active,is_demo) VALUES(?,?,0,'ECON 342','01',1,0);",
              list(uid, sub("@.*", "", uid)))

app$db_exec("INSERT INTO gradebook_categories(id,name,weight,item_count,item_prefix,max_points,source,display_order) VALUES(101,'Problem Sets',50,2,'PS',100,'manual',1);")
app$db_exec("INSERT INTO gradebook_categories(id,name,weight,item_count,item_prefix,max_points,source,display_order) VALUES(102,'Policy Project',50,2,'Policy',100,'manual',2);")
app$db_exec("INSERT INTO gradebook_item_names(category_id,item_index,item_name,item_weight) VALUES(101,1,'PS1',25),(101,2,'PS2',25),(102,1,'Policy Presentation',25),(102,2,'Written Policy Brief',25);")
for (uid in c("alice@test.edu", "bob@test.edu")) {
  app$db_exec("INSERT INTO student_grades(user_id,assignment_name,score,max_score,grade_pct) VALUES(?, 'PS1',100,100,100),(?,'PS2',100,100,100),(?,'Policy Presentation',60,100,60),(?,'Written Policy Brief',80,100,80);",
              list(uid, uid, uid, uid))
}

app$db_exec("INSERT INTO grade_reweight_requests(user_id,from_category,to_category,points,cost,level,status) VALUES('alice@test.edu','Problem Sets','Policy Project',5,20,'category','pending');")
alice_request <- app$db_query("SELECT id FROM grade_reweight_requests WHERE user_id='alice@test.edu';")$id[1]
stopifnot(abs(app$compute_student_grade("alice@test.edu")$overall - 85) < 1e-8)

shiny::testServer(app$server, {
  rv$authed <- TRUE
  rv$user_id <- "admin@test.edu"
  rv$name <- "Instructor"
  rv$is_admin <- TRUE
  rv$admin_role <- "super_admin"
  rv$course <- "ECON 342"
  rv$section <- "01"
  rv$active_course <- "ECON 342"
  rv$active_section <- "01"
  rv$active_sections <- "01"
  rv$impersonating <- FALSE

  session$setInputs(approve_grade_reweight_request=alice_request)
  session$flushReact()
  approved <- app$db_query("SELECT status FROM grade_reweight_requests WHERE id=?;", list(alice_request))
  stopifnot(identical(approved$status[1], "approved"))
  alice_grade <- app$compute_student_grade("alice@test.edu")
  stopifnot(abs(alice_grade$overall - 83.5) < 1e-8)
  stopifnot(all.equal(alice_grade$cats$weight, c(45,55), tolerance=1e-8) == TRUE)

  gradebook_ver_before_item_save <- rv$gradebook_ver
  session$setInputs(rename_gb_item_btn=list(cat_id=102,idx=2,name="Final Policy Brief",weight="30"))
  session$flushReact()
  stopifnot(identical(rv$gradebook_ver, gradebook_ver_before_item_save))
  saved_item <- app$db_query("SELECT item_name,item_weight FROM gradebook_item_names WHERE category_id=102 AND item_index=2;")
  stopifnot(identical(saved_item$item_name[1], "Final Policy Brief"))
  stopifnot(abs(saved_item$item_weight[1] - 30) < 1e-8)
  renamed_grades <- app$db_query("SELECT COUNT(*) n FROM student_grades WHERE assignment_name='Final Policy Brief';")
  old_grades <- app$db_query("SELECT COUNT(*) n FROM student_grades WHERE assignment_name='Written Policy Brief';")
  stopifnot(renamed_grades$n[1] == 2L, old_grades$n[1] == 0L)

  session$setInputs(config_action="policy_rubrics")
  session$flushReact()
  deadlines_html <- paste(as.character(output$config_panel), collapse="")
  stopifnot(grepl("2026-11-23", deadlines_html, fixed=TRUE))
  stopifnot(grepl("2026-12-15", deadlines_html, fixed=TRUE))
  session$setInputs(policy_progress_due_input="2026-11-24",
                    policy_final_brief_due_input="2026-12-16",
                    save_policy_due_dates_btn=1)
  session$flushReact()
})

settings <- app$db_query("SELECT key,value FROM labor_settings WHERE key LIKE 'policy_%_due::%';")
stopifnot(any(settings$key == "policy_progress_due::econ 342::01" & settings$value == "2026-11-24"))
stopifnot(any(settings$key == "policy_final_brief_due::econ 342::01" & settings$value == "2026-12-16"))

app$db_exec("INSERT INTO grade_reweight_requests(user_id,from_category,to_category,points,cost,level,status) VALUES('bob@test.edu','Policy Presentation','Final Policy Brief',5,20,'assignment','approved');")
bob_grade <- app$compute_student_grade("bob@test.edu")
bob_policy <- bob_grade$items[bob_grade$items$category_name == "Policy Project",]
stopifnot(all.equal(bob_policy$item_weight, c(20,35), tolerance=1e-8) == TRUE)
stopifnot(bob_grade$overall > 85)

# The Spend tab's Submit button files a request through reweight_checkout():
# one debit, one pending request, and no second request while it waits.
app$db_exec("INSERT OR REPLACE INTO users(user_id,display_name,is_admin,course,section,active,is_demo) VALUES('cara@test.edu','cara',0,'ECON 342','01',1,0);")
app$token_credit("cara@test.edu", "cara", 6, 1L, "participation", NA, "for a reweight")
submit <- function(points, click) shiny::testServer(app$server, {
  rv$authed <- TRUE; rv$user_id <- "cara@test.edu"; rv$name <- "cara"; rv$course <- "ECON 342"; rv$section <- "01"
  rv$is_admin <- FALSE; rv$is_demo <- FALSE; rv$active_course <- "ECON 342"; rv$active_section <- "01"; rv$active_sections <- "01"
  session$setInputs(rw_level="category", rw_from="Problem Sets", rw_to="Policy Project", rw_points=points, submit_reweight=click)
  session$flushReact()
})
cara_requests <- function() app$db_query("SELECT r.points, r.cost, r.level, COALESCE(r.status,'pending') status, tl.amount, tl.source_type
  FROM grade_reweight_requests r JOIN token_ledger tl ON tl.id=r.ledger_id WHERE r.user_id='cara@test.edu';")
submit(5, 1L)   # 20 tokens; she has 6
stopifnot(nrow(cara_requests()) == 0L)
submit(2, 2L)
filed <- cara_requests()
stopifnot(nrow(filed) == 1L, filed$points == 2L, filed$cost == 5, filed$level == "category", filed$status == "pending",
          filed$amount == -5, filed$source_type == "grade_reweight")
submit(1, 3L)
stopifnot(nrow(cara_requests()) == 1L,
          app$db_query("SELECT COALESCE(SUM(amount),0) t FROM token_ledger WHERE user_id='cara@test.edu';")$t == 1)

# The Spend tab's extension buttons go through extension_checkout() and
# extension_refund(): one debit and purchase, then one refund that restores it.
app$token_credit("cara@test.edu", "cara", 40, 1L, "participation", NA, "for an extension")
app$db_exec("INSERT INTO problem_sets(id,name,original_deadline,cloudflare_assignment_id,active) VALUES(71,'PS ahead',?,'ahead',1);", list(format(Sys.Date() + 7)))
told <- new.env(); told$synced <- 0L; told$revoked <- 0L
app$sync_extension_purchase <- function(purchase_id) { told$synced <- told$synced + 1L; app$db_exec("UPDATE extension_purchases SET sync_status='synced' WHERE id=?;", list(purchase_id)); list(ok=TRUE, status="synced", error="") }
app$revoke_extension_purchase <- function(purchase_id) { told$revoked <- told$revoked + 1L; list(ok=TRUE) }
as_cara <- function(...) shiny::testServer(app$server, {
  rv$authed <- TRUE; rv$user_id <- "cara@test.edu"; rv$name <- "cara"; rv$course <- "ECON 342"; rv$section <- "01"
  rv$is_admin <- FALSE; rv$is_demo <- FALSE; rv$active_course <- "ECON 342"; rv$active_section <- "01"; rv$active_sections <- "01"
  do.call(session$setInputs, list(...)); session$flushReact()
})
cara_balance <- function() app$db_query("SELECT COALESCE(SUM(amount),0) t FROM token_ledger WHERE user_id='cara@test.edu';")$t
cara_extensions <- function() app$db_query("SELECT id, hours, cost, COALESCE(refund_status,'not_refunded') refund FROM extension_purchases WHERE user_id='cara@test.edu';")
before <- cara_balance()
as_cara(ext_ps=72L, ext_hours=24, submit_extension=1L)       # no such assignment
stopifnot(nrow(cara_extensions()) == 0L, cara_balance() == before)
as_cara(ext_ps=71L, ext_hours=24, submit_extension=2L)
bought <- cara_extensions()
stopifnot(nrow(bought) == 1L, bought$hours == 24, bought$cost > 0, cara_balance() == before - bought$cost, told$synced == 1L)
as_cara(refund_extension_purchase=bought$id)
stopifnot(cara_extensions()$refund == "refunded", cara_balance() == before, told$revoked == 1L)
as_cara(refund_extension_purchase=bought$id)                  # not twice
stopifnot(cara_balance() == before, told$revoked == 1L)

# A revision can replace a paid move from Midterm to Final with one from
# Final to the whole Problem Sets category. Rejecting or retrying has no debit.
app$db_exec("UPDATE gradebook_item_names SET item_name='Midterm' WHERE category_id=102 AND item_index=1;")
app$db_exec("UPDATE gradebook_item_names SET item_name='Final' WHERE category_id=102 AND item_index=2;")
app$db_exec("DELETE FROM grade_reweight_requests WHERE user_id='cara@test.edu';")
app$db_exec("INSERT INTO student_grades(user_id,assignment_name,score,max_score,grade_pct) VALUES
  ('cara@test.edu','Midterm',80,100,80),('cara@test.edu','Final',40,100,40),
  ('cara@test.edu','PS1',100,100,100),('cara@test.edu','PS2',90,100,90);")
as_cara(rw_level="assignment", rw_from="Midterm", rw_to="Final", rw_points=2, submit_reweight=1L)
purchased <- app$db_query("SELECT * FROM grade_reweight_requests WHERE user_id='cara@test.edu';")
stopifnot(nrow(purchased) == 1L, purchased$status == "pending", purchased$points == 2L)
paid_balance <- cara_balance()
revisions <- function() app$db_query("SELECT * FROM grade_reweight_requests WHERE replaces_id=? ORDER BY id;", list(purchased$id))
grade_weights <- function() setNames(app$compute_student_grade("cara@test.edu")$items$item_weight,
                                      c("PS1", "PS2", "Midterm", "Final"))
revise <- function(from = "Final", to = "Problem Sets") as_cara(
  rw_revision_id=purchased$id, rw_revision_level="assignment_to_category",
  rw_revision_from=from, rw_revision_to=to, submit_reweight_revision=1L)
as_instructor <- function(...) shiny::testServer(app$server, {
  rv$authed <- TRUE; rv$user_id <- "admin@test.edu"; rv$name <- "Instructor"; rv$course <- "ECON 342"; rv$section <- "01"
  rv$is_admin <- TRUE; rv$admin_role <- "super_admin"; rv$active_course <- "ECON 342"; rv$active_section <- "01"; rv$active_sections <- "01"
  rv$impersonating <- FALSE
  do.call(session$setInputs, list(...)); session$flushReact()
})
base_weights <- grade_weights()
revise(to="Policy Project")  # overlapping assignment/category
stopifnot(nrow(revisions()) == 0L)
revise()
pending_revision <- revisions()
stopifnot(nrow(pending_revision) == 1L, pending_revision$status == "pending",
          is.na(pending_revision$ledger_id), cara_balance() == paid_balance,
          identical(grade_weights(), base_weights), app$rw_points_requested("cara@test.edu") == 2L)
revise()
stopifnot(nrow(revisions()) == 1L)
as_instructor(reject_grade_reweight_request=list(id=pending_revision$id, note="Please review the original first."))
stopifnot(app$rw_pending_request("cara@test.edu")$id == purchased$id, cara_balance() == paid_balance)
as_instructor(approve_grade_reweight_request=purchased$id)
stopifnot(all(grade_weights() == base_weights + c(0, 0, -2, 2)))
revise()
pending_revision <- tail(revisions(), 1L)
as_instructor(reject_grade_reweight_request=list(id=pending_revision$id, note="Keep the original move."))
stopifnot(all(grade_weights() == base_weights + c(0, 0, -2, 2)), cara_balance() == paid_balance)
revise()
pending_revision <- tail(revisions(), 1L)
stopifnot(all(grade_weights() == base_weights + c(0, 0, -2, 2)), cara_balance() == paid_balance)
as_instructor(approve_grade_reweight_request=pending_revision$id)
as_instructor(approve_grade_reweight_request=pending_revision$id)
applied <- tail(revisions(), 1L)
stopifnot(applied$status == "approved", applied$ledger_id == purchased$ledger_id,
          app$db_query("SELECT status FROM grade_reweight_requests WHERE id=?;", list(purchased$id))$status == "superseded",
          isTRUE(all.equal(unname(grade_weights()), unname(base_weights + c(1, 1, 0, -2)))),
          sum(grade_weights()) == sum(base_weights), app$rw_points_requested("cara@test.edu") == 2L,
          cara_balance() == paid_balance)

# The instructor can submit while viewing as a student and review a request
# from Grades & Gradebook even when the course has no raw grade rows.
app$db_exec("DELETE FROM student_grades;")
shiny::testServer(app$server, {
  rv$authed <- TRUE; rv$user_id <- "admin@test.edu"; rv$name <- "Instructor"
  rv$course <- "ECON 342"; rv$section <- "01"; rv$active_course <- "ECON 342"
  rv$active_section <- "01"; rv$active_sections <- "01"; rv$is_admin <- TRUE
  rv$admin_role <- "super_admin"; rv$impersonating <- FALSE
  session$setInputs(arc_tabs="Settings", config_action="gradebook")
  stopifnot(grepl('rw_gradebook_requests_panel', paste(as.character(output$config_panel), collapse=""), fixed=TRUE))
  session$setInputs(impersonate_uid="cara@test.edu")
  stopifnot(isTRUE(rv$impersonating))
  session$setInputs(arc_tabs="Spend", open_reweight=1L)
  stopifnot(grepl('id="open_reweight_revision"', paste(as.character(output$spend_form), collapse=""), fixed=TRUE))
  session$setInputs(open_reweight_revision=1L)
  session$setInputs(rw_revision_id=applied$id, rw_revision_level="assignment_to_category",
    rw_revision_from="Midterm", rw_revision_to="Problem Sets", submit_reweight_revision=1L)
  filed_for_student <- app$rw_pending_request("cara@test.edu")
  stopifnot(nrow(filed_for_student) == 1L,
    grepl(sprintf("Revision #%d submitted for instructor review", filed_for_student$id),
          paste(as.character(output$spend_form), collapse=""), fixed=TRUE),
    app$db_query("SELECT submitted_by FROM grade_reweight_requests WHERE id=?;",
      list(filed_for_student$id))$submitted_by == "admin@test.edu")
  session$setInputs(stop_impersonate_btn=1L, arc_tabs="Settings")
  queue <- paste(as.character(output$rw_gradebook_requests_panel), collapse="")
  stopifnot(grepl("1 pending", queue, fixed=TRUE), grepl("Submitted by Instructor", queue, fixed=TRUE),
            grepl(sprintf("Revision #%d", filed_for_student$id), queue, fixed=TRUE))
  session$setInputs(approve_grade_reweight_request=filed_for_student$id)
  stopifnot(!nrow(app$rw_pending_request("cara@test.edu")), cara_balance() == paid_balance,
            grepl("0 pending", paste(as.character(output$rw_gradebook_requests_panel), collapse=""), fixed=TRUE))
})

# A paid 2-point move from Midterm to Final is improved by moving the same
# weight from Final to the student's highest-scoring fully graded item.
for (who in c("opt-a", "opt-b", "opt-other", "opt-hidden")) {
  uid <- paste0(who, "@test.edu")
  section <- if (who == "opt-other") "02" else "01"
  app$db_exec("INSERT INTO users(user_id,display_name,is_admin,course,section,active,is_demo)
    VALUES(?,?,0,'ECON 342',?,1,0);", list(uid, who, section))
  lid <- app$token_credit(uid, who, -5, 0L, "grade_reweight", note = "paid fixture")
  app$db_exec("INSERT INTO grade_reweight_requests(user_id,from_category,to_category,points,cost,ledger_id,level,course,status)
    VALUES(?,'Midterm','Final',2,5,?,'assignment','econ 342','approved');", list(uid, lid))
  for (item in c("PS1", "PS2", "Midterm", "Final")) {
    score <- c(PS1=100, PS2=90, Midterm=80, Final=40)[[item]]
    app$db_exec("INSERT INTO student_grades(user_id,assignment_name,score,max_score,grade_pct,course)
      VALUES(?,?,?,100,?,'econ 342');", list(uid, item, score, score))
  }
}
app$db_exec("INSERT INTO assessment_grade_imports(id,assessment_name,scope_key,gradebook_item,require_reveal)
  VALUES(731,'Final assessment','econ 342::01','Final',1);")
app$db_exec("INSERT INTO assessment_grade_values(import_id,user_id,field_key,field_label,value)
  VALUES(731,'opt-hidden@test.edu','final_grade','Final grade',40);")
hidden <- app$best_reweight_revision("opt-hidden@test.edu", "econ 342::01")
stopifnot(is.null(hidden$plan), grepl("Reveal", hidden$message))
opt_a <- app$best_reweight_revision("opt-a@test.edu", "econ 342::01")$plan
stopifnot(opt_a$from == "Final", opt_a$to == "PS1", opt_a$points == 2L, opt_a$projected > opt_a$current)
stopifnot(isTRUE(all.equal(opt_a$projected, app$compute_student_grade("opt-a@test.edu",
  omit_reweight=opt_a$id, preview_reweight=data.frame(id=NA_integer_,level=opt_a$level,
    from_category=opt_a$from,to_category=opt_a$to,points=opt_a$points))$overall)))

# The student button previews before filing the optimizer's result. Once
# filed, a pending student request is outside the scope of bulk application.
shiny::testServer(app$server, {
  rv$authed <- TRUE; rv$user_id <- "opt-a@test.edu"; rv$name <- "opt-a"; rv$course <- "ECON 342"; rv$section <- "01"
  rv$is_admin <- FALSE; rv$is_demo <- FALSE
  session$setInputs(optimize_reweight=1L)
  stopifnot(!is.null(optimized_reweight()), !nrow(app$rw_pending_request(rv$user_id)))
  session$setInputs(submit_optimized_reweight=1L)
  stopifnot(nrow(app$rw_pending_request(rv$user_id)) == 1L,
            app$compute_student_grade(rv$user_id)$overall == opt_a$current)
})

opt_b <- app$best_reweight_revision("opt-b@test.edu", "econ 342::01")$plan
shiny::testServer(app$server, {
  rv$authed <- TRUE; rv$user_id <- "admin@test.edu"; rv$name <- "Instructor"; rv$course <- "ECON 342"; rv$section <- "01"
  rv$is_admin <- TRUE; rv$admin_role <- "super_admin"; rv$active_course <- "ECON 342"; rv$active_section <- "01"
  rv$active_sections <- "01"; rv$impersonating <- FALSE
  session$setInputs(preview_bulk_reweight=1L)
  stopifnot(identical(names(bulk_reweight_preview()$plans), "opt-b@test.edu"))
  # A grade arriving after preview invalidates the original optimization.
  app$db_exec("UPDATE student_grades SET grade_pct=95 WHERE user_id='opt-b@test.edu' AND assignment_name='Final';")
  session$setInputs(bulk_reweight_selected=c("opt-b@test.edu", "opt-other@test.edu"), apply_bulk_reweight=1L)
  stopifnot(nrow(app$db_query("SELECT id FROM grade_reweight_requests WHERE replaces_id=?;", list(opt_b$id))) == 0L)
  app$db_exec("UPDATE student_grades SET grade_pct=40 WHERE user_id='opt-b@test.edu' AND assignment_name='Final';")
  session$setInputs(preview_bulk_reweight=2L)
  session$setInputs(bulk_reweight_selected=c("opt-b@test.edu", "opt-other@test.edu"), apply_bulk_reweight=2L)
  applied_b <- app$db_query("SELECT * FROM grade_reweight_requests WHERE replaces_id=?;", list(opt_b$id))
  stopifnot(nrow(applied_b) == 1L, applied_b$status == "approved", applied_b$reviewed_by == "admin@test.edu",
    isTRUE(all.equal(app$compute_student_grade("opt-b@test.edu")$overall, opt_b$projected)),
    app$token_balance_in_course("opt-b@test.edu") == -5,
    nrow(app$rw_pending_request("opt-a@test.edu")) == 1L,
    nrow(app$db_query("SELECT id FROM grade_reweight_requests WHERE user_id='opt-other@test.edu';")) == 1L)
})

source_text <- paste(readLines(app_path, warn=FALSE), collapse="\n")
stopifnot(grepl('type="button"', source_text, fixed=TRUE))
stopifnot(grepl("{priority:'event'});return false;", source_text, fixed=TRUE))
cat("critical grade reweighting and policy dates: PASS\n")
