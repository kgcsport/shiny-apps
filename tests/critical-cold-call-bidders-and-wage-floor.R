#!/usr/bin/env Rscript
# Two opt-in rules for spring:
#   1. a floor on the wage a random-wage draw can produce;
#   2. paid cold calls drawn only from students who bid on a cold-call job
#      (at or below the drawn wage on random-wage dates).
# Both are off by default, so a class that sets neither is unchanged.
suppressPackageStartupMessages({ library(DBI); library(RSQLite) })
app_path <- if (file.exists("apps/class-job-market/app.R")) "apps/class-job-market/app.R" else "/srv/shiny-server/class-job-market/app.R"
scratch <- tempfile("coldcall-floor-")
dir.create(file.path(scratch, "data"), recursive = TRUE)
old_content <- Sys.getenv("CONNECT_CONTENT_DIR", unset = NA_character_)
Sys.setenv(CONNECT_CONTENT_DIR = scratch)
on.exit({
  if (is.na(old_content)) Sys.unsetenv("CONNECT_CONTENT_DIR") else Sys.setenv(CONNECT_CONTENT_DIR = old_content)
  unlink(scratch, recursive = TRUE)
}, add = TRUE)
app <- new.env(parent = globalenv())
source(app_path, local = app)

# ── Wage floor ───────────────────────────────────────────────────────────────
stopifnot(isTRUE(all.equal(app$random_wage_grid(4), seq(0.5, 4, by = 0.5))),          # default: unchanged
          isTRUE(all.equal(app$random_wage_grid(4, floor_wage = 0), seq(0.5, 4, by = 0.5))),
          isTRUE(all.equal(app$random_wage_grid(4, floor_wage = 2), seq(2, 4, by = 0.5))),
          isTRUE(all.equal(app$random_wage_grid(4, floor_wage = 1.75), seq(2, 4, by = 0.5))),
          identical(app$random_wage_grid(4, floor_wage = 9), 4),                        # floor above the top: the top wage
          app$random_wage_floor_value() == 0)
set.seed(1)
free <- vapply(1:300, function(i) app$draw_random_wage(4), numeric(1))
stopifnot(min(free) == 0.5, max(free) == 4)
app$set_setting("random_wage_floor", "2")
floored <- vapply(1:300, function(i) app$draw_random_wage(4), numeric(1))
stopifnot(app$random_wage_floor_value() == 2, min(floored) == 2, max(floored) == 4, all(floored %% 0.5 == 0))
# A section can set its own floor without changing another's.
section_02 <- function(level) list(course = "econ 101", sections = "02", scope = "econ 101::02", level = level)
app$with_setting_context(section_02("section"), app$set_setting("random_wage_floor", "3"))
in_02 <- app$with_setting_context(section_02("auto"), app$random_wage_floor_value())
stopifnot(in_02 == 3, app$random_wage_floor_value() == 2)
app$set_setting("random_wage_floor", "0")

# ── Cold calls from bidders only ─────────────────────────────────────────────
for (tbl in c("weekly_rounds", "job_posts", "job_wage_bids", "job_wage_bid_locks", "class_wage_snapshots"))
  app$db_exec(sprintf("DELETE FROM %s;", tbl))
app$db_exec("INSERT INTO weekly_rounds(label,class_date,assignment_mode,wage_pricing_rule,bidding_enabled) VALUES('Random','2027-02-01','wage_bidding','random_wage',0);")
rid <- as.integer(app$db_query("SELECT last_insert_rowid() id;")$id[1])
app$db_exec("INSERT INTO job_categories(name,default_wage,description,voluntary,in_draw) VALUES('Cold Call',4,'',0,1);")
cc_cat <- as.integer(app$db_query("SELECT id FROM job_categories WHERE name='Cold Call' ORDER BY id DESC LIMIT 1;")$id[1])
post <- function(name, timing = "during") {
  app$db_exec("INSERT INTO job_posts(round_id,job_name,category_id,slots,wage_override,voluntary,in_draw,selection_time,active) VALUES(?,?,?,1,4,0,1,?,1);",
              list(rid, name, cc_cat, timing))
  as.integer(app$db_query("SELECT last_insert_rowid() id;")$id[1])
}
# A job's kind comes from its whole name, never from part of it. A name that
# only contains "ask", "answer" or "board" has no kind.
kind <- function(name) as.character(app$cold_call_kind_of(name))
stopifnot(identical(kind(c("Cold call: graph/answer on board", "Cold call: answer a question", "Volunteer: ask a question",
                           "Volunteer: answer a question", "Volunteer: graph/answer on board")),
                    c("board", "answer", "ask", "answer", "board")),
          identical(kind(c("  cold call: ANSWER a question ", "COLD CALL: GRAPH/ANSWER ON BOARD")), c("answer", "board")),
          # Names in use in fall 2026 and the shorter spring names are on the list too.
          identical(kind(c("Cold call: ask a question", "Cold Call: Answer", "Cold Call: Board work", "Answer question", "Board work", "Ask a question")),
                    c("ask", "answer", "board", "answer", "board", "ask")),
          all(is.na(kind(c("Cold call: board task", "Task: answer a question", "Cold call: answers",
                           "Whiteboard monitor", "Basket of answers", "")))))
# With no job of the kind by its exact name, the first cold-call job is used.
first <- post("Cold call: board task"); second <- post("Task: answer a question")
stopifnot(app$cold_call_post_for(rid, "answer")$id == first, app$cold_call_post_for(rid, "board")$id == first)
app$db_exec("DELETE FROM job_posts WHERE id IN (?,?);", list(first, second))
# The board job is created first, as in the fall class. Its name also contains
# the word "answer", which once made every answer resolve to the board job.
board <- post("Cold call: graph/answer on board"); answer <- post("Cold call: answer a question")
stopifnot(app$cold_call_post_for(rid, "answer")$id == answer, app$cold_call_post_for(rid, "board")$id == board)
drawn <- function(post_id, wage) app$db_exec(
  "INSERT OR REPLACE INTO class_wage_snapshots(round_id,snapshot_key,job_post_id,category_id,wage,source,snapshotted_at)
   VALUES(?,?,?,?,?,'random_draw',CURRENT_TIMESTAMP);", list(rid, paste0("post:", post_id), post_id, cc_cat, wage))
drawn(answer, 2); drawn(board, 3)
# Each kind is paid its own job's wage.
stopifnot(app$cold_call_wage_for(rid, "answer") == 2, app$cold_call_wage_for(rid, "board") == 3)
bid <- function(uid, post_id, wage) app$db_exec(
  "INSERT OR REPLACE INTO job_wage_bids(round_id,job_post_id,user_id,min_wage) VALUES(?,?,?,?);", list(rid, post_id, uid, wage))
bid("low", answer, 1.5); bid("exact", answer, 2); bid("high", answer, 3.5)
bid("boardonly", answer, 5); bid("boardonly", board, 3)
students <- data.frame(user_id = c("low", "exact", "high", "boardonly", "nobid"), stringsAsFactors = FALSE)
who <- function() sort(app$cold_call_eligible(rid, students)$user_id)

# Off by default: everyone present can be called, as before.
stopifnot(!app$cold_call_bidders_only(), identical(who(), sort(students$user_id)))
app$set_setting("cold_call_bidders_only", "1")
# On: a bid at or below the drawn wage of some cold-call job. No bid, or only
# bids above the wage, means not called.
stopifnot(app$cold_call_bidders_only(), identical(who(), c("boardonly", "exact", "low")))
# Answering and board work are separate jobs: given the kind, only that job's
# bids and drawn wage count.
who_for <- function(kind) sort(app$cold_call_eligible(rid, students, kind)$user_id)
stopifnot(identical(who_for("answer"), c("exact", "low")), identical(who_for("board"), "boardonly"))
# Bids recorded at the date's first draw are used; a later change is ignored.
app$db_exec("INSERT INTO job_wage_bid_locks(round_id,job_post_id,user_id,min_wage,submitted_at) SELECT round_id,job_post_id,user_id,min_wage,CURRENT_TIMESTAMP FROM job_wage_bids WHERE round_id=?;", list(rid))
bid("high", answer, 0.5)
stopifnot(identical(who(), c("boardonly", "exact", "low")))
# On a date without the random-wage rule, any bid on a cold-call job counts.
app$db_exec("UPDATE weekly_rounds SET wage_pricing_rule='pay_as_bid' WHERE id=?;", list(rid))
app$db_exec("DELETE FROM job_wage_bid_locks;")
stopifnot(identical(who(), c("boardonly", "exact", "high", "low")))
# ── Volunteering, fill-ins, and tries ────────────────────────────────────────
# A fair try pays half the wage unless the class chooses the lowest wage a
# draw can produce. Neither ever pays more than completing the job.
stopifnot(app$try_pay_rule() == "half",
          app$try_pay(4) == 2, app$try_pay(3) == 1.5, app$try_pay(1) == 0.5, app$try_pay(20) == 10, app$try_pay(0) == 0, app$try_pay(NA) == 0)
app$set_setting("try_pay_rule", "lowest")
stopifnot(app$try_pay(4) == 0.5, app$try_pay(20) == 0.5, app$try_pay(0.5) == 0.5, app$try_pay(0) == 0, app$try_pay(NA) == 0)
app$set_setting("random_wage_floor", "2")     # with a floor, the lowest draw is the floor
stopifnot(app$try_pay(4) == 2, app$try_pay(1.5) == 1.5)
app$set_setting("random_wage_floor", "0")
app$set_setting("try_pay_rule", "something else")   # anything unrecognised is half
stopifnot(app$try_pay_rule() == "half")
# A section can choose its own rule without changing another's.
app$set_setting("try_pay_rule", "half")
app$with_setting_context(section_02("section"), app$set_setting("try_pay_rule", "lowest"))
# Section 02 still has the wage floor of 3 saved above, so its lowest draw is 3.
stopifnot(app$with_setting_context(section_02("auto"), app$try_pay(4)) == 3,
          app$with_setting_context(section_02("auto"), app$try_pay(2)) == 2, app$try_pay(4) == 2)
app$db_exec("INSERT INTO job_categories(name,default_wage,description,voluntary,in_draw) VALUES('Volunteer',4,'',1,0);")
vol_cat <- as.integer(app$db_query("SELECT last_insert_rowid() id;")$id[1])
vpost <- function(name) { app$db_exec("INSERT INTO job_posts(round_id,job_name,category_id,slots,wage_override,voluntary,in_draw,selection_time,active) VALUES(?,?,?,99,4,1,0,'volunteer',1);", list(rid, name, vol_cat))
  as.integer(app$db_query("SELECT last_insert_rowid() id;")$id[1]) }
fill_answer <- vpost("Volunteer: answer a question"); fill_board <- vpost("Volunteer: graph/answer on board"); ask <- vpost("Volunteer: ask a question")
round_now <- function() app$db_query("SELECT * FROM weekly_rounds WHERE id=?;", list(rid))
give <- function(post, uid, outcome = "succeed") app$queue_volunteer_event(round_now(), post, uid, outcome, "prof", pay_capped = TRUE)$tokens

# A date without the random-wage rule: a volunteer is paid the class's
# volunteer wage, a try pays half of it, one paid contribution per class.
full <- give(fill_answer, "low")
stopifnot(full > 0, give(ask, "exact", "try") == app$try_pay(full), give(ask, "low") == 0)

# A random-wage date.
app$db_exec("UPDATE weekly_rounds SET wage_pricing_rule='random_wage' WHERE id=?;", list(rid))
app$db_exec("DELETE FROM live_score_events;")
# Asking a question: one token, always, once per class. No wage is drawn for it.
stopifnot(give(ask, "low") == 1, give(ask, "low") == 0,                 # the second question that class is unpaid
          give(ask, "exact", "try") == 1, give(ask, "high", "miss") == 0)
app$freeze_class_wages(rid)
stopifnot(!identical(app$db_query("SELECT source FROM class_wage_snapshots WHERE round_id=? AND job_post_id=?;", list(rid, ask))$source, "random_draw"))
# Stepping in to answer or work at the board fills a cold call nobody's bid
# cleared: the cold call's drawn wage (answer 2, board 3) if right, half for a
# fair try, nothing for a miss. It is not limited to once per class and does
# not use up the paid question.
stopifnot(give(fill_answer, "low") == 2, give(fill_board, "low") == 3, give(fill_answer, "low") == 2,
          give(fill_answer, "exact", "try") == 1, give(fill_board, "exact", "try") == 1.5, give(fill_answer, "exact", "miss") == 0,
          give(ask, "nobid") == 1)
# A class may set another amount for a question; fill-ins are unaffected.
app$set_setting("volunteer_flat_wage", "2")
stopifnot(give(ask, "boardonly") == 2, give(fill_answer, "boardonly") == 2, give(fill_board, "boardonly") == 3)
app$set_setting("volunteer_flat_wage", "0")
# A cold call is prompted and keeps its own job's wage.
stopifnot(app$cold_call_wage_for(rid, "answer") == 2, app$cold_call_wage_for(rid, "board") == 3)
app$db_exec("UPDATE weekly_rounds SET wage_pricing_rule='pay_as_bid' WHERE id=?;", list(rid))

# With no cold-call job posted, nobody is eligible rather than everybody.
app$db_exec("UPDATE job_posts SET active=0 WHERE round_id=?;", list(rid))
stopifnot(nrow(app$cold_call_eligible(rid, students)) == 0L)

# The try rule is also set on the Wage and bidding rules page, with that page's
# own Save button, and nothing else about the class's prices changes.
app$set_setting("try_pay_rule", "half")
prices_before <- app$db_query("SELECT key, value FROM labor_settings WHERE key LIKE 'extension_%' OR key LIKE 'flex_cost%' OR key LIKE 'reweight_cost%' ORDER BY key;")
shiny::testServer(app$server, {
  rv$authed <- TRUE; rv$user_id <- "prof"; rv$name <- "Prof"; rv$is_admin <- TRUE; rv$admin_role <- "super_admin"
  rv$course <- "ECON 101"; rv$section <- "01"; rv$active_course <- "ECON 101"; rv$active_section <- "01"; rv$active_sections <- "01"
  rv$impersonating <- FALSE; session$flushReact()
  session$setInputs(vol_clearing_rule_sel = "lowest", try_pay_rule_input = "lowest", save_vol_clearing_btn = 1L); session$flushReact()
  stopifnot(app$try_pay_rule() == "lowest", app$try_pay(4) == 0.5)
  session$setInputs(try_pay_rule_input = "half", save_vol_clearing_btn = 2L); session$flushReact()
  stopifnot(app$try_pay_rule() == "half", app$try_pay(4) == 2)
})
stopifnot(identical(app$db_query("SELECT key, value FROM labor_settings WHERE key LIKE 'extension_%' OR key LIKE 'flex_cost%' OR key LIKE 'reweight_cost%' ORDER BY key;"), prices_before))

cat("critical cold-call bidders and wage floor: PASS\n")
